;; StreamPay - Real-Time Salary Streaming Smart Contract


;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STREAM-NOT-FOUND (err u101))
(define-constant ERR-STREAM-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-PARAMETERS (err u104))
(define-constant ERR-STREAM-ENDED (err u105))
(define-constant ERR-STREAM-PAUSED (err u106))
(define-constant ERR-ALREADY-PAUSED (err u107))
(define-constant ERR-NOT-PAUSED (err u108))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map streams
  { stream-id: uint }
  {
    employer: principal,
    employee: principal,
    token-amount: uint,
    start-block: uint,
    duration-blocks: uint,
    rate-per-block: uint,
    withdrawn: uint,
    is-active: bool,
    is-paused: bool,
    pause-block: uint,
    total-paused-blocks: uint
  }
)

(define-map user-streams
  { user: principal }
  { stream-ids: (list 100 uint) }
)

(define-map stream-balances
  { stream-id: uint }
  { deposited: uint, available: uint }
)

;; Global variables
(define-data-var stream-counter uint u0)
(define-data-var protocol-fee-rate uint u250) ;; 2.5% (250/10000)

;; Read-only functions

;; Get current block height (using burn-block-height as it's more widely supported)
(define-read-only (get-current-block)
  burn-block-height
)
;; Get stream details
(define-read-only (get-stream (stream-id uint))
  (map-get? streams { stream-id: stream-id })
)

;; Get stream balance
(define-read-only (get-stream-balance (stream-id uint))
  (map-get? stream-balances { stream-id: stream-id })
)

;; Get user streams
(define-read-only (get-user-streams (user principal))
  (default-to { stream-ids: (list) } (map-get? user-streams { user: user }))
)

;; Calculate available amount to withdraw
(define-read-only (calculate-withdrawable-amount (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) (err u0)))
    (current-block (get-current-block))
    (start-block (get start-block stream-data))
    (duration-blocks (get duration-blocks stream-data))
    (rate (get rate-per-block stream-data))
    (withdrawn (get withdrawn stream-data))
    (is-paused (get is-paused stream-data))
    (pause-block (get pause-block stream-data))
    (total-paused-blocks (get total-paused-blocks stream-data))
    (end-block (+ start-block duration-blocks))
  )
    (if (get is-active stream-data)
      (let (
        (effective-current-block 
          (if is-paused
            pause-block
            (if (< current-block end-block)
              current-block
              end-block
            )
          )
        )
        (elapsed-blocks (- effective-current-block start-block))
        (adjusted-elapsed-blocks (- elapsed-blocks total-paused-blocks))
        (total-earned (* adjusted-elapsed-blocks rate))
        (available (if (> total-earned withdrawn) (- total-earned withdrawn) u0))
      )
        (ok available)
      )
      (ok u0)
    )
  )
)

;; Public functions

;; Create a new salary stream
(define-public (create-stream 
  (employee principal) 
  (token-amount uint) 
  (duration-blocks uint)
)
  (let (
    (stream-id (+ (var-get stream-counter) u1))
    (current-block (get-current-block))
    (rate-per-block (/ token-amount duration-blocks))
  )
    (asserts! (> token-amount u0) ERR-INVALID-PARAMETERS)
    (asserts! (> duration-blocks u0) ERR-INVALID-PARAMETERS)
    (asserts! (not (is-eq tx-sender employee)) ERR-INVALID-PARAMETERS)
    
    ;; Check if employer has sufficient balance
    (asserts! (>= (stx-get-balance tx-sender) token-amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer tokens to contract
    (try! (stx-transfer? token-amount tx-sender (as-contract tx-sender)))
    
    ;; Create stream record
    (map-set streams
      { stream-id: stream-id }
      {
        employer: tx-sender,
        employee: employee,
        token-amount: token-amount,
        start-block: current-block,
        duration-blocks: duration-blocks,
        rate-per-block: rate-per-block,
        withdrawn: u0,
        is-active: true,
        is-paused: false,
        pause-block: u0,
        total-paused-blocks: u0
      }
    )
    
    ;; Set stream balance
    (map-set stream-balances
      { stream-id: stream-id }
      { deposited: token-amount, available: token-amount }
    )
    
    ;; Update employer's stream list
    (let (
      (employer-streams (get stream-ids (get-user-streams tx-sender)))
      (updated-streams (unwrap! (as-max-len? (append employer-streams stream-id) u100) ERR-INVALID-PARAMETERS))
    )
      (map-set user-streams
        { user: tx-sender }
        { stream-ids: updated-streams }
      )
    )
    
    ;; Update employee's stream list
    (let (
      (employee-streams (get stream-ids (get-user-streams employee)))
      (updated-streams (unwrap! (as-max-len? (append employee-streams stream-id) u100) ERR-INVALID-PARAMETERS))
    )
      (map-set user-streams
        { user: employee }
        { stream-ids: updated-streams }
      )
    )
    
    ;; Update counter
    (var-set stream-counter stream-id)
    
    (ok stream-id)
  )
)

;; Withdraw from stream (employee function)
(define-public (withdraw-from-stream (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) ERR-STREAM-NOT-FOUND))
    (withdrawable (unwrap! (calculate-withdrawable-amount stream-id) ERR-STREAM-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get employee stream-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active stream-data) ERR-STREAM-ENDED)
    (asserts! (not (get is-paused stream-data)) ERR-STREAM-PAUSED)
    (asserts! (> withdrawable u0) ERR-INSUFFICIENT-BALANCE)
    
    ;; Calculate protocol fee
    (let (
      (protocol-fee (/ (* withdrawable (var-get protocol-fee-rate)) u10000))
      (net-amount (- withdrawable protocol-fee))
    )
      ;; Transfer net amount to employee
      (try! (as-contract (stx-transfer? net-amount tx-sender (get employee stream-data))))
      
      ;; Transfer protocol fee to contract owner
      (try! (as-contract (stx-transfer? protocol-fee tx-sender CONTRACT-OWNER)))
      
      ;; Update stream withdrawn amount
      (map-set streams
        { stream-id: stream-id }
        (merge stream-data { withdrawn: (+ (get withdrawn stream-data) withdrawable) })
      )
      
      ;; Update stream balance
      (let (
        (balance-data (unwrap! (get-stream-balance stream-id) ERR-STREAM-NOT-FOUND))
      )
        (map-set stream-balances
          { stream-id: stream-id }
          (merge balance-data { available: (- (get available balance-data) withdrawable) })
        )
      )
      
      (ok net-amount)
    )
  )
)

;; Pause stream (employer function)
(define-public (pause-stream (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) ERR-STREAM-NOT-FOUND))
    (current-block (get-current-block))
  )
    (asserts! (is-eq tx-sender (get employer stream-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active stream-data) ERR-STREAM-ENDED)
    (asserts! (not (get is-paused stream-data)) ERR-ALREADY-PAUSED)
    
    (map-set streams
      { stream-id: stream-id }
      (merge stream-data { 
        is-paused: true,
        pause-block: current-block
      })
    )
    
    (ok true)
  )
)

;; Resume stream (employer function)
(define-public (resume-stream (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) ERR-STREAM-NOT-FOUND))
    (current-block (get-current-block))
    (pause-duration (- current-block (get pause-block stream-data)))
    (total-paused (+ (get total-paused-blocks stream-data) pause-duration))
  )
    (asserts! (is-eq tx-sender (get employer stream-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active stream-data) ERR-STREAM-ENDED)
    (asserts! (get is-paused stream-data) ERR-NOT-PAUSED)
    
    ;; Update pause tracking
    (map-set streams
      { stream-id: stream-id }
      (merge stream-data { 
        is-paused: false,
        pause-block: u0,
        total-paused-blocks: total-paused
      })
    )
    
    (ok true)
  )
)

;; Cancel stream (employer function)
(define-public (cancel-stream (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) ERR-STREAM-NOT-FOUND))
    (withdrawable (unwrap! (calculate-withdrawable-amount stream-id) ERR-STREAM-NOT-FOUND))
    (balance-data (unwrap! (get-stream-balance stream-id) ERR-STREAM-NOT-FOUND))
    (remaining-balance (- (get available balance-data) withdrawable))
  )
    (asserts! (is-eq tx-sender (get employer stream-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active stream-data) ERR-STREAM-ENDED)
    
    ;; Pay employee any outstanding amount
    (if (> withdrawable u0)
      (let (
        (protocol-fee (/ (* withdrawable (var-get protocol-fee-rate)) u10000))
        (net-amount (- withdrawable protocol-fee))
      )
        (try! (as-contract (stx-transfer? net-amount tx-sender (get employee stream-data))))
        (try! (as-contract (stx-transfer? protocol-fee tx-sender CONTRACT-OWNER)))
        true
      )
      true
    )
    
    ;; Return remaining balance to employer
    (if (> remaining-balance u0)
      (try! (as-contract (stx-transfer? remaining-balance tx-sender (get employer stream-data))))
      true
    )
    
    ;; Mark stream as inactive
    (map-set streams
      { stream-id: stream-id }
      (merge stream-data { is-active: false })
    )
    
    (ok true)
  )
)

;; Update stream with manual block progression (for testing)
(define-public (advance-stream-time (stream-id uint) (blocks-to-add uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) ERR-STREAM-NOT-FOUND))
  )
    ;; Only for testing purposes - in production, remove this function
    (asserts! (or (is-eq tx-sender (get employer stream-data)) 
                  (is-eq tx-sender (get employee stream-data))) ERR-NOT-AUTHORIZED)
    
    ;; This is a helper function for testing - would be removed in production
    (ok true)
  )
)

;; Admin functions

;; Update protocol fee rate (only contract owner)
(define-public (update-protocol-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR-INVALID-PARAMETERS) ;; Max 10%
    (var-set protocol-fee-rate new-rate)
    (ok true)
  )
)

;; Get protocol fee rate
(define-read-only (get-protocol-fee-rate)
  (var-get protocol-fee-rate)
)

;; Emergency functions

;; Emergency pause (only contract owner)
(define-public (emergency-pause-stream (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) ERR-STREAM-NOT-FOUND))
    (current-block (get-current-block))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active stream-data) ERR-STREAM-ENDED)
    
    (map-set streams
      { stream-id: stream-id }
      (merge stream-data { 
        is-paused: true,
        pause-block: current-block
      })
    )
    
    (ok true)
  )
)

;; Helper function to get stream end block
(define-read-only (get-stream-end-block (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) (err u0)))
  )
    (ok (+ (get start-block stream-data) (get duration-blocks stream-data)))
  )
)

;; Helper function to check if stream is expired
(define-read-only (is-stream-expired (stream-id uint))
  (let (
    (stream-data (unwrap! (get-stream stream-id) (err false)))
    (current-block (get-current-block))
    (end-block (+ (get start-block stream-data) (get duration-blocks stream-data)))
  )
    (ok (>= current-block end-block))
  )
)