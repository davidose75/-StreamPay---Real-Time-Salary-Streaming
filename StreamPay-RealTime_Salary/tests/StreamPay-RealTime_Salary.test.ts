import { describe, it, expect, beforeEach } from 'vitest';

// Mock contract state for testing
class MockStreamPayContract {
  constructor() {
    this.streams = new Map();
    this.userStreams = new Map();
    this.streamBalances = new Map();
    this.streamCounter = 0;
    this.protocolFeeRate = 250; // 2.5%
    this.currentBlock = 1000;
    this.contractOwner = 'SP123OWNER';
  }

  // Mock the create-stream function
  createStream(employer, employee, tokenAmount, durationBlocks) {
    if (tokenAmount <= 0 || durationBlocks <= 0) {
      throw new Error('ERR-INVALID-PARAMETERS');
    }
    if (employer === employee) {
      throw new Error('ERR-INVALID-PARAMETERS');
    }

    const streamId = ++this.streamCounter;
    const ratePerBlock = Math.floor(tokenAmount / durationBlocks);

    const stream = {
      employer,
      employee,
      tokenAmount,
      startBlock: this.currentBlock,
      durationBlocks,
      ratePerBlock,
      withdrawn: 0,
      isActive: true,
      isPaused: false,
      pauseBlock: 0,
      totalPausedBlocks: 0
    };

    this.streams.set(streamId, stream);
    this.streamBalances.set(streamId, {
      deposited: tokenAmount,
      available: tokenAmount
    });

    return streamId;
  }

  // Mock calculate withdrawable amount
  calculateWithdrawableAmount(streamId) {
    const stream = this.streams.get(streamId);
    if (!stream) throw new Error('ERR-STREAM-NOT-FOUND');

    if (!stream.isActive) return 0;

    const endBlock = stream.startBlock + stream.durationBlocks;
    const effectiveCurrentBlock = stream.isPaused 
      ? stream.pauseBlock 
      : Math.min(this.currentBlock, endBlock);

    const elapsedBlocks = effectiveCurrentBlock - stream.startBlock;
    const adjustedElapsedBlocks = elapsedBlocks - stream.totalPausedBlocks;
    const totalEarned = adjustedElapsedBlocks * stream.ratePerBlock;
    
    return Math.max(0, totalEarned - stream.withdrawn);
  }

  // Mock withdraw function
  withdrawFromStream(streamId, caller) {
    const stream = this.streams.get(streamId);
    if (!stream) throw new Error('ERR-STREAM-NOT-FOUND');
    if (caller !== stream.employee) throw new Error('ERR-NOT-AUTHORIZED');
    if (!stream.isActive) throw new Error('ERR-STREAM-ENDED');
    if (stream.isPaused) throw new Error('ERR-STREAM-PAUSED');

    const withdrawable = this.calculateWithdrawableAmount(streamId);
    if (withdrawable <= 0) throw new Error('ERR-INSUFFICIENT-BALANCE');

    const protocolFee = Math.floor((withdrawable * this.protocolFeeRate) / 10000);
    const netAmount = withdrawable - protocolFee;

    // Update stream
    stream.withdrawn += withdrawable;
    this.streams.set(streamId, stream);

    // Update balance
    const balance = this.streamBalances.get(streamId);
    balance.available -= withdrawable;
    this.streamBalances.set(streamId, balance);

    return netAmount;
  }

  // Mock pause stream
  pauseStream(streamId, caller) {
    const stream = this.streams.get(streamId);
    if (!stream) throw new Error('ERR-STREAM-NOT-FOUND');
    if (caller !== stream.employer) throw new Error('ERR-NOT-AUTHORIZED');
    if (!stream.isActive) throw new Error('ERR-STREAM-ENDED');
    if (stream.isPaused) throw new Error('ERR-ALREADY-PAUSED');

    stream.isPaused = true;
    stream.pauseBlock = this.currentBlock;
    this.streams.set(streamId, stream);

    return true;
  }

  // Mock resume stream
  resumeStream(streamId, caller) {
    const stream = this.streams.get(streamId);
    if (!stream) throw new Error('ERR-STREAM-NOT-FOUND');
    if (caller !== stream.employer) throw new Error('ERR-NOT-AUTHORIZED');
    if (!stream.isActive) throw new Error('ERR-STREAM-ENDED');
    if (!stream.isPaused) throw new Error('ERR-NOT-PAUSED');

    const pauseDuration = this.currentBlock - stream.pauseBlock;
    stream.totalPausedBlocks += pauseDuration;
    stream.isPaused = false;
    stream.pauseBlock = 0;
    this.streams.set(streamId, stream);

    return true;
  }

  // Helper to advance blocks (for testing)
  advanceBlocks(blocks) {
    this.currentBlock += blocks;
  }

  // Get stream data
  getStream(streamId) {
    return this.streams.get(streamId);
  }
}

describe('StreamPay Contract Tests', () => {
  let contract;
  const employer = 'SP123EMPLOYER';
  const employee = 'SP456EMPLOYEE';

  beforeEach(() => {
    contract = new MockStreamPayContract();
  });

  describe('Stream Creation', () => {
    it('should create a new stream successfully', () => {
      const tokenAmount = 1000000; // 1000 STX in micro-STX
      const durationBlocks = 1000;

      const streamId = contract.createStream(employer, employee, tokenAmount, durationBlocks);

      expect(streamId).toBe(1);
      
      const stream = contract.getStream(streamId);
      expect(stream.employer).toBe(employer);
      expect(stream.employee).toBe(employee);
      expect(stream.tokenAmount).toBe(tokenAmount);
      expect(stream.durationBlocks).toBe(durationBlocks);
      expect(stream.ratePerBlock).toBe(1000); // 1000000 / 1000
      expect(stream.isActive).toBe(true);
    });

    it('should reject invalid parameters', () => {
      expect(() => {
        contract.createStream(employer, employee, 0, 1000);
      }).toThrow('ERR-INVALID-PARAMETERS');

      expect(() => {
        contract.createStream(employer, employee, 1000, 0);
      }).toThrow('ERR-INVALID-PARAMETERS');

      expect(() => {
        contract.createStream(employer, employer, 1000, 1000);
      }).toThrow('ERR-INVALID-PARAMETERS');
    });
  });

  describe('Withdrawals', () => {
    let streamId;

    beforeEach(() => {
      streamId = contract.createStream(employer, employee, 1000000, 1000);
    });

    it('should calculate withdrawable amount correctly', () => {
      // Advance 100 blocks
      contract.advanceBlocks(100);

      const withdrawable = contract.calculateWithdrawableAmount(streamId);
      expect(withdrawable).toBe(100000); // 100 blocks * 1000 rate per block
    });

    it('should allow employee to withdraw earned amount', () => {
      // Advance 100 blocks
      contract.advanceBlocks(100);

      const netAmount = contract.withdrawFromStream(streamId, employee);
      
      // Expected: 100000 - protocol fee (2.5%)
      const expectedFee = Math.floor((100000 * 250) / 10000); // 2500
      const expectedNet = 100000 - expectedFee; // 97500
      
      expect(netAmount).toBe(expectedNet);

      // Check stream state
      const stream = contract.getStream(streamId);
      expect(stream.withdrawn).toBe(100000);
    });

    it('should reject unauthorized withdrawal', () => {
      contract.advanceBlocks(100);

      expect(() => {
        contract.withdrawFromStream(streamId, employer);
      }).toThrow('ERR-NOT-AUTHORIZED');
    });

    it('should reject withdrawal from paused stream', () => {
      contract.advanceBlocks(50);
      contract.pauseStream(streamId, employer);
      contract.advanceBlocks(50);

      expect(() => {
        contract.withdrawFromStream(streamId, employee);
      }).toThrow('ERR-STREAM-PAUSED');
    });
  });

  describe('Stream Pausing', () => {
    let streamId;

    beforeEach(() => {
      streamId = contract.createStream(employer, employee, 1000000, 1000);
    });

    it('should pause stream successfully', () => {
      const result = contract.pauseStream(streamId, employer);
      expect(result).toBe(true);

      const stream = contract.getStream(streamId);
      expect(stream.isPaused).toBe(true);
      expect(stream.pauseBlock).toBe(contract.currentBlock);
    });

    it('should resume stream and track paused blocks', () => {
      // Pause stream
      contract.pauseStream(streamId, employer);
      const pauseBlock = contract.currentBlock;

      // Advance blocks while paused
      contract.advanceBlocks(50);

      // Resume stream
      contract.resumeStream(streamId, employer);

      const stream = contract.getStream(streamId);
      expect(stream.isPaused).toBe(false);
      expect(stream.totalPausedBlocks).toBe(50);
    });

    it('should calculate earnings correctly after pause/resume', () => {
      // Run for 100 blocks
      contract.advanceBlocks(100);
      
      // Pause for 50 blocks
      contract.pauseStream(streamId, employer);
      contract.advanceBlocks(50);
      
      // Resume and run for another 100 blocks
      contract.resumeStream(streamId, employee);
      contract.advanceBlocks(100);

      // Should earn for 200 blocks (100 + 100), not 250
      const withdrawable = contract.calculateWithdrawableAmount(streamId);
      expect(withdrawable).toBe(200000); // 200 blocks * 1000 rate
    });

    it('should reject unauthorized pause/resume', () => {
      expect(() => {
        contract.pauseStream(streamId, employee);
      }).toThrow('ERR-NOT-AUTHORIZED');

      contract.pauseStream(streamId, employer);

      expect(() => {
        contract.resumeStream(streamId, employee);
      }).toThrow('ERR-NOT-AUTHORIZED');
    });
  });

  describe('Stream Completion', () => {
    let streamId;

    beforeEach(() => {
      streamId = contract.createStream(employer, employee, 1000000, 100); // Short duration
    });

    it('should cap earnings at stream end', () => {
      // Advance past stream end
      contract.advanceBlocks(150); // 50 blocks past end

      const withdrawable = contract.calculateWithdrawableAmount(streamId);
      expect(withdrawable).toBe(1000000); // Should cap at total amount
    });
  });
});