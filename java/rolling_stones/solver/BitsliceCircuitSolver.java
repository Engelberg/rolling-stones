package rolling_stones.solver;

import java.util.Arrays;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * General-purpose 64-wide Java `long` Bitsliced Combinational Circuit Evaluator.
 *
 * Engages automatically (after CDCL warmup conflicts) when a pure-SAT formula
 * reduces to an acyclic gate DAG over a compact set of free primary input bits
 * (either passed directly from the Clojure compiler, e.g. `rolling-stones.bv`,
 * or recovered automatically from raw CNF via linear-time Tseitin gate detection).
 *
 * Key design:
 *   - 64 candidate input assignments evaluated in parallel using native 64-bit bitwise ops.
 *   - Dual-polarity wire array `wire[2*w]` / `wire[2*w+1]` eliminates polarity branches
 *     and shifts in the inner gate loop.
 *   - Constrained-output-first topological scheduling + per-gate check-clause attachment
 *     short-circuits `validMask == 0L` as early as possible.
 *   - 100% sound for BOTH SAT and UNSAT:
 *       * Every original clause is checked via an exact 8-bit truth-table gate-entailment
 *         filter; any clause not tautologically entailed by its gate is retained in checkClauses.
 *       * Every SAT witness is reconstructed and verified by `engine.verifyModel()`.
 *       * UNSAT is proven exhaustively over all 2^k assignments to the free primary inputs.
 *   - Scales linearly across CPU cores when `:threads > 1`.
 */
final class BitsliceCircuitSolver {

    static final int OP_AND  = 1; // out = in1 & in2
    static final int OP_XOR  = 2; // out = in1 ^ in2
    static final int OP_XOR3 = 3; // out = in1 ^ in2 ^ in3
    static final int OP_MAJ3 = 4; // out = (in1 & in2) | (in3 & (in1 ^ in2))
    static final int OP_OR   = 5; // out = in1 | in2

    static final int STATUS_READY    = 1;
    static final int STATUS_FALLBACK = -2;

    static final long WARMUP_CONFLICTS = 128;
    static final int MAX_BITS_SINGLE = 22; // up to 4.19M candidates (65,536 batches) on 1 thread
    static final int MAX_BITS_MULTI  = 26; // up to 67.1M candidates across threads
    static final int MIN_GATES       = 8;
    static final int MAX_CIRCUIT_VARS = 16_384;

    private static final long[] LANE_PATTERNS = {
        0xAAAAAAAAAAAAAAAAL, // bit 0: 0,1,0,1,...
        0xCCCCCCCCCCCCCCCCL, // bit 1: 0,0,1,1,...
        0xF0F0F0F0F0F0F0F0L, // bit 2
        0xFF00FF00FF00FF00L, // bit 3
        0xFFFF0000FFFF0000L, // bit 4
        0xFFFFFFFF00000000L  // bit 5
    };

    private final CdclEngine engine;

    // Compiled immutable circuit representation (shared read-only across parallel workers!)
    private int numVars;
    private int numInputs;
    private int[] inputOrigVars;      // length numInputs: CdclEngine var IDs of free primary inputs
    private int numGates;
    private int numLocalWires;        // 0=CONST(0->0L,1->-1L), 1..numInputs=inputs, 1+numInputs..=gates
    private int[] gateOrigVar;        // CdclEngine var ID for each scheduled gate
    private byte[] gateOp;
    private int[] gateIn1;            // local dual-polarity index (wireIdx<<1 | neg)
    private int[] gateIn2;
    private int[] gateIn3;
    private byte[] gateFixedSign;     // 0=free, +1=must be 1, -1=must be 0

    // Check clauses attached to stage (0 = input-only before any gate; g+1 = right after gate g)
    private int[] stageClauseOff;     // length numGates + 2
    private int[] checkClauseOff;     // CSR offset into checkClauseLits
    private int[] checkClauseLits;    // local dual-polarity indices

    // Fixed level-0 + assumption values for model reconstruction
    private byte[] fixedVal;
    private int[] origToLocalPos;     // CdclEngine var -> local positive index (w<<1), 0 if const-false, 1 if const-true

    BitsliceCircuitSolver(CdclEngine engine) {
        this.engine = engine;
    }

    static boolean shouldEngage(CdclEngine e, int nAssump) {
        if (e.bitsliceAttempted) return false;
        if (e.recordProof || e.inPortfolioWorker || e.hasConflictLimit) return false;
        if (e.hasPB || e.hasCard || e.hasBigPB || e.hasAMO || e.xorEngine.hasExplicitXors()) return false;
        if (e.numVars < 8 || e.numVars > MAX_CIRCUIT_VARS) return false;
        if ((e.statConflicts - e.startConflicts) < WARMUP_CONFLICTS) return false;
        // Require either compiler-fed gates or compact pure-CNF formula with binary gate clauses
        if (e.explicitGateCount >= MIN_GATES) return true;
        if (e.rawTseitinNoCircuit) return false;
        return e.statBinaryClauses >= 16 && e.numVars <= 3000 && e.clauseCount <= 16_000;
    }

    int solveFromEngine(int[] assumptions, int threads) {
        if (engine.inconsistent) return CdclEngine.STATUS_UNSAT;

        int maxBits = (threads > 1) ? MAX_BITS_MULTI : MAX_BITS_SINGLE;
        int buildRes = buildCircuit(assumptions, maxBits);
        if (buildRes == STATUS_FALLBACK) {
            // Engine untouched (no backtrack!), zero trajectory perturbation on non-circuits!
            return STATUS_FALLBACK;
        }
        if (engine.depth > 0) engine.backtrack(0);
        if (engine.propagate() != 0) {
            engine.inconsistent = true;
            return CdclEngine.STATUS_UNSAT;
        }
        if (buildRes == CdclEngine.STATUS_UNSAT) {
            if (assumptions.length == 0) {
                engine.inconsistent = true;
                engine.unsatCore = CdclEngine.EMPTY_INT;
            } else {
                engine.unsatCore = Arrays.copyOf(assumptions, assumptions.length);
            }
            return CdclEngine.STATUS_UNSAT;
        }

        final long totalBatches = (numInputs <= 6) ? 1L : (1L << (numInputs - 6));
        final long initMask = (numInputs >= 6) ? -1L : ((1L << (1 << numInputs)) - 1L);
        final long batchXor = (engine.phaseMode == CdclEngine.PHASE_RANDOM && totalBatches > 1L)
                ? (engine.rng.nextLong() & (totalBatches - 1L))
                : 0L;
        final int lowXor = (engine.phaseMode == CdclEngine.PHASE_RANDOM)
                ? (engine.rng.nextInt() & ((1 << Math.min(numInputs, 6)) - 1))
                : 0;

        long winBatch = -1L;
        int winLane = -1;
        boolean timedOut = false;

        if (threads > 1 && totalBatches >= 512L) {
            final int nWorkers = Math.max(2, Math.min(threads, 16));
            final long chunkSize = 256L;
            final AtomicLong nextChunk = new AtomicLong(0L);
            final AtomicBoolean stopFlag = new AtomicBoolean(false);
            final AtomicBoolean timeoutFlag = new AtomicBoolean(false);
            final AtomicReference<long[]> winnerRef = new AtomicReference<>(null);
            final AtomicReference<Throwable> workerError = new AtomicReference<>(null);
            final CountDownLatch helpersDone = new CountDownLatch(nWorkers - 1);

            final Runnable task = new Runnable() {
                @Override
                public void run() {
                    long[] wire = new long[numLocalWires * 2];
                    wire[0] = 0L;
                    wire[1] = -1L;
                    for (;;) {
                        if (stopFlag.get()) break;
                        long start = nextChunk.getAndAdd(chunkSize);
                        if (start >= totalBatches) break;
                        long end = Math.min(start + chunkSize, totalBatches);
                        if (engine.isTimeExpired()) {
                            timeoutFlag.set(true);
                            stopFlag.set(true);
                            break;
                        }
                        for (long b = start; b < end; b++) {
                            if ((b & 63L) == 0L && stopFlag.get()) return;
                            long actualB = b ^ batchXor;
                            long mask = evalBatch(wire, actualB, initMask, lowXor);
                            if (mask != 0L) {
                                int lane = Long.numberOfTrailingZeros(mask);
                                if (winnerRef.compareAndSet(null, new long[]{actualB, lane})) {
                                    stopFlag.set(true);
                                }
                                return;
                            }
                        }
                    }
                }
            };

            for (int i = 0; i < nWorkers - 1; i++) {
                ParallelPortfolio.POOL.execute(new Runnable() {
                    @Override
                    public void run() {
                        try {
                            task.run();
                        } catch (Throwable t) {
                            workerError.compareAndSet(null, t);
                            stopFlag.set(true);
                        } finally {
                            helpersDone.countDown();
                        }
                    }
                });
            }
            boolean interrupted = false;
            try {
                task.run();
            } catch (Throwable t) {
                workerError.compareAndSet(null, t);
                stopFlag.set(true);
            } finally {
                try {
                    helpersDone.await();
                } catch (InterruptedException ie) {
                    stopFlag.set(true);
                    interrupted = true;
                    Thread.currentThread().interrupt();
                }
            }

            long[] win = winnerRef.get();
            if (win != null) {
                winBatch = win[0];
                winLane = (int) win[1];
            } else if (workerError.get() != null || interrupted) {
                // Incomplete sweep (worker failure or thread interruption): never claim UNSAT!
                return STATUS_FALLBACK;
            } else if (timeoutFlag.get()) {
                timedOut = true;
            }
        } else {
            long[] wire = new long[numLocalWires * 2];
            wire[0] = 0L;
            wire[1] = -1L;
            for (long b = 0; b < totalBatches; b++) {
                if ((b & 255L) == 0L && b > 0L && engine.isTimeExpired()) {
                    timedOut = true;
                    break;
                }
                long actualB = b ^ batchXor;
                long mask = evalBatch(wire, actualB, initMask, lowXor);
                if (mask != 0L) {
                    winBatch = actualB;
                    winLane = Long.numberOfTrailingZeros(mask);
                    break;
                }
            }
        }

        if (winBatch >= 0L) {
            if (reconstructAndVerify(winBatch, winLane, lowXor)) {
                return CdclEngine.STATUS_SAT;
            }
            // Safety fallback: never return an unverified model!
            engine.backtrack(0);
            return STATUS_FALLBACK;
        }
        if (timedOut) {
            return CdclEngine.STATUS_TIMEOUT;
        }
        if (assumptions.length == 0) {
            engine.inconsistent = true;
            engine.unsatCore = CdclEngine.EMPTY_INT;
        } else {
            engine.unsatCore = Arrays.copyOf(assumptions, assumptions.length);
        }
        return CdclEngine.STATUS_UNSAT;
    }

    /**
     * Evaluate 64 candidate assignments in parallel with early-abort on fixed outputs & check clauses.
     * Returns bitmask of lanes satisfying EVERY gate output assertion and EVERY check clause.
     */
    private long evalBatch(long[] wire, long batchIdx, long initMask, int lowXor) {
        final int nIn = this.numInputs;
        final int lowN = Math.min(nIn, 6);
        for (int j = 0; j < lowN; j++) {
            long pat = LANE_PATTERNS[j];
            if (((lowXor >>> j) & 1) != 0) pat = ~pat;
            int pos = (1 + j) << 1;
            wire[pos] = pat;
            wire[pos | 1] = ~pat;
        }
        for (int j = 6; j < nIn; j++) {
            long val = (((batchIdx >>> (j - 6)) & 1L) != 0L) ? -1L : 0L;
            int pos = (1 + j) << 1;
            wire[pos] = val;
            wire[pos | 1] = ~val;
        }

        long valid = initMask;
        final int[] stOff = this.stageClauseOff;
        final int[] clOff = this.checkClauseOff;
        final int[] clLits = this.checkClauseLits;

        // Stage 0: clauses touching only primary inputs
        for (int c = stOff[0], cEnd = stOff[1]; c < cEnd; c++) {
            long cm = 0L;
            for (int k = clOff[c], kEnd = clOff[c + 1]; k < kEnd; k++) {
                cm |= wire[clLits[k]];
            }
            valid &= cm;
            if (valid == 0L) return 0L;
        }

        final int nG = this.numGates;
        final byte[] ops = this.gateOp;
        final int[] in1 = this.gateIn1;
        final int[] in2 = this.gateIn2;
        final int[] in3 = this.gateIn3;
        final byte[] fSign = this.gateFixedSign;
        int outBase = (1 + nIn) << 1;

        for (int g = 0; g < nG; g++) {
            final long a = wire[in1[g]];
            final long b = wire[in2[g]];
            final long res;
            switch (ops[g]) {
                case OP_AND:
                    res = a & b;
                    break;
                case OP_XOR:
                    res = a ^ b;
                    break;
                case OP_XOR3:
                    res = a ^ b ^ wire[in3[g]];
                    break;
                case OP_MAJ3: {
                    long c = wire[in3[g]];
                    res = (a & b) | (c & (a ^ b));
                    break;
                }
                default: // OP_OR
                    res = a | b;
                    break;
            }
            final int o = outBase + (g << 1);
            wire[o] = res;
            wire[o | 1] = ~res;

            final byte fs = fSign[g];
            if (fs != 0) {
                valid &= (fs > 0 ? res : ~res);
                if (valid == 0L) return 0L;
            }

            final int cStart = stOff[g + 1];
            final int cEnd = stOff[g + 2];
            for (int c = cStart; c < cEnd; c++) {
                long cm = 0L;
                for (int k = clOff[c], kEnd = clOff[c + 1]; k < kEnd; k++) {
                    cm |= wire[clLits[k]];
                }
                valid &= cm;
                if (valid == 0L) return 0L;
            }
        }
        return valid;
    }

    /** Full evaluation without early-abort on the winning batch to populate every wire, then verify. */
    private boolean reconstructAndVerify(long winBatch, int winLane, int lowXor) {
        long[] wire = new long[numLocalWires * 2];
        wire[0] = 0L;
        wire[1] = -1L;

        final int lowN = Math.min(numInputs, 6);
        for (int j = 0; j < lowN; j++) {
            long pat = LANE_PATTERNS[j];
            if (((lowXor >>> j) & 1) != 0) pat = ~pat;
            int pos = (1 + j) << 1;
            wire[pos] = pat;
            wire[pos | 1] = ~pat;
        }
        for (int j = 6; j < numInputs; j++) {
            long val = (((winBatch >>> (j - 6)) & 1L) != 0L) ? -1L : 0L;
            int pos = (1 + j) << 1;
            wire[pos] = val;
            wire[pos | 1] = ~val;
        }
        int outBase = (1 + numInputs) << 1;
        for (int g = 0; g < numGates; g++) {
            long a = wire[gateIn1[g]];
            long b = wire[gateIn2[g]];
            long res;
            switch (gateOp[g]) {
                case OP_AND:  res = a & b; break;
                case OP_XOR:  res = a ^ b; break;
                case OP_XOR3: res = a ^ b ^ wire[gateIn3[g]]; break;
                case OP_MAJ3: { long c = wire[gateIn3[g]]; res = (a & b) | (c & (a ^ b)); break; }
                default:      res = a | b; break;
            }
            int o = outBase + (g << 1);
            wire[o] = res;
            wire[o | 1] = ~res;
        }

        // Write full assignment back into engine!
        for (int v = 1; v <= numVars; v++) {
            int pos = v << 1;
            if (engine.val[pos] != 0) continue;
            boolean bitVal;
            if (fixedVal[pos] != 0) {
                bitVal = (fixedVal[pos] > 0);
            } else {
                int localPos = origToLocalPos[v];
                bitVal = ((wire[localPos] >>> winLane) & 1L) != 0L;
            }
            engine.pushLookaheadDecision(bitVal ? pos : (pos | 1));
        }
        return engine.verifyModel();
    }

    // -----------------------------------------------------------------------
    // Circuit Construction, Tseitin Recovery & Exact Gate-Clause Filtering
    // -----------------------------------------------------------------------

    private int buildCircuit(int[] assumptions, int maxBits) {
        this.numVars = engine.numVars;
        int maxLit = 2 * numVars + 1;

        // 1. Copy ONLY level-0 values from engine (so engine.depth need not be touched if we fall back!)
        this.fixedVal = new byte[maxLit + 2];
        for (int v = 1; v <= numVars; v++) {
            int pos = v << 1;
            byte vv = engine.val[pos];
            if (vv != 0 && engine.level[v] == 0) {
                fixedVal[pos] = vv;
                fixedVal[pos | 1] = (byte) -vv;
            }
        }
        int[] propQ = new int[numVars + 4];
        int qHead = 0, qTail = 0;
        for (int a : assumptions) {
            if (a < 2 || a > maxLit) return STATUS_FALLBACK;
            if (fixedVal[a] < 0) return CdclEngine.STATUS_UNSAT;
            if (fixedVal[a] == 0) {
                fixedVal[a] = 1;
                fixedVal[a ^ 1] = -1;
                propQ[qTail++] = a;
            }
        }
        // Lightweight unit propagation over binWatches + arena clauses for assumptions
        if (qTail > 0) {
            while (qHead < qTail) {
                int p = propQ[qHead++];
                int blen = engine.binLen[p];
                if (blen > 0) {
                    int[] bw = engine.binWatches[p];
                    for (int i = 0; i < blen; i++) {
                        int q = bw[i];
                        if (fixedVal[q] < 0) return CdclEngine.STATUS_UNSAT;
                        if (fixedVal[q] == 0) {
                            fixedVal[q] = 1;
                            fixedVal[q ^ 1] = -1;
                            propQ[qTail++] = q;
                        }
                    }
                }
            }
        }

        // 2. Collect raw gates (compiler-fed if present, else linear-time Tseitin extraction)
        int rawCount = 0;
        int[] rawOp;
        int[] rawOut; // var ID
        int[] rawA;   // engine internal lit
        int[] rawB;
        int[] rawC;

        if (engine.explicitGateCount >= MIN_GATES) {
            rawCount = engine.explicitGateCount;
            rawOp = new int[rawCount];
            rawOut = new int[rawCount];
            rawA = new int[rawCount];
            rawB = new int[rawCount];
            rawC = new int[rawCount];
            int[] eg = engine.explicitGates;
            for (int i = 0; i < rawCount; i++) {
                int base = i * 5;
                int op = eg[base];
                int outLit = eg[base + 1];
                int inA = eg[base + 2];
                int inB = eg[base + 3];
                int inC = eg[base + 4];
                if (outLit < 2 || inA < 2 || inB < 2) return STATUS_FALLBACK;
                if ((op == OP_XOR3 || op == OP_MAJ3) && inC < 2) return STATUS_FALLBACK;
                // Normalize negated gate outputs (~y = op(a,b,c) <=> y = ~op(a,b,c)) via De Morgan / duality
                if ((outLit & 1) == 1) {
                    switch (op) {
                        case OP_AND:  op = OP_OR;  inA ^= 1; inB ^= 1; break;
                        case OP_OR:   op = OP_AND; inA ^= 1; inB ^= 1; break;
                        case OP_XOR:  inA ^= 1; break;
                        case OP_XOR3: inA ^= 1; break;
                        case OP_MAJ3: inA ^= 1; inB ^= 1; inC ^= 1; break;
                        default: return STATUS_FALLBACK;
                    }
                } else if (op < OP_AND || op > OP_OR) {
                    return STATUS_FALLBACK;
                }
                rawOp[i]  = op;
                rawOut[i] = outLit >>> 1;
                rawA[i]   = inA;
                rawB[i]   = inB;
                rawC[i]   = inC;
            }
        } else {
            // Tseitin gate extraction from raw CNF (AND, OR, XOR2)
            int cap = Math.max(64, numVars);
            rawOp = new int[cap];
            rawOut = new int[cap];
            rawA = new int[cap];
            rawB = new int[cap];
            rawC = new int[cap];
            rawCount = extractTseitinGates(rawOp, rawOut, rawA, rawB, rawC);
            if (rawCount < MIN_GATES) {
                engine.rawTseitinNoCircuit = true;
                return STATUS_FALLBACK;
            }
        }

        // 3. Build acyclic topological gate ordering (Kahn's algorithm)
        // Map each variable -> raw gate index defining it (first definition wins)
        int[] varRawGate = new int[numVars + 1];
        Arrays.fill(varRawGate, -1);
        for (int i = 0; i < rawCount; i++) {
            int ov = rawOut[i];
            if (ov >= 1 && ov <= numVars && varRawGate[ov] < 0) {
                varRawGate[ov] = i;
            }
        }

        // Compute in-degrees among candidate gates (only unassigned non-self inputs)
        int[] inDeg = new int[rawCount];
        // Adjacency list: input var -> list of raw gates depending on it
        int[] depDeg = new int[numVars + 2];
        for (int i = 0; i < rawCount; i++) {
            int ov = rawOut[i];
            if (ov < 1 || ov > numVars || varRawGate[ov] != i) { inDeg[i] = -1; continue; }
            int va = rawA[i] >>> 1;
            int vb = rawB[i] >>> 1;
            int vc = (rawC[i] >= 2) ? (rawC[i] >>> 1) : 0;
            if (va == ov || vb == ov || vc == ov) { inDeg[i] = -1; continue; }
            int d = 0;
            if (fixedVal[va << 1] == 0 && varRawGate[va] >= 0) { depDeg[va]++; d++; }
            if (vb != va && fixedVal[vb << 1] == 0 && varRawGate[vb] >= 0) { depDeg[vb]++; d++; }
            if (vc > 0 && vc != va && vc != vb && fixedVal[vc << 1] == 0 && varRawGate[vc] >= 0) { depDeg[vc]++; d++; }
            inDeg[i] = d;
        }
        int[] depOff = new int[numVars + 2];
        for (int v = 1; v <= numVars; v++) depOff[v + 1] = depOff[v] + depDeg[v];
        int[] depAdj = new int[depOff[numVars + 1]];
        int[] cur = Arrays.copyOf(depOff, numVars + 2);
        for (int i = 0; i < rawCount; i++) {
            if (inDeg[i] < 0) continue;
            int va = rawA[i] >>> 1;
            int vb = rawB[i] >>> 1;
            int vc = (rawC[i] >= 2) ? (rawC[i] >>> 1) : 0;
            if (fixedVal[va << 1] == 0 && varRawGate[va] >= 0) depAdj[cur[va]++] = i;
            if (vb != va && fixedVal[vb << 1] == 0 && varRawGate[vb] >= 0) depAdj[cur[vb]++] = i;
            if (vc > 0 && vc != va && vc != vb && fixedVal[vc << 1] == 0 && varRawGate[vc] >= 0) depAdj[cur[vc]++] = i;
        }

        int[] topoRaw = new int[rawCount];
        int topoLen = 0;
        int qh = 0;
        for (int i = 0; i < rawCount; i++) {
            if (inDeg[i] == 0) topoRaw[topoLen++] = i;
        }
        while (qh < topoLen) {
            int gi = topoRaw[qh++];
            int ov = rawOut[gi];
            for (int e = depOff[ov], eEnd = depOff[ov + 1]; e < eEnd; e++) {
                int depG = depAdj[e];
                if (--inDeg[depG] == 0) {
                    topoRaw[topoLen++] = depG;
                }
            }
        }

        if (topoLen < MIN_GATES) {
            if (engine.explicitGateCount < MIN_GATES) engine.rawTseitinNoCircuit = true;
            return STATUS_FALLBACK;
        }

        // Mark accepted acyclic gate outputs
        int[] acceptedGateOfVar = new int[numVars + 1];
        Arrays.fill(acceptedGateOfVar, -1);
        for (int t = 0; t < topoLen; t++) {
            int gi = topoRaw[t];
            acceptedGateOfVar[rawOut[gi]] = gi;
        }

        // 4. Identify free primary inputs: every unassigned variable NOT defined by an accepted gate
        int[] inputs = new int[numVars];
        int nIn = 0;
        for (int v = 1; v <= numVars; v++) {
            if (fixedVal[v << 1] == 0 && acceptedGateOfVar[v] < 0) {
                inputs[nIn++] = v;
            }
        }
        if (nIn > maxBits) {
            return STATUS_FALLBACK;
        }

        // 5. Reorder accepted gates in constrained-output-first DFS post-order!
        // Gates feeding fixed outputs get evaluated FIRST so validMask aborts as early as possible.
        int[] schedRaw = new int[topoLen];
        int schedLen = 0;
        byte[] visited = new byte[rawCount]; // 0=unvisited, 1=visiting, 2=done
        int[] dfsStack = new int[topoLen + 4];
        int[] dfsPhase = new int[topoLen + 4];

        // First schedule cones of fixed-output gates, then any remaining gates
        for (int pass = 0; pass < 2; pass++) {
            for (int t = 0; t < topoLen; t++) {
                int rootG = topoRaw[t];
                if (visited[rootG] != 0) continue;
                if (pass == 0 && fixedVal[rawOut[rootG] << 1] == 0) continue;

                int sp = 0;
                dfsStack[sp] = rootG;
                dfsPhase[sp] = 0;
                sp++;
                visited[rootG] = 1;

                while (sp > 0) {
                    int g = dfsStack[sp - 1];
                    int ph = dfsPhase[sp - 1]++;
                    int childLit = (ph == 0) ? rawA[g] : (ph == 1 ? rawB[g] : (ph == 2 ? rawC[g] : 0));
                    if (ph < 3) {
                        if (childLit >= 2) {
                            int cv = childLit >>> 1;
                            if (fixedVal[cv << 1] == 0) {
                                int cg = acceptedGateOfVar[cv];
                                if (cg >= 0 && visited[cg] == 0) {
                                    visited[cg] = 1;
                                    dfsStack[sp] = cg;
                                    dfsPhase[sp] = 0;
                                    sp++;
                                }
                            }
                        }
                    } else {
                        sp--;
                        visited[g] = 2;
                        schedRaw[schedLen++] = g;
                    }
                }
            }
        }

        // 6. Assign local wire indices:
        //    wire 0 => constant (pos=0 -> 0L, neg=1 -> -1L)
        //    wire 1..nIn => free primary inputs
        //    wire (1+nIn)..(1+nIn+schedLen-1) => scheduled gates
        this.numInputs = nIn;
        this.inputOrigVars = Arrays.copyOf(inputs, nIn);
        this.numGates = schedLen;
        this.numLocalWires = 1 + nIn + schedLen;
        this.origToLocalPos = new int[numVars + 1];
        int[] varStage = new int[numVars + 1]; // 0 for constants/inputs, g+1 for scheduled gate g

        for (int v = 1; v <= numVars; v++) {
            byte fv = fixedVal[v << 1];
            if (fv > 0) origToLocalPos[v] = 1;      // TRUE -> wire[1] = -1L
            else if (fv < 0) origToLocalPos[v] = 0; // FALSE -> wire[0] = 0L
        }
        for (int j = 0; j < nIn; j++) {
            origToLocalPos[inputs[j]] = (1 + j) << 1;
            varStage[inputs[j]] = 0;
        }

        this.gateOrigVar = new int[schedLen];
        this.gateOp = new byte[schedLen];
        this.gateIn1 = new int[schedLen];
        this.gateIn2 = new int[schedLen];
        this.gateIn3 = new int[schedLen];
        this.gateFixedSign = new byte[schedLen];

        // Map each scheduled gate output wire (note: even if fixedVal[ov] != 0, we still compute
        // the gate to enforce the fixed-output assertion, while its downstream dependents can read
        // the constant OR the gate wire; reading the constant is identical on all valid lanes!)
        int[] gateLocalOutPos = new int[schedLen];
        for (int g = 0; g < schedLen; g++) {
            int gi = schedRaw[g];
            int ov = rawOut[gi];
            int lpos = (1 + nIn + g) << 1;
            gateOrigVar[g] = ov;
            gateLocalOutPos[g] = lpos;
            gateOp[g] = (byte) rawOp[gi];
            gateFixedSign[g] = fixedVal[ov << 1];
            if (fixedVal[ov << 1] == 0) {
                origToLocalPos[ov] = lpos;
                varStage[ov] = g + 1;
            }
        }
        for (int g = 0; g < schedLen; g++) {
            int gi = schedRaw[g];
            gateIn1[g] = mapLitToLocal(rawA[gi]);
            gateIn2[g] = mapLitToLocal(rawB[gi]);
            gateIn3[g] = (rawC[gi] >= 2) ? mapLitToLocal(rawC[gi]) : 0;
        }

        // 7. Collect ALL non-gate-entailed clauses (both binary & arena clauses) and attach to max stage!
        int[] tmpStage = new int[256];
        int[] tmpOff = new int[257];
        int[] tmpLits = new int[1024];
        int checkCount = 0;
        int checkLitsUsed = 0;
        int[] clScratch = new int[64];

        // 7a. Binary clauses (~p | q) for (p^1) < q
        for (int p = 2; p <= maxLit; p++) {
            int blen = engine.binLen[p];
            if (blen == 0) continue;
            int a = p ^ 1;
            int[] bw = engine.binWatches[p];
            for (int i = 0; i < blen; i++) {
                int b = bw[i];
                if (a >= b) continue;
                byte va = fixedVal[a], vb = fixedVal[b];
                if (va > 0 || vb > 0) continue;
                if (va < 0 && vb < 0) return CdclEngine.STATUS_UNSAT;
                clScratch[0] = a;
                clScratch[1] = b;
                if (isEntailedBySingleGate(clScratch, 2, acceptedGateOfVar, rawOp, rawOut, rawA, rawB, rawC)) {
                    continue;
                }
                int stage = 0;
                int kept = 0;
                if (va == 0) {
                    int st = varStage[a >>> 1];
                    if (st > stage) stage = st;
                    clScratch[kept++] = mapLitToLocal(a);
                }
                if (vb == 0) {
                    int st = varStage[b >>> 1];
                    if (st > stage) stage = st;
                    clScratch[kept++] = mapLitToLocal(b);
                }
                if (kept == 0) return CdclEngine.STATUS_UNSAT;
                if (checkCount == tmpStage.length) {
                    tmpStage = Arrays.copyOf(tmpStage, checkCount * 2);
                    tmpOff = Arrays.copyOf(tmpOff, checkCount * 2 + 1);
                }
                if (checkLitsUsed + kept > tmpLits.length) {
                    tmpLits = Arrays.copyOf(tmpLits, Math.max(checkLitsUsed + kept, tmpLits.length * 2));
                }
                tmpStage[checkCount] = stage;
                tmpOff[checkCount] = checkLitsUsed;
                for (int k = 0; k < kept; k++) tmpLits[checkLitsUsed++] = clScratch[k];
                checkCount++;
                tmpOff[checkCount] = checkLitsUsed;
            }
        }

        // 7b. Irredundant arena clauses
        final int[] arena = engine.arena;
        for (int i = 0; i < engine.clauseCount; i++) {
            int cref = engine.clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0 || (hdr0 & 0x10000000) != 0) continue; // skip deleted & learned (irredundant suffices!)
            int clen = hdr0 & 0x0FFFFFFF;
            int base = cref + 2;
            if (clScratch.length < clen) clScratch = new int[clen * 2];
            boolean sat = false;
            for (int k = 0; k < clen; k++) {
                int l = arena[base + k];
                if (fixedVal[l] > 0) { sat = true; break; }
                clScratch[k] = l;
            }
            if (sat) continue;
            if (clen <= 4 && isEntailedBySingleGate(clScratch, clen, acceptedGateOfVar, rawOp, rawOut, rawA, rawB, rawC)) {
                continue;
            }
            int stage = 0;
            int kept = 0;
            for (int k = 0; k < clen; k++) {
                int l = clScratch[k];
                if (fixedVal[l] < 0) continue;
                int st = varStage[l >>> 1];
                if (st > stage) stage = st;
                clScratch[kept++] = mapLitToLocal(l);
            }
            if (kept == 0) return CdclEngine.STATUS_UNSAT;
            if (checkCount == tmpStage.length) {
                tmpStage = Arrays.copyOf(tmpStage, checkCount * 2);
                tmpOff = Arrays.copyOf(tmpOff, checkCount * 2 + 1);
            }
            if (checkLitsUsed + kept > tmpLits.length) {
                tmpLits = Arrays.copyOf(tmpLits, Math.max(checkLitsUsed + kept, tmpLits.length * 2));
            }
            tmpStage[checkCount] = stage;
            tmpOff[checkCount] = checkLitsUsed;
            for (int k = 0; k < kept; k++) tmpLits[checkLitsUsed++] = clScratch[k];
            checkCount++;
            tmpOff[checkCount] = checkLitsUsed;
        }

        // 8. Bucket-sort check clauses by stage (0 .. numGates) into CSR
        int nStages = schedLen + 1;
        int[] stCnt = new int[nStages + 1];
        for (int c = 0; c < checkCount; c++) stCnt[tmpStage[c] + 1]++;
        for (int s = 1; s <= nStages; s++) stCnt[s] += stCnt[s - 1];
        this.stageClauseOff = stCnt;

        int[] stCur = Arrays.copyOf(stCnt, nStages + 1);
        int[] orderedClauseIdx = new int[checkCount];
        for (int c = 0; c < checkCount; c++) {
            orderedClauseIdx[stCur[tmpStage[c]]++] = c;
        }
        this.checkClauseOff = new int[checkCount + 1];
        this.checkClauseLits = new int[checkLitsUsed];
        int pos = 0;
        for (int i = 0; i < checkCount; i++) {
            int origC = orderedClauseIdx[i];
            int s0 = tmpOff[origC], s1 = tmpOff[origC + 1];
            checkClauseOff[i] = pos;
            for (int k = s0; k < s1; k++) checkClauseLits[pos++] = tmpLits[k];
        }
        checkClauseOff[checkCount] = pos;

        return STATUS_READY; // ready to sweep!
    }

    private int mapLitToLocal(int engineLit) {
        int v = engineLit >>> 1;
        int lp = origToLocalPos[v];
        return ((engineLit & 1) == 0) ? lp : (lp ^ 1);
    }

    /**
     * Exact 8-bit truth-table check: returns true iff clause cl[0..len-1] is tautologically
     * implied by ONE accepted gate definition `y <=> op(in1, in2, in3)`.
     */
    private static boolean isEntailedBySingleGate(int[] cl, int len, int[] acceptedGateOfVar,
                                                  int[] rawOp, int[] rawOut, int[] rawA, int[] rawB, int[] rawC) {
        for (int i = 0; i < len; i++) {
            int ov = cl[i] >>> 1;
            int gi = acceptedGateOfVar[ov];
            if (gi < 0) continue;
            int op = rawOp[gi];
            int a = rawA[gi], b = rawB[gi], c = rawC[gi];
            int va = a >>> 1, vb = b >>> 1, vc = (c >= 2) ? (c >>> 1) : 0;
            if (va == vb || (vc > 0 && (vc == va || vc == vb))) continue;

            // Every literal in cl must belong to {ov, va, vb, vc}
            boolean allIn = true;
            for (int k = 0; k < len; k++) {
                int w = cl[k] >>> 1;
                if (w != ov && w != va && w != vb && (vc == 0 || w != vc)) {
                    allIn = false;
                    break;
                }
            }
            if (!allIn) continue;

            int nRows = (vc > 0) ? 8 : 4;
            boolean entailed = true;
            for (int row = 0; row < nRows; row++) {
                boolean bitVa = (row & 1) != 0;
                boolean bitVb = (row & 2) != 0;
                boolean bitVc = (row & 4) != 0;
                boolean la = ((a & 1) == 0) ? bitVa : !bitVa;
                boolean lb = ((b & 1) == 0) ? bitVb : !bitVb;
                boolean lc = (vc > 0) && (((c & 1) == 0) ? bitVc : !bitVc);
                boolean outBit;
                switch (op) {
                    case OP_AND:  outBit = la & lb; break;
                    case OP_XOR:  outBit = la ^ lb; break;
                    case OP_XOR3: outBit = la ^ lb ^ lc; break;
                    case OP_MAJ3: outBit = (la & lb) | (lc & (la ^ lb)); break;
                    default:      outBit = la | lb; break;
                }
                boolean clSat = false;
                for (int k = 0; k < len; k++) {
                    int lit = cl[k];
                    int w = lit >>> 1;
                    boolean wv = (w == ov) ? outBit : (w == va ? bitVa : (w == vb ? bitVb : bitVc));
                    if (((lit & 1) == 0) ? wv : !wv) {
                        clSat = true;
                        break;
                    }
                }
                if (!clSat) { entailed = false; break; }
            }
            if (entailed) return true;
        }
        return false;
    }

    /**
     * Linear-time Tseitin gate recovery from raw CNF (AND, OR, XOR2) when no compiler gates were passed.
     */
    private int extractTseitinGates(int[] outOp, int[] outVar, int[] outA, int[] outB, int[] outC) {
        final int nv = this.numVars;
        final int maxLit = 2 * nv + 1;
        final int[] arena = engine.arena;

        // Build fast lookup for binary implications (~u | w) via binWatches[u]
        boolean[] hasBin = new boolean[maxLit + 2];
        for (int p = 2; p <= maxLit; p++) {
            int bl = engine.binLen[p];
            if (bl >= 2 && bl <= 32) hasBin[p] = true;
        }

        // Index ternary irredundant clauses by variable for quick AND/OR/XOR detection
        int count = 0;
        boolean[] defined = new boolean[nv + 1];
        int ternVisited = 0;

        // Pass 1: Detect AND/OR gates: ternary (y | ~a | ~b) + binaries (~y | a) and (~y | b)
        for (int i = 0; i < engine.clauseCount && count < outOp.length; i++) {
            if ((i & 511) == 0 && engine.isTimeExpired()) return 0;
            int cref = engine.clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0 || (hdr0 & 0x10000000) != 0) continue;
            if ((hdr0 & 0x0FFFFFFF) != 3) continue;
            int l0 = arena[cref + 2], l1 = arena[cref + 3], l2 = arena[cref + 4];
            if (fixedVal[l0] != 0 || fixedVal[l1] != 0 || fixedVal[l2] != 0) continue;
            ternVisited++;
            // Fast bailout on dense non-circuit CNF (e.g. quasigroups/graph-coloring)
            if (ternVisited == 512 && count == 0 && engine.clauseCount > 2048) return 0;

            // Try each literal as the gate output y
            for (int slot = 0; slot < 3; slot++) {
                int y = (slot == 0) ? l0 : (slot == 1 ? l1 : l2);
                int yv = y >>> 1;
                if (defined[yv] || !hasBin[y]) continue;
                int a = ((slot == 0) ? l1 : l0) ^ 1;
                int b = ((slot == 2) ? l1 : l2) ^ 1;
                // Check if binWatches[y] contains both a and b (meaning (~y|a) and (~y|b))
                int blen = engine.binLen[y];
                int[] bw = engine.binWatches[y];
                boolean hasA = false, hasB = false;
                for (int j = 0; j < blen; j++) {
                    int q = bw[j];
                    if (q == a) hasA = true;
                    else if (q == b) hasB = true;
                    if (hasA && hasB) break;
                }
                if (hasA && hasB) {
                    defined[yv] = true;
                    outVar[count] = yv;
                    if ((y & 1) == 0) {
                        // y_pos <=> a & b
                        outOp[count] = OP_AND;
                        outA[count] = a;
                        outB[count] = b;
                    } else {
                        // ~y_pos <=> a & b  <=>  y_pos <=> (~a) | (~b)
                        outOp[count] = OP_OR;
                        outA[count] = a ^ 1;
                        outB[count] = b ^ 1;
                    }
                    outC[count] = 0;
                    count++;
                    break;
                }
            }
        }

        // If all output gate slots are already filled by Pass 1, skip Pass 2 immediately!
        if (count >= outOp.length) return count;

        // Pass 2: Detect 3-var XOR blocks (dynamically sized open-addressed table so it can never fill/spin!)
        if (count == 0 && ternVisited > 4096) return 0;
        int tCap = 64;
        int minCap = Math.min(32_768, Math.max(64, ternVisited * 2));
        while (tCap < minCap) tCap <<= 1;
        long[] hKey = new long[tCap];
        byte[] hMask = new byte[tCap];
        int maskMod = tCap - 1;
        int hUsed = 0;
        for (int i = 0; i < engine.clauseCount; i++) {
            if ((i & 511) == 0 && engine.isTimeExpired()) return 0;
            int cref = engine.clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0 || (hdr0 & 0x10000000) != 0) continue;
            if ((hdr0 & 0x0FFFFFFF) != 3) continue;
            int l0 = arena[cref + 2], l1 = arena[cref + 3], l2 = arena[cref + 4];
            if (fixedVal[l0] != 0 || fixedVal[l1] != 0 || fixedVal[l2] != 0) continue;
            int v0 = l0 >>> 1, v1 = l1 >>> 1, v2 = l2 >>> 1;
            int p0 = l0 & 1, p1 = l1 & 1, p2 = l2 & 1;
            if (v0 > v1) { int t = v0; v0 = v1; v1 = t; t = p0; p0 = p1; p1 = t; }
            if (v1 > v2) { int t = v1; v1 = v2; v2 = t; t = p1; p1 = p2; p2 = t; }
            if (v0 > v1) { int t = v0; v0 = v1; v1 = t; t = p0; p0 = p1; p1 = t; }
            if (v2 >= (1 << 20)) continue;
            long key = ((long) v0 << 40) | ((long) v1 << 20) | v2;
            int bit = 1 << ((p0 << 2) | (p1 << 1) | p2);
            // Grow before load factor exceeds 50% so linear probing always terminates quickly
            if (hUsed * 2 >= tCap) {
                int newCap = tCap << 1;
                long[] nKey = new long[newCap];
                byte[] nMask = new byte[newCap];
                int nMod = newCap - 1;
                for (int s = 0; s < tCap; s++) {
                    long ek = hKey[s];
                    if (ek == 0L) continue;
                    int ns = (int) ((ek * 0x9E3779B97F4A7C15L) >>> 32) & nMod;
                    while (nKey[ns] != 0L) ns = (ns + 1) & nMod;
                    nKey[ns] = ek;
                    nMask[ns] = hMask[s];
                }
                hKey = nKey;
                hMask = nMask;
                tCap = newCap;
                maskMod = nMod;
            }
            int slot = (int) ((key * 0x9E3779B97F4A7C15L) >>> 32) & maskMod;
            while (hKey[slot] != 0L && hKey[slot] != key) slot = (slot + 1) & maskMod;
            if (hKey[slot] == 0L) {
                hKey[slot] = key;
                hUsed++;
            }
            hMask[slot] |= (byte) bit;
        }
        // Complete even parity mask: 0b01101001 = 0x69; odd parity mask: 0b10010110 = 0x96
        for (int s = 0; s < tCap && count < outOp.length; s++) {
            long key = hKey[s];
            if (key == 0L) continue;
            int m = hMask[s] & 0xFF;
            if (m != 0x69 && m != 0x96) continue;
            int v0 = (int) (key >>> 40);
            int v1 = (int) ((key >>> 20) & 0xFFFFFL);
            int v2 = (int) (key & 0xFFFFFL);
            // Pick highest-numbered undefined variable (Tseitin aux vars usually allocated after inputs!)
            int ov = !defined[v2] ? v2 : (!defined[v1] ? v1 : (!defined[v0] ? v0 : 0));
            if (ov == 0) continue;
            int a = (ov == v2) ? (v0 << 1) : (ov == v1 ? (v0 << 1) : (v1 << 1));
            int b = (ov == v2) ? (v1 << 1) : (ov == v1 ? (v2 << 1) : (v2 << 1));
            // Check parity sign: for mask 0x69, (p0^p1^p2 == 0) clauses are present => ov ^ a ^ b == 1 (odd);
            // wait: clause (l0|l1|l2) forbids (~l0 & ~l1 & ~l2).
            // For p=(0,0,0) bit 0 = 0x01: clause (v0|v1|v2) forbids (0,0,0) -> sum is odd (v0^v1^v2 = 1) => v2 = ~(v0^v1)!
            // So m == 0x69 (includes bit 0) => v0^v1^v2 == 1 => ov = a ^ (~b); m == 0x96 => v0^v1^v2 == 0 => ov = a ^ b!
            defined[ov] = true;
            outOp[count] = OP_XOR;
            outVar[count] = ov;
            outA[count] = a;
            outB[count] = (m == 0x69) ? (b ^ 1) : b;
            outC[count] = 0;
            count++;
        }
        return count;
    }
}
