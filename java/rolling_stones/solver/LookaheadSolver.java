package rolling_stones.solver;

import java.util.Arrays;

/**
 * Dedicated L1-cache-hot Lookahead SAT Solver (Knuth Algorithm L / Heule march_cu style)
 * invoked automatically by CdclEngine when a compact, high-LBD pure-CNF core is detected.
 *
 * Key design (zero heap allocations during search, zero watch-list rewriting, zero undo!):
 *   - Inline CSR ternary clause store: for each literal f, occ3Pairs[occ3Off[f]..occ3Off[f+1]]
 *     stores contiguous (other1, other2) pairs for every 3-clause containing f!
 *     Propagation, conflict detection, AND exact newly-created-binary scoring run in one
 *     sequential L1-cache scan with zero indirection and zero backtrack undo.
 *   - Inline binary implication lists binAdj[p] (including learned level-0 binaries).
 *   - Optional long-clause (len >= 4) CSR support so arbitrary k-SAT / general CNF is 100% exact.
 *   - Heule's weighted E_diff heuristic (new binary clause (x|y) scored by h[x] + h[y]),
 *     binary-weighted pre-selection, failed-literal fixpoint propagation, necessary assignments
 *     (windfalls: literals implied by BOTH v and ~v), pure-literal elimination, and
 *     March balanced product branching score (w_pos + 1) * (w_neg + 1).
 *   - Explicit iterative DFS stack (no Java recursion overflow).
 */
final class LookaheadSolver {

    static final int MAX_ACTIVE_VARS  = 380;
    static final int MAX_IRRED_CLAUSES = 4000;
    static final double MIN_HIGH_LBD  = 6.5;
    static final long WARMUP_CONFLICTS = 250;
    static final long MAX_LA_CONFLICTS = 35_000; // graceful fallback to CDCL if chronological search stalls!
    static final int STATUS_FALLBACK = -2;

    private final CdclEngine engine;

    // Compact problem representation (indexed by CdclEngine internal literals 2 .. 2*numVars+1)
    private int numVars;
    private int maxLit;
    private byte[] val;
    private int[] trail;
    private int trailEnd;
    private int qhead;

    // Binary implications: when p becomes TRUE, all q in binAdj[binOff[p]..binOff[p+1]] must be TRUE
    private int[] binOff;
    private int[] binAdj;

    // Ternary clauses inline CSR: when f = p^1 becomes FALSE, scan pairs (x, y) in occ3Pairs[occ3Off[f]..occ3Off[f+1]]
    private int[] occ3Off;
    private int[] occ3Pairs;

    // Clauses of length >= 4 (only touched if hasLong == true)
    private boolean hasLong;
    private int[] longLits;      // flat [len, l0, l1, ..., len, ...]
    private int[] occLongOff;
    private int[] occLongRefs;   // offsets into longLits

    // Immutable flat clause lists (shared zero-copy across parallel workers) for Reversible Sparse Sets
    private int totalBin;
    private int[] clBin;         // flat [a0, b0, a1, b1, ...]
    private int totalC3;
    private int[] cl3;           // flat [a0, b0, c0, ...]
    private int totalLong;
    private int[] clLongOff;     // offsets into longLits

    // Per-worker Reversible Sparse Sets (Knuth DLX / MiniCP O(1) swap-remove & O(1) backtrack!)
    private int[] activeBin;
    private int activeBinSize;
    private int[] activeC3;
    private int activeC3Size;
    private int[] activeLong;
    private int activeLongSize;
    private int[] activeVars;
    private int activeVarSize;

    // Per-node lookahead heuristic arrays
    private int[] binCnt;        // active binary occurrences per lit
    private int[] ternCnt;       // active ternary occurrences per lit
    private double[] litH;       // Heule literal weight h[lit] for newly created binaries
    private long[] candKeys;     // pre-selection sort buffer
    private int[] posStamp;      // windfall detection stamp array
    private int posTick = 0;
    private int[] windfalls;

    // Explicit iterative DFS frame stack (depth <= numVars + 2)
    private int[] frameTrail;      // trailEnd saved before branching on frameLit
    private int[] frameLit;        // first chosen literal; on backtrack we force frameLit^1!
    private int[] frameActiveBin;  // Reversible Sparse Set checkpoints (O(1) undo!)
    private int[] frameActiveC3;
    private int[] frameActiveLong;
    private int[] frameActiveVars;

    // Budgets & counters
    private long nodes = 0;
    private long conflicts = 0;
    private long propagations = 0;
    private boolean abortedFallback = false;
    private java.util.concurrent.atomic.AtomicBoolean externalStop = null;

    LookaheadSolver(CdclEngine engine) {
        this.engine = engine;
    }

    /** Lightweight worker constructor sharing immutable CSR arrays read-only (zero array copy!). */
    private LookaheadSolver(LookaheadSolver parent, java.util.concurrent.atomic.AtomicBoolean externalStop) {
        this.engine = parent.engine;
        this.numVars = parent.numVars;
        this.maxLit = parent.maxLit;
        this.binOff = parent.binOff;
        this.binAdj = parent.binAdj;
        this.occ3Off = parent.occ3Off;
        this.occ3Pairs = parent.occ3Pairs;
        this.hasLong = parent.hasLong;
        this.longLits = parent.longLits;
        this.occLongOff = parent.occLongOff;
        this.occLongRefs = parent.occLongRefs;
        this.totalBin = parent.totalBin;
        this.clBin = parent.clBin;
        this.totalC3 = parent.totalC3;
        this.cl3 = parent.cl3;
        this.totalLong = parent.totalLong;
        this.clLongOff = parent.clLongOff;
        this.externalStop = externalStop;

        this.val = new byte[maxLit + 2];
        this.trail = new int[numVars + 4];
        this.binCnt = new int[maxLit + 2];
        this.ternCnt = new int[maxLit + 2];
        this.litH = new double[maxLit + 2];
        this.candKeys = new long[numVars + 4];
        this.posStamp = new int[maxLit + 2];
        this.windfalls = new int[numVars + 4];
        this.frameTrail = new int[numVars + 8];
        this.frameLit = new int[numVars + 8];
        this.frameActiveBin = new int[numVars + 8];
        this.frameActiveC3 = new int[numVars + 8];
        this.frameActiveLong = new int[numVars + 8];
        this.frameActiveVars = new int[numVars + 8];
        initSparseSets();
    }

    /** Check whether the current formula qualifies as a compact high-LBD pure-CNF core. */
    static boolean shouldEngage(CdclEngine e, int nAssump) {
        if (e.lookaheadAttempted || e.hasConflictLimit) return false;
        if (nAssump != 0 || e.hasPB || e.hasCard || e.hasBigPB || e.hasAMO || e.xorEngine.active) {
            return false;
        }
        if (e.cuttingPlanes.hasMinedAmos && !e.cuttingPlanes.minedAmoCutsDisabled) {
            return false;
        }
        if (e.numVars < 32 || e.numVars > MAX_ACTIVE_VARS) return false;
        if (e.irredundantClauseCount < 64 || e.irredundantClauseCount > MAX_IRRED_CLAUSES) return false;
        if (e.statConflicts < WARMUP_CONFLICTS) return false;
        if (e.getSlowLbdEma() < MIN_HIGH_LBD) return false;
        return true;
    }

    /**
     * Build the compact cache-hot representation from CdclEngine at depth 0 and solve completely!
     * Returns CdclEngine.STATUS_SAT, STATUS_UNSAT, or STATUS_TIMEOUT.
     * On STATUS_SAT, writes the verified assignment directly back into engine.val[]!
     */
    int solveFromEngine() {
        return solveFromEngine(1);
    }

    int solveFromEngine(int threads) {
        if (engine.depth > 0) engine.backtrack(0);
        if (engine.inconsistent) return CdclEngine.STATUS_UNSAT;
        if (engine.propagate() != 0) {
            engine.inconsistent = true;
            return CdclEngine.STATUS_UNSAT;
        }

        if (!buildFromEngine()) {
            if (abortedFallback) return STATUS_FALLBACK;
            engine.inconsistent = true;
            return CdclEngine.STATUS_UNSAT;
        }

        if (threads > 1 && !engine.hasConflictLimit) {
            return solveParallel(threads);
        }

        int status = runSearch();

        // Transfer honest statistics back to CdclEngine
        engine.statDecisions += nodes;
        engine.statConflicts += conflicts;
        engine.statPropagations += propagations;

        if (status == STATUS_FALLBACK) {
            return STATUS_FALLBACK;
        }

        if (status == CdclEngine.STATUS_UNSAT) {
            engine.inconsistent = true;
            return CdclEngine.STATUS_UNSAT;
        }
        if (status == CdclEngine.STATUS_SAT) {
            writeModelToEngine(this.val);
            return CdclEngine.STATUS_SAT;
        }
        return CdclEngine.STATUS_TIMEOUT;
    }

    private void writeModelToEngine(byte[] modelVal) {
        for (int v = 1; v <= numVars; v++) {
            int pos = v << 1;
            if (engine.val[pos] == 0) {
                int lit = (modelVal[pos] > 0) ? pos : (pos | 1);
                engine.pushLookaheadDecision(lit);
            }
        }
    }

    private void initSparseSets() {
        activeBin = new int[totalBin];
        for (int i = 0; i < totalBin; i++) activeBin[i] = i;
        activeBinSize = totalBin;
        activeC3 = new int[totalC3];
        for (int i = 0; i < totalC3; i++) activeC3[i] = i;
        activeC3Size = totalC3;
        activeLong = new int[totalLong];
        for (int i = 0; i < totalLong; i++) activeLong[i] = i;
        activeLongSize = totalLong;
        activeVars = new int[numVars];
        for (int i = 0; i < numVars; i++) activeVars[i] = i + 1;
        activeVarSize = numVars;
    }

    private void loadTrailSnapshot(int[] snap) {
        Arrays.fill(val, (byte) 0);
        trailEnd = snap.length;
        for (int i = 0; i < snap.length; i++) {
            int l = snap[i];
            val[l] = 1;
            val[l ^ 1] = -1;
            trail[i] = l;
        }
        qhead = trailEnd;
        activeBinSize = totalBin;
        activeC3Size = totalC3;
        activeLongSize = totalLong;
        activeVarSize = numVars;
    }

    /** Parallel Cube-and-Conquer Lookahead: expands disjoint cubes at top levels and work-steals across N threads. */
    private int solveParallel(int threads) {
        final int nWorkers = Math.max(2, Math.min(threads, 16));
        final int targetCubes = Math.min(48, nWorkers * 4);

        // 1. Expand exhaustive disjoint cubes from root using March lookahead splits
        java.util.ArrayDeque<int[]> queue = new java.util.ArrayDeque<>();
        queue.add(Arrays.copyOf(trail, trailEnd));

        while (!queue.isEmpty() && queue.size() < targetCubes) {
            if (engine.isTimeExpired()) return CdclEngine.STATUS_TIMEOUT;
            int levelCount = queue.size();
            for (int c = 0; c < levelCount && queue.size() < targetCubes; c++) {
                int[] snap = queue.poll();
                loadTrailSnapshot(snap);
                int chosen = selectDecisionAtNode();
                if (chosen == -2) {
                    engine.statDecisions += nodes;
                    engine.statConflicts += conflicts;
                    engine.statPropagations += propagations;
                    writeModelToEngine(this.val);
                    return CdclEngine.STATUS_SAT;
                }
                if (chosen == -1) {
                    conflicts++;
                    continue; // Pruned UNSAT cube!
                }
                nodes++;
                int baseEnd = trailEnd;
                // Child 1: chosen
                val[chosen] = 1;
                val[chosen ^ 1] = -1;
                trail[trailEnd++] = chosen;
                qhead = baseEnd;
                if (propagate()) {
                    queue.add(Arrays.copyOf(trail, trailEnd));
                } else {
                    conflicts++;
                }
                undoTo(baseEnd);
                // Child 2: ~chosen
                int alt = chosen ^ 1;
                val[alt] = 1;
                val[alt ^ 1] = -1;
                trail[trailEnd++] = alt;
                qhead = baseEnd;
                if (propagate()) {
                    queue.add(Arrays.copyOf(trail, trailEnd));
                } else {
                    conflicts++;
                }
            }
        }

        if (queue.isEmpty()) {
            engine.statDecisions += nodes;
            engine.statConflicts += conflicts;
            engine.statPropagations += propagations;
            engine.inconsistent = true;
            return CdclEngine.STATUS_UNSAT;
        }

        final int[][] cubes = queue.toArray(new int[queue.size()][]);
        final int numCubes = cubes.length;
        final java.util.concurrent.atomic.AtomicInteger nextCube = new java.util.concurrent.atomic.AtomicInteger(0);
        final java.util.concurrent.atomic.AtomicBoolean stopFlag = new java.util.concurrent.atomic.AtomicBoolean(false);
        final java.util.concurrent.atomic.AtomicReference<byte[]> satValRef = new java.util.concurrent.atomic.AtomicReference<>(null);
        final java.util.concurrent.atomic.AtomicBoolean fallbackRef = new java.util.concurrent.atomic.AtomicBoolean(false);
        final java.util.concurrent.atomic.AtomicBoolean timeoutRef = new java.util.concurrent.atomic.AtomicBoolean(false);
        final java.util.concurrent.atomic.AtomicReference<Throwable> workerError = new java.util.concurrent.atomic.AtomicReference<>(null);
        final java.util.concurrent.atomic.AtomicLong sumNodes = new java.util.concurrent.atomic.AtomicLong(nodes);
        final java.util.concurrent.atomic.AtomicLong sumConfs = new java.util.concurrent.atomic.AtomicLong(conflicts);
        final java.util.concurrent.atomic.AtomicLong sumProps = new java.util.concurrent.atomic.AtomicLong(propagations);
        final int activeWorkers = Math.min(nWorkers, numCubes);
        final java.util.concurrent.CountDownLatch helpersDone = new java.util.concurrent.CountDownLatch(activeWorkers - 1);

        final LookaheadSolver parent = this;
        final Runnable workerTask = new Runnable() {
            @Override
            public void run() {
                LookaheadSolver w = new LookaheadSolver(parent, stopFlag);
                try {
                    for (;;) {
                        if (stopFlag.get()) break;
                        int idx = nextCube.getAndIncrement();
                        if (idx >= numCubes) break;
                        w.loadTrailSnapshot(cubes[idx]);
                        int st = w.runSearch();
                        if (st == CdclEngine.STATUS_SAT) {
                            if (satValRef.compareAndSet(null, Arrays.copyOf(w.val, w.val.length))) {
                                stopFlag.set(true);
                            }
                            break;
                        } else if (st == STATUS_FALLBACK) {
                            fallbackRef.set(true);
                            stopFlag.set(true);
                            break;
                        } else if (st == CdclEngine.STATUS_TIMEOUT) {
                            if (!stopFlag.get()) {
                                timeoutRef.set(true);
                                stopFlag.set(true);
                            }
                            break;
                        }
                        // STATUS_UNSAT -> cube refuted! Grab next cube!
                    }
                } finally {
                    sumNodes.addAndGet(w.nodes);
                    sumConfs.addAndGet(w.conflicts);
                    sumProps.addAndGet(w.propagations);
                }
            }
        };

        for (int i = 0; i < activeWorkers - 1; i++) {
            ParallelPortfolio.POOL.execute(new Runnable() {
                @Override
                public void run() {
                    try {
                        workerTask.run();
                    } catch (Throwable t) {
                        workerError.compareAndSet(null, t);
                        stopFlag.set(true);
                    } finally {
                        helpersDone.countDown();
                    }
                }
            });
        }

        // Run worker 0 on calling thread (always cancel & await helpers on failure/interrupt!)
        boolean interrupted = false;
        try {
            workerTask.run();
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

        engine.statDecisions += sumNodes.get();
        engine.statConflicts += sumConfs.get();
        engine.statPropagations += sumProps.get();

        byte[] satVal = satValRef.get();
        if (satVal != null) {
            writeModelToEngine(satVal);
            return CdclEngine.STATUS_SAT;
        }
        if (workerError.get() != null || interrupted || fallbackRef.get()) return STATUS_FALLBACK;
        if (timeoutRef.get()) return CdclEngine.STATUS_TIMEOUT;
        engine.inconsistent = true;
        return CdclEngine.STATUS_UNSAT;
    }

    private boolean buildFromEngine() {
        this.numVars = engine.numVars;
        this.maxLit = 2 * numVars + 1;
        this.val = new byte[maxLit + 2];
        this.trail = new int[numVars + 4];
        this.trailEnd = 0;
        this.qhead = 0;

        // Copy level-0 units from CdclEngine
        for (int i = 0; i < engine.trailEnd; i++) {
            int l = engine.trail[i];
            if (val[l] < 0) return false;
            if (val[l] == 0) {
                val[l] = 1;
                val[l ^ 1] = -1;
                trail[trailEnd++] = l;
            }
        }
        qhead = trailEnd;

        // Collect deduplicated binary clauses (both irredundant & learned binaries in binWatches!)
        // plus simplified irredundant clauses (length 2, 3, or >= 4)
        int[] binDeg = new int[maxLit + 2];
        int[] tmpBinA = new int[Math.max(64, (int) engine.statBinaryClauses + 64)];
        int[] tmpBinB = new int[tmpBinA.length];
        int binCount = 0;

        // Mark seen binary pairs using a tiny bitset/stamp? maxLit <= 762 -> boolean[maxLit+2] per p is tiny!
        int[] binSeen = new int[maxLit + 2];
        int bsTick = 0;
        for (int p = 2; p <= maxLit; p++) {
            if (val[p] != 0) continue;
            int blen = engine.binLen[p];
            if (blen == 0) continue;
            int[] bw = engine.binWatches[p];
            bsTick++;
            for (int i = 0; i < blen; i++) {
                int q = bw[i];
                byte vq = val[q];
                if (vq > 0) continue;
                if (vq < 0) {
                    // p => false => ~p is unit!
                    if (!assignAndCheckUnit(p ^ 1)) return false;
                    break;
                }
                if (q == p) continue;
                if (q == (p ^ 1)) {
                    if (!assignAndCheckUnit(p ^ 1)) return false;
                    continue;
                }
                // Only add each unordered clause (~p | q) once: require (p^1) < q
                int a = p ^ 1;
                if (a < q && binSeen[q] != bsTick) {
                    binSeen[q] = bsTick;
                    if (binCount == tmpBinA.length) {
                        tmpBinA = Arrays.copyOf(tmpBinA, binCount * 2);
                        tmpBinB = Arrays.copyOf(tmpBinB, binCount * 2);
                    }
                    tmpBinA[binCount] = a;
                    tmpBinB[binCount] = q;
                    binCount++;
                }
            }
        }

        // Scan all irredundant clauses in engine arena (plus tiny learned clauses len <= 3!)
        int[] c3A = new int[Math.max(64, engine.irredundantClauseCount + 16)];
        int[] c3B = new int[c3A.length];
        int[] c3C = new int[c3A.length];
        int c3Count = 0;

        int[] lBuf = new int[256];
        int lUsed = 0;
        int[] longStarts = new int[64];
        int longCount = 0;

        int[] scratch = new int[64];
        final int[] arena = engine.arena;
        for (int i = 0; i < engine.clauseCount; i++) {
            int cref = engine.clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0) continue;
            boolean learned = (hdr0 & 0x10000000) != 0;
            int clen = hdr0 & 0x0FFFFFFF;
            if (learned && clen > 3) continue; // keep irredundant + short learned 3-clauses!

            int base = cref + 2;
            int kept = 0;
            boolean sat = false;
            if (scratch.length < clen) scratch = new int[clen * 2];
            for (int k = 0; k < clen; k++) {
                int l = arena[base + k];
                byte vl = val[l];
                if (vl > 0) { sat = true; break; }
                if (vl == 0) scratch[kept++] = l;
            }
            if (sat) continue;
            if (kept == 0) return false;
            if (kept == 1) {
                if (!assignAndCheckUnit(scratch[0])) return false;
            } else if (kept == 2) {
                int a = scratch[0], b = scratch[1];
                if (binCount == tmpBinA.length) {
                    tmpBinA = Arrays.copyOf(tmpBinA, binCount * 2);
                    tmpBinB = Arrays.copyOf(tmpBinB, binCount * 2);
                }
                tmpBinA[binCount] = a;
                tmpBinB[binCount] = b;
                binCount++;
            } else if (kept == 3) {
                if (c3Count == c3A.length) {
                    c3A = Arrays.copyOf(c3A, c3Count * 2);
                    c3B = Arrays.copyOf(c3B, c3Count * 2);
                    c3C = Arrays.copyOf(c3C, c3Count * 2);
                }
                c3A[c3Count] = scratch[0];
                c3B[c3Count] = scratch[1];
                c3C[c3Count] = scratch[2];
                c3Count++;
            } else {
                if (lUsed + kept + 1 > lBuf.length) {
                    lBuf = Arrays.copyOf(lBuf, Math.max(lUsed + kept + 1, lBuf.length * 2));
                }
                if (longCount == longStarts.length) {
                    longStarts = Arrays.copyOf(longStarts, longCount * 2);
                }
                longStarts[longCount++] = lUsed;
                lBuf[lUsed++] = kept;
                System.arraycopy(scratch, 0, lBuf, lUsed, kept);
                lUsed += kept;
            }
        }

        // Check average irredundant clause length: lookahead excels on short-clause (k<=5) cores!
        int totalIrredLits = binCount * 2 + c3Count * 3 + (lUsed - longCount);
        int totalIrredClauses = binCount + c3Count + longCount;
        if (totalIrredClauses > 0 && totalIrredLits > totalIrredClauses * 5) {
            abortedFallback = true;
            return false;
        }

        // Build binary CSR binOff / binAdj (clause (a|b) => edge (~a -> b) and (~b -> a))
        for (int i = 0; i < binCount; i++) {
            binDeg[tmpBinA[i] ^ 1]++;
            binDeg[tmpBinB[i] ^ 1]++;
        }
        binOff = new int[maxLit + 3];
        for (int l = 2; l <= maxLit; l++) binOff[l + 1] = binOff[l] + binDeg[l];
        binAdj = new int[binOff[maxLit + 1]];
        int[] cur = Arrays.copyOf(binOff, maxLit + 3);
        for (int i = 0; i < binCount; i++) {
            int a = tmpBinA[i], b = tmpBinB[i];
            binAdj[cur[a ^ 1]++] = b;
            binAdj[cur[b ^ 1]++] = a;
        }

        // Build ternary inline CSR occ3Off / occ3Pairs
        int[] deg3 = new int[maxLit + 2];
        for (int i = 0; i < c3Count; i++) {
            deg3[c3A[i]] += 2;
            deg3[c3B[i]] += 2;
            deg3[c3C[i]] += 2;
        }
        occ3Off = new int[maxLit + 3];
        for (int l = 2; l <= maxLit; l++) occ3Off[l + 1] = occ3Off[l] + deg3[l];
        occ3Pairs = new int[occ3Off[maxLit + 1]];
        cur = Arrays.copyOf(occ3Off, maxLit + 3);
        for (int i = 0; i < c3Count; i++) {
            int a = c3A[i], b = c3B[i], c = c3C[i];
            int pa = cur[a]; occ3Pairs[pa] = b; occ3Pairs[pa + 1] = c; cur[a] = pa + 2;
            int pb = cur[b]; occ3Pairs[pb] = a; occ3Pairs[pb + 1] = c; cur[b] = pb + 2;
            int pc = cur[c]; occ3Pairs[pc] = a; occ3Pairs[pc + 1] = b; cur[c] = pc + 2;
        }

        // Build long-clause CSR if any exist
        hasLong = (longCount > 0);
        if (hasLong) {
            longLits = Arrays.copyOf(lBuf, lUsed);
            int[] degL = new int[maxLit + 2];
            for (int i = 0; i < longCount; i++) {
                int off = longStarts[i];
                int len = longLits[off];
                for (int k = 1; k <= len; k++) degL[longLits[off + k]]++;
            }
            occLongOff = new int[maxLit + 3];
            for (int l = 2; l <= maxLit; l++) occLongOff[l + 1] = occLongOff[l] + degL[l];
            occLongRefs = new int[occLongOff[maxLit + 1]];
            cur = Arrays.copyOf(occLongOff, maxLit + 3);
            for (int i = 0; i < longCount; i++) {
                int off = longStarts[i];
                int len = longLits[off];
                for (int k = 1; k <= len; k++) {
                    occLongRefs[cur[longLits[off + k]]++] = off;
                }
            }
        }

        // Save compact immutable clause lists for Reversible Sparse Set node evaluation
        totalBin = binCount;
        clBin = new int[binCount * 2];
        for (int i = 0; i < binCount; i++) {
            clBin[i << 1] = tmpBinA[i];
            clBin[(i << 1) | 1] = tmpBinB[i];
        }
        totalC3 = c3Count;
        cl3 = new int[c3Count * 3];
        for (int i = 0; i < c3Count; i++) {
            int b = i * 3;
            cl3[b] = c3A[i];
            cl3[b + 1] = c3B[i];
            cl3[b + 2] = c3C[i];
        }
        totalLong = longCount;
        clLongOff = hasLong ? Arrays.copyOf(longStarts, longCount) : new int[0];

        // Allocate reusable lookahead & DFS buffers
        binCnt = new int[maxLit + 2];
        ternCnt = new int[maxLit + 2];
        litH = new double[maxLit + 2];
        candKeys = new long[numVars + 4];
        posStamp = new int[maxLit + 2];
        windfalls = new int[numVars + 4];
        frameTrail = new int[numVars + 8];
        frameLit = new int[numVars + 8];
        frameActiveBin = new int[numVars + 8];
        frameActiveC3 = new int[numVars + 8];
        frameActiveLong = new int[numVars + 8];
        frameActiveVars = new int[numVars + 8];
        initSparseSets();

        // Propagate any newly discovered units at root
        qhead = 0;
        return propagate();
    }

    private boolean assignAndCheckUnit(int lit) {
        if (val[lit] < 0) return false;
        if (val[lit] == 0) {
            val[lit] = 1;
            val[lit ^ 1] = -1;
            trail[trailEnd++] = lit;
        }
        return true;
    }

    private void undoTo(int savedTrail) {
        final byte[] val = this.val;
        final int[] trail = this.trail;
        for (int i = trailEnd - 1; i >= savedTrail; i--) {
            int l = trail[i];
            val[l] = 0;
            val[l ^ 1] = 0;
        }
        trailEnd = savedTrail;
        qhead = savedTrail;
    }

    /** Ultra-tight L1-cache propagation (no watch rewriting, zero undo!). Returns false on conflict. */
    private boolean propagate() {
        final byte[] val = this.val;
        final int[] trail = this.trail;
        final int[] binOff = this.binOff;
        final int[] binAdj = this.binAdj;
        final int[] occ3Off = this.occ3Off;
        final int[] occ3Pairs = this.occ3Pairs;

        while (qhead < trailEnd) {
            final int p = trail[qhead++];
            propagations++;

            // 1. Binary implications
            for (int i = binOff[p], end = binOff[p + 1]; i < end; i++) {
                final int q = binAdj[i];
                final byte vq = val[q];
                if (vq == 0) {
                    val[q] = 1;
                    val[q ^ 1] = -1;
                    trail[trailEnd++] = q;
                } else if (vq < 0) {
                    return false;
                }
            }

            // 2. Ternary clauses containing falseLit = p^1
            final int f = p ^ 1;
            for (int i = occ3Off[f], end = occ3Off[f + 1]; i < end; i += 2) {
                final int x = occ3Pairs[i];
                final byte vx = val[x];
                if (vx > 0) continue;
                final int y = occ3Pairs[i + 1];
                final byte vy = val[y];
                if (vy > 0) continue;
                if (vx < 0) {
                    if (vy < 0) return false;
                    val[y] = 1;
                    val[y ^ 1] = -1;
                    trail[trailEnd++] = y;
                } else if (vy < 0) {
                    val[x] = 1;
                    val[x ^ 1] = -1;
                    trail[trailEnd++] = x;
                }
            }

            // 3. Longer clauses (>= 4 lits), only if present
            if (hasLong) {
                final int[] lLits = this.longLits;
                for (int i = occLongOff[f], end = occLongOff[f + 1]; i < end; i++) {
                    int off = occLongRefs[i];
                    int len = lLits[off];
                    int unLit = 0;
                    int unCnt = 0;
                    boolean sat = false;
                    for (int k = 1; k <= len; k++) {
                        int l = lLits[off + k];
                        byte vl = val[l];
                        if (vl > 0) { sat = true; break; }
                        if (vl == 0) {
                            unLit = l;
                            if (++unCnt > 1) break;
                        }
                    }
                    if (sat) continue;
                    if (unCnt == 0) return false;
                    if (unCnt == 1) {
                        val[unLit] = 1;
                        val[unLit ^ 1] = -1;
                        trail[trailEnd++] = unLit;
                    }
                }
            }
        }
        return true;
    }

    /**
     * Lookahead probe propagation: identical to propagate(), AND returns exact March E_diff score
     * (sum of litH[x] + litH[y] over every newly created binary clause (x|y)!), or -1.0 on conflict!
     */
    private double propagateProbe(int probeLit) {
        final byte[] val = this.val;
        final int[] trail = this.trail;
        final int[] binOff = this.binOff;
        final int[] binAdj = this.binAdj;
        final int[] occ3Off = this.occ3Off;
        final int[] occ3Pairs = this.occ3Pairs;
        final double[] litH = this.litH;

        qhead = trailEnd;
        val[probeLit] = 1;
        val[probeLit ^ 1] = -1;
        trail[trailEnd++] = probeLit;

        double diffScore = 0.0;

        while (qhead < trailEnd) {
            final int p = trail[qhead++];
            propagations++;

            for (int i = binOff[p], end = binOff[p + 1]; i < end; i++) {
                final int q = binAdj[i];
                final byte vq = val[q];
                if (vq == 0) {
                    val[q] = 1;
                    val[q ^ 1] = -1;
                    trail[trailEnd++] = q;
                } else if (vq < 0) {
                    return -1.0;
                }
            }

            final int f = p ^ 1;
            for (int i = occ3Off[f], end = occ3Off[f + 1]; i < end; i += 2) {
                final int x = occ3Pairs[i];
                final byte vx = val[x];
                if (vx > 0) continue;
                final int y = occ3Pairs[i + 1];
                final byte vy = val[y];
                if (vy > 0) continue;
                if (vx < 0) {
                    if (vy < 0) return -1.0;
                    val[y] = 1;
                    val[y ^ 1] = -1;
                    trail[trailEnd++] = y;
                } else if (vy < 0) {
                    val[x] = 1;
                    val[x ^ 1] = -1;
                    trail[trailEnd++] = x;
                } else {
                    // Newly reduced 3-clause -> brand-new binary clause (x | y)!!
                    diffScore += litH[x] + litH[y];
                }
            }

            if (hasLong) {
                final int[] lLits = this.longLits;
                for (int i = occLongOff[f], end = occLongOff[f + 1]; i < end; i++) {
                    int off = occLongRefs[i];
                    int len = lLits[off];
                    int un1 = 0, un2 = 0, unCnt = 0;
                    boolean sat = false;
                    for (int k = 1; k <= len; k++) {
                        int l = lLits[off + k];
                        byte vl = val[l];
                        if (vl > 0) { sat = true; break; }
                        if (vl == 0) {
                            if (unCnt == 0) un1 = l;
                            else if (unCnt == 1) un2 = l;
                            if (++unCnt > 2) break;
                        }
                    }
                    if (sat) continue;
                    if (unCnt == 0) return -1.0;
                    if (unCnt == 1) {
                        val[un1] = 1;
                        val[un1 ^ 1] = -1;
                        trail[trailEnd++] = un1;
                    } else if (unCnt == 2) {
                        diffScore += litH[un1] + litH[un2];
                    }
                }
            }
        }
        return diffScore;
    }

    /** Iterative March / Algorithm-L lookahead search with explicit DFS stack. */
    private int runSearch() {
        int sp = 0; // stack depth

        outer:
        for (;;) {
            // Check budgets periodically
            if ((nodes & 31) == 0) {
                if ((externalStop != null && externalStop.get())
                        || engine.isTimeExpired()
                        || engine.isConflictLimitReached(conflicts)) {
                    return CdclEngine.STATUS_TIMEOUT;
                }
                if (conflicts >= MAX_LA_CONFLICTS) {
                    return STATUS_FALLBACK;
                }
            }

            // Lookahead selection & failed-literal / windfall / pure-literal reduction at current node
            int chosenLit = selectDecisionAtNode();
            if (chosenLit == -2) {
                // All variables assigned -> SAT!!
                return CdclEngine.STATUS_SAT;
            }
            if (chosenLit == -1) {
                // Node proven UNSAT! Backtrack up the explicit DFS stack to flip sibling branch
                conflicts++;
                if (engine.isConflictLimitReached(conflicts)) return CdclEngine.STATUS_TIMEOUT;
                while (sp > 0) {
                    sp--;
                    undoTo(frameTrail[sp]);
                    activeBinSize = frameActiveBin[sp];
                    activeC3Size = frameActiveC3[sp];
                    activeLongSize = frameActiveLong[sp];
                    activeVarSize = frameActiveVars[sp];
                    int alt = frameLit[sp] ^ 1;
                    val[alt] = 1;
                    val[alt ^ 1] = -1;
                    trail[trailEnd++] = alt;
                    qhead = trailEnd - 1;
                    if (propagate()) {
                        continue outer;
                    }
                    conflicts++;
                    if (engine.isConflictLimitReached(conflicts)) return CdclEngine.STATUS_TIMEOUT;
                }
                // Stack exhausted -> UNSAT proven!
                return CdclEngine.STATUS_UNSAT;
            }

            // Push branch frame onto explicit DFS stack and take chosenLit first
            nodes++;
            frameTrail[sp] = trailEnd;
            frameLit[sp] = chosenLit;
            frameActiveBin[sp] = activeBinSize;
            frameActiveC3[sp] = activeC3Size;
            frameActiveLong[sp] = activeLongSize;
            frameActiveVars[sp] = activeVarSize;
            sp++;

            val[chosenLit] = 1;
            val[chosenLit ^ 1] = -1;
            trail[trailEnd++] = chosenLit;
            qhead = trailEnd - 1;
            if (!propagate()) {
                // Immediate conflict (shouldn't happen since chosenLit was probed, guard safely)
                conflicts++;
                if (engine.isConflictLimitReached(conflicts)) return CdclEngine.STATUS_TIMEOUT;
                while (sp > 0) {
                    sp--;
                    undoTo(frameTrail[sp]);
                    activeBinSize = frameActiveBin[sp];
                    activeC3Size = frameActiveC3[sp];
                    activeLongSize = frameActiveLong[sp];
                    activeVarSize = frameActiveVars[sp];
                    int alt = frameLit[sp] ^ 1;
                    val[alt] = 1;
                    val[alt ^ 1] = -1;
                    trail[trailEnd++] = alt;
                    qhead = trailEnd - 1;
                    if (propagate()) {
                        continue outer;
                    }
                    conflicts++;
                    if (engine.isConflictLimitReached(conflicts)) return CdclEngine.STATUS_TIMEOUT;
                }
                return CdclEngine.STATUS_UNSAT;
            }
        }
    }

    /**
     * Heule / Knuth node lookahead:
     *   - Computes active binary/ternary occurrence counts & pure literals
     *   - Computes Heule's weighted literal heuristic litH[l]
     *   - Pre-selects top K candidates by binary-weighted balanced product
     *   - Probes both polarities for failed literals, necessary assignments (windfalls), and E_diff!
     * Returns:
     *   > 0 : chosen decision literal
     *   -2  : SAT (all variables assigned)
     *   -1  : UNSAT at this node
     */
    private int selectDecisionAtNode() {
        final byte[] val = this.val;
        final int[] binCnt = this.binCnt;
        final int[] ternCnt = this.ternCnt;
        final double[] litH = this.litH;
        final int[] clBin = this.clBin;
        final int[] cl3 = this.cl3;
        final int[] activeBin = this.activeBin;
        final int[] activeC3 = this.activeC3;
        final int[] activeVars = this.activeVars;

        for (int pass = 0; pass < 8; pass++) {
            boolean pureFound = false;

            // 1a. Shrink activeVars reversible sparse set & reset counters ONLY for unassigned vars
            int vSize = activeVarSize;
            for (int i = 0; i < vSize; ) {
                int v = activeVars[i];
                int pos = v << 1;
                if (val[pos] != 0) {
                    vSize--;
                    activeVars[i] = activeVars[vSize];
                    activeVars[vSize] = v;
                    continue;
                }
                int neg = pos | 1;
                binCnt[pos] = 0;
                binCnt[neg] = 0;
                ternCnt[pos] = 0;
                ternCnt[neg] = 0;
                i++;
            }
            activeVarSize = vSize;
            if (vSize == 0) return -2; // SAT!
            int unassigned = vSize;

            // 1b. Single-pass Reversible Sparse Set count over active binary clauses (swap-remove satisfied!)
            int bSize = activeBinSize;
            for (int i = 0; i < bSize; ) {
                int idx = activeBin[i];
                int b = idx << 1;
                int l0 = clBin[b], l1 = clBin[b | 1];
                byte v0 = val[l0], v1 = val[l1];
                if (v0 > 0 || v1 > 0) {
                    bSize--;
                    activeBin[i] = activeBin[bSize];
                    activeBin[bSize] = idx;
                    continue;
                }
                if (v0 == 0 && v1 == 0) {
                    binCnt[l0]++;
                    binCnt[l1]++;
                }
                i++;
            }
            activeBinSize = bSize;

            // 1c. Single-pass Reversible Sparse Set count over active ternary clauses (3x less work + O(1) prune!)
            int c3Size = activeC3Size;
            for (int i = 0; i < c3Size; ) {
                int idx = activeC3[i];
                int b = idx * 3;
                int l0 = cl3[b], l1 = cl3[b + 1], l2 = cl3[b + 2];
                byte v0 = val[l0], v1 = val[l1], v2 = val[l2];
                if (v0 > 0 || v1 > 0 || v2 > 0) {
                    c3Size--;
                    activeC3[i] = activeC3[c3Size];
                    activeC3[c3Size] = idx;
                    continue;
                }
                if (v0 < 0) {
                    binCnt[l1]++;
                    binCnt[l2]++;
                } else if (v1 < 0) {
                    binCnt[l0]++;
                    binCnt[l2]++;
                } else if (v2 < 0) {
                    binCnt[l0]++;
                    binCnt[l1]++;
                } else {
                    ternCnt[l0]++;
                    ternCnt[l1]++;
                    ternCnt[l2]++;
                }
                i++;
            }
            activeC3Size = c3Size;

            // 1d. Single-pass Reversible Sparse Set count over active long clauses (if any)
            if (hasLong) {
                final int[] lLits = this.longLits;
                final int[] clLongOff = this.clLongOff;
                final int[] activeLong = this.activeLong;
                int lSize = activeLongSize;
                for (int i = 0; i < lSize; ) {
                    int idx = activeLong[i];
                    int off = clLongOff[idx];
                    int len = lLits[off];
                    int un = 0;
                    boolean sat = false;
                    for (int k = 1; k <= len; k++) {
                        byte vk = val[lLits[off + k]];
                        if (vk > 0) { sat = true; break; }
                        if (vk == 0) un++;
                    }
                    if (sat) {
                        lSize--;
                        activeLong[i] = activeLong[lSize];
                        activeLong[lSize] = idx;
                        continue;
                    }
                    if (un == 2) {
                        for (int k = 1; k <= len; k++) {
                            int l = lLits[off + k];
                            if (val[l] == 0) binCnt[l]++;
                        }
                    } else if (un >= 3) {
                        for (int k = 1; k <= len; k++) {
                            int l = lLits[off + k];
                            if (val[l] == 0) ternCnt[l]++;
                        }
                    }
                    i++;
                }
                activeLongSize = lSize;
            }

            // 2. Pure-literal check & build candidate list + Heule h[l] weights (activeVars only!)
            int candN = 0;
            for (int i = 0; i < vSize; i++) {
                int v = activeVars[i];
                int pos = v << 1;
                int neg = pos | 1;
                int bp = binCnt[pos], tp = ternCnt[pos];
                int bn = binCnt[neg], tn = ternCnt[neg];

                if (bp + tp == 0) {
                    // pos occurs in ZERO active clauses -> neg is a pure literal!
                    val[neg] = 1;
                    val[pos] = -1;
                    trail[trailEnd++] = neg;
                    pureFound = true;
                    continue;
                }
                if (bn + tn == 0) {
                    val[pos] = 1;
                    val[neg] = -1;
                    trail[trailEnd++] = pos;
                    pureFound = true;
                    continue;
                }

                // Heule h[l]: strength of setting l TRUE (falsifying l^1)
                litH[pos] = 1.0 + 4.0 * bn + tn;
                litH[neg] = 1.0 + 4.0 * bp + tp;

                // Pre-selection score: strongly favor vars appearing in active binary clauses!
                long wp = 5L * bp + tp + 1L;
                long wn = 5L * bn + tn + 1L;
                long pre = wp * wn;
                if (pre > 0x7FFFFFFFL) pre = 0x7FFFFFFFL;
                candKeys[candN++] = ((0x7FFFFFFFL - pre) << 32) | (v & 0xFFFFFFFFL);
            }

            if (pureFound) {
                if (!propagate()) return -1;
                continue; // re-evaluate with pure literals eliminated!
            }
            if (unassigned == 0) return -2; // SAT!

            // 3. Pre-select top K candidates (tapered on follow-up passes to avoid redundant probing!)
            Arrays.sort(candKeys, 0, candN);
            int maxProbe;
            if (pass == 0) {
                if (unassigned <= 36) {
                    maxProbe = candN;
                } else {
                    maxProbe = Math.min(candN, Math.max(20, unassigned / 6));
                }
            } else {
                maxProbe = Math.min(candN, 14);
            }

            int bestLit = 0;
            double bestScore = -1.0;
            int forcedCount = 0;

            for (int i = 0; i < maxProbe; i++) {
                int v = (int) candKeys[i];
                int pos = v << 1;
                if (val[pos] != 0) continue; // already forced by an earlier failed literal or windfall!
                int neg = pos | 1;

                int savedTrail = trailEnd;

                // Probe v = TRUE
                double wPos = propagateProbe(pos);
                if (wPos < 0.0) {
                    // FAILED LITERAL: v = FALSE is forced!
                    undoTo(savedTrail);
                    val[neg] = 1;
                    val[pos] = -1;
                    trail[trailEnd++] = neg;
                    qhead = savedTrail;
                    if (!propagate()) return -1;
                    forcedCount++;
                    continue;
                }
                int posProps = trailEnd - savedTrail;
                int tick = ++posTick;
                if (posProps > 1) {
                    for (int t = savedTrail + 1; t < trailEnd; t++) {
                        posStamp[trail[t]] = tick;
                    }
                }
                undoTo(savedTrail);

                // Probe v = FALSE
                double wNeg = propagateProbe(neg);
                if (wNeg < 0.0) {
                    // FAILED LITERAL: v = TRUE is forced!
                    undoTo(savedTrail);
                    val[pos] = 1;
                    val[neg] = -1;
                    trail[trailEnd++] = pos;
                    qhead = savedTrail;
                    if (!propagate()) return -1;
                    forcedCount++;
                    continue;
                }
                int negProps = trailEnd - savedTrail;

                // Check for windfalls (necessary assignments implied by BOTH pos and neg!)
                int wfCount = 0;
                if (posProps > 1 && negProps > 1) {
                    for (int t = savedTrail + 1; t < trailEnd; t++) {
                        int q = trail[t];
                        if (posStamp[q] == tick) {
                            windfalls[wfCount++] = q;
                        }
                    }
                }
                undoTo(savedTrail);

                if (wfCount > 0) {
                    for (int w = 0; w < wfCount; w++) {
                        int q = windfalls[w];
                        if (val[q] < 0) return -1;
                        if (val[q] == 0) {
                            val[q] = 1;
                            val[q ^ 1] = -1;
                            trail[trailEnd++] = q;
                        }
                    }
                    qhead = savedTrail;
                    if (!propagate()) return -1;
                    forcedCount++;
                    continue;
                }

                // March balanced product score!
                double sPos = wPos + 12.0 * (posProps - 1) + 1.0;
                double sNeg = wNeg + 12.0 * (negProps - 1) + 1.0;
                double score = sPos * sNeg + 0.01 * (sPos + sNeg);
                if (score > bestScore) {
                    bestScore = score;
                    bestLit = (sPos >= sNeg) ? pos : neg;
                }
            }

            // Re-pass only if multiple units were forced OR our chosen bestLit got assigned!
            if (forcedCount >= 2 || (forcedCount > 0 && (bestLit == 0 || val[bestLit] != 0))) {
                continue;
            }
            if (bestLit != 0 && val[bestLit] == 0) {
                return bestLit;
            }
            // Fallback: pick first unassigned variable
            for (int v = 1; v <= numVars; v++) {
                if (val[v << 1] == 0) return v << 1;
            }
            return -2;
        }

        // After 8 forced-unit passes, pick first remaining unassigned var (or SAT)
        for (int v = 1; v <= numVars; v++) {
            if (val[v << 1] == 0) return v << 1;
        }
        return -2;
    }
}
