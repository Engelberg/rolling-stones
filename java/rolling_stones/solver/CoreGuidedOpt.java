package rolling_stones.solver;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;

/**
 * Native Optimization Engine for NeonSolver (zero BigInteger / PseudoOptDecorator overhead!):
 *
 *   1. Exact Power-of-Two Lexicographic Bit Optimization (MSB -> LSB):
 *      Auto-detected when objective weights are distinct powers of 2 (every :binary FD var
 *      and every rolling-stones.bv :minimize/:maximize!). Zero objective PB constraints,
 *      zero comparator aux vars, skips already-zero bits in current incumbent for FREE!
 *
 *   2. Stratified Core-Guided OLL (Andres/Morgado/Ignatiev):
 *      For unweighted / few-weight objectives (coloring, Lights Out, Golomb, scheduling, MaxSAT):
 *      Assumes soft literals false, extracts native UNSAT cores from CdclEngine.unsatCore,
 *      raises lower bound, and relaxes cores lazily with ONE variable & ONE native PB constraint!
 *
 *   3. Fast Native Primitive-Long Binary / Linear PB Search:
 *      For arbitrary weighted PB objectives (Knapsack, TSP, etc.) and lazy-cut problems,
 *      directly calling CdclEngine.addPBLong without VecInt/BigInteger allocations.
 */
public final class CoreGuidedOpt {

    public static final class OptResult {
        public final int[] model;     // external signed literals (null if UNSAT or timeout without incumbent)
        public final long objective;  // normalized minimization objective sum(c_i * l_i)
        public final boolean optimal;
        public final boolean timedOut;
        public final int lazyCutRounds;

        OptResult(int[] model, long objective, boolean optimal, boolean timedOut, int lazyCutRounds) {
            this.model = model;
            this.objective = objective;
            this.optimal = optimal;
            this.timedOut = timedOut;
            this.lazyCutRounds = lazyCutRounds;
        }
    }

    /** Callback returning true if lazy cuts were added (must re-solve), false if model is valid. */
    @FunctionalInterface
    public interface LazyCutCallback {
        /**
         * Inspect raw external signed model; if violated, add lazy cuts to solver and return
         *  1 (cuts added, re-solve), 0 (model valid!), or -1 (contradiction adding cuts).
         */
        int checkAndAddCuts(int[] extModel);
    }

    private final NeonSolver solver;
    private final CdclEngine engine;
    private final boolean hasTimeLimit;
    private final long deadlineNanos;    // valid iff hasTimeLimit
    private final long maxConflicts;     // Long.MAX_VALUE => no conflict limit
    private final long startConflicts;
    private final boolean allowSuboptimal;
    private final LazyCutCallback lazyCb;

    private int lazyCutRounds = 0;
    private boolean timedOut = false;

    private CoreGuidedOpt(NeonSolver solver, long timeoutMs, long maxConflicts,
                          boolean allowSuboptimal, LazyCutCallback lazyCb) {
        this.solver = solver;
        this.engine = solver.getEngine();
        long nanos = CdclEngine.msToNanos(timeoutMs);
        this.hasTimeLimit = nanos > 0L;
        this.deadlineNanos = this.hasTimeLimit ? System.nanoTime() + nanos : 0L;
        this.maxConflicts = maxConflicts > 0 ? maxConflicts : Long.MAX_VALUE;
        this.startConflicts = engine.statConflicts;
        this.allowSuboptimal = allowSuboptimal;
        this.lazyCb = lazyCb;
    }

    /**
     * Entry point from rolling-stones.pb:
     *   mode: 0 = :auto, 1 = :binary, 2 = :linear
     *   extLits, coeffs: normalized positive-coeff minimization objective sum(coeffs[i] * extLits[i]).
     */
    public static OptResult optimize(NeonSolver solver,
                                     int[] extLits, long[] coeffs, int len,
                                     int mode, long timeoutMs, long maxConflicts,
                                     boolean allowSuboptimal, LazyCutCallback lazyCb) {
        CoreGuidedOpt opt = new CoreGuidedOpt(solver, timeoutMs, maxConflicts, allowSuboptimal, lazyCb);
        try {
            return opt.run(extLits, coeffs, len, mode);
        } finally {
            solver.clearUnsatExplanation();
        }
    }

    private long remainingNanos() {
        if (!hasTimeLimit) return 0L;
        long rem = deadlineNanos - System.nanoTime();
        return rem > 0L ? rem : -1L;
    }

    private long remainingConflicts() {
        if (maxConflicts == Long.MAX_VALUE) return Long.MAX_VALUE;
        long used = engine.statConflicts - startConflicts;
        long rem = maxConflicts - used;
        return rem > 0 ? rem : -1L;
    }

    /** Run one valid solve under internal assumptions (handling lazy cuts & budgets). */
    private int[] solveValid(int[] intAssumps) {
        for (;;) {
            long remNanos = remainingNanos();
            long remConf = remainingConflicts();
            if (remNanos < 0 || remConf < 0) {
                timedOut = true;
                return null;
            }
            int st = engine.solve(intAssumps, remNanos, remConf);
            if (st == CdclEngine.STATUS_TIMEOUT) {
                timedOut = true;
                return null;
            }
            if (st == CdclEngine.STATUS_UNSAT) {
                return null;
            }
            int[] extModel = solver.snapshotCurrentModel();
            if (lazyCb != null) {
                int cutRes = lazyCb.checkAndAddCuts(extModel);
                if (cutRes > 0) {
                    lazyCutRounds++;
                    continue;
                }
                if (cutRes < 0) {
                    return null; // Contradiction on adding lazy cuts
                }
            }
            return extModel;
        }
    }

    private long evalIntObj(int[] intLits, long[] coeffs) {
        long sum = 0;
        for (int i = 0; i < intLits.length; i++) {
            if (engine.val[intLits[i]] > 0) sum += coeffs[i];
        }
        return sum;
    }

    private OptResult run(int[] extLits, long[] coeffs, int len, int mode) {
        solver.invalidateModel();
        // Translate external literals to internal literals (registering them first!)
        int[] intLits = new int[len];
        long weightSum = 0;
        for (int i = 0; i < len; i++) {
            long c = coeffs[i];
            if (c < 0) {
                throw new IllegalArgumentException("CoreGuidedOpt requires non-negative coefficients, got: " + c);
            }
            intLits[i] = solver.registerAndMapLit(extLits[i]);
            weightSum = Math.addExact(weightSum, c);
        }

        if (len == 0) {
            int[] m = solveValid(EMPTY);
            if (m == null) return new OptResult(null, 0, false, timedOut, lazyCutRounds);
            return new OptResult(m, 0, true, false, lazyCutRounds);
        }

        // Bias initial savedPhase of objective literals toward 0-cost (~lit) when in auto phase mode!
        if (engine.phaseMode == CdclEngine.PHASE_AUTO) {
            for (int i = 0; i < len; i++) {
                int l = intLits[i];
                int v = l >>> 1;
                byte zeroCostSign = (byte) ((l & 1) ^ 1);
                engine.savedPhase[v] = zeroCostSign;
                engine.targetPhase[v] = zeroCostSign;
                engine.bestPhase[v] = zeroCostSign;
            }
        }

        // Check if exact distinct powers of 2 (e.g., binary-encoded FD or BV variable!)
        if (mode != 2 && isDistinctPowersOfTwo(coeffs, len)) {
            return runLexBitOpt(intLits, coeffs, len);
        }

        // Check distinct weight count for Core-Guided OLL
        int distinctWeights = countDistinctWeights(coeffs, len);

        // If :auto and no lazy cuts and unweighted / few weights:
        // First get a quick phase-biased feasible solution; use bottom-up OLL only in the sparse
        // MaxSAT regime (initObj > 8 and initObj * 3 < weightSum), otherwise top-down PB is faster!
        if (mode == 0 && lazyCb == null && !allowSuboptimal && distinctWeights <= 4 && weightSum <= 128 && len >= 16) {
            int[] initM = solveValid(EMPTY);
            if (initM == null) return new OptResult(null, 0, false, timedOut, lazyCutRounds);
            long initObj = evalIntObj(intLits, coeffs);
            if (initObj == 0) return new OptResult(initM, 0, true, false, lazyCutRounds);
            if (initObj > 8 && initObj * 3 < weightSum) {
                return runCoreGuidedOLL(intLits, coeffs, len, weightSum);
            }
            return (initObj > 16)
                    ? finishWithBinaryPB(intLits, coeffs, len, weightSum, 0L, initObj, initM)
                    : finishWithLinearPB(intLits, coeffs, len, weightSum, initObj, initM);
        }

        // Otherwise: fast native primitive-long Binary (if mode == :binary or span > 32) or Linear PB search!
        if (mode == 1 || (mode == 0 && weightSum > 32)) {
            return runBinaryPB(intLits, coeffs, len, weightSum);
        } else {
            return runLinearPB(intLits, coeffs, len, weightSum);
        }
    }

    private static final int[] EMPTY = new int[0];

    private static boolean isDistinctPowersOfTwo(long[] coeffs, int len) {
        if (len < 2 || len > 60) return false;
        long seenBits = 0L;
        for (int i = 0; i < len; i++) {
            long c = coeffs[i];
            if (c <= 0 || (c & (c - 1L)) != 0L) return false;
            int bit = Long.numberOfTrailingZeros(c);
            if (bit >= 60 || (seenBits & (1L << bit)) != 0L) return false;
            seenBits |= (1L << bit);
        }
        return true;
    }

    private static int countDistinctWeights(long[] coeffs, int len) {
        long[] copy = Arrays.copyOf(coeffs, len);
        Arrays.sort(copy);
        int cnt = 1;
        for (int i = 1; i < len; i++) {
            if (copy[i] != copy[i - 1]) cnt++;
        }
        return cnt;
    }

    // -----------------------------------------------------------------------
    // 1. Exact Power-of-Two Lexicographic Bit Optimization (MSB -> LSB)
    // -----------------------------------------------------------------------

    private OptResult runLexBitOpt(int[] intLits, long[] coeffs, int len) {
        // Sort terms by DESCENDING power-of-2 weight (MSB first!)
        Integer[] order = new Integer[len];
        for (int i = 0; i < len; i++) order[i] = i;
        Arrays.sort(order, (a, b) -> Long.compare(coeffs[b], coeffs[a]));
        int[] bits = new int[len];
        long[] wts = new long[len];
        for (int i = 0; i < len; i++) {
            bits[i] = intLits[order[i]];
            wts[i] = coeffs[order[i]];
        }

        // First find any feasible solution (gives incumbent immediately for free 0-bit skipping!)
        int[] bestModel = solveValid(EMPTY);
        if (bestModel == null) {
            return new OptResult(null, 0, false, timedOut, lazyCutRounds);
        }
        long bestObj = evalIntObj(bits, wts);
        boolean[] bestBitVal = new boolean[len];
        for (int i = 0; i < len; i++) bestBitVal[i] = engine.val[bits[i]] > 0;

        int[] singleAssump = new int[1];
        for (int i = 0; i < len; i++) {
            int bitLit = bits[i];
            if (!bestBitVal[i]) {
                // Incumbent ALREADY has bit i == 0!! Permanently fix bit i = 0 with ZERO solver call!!
                if (!engine.addClause(new int[]{bitLit ^ 1}, 1)) {
                    // Contradiction shouldn't happen since incumbent satisfies it, but guard safely
                    return new OptResult(bestModel, bestObj, true, false, lazyCutRounds);
                }
                continue;
            }
            // Bit i is 1 in incumbent -> probe bit i == 0!
            singleAssump[0] = bitLit ^ 1;
            int[] m = solveValid(singleAssump);
            if (timedOut) {
                return allowSuboptimal
                        ? new OptResult(bestModel, bestObj, false, true, lazyCutRounds)
                        : new OptResult(null, 0, false, true, lazyCutRounds);
            }
            if (m != null) {
                // Strictly better solution found!
                bestModel = m;
                bestObj = evalIntObj(bits, wts);
                for (int j = i; j < len; j++) bestBitVal[j] = engine.val[bits[j]] > 0;
                if (!engine.addClause(new int[]{bitLit ^ 1}, 1)) {
                    return new OptResult(bestModel, bestObj, true, false, lazyCutRounds);
                }
            } else {
                // Bit i MUST be 1 in every valid solution with the fixed prefix!
                if (!engine.addClause(new int[]{bitLit}, 1)) {
                    return new OptResult(bestModel, bestObj, true, false, lazyCutRounds);
                }
            }
        }
        return new OptResult(bestModel, bestObj, true, false, lazyCutRounds);
    }

    // -----------------------------------------------------------------------
    // 2. Stratified Core-Guided OLL with Native PB Relaxation
    // -----------------------------------------------------------------------

    private static final class CardRef {
        final int[] origCoreLits; // literals in core (true => penalty)
        final int[] outputs;      // outputs[k] = y_k (~y_k => sum(origCoreLits) <= k), 1 <= k < m
        CardRef(int[] origCoreLits) {
            this.origCoreLits = origCoreLits;
            this.outputs = new int[origCoreLits.length];
        }
    }

    private static final class BoundSlot {
        final CardRef ref;
        final int k;
        BoundSlot(CardRef ref, int k) { this.ref = ref; this.k = k; }
    }

    private OptResult runCoreGuidedOLL(int[] origLits, long[] origCoeffs, int len, long weightSum) {
        // Active soft literals: lit (true => incurs cost) -> remaining weight > 0
        HashMap<Integer, Long> softWeights = new HashMap<>(len * 2);
        HashMap<Integer, BoundSlot> totalizerOwner = new HashMap<>();
        for (int i = 0; i < len; i++) {
            softWeights.merge(origLits[i], origCoeffs[i], Long::sum);
        }

        long lb = 0;
        long ub = Long.MAX_VALUE;
        int[] bestModel = null;
        int coreCount = 0;

        // Collect sorted descending distinct weights for stratification
        long[] sortedW = Arrays.copyOf(origCoeffs, len);
        Arrays.sort(sortedW);
        ArrayList<Long> strata = new ArrayList<>();
        for (int i = len - 1; i >= 0; i--) {
            if (strata.isEmpty() || strata.get(strata.size() - 1) != sortedW[i]) {
                strata.add(sortedW[i]);
            }
        }
        int stratumIdx = 0;
        long minWeightThreshold = strata.get(0);

        while (true) {
            // Build assumptions: assume ~l for every soft literal l with weight >= minWeightThreshold
            int[] assumps = new int[softWeights.size()];
            int aLen = 0;
            for (java.util.Map.Entry<Integer, Long> entry : softWeights.entrySet()) {
                if (entry.getValue() >= minWeightThreshold) {
                    assumps[aLen++] = entry.getKey() ^ 1;
                }
            }
            int[] aSlice = (aLen == assumps.length) ? assumps : Arrays.copyOf(assumps, aLen);
            int[] model = solveValid(aSlice);
            if (timedOut) {
                return (allowSuboptimal && bestModel != null)
                        ? new OptResult(bestModel, ub, false, true, lazyCutRounds)
                        : new OptResult(null, 0, false, true, lazyCutRounds);
            }

            if (model != null) {
                long curObj = evalIntObj(origLits, origCoeffs);
                if (curObj < ub) {
                    ub = curObj;
                    bestModel = model;
                }
                if (lb >= ub) {
                    return new OptResult(bestModel, ub, true, false, lazyCutRounds);
                }
                // Advance to next lower weight stratum!
                if (stratumIdx + 1 < strata.size()) {
                    stratumIdx++;
                    minWeightThreshold = strata.get(stratumIdx);
                    continue;
                }
                // Check if any soft weights remain below minWeightThreshold (created by splitting!)
                long nextLower = 0;
                for (long w : softWeights.values()) {
                    if (w < minWeightThreshold && w > nextLower) nextLower = w;
                }
                if (nextLower > 0) {
                    minWeightThreshold = nextLower;
                    continue;
                }
                // All strata exhausted & SAT with all remaining soft lits assumed 0 -> OPTIMAL!!
                return new OptResult(bestModel, ub, true, false, lazyCutRounds);
            }

            // UNSAT! Extract assumption UNSAT core!
            int[] coreAssumps = engine.unsatCore;
            if (coreAssumps.length == 0) {
                if (bestModel != null) {
                    return new OptResult(bestModel, ub, true, false, lazyCutRounds);
                }
                return new OptResult(null, 0, false, false, lazyCutRounds);
            }

            int m = coreAssumps.length;
            int[] coreLits = new int[m];
            long minW = Long.MAX_VALUE;
            for (int i = 0; i < m; i++) {
                int sl = coreAssumps[i] ^ 1;
                coreLits[i] = sl;
                Long w = softWeights.get(sl);
                if (w == null || w <= 0) {
                    return finishWithBinaryPB(origLits, origCoeffs, len, weightSum, lb, ub, bestModel);
                }
                if (w < minW) minW = w;
            }

            lb += minW;
            coreCount++;

            if (bestModel != null && lb >= ub) {
                return new OptResult(bestModel, ub, true, false, lazyCutRounds);
            }

            // Subtract minW from every literal in core, and lazily expand any owned totalizer output!
            for (int sl : coreLits) {
                long remW = softWeights.get(sl) - minW;
                if (remW <= 0) softWeights.remove(sl);
                else softWeights.put(sl, remW);

                BoundSlot slot = totalizerOwner.get(sl);
                if (slot != null) {
                    int nextK = slot.k + 1;
                    CardRef ref = slot.ref;
                    if (nextK < ref.origCoreLits.length) {
                        int nextY = ref.outputs[nextK];
                        if (nextY == 0) {
                            nextY = allocFreshInternalLit();
                            ref.outputs[nextK] = nextY;
                            if (!addGuardedAtMost(ref.origCoreLits, nextK, nextY)
                                    || !engine.addClause(new int[]{nextY ^ 1, sl}, 2)) {
                                if (bestModel != null) return new OptResult(bestModel, ub, true, false, lazyCutRounds);
                                return new OptResult(null, 0, false, false, lazyCutRounds);
                            }
                            totalizerOwner.put(nextY, new BoundSlot(ref, nextK));
                        }
                        softWeights.merge(nextY, minW, Long::sum);
                    }
                }
            }

            if (m == 1) {
                if (!engine.addClause(new int[]{coreLits[0]}, 1)) {
                    if (bestModel != null) return new OptResult(bestModel, ub, true, false, lazyCutRounds);
                    return new OptResult(null, 0, false, false, lazyCutRounds);
                }
            } else {
                if (!engine.addClause(coreLits, m)) {
                    if (bestModel != null) return new OptResult(bestModel, ub, true, false, lazyCutRounds);
                    return new OptResult(null, 0, false, false, lazyCutRounds);
                }
                int y1 = allocFreshInternalLit();
                if (!addGuardedAtMost(coreLits, 1, y1)) {
                    if (bestModel != null) return new OptResult(bestModel, ub, true, false, lazyCutRounds);
                    return new OptResult(null, 0, false, false, lazyCutRounds);
                }
                CardRef ref = new CardRef(coreLits);
                ref.outputs[1] = y1;
                totalizerOwner.put(y1, new BoundSlot(ref, 1));
                softWeights.merge(y1, minW, Long::sum);
            }

            if (coreCount >= 64) {
                return finishWithBinaryPB(origLits, origCoeffs, len, weightSum, lb, ub, bestModel);
            }
        }
    }

    private int allocFreshInternalLit() {
        return engine.allocVar() << 1;
    }

    /** Assert (~guard => sum(lits) <= k) <=> (m - k)*guard + sum(~l_i) >= m - k. */
    private boolean addGuardedAtMost(int[] lits, int k, int guardLit) {
        int m = lits.length;
        int rhs = m - k;
        int[] pbLits = new int[m + 1];
        long[] pbCoeffs = new long[m + 1];
        for (int i = 0; i < m; i++) {
            pbLits[i] = lits[i] ^ 1;
            pbCoeffs[i] = 1L;
        }
        pbLits[m] = guardLit;
        pbCoeffs[m] = rhs;
        return engine.addPBLong(pbLits, pbCoeffs, m + 1, rhs);
    }

    // -----------------------------------------------------------------------
    // 3. Fast Native Primitive-Long Binary & Linear PB Optimization
    // -----------------------------------------------------------------------

    private OptResult runBinaryPB(int[] intLits, long[] coeffs, int len, long weightSum) {
        int[] initM = solveValid(EMPTY);
        if (initM == null) {
            return new OptResult(null, 0, false, timedOut, lazyCutRounds);
        }
        long initObj = evalIntObj(intLits, coeffs);
        return finishWithBinaryPB(intLits, coeffs, len, weightSum, 0L, initObj, initM);
    }

    private OptResult finishWithBinaryPB(int[] intLits, long[] coeffs, int len, long weightSum,
                                         long lo, long hi, int[] bestModel) {
        if (bestModel == null) {
            bestModel = solveValid(EMPTY);
            if (bestModel == null) return new OptResult(null, 0, false, timedOut, lazyCutRounds);
            hi = evalIntObj(intLits, coeffs);
        }
        if (lo >= hi) {
            return new OptResult(bestModel, hi, true, false, lazyCutRounds);
        }

        int[] negLits = new int[len + 1];
        long[] negCoeffs = new long[len + 1];
        for (int i = 0; i < len; i++) {
            negLits[i] = intLits[i] ^ 1;
            negCoeffs[i] = coeffs[i];
        }
        int[] singleAssump = new int[1];

        while (lo < hi) {
            long mid = lo + ((hi - lo) >>> 1);
            long rhs = weightSum - mid;
            int g = allocFreshInternalLit();
            // g => (sum(c_i * l_i) <= mid)  <=>  sum(c_i * ~l_i) + rhs * (~g) >= rhs
            negLits[len] = g ^ 1;
            negCoeffs[len] = rhs;
            if (!engine.addPBLong(negLits, negCoeffs, len + 1, rhs)) {
                return new OptResult(bestModel, hi, true, false, lazyCutRounds);
            }
            singleAssump[0] = g;
            int[] m = solveValid(singleAssump);
            if (timedOut) {
                return allowSuboptimal
                        ? new OptResult(bestModel, hi, false, true, lazyCutRounds)
                        : new OptResult(null, 0, false, true, lazyCutRounds);
            }
            if (m == null) {
                // UNSAT for <= mid -> permanent lower bound >= mid + 1!
                lo = mid + 1;
                if (!engine.addClause(new int[]{g ^ 1}, 1)
                        || !engine.addPBLong(intLits, coeffs, len, lo)) {
                    return new OptResult(bestModel, hi, true, false, lazyCutRounds);
                }
            } else {
                long actual = evalIntObj(intLits, coeffs);
                hi = Math.min(mid, actual);
                bestModel = m;
                if (!engine.addClause(new int[]{g}, 1)) {
                    return new OptResult(bestModel, actual, true, false, lazyCutRounds);
                }
            }
        }
        return new OptResult(bestModel, hi, true, false, lazyCutRounds);
    }

    private OptResult runLinearPB(int[] intLits, long[] coeffs, int len, long weightSum) {
        int[] initM = solveValid(EMPTY);
        if (initM == null) {
            return new OptResult(null, 0, false, timedOut, lazyCutRounds);
        }
        long initObj = evalIntObj(intLits, coeffs);
        return finishWithLinearPB(intLits, coeffs, len, weightSum, initObj, initM);
    }

    private OptResult finishWithLinearPB(int[] intLits, long[] coeffs, int len, long weightSum,
                                         long bestObj, int[] bestModel) {
        if (bestObj == 0) {
            return new OptResult(bestModel, 0, true, false, lazyCutRounds);
        }
        int[] negLits = new int[len];
        for (int i = 0; i < len; i++) negLits[i] = intLits[i] ^ 1;

        for (;;) {
            // Permanently enforce sum(c_i * l_i) <= bestObj - 1
            long rhs = weightSum - (bestObj - 1);
            if (!engine.addPBLong(negLits, coeffs, len, rhs)) {
                return new OptResult(bestModel, bestObj, true, false, lazyCutRounds);
            }
            int[] m = solveValid(EMPTY);
            if (timedOut) {
                return (allowSuboptimal && bestModel != null)
                        ? new OptResult(bestModel, bestObj, false, true, lazyCutRounds)
                        : new OptResult(null, 0, false, true, lazyCutRounds);
            }
            if (m == null) {
                return new OptResult(bestModel, bestObj, true, false, lazyCutRounds);
            }
            bestModel = m;
            bestObj = evalIntObj(intLits, coeffs);
            if (bestObj == 0) {
                return new OptResult(bestModel, 0, true, false, lazyCutRounds);
            }
        }
    }
}
