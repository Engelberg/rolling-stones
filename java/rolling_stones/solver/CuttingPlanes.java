package rolling_stones.solver;

import java.util.Arrays;

/**
 * RoundingSat-style Division & Weakening Cutting-Planes Conflict Analyzer
 * for Pseudo-Boolean, Cardinality, and At-Most-One (native + CNF-mined) constraints.
 *
 * Operates on positive-coefficient normalized PB inequalities:
 *     sum(c_i * l_i) >= rhs    (c_i > 0, distinct variables, rhs > 0)
 *
 * Invariant: throughout cancellation, slack(C, trail) = sum_{non-false} c_i - rhs < 0.
 * When C becomes asserting at some jumpLevel < depth (or proves UNSAT at level 0),
 * we backjump and learn the derived inequality (degraded to Unit / Clause / AMO / Card / PB).
 *
 * If any step overflows safe long arithmetic (coeff > MAX_SAFE_COEFF) or exceeds
 * the term budget, returns false so CdclEngine falls back cleanly to 1-UIP clause learning.
 */
final class CuttingPlanes {

    private static final long MAX_SAFE_COEFF = 1_000_000_000_000L; // 10^12
    private static final int  MAX_LEARNED_PB_TERMS = 48;
    private static final int  MAX_STEPS = 300;

    private final CdclEngine e;

    // Sparse-to-dense accumulator for the working conflict inequality C:
    //   varCoeff[v] > 0  => positive literal (v<<1) with coeff varCoeff[v]
    //   varCoeff[v] < 0  => negative literal (v<<1)|1 with coeff -varCoeff[v]
    //   varCoeff[v] == 0 => variable v absent from C
    private long[] varCoeff = new long[32];
    private int[] activeVars = new int[64];
    private int activeLen = 0;
    private long rhs = 0;

    // Reusable scratch buffers for reason PB R
    private int[] rLits = new int[64];
    private long[] rCoeffs = new long[64];
    private int rLen = 0;
    private long rRhs = 0;

    // Reusable output buffers for learned PB / Card / Clause
    private int[] outLits = new int[128];
    private long[] outCoeffs = new long[128];

    // Lookup from literal -> AMO list (covers both native AMOs and CNF-mined AMO cliques!)
    private final java.util.ArrayList<int[]> minedAmos = new java.util.ArrayList<>();
    private int[][] minedAmoWatches = new int[0][];
    private int[] minedAmoWatchLen = new int[0];
    boolean hasMinedAmos = false;

    java.util.ArrayList<int[]> getMinedAmos() {
        return minedAmos;
    }

    // Statistics & adaptive cut effectiveness tracking
    long cutsSucceeded = 0;
    long cutsFallback = 0;
    long cutsCompact = 0;
    boolean minedAmoCutsDisabled = false;
    boolean pbClauseCutsThrottled = false;

    CuttingPlanes(CdclEngine engine) {
        this.e = engine;
    }

    void reset() {
        clearWorking();
        minedAmos.clear();
        minedAmoWatches = new int[0][];
        minedAmoWatchLen = new int[0];
        hasMinedAmos = false;
        cutsSucceeded = 0;
        cutsFallback = 0;
        cutsCompact = 0;
        minedAmoCutsDisabled = false;
        pbClauseCutsThrottled = false;
    }

    /** Register CNF-mined AMO cliques (does NOT touch BCP watches; used purely for Cutting Planes!). */
    void registerMinedAmos(java.util.ArrayList<int[]> cliques) {
        if (cliques == null || cliques.isEmpty()) return;
        int maxLit = 2 * e.numVars + 2;
        if (minedAmoWatches.length < maxLit) {
            minedAmoWatches = Arrays.copyOf(minedAmoWatches, maxLit);
            minedAmoWatchLen = Arrays.copyOf(minedAmoWatchLen, maxLit);
        }
        for (int[] clq : cliques) {
            int id = minedAmos.size();
            minedAmos.add(clq);
            for (int l : clq) {
                if (l >= minedAmoWatches.length) continue;
                int[] arr = minedAmoWatches[l];
                int len = minedAmoWatchLen[l];
                if (arr == null) { arr = new int[2]; minedAmoWatches[l] = arr; }
                else if (len == arr.length) { arr = Arrays.copyOf(arr, len * 2); minedAmoWatches[l] = arr; }
                arr[len] = id;
                minedAmoWatchLen[l] = len + 1;
            }
        }
        hasMinedAmos = true;
    }

    /** Find a native or mined AMO containing both a and b (returns array of AMO lits, or null). */
    int[] findSharedAmoLits(int a, int b) {
        if (e.hasAMO && a < e.amoWatchLen.length && b < e.amoWatchLen.length) {
            int alen = e.amoWatchLen[a];
            int blen = e.amoWatchLen[b];
            if (alen > 0 && blen > 0) {
                int[] aw = e.amoWatches[a];
                int[] bw = e.amoWatches[b];
                for (int i = 0; i < alen; i++) {
                    int id = aw[i];
                    for (int j = 0; j < blen; j++) {
                        if (bw[j] == id) return e.amos.get(id);
                    }
                }
            }
        }
        if (hasMinedAmos && a < minedAmoWatchLen.length && b < minedAmoWatchLen.length) {
            int alen = minedAmoWatchLen[a];
            int blen = minedAmoWatchLen[b];
            if (alen > 0 && blen > 0) {
                int[] aw = minedAmoWatches[a];
                int[] bw = minedAmoWatches[b];
                for (int i = 0; i < alen; i++) {
                    int id = aw[i];
                    for (int j = 0; j < blen; j++) {
                        if (bw[j] == id) return minedAmos.get(id);
                    }
                }
            }
        }
        return null;
    }

    boolean hasSharedAmo(int a, int b) {
        return findSharedAmoLits(a, b) != null;
    }

    // -----------------------------------------------------------------------
    // Working inequality operations
    // -----------------------------------------------------------------------

    /** Add (coeff * lit) to LHS of C, canceling against opposite polarity if present. */
    private boolean addTermToC(int lit, long coeff) {
        if (coeff <= 0) return true;
        int v = lit >>> 1;
        boolean neg = (lit & 1) == 1;
        long signed = neg ? -coeff : coeff;
        long old = varCoeff[v];
        if (old == 0L) {
            if (coeff > MAX_SAFE_COEFF) return false;
            varCoeff[v] = signed;
            if (activeLen == activeVars.length) activeVars = Arrays.copyOf(activeVars, activeLen * 2);
            activeVars[activeLen++] = v;
            return true;
        }
        if ((old > 0) == (signed > 0)) {
            long sum = old + signed;
            long mag = sum < 0 ? -sum : sum;
            if (mag > MAX_SAFE_COEFF) return false;
            varCoeff[v] = sum;
        } else {
            // Opposite polarity cancellation: a*x + b*(~x) = min(a,b) + (a-b)*x
            long absOld = old < 0 ? -old : old;
            long cancel = Math.min(absOld, coeff);
            rhs -= cancel;
            varCoeff[v] = old + signed;
        }
        return true;
    }

    /** Compact zeroed entries and saturate all coefficients to min(c_i, rhs). */
    private void saturateAndCompactC() {
        if (rhs <= 0) return;
        int out = 0;
        for (int i = 0; i < activeLen; i++) {
            int v = activeVars[i];
            long s = varCoeff[v];
            if (s == 0L) continue;
            if (s > rhs) varCoeff[v] = rhs;
            else if (s < -rhs) varCoeff[v] = -rhs;
            activeVars[out++] = v;
        }
        activeLen = out;
    }

    /** Weaken non-false literals in C whose coeff is not divisible by d, then divide C by d (ceil). */
    private void weakenAndDivideC(long d) {
        if (d <= 1) return;
        final byte[] val = e.val;
        int out = 0;
        for (int i = 0; i < activeLen; i++) {
            int v = activeVars[i];
            long s = varCoeff[v];
            if (s == 0L) continue;
            int lit = s > 0 ? (v << 1) : ((v << 1) | 1);
            long c = s > 0 ? s : -s;
            long rem = c % d;
            if (rem != 0L) {
                if (val[lit] >= 0) {
                    // Non-false literal: weaken by removing 'rem' (actually weaken entire coeff if < d, or just rem!)
                    // Wait: weakening by 'rem' subtracts rem from BOTH c and rhs (since rem*lit <= rem)!
                    // Even stronger than removing the whole literal!
                    c -= rem;
                    rhs -= rem;
                    if (c == 0L) {
                        varCoeff[v] = 0L;
                        continue;
                    }
                }
            }
            // Ceil divide: (c + d - 1) / d
            long nc = (c + d - 1) / d;
            varCoeff[v] = s > 0 ? nc : -nc;
            activeVars[out++] = v;
        }
        activeLen = out;
        if (rhs > 0) rhs = (rhs + d - 1) / d;
        saturateAndCompactC();
    }

    private long computeCurrentSlackC() {
        final byte[] val = e.val;
        long sum = 0;
        for (int i = 0; i < activeLen; i++) {
            int v = activeVars[i];
            long s = varCoeff[v];
            if (s == 0L) continue;
            int lit = s > 0 ? (v << 1) : ((v << 1) | 1);
            if (val[lit] >= 0) sum += (s > 0 ? s : -s);
        }
        return sum - rhs;
    }

    /**
     * Load initial conflict constraint into working inequality C.
     * Returns false if unsupported (e.g. BigPB) or overflow.
     */
    private boolean loadConflict(int cause) {
        clearWorking();
        ensureVarCap(e.numVars + 1);
        if (cause == CdclEngine.CONFLICT_BIN) {
            // Check if binary conflict belongs to a full AMO clique!
            int a = e.getBinConfA(), b = e.getBinConfB();
            int[] lits = findSharedAmoLits(a ^ 1, b ^ 1);
            if (lits != null) {
                rhs = lits.length - 1;
                for (int l : lits) addTermToC(l ^ 1, 1L);
            } else {
                rhs = 1L;
                addTermToC(a, 1L);
                addTermToC(b, 1L);
            }
            return true;
        }
        int tag = cause & CdclEngine.REASON_TAG_MASK;
        if (tag == 0) {
            // Clause cref
            int len = e.arena[cause] & 0x0FFFFFFF;
            int base = cause + 2;
            rhs = 1L;
            for (int i = 0; i < len; i++) {
                if (!addTermToC(e.arena[base + i], 1L)) return false;
            }
            return true;
        }
        if (tag == CdclEngine.REASON_CARD_FLAG) {
            CdclEngine.CardConstr card = e.cards.get(cause & CdclEngine.REASON_VAL_MASK);
            rhs = card.d;
            for (int l : card.lits) {
                if (!addTermToC(l, 1L)) return false;
            }
            return true;
        }
        if (tag == CdclEngine.REASON_PB_FLAG) {
            CdclEngine.PBConstr pb = e.pbs.get(cause & CdclEngine.REASON_VAL_MASK);
            rhs = pb.rhs;
            for (int i = 0; i < pb.lits.length; i++) {
                if (!addTermToC(pb.lits[i], pb.coeffs[i])) return false;
            }
            return true;
        }
        if (tag == CdclEngine.REASON_XOR_FLAG) {
            int[] cl = e.xorEngine.getReasonClause(cause & CdclEngine.REASON_VAL_MASK);
            rhs = 1L;
            for (int l : cl) {
                if (!addTermToC(l, 1L)) return false;
            }
            return true;
        }
        return false; // BigPB falls back to clausal analysis
    }

    /**
     * Load reason constraint for propagated literal pivotLit into (rLits, rCoeffs, rLen, rRhs).
     * Returns coefficient of pivotLit in R (always >= 1), or <= 0 on unsupported/error.
     */
    private long loadReason(int cause, int pivotLit) {
        int tag = cause & CdclEngine.REASON_TAG_MASK;
        if (tag == 0) {
            int len = e.arena[cause] & 0x0FFFFFFF;
            ensureReasonCap(len);
            int base = cause + 2;
            for (int i = 0; i < len; i++) {
                rLits[i] = e.arena[base + i];
                rCoeffs[i] = 1L;
            }
            rLen = len;
            rRhs = 1L;
            return 1L;
        }
        if (tag == CdclEngine.REASON_BIN_FLAG) {
            int trig = cause & CdclEngine.REASON_VAL_MASK;
            // Check if (trig -> pivotLit) comes from a full AMO clique!
            int[] lits = findSharedAmoLits(trig, pivotLit ^ 1);
            if (lits != null) {
                ensureReasonCap(lits.length);
                for (int i = 0; i < lits.length; i++) {
                    rLits[i] = lits[i] ^ 1;
                    rCoeffs[i] = 1L;
                }
                rLen = lits.length;
                rRhs = lits.length - 1;
                return 1L;
            }
            ensureReasonCap(2);
            rLits[0] = pivotLit;
            rCoeffs[0] = 1L;
            rLits[1] = trig ^ 1;
            rCoeffs[1] = 1L;
            rLen = 2;
            rRhs = 1L;
            return 1L;
        }
        if (tag == CdclEngine.REASON_CARD_FLAG) {
            CdclEngine.CardConstr card = e.cards.get(cause & CdclEngine.REASON_VAL_MASK);
            int m = card.lits.length;
            ensureReasonCap(m);
            for (int i = 0; i < m; i++) {
                rLits[i] = card.lits[i];
                rCoeffs[i] = 1L;
            }
            rLen = m;
            rRhs = card.d;
            return 1L;
        }
        if (tag == CdclEngine.REASON_PB_FLAG) {
            CdclEngine.PBConstr pb = e.pbs.get(cause & CdclEngine.REASON_VAL_MASK);
            if (pb.learned && pb.used < 2) pb.used++;
            int m = pb.lits.length;
            ensureReasonCap(m);
            long cp = 0;
            for (int i = 0; i < m; i++) {
                rLits[i] = pb.lits[i];
                rCoeffs[i] = pb.coeffs[i];
                if (pb.lits[i] == pivotLit) cp = pb.coeffs[i];
            }
            rLen = m;
            rRhs = pb.rhs;
            return cp;
        }
        if (tag == CdclEngine.REASON_XOR_FLAG) {
            int[] cl = e.xorEngine.getReasonClause(cause & CdclEngine.REASON_VAL_MASK);
            ensureReasonCap(cl.length);
            for (int i = 0; i < cl.length; i++) {
                rLits[i] = cl[i];
                rCoeffs[i] = 1L;
            }
            rLen = cl.length;
            rRhs = 1L;
            return 1L;
        }
        return -1L;
    }

    /**
     * Weaken non-false literals in R (not divisible by div), then ceil-divide R by div.
     * Preserves propagation of pivotLit while bringing pivotLit's coeff to 1!
     */
    private void weakenAndDivideR(int pivotLit, long div) {
        if (div <= 1) return;
        final byte[] val = e.val;
        int out = 0;
        for (int i = 0; i < rLen; i++) {
            int lit = rLits[i];
            long c = rCoeffs[i];
            if (lit == pivotLit) {
                rLits[out] = lit;
                rCoeffs[out] = 1L;
                out++;
                continue;
            }
            long rem = c % div;
            if (rem != 0L && val[lit] >= 0) {
                // Non-false literal: weaken by rem so coeff becomes exact multiple of div!
                c -= rem;
                rRhs -= rem;
                if (c == 0L) continue;
            }
            rLits[out] = lit;
            rCoeffs[out] = (c + div - 1) / div;
            out++;
        }
        rLen = out;
        if (rRhs > 0) rRhs = (rRhs + div - 1) / div;
    }

    private void ensureVarCap(int n) {
        if (varCoeff.length <= n) {
            varCoeff = new long[Math.max(n + 16, varCoeff.length * 2)];
        }
    }

    private void ensureReasonCap(int n) {
        if (rLits.length < n) {
            int cap = Math.max(n, rLits.length * 2);
            rLits = new int[cap];
            rCoeffs = new long[cap];
        }
    }

    private void clearWorking() {
        for (int i = 0; i < activeLen; i++) {
            varCoeff[activeVars[i]] = 0L;
        }
        activeLen = 0;
        rhs = 0L;
    }

    /**
     * Fast single-pass check: is working inequality C asserting at some level < depth
     * (or proving level-0 UNSAT)?
     * Avoids O(depth * activeLen) scans in the common non-asserting case!
     */
    private int findAssertingLevel() {
        final byte[] val = e.val;
        final int[] level = e.level;
        final int curDepth = e.depth;

        long wsum = 0;
        long falseAt0 = 0;
        long falseAtLower = 0; // levels 1 .. curDepth-1
        long maxCoeffNon0 = 0;
        long maxCoeffAtCurOrUn = 0; // unassigned or assigned at curDepth
        int maxLowerLvl = 0;

        for (int i = 0; i < activeLen; i++) {
            int v = activeVars[i];
            long s = varCoeff[v];
            if (s == 0L) continue;
            long c = s > 0 ? s : -s;
            int lit = s > 0 ? (v << 1) : ((v << 1) | 1);
            wsum += c;
            byte vl = val[lit];
            if (vl == 0) {
                if (c > maxCoeffNon0) maxCoeffNon0 = c;
                if (c > maxCoeffAtCurOrUn) maxCoeffAtCurOrUn = c;
            } else {
                int lv = level[v];
                if (lv == 0) {
                    if (vl < 0) falseAt0 += c;
                } else {
                    if (c > maxCoeffNon0) maxCoeffNon0 = c;
                    if (lv == curDepth) {
                        if (c > maxCoeffAtCurOrUn) maxCoeffAtCurOrUn = c;
                    } else {
                        if (vl < 0) {
                            falseAtLower += c;
                            if (lv > maxLowerLvl) maxLowerLvl = lv;
                        }
                    }
                }
            }
        }

        // 1. Check level-0 UNSAT or level-0 propagation
        long slack0 = wsum - falseAt0 - rhs;
        if (slack0 < 0 || slack0 < maxCoeffNon0) {
            return 0;
        }

        // 2. Single-pass O(activeLen) check at maxLowerLvl!
        // Note: all falsified literals in levels 1..maxLowerLvl have total weight falseAtLower,
        // and all literals unassigned at maxLowerLvl have max coeff >= maxCoeffAtCurOrUn!
        long slackAtMaxLower = wsum - falseAt0 - falseAtLower - rhs;
        if (slackAtMaxLower >= maxCoeffAtCurOrUn) {
            // Fast rejection: NOT asserting at maxLowerLvl (nor any lower level, since slack only grows!)
            // Wait: what if a TRUE literal at level in (maxLowerLvl, curDepth) has coeff > slackAtMaxLower?
            // Check only if maxLowerLvl < curDepth - 1:
            if (maxLowerLvl < curDepth - 1) {
                long maxTrueAbove = maxCoeffAtCurOrUn;
                for (int i = 0; i < activeLen; i++) {
                    int v = activeVars[i];
                    long s = varCoeff[v];
                    if (s == 0L) continue;
                    int lv = level[v];
                    if (lv > maxLowerLvl && lv < curDepth) {
                        long c = s > 0 ? s : -s;
                        if (c > maxTrueAbove) maxTrueAbove = c;
                    }
                }
                if (slackAtMaxLower >= maxTrueAbove) return -1;
            } else {
                return -1;
            }
        }

        if (slackAtMaxLower >= 0) {
            // Valid asserting level! (Already near-optimal; return immediately without O(depth) loop!)
            return maxLowerLvl;
        }

        // Rare case: slackAtMaxLower < 0 (already conflicting at maxLowerLvl < curDepth) -> drop down
        int candLvl = maxLowerLvl;
        int bestAssertLvl = -1;
        while (candLvl > 0) {
            int nextLower = 0;
            long fLe = falseAt0;
            long maxUn = 0;
            for (int i = 0; i < activeLen; i++) {
                int v = activeVars[i];
                long s = varCoeff[v];
                if (s == 0L) continue;
                long c = s > 0 ? s : -s;
                int lit = s > 0 ? (v << 1) : ((v << 1) | 1);
                byte vl = val[lit];
                int lv = (vl == 0) ? Integer.MAX_VALUE : level[v];
                if (vl < 0 && lv > 0 && lv <= candLvl) {
                    fLe += c;
                    if (lv < candLvl && lv > nextLower) nextLower = lv;
                }
                if (lv > candLvl && c > maxUn) maxUn = c;
            }
            long slk = wsum - fLe - rhs;
            if (slk < 0) {
                candLvl = nextLower;
                continue;
            }
            if (slk < maxUn) {
                bestAssertLvl = candLvl;
                break;
            }
            break;
        }
        return bestAssertLvl;
    }

    /**
     * Try RoundingSat cutting-planes conflict analysis.
     * If successful, performs backjump, learns the cut, assigns implied literal(s), and returns true!
     * If overflow/too-large/unsupported, cleans up and returns false for standard 1-UIP fallback.
     */
    boolean analyze(int conflictCause) {
        if (!loadConflict(conflictCause)) {
            clearWorking();
            cutsFallback++;
            return false;
        }

        final int[] trail = e.trail;
        final int[] reason = e.reason;
        final int[] level = e.level;
        final byte[] val = e.val;

        int scan = e.trailEnd;
        int steps = 0;
        int jumpLevel = -1;

        while (steps < MAX_STEPS) {
            // Check level-0 contradiction immediately
            if (rhs <= 0) {
                // Tautology shouldn't happen unless slack bug; safely fall back
                clearWorking();
                cutsFallback++;
                return false;
            }

            // Check if C is already asserting at some level < depth!
            jumpLevel = findAssertingLevel();
            if (jumpLevel >= 0) break;

            // Walk trail backwards to find latest falsified literal occurring in C
            int pivotLit = 0;
            long cPivot = 0;
            while (scan > 0) {
                int p = trail[--scan];
                int v = p >>> 1;
                if (level[v] == 0) {
                    // Reached level 0 without becoming asserting -> check if level-0 UNSAT!
                    jumpLevel = findAssertingLevel();
                    break;
                }
                long s = varCoeff[v];
                if (s == 0L) continue;
                // p is TRUE on trail -> p^1 is FALSE! Check if p^1 is the literal in C!
                boolean pIsNeg = (p & 1) == 1;
                boolean cIsNeg = (s < 0);
                if (pIsNeg != cIsNeg) {
                    // Yes! p^1 appears in C with coeff |s|!
                    if (reason[v] == 0) {
                        // Decision/assumption literal! We cannot resolve past it -> stop or skip!
                        // Wait: if we hit the decision literal at curDepth and C is STILL not asserting,
                        // keep scanning lower levels (RoundingSat resolves across levels if needed!)
                        // EXCEPT never resolve past an assumption!
                        continue;
                    }
                    pivotLit = p;
                    cPivot = s < 0 ? -s : s;
                    break;
                }
            }

            if (pivotLit == 0) {
                jumpLevel = findAssertingLevel();
                break;
            }

            // Bump resolved variable in EVSIDS!
            e.bumpFromCut(pivotLit >>> 1);

            int rCause = reason[pivotLit >>> 1];
            long rPivot = loadReason(rCause, pivotLit);
            if (rPivot <= 0) {
                clearWorking();
                cutsFallback++;
                return false;
            }

            // RoundingSat Step 1: weaken & divide R by rPivot so pivotLit has coeff 1 in R!
            if (rPivot > 1) {
                weakenAndDivideR(pivotLit, rPivot);
            }

            // RoundingSat Step 2: if cPivot > 1 and multiplying R by cPivot would grow too big,
            // weaken & divide C by cPivot instead (keeps coefficients compact)!
            long mult = cPivot;
            if (mult > 1) {
                // Check max coeff in R
                long maxR = 1;
                for (int i = 0; i < rLen; i++) if (rCoeffs[i] > maxR) maxR = rCoeffs[i];
                if (mult > MAX_SAFE_COEFF / Math.max(1L, maxR) || mult > 1000L) {
                    weakenAndDivideC(mult);
                    // Re-read cPivot after division (now 1!)
                    long sNow = varCoeff[pivotLit >>> 1];
                    mult = sNow < 0 ? -sNow : sNow;
                    if (mult == 0L) { steps++; continue; }
                }
            }

            // RoundingSat Step 3: C = C + mult * R (canceling pivotLit!)
            if (mult > MAX_SAFE_COEFF / Math.max(1L, Math.abs(rRhs))) {
                clearWorking();
                cutsFallback++;
                return false;
            }
            rhs += mult * rRhs;
            for (int i = 0; i < rLen; i++) {
                long termC = rCoeffs[i] * mult;
                if (termC > MAX_SAFE_COEFF || !addTermToC(rLits[i], termC)) {
                    clearWorking();
                    cutsFallback++;
                    return false;
                }
            }
            saturateAndCompactC();

            // Check if C simplified to level-0 contradiction (sum of all coeffs < rhs)!
            long totalW = 0;
            for (int i = 0; i < activeLen; i++) {
                long s = varCoeff[activeVars[i]];
                totalW += (s < 0 ? -s : s);
            }
            if (totalW < rhs) {
                // PROVED GLOBAL LEVEL-0 UNSAT!!
                clearWorking();
                e.backtrack(0);
                e.inconsistent = true;
                cutsSucceeded++;
                return true;
            }
            steps++;
        }

        if (jumpLevel < 0) {
            clearWorking();
            cutsFallback++;
            return false;
        }

        // Normalize C: strip level-0 assigned literals, compute GCD, saturate, check size!
        long normRhs = rhs;
        int m = 0;
        if (outLits.length < activeLen) {
            int cap = Math.max(activeLen, outLits.length * 2);
            outLits = new int[cap];
            outCoeffs = new long[cap];
        }
        for (int i = 0; i < activeLen; i++) {
            int v = activeVars[i];
            long s = varCoeff[v];
            if (s == 0L) continue;
            long c = s > 0 ? s : -s;
            int lit = s > 0 ? (v << 1) : ((v << 1) | 1);
            if (val[lit] != 0 && level[v] == 0) {
                if (val[lit] > 0) normRhs -= c;
                continue;
            }
            outLits[m] = lit;
            outCoeffs[m] = c;
            m++;
        }

        // Compute LBD of the cut before clearing/backtracking & bump participating vars
        int lbd = e.computeLbdOfArray(outLits, m);
        for (int i = 0; i < m; i++) e.bumpFromCut(outLits[i] >>> 1);
        e.finishCutBumpAndEma(lbd);

        clearWorking();

        if (normRhs <= 0) {
            cutsFallback++;
            return false;
        }
        if (m == 0) {
            e.backtrack(0);
            e.inconsistent = true;
            cutsSucceeded++;
            return true;
        }

        // Saturate + GCD reduction
        long g = 0;
        long wsum = 0;
        for (int i = 0; i < m; i++) {
            if (outCoeffs[i] > normRhs) outCoeffs[i] = normRhs;
            g = gcdLong(g, outCoeffs[i]);
            wsum += outCoeffs[i];
        }
        if (wsum < normRhs) {
            e.backtrack(0);
            e.inconsistent = true;
            cutsSucceeded++;
            return true;
        }
        if (g > 1) {
            normRhs = (normRhs + g - 1) / g;
            wsum = 0;
            for (int i = 0; i < m; i++) {
                outCoeffs[i] /= g;
                wsum += outCoeffs[i];
            }
            if (wsum < normRhs) {
                e.backtrack(0);
                e.inconsistent = true;
                cutsSucceeded++;
                return true;
            }
        }

        // Check if pure clause (all coeffs == 1 and normRhs == 1) -> learn as fast clause!
        boolean allOnes = true;
        long maxC = 1;
        for (int i = 0; i < m; i++) {
            if (outCoeffs[i] != 1L) {
                allOnes = false;
                if (outCoeffs[i] > maxC) maxC = outCoeffs[i];
            }
        }

        // If weighted PB is huge (> MAX_LEARNED_PB_TERMS) and not a clause, fall back to clausal.
        // On pure-CNF / pure-AMO problems (!hasOriginalPB), allow pure cardinality / tiny-coeff cuts
        // (e.g. PHP cardinality proofs!) while rejecting bloated weighted PB cuts so BCP stays pure-SAT fast!
        if (!allOnes && m > MAX_LEARNED_PB_TERMS) {
            cutsFallback++;
            updateAdaptivePolicy();
            return false;
        }
        if (!e.hasOriginalPB && !(allOnes && (normRhs == 1L || normRhs == m))) {
            if (maxC > 2 || m > 128 || (!allOnes && (m > 24 || lbd > 5))) {
                cutsFallback++;
                updateAdaptivePolicy();
                return false;
            }
        }

        // Backjump to jumpLevel and install the learned constraint!
        e.backtrack(jumpLevel);
        cutsSucceeded++;

        if (allOnes && normRhs == 1L) {
            cutsCompact++;
            e.installLearnedClauseFromCut(outLits, m, lbd);
        } else if (allOnes && normRhs == m) {
            cutsCompact++;
            if (jumpLevel > 0) e.backtrack(0);
            for (int i = 0; i < m; i++) {
                int l = outLits[i];
                if (e.val[l] < 0) { e.inconsistent = true; break; }
                if (e.val[l] == 0) e.assignLevel0(l);
            }
        } else {
            if (allOnes || (m <= 20 && lbd <= 5)) cutsCompact++;
            // Install as native learned PB constraint at jumpLevel and immediately propagate!
            e.installLearnedPBFromCut(outLits, outCoeffs, m, normRhs, wsum, lbd);
        }
        updateAdaptivePolicy();
        return true;
    }

    private void updateAdaptivePolicy() {
        long total = cutsSucceeded + cutsFallback;
        // On pure-CNF / pure-AMO problems (no original weighted PBs!), if Cutting Planes isn't
        // producing compact/clausal/unit cuts quickly, disable mined-AMO cuts so BCP stays pure-SAT fast!
        if (!e.hasOriginalPB && !minedAmoCutsDisabled && total >= 24) {
            if (cutsCompact * 2 < total || cutsFallback > cutsSucceeded) {
                minedAmoCutsDisabled = true;
            }
        }
        // Even on PB problems, if indirect clause-triggered cuts frequently bloat/fallback,
        // throttle them to direct PB/Card conflicts only!
        if (!pbClauseCutsThrottled && total >= 256) {
            if (cutsFallback * 3 > cutsSucceeded || cutsCompact * 5 < total) {
                pbClauseCutsThrottled = true;
            }
        }
    }

    private static long gcdLong(long a, long b) {
        while (b != 0) { long t = a % b; a = b; b = t; }
        return a;
    }
}
