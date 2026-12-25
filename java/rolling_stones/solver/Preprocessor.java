package rolling_stones.solver;

import java.util.Arrays;

/**
 * Safe, equivalence-preserving preprocessing & inprocessing for CdclEngine:
 *   1. Binary Implication Graph (BIG) Tarjan SCC:
 *      - Contradiction detection (x and ~x in same SCC -> UNSAT)
 *      - Failed literal detection (x =>* ~x -> ~x unit)
 *      - Stamp-based O(1) clause strengthening & binary subsumption
 *   2. Sorted-Prefix Clause Vivification (inprocessing at depth 0):
 *      - Strictly strengthens irredundant and Core/Mid learned clauses via BCP
 *      - Always 100% sound under incremental assumptions, enumeration, Card & PB
 *   3. Implicit At-Most-One (AMO) Clique Mining from Binary Clauses:
 *      - Extracts mutual-exclusion cliques of size >= 4 for native AMO / Cutting Planes
 */
final class Preprocessor {

    private final CdclEngine e;

    // Tarjan SCC / DFS stamp arrays (sized to 2*numVars+2)
    private int[] disc = new int[0];
    private int[] fin = new int[0];
    private int[] low = new int[0];
    private int[] scc = new int[0];
    private int[] tarjanStack = new int[0];
    private boolean[] onStack = new boolean[0];
    private int[] iterStackNode = new int[0];
    private int[] iterStackIdx = new int[0];

    // Vivification scratch
    private int[] vivLits = new int[64];
    private int[] vivCandidates = new int[256];
    private long nextVivifyConflicts = 2500;
    private int vivifyRounds = 0;
    private int irredVivCursor = 0;
    boolean lastVivifyAddedBinaries = false;

    // Scratch stamp array for AMO mining
    private int[] stamp = new int[0];
    private int stampTick = 0;

    Preprocessor(CdclEngine engine) {
        this.e = engine;
    }

    void reset() {
        nextVivifyConflicts = 2500;
        vivifyRounds = 0;
        irredVivCursor = 0;
        lastVivifyAddedBinaries = false;
        stampTick = 0;
    }

    private void ensureLitArrays(int maxLit) {
        int need = maxLit + 2;
        if (disc.length < need) {
            disc = new int[need];
            fin = new int[need];
            low = new int[need];
            scc = new int[need];
            tarjanStack = new int[need];
            onStack = new boolean[need];
            iterStackNode = new int[need];
            iterStackIdx = new int[need];
            stamp = new int[need];
        }
    }

    // -----------------------------------------------------------------------
    // 1. BIG Tarjan SCC + Failed Literals + Stamp-Based Strengthening
    // -----------------------------------------------------------------------

    /**
     * Runs Tarjan SCC + DFS stamping on the binary implication graph at depth 0.
     * Returns false if UNSAT is proven.
     */
    boolean bigSimplify() {
        if (e.depth > 0) e.backtrack(0);
        if (e.inconsistent) return false;
        if (e.statBinaryClauses < 12 || e.numVars < 8) return true;

        int maxLit = 2 * e.numVars + 1;
        ensureLitArrays(maxLit);
        Arrays.fill(disc, 2, maxLit + 1, 0);
        Arrays.fill(fin, 2, maxLit + 1, 0);
        Arrays.fill(scc, 2, maxLit + 1, 0);
        Arrays.fill(onStack, 2, maxLit + 1, false);

        int timer = 0;
        int sccCount = 0;
        int tTop = 0;
        int[] failedUnits = new int[16];
        int failedLen = 0;

        // Iterative Tarjan SCC over binWatches (edge p -> q means p => q)
        for (int start = 2; start <= maxLit; start++) {
            if ((start & 511) == 0 && e.isTimeExpired()) return true;
            if (disc[start] != 0 || e.val[start] != 0 || e.binLen[start] == 0) continue;

            int top = 0;
            iterStackNode[top] = start;
            iterStackIdx[top] = 0;
            top++;
            disc[start] = low[start] = ++timer;
            tarjanStack[tTop++] = start;
            onStack[start] = true;

            while (top > 0) {
                int u = iterStackNode[top - 1];
                int idx = iterStackIdx[top - 1];
                int blen = e.binLen[u];
                int[] bw = e.binWatches[u];

                if (idx < blen) {
                    iterStackIdx[top - 1] = idx + 1;
                    int w = bw[idx];
                    if (e.val[w] != 0) continue;
                    if (disc[w] == 0) {
                        disc[w] = low[w] = ++timer;
                        tarjanStack[tTop++] = w;
                        onStack[w] = true;
                        iterStackNode[top] = w;
                        iterStackIdx[top] = 0;
                        top++;
                    } else if (onStack[w]) {
                        if (disc[w] < low[u]) low[u] = disc[w];
                    }
                } else {
                    top--;
                    fin[u] = ++timer;
                    if (top > 0) {
                        int parent = iterStackNode[top - 1];
                        if (low[u] < low[parent]) low[parent] = low[u];
                    }
                    if (low[u] == disc[u]) {
                        sccCount++;
                        int x;
                        do {
                            x = tarjanStack[--tTop];
                            onStack[x] = false;
                            scc[x] = sccCount;
                        } while (x != u);
                    }
                }
            }
        }

        // Check contradictions & failed literals from SCCs and DFS timestamps
        for (int v = 1; v <= e.numVars; v++) {
            int pos = v << 1;
            if (e.val[pos] != 0) continue;
            int neg = pos | 1;
            int sp = scc[pos], sn = scc[neg];
            if (sp != 0 && sp == sn) {
                // pos <-> neg => UNSAT!
                e.inconsistent = true;
                return false;
            }
            // Failed literal check via DFS tree ancestor-descendant: pos =>* neg means ~pos is unit!
            if (disc[pos] != 0 && disc[neg] != 0) {
                if (disc[pos] < disc[neg] && fin[neg] < fin[pos]) {
                    if (failedLen == failedUnits.length) failedUnits = Arrays.copyOf(failedUnits, failedLen * 2);
                    failedUnits[failedLen++] = neg;
                } else if (disc[neg] < disc[pos] && fin[pos] < fin[neg]) {
                    if (failedLen == failedUnits.length) failedUnits = Arrays.copyOf(failedUnits, failedLen * 2);
                    failedUnits[failedLen++] = pos;
                }
            }
        }

        // Apply any discovered failed literals at level 0
        if (failedLen > 0) {
            for (int i = 0; i < failedLen; i++) {
                int u = failedUnits[i];
                if (e.val[u] < 0) { e.inconsistent = true; return false; }
                if (e.val[u] == 0) e.assignLevel0(u);
            }
            if (e.propagate() != 0) { e.inconsistent = true; return false; }
        }

        // Stamp-based O(1) clause strengthening & binary subsumption on clauses up to length 16
        if (e.clauseCount > 0 && e.clauseCount <= 25_000) {
            boolean modified = false;
            final int[] arena = e.arena;
            final byte[] val = e.val;
            for (int i = 0; i < e.clauseCount; i++) {
                if ((i & 511) == 0 && e.isTimeExpired()) break;
                int cref = e.clauseRefs[i];
                int hdr0 = arena[cref];
                if (hdr0 < 0) continue;
                int clen = hdr0 & 0x0FFFFFFF;
                if (clen < 3 || clen > 16) continue;
                int base = cref + 2;

                boolean subsumed = false;
                int kept = 0;
                for (int aIdx = 0; aIdx < clen; aIdx++) {
                    int a = arena[base + aIdx];
                    byte va = val[a];
                    if (va > 0) { subsumed = true; break; }
                    if (va < 0) continue;

                    int da = disc[a], fa = fin[a];
                    int dna = disc[a ^ 1], fna = fin[a ^ 1];
                    boolean dropA = false;

                    for (int bIdx = 0; bIdx < clen; bIdx++) {
                        if (bIdx == aIdx) continue;
                        int b = arena[base + bIdx];
                        if (val[b] < 0) continue;
                        int db = disc[b], fb = fin[b];
                        if (db == 0) continue;
                        // Check ~a =>* b (subsumed by binary (a | b)!)
                        if (dna != 0 && dna <= db && fb <= fna) {
                            subsumed = true;
                            break;
                        }
                        // Check a =>* b (literal a is redundant because (a|b|R) & (~a|b) => (b|R)!)
                        // Break ties if a <-> b by keeping the smaller literal
                        if (da != 0 && da <= db && fb <= fa) {
                            if (scc[a] != scc[b] || a > b) {
                                dropA = true;
                                break;
                            }
                        }
                    }
                    if (subsumed) break;
                    if (!dropA) {
                        if (kept >= vivLits.length) vivLits = Arrays.copyOf(vivLits, vivLits.length * 2);
                        vivLits[kept++] = a;
                    }
                }

                if (subsumed) {
                    // Only safe to delete if subsumed by binary (irredundant or learned!)
                    // Wait: binary (a|b) is in binWatches (always entailed by F!). Deleting C is sound
                    // ONLY IF the binary path ~a =>* b doesn't depend on C itself?
                    // Wait: binWatches only contains BINARY clauses (length 2)! A clause C of length >= 3
                    // CANNOT be used as a binary edge unless learned from C — wait: if learned binary (a|b)
                    // is kept permanently in binWatches, then (a|b) |= C ALWAYS! So replacing C with
                    // the permanent binary (a|b) in binWatches preserves exact logical equivalence!
                    arena[cref] = hdr0 | 0x80000000;
                    e.arenaDead += clen + 2;
                    e.onClauseDeleted(hdr0);
                    modified = true;
                } else if (kept < clen) {
                    if (kept == 0) { e.inconsistent = true; return false; }
                    if (kept == 1) {
                        arena[cref] = hdr0 | 0x80000000;
                        e.arenaDead += clen + 2;
                        e.onClauseDeleted(hdr0);
                        if (e.val[vivLits[0]] < 0) { e.inconsistent = true; return false; }
                        if (e.val[vivLits[0]] == 0) {
                            e.assignLevel0(vivLits[0]);
                            if (e.propagate() != 0) { e.inconsistent = true; return false; }
                        }
                        modified = true;
                    } else if (kept == 2) {
                        arena[cref] = hdr0 | 0x80000000;
                        e.arenaDead += clen + 2;
                        e.onClauseDeleted(hdr0);
                        e.addBinaryDirect(vivLits[0], vivLits[1]);
                        modified = true;
                    } else {
                        // Mark old deleted and add strengthened replacement (or rewrite before compaction)
                        arena[cref] = hdr0 | 0x80000000;
                        e.arenaDead += clen + 2;
                        e.onClauseDeleted(hdr0);
                        boolean isLearned = (hdr0 & 0x10000000) != 0;
                        int oldLbd = arena[cref + 1] & 0x0FFF;
                        e.allocClausePublic(vivLits, kept, isLearned, Math.min(oldLbd, kept));
                        modified = true;
                    }
                }
            }
            if (modified) {
                e.compactArena();
                if (e.inconsistent || e.propagate() != 0) {
                    e.inconsistent = true;
                    return false;
                }
            }
        }
        return true;
    }

    // -----------------------------------------------------------------------
    // 2. Sorted-Prefix Clause Vivification (Inprocessing at depth 0)
    // -----------------------------------------------------------------------

    boolean shouldVivify() {
        return e.statConflicts >= nextVivifyConflicts && e.clauseCount >= 32;
    }

    /**
     * Budgeted Clause Vivification at depth 0 (Kissat / CaDiCaL style).
     * Strictly strengthens clauses via unit propagation; 100% sound in all modes.
     */
    boolean vivify() {
        if (e.depth > 0) e.backtrack(0);
        if (e.inconsistent) return false;
        if (e.propagate() != 0) { e.inconsistent = true; return false; }

        vivifyRounds++;
        // Budget: ~6% of search propagations, capped so vivification is always fast
        long propBudget = Math.max(25_000L, Math.min(300_000L, e.statPropagations / 16));
        long startProps = e.statPropagations;

        // Collect candidates:
        // 1. Core (tier 0) learned clauses first (highest value!)
        // 2. Mid (tier 1) learned clauses (oldest/surviving first, up to 2048 total learned)
        // 3. Sweep irredundant clauses (length 3..32, up to 2048) via rotating cursor
        int candN = 0;
        final int[] arena = e.arena;
        int learnedAdded = 0;
        for (int tierPass = 0; tierPass <= 1 && learnedAdded < 2048; tierPass++) {
            for (int i = 0; i < e.clauseCount && learnedAdded < 2048; i++) {
                int cref = e.clauseRefs[i];
                int hdr0 = arena[cref];
                if (hdr0 < 0 || (hdr0 & 0x10000000) == 0) continue;
                int tier = (hdr0 & 0x60000000) >>> 29;
                if (tier != tierPass) continue;
                int clen = hdr0 & 0x0FFFFFFF;
                if (clen < 3 || clen > 32) continue;
                if (candN == vivCandidates.length) {
                    vivCandidates = Arrays.copyOf(vivCandidates, candN * 2);
                }
                vivCandidates[candN++] = cref;
                learnedAdded++;
            }
        }
        if (e.clauseCount > 0) {
            int startCur = irredVivCursor % e.clauseCount;
            int irredAdded = 0;
            int scanned = 0;
            int idx = startCur;
            while (scanned < e.clauseCount && irredAdded < 2048) {
                int cref = e.clauseRefs[idx];
                int hdr0 = arena[cref];
                if (hdr0 >= 0 && (hdr0 & 0x10000000) == 0) {
                    int clen = hdr0 & 0x0FFFFFFF;
                    if (clen >= 3 && clen <= 32) {
                        if (candN == vivCandidates.length) {
                            vivCandidates = Arrays.copyOf(vivCandidates, candN * 2);
                        }
                        vivCandidates[candN++] = cref;
                        irredAdded++;
                    }
                }
                idx++;
                if (idx == e.clauseCount) idx = 0;
                scanned++;
            }
            irredVivCursor = idx;
        }

        if (candN == 0) {
            nextVivifyConflicts = e.statConflicts + 2000L * vivifyRounds;
            return true;
        }

        // Sort candidates by (firstLit, length) so shared literal prefixes reuse BCP trail!
        long[] sortKeys = new long[candN];
        for (int i = 0; i < candN; i++) {
            int cref = vivCandidates[i];
            int l0 = arena[cref + 2];
            int clen = arena[cref] & 0x0FFFFFFF;
            sortKeys[i] = ((long) l0 << 40) | ((long) (clen & 0xFF) << 32) | (cref & 0xFFFFFFFFL);
        }
        Arrays.sort(sortKeys);

        boolean anyChanged = false;
        lastVivifyAddedBinaries = false;
        int strengthenedCount = 0;
        int[] assumed = new int[64];
        int assumedLen = 0;

        for (int cIdx = 0; cIdx < candN; cIdx++) {
            if ((e.statPropagations - startProps) >= propBudget) break;
            if ((cIdx & 31) == 0 && e.isTimeExpired()) break;

            int cref = (int) sortKeys[cIdx];
            int hdr0 = e.arena[cref];
            if (hdr0 < 0) continue;
            int clen = hdr0 & 0x0FFFFFFF;
            if (clen < 3) continue;
            boolean learned = (hdr0 & 0x10000000) != 0;

            if (vivLits.length < clen) vivLits = new int[clen * 2];
            int base = cref + 2;
            for (int k = 0; k < clen; k++) vivLits[k] = e.arena[base + k];

            // Match longest reusable prefix already assumed on trail
            int match = 0;
            while (match < assumedLen && match < clen && assumed[match] == (vivLits[match] ^ 1)) {
                match++;
            }
            if (match < assumedLen) {
                e.backtrack(match, false);
                assumedLen = match;
            }

            // Temporarily hide cref so it cannot propagate itself (vivifyHiddenCref keeps its watch intact!)
            e.vivifyHiddenCref = cref;
            e.arena[cref] = hdr0 | 0x80000000;

            int newLen = 0;
            boolean satAlready = false;
            boolean shortened = false;

            try {
                // Keep already-assumed prefix literals (levels 1..match)
                for (int k = 0; k < match; k++) {
                    int lit = vivLits[k];
                    if (e.level[lit >>> 1] == 0 && e.val[lit] < 0) {
                        shortened = true; // level-0 false literal dropped!
                        continue;
                    }
                    if (e.level[lit >>> 1] == 0 && e.val[lit] > 0) {
                        satAlready = true;
                        break;
                    }
                    vivLits[newLen++] = lit;
                }

                if (!satAlready) {
                    for (int k = match; k < clen; k++) {
                        int lit = vivLits[k];
                        byte vl = e.val[lit];
                        if (vl < 0) {
                            // lit is ALREADY implied FALSE by previous ~vivLits -> DROP lit!
                            shortened = true;
                            continue;
                        }
                        if (vl > 0) {
                            // lit is ALREADY implied TRUE by previous ~vivLits!
                            if (e.level[lit >>> 1] == 0) {
                                satAlready = true;
                                break;
                            }
                            // Truncate clause to (vivLits[0..newLen-1] | lit) if strictly shorter!
                            vivLits[newLen++] = lit;
                            if (newLen < clen) {
                                shortened = true;
                            } else if (learned) {
                                // Learned clause completely implied -> delete!
                                satAlready = true;
                            }
                            break;
                        }
                        // Assume ~lit at next decision level and propagate
                        int neg = lit ^ 1;
                        if (assumedLen >= assumed.length) assumed = Arrays.copyOf(assumed, assumed.length * 2);
                        assumed[assumedLen++] = neg;
                        e.pushVivifyDecision(neg);
                        vivLits[newLen++] = lit;

                        int conflict = e.propagate();
                        if (conflict != 0) {
                            // Conflict! The subset (vivLits[0..newLen-1]) is entailed!
                            if (newLen < clen) {
                                shortened = true;
                            }
                            // Pop the conflicting assumption so any reused prefix stays conflict-free with qhead == trailEnd
                            assumedLen--;
                            e.backtrack(assumedLen, false);
                            break;
                        }
                    }
                }
            } finally {
                // Restore cref header and clear hidden marker (watch entries remain intact!)
                e.arena[cref] = hdr0;
                e.vivifyHiddenCref = -1;
            }

            if (satAlready) {
                e.backtrack(0, false);
                assumedLen = 0;
                e.arena[cref] = hdr0 | 0x80000000;
                e.arenaDead += clen + 2;
                e.onClauseDeleted(hdr0);
                anyChanged = true;
                strengthenedCount++;
            } else if (shortened && newLen < clen) {
                e.backtrack(0, false);
                assumedLen = 0;
                e.arena[cref] = hdr0 | 0x80000000;
                e.arenaDead += clen + 2;
                e.onClauseDeleted(hdr0);
                anyChanged = true;
                strengthenedCount++;

                if (newLen == 0) {
                    e.inconsistent = true;
                    return false;
                } else if (newLen == 1) {
                    if (e.val[vivLits[0]] < 0) { e.inconsistent = true; return false; }
                    if (e.val[vivLits[0]] == 0) {
                        e.assignLevel0(vivLits[0]);
                        if (e.propagate() != 0) { e.inconsistent = true; return false; }
                    }
                } else if (newLen == 2) {
                    e.addBinaryDirect(vivLits[0], vivLits[1]);
                    lastVivifyAddedBinaries = true;
                } else {
                    int oldLbd = e.arena[cref + 1] & 0x0FFF;
                    e.allocClausePublic(vivLits, newLen, learned, Math.min(oldLbd, newLen));
                }
            }
        }

        if (e.depth > 0) e.backtrack(0, false);
        if (anyChanged) {
            e.compactArena();
            if (e.inconsistent || e.propagate() != 0) {
                e.inconsistent = true;
                return false;
            }
        }

        // Schedule next vivification adaptively (more frequent if productive!)
        long baseInterval = (strengthenedCount > 16) ? 1500L : 4000L;
        nextVivifyConflicts = e.statConflicts + baseInterval + 500L * vivifyRounds;
        return true;
    }

    // -----------------------------------------------------------------------
    // 3. Implicit AMO Clique Extraction from Binary Clauses
    // -----------------------------------------------------------------------

    /**
     * Mines maximal mutual-exclusion cliques (size >= 4) from binary clauses (~a | ~b).
     * Returns newly discovered AMO cliques (each int[] has distinct literals where at most 1 can be true).
     */
    java.util.ArrayList<int[]> mineBinaryAmoCliques(int maxCliques) {
        java.util.ArrayList<int[]> found = new java.util.ArrayList<>();
        if (e.statBinaryClauses < 12 || e.numVars > 50_000) return found;

        int maxLit = 2 * e.numVars + 1;
        ensureLitArrays(maxLit);

        // Collect candidate literals with binary degree >= 3
        int[] cands = new int[Math.min(maxLit, 65536)];
        int candN = 0;
        for (int l = 2; l <= maxLit; l++) {
            if (e.val[l] == 0 && e.binLen[l] >= 3) {
                if (candN == cands.length) cands = Arrays.copyOf(cands, candN * 2);
                cands[candN++] = l;
            }
        }
        if (candN < 4) return found;

        // Sort candidates by descending binary degree
        long[] order = new long[candN];
        for (int i = 0; i < candN; i++) {
            int l = cands[i];
            order[i] = ((long) (1_000_000 - Math.min(e.binLen[l], 999_999)) << 32) | (l & 0xFFFFFFFFL);
        }
        Arrays.sort(order);

        boolean[] used = new boolean[maxLit + 2];
        int[] clique = new int[64];
        int[] pool = new int[64];
        int workOps = 0;

        for (int idx = 0; idx < candN && found.size() < maxCliques && workOps < 200_000; idx++) {
            if ((idx & 63) == 0 && e.isTimeExpired()) break;
            int seed = (int) order[idx];
            if (used[seed] || e.val[seed] != 0) continue;

            // Pool = all literals x != seed such that (~seed | ~x) exists (i.e., x^1 is in binWatches[seed])
            int blen = e.binLen[seed];
            workOps += blen;
            int[] bw = e.binWatches[seed];
            int poolN = 0;
            int tick = ++stampTick;
            stamp[seed] = tick;
            for (int i = 0; i < blen; i++) {
                int x = bw[i] ^ 1;
                if (x != seed && e.val[x] == 0 && stamp[x] != tick && e.binLen[x] >= 3) {
                    stamp[x] = tick;
                    if (poolN == pool.length) pool = Arrays.copyOf(pool, poolN * 2);
                    pool[poolN++] = x;
                }
            }
            if (poolN < 3) continue;

            int cLen = 0;
            clique[cLen++] = seed;

            // Greedily extend clique by intersecting with pool
            while (poolN > 0) {
                // Pick literal in pool with highest degree (or first unused!)
                int pickIdx = -1;
                int bestDeg = -1;
                for (int i = 0; i < poolN; i++) {
                    int x = pool[i];
                    int deg = e.binLen[x] + (used[x] ? 0 : 10000);
                    if (deg > bestDeg) { bestDeg = deg; pickIdx = i; }
                }
                int pick = pool[pickIdx];
                if (cLen == clique.length) clique = Arrays.copyOf(clique, cLen * 2);
                clique[cLen++] = pick;

                // Filter pool to only literals mutually exclusive with pick
                int ptick = ++stampTick;
                int pblen = e.binLen[pick];
                workOps += pblen + poolN;
                int[] pbw = e.binWatches[pick];
                for (int i = 0; i < pblen; i++) {
                    stamp[pbw[i] ^ 1] = ptick;
                }
                int newPoolN = 0;
                for (int i = 0; i < poolN; i++) {
                    int y = pool[i];
                    if (y != pick && stamp[y] == ptick) {
                        pool[newPoolN++] = y;
                    }
                }
                poolN = newPoolN;
            }

            if (cLen >= 4) {
                int[] res = Arrays.copyOf(clique, cLen);
                found.add(res);
                for (int l : res) used[l] = true;
            }
        }
        return found;
    }
}
