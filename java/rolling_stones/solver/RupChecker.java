package rolling_stones.solver;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Independent Reverse Unit Propagation (RUP) proof verifier for pure-CNF UNSAT refutations.
 *
 * Given a list of original clauses F (in DIMACS signed external or internal literal format)
 * and a sequence of derived clauses D_1, ..., D_m ending with the empty clause [], verifies
 * from scratch (using only plain unit propagation, completely independent of CdclEngine!)
 * that for each k = 1..m:
 *     (F union {D_1, ..., D_{k-1}} union {~l : l in D_k}) derives a contradiction by BCP.
 */
public final class RupChecker {

    private RupChecker() {}

    /**
     * Independently verify a RUP refutation over internal literals (lit = (v<<1) | neg).
     * Returns true iff every proof step is a valid RUP clause and the empty clause is derived.
     */
    public static boolean verifyInternal(int numVars, List<int[]> originalClauses, List<int[]> proofClauses) {
        if (proofClauses == null || proofClauses.isEmpty()) return false;
        int maxLit = 2 * numVars + 2;
        byte[] val = new byte[maxLit + 2];
        int[] trail = new int[numVars + 8];

        // Store clauses in simple adjacency watch lists (2-watched literals for speed, 100% standalone)
        ArrayList<int[]> db = new ArrayList<>(originalClauses.size() + proofClauses.size() + 8);
        int[][] watches = new int[maxLit + 2][];
        int[] wLen = new int[maxLit + 2];
        int baseTrailEnd = 0;

        // Load original clauses (normalizing duplicates & tautologies)
        int[] seen = new int[numVars + 2];
        int seenTick = 0;
        for (int[] raw : originalClauses) {
            if (raw.length == 0) return true;
            seenTick++;
            int[] tmp = new int[raw.length];
            int k = 0;
            boolean taut = false;
            for (int l : raw) {
                int v = l >>> 1;
                int s = (l & 1) == 0 ? seenTick : -seenTick;
                if (seen[v] == s) continue;
                if (seen[v] == -s) { taut = true; break; }
                seen[v] = s;
                tmp[k++] = l;
            }
            if (taut) continue;
            if (k == 0) return true;
            if (k == 1) {
                int u = tmp[0];
                if (val[u] < 0) return true;
                if (val[u] == 0) {
                    val[u] = 1;
                    val[u ^ 1] = -1;
                    trail[baseTrailEnd++] = u;
                }
            } else {
                int[] cl = Arrays.copyOf(tmp, k);
                int cid = db.size();
                db.add(cl);
                addWatch(watches, wLen, cl[0] ^ 1, cid);
                addWatch(watches, wLen, cl[1] ^ 1, cid);
            }
        }
        int basePropEnd = propagatePlain(val, trail, baseTrailEnd, 0, db, watches, wLen);
        if (basePropEnd < 0) return true;
        baseTrailEnd = basePropEnd;

        boolean derivedEmpty = false;
        for (int[] step : proofClauses) {
            if (step.length == 0) {
                // Empty clause must already conflict at root (or by propagating current base)!
                int res = propagatePlain(val, trail, baseTrailEnd, baseTrailEnd, db, watches, wLen);
                if (res < 0) {
                    derivedEmpty = true;
                    break;
                }
                // Check if any clause in db is completely falsified at root
                if (hasFalsifiedClause(db, val)) {
                    derivedEmpty = true;
                    break;
                }
                return false;
            }

            // Test RUP: assume ~l for every literal l in step
            int tEnd = baseTrailEnd;
            boolean rupOk = false;
            for (int l : step) {
                int neg = l ^ 1;
                byte vn = val[neg];
                if (vn < 0) {
                    // l is already TRUE under current assumptions -> ~l immediately conflicts!
                    rupOk = true;
                    break;
                }
                if (vn == 0) {
                    val[neg] = 1;
                    val[l] = -1;
                    trail[tEnd++] = neg;
                }
            }
            if (!rupOk) {
                int pRes = propagatePlain(val, trail, tEnd, baseTrailEnd, db, watches, wLen);
                if (pRes < 0) {
                    rupOk = true;
                    tEnd = -pRes - 1;
                } else {
                    tEnd = pRes;
                }
            }

            // Undo temporary probe assignments back to baseTrailEnd
            for (int i = tEnd - 1; i >= baseTrailEnd; i--) {
                int lit = trail[i];
                val[lit] = 0;
                val[lit ^ 1] = 0;
            }

            if (!rupOk) {
                return false; // Proof step is NOT RUP-implied!
            }

            // Step verified! Add it to db (and propagate if unit!)
            if (step.length == 1) {
                int u = step[0];
                if (val[u] < 0) {
                    derivedEmpty = true;
                    break;
                }
                if (val[u] == 0) {
                    val[u] = 1;
                    val[u ^ 1] = -1;
                    trail[baseTrailEnd++] = u;
                    int pRes = propagatePlain(val, trail, baseTrailEnd, baseTrailEnd - 1, db, watches, wLen);
                    if (pRes < 0) {
                        derivedEmpty = true;
                        break;
                    }
                    baseTrailEnd = pRes;
                }
            } else {
                int[] copy = Arrays.copyOf(step, step.length);
                int cid = db.size();
                db.add(copy);
                addWatch(watches, wLen, copy[0] ^ 1, cid);
                addWatch(watches, wLen, copy[1] ^ 1, cid);
                // Re-check if newly added clause is already unit or falsified at base level
                int unCnt = 0, unLit = 0;
                boolean sat = false;
                for (int l : copy) {
                    if (val[l] > 0) { sat = true; break; }
                    if (val[l] == 0) { unCnt++; unLit = l; }
                }
                if (!sat) {
                    if (unCnt == 0) {
                        derivedEmpty = true;
                        break;
                    }
                    if (unCnt == 1) {
                        val[unLit] = 1;
                        val[unLit ^ 1] = -1;
                        trail[baseTrailEnd++] = unLit;
                        int pRes = propagatePlain(val, trail, baseTrailEnd, baseTrailEnd - 1, db, watches, wLen);
                        if (pRes < 0) {
                            derivedEmpty = true;
                            break;
                        }
                        baseTrailEnd = pRes;
                    }
                }
            }
        }
        return derivedEmpty;
    }

    private static boolean hasFalsifiedClause(ArrayList<int[]> db, byte[] val) {
        for (int[] cl : db) {
            boolean allFalse = true;
            for (int l : cl) {
                if (val[l] >= 0) { allFalse = false; break; }
            }
            if (allFalse) return true;
        }
        return false;
    }

    private static void addWatch(int[][] watches, int[] wLen, int p, int cid) {
        int[] arr = watches[p];
        int len = wLen[p];
        if (arr == null) {
            arr = new int[4];
            watches[p] = arr;
        } else if (len == arr.length) {
            arr = Arrays.copyOf(arr, len * 2);
            watches[p] = arr;
        }
        arr[len] = cid;
        wLen[p] = len + 1;
    }

    /**
     * Plain 2-watched BCP.
     * Returns new trailEnd (>= 0) on no conflict, or -(trailEnd + 1) (< 0) on conflict!
     */
    private static int propagatePlain(byte[] val, int[] trail, int tEnd, int qhead,
                                      ArrayList<int[]> db, int[][] watches, int[] wLen) {
        while (qhead < tEnd) {
            int p = trail[qhead++];
            int f = p ^ 1;
            int len = wLen[p];
            if (len == 0) continue;
            int[] wl = watches[p];
            int out = 0;
            int i = 0;
            while (i < len) {
                int cid = wl[i++];
                int[] cl = db.get(cid);
                int lit0 = cl[0], lit1 = cl[1];
                if (lit0 == f) {
                    cl[0] = lit1;
                    cl[1] = f;
                    lit0 = lit1;
                }
                if (val[lit0] > 0) {
                    wl[out++] = cid;
                    continue;
                }
                int repl = -1;
                for (int k = 2; k < cl.length; k++) {
                    if (val[cl[k]] >= 0) { repl = k; break; }
                }
                if (repl >= 0) {
                    int rlit = cl[repl];
                    cl[1] = rlit;
                    cl[repl] = f;
                    addWatch(watches, wLen, rlit ^ 1, cid);
                } else {
                    wl[out++] = cid;
                    if (val[lit0] < 0) {
                        while (i < len) wl[out++] = wl[i++];
                        wLen[p] = out;
                        return -(tEnd + 1);
                    }
                    val[lit0] = 1;
                    val[lit0 ^ 1] = -1;
                    trail[tEnd++] = lit0;
                }
            }
            wLen[p] = out;
        }
        return tEnd;
    }
}
