package rolling_stones.solver;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;

/**
 * Automatic XOR-Constraint Extractor + GF(2) Bitset Gaussian Elimination Engine.
 *
 * 1. Scans CNF (binary equivalences/XORs + 3-literal & 4-literal XOR clause groups)
 *    to automatically recover linear GF(2) parity equations (x_1 ^ ... ^ x_k = rhs).
 * 2. Performs fast 64-bit word (long[]) Gauss-Jordan RREF at level 0:
 *    - Proves pure GF(2) contradictions (Tseitin, impossible Lights Out) in 0 conflicts!
 *    - Solves full-rank GF(2) systems (Lights Out, XorShift linear layers) to units in <1ms!
 *    - Extracts binary equivalences (weight-2 rows) directly into CdclEngine!
 * 3. For remaining multi-variable XOR rows (weight >= 3), runs incremental 2-watched-column
 *    row-echelon propagation inside CDCL search (Han & Jiang / CryptoMiniSat style):
 *    - ZERO undo work on backtrack (row operations are globally valid GF(2) equivalences)!
 *    - Exact clausal reason snapshots for conflict analysis!
 */
final class XorEngine {

    private final CdclEngine e;

    // Compact column mapping: only variables appearing in XORs get columns 0..numCols-1
    private int numCols = 0;
    private int numWords = 0;
    private int[] colToVar = new int[0];
    private int[] varToCol = new int[0];

    // Reduced matrix rows (each row is numWords longs + boolean rhs)
    private int numRows = 0;
    private long[][] mat = new long[0][];
    private boolean[] rhs = new boolean[0];

    // Incremental watched-column echelon state
    private int[] basicCol = new int[0];  // unique pivot column of row r
    private int[] watchCol = new int[0];  // second watched column of row r
    private int[][] colWatchRows = new int[0][]; // rows watching col (either basic or watch)
    private int[] colWatchLen = new int[0];

    // Reason snapshots for propagations & conflicts caused by XOR rows
    // Indexed by reason slot (allocated lazily on trail, reset on backtrack!)
    private int[][] reasonClauses = new int[64][];
    private int reasonTop = 0;
    private int[] reasonMarkAtDepth = new int[64];

    boolean active = false;
    int extractedXors = 0;
    int derivedUnits = 0;

    // Explicitly added parity equations (via ISolver.addParity / native XOR emission)
    private final ArrayList<RawXor> explicitXors = new ArrayList<>();
    boolean explicitDirty = false;
    private boolean explicitFallbackToCnf = false;

    // Globally valid units discovered during in-search pivoting (re-asserted at level 0!)
    private int[] derivedGlobalUnits = new int[16];
    private int derivedGlobalUnitCount = 0;

    XorEngine(CdclEngine engine) {
        this.e = engine;
    }

    void reset() {
        clearMatrixState();
        explicitXors.clear();
        explicitDirty = false;
        explicitFallbackToCnf = false;
        derivedGlobalUnitCount = 0;
    }

    boolean flushDerivedGlobalUnits() {
        if (derivedGlobalUnitCount == 0) return true;
        if (e.depth > 0) e.backtrack(0);
        for (int i = 0; i < derivedGlobalUnitCount; i++) {
            int lit = derivedGlobalUnits[i];
            if (e.val[lit] < 0) {
                e.inconsistent = true;
                return false;
            }
            if (e.val[lit] == 0) {
                e.assignLevel0(lit);
            }
        }
        derivedGlobalUnitCount = 0;
        if (e.propagate() != 0) {
            e.inconsistent = true;
            return false;
        }
        return true;
    }

    private void recordDerivedGlobalUnit(int lit) {
        if (derivedGlobalUnitCount == derivedGlobalUnits.length) {
            derivedGlobalUnits = Arrays.copyOf(derivedGlobalUnits, derivedGlobalUnits.length * 2);
        }
        derivedGlobalUnits[derivedGlobalUnitCount++] = lit;
    }

    private void clearMatrixState() {
        numCols = 0;
        numWords = 0;
        numRows = 0;
        active = false;
        extractedXors = 0;
        derivedUnits = 0;
        reasonTop = 0;
    }

    boolean hasExplicitXors() {
        return !explicitXors.isEmpty();
    }

    /**
     * Switch explicit XOR handling into pure-CNF proof-recording mode.
     * Caller (CdclEngine.setRecordProof) has already backtracked to depth 0 and snapshotted
     * existing trail units and binWatches (including length 1 & 2 explicit parities); here we
     * encode any un-encoded explicit parities of length >= 3 via e.addClause so they are both
     * enforced and recorded in e.proofOrigClauses for independent RUP verification.
     */
    boolean enableProofMode() {
        if (e.depth > 0) e.backtrack(0);
        clearMatrixState();
        explicitDirty = false;
        boolean alreadyCnf = explicitFallbackToCnf;
        explicitFallbackToCnf = true;
        if (!alreadyCnf && !explicitXors.isEmpty()) {
            for (RawXor rx : explicitXors) {
                if (rx.vars.length >= 3) {
                    if (!encodeXorToCnf(rx.vars, rx.rhs)) {
                        e.inconsistent = true;
                        return false;
                    }
                }
            }
        }
        return !e.inconsistent;
    }

    private boolean add2XorClauses(int v0, int v1, boolean rhs) {
        int l0 = v0 << 1, l1 = v1 << 1;
        int[] bin = new int[2];
        if (rhs) {
            bin[0] = l0;     bin[1] = l1;     if (!e.addClause(bin, 2)) return false;
            bin[0] = l0 ^ 1; bin[1] = l1 ^ 1; if (!e.addClause(bin, 2)) return false;
        } else {
            bin[0] = l0 ^ 1; bin[1] = l1;     if (!e.addClause(bin, 2)) return false;
            bin[0] = l0;     bin[1] = l1 ^ 1; if (!e.addClause(bin, 2)) return false;
        }
        return true;
    }

    /**
     * Add an explicit parity constraint: even==true => sum(lits) == 0 (mod 2),
     * even==false => sum(lits) == 1 (mod 2). Returns false on immediate level-0 contradiction.
     */
    boolean addExplicitParity(int[] internalLits, int len, boolean even) {
        if (e.depth > 0) e.backtrack(0);
        if (e.inconsistent) return false;
        boolean rhs = !even;
        int[] vars = new int[len];
        int vn = 0;
        for (int i = 0; i < len; i++) {
            int l = internalLits[i];
            if ((l & 1) == 1) rhs = !rhs;
            vars[vn++] = l >>> 1;
        }
        Arrays.sort(vars, 0, vn);
        // Cancel duplicate pairs (v ^ v = 0) and fold level-0 assigned vars!
        int out = 0;
        int i = 0;
        while (i < vn) {
            if (i + 1 < vn && vars[i] == vars[i + 1]) {
                i += 2; // v ^ v = 0
                continue;
            }
            int v = vars[i++];
            byte vv = e.val[v << 1];
            if (vv > 0) {
                rhs = !rhs;
            } else if (vv == 0) {
                vars[out++] = v;
            }
        }
        if (out == 0) {
            if (rhs) {
                if (e.recordProof) e.addClause(CdclEngine.EMPTY_INT, 0);
                e.inconsistent = true;
                return false;
            }
            return true;
        }
        if (out == 1) {
            int lit = rhs ? (vars[0] << 1) : ((vars[0] << 1) | 1);
            explicitXors.add(new RawXor(new int[]{vars[0]}, rhs));
            if (e.recordProof) {
                return e.addClause(new int[]{lit}, 1);
            }
            if (e.val[lit] < 0) { e.inconsistent = true; return false; }
            if (e.val[lit] == 0) {
                e.assignLevel0(lit);
                if (e.propagate() != 0) { e.inconsistent = true; return false; }
            }
            return true;
        }
        int[] trimmed = Arrays.copyOf(vars, out);
        RawXor rx = new RawXor(trimmed, rhs);
        explicitXors.add(rx);
        if (out == 2) {
            if (e.recordProof) {
                return add2XorClauses(trimmed[0], trimmed[1], rhs);
            }
            int l0 = trimmed[0] << 1, l1 = trimmed[1] << 1;
            if (rhs) {
                e.addBinaryDirect(l0, l1);
                e.addBinaryDirect(l0 ^ 1, l1 ^ 1);
            } else {
                e.addBinaryDirect(l0 ^ 1, l1);
                e.addBinaryDirect(l0, l1 ^ 1);
            }
        }
        if (explicitFallbackToCnf || e.recordProof) {
            return encodeXorToCnf(trimmed, rhs);
        }
        explicitDirty = true;
        return true;
    }

    /** Fallback Tseitin 3-XOR CNF encoding if an explicit XOR system exceeds 4096 variables. */
    private boolean encodeXorToCnf(int[] vars, boolean rhs) {
        int n = vars.length;
        if (n <= 2) return true;
        int cur = vars[0];
        for (int i = 1; i < n - 1; i++) {
            int nextV = vars[i];
            int aux = e.allocInternalAuxVar();
            // aux <=> cur ^ nextV  (i.e. aux ^ cur ^ nextV = 0)
            if (!add3XorClauses(cur, nextV, aux, false)) return false;
            cur = aux;
        }
        // cur ^ vars[n-1] = rhs (use addClause so level-0 assigned literals fold & propagate safely!)
        int l0 = cur << 1, l1 = vars[n - 1] << 1;
        int[] bin = new int[2];
        if (rhs) {
            bin[0] = l0;     bin[1] = l1;     if (!e.addClause(bin, 2)) return false;
            bin[0] = l0 ^ 1; bin[1] = l1 ^ 1; if (!e.addClause(bin, 2)) return false;
        } else {
            bin[0] = l0 ^ 1; bin[1] = l1;     if (!e.addClause(bin, 2)) return false;
            bin[0] = l0;     bin[1] = l1 ^ 1; if (!e.addClause(bin, 2)) return false;
        }
        return e.propagate() == 0;
    }

    private boolean add3XorClauses(int v0, int v1, int v2, boolean rhs) {
        int a = v0 << 1, b = v1 << 1, c = v2 << 1;
        int[] cl = new int[3];
        // Clauses forbid assignments with wrong parity (s0 ^ s1 ^ s2 == rhs ? even : odd)
        for (int m = 0; m < 8; m++) {
            int p0 = (m >> 2) & 1, p1 = (m >> 1) & 1, p2 = m & 1;
            // Assignment (x0 = 1-p0, x1 = 1-p1, x2 = 1-p2) falsifies clause (a^p0 | b^p1 | c^p2)
            // Wait: literal (v<<1)|p is FALSE when x = (p == 0 ? 0 : 1)!
            int x0 = p0, x1 = p1, x2 = p2;
            boolean par = ((x0 ^ x1 ^ x2) == 1);
            if (par != rhs) {
                cl[0] = a | p0;
                cl[1] = b | p1;
                cl[2] = c | p2;
                if (!e.addClause(cl, 3)) return false;
            }
        }
        return true;
    }

    boolean verifyExplicitXors(byte[] val) {
        for (RawXor rx : explicitXors) {
            boolean par = false;
            for (int v : rx.vars) {
                if (val[v << 1] > 0) par = !par;
            }
            if (par != rx.rhs) return false;
        }
        return true;
    }

    // -----------------------------------------------------------------------
    // 1. Automatic XOR Extraction from Binary, Ternary & 4-ary CNF Clauses
    // -----------------------------------------------------------------------

    private static final class RawXor {
        final int[] vars; // sorted positive internal var IDs
        final boolean rhs;
        RawXor(int[] vars, boolean rhs) {
            this.vars = vars;
            this.rhs = rhs;
        }
    }

    /**
     * Extract XOR equations from CNF clauses using a zero-boxing primitive open-addressed
     * hash table, then run level-0 Gauss-Jordan RREF.
     * Returns false if GF(2) proves level-0 UNSAT.
     */
    boolean extractAndEliminate() {
        if (e.depth > 0) e.backtrack(0);
        if (e.inconsistent) return false;
        explicitDirty = false;
        clearMatrixState();
        final boolean hasExplicit = !explicitXors.isEmpty();
        if (!hasExplicit && (e.numVars < 3 || e.clauseCount < 4 || e.clauseCount > 120_000)) return true;

        final int[] arena = e.arena;
        final byte[] val = e.val;

        ArrayList<RawXor> xors = new ArrayList<>(explicitXors.size() + 16);
        xors.addAll(explicitXors);

        // Fast count of ternary & 4-ary irredundant clauses (zero allocations!)
        int cnt3 = 0, cnt4 = 0;
        if (e.clauseCount >= 4 && e.clauseCount <= 120_000) {
            for (int i = 0; i < e.clauseCount; i++) {
                int cref = e.clauseRefs[i];
                int hdr0 = arena[cref];
                if (hdr0 < 0 || (hdr0 & 0x10000000) != 0) continue;
                int clen = hdr0 & 0x0FFFFFFF;
                if (clen == 3) cnt3++;
                else if (clen == 4) cnt4++;
            }
        }
        if (!hasExplicit && cnt3 < 4 && cnt4 < 8) return true;

        // A. Zero-boxing primitive open-addressed hash table for 3-XORs!
        // Table keys: packed 63-bit key (v0:21, v1:21, v2:21) + 1 (0 = empty)
        // Table vals: bit 0..7 = evenMask, bit 8..15 = oddMask
        if (cnt3 >= 4 && e.numVars < (1 << 21)) {
            int cap = 16;
            while (cap < cnt3 * 2) cap <<= 1;
            int mask = cap - 1;
            long[] keys = new long[cap];
            int[] masks = new int[cap];

            for (int i = 0; i < e.clauseCount; i++) {
                if ((i & 1023) == 0 && e.isTimeExpired()) { explicitDirty = hasExplicit; return true; }
                int cref = e.clauseRefs[i];
                int hdr0 = arena[cref];
                if (hdr0 < 0 || (hdr0 & 0x10000000) != 0 || (hdr0 & 0x0FFFFFFF) != 3) continue;
                int base = cref + 2;
                int l0 = arena[base], l1 = arena[base + 1], l2 = arena[base + 2];
                if ((val[l0] | val[l1] | val[l2]) != 0) continue;
                int v0 = l0 >>> 1, v1 = l1 >>> 1, v2 = l2 >>> 1;
                int s0 = l0 & 1, s1 = l1 & 1, s2 = l2 & 1;
                if (v0 > v1) { int t = v0; v0 = v1; v1 = t; t = s0; s0 = s1; s1 = t; }
                if (v1 > v2) { int t = v1; v1 = v2; v2 = t; t = s1; s1 = s2; s2 = t; }
                if (v0 > v1) { int t = v0; v0 = v1; v1 = t; t = s0; s0 = s1; s1 = t; }
                if (v0 == v1 || v1 == v2) continue;

                long key = (((long) v0 << 42) | ((long) v1 << 21) | (long) v2) + 1L;
                int pattern = (s0 << 2) | (s1 << 1) | s2;
                int parity = (s0 ^ s1 ^ s2);
                int bit = 1 << (pattern + (parity << 3));

                int slot = (int) ((key ^ (key >>> 33)) * 0xff51afd7ed558ccdL) & mask;
                while (true) {
                    long k = keys[slot];
                    if (k == 0L) {
                        keys[slot] = key;
                        masks[slot] = bit;
                        break;
                    }
                    if (k == key) {
                        masks[slot] |= bit;
                        break;
                    }
                    slot = (slot + 1) & mask;
                }
            }

            // 0x69 in low byte forbids all 4 even-parity assignments => v0 ^ v1 ^ v2 = 1 (rhs = true);
            // 0x96 in high byte forbids all 4 odd-parity assignments  => v0 ^ v1 ^ v2 = 0 (rhs = false).
            for (int slot = 0; slot < cap; slot++) {
                int m = masks[slot];
                if (m == 0) continue;
                boolean forbidsEven = (m & 0xFF) == 0x69;
                boolean forbidsOdd  = ((m >>> 8) & 0xFF) == 0x96;
                if (forbidsEven && forbidsOdd) {
                    e.inconsistent = true;
                    return false;
                }
                if (forbidsEven || forbidsOdd) {
                    long key = keys[slot] - 1L;
                    int v0 = (int) (key >>> 42);
                    int v1 = (int) ((key >>> 21) & 0x1FFFFFL);
                    int v2 = (int) (key & 0x1FFFFFL);
                    xors.add(new RawXor(new int[]{v0, v1, v2}, forbidsEven));
                }
            }
        }

        // B. 4-XORs via zero-boxing 64-bit key (only if numVars < 65536 and cnt4 >= 8 and cnt4 <= 25000)
        if (cnt4 >= 8 && cnt4 <= 25_000 && e.numVars < 65536) {
            int cap = 16;
            while (cap < cnt4 * 2) cap <<= 1;
            int mask = cap - 1;
            long[] keys = new long[cap];
            int[] masks = new int[cap];

            for (int i = 0; i < e.clauseCount; i++) {
                if ((i & 1023) == 0 && e.isTimeExpired()) { explicitDirty = hasExplicit; return true; }
                int cref = e.clauseRefs[i];
                int hdr0 = arena[cref];
                if (hdr0 < 0 || (hdr0 & 0x10000000) != 0 || (hdr0 & 0x0FFFFFFF) != 4) continue;
                int base = cref + 2;
                int l0 = arena[base], l1 = arena[base + 1], l2 = arena[base + 2], l3 = arena[base + 3];
                if ((val[l0] | val[l1] | val[l2] | val[l3]) != 0) continue;
                int v0 = l0 >>> 1, v1 = l1 >>> 1, v2 = l2 >>> 1, v3 = l3 >>> 1;
                int s0 = l0 & 1, s1 = l1 & 1, s2 = l2 & 1, s3 = l3 & 1;
                // 4-element sorting network
                if (v0 > v1) { int t = v0; v0 = v1; v1 = t; t = s0; s0 = s1; s1 = t; }
                if (v2 > v3) { int t = v2; v2 = v3; v3 = t; t = s2; s2 = s3; s3 = t; }
                if (v0 > v2) { int t = v0; v0 = v2; v2 = t; t = s0; s0 = s2; s2 = t; }
                if (v1 > v3) { int t = v1; v1 = v3; v3 = t; t = s1; s1 = s3; s3 = t; }
                if (v1 > v2) { int t = v1; v1 = v2; v2 = t; t = s1; s1 = s2; s2 = t; }
                if (v0 == v1 || v1 == v2 || v2 == v3) continue;

                long key = ((long) v0 << 48) | ((long) v1 << 32) | ((long) v2 << 16) | (long) v3;
                if (key == 0L) continue;
                int pattern = (s0 << 3) | (s1 << 2) | (s2 << 1) | s3;
                int parity = s0 ^ s1 ^ s2 ^ s3;
                int bit = 1 << (pattern + (parity << 4));

                int slot = (int) ((key ^ (key >>> 33)) * 0xff51afd7ed558ccdL) & mask;
                while (true) {
                    long k = keys[slot];
                    if (k == 0L) { keys[slot] = key; masks[slot] = bit; break; }
                    if (k == key) { masks[slot] |= bit; break; }
                    slot = (slot + 1) & mask;
                }
            }

            for (int slot = 0; slot < cap; slot++) {
                int m = masks[slot];
                if (m == 0) continue;
                // 0x9669 forbids all 8 even-parity 4-tuples (0000,0011,0101,0110,1001,1010,1100,1111) => rhs = true (odd);
                // 0x6996 forbids all 8 odd-parity 4-tuples  (0001,0010,0100,0111,1000,1011,1101,1110) => rhs = false (even).
                boolean forbidsEven = (m & 0xFFFF) == 0x9669;
                boolean forbidsOdd  = ((m >>> 16) & 0xFFFF) == 0x6996;
                if (forbidsEven && forbidsOdd) { e.inconsistent = true; return false; }
                if (forbidsEven || forbidsOdd) {
                    long key = keys[slot];
                    int v0 = (int) ((key >>> 48) & 0xFFFFL);
                    int v1 = (int) ((key >>> 32) & 0xFFFFL);
                    int v2 = (int) ((key >>> 16) & 0xFFFFL);
                    int v3 = (int) (key & 0xFFFFL);
                    xors.add(new RawXor(new int[]{v0, v1, v2, v3}, forbidsEven));
                }
            }
        }

        // Only bother extracting 2-XORs (binary equivalences) if we have explicit XORs or >= 2 higher-order XORs!
        if (!hasExplicit && xors.size() < 2) return true;

        // B. Extract binary 2-XORs (u ^ v = 0 or u ^ v = 1) involving variables touching the XOR system
        boolean[] inXorVar = new boolean[e.numVars + 1];
        for (RawXor x : xors) for (int v : x.vars) inXorVar[v] = true;

        for (int u = 1; u <= e.numVars; u++) {
            if (!inXorVar[u] || e.val[u << 1] != 0) continue;
            int posU = u << 1;
            int negU = posU | 1;
            int blenPos = e.binLen[posU];
            int blenNeg = e.binLen[negU];
            if (blenPos == 0 || blenNeg == 0) continue;
            int[] bwPos = e.binWatches[posU]; // (~u | q)
            int[] bwNeg = e.binWatches[negU]; // ( u | q)
            for (int i = 0; i < blenPos; i++) {
                int q = bwPos[i];
                int v = q >>> 1;
                if (v <= u && inXorVar[v]) continue; // avoid duplicate pair when both inXorVar
                if (e.val[q] != 0) continue;
                // Look for q^1 in bwNeg -> we have (~u | q) AND (u | ~q), i.e., u == q!
                int target = q ^ 1;
                for (int j = 0; j < blenNeg; j++) {
                    if (bwNeg[j] == target) {
                        // u == q: if q is pos (v), u ^ v = 0; if q is neg (~v), u ^ v = 1!
                        boolean eqRhs = ((q & 1) == 1);
                        xors.add(new RawXor(u < v ? new int[]{u, v} : new int[]{v, u}, eqRhs));
                        break;
                    }
                }
            }
        }

        extractedXors = xors.size();
        if (!hasExplicit && extractedXors < 2) return true;

        return buildAndReduceMatrix(xors, hasExplicit);
    }

    // -----------------------------------------------------------------------
    // 2. Level-0 64-bit Word Gauss-Jordan RREF
    // -----------------------------------------------------------------------

    private boolean buildAndReduceMatrix(ArrayList<RawXor> xors, boolean hasExplicit) {
        // Compress variable IDs to dense columns 0..numCols-1
        varToCol = new int[e.numVars + 1];
        Arrays.fill(varToCol, -1);
        int[] tmpColToVar = new int[Math.min(e.numVars + 1, xors.size() * 4 + 16)];
        numCols = 0;
        for (RawXor x : xors) {
            for (int v : x.vars) {
                if (varToCol[v] < 0) {
                    if (numCols == tmpColToVar.length) tmpColToVar = Arrays.copyOf(tmpColToVar, numCols * 2);
                    varToCol[v] = numCols;
                    tmpColToVar[numCols++] = v;
                }
            }
        }
        // Limit matrix size so huge non-linear circuits don't waste time in O(R^2 * W) elimination.
        // If explicit XORs exist and exceed the matrix cap, safely fall back to Tseitin CNF clauses!
        if (numCols == 0) {
            clearMatrixState();
            return true;
        }
        if (numCols > 4096 || xors.size() > 4096) {
            clearMatrixState();
            if (hasExplicit && !explicitFallbackToCnf) {
                explicitFallbackToCnf = true;
                for (RawXor rx : explicitXors) {
                    if (!encodeXorToCnf(rx.vars, rx.rhs)) {
                        e.inconsistent = true;
                        return false;
                    }
                }
            }
            return true;
        }
        colToVar = Arrays.copyOf(tmpColToVar, numCols);
        numWords = (numCols + 63) >>> 6;

        int rawRows = xors.size();
        long[][] m = new long[rawRows][numWords];
        boolean[] r = new boolean[rawRows];
        for (int i = 0; i < rawRows; i++) {
            RawXor x = xors.get(i);
            boolean curRhs = x.rhs;
            for (int v : x.vars) {
                byte vv = e.val[v << 1];
                if (vv > 0) curRhs = !curRhs;
                else if (vv == 0) {
                    int c = varToCol[v];
                    m[i][c >>> 6] |= (1L << (c & 63));
                }
            }
            r[i] = curRhs;
        }

        // Full Gauss-Jordan RREF (with iterative re-elimination when new level-0 units appear!)
        int pivotRow = 0;
        int[] pivotColOfRow = new int[rawRows];
        Arrays.fill(pivotColOfRow, -1);

        for (int col = 0; col < numCols && pivotRow < rawRows; col++) {
            if ((col & 31) == 0 && e.isTimeExpired()) {
                clearMatrixState();
                explicitDirty = hasExplicit;
                return true;
            }
            int w = col >>> 6;
            long mask = 1L << (col & 63);
            int sel = -1;
            for (int i = pivotRow; i < rawRows; i++) {
                if ((m[i][w] & mask) != 0L) { sel = i; break; }
            }
            if (sel < 0) continue;

            // Swap sel <-> pivotRow
            if (sel != pivotRow) {
                long[] tmpRow = m[pivotRow]; m[pivotRow] = m[sel]; m[sel] = tmpRow;
                boolean tmpR = r[pivotRow]; r[pivotRow] = r[sel]; r[sel] = tmpR;
            }

            long[] pRow = m[pivotRow];
            boolean pRhs = r[pivotRow];
            // Eliminate column from ALL other rows (Gauss-Jordan -> RREF!)
            for (int i = 0; i < rawRows; i++) {
                if (i != pivotRow && (m[i][w] & mask) != 0L) {
                    long[] rowI = m[i];
                    for (int k = 0; k < numWords; k++) rowI[k] ^= pRow[k];
                    r[i] ^= pRhs;
                }
            }
            pivotColOfRow[pivotRow] = col;
            pivotRow++;
        }

        // Check zero rows for 0 = 1 contradiction!
        for (int i = pivotRow; i < rawRows; i++) {
            if (r[i]) {
                e.inconsistent = true;
                return false;
            }
        }

        // Extract weight-1 (units) and weight-2 (binary equivalences), keep weight >= 3 rows!
        int keptRows = 0;
        long[][] keptMat = new long[pivotRow][];
        boolean[] keptRhs = new boolean[pivotRow];
        int[] keptBasic = new int[pivotRow];
        boolean foundUnit = false;

        for (int i = 0; i < pivotRow; i++) {
            long[] row = m[i];
            int weight = 0;
            int c0 = -1, c1 = -1;
            for (int k = 0; k < numWords; k++) {
                long bits = row[k];
                if (bits == 0L) continue;
                int bc = Long.bitCount(bits);
                if (weight + bc <= 2) {
                    long tmp = bits;
                    while (tmp != 0L) {
                        int b = Long.numberOfTrailingZeros(tmp);
                        int c = (k << 6) + b;
                        if (c0 < 0) c0 = c; else c1 = c;
                        tmp &= tmp - 1;
                    }
                }
                weight += bc;
            }

            if (weight == 0) {
                if (r[i]) { e.inconsistent = true; return false; }
            } else if (weight == 1) {
                int v = colToVar[c0];
                int lit = r[i] ? (v << 1) : ((v << 1) | 1);
                if (e.val[lit] < 0) { e.inconsistent = true; return false; }
                if (e.val[lit] == 0) {
                    e.assignLevel0(lit);
                    derivedUnits++;
                    foundUnit = true;
                }
            } else if (weight == 2) {
                int v0 = colToVar[c0], v1 = colToVar[c1];
                int l0 = v0 << 1, l1 = v1 << 1;
                if (r[i]) {
                    // v0 ^ v1 = 1  <=>  (v0 | v1) & (~v0 | ~v1)
                    e.addBinaryDirect(l0, l1);
                    e.addBinaryDirect(l0 ^ 1, l1 ^ 1);
                } else {
                    // v0 ^ v1 = 0  <=>  (~v0 | v1) & (v0 | ~v1)
                    e.addBinaryDirect(l0 ^ 1, l1);
                    e.addBinaryDirect(l0, l1 ^ 1);
                }
            } else {
                keptMat[keptRows] = row;
                keptRhs[keptRows] = r[i];
                keptBasic[keptRows] = pivotColOfRow[i];
                keptRows++;
            }
        }

        if (foundUnit) {
            if (e.propagate() != 0) {
                e.inconsistent = true;
                return false;
            }
        }

        // If any level-0 units were assigned (by RREF or BCP), fold them into remaining kept rows & re-reduce!
        if (keptRows > 0 && foundUnit) {
            ArrayList<RawXor> rem = new ArrayList<>(keptRows);
            for (int i = 0; i < keptRows; i++) {
                boolean curRhs = keptRhs[i];
                int[] tmp = new int[numCols];
                int len = 0;
                long[] row = keptMat[i];
                for (int k = 0; k < numWords; k++) {
                    long bits = row[k];
                    while (bits != 0L) {
                        int c = (k << 6) + Long.numberOfTrailingZeros(bits);
                        int v = colToVar[c];
                        byte vv = e.val[v << 1];
                        if (vv > 0) curRhs = !curRhs;
                        else if (vv == 0) tmp[len++] = v;
                        bits &= bits - 1;
                    }
                }
                if (len == 0) {
                    if (curRhs) { e.inconsistent = true; return false; }
                } else if (len == 1) {
                    int lit = curRhs ? (tmp[0] << 1) : ((tmp[0] << 1) | 1);
                    if (e.val[lit] < 0) { e.inconsistent = true; return false; }
                    if (e.val[lit] == 0) {
                        e.assignLevel0(lit);
                        derivedUnits++;
                        if (e.propagate() != 0) { e.inconsistent = true; return false; }
                    }
                } else {
                    rem.add(new RawXor(Arrays.copyOf(tmp, len), curRhs));
                }
            }
            if (rem.size() >= 1 && (rem.size() < xors.size() || hasExplicit)) {
                return buildAndReduceMatrix(rem, hasExplicit);
            }
            if (rem.isEmpty()) {
                active = false;
                return true;
            }
        }

        if (keptRows == 0) {
            active = false;
            return true;
        }

        // Initialize incremental 2-watched-column echelon propagator for remaining weight >= 3 rows!
        // Cap live Gaussian rows at 512 for CNF-extracted XORs (never drop explicit XORs!)
        if (!hasExplicit && keptRows > 512) {
            active = false;
            return true;
        }

        this.numRows = keptRows;
        this.mat = Arrays.copyOf(keptMat, keptRows);
        this.rhs = Arrays.copyOf(keptRhs, keptRows);
        this.basicCol = Arrays.copyOf(keptBasic, keptRows);
        this.watchCol = new int[keptRows];
        this.colWatchRows = new int[numCols][];
        this.colWatchLen = new int[numCols];

        boolean initFoundUnit = false;
        for (int i = 0; i < keptRows; i++) {
            int bc = basicCol[i];
            int wc = findUnassignedNonBasic(i, bc);
            if (wc < 0) {
                // Only basicCol is unassigned (or all assigned) -> check/propagate at level 0!
                boolean valNeed = computeRowParityExcluding(i, bc);
                int v = colToVar[bc];
                int lit = valNeed ? (v << 1) : ((v << 1) | 1);
                if (e.val[lit] < 0) { e.inconsistent = true; return false; }
                if (e.val[lit] == 0) {
                    e.assignLevel0(lit);
                    derivedUnits++;
                    initFoundUnit = true;
                    if (e.propagate() != 0) { e.inconsistent = true; return false; }
                }
                basicCol[i] = -1;
                watchCol[i] = bc;
            } else {
                watchCol[i] = wc;
                addColWatch(bc, i);
                addColWatch(wc, i);
            }
        }
        if (initFoundUnit) {
            // Re-fold newly discovered units so every active row has 2 unassigned watched columns!
            ArrayList<RawXor> rem = new ArrayList<>(keptRows);
            for (int i = 0; i < keptRows; i++) {
                if (basicCol[i] < 0) continue;
                boolean curRhs = rhs[i];
                int[] tmp = new int[numCols];
                int len = 0;
                long[] row = mat[i];
                for (int k = 0; k < numWords; k++) {
                    long bits = row[k];
                    while (bits != 0L) {
                        int c = (k << 6) + Long.numberOfTrailingZeros(bits);
                        int v = colToVar[c];
                        byte vv = e.val[v << 1];
                        if (vv > 0) curRhs = !curRhs;
                        else if (vv == 0) tmp[len++] = v;
                        bits &= bits - 1;
                    }
                }
                if (len == 0) {
                    if (curRhs) { e.inconsistent = true; return false; }
                } else if (len == 1) {
                    int lit = curRhs ? (tmp[0] << 1) : ((tmp[0] << 1) | 1);
                    if (e.val[lit] < 0) { e.inconsistent = true; return false; }
                    if (e.val[lit] == 0) {
                        e.assignLevel0(lit);
                        derivedUnits++;
                        if (e.propagate() != 0) { e.inconsistent = true; return false; }
                    }
                } else {
                    rem.add(new RawXor(Arrays.copyOf(tmp, len), curRhs));
                }
            }
            if (rem.isEmpty()) {
                active = false;
                return true;
            }
            return buildAndReduceMatrix(rem, hasExplicit);
        }
        active = true;
        return true;
    }

    // Active column currently being compacted by propagateLit (-1 when idle)
    private int propCol = -1;
    private int propOut = 0;
    private int propI = 0;

    private void addColWatch(int col, int rowIdx) {
        int[] arr = colWatchRows[col];
        int len = colWatchLen[col];
        if (arr == null) {
            arr = new int[4];
            colWatchRows[col] = arr;
        } else {
            if (col == propCol) {
                // Skip compacted dead gap [propOut..propI-1]; only check live prefix and unvisited/appended tail
                for (int i = 0; i < propOut; i++) if (arr[i] == rowIdx) return;
                for (int i = propI; i < len; i++) if (arr[i] == rowIdx) return;
            } else {
                for (int i = 0; i < len; i++) if (arr[i] == rowIdx) return;
            }
            if (len == arr.length) {
                arr = Arrays.copyOf(arr, len * 2);
                colWatchRows[col] = arr;
            }
        }
        arr[len] = rowIdx;
        colWatchLen[col] = len + 1;
    }

    private void finishColWatch(int col, int[] rows, int out, int i, int wlen) {
        while (i < wlen) rows[out++] = rows[i++];
        int curLen = colWatchLen[col];
        for (int j = wlen; j < curLen; j++) {
            rows[out++] = rows[j];
        }
        colWatchLen[col] = out;
    }

    /** Diagnostic check: verify every active row has distinct basicCol != watchCol with 1-bits and active watches. */
    public boolean checkWatchInvariant() {
        if (!active) return true;
        for (int r = 0; r < numRows; r++) {
            int bc = basicCol[r];
            if (bc < 0) continue;
            int wc = watchCol[r];
            if (bc == wc || wc < 0) return false;
            long[] row = mat[r];
            if ((row[bc >>> 6] & (1L << (bc & 63))) == 0L) return false;
            if ((row[wc >>> 6] & (1L << (wc & 63))) == 0L) return false;
            boolean foundBc = false, foundWc = false;
            int[] bcList = colWatchRows[bc];
            int bcLen = colWatchLen[bc];
            for (int k = 0; k < bcLen; k++) if (bcList[k] == r) { foundBc = true; break; }
            int[] wcList = colWatchRows[wc];
            int wcLen = colWatchLen[wc];
            for (int k = 0; k < wcLen; k++) if (wcList[k] == r) { foundWc = true; break; }
            if (!foundBc || !foundWc) return false;
        }
        return true;
    }

    private int findUnassignedNonBasic(int rowIdx, int excludeCol) {
        long[] row = mat[rowIdx];
        final byte[] val = e.val;
        for (int k = 0; k < numWords; k++) {
            long bits = row[k];
            while (bits != 0L) {
                int c = (k << 6) + Long.numberOfTrailingZeros(bits);
                if (c != excludeCol && val[colToVar[c] << 1] == 0) return c;
                bits &= bits - 1;
            }
        }
        return -1;
    }

    private boolean computeRowParityExcluding(int rowIdx, int excludeCol) {
        boolean acc = rhs[rowIdx];
        long[] row = mat[rowIdx];
        final byte[] val = e.val;
        for (int k = 0; k < numWords; k++) {
            long bits = row[k];
            while (bits != 0L) {
                int c = (k << 6) + Long.numberOfTrailingZeros(bits);
                if (c != excludeCol && val[colToVar[c] << 1] > 0) acc = !acc;
                bits &= bits - 1;
            }
        }
        return acc;
    }

    // -----------------------------------------------------------------------
    // 3. Incremental Watched-Column Echelon Propagation (ZERO Backtrack Undo!)
    // -----------------------------------------------------------------------

    void onPushDecision(int newDepth) {
        if (!active) return;
        if (newDepth >= reasonMarkAtDepth.length) {
            reasonMarkAtDepth = Arrays.copyOf(reasonMarkAtDepth, Math.max(newDepth + 16, reasonMarkAtDepth.length * 2));
        }
        reasonMarkAtDepth[newDepth] = reasonTop;
    }

    void onBacktrack(int targetLevel) {
        if (!active) return;
        if (targetLevel + 1 < reasonMarkAtDepth.length) {
            reasonTop = reasonMarkAtDepth[targetLevel + 1];
        }
    }

    int[] getReasonClause(int slot) {
        return reasonClauses[slot];
    }

    private int snapshotRowReason(int rowIdx, int impliedLit) {
        // Clause explaining impliedLit from all OTHER assigned variables in rowIdx:
        // If x1 ^ x2 ^ ... ^ xk = rhs, and x2..xk have current assignment v2..vk,
        // the clausal explanation is: (impliedLit | ~curLit(x2) | ... | ~curLit(xk))!
        // For a conflict (impliedLit == 0), ALL variables in rowIdx are assigned,
        // so the falsified conflict clause is: (~curLit(x1) | ... | ~curLit(xk))!
        long[] row = mat[rowIdx];
        final byte[] val = e.val;
        int weight = 0;
        for (int k = 0; k < numWords; k++) weight += Long.bitCount(row[k]);
        int[] cl = new int[weight];
        int pos = 0;
        int impliedVar = impliedLit >>> 1;
        if (impliedLit != 0) cl[pos++] = impliedLit;
        for (int k = 0; k < numWords; k++) {
            long bits = row[k];
            while (bits != 0L) {
                int c = (k << 6) + Long.numberOfTrailingZeros(bits);
                int v = colToVar[c];
                if (v != impliedVar) {
                    // Current assigned literal is (v<<1) if true, (v<<1)|1 if false; its negation is falsified!
                    cl[pos++] = (val[v << 1] > 0) ? ((v << 1) | 1) : (v << 1);
                }
                bits &= bits - 1;
            }
        }
        if (reasonTop == reasonClauses.length) {
            reasonClauses = Arrays.copyOf(reasonClauses, reasonClauses.length * 2);
        }
        int slot = reasonTop++;
        reasonClauses[slot] = cl;
        return slot;
    }

    private int findAnyOtherCol(int rowIdx, int excludeCol) {
        long[] row = mat[rowIdx];
        for (int k = 0; k < numWords; k++) {
            long bits = row[k];
            while (bits != 0L) {
                int c = (k << 6) + Long.numberOfTrailingZeros(bits);
                if (c != excludeCol) return c;
                bits &= bits - 1;
            }
        }
        return -1;
    }

    /**
     * Propagate GF(2) rows watching variable var(p) after p became true.
     * Invariant maintained: every active row r has basicCol[r] != watchCol[r],
     * both with bit 1 in mat[r], and both watching row r.
     * Returns -1 if no conflict, or >= 0 reasonSlot of falsified conflict clause!
     */
    int propagateLit(int p) {
        int v = p >>> 1;
        if (v >= varToCol.length) return -1;
        int col = varToCol[v];
        if (col < 0) return -1;
        int wlen = colWatchLen[col];
        if (wlen == 0) return -1;

        int[] rows = colWatchRows[col];
        int out = 0;
        int i = 0;
        while (i < wlen) {
            int r = rows[i++];
            int bc = basicCol[r];
            int wc = watchCol[r];

            if (col != bc && col != wc) {
                continue; // stale watch from an earlier pivot
            }
            if (bc < 0) continue; // row already reduced to unit

            int newCol = findUnassignedNonBasic(r, bc);
            if (col == bc) {
                // Basic column was just assigned
                if (newCol >= 0) {
                    propCol = col;
                    propOut = out;
                    propI = i;
                    int pivConflict = pivotIntoBasis(r, newCol);
                    propCol = -1;
                    rows = colWatchRows[col]; // Refresh in case addColWatch grew colWatchRows[col]
                    if (pivConflict >= 0) {
                        // Keep col as watchCol of r (still bit 1 in mat[r]!)
                        watchCol[r] = col;
                        rows[out++] = r;
                        addColWatch(newCol, r);
                        finishColWatch(col, rows, out, i, wlen);
                        return pivConflict;
                    }
                    int nextW = findUnassignedNonBasic(r, newCol);
                    if (nextW >= 0) {
                        watchCol[r] = nextW;
                        addColWatch(newCol, r);
                        addColWatch(nextW, r);
                    } else {
                        // Only newCol is unassigned: keep old bc (col) as watchCol[r] (distinct 1-bit in mat[r]!)
                        watchCol[r] = col;
                        rows[out++] = r;
                        addColWatch(newCol, r);
                        boolean needVal = computeRowParityExcluding(r, newCol);
                        int nv = colToVar[newCol];
                        int impLit = needVal ? (nv << 1) : ((nv << 1) | 1);
                        if (e.val[impLit] == 0) {
                            int slot = snapshotRowReason(r, impLit);
                            e.assignXor(impLit, slot);
                        } else if (e.val[impLit] < 0) {
                            finishColWatch(col, rows, out, i, wlen);
                            return snapshotRowReason(r, 0);
                        }
                    }
                    continue;
                }
                // All columns in row r are assigned -> check parity!
                rows[out++] = r;
                if (computeRowParityExcluding(r, -1)) {
                    finishColWatch(col, rows, out, i, wlen);
                    return snapshotRowReason(r, 0);
                }
            } else {
                // Non-basic watchCol was assigned
                if (newCol >= 0) {
                    watchCol[r] = newCol;
                    addColWatch(newCol, r);
                    continue;
                }
                // All non-basic columns in row r are assigned -> keep watch on col
                rows[out++] = r;
                int bv = colToVar[bc];
                byte bval = e.val[bv << 1];
                if (bval == 0) {
                    boolean needVal = computeRowParityExcluding(r, bc);
                    int impLit = needVal ? (bv << 1) : ((bv << 1) | 1);
                    int slot = snapshotRowReason(r, impLit);
                    e.assignXor(impLit, slot);
                } else {
                    if (computeRowParityExcluding(r, -1)) {
                        finishColWatch(col, rows, out, i, wlen);
                        return snapshotRowReason(r, 0);
                    }
                }
            }
        }
        finishColWatch(col, rows, out, i, wlen);
        return -1;
    }

    /**
     * Pivot newCol into basis for row pivotRow (globally valid GF(2) row operations!).
     * Returns -1 if no conflict, or >= 0 reasonSlot if a modified row immediately conflicts!
     */
    private int pivotIntoBasis(int pivotRow, int newCol) {
        int w = newCol >>> 6;
        long mask = 1L << (newCol & 63);
        long[] pRow = mat[pivotRow];
        boolean pRhs = rhs[pivotRow];
        basicCol[pivotRow] = newCol;

        int conflictSlot = -1;
        for (int r = 0; r < numRows; r++) {
            if (r == pivotRow || basicCol[r] < 0) continue;
            long[] rowR = mat[r];
            if ((rowR[w] & mask) != 0L) {
                for (int k = 0; k < numWords; k++) rowR[k] ^= pRow[k];
                rhs[r] ^= pRhs;

                // Re-seat watchCol[r] whenever rowR ^= pRow cleared its bit (even if watchCol[r] != newCol!)
                int wcR = watchCol[r];
                if (wcR == newCol || (rowR[wcR >>> 6] & (1L << (wcR & 63))) == 0L) {
                    int bcR = basicCol[r];
                    int nw = findUnassignedNonBasic(r, bcR);
                    if (nw >= 0) {
                        watchCol[r] = nw;
                        addColWatch(nw, r);
                    } else {
                        int anyOther = findAnyOtherCol(r, bcR);
                        if (anyOther < 0) {
                            // Row reduced to weight 1 (bcR = rhs[r])!
                            int bv = colToVar[bcR];
                            int impLit = rhs[r] ? (bv << 1) : ((bv << 1) | 1);
                            watchCol[r] = bcR;
                            basicCol[r] = -1;
                            recordDerivedGlobalUnit(impLit);
                            if (e.val[impLit] == 0) {
                                int slot = snapshotRowReason(r, impLit);
                                e.assignXor(impLit, slot);
                            } else if (e.val[impLit] < 0 && conflictSlot < 0) {
                                conflictSlot = snapshotRowReason(r, 0);
                            }
                        } else {
                            watchCol[r] = anyOther;
                            addColWatch(anyOther, r);
                            int bv = colToVar[bcR];
                            byte bval = e.val[bv << 1];
                            if (bval == 0) {
                                boolean needVal = computeRowParityExcluding(r, bcR);
                                int impLit = needVal ? (bv << 1) : ((bv << 1) | 1);
                                int slot = snapshotRowReason(r, impLit);
                                e.assignXor(impLit, slot);
                            } else if (computeRowParityExcluding(r, -1) && conflictSlot < 0) {
                                conflictSlot = snapshotRowReason(r, 0);
                            }
                        }
                    }
                }
            }
        }
        return conflictSlot;
    }
}
