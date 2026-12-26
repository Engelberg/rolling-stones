package rolling_stones.solver;

import org.sat4j.core.VecInt;
import org.sat4j.specs.ContradictionException;
import org.sat4j.specs.ISolver;

import java.util.Arrays;

/**
 * Compact flat-primitive integer clause buffer for zero-allocation compilation
 * and batch loading into NeonSolver (and Sat4j fallback).
 *
 * Layout in data[]: [len, l0, l1, ..., l_{len-1}, len, ...] using signed 1-based DIMACS literals.
 * Supports O(1) tautology/duplicate elimination for 1-, 2-, and 3-literal clauses without boxing.
 */
public final class IntClauseStore {
    private int[] data;
    private int used = 0;
    private int clauseCount = 0;
    private long totalLiterals = 0;
    private boolean unsat = false;
    private int[] scratch = new int[32];
    // Reusable O(1) open-addressed deduplication table for wide clauses (len > 24)
    private int[] seenVar = new int[0];
    private int[] seenLit = new int[0];
    private int[] seenStamp = new int[0];
    private int seenTick = 0;

    public IntClauseStore() {
        this(256);
    }

    public IntClauseStore(int initialInts) {
        this.data = new int[Math.max(64, initialInts)];
    }

    public boolean isUnsat() { return unsat; }
    public void markUnsat() { unsat = true; }
    public int clauseCount() { return clauseCount; }
    public long totalLiterals() { return totalLiterals; }
    public int usedInts() { return used; }
    public int[] rawData() { return data; }

    private void ensureCapacity(int extra) {
        if (used + extra > data.length) {
            int newLen = Math.max(used + extra, data.length * 2);
            data = Arrays.copyOf(data, newLen);
        }
    }

    public void addUnit(int a) {
        if (unsat) return;
        ensureCapacity(2);
        data[used++] = 1;
        data[used++] = a;
        clauseCount++;
        totalLiterals += 1;
    }

    public void addBinary(int a, int b) {
        if (unsat) return;
        if (a == -b) return; // tautology
        if (a == b) { addUnit(a); return; }
        ensureCapacity(3);
        data[used++] = 2;
        data[used++] = a;
        data[used++] = b;
        clauseCount++;
        totalLiterals += 2;
    }

    public void addTernary(int a, int b, int c) {
        if (unsat) return;
        if (a == -b || a == -c || b == -c) return; // tautology
        if (a == b) { addBinary(a, c); return; }
        if (a == c || b == c) { addBinary(a, b); return; }
        ensureCapacity(4);
        data[used++] = 3;
        data[used++] = a;
        data[used++] = b;
        data[used++] = c;
        clauseCount++;
        totalLiterals += 3;
    }

    public void addQuad(int a, int b, int c, int d) {
        if (unsat) return;
        if (a == -b || a == -c || a == -d || b == -c || b == -d || c == -d) return;
        if (a == b) { addTernary(a, c, d); return; }
        if (a == c || b == c) { addTernary(a, b, d); return; }
        if (a == d || b == d || c == d) { addTernary(a, b, c); return; }
        ensureCapacity(5);
        data[used++] = 4;
        data[used++] = a;
        data[used++] = b;
        data[used++] = c;
        data[used++] = d;
        clauseCount++;
        totalLiterals += 4;
    }

    public void addClause(int[] lits, int len) {
        if (unsat) return;
        if (len == 0) { unsat = true; return; }
        if (len == 1) { addUnit(lits[0]); return; }
        if (len == 2) { addBinary(lits[0], lits[1]); return; }
        if (len == 3) { addTernary(lits[0], lits[1], lits[2]); return; }

        if (scratch.length < len) scratch = new int[Math.max(len, scratch.length * 2)];
        int out = 0;
        if (len <= 24) {
            for (int i = 0; i < len; i++) {
                int l = lits[i];
                boolean dup = false;
                for (int j = 0; j < out; j++) {
                    int prev = scratch[j];
                    if (prev == -l) return; // tautology
                    if (prev == l) { dup = true; break; }
                }
                if (!dup) scratch[out++] = l;
            }
        } else {
            // O(len) expected zero-boxing hash deduplication & tautology detection for wide clauses
            int need = len * 2;
            if (seenVar.length < need) {
                int cap = 64;
                while (cap < need) cap <<= 1;
                seenVar = new int[cap];
                seenLit = new int[cap];
                seenStamp = new int[cap];
                seenTick = 0;
            }
            int tick = ++seenTick;
            if (tick == 0) {
                Arrays.fill(seenStamp, 0);
                tick = seenTick = 1;
            }
            int mask = seenVar.length - 1;
            final int[] sv = seenVar;
            final int[] sl = seenLit;
            final int[] st = seenStamp;
            for (int i = 0; i < len; i++) {
                int l = lits[i];
                int v = (l > 0) ? l : -l;
                // Murmur3 32-bit finalizer avalanche so strided IDs (e.g. 1 + 65536*i) spread uniformly
                int h = v;
                h ^= (h >>> 16);
                h *= 0x85EBCA6B;
                h ^= (h >>> 13);
                h *= 0xC2B2AE35;
                h ^= (h >>> 16);
                int slot = h & mask;
                while (true) {
                    if (st[slot] != tick) {
                        st[slot] = tick;
                        sv[slot] = v;
                        sl[slot] = l;
                        scratch[out++] = l;
                        break;
                    }
                    if (sv[slot] == v) {
                        if (sl[slot] != l) return; // complementary literal -> tautology
                        break; // duplicate literal
                    }
                    slot = (slot + 1) & mask;
                }
            }
        }
        if (out == 0) { unsat = true; return; }
        ensureCapacity(out + 1);
        data[used++] = out;
        System.arraycopy(scratch, 0, data, used, out);
        used += out;
        clauseCount++;
        totalLiterals += out;
    }

    /** Batch-load all stored clauses into any ISolver (e.g. Sat4j) with minimal boxing. */
    public void loadIntoSolver(ISolver solver) throws ContradictionException {
        if (unsat) throw new ContradictionException("Contradiction in IntClauseStore");
        VecInt v = new VecInt(16);
        int p = 0;
        final int[] d = this.data;
        final int end = this.used;
        while (p < end) {
            int len = d[p++];
            v.clear();
            v.ensure(len);
            for (int i = 0; i < len; i++) {
                v.unsafePush(d[p++]);
            }
            solver.addClause(v);
        }
    }

    /** Materialize as Java array of int[] (used only if caller explicitly inspects :clauses). */
    public int[][] toIntArrays() {
        int[][] res = new int[clauseCount][];
        int p = 0;
        for (int i = 0; i < clauseCount; i++) {
            int len = data[p++];
            res[i] = Arrays.copyOfRange(data, p, p + len);
            p += len;
        }
        return res;
    }
}
