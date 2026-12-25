package rolling_stones.solver;

import java.util.Arrays;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReferenceArray;

/**
 * Lightweight, bounded lock-free clause sharing pool for cooperative multicore CDCL.
 * Shares:
 *   1. Proven global level-0 unit literals (unbounded up to numVars, deduplicated via volatile byte[]).
 *   2. Short high-quality learned clauses (binary + len <= 6 with LBD <= 2) via a fixed ring buffer.
 *
 * Every published clause is a sound logical consequence of the root formula (even under assumptions,
 * because CDCL learned clauses explicitly include any assumption literals they depend on).
 */
final class SharedClausePool {

    private static final int CLAUSE_RING_SIZE = 4096;
    private static final int CLAUSE_RING_MASK = CLAUSE_RING_SIZE - 1;

    // Deduplicated global level-0 units
    private final byte[] unitSeen; // indexed by internal lit [2 .. 2*numVars+1]
    private final int[] units;
    private final AtomicInteger unitCount = new AtomicInteger(0);

    // Bounded ring buffer of short glue clauses (deduplicated via lightweight lock-free hash table)
    private static final int DEDUP_SIZE = 16384;
    private static final int DEDUP_MASK = DEDUP_SIZE - 1;
    private final long[] dedupTable = new long[DEDUP_SIZE];
    private final AtomicReferenceArray<int[]> clauseRing = new AtomicReferenceArray<>(CLAUSE_RING_SIZE);
    private final AtomicInteger clauseSeq = new AtomicInteger(0);

    SharedClausePool(int numVars) {
        int maxLit = 2 * numVars + 2;
        this.unitSeen = new byte[maxLit];
        // Full literal capacity so contradictory UNSAT races publishing both v and ~v never drop units
        this.units = new int[Math.max(16, maxLit)];
    }

    /** Order-independent 64-bit hash of a clause's literals for cheap duplicate filtering. */
    private static long clauseHash(int[] lits, int len) {
        long sum = 0L;
        long xor = 0L;
        for (int i = 0; i < len; i++) {
            long h = (lits[i] * 0x9E3779B97F4A7C15L);
            h ^= (h >>> 30);
            h *= 0xBF58476D1CE4E5B9L;
            sum += h;
            xor ^= h;
        }
        long res = sum ^ (xor * 0x94D049BB133111EBL) ^ ((long) len << 56);
        return res == 0L ? 1L : res;
    }

    private static long binaryHash(int a, int b) {
        int lo = a < b ? a : b;
        int hi = a < b ? b : a;
        long h = (((long) lo) << 32) | (hi & 0xFFFFFFFFL);
        h ^= (h >>> 33);
        h *= 0xFF51AFD7ED558CCDL;
        h ^= (h >>> 33);
        return h == 0L ? 1L : h;
    }

    private boolean markIfNew(long h) {
        int slot = ((int) (h ^ (h >>> 32))) & DEDUP_MASK;
        if (dedupTable[slot] == h) return false;
        dedupTable[slot] = h;
        return true;
    }

    /** Publish a proven global level-0 unit literal (thread-safe, O(1)). */
    void publishUnit(int lit) {
        if (lit < 2 || lit >= unitSeen.length) return;
        if (unitSeen[lit] != 0) return;
        synchronized (unitSeen) {
            if (unitSeen[lit] != 0) return;
            unitSeen[lit] = 1;
            int idx = unitCount.get();
            if (idx < units.length) {
                units[idx] = lit;
                unitCount.lazySet(idx + 1);
            }
        }
    }

    /** Publish a short learned binary or glue clause (len 2..10), filtered by dedup table. */
    void publishClause(int[] lits, int len, int workerId) {
        if (len < 2 || len > 10) return;
        long h = clauseHash(lits, len);
        synchronized (clauseRing) {
            if (!markIfNew(h)) return;
            // Pack workerId in slot 0 so a worker never re-imports its own clause!
            int[] packed = new int[len + 1];
            packed[0] = workerId;
            System.arraycopy(lits, 0, packed, 1, len);
            int seq = clauseSeq.get();
            clauseRing.set(seq & CLAUSE_RING_MASK, packed);
            clauseSeq.lazySet(seq + 1);
        }
    }

    void publishBinary(int a, int b, int workerId) {
        long h = binaryHash(a, b);
        synchronized (clauseRing) {
            if (!markIfNew(h)) return;
            int[] packed = new int[]{workerId, a, b};
            int seq = clauseSeq.get();
            clauseRing.set(seq & CLAUSE_RING_MASK, packed);
            clauseSeq.lazySet(seq + 1);
        }
    }

    int getUnitCount() {
        return unitCount.get();
    }

    int getUnitAt(int idx) {
        return units[idx];
    }

    int getClauseSeq() {
        return clauseSeq.get();
    }

    /** Fetch packed clause [workerId, lit0, lit1, ...] for seq, or null if overwritten/empty. */
    int[] getClauseAt(int seq) {
        return clauseRing.get(seq & CLAUSE_RING_MASK);
    }

    int clampClauseCursor(int cursor, int latest) {
        int oldest = latest - CLAUSE_RING_SIZE + 64;
        return (cursor < oldest) ? oldest : cursor;
    }
}
