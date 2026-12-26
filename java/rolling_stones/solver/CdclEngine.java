package rolling_stones.solver;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Random;

/**
 * High-performance flat-array CDCL SAT / Cardinality / Pseudo-Boolean engine.
 *
 * Internal literal representation:
 *   variable v in [1 .. numVars]
 *   positive literal = v << 1
 *   negative literal = (v << 1) | 1
 *   negation = lit ^ 1
 *   variable = lit >>> 1
 *
 * Watch list convention:
 *   Watch lists are indexed by the PROPAGATED TRUE literal p.
 *   When p becomes TRUE (so falseLit = p ^ 1 becomes FALSE):
 *     - binWatches[p] holds q for binary clause ((p^1) | q) -> propagate q
 *     - amoWatches[p] holds amoId for AMO containing p      -> propagate ~other
 *     - watches[p]    holds pairs (blocker, cref)           -> clause watch
 *     - cardWatches[p] holds cardId for card containing p^1 -> (d+1)-watched card
 *     - pbWatches[p]  holds pairs (pbId, termIdx)           -> slack-tracked PB
 */
public final class CdclEngine {

    // Phase strategy modes
    public static final int PHASE_AUTO     = 0; // Modern target + saved + periodic rephasing
    public static final int PHASE_POSITIVE = 1; // Always try positive first
    public static final int PHASE_NEGATIVE = 2; // Always try negative first
    public static final int PHASE_RANDOM   = 3; // Random polarity per decision (for backbone/sampling)
    public static final int PHASE_SAVED    = 4; // Pure RSAT phase saving

    // Solve return codes
    public static final int STATUS_SAT     = 1;
    public static final int STATUS_UNSAT   = 0;
    public static final int STATUS_TIMEOUT = -1;

    /** Maximum timeout in ms convertible to signed long nanoseconds without overflow (~292 years). */
    public static final long MAX_TIMEOUT_MS = Long.MAX_VALUE / 1_000_000L;

    /**
     * Convert a millisecond timeout to nanoseconds safely without signed long overflow.
     * Values <= 0 mean unlimited (0L); values >= MAX_TIMEOUT_MS saturate to Long.MAX_VALUE.
     */
    public static long msToNanos(long timeoutMs) {
        if (timeoutMs <= 0L) return 0L;
        return (timeoutMs > MAX_TIMEOUT_MS) ? Long.MAX_VALUE : timeoutMs * 1_000_000L;
    }

    // Reason encoding in reason[v]:
    //   0                         => decision, assumption, or level-0 unit
    //   > 0                       => clause cref in arena (bit 31 == 0)
    //   REASON_BIN_FLAG   | p     => binary/AMO implication from true literal p
    //   REASON_XOR_FLAG   | slot  => GF(2) XOR reason clause snapshot
    //   REASON_CARD_FLAG  | cid   => cardinality constraint cid
    //   REASON_PB_FLAG    | pid   => long PB constraint pid
    //   REASON_BIGPB_FLAG | bpid  => BigInteger PB constraint bpid
    static final int REASON_TAG_MASK   = 0xF0000000;
    static final int REASON_VAL_MASK   = 0x0FFFFFFF;
    static final int REASON_BIN_FLAG   = 0x80000000;
    static final int REASON_XOR_FLAG   = 0x90000000;
    static final int REASON_CARD_FLAG  = 0xA0000000;
    static final int REASON_PB_FLAG    = 0xB0000000;
    static final int REASON_BIGPB_FLAG = 0xC0000000;

    // Conflict return codes from propagate():
    static final int CONFLICT_BIN      = 0xD0000001;

    // Clause header word 0 bits:
    //   bits 0..27  : length
    //   bit 28      : learned (1 = learned, 0 = irredundant)
    //   bit 29..30  : tier (0 = core/irredundant, 1 = mid, 2 = local)
    //   bit 31      : deleted (negative word 0 => deleted)
    private static final int CL_LEN_MASK    = 0x0FFFFFFF;
    private static final int CL_LEARNED_BIT = 0x10000000;
    private static final int CL_TIER_SHIFT  = 29;
    private static final int CL_TIER_MASK   = 0x60000000;
    private static final int CL_DEL_BIT     = 0x80000000;

    // Clause header word 1 bits:
    //   bits 0..11  : lbd (capped at 4095)
    //   bits 12..15 : used counter (capped at 15)
    //   bits 16..31 : search cursor (offset within literals for long clauses)
    private static final int CL_LBD_MASK    = 0x00000FFF;
    private static final int CL_USED_SHIFT  = 12;
    private static final int CL_USED_MASK   = 0x0000F000;
    private static final int CL_POS_SHIFT   = 16;

    // Tier thresholds (Kissat / Chanseok Oh 3-tier DB)
    private static final int TIER1_MAX_LBD = 2;
    private static final int TIER2_MAX_LBD = 6;

    // Variable & literal state
    int numVars;
    private int varCap = 16;
    byte[] val = new byte[34];       // indexed by lit [2 .. 2*numVars+1]
    int[] level = new int[17];       // decision level of var
    int[] reason = new int[17];      // reason code of var
    int[] trailPos = new int[17];    // position on trail of var
    byte[] savedPhase = new byte[17]; // 0 = pos, 1 = neg
    byte[] targetPhase = new byte[17];
    byte[] bestPhase = new byte[17];

    // Trail & decision levels
    int[] trail = new int[32];
    int trailEnd;
    int qhead;
    int[] levelStart = new int[32];
    int depth;

    // Flat clause arena (header 2 ints + literals)
    int[] arena = new int[1024];
    int arenaUsed = 2; // start at 2 so cref == 0 is never a valid clause!
    int arenaDead = 0;

    // Track all allocated clause crefs for reduction & compaction
    int[] clauseRefs = new int[256];
    int clauseCount = 0;
    int irredundantClauseCount = 0;
    int learnedCount = 0;
    int localLearnedCount = 0;

    // Watch lists indexed by propagated TRUE literal p
    int[][] binWatches = new int[34][];
    int[] binLen = new int[34];

    int[][] watches = new int[34][]; // interleaved [blocker, cref]
    int[] watchLen = new int[34];

    // Native AMO constraints: at-most 1 over distinct literals
    final ArrayList<int[]> amos = new ArrayList<>();
    int[][] amoWatches = new int[34][];
    int[] amoWatchLen = new int[34];
    boolean hasAMO = false;

    // Native general Cardinality constraints: at-least d over distinct literals
    static final class CardConstr {
        final int[] lits;
        final int d; // at-least d must be true; watch lits[0..d]
        CardConstr(int[] lits, int d) {
            this.lits = lits;
            this.d = d;
        }
    }
    final ArrayList<CardConstr> cards = new ArrayList<>();
    int[][] cardWatches = new int[34][];
    int[] cardWatchLen = new int[34];
    boolean hasCard = false;

    // Native primitive-long Pseudo-Boolean constraints: sum c_i * l_i >= rhs
    // Sorted by descending coeff c_0 >= c_1 >= ... >= c_{m-1} > 0
    static final class PBConstr {
        final int[] lits;
        final long[] coeffs;
        final long rhs;
        final long weightSum;
        final boolean learned;
        int lbd;
        int used;
        PBConstr(int[] lits, long[] coeffs, long rhs, long weightSum, boolean learned, int lbd) {
            this.lits = lits;
            this.coeffs = coeffs;
            this.rhs = rhs;
            this.weightSum = weightSum;
            this.learned = learned;
            this.lbd = lbd;
            this.used = 0;
        }
    }
    final ArrayList<PBConstr> pbs = new ArrayList<>();
    long[] pbSlack = new long[16];
    long[] pbMaxCoeff = new long[16];
    int learnedPbCount = 0;
    int[][] pbWatchPid = new int[34][];
    long[][] pbWatchCoeff = new long[34][];
    int[] pbWatchLen = new int[34];
    boolean hasPB = false;
    boolean hasOriginalPB = false;

    private void ensurePbCap(int pid) {
        if (pid >= pbSlack.length) {
            int nc = Math.max(pid + 1, pbSlack.length * 2);
            pbSlack = Arrays.copyOf(pbSlack, nc);
            pbMaxCoeff = Arrays.copyOf(pbMaxCoeff, nc);
        }
    }

    // BigInteger PB fallback for > 62-bit weights
    static final class BigPBConstr {
        final int[] lits;
        final BigInteger[] coeffs;
        final BigInteger rhs;
        final BigInteger weightSum;
        BigInteger slack;
        BigPBConstr(int[] lits, BigInteger[] coeffs, BigInteger rhs, BigInteger weightSum) {
            this.lits = lits;
            this.coeffs = coeffs;
            this.rhs = rhs;
            this.weightSum = weightSum;
            this.slack = weightSum.subtract(rhs);
        }
    }
    final ArrayList<BigPBConstr> bigPbs = new ArrayList<>();
    int[][] bigPbWatches = new int[34][]; // interleaved [bigPbId, termIdx]
    int[] bigPbWatchLen = new int[34];
    boolean hasBigPB = false;

    // Binary / AMO conflict scratch
    private int binConfA, binConfB;

    // EVSIDS priority queue (primitive binary max-heap)
    private double[] activity = new double[17];
    private int[] heap = new int[17];
    private int[] heapPos = new int[17]; // -1 if not in heap
    private int heapSize = 0;
    private double varInc = 1.0;
    double varDecay = 0.95; // Standard Glucose / CaDiCaL VSIDS decay from conflict 0
    double varDecayMax = 0.95;

    // VMTF queue (Variable Move-To-Front for Focused mode)
    private int[] vmtfPrev = new int[17];
    private int[] vmtfNext = new int[17];
    private long[] vmtfStamp = new long[17];
    private int vmtfFirst = 0;
    private int vmtfLast = 0;
    private int vmtfSearch = 0;
    private long vmtfTimestamp = 0;

    // Dual-mode search state (Focused vs Stable)
    // Start in Focused EVSIDS mode, alternating Focused (rapid EMA restarts) & Stable (Luby + target phase)
    boolean stableMode = false;
    boolean useVmtfInFocused = false;
    boolean enableModeSwitch = true;
    boolean enableRephase = true;
    double fastLbdMult = 1.25;
    long stableRestartBase = 512;
    private long nextModeSwitch = 2000;
    private int modePhase = 1;

    // Kissat-style Warmup EMAs for restarts
    private double fastLbdEma = 0.0;
    private double slowLbdEma = 0.0;
    private double slowTrailEma = 0.0;
    private long emaCount = 0;
    private static final double FAST_LBD_ALPHA   = 1.0 / 32.0;
    private static final double SLOW_LBD_ALPHA   = 1.0 / 100000.0;
    private static final double SLOW_TRAIL_ALPHA = 1.0 / 5000.0;
    private long conflictsSinceRestart = 0;

    // Reluctant doubling (Luby) restart state (Stable mode)
    private long reluctantU = 1, reluctantV = 1;
    private long nextStableRestart = 512;

    // Target / best phase & rephasing state
    private int targetTrailLen = 0;
    private int bestTrailLen = 0;
    private long nextRephase = 1000;
    private int rephaseCount = 0;

    // Learned clause DB reduction state (adaptive schedule avoiding high-LBD starvation)
    private long nextReduce = 1500;
    private long reductions = 0;

    // Conflict analysis scratch buffers
    private boolean[] seen = new boolean[17];
    private byte[] minCache = new byte[17]; // 0 = unknown, 1 = redundant, 2 = poisoned
    private int[] seenClear = new int[32];
    private int seenClearLen = 0;
    private int[] minClear = new int[32];
    private int minClearLen = 0;
    private int[] learnedBuf = new int[32];
    private int learnedLen = 0;
    private int[] bumpBuf = new int[32];
    private int bumpLen = 0;
    private int[] lbdStamp = new int[32];
    private int lbdTick = 0;
    private int[] dfsStack = new int[64];
    private int[] scratchLits = new int[64];

    // Assumption UNSAT core & incremental trail-reuse state
    static final int[] EMPTY_INT = new int[0];
    int[] unsatCore = EMPTY_INT;
    private int[] lastAssumptions = EMPTY_INT;
    boolean lastSolveWasSat = false;
    long satEpoch = 0;
    private int lastSatNumVars = 0;

    // Solver state & configuration
    boolean inconsistent = false;
    int phaseMode = PHASE_AUTO;
    private static final java.util.concurrent.atomic.AtomicLong RNG_SEED_SEQ =
            new java.util.concurrent.atomic.AtomicLong(0x9E3779B97F4A7C15L);
    final Random rng = new Random(RNG_SEED_SEQ.getAndAdd(0x9E3779B97F4A7C15L));

    // Timeout / budget state
    private long deadlineNanos = 0;
    private long conflictLimit = Long.MAX_VALUE;
    long startConflicts = 0;
    private boolean hasTimeLimit = false;
    boolean hasConflictLimit = false;
    private boolean timedOut = false;

    // Multicore portfolio state (inactive & zero-overhead when threads == 1!)
    int threads = 1;
    private java.util.concurrent.atomic.AtomicBoolean externalCancel = null;
    private SharedClausePool sharedPool = null;
    private int portfolioWorkerId = -1;
    private int sharedUnitCursor = 0;
    private int sharedClauseCursor = 0;
    boolean inPortfolioWorker = false;

    // Statistics
    public long statStarts = 0;
    public long statDecisions = 0;
    public long statPropagations = 0;
    public long statConflicts = 0;
    public long statLearnedClauses = 0;
    public long statLearnedLiterals = 0;
    public long statReducedLiterals = 0;
    public long statReducedDB = 0;
    public long statRootUnits = 0;
    public long statImportedUnits = 0;
    public long statBinaryClauses = 0;
    public long statLearnedBinaryClauses = 0;
    public int totalAddedConstraints = 0;

    // Optional RUP proof recording (pure-CNF verification mode; zero overhead when false!)
    boolean recordProof = false;
    final ArrayList<int[]> proofOrigClauses = new ArrayList<>();
    final ArrayList<int[]> proofClauses = new ArrayList<>();

    /**
     * Enable or disable RUP proof recording for pure-CNF / parity formulas.
     *
     * Enabling proof recording before ingestion certifies UNSAT directly against the original input
     * clauses. Late activation (after ingesting non-contradictory CNF/parity constraints) snapshots
     * the currently active level-0 units, binary clauses, and irredundant arena clauses as proof
     * premises (and lowers any un-encoded length >= 3 explicit XORs); late activation is rejected if
     * a contradiction has already been derived or if non-CNF native constraints (AMO/Card/PB) exist.
     */
    public void setRecordProof(boolean enable) {
        if (enable == this.recordProof) return; // idempotent: never disturb live trail/model!
        if (!enable) {
            this.recordProof = false;
            return;
        }
        if (hasAMO || hasCard || hasPB || hasBigPB) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        if (inconsistent) {
            throw new UnsupportedOperationException("Cannot enable proof recording after a contradiction has already been derived");
        }
        // Transition false -> true: invalidate cached SAT state, clear learned clauses,
        // snapshot any previously added level-0 units / binaries / irredundant clauses into proofOrigClauses,
        // and lower any un-encoded explicit XORs via addClause!
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        if (depth > 0) backtrack(0);
        if (learnedCount > 0) clearLearned();
        proofOrigClauses.clear();
        proofClauses.clear();
        // 1. Snapshot level-0 units
        for (int i = 0; i < trailEnd; i++) {
            proofOrigClauses.add(new int[]{trail[i]});
        }
        // 2. Snapshot binary clauses (~p | q) for (p^1) < q
        int maxLit = 2 * numVars + 1;
        for (int p = 2; p <= maxLit; p++) {
            int blen = binLen[p];
            if (blen == 0) continue;
            int a = p ^ 1;
            int[] bw = binWatches[p];
            for (int i = 0; i < blen; i++) {
                int b = bw[i];
                if (a < b) {
                    proofOrigClauses.add(new int[]{a, b});
                }
            }
        }
        // 3. Snapshot irredundant arena clauses
        for (int i = 0; i < clauseCount; i++) {
            int cref = clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0 || (hdr0 & CL_LEARNED_BIT) != 0) continue;
            int clen = hdr0 & CL_LEN_MASK;
            proofOrigClauses.add(Arrays.copyOfRange(arena, cref + 2, cref + 2 + clen));
        }
        this.recordProof = true;
        // 4. Lower any explicit parities of length >= 3 into CNF (and into proofOrigClauses via addClause!)
        //    (length 1 and 2 parities were already snapshotted from trail / binWatches above!)
        if (!xorEngine.enableProofMode()) {
            inconsistent = true;
            if (proofClauses.isEmpty()) proofClauses.add(EMPTY_INT);
        }
    }

    // Subsystems: Preprocessor, GF(2) XOR engine, and RoundingSat CuttingPlanes
    final Preprocessor preprocessor = new Preprocessor(this);
    final XorEngine xorEngine = new XorEngine(this);
    final CuttingPlanes cuttingPlanes = new CuttingPlanes(this);
    int vivifyHiddenCref = -1; // Clause temporarily hidden during vivify() — keep its watch intact!
    boolean lookaheadAttempted = false;
    boolean bitsliceAttempted = false;
    boolean rawTseitinNoCircuit = false;
    private boolean preprocessed = false;

    // Optional compiler-fed combinational gates: flat 5-tuples [op, outPosLit, in1, in2, in3]
    int[] explicitGates = EMPTY_INT;
    int explicitGateCount = 0;

    public void addExplicitGate(int op, int outLit, int in1, int in2, int in3) {
        int base = explicitGateCount * 5;
        if (base + 5 > explicitGates.length) {
            explicitGates = Arrays.copyOf(explicitGates, Math.max(base + 25, explicitGates.length * 2));
        }
        explicitGates[base]     = op;
        explicitGates[base + 1] = outLit;
        explicitGates[base + 2] = in1;
        explicitGates[base + 3] = in2;
        explicitGates[base + 4] = in3;
        explicitGateCount++;
    }

    public CdclEngine() {
        Arrays.fill(heapPos, -1);
    }

    /** Configure a preset search strategy profile (0 = default, 1..5 = portfolio diversity). */
    public void configureProfile(int profile) {
        switch (profile) {
            case 1: // Kissat-style VMTF Focused + faster Stable Luby
                useVmtfInFocused = true;
                stableMode = false;
                enableModeSwitch = true;
                enableRephase = true;
                varDecay = 0.95;
                varDecayMax = 0.95;
                fastLbdMult = 1.20;
                stableRestartBase = 256;
                nextStableRestart = 256;
                break;
            case 2: // Pure Glucose Focused (rapid EMA restarts, no slow Luby mode)
                useVmtfInFocused = false;
                stableMode = false;
                enableModeSwitch = false;
                enableRephase = true;
                varDecay = 0.95;
                varDecayMax = 0.95;
                fastLbdMult = 1.25;
                break;
            case 3: // Pure Stable EVSIDS + Fast Luby 100, NO Rephasing (MiniSat/Glucose-like)
                useVmtfInFocused = false;
                stableMode = true;
                enableModeSwitch = false;
                enableRephase = false;
                varDecay = 0.95;
                varDecayMax = 0.95;
                stableRestartBase = 100;
                nextStableRestart = 100;
                phaseMode = PHASE_SAVED;
                break;
            case 4: // Aggressive decay + rapid EMA + inverted initial phase
                useVmtfInFocused = false;
                stableMode = false;
                enableModeSwitch = true;
                enableRephase = true;
                varDecay = 0.85;
                varDecayMax = 0.92;
                fastLbdMult = 1.15;
                stableRestartBase = 128;
                nextStableRestart = 128;
                for (int v = 1; v <= numVars; v++) savedPhase[v] = 0;
                break;
            case 5: // High decay (0.98) + long Luby 512 + VMTF Focused
                useVmtfInFocused = true;
                stableMode = true;
                enableModeSwitch = true;
                enableRephase = false;
                varDecay = 0.98;
                varDecayMax = 0.98;
                stableRestartBase = 512;
                nextStableRestart = 512;
                break;
            default: // Profile 0: default
                useVmtfInFocused = false;
                stableMode = false;
                enableModeSwitch = true;
                enableRephase = true;
                varDecay = 0.95;
                varDecayMax = 0.95;
                fastLbdMult = 1.25;
                stableRestartBase = 512;
                nextStableRestart = 512;
                break;
        }
    }

    int getBinConfA() { return binConfA; }
    int getBinConfB() { return binConfB; }
    double getSlowLbdEma() { return slowLbdEma; }
    void setTimedOut(boolean v) { this.timedOut = v; }
    boolean isTimeExpired() {
        if (externalCancel != null && externalCancel.get()) return true;
        return hasTimeLimit && (System.nanoTime() - deadlineNanos) >= 0L;
    }
    boolean isConflictLimitReached(long extraConflicts) {
        return hasConflictLimit && (statConflicts + extraConflicts - startConflicts) >= conflictLimit;
    }

    void attachPortfolio(int workerId, java.util.concurrent.atomic.AtomicBoolean cancelFlag, SharedClausePool pool) {
        this.portfolioWorkerId = workerId;
        this.externalCancel = cancelFlag;
        this.sharedPool = pool;
        this.sharedUnitCursor = 0;
        this.sharedClauseCursor = 0;
        this.inPortfolioWorker = true;
    }

    void detachPortfolio() {
        this.portfolioWorkerId = -1;
        this.externalCancel = null;
        this.sharedPool = null;
        this.inPortfolioWorker = false;
    }

    /** Deep-clone depth-0 engine state for an independent portfolio worker thread. */
    CdclEngine snapshotForWorker(int profileId, int workerId,
                                 java.util.concurrent.atomic.AtomicBoolean cancelFlag,
                                 SharedClausePool pool) {
        CdclEngine w = new CdclEngine();
        w.ensureVars(this.numVars);
        int maxLitLen = 2 * this.numVars + 2;
        System.arraycopy(this.val, 0, w.val, 0, maxLitLen);
        if (w.trail.length < this.trailEnd + 4) {
            w.trail = new int[Math.max(this.trailEnd + 16, this.trail.length)];
        }
        System.arraycopy(this.trail, 0, w.trail, 0, this.trailEnd);
        w.trailEnd = this.trailEnd;
        w.qhead = this.trailEnd;
        w.depth = 0;
        for (int i = 0; i < this.trailEnd; i++) {
            int v = w.trail[i] >>> 1;
            w.level[v] = 0;
            w.reason[v] = 0;
            w.trailPos[v] = i;
        }
        System.arraycopy(this.savedPhase, 1, w.savedPhase, 1, this.numVars);
        System.arraycopy(this.targetPhase, 1, w.targetPhase, 1, this.numVars);
        System.arraycopy(this.bestPhase, 1, w.bestPhase, 1, this.numVars);

        // Clone binary watches
        for (int l = 2; l < maxLitLen; l++) {
            int bl = this.binLen[l];
            if (bl > 0) {
                w.binWatches[l] = Arrays.copyOf(this.binWatches[l], bl);
                w.binLen[l] = bl;
            }
        }
        w.statBinaryClauses = this.statBinaryClauses;

        // Clone clause arena & watches
        w.arena = Arrays.copyOf(this.arena, Math.max(1024, this.arenaUsed));
        w.arenaUsed = this.arenaUsed;
        w.arenaDead = this.arenaDead;
        w.clauseRefs = Arrays.copyOf(this.clauseRefs, Math.max(256, this.clauseCount));
        w.clauseCount = this.clauseCount;
        w.irredundantClauseCount = this.irredundantClauseCount;
        w.learnedCount = this.learnedCount;
        w.localLearnedCount = this.localLearnedCount;
        for (int l = 2; l < maxLitLen; l++) {
            int wl = this.watchLen[l];
            if (wl > 0) {
                w.watches[l] = Arrays.copyOf(this.watches[l], wl);
                w.watchLen[l] = wl;
            }
        }

        // Clone native AMOs (underlying int[] cliques are immutable)
        if (this.hasAMO) {
            w.hasAMO = true;
            w.amos.addAll(this.amos);
            for (int l = 2; l < maxLitLen; l++) {
                int al = this.amoWatchLen[l];
                if (al > 0) {
                    w.amoWatches[l] = Arrays.copyOf(this.amoWatches[l], al);
                    w.amoWatchLen[l] = al;
                }
            }
        }

        // Clone native Cardinality constraints (CardConstr.lits mutates watch order per worker!)
        if (this.hasCard) {
            w.hasCard = true;
            for (CardConstr c : this.cards) {
                w.cards.add(new CardConstr(Arrays.copyOf(c.lits, c.lits.length), c.d));
            }
            for (int l = 2; l < maxLitLen; l++) {
                int cl = this.cardWatchLen[l];
                if (cl > 0) {
                    w.cardWatches[l] = Arrays.copyOf(this.cardWatches[l], cl);
                    w.cardWatchLen[l] = cl;
                }
            }
        }

        // Clone primitive-long PB constraints (lits & coeffs immutable; slack/used mutable!)
        if (this.hasPB) {
            w.hasPB = true;
            w.hasOriginalPB = this.hasOriginalPB;
            w.learnedPbCount = this.learnedPbCount;
            int nPb = this.pbs.size();
            w.ensurePbCap(nPb);
            for (int pid = 0; pid < nPb; pid++) {
                PBConstr pb = this.pbs.get(pid);
                PBConstr copy = new PBConstr(pb.lits, pb.coeffs, pb.rhs, pb.weightSum, pb.learned, pb.lbd);
                copy.used = pb.used;
                w.pbs.add(copy);
                w.pbSlack[pid] = this.pbSlack[pid];
                w.pbMaxCoeff[pid] = this.pbMaxCoeff[pid];
            }
            for (int l = 2; l < maxLitLen; l++) {
                int pl = this.pbWatchLen[l];
                if (pl > 0) {
                    w.pbWatchPid[l] = Arrays.copyOf(this.pbWatchPid[l], pl);
                    w.pbWatchCoeff[l] = Arrays.copyOf(this.pbWatchCoeff[l], pl);
                    w.pbWatchLen[l] = pl;
                }
            }
        }

        // Clone BigInteger PB constraints
        if (this.hasBigPB) {
            w.hasBigPB = true;
            for (BigPBConstr bp : this.bigPbs) {
                BigPBConstr copy = new BigPBConstr(bp.lits, bp.coeffs, bp.rhs, bp.weightSum);
                copy.slack = bp.slack;
                w.bigPbs.add(copy);
            }
            for (int l = 2; l < maxLitLen; l++) {
                int bpl = this.bigPbWatchLen[l];
                if (bpl > 0) {
                    w.bigPbWatches[l] = Arrays.copyOf(this.bigPbWatches[l], bpl);
                    w.bigPbWatchLen[l] = bpl;
                }
            }
        }

        // Share mined AMO cliques read-only for CuttingPlanes
        if (this.cuttingPlanes.hasMinedAmos) {
            w.cuttingPlanes.registerMinedAmos(this.cuttingPlanes.getMinedAmos());
            w.cuttingPlanes.minedAmoCutsDisabled = this.cuttingPlanes.minedAmoCutsDisabled;
            w.cuttingPlanes.pbClauseCutsThrottled = this.cuttingPlanes.pbClauseCutsThrottled;
        }

        // Configure worker profile + mild deterministic activity & phase diversification
        w.preprocessed = true;
        w.lookaheadAttempted = true;
        w.threads = 1;
        w.configureProfile(profileId);
        if (this.phaseMode != PHASE_AUTO) {
            w.phaseMode = this.phaseMode;
        }
        Random wrng = new Random(workerId * 0x9E3779B97F4A7C15L ^ 0xBF58476D1CE4E5B9L);
        w.heapSize = 0;
        Arrays.fill(w.heapPos, -1);
        double scale = Math.max(1e-6, this.varInc * 0.05);
        for (int v = 1; v <= this.numVars; v++) {
            w.activity[v] = this.activity[v] + wrng.nextDouble() * scale;
            if (w.phaseMode == PHASE_AUTO && (workerId & 1) == 1 && (wrng.nextInt(4) == 0)) {
                w.savedPhase[v] ^= 1;
            }
            if (w.val[v << 1] == 0) {
                w.heapPush(v);
            }
        }
        w.varInc = this.varInc;
        w.attachPortfolio(workerId, cancelFlag, pool);
        return w;
    }

    /** Absorb winning model / UNSAT state / unsatCore from a helper portfolio worker into this engine. */
    void absorbWinner(int status, CdclEngine winner, boolean hasAssumptions) {
        this.statConflicts += winner.statConflicts;
        this.statDecisions += winner.statDecisions;
        this.statPropagations += winner.statPropagations;
        this.statImportedUnits += winner.statImportedUnits;
        this.statLearnedBinaryClauses += winner.statLearnedBinaryClauses;
        backtrack(0);
        if (status == STATUS_UNSAT) {
            if (hasAssumptions) {
                this.unsatCore = Arrays.copyOf(winner.unsatCore, winner.unsatCore.length);
            } else {
                this.inconsistent = true;
                this.unsatCore = EMPTY_INT;
            }
        } else if (status == STATUS_SAT) {
            for (int v = 1; v <= this.numVars; v++) {
                int pos = v << 1;
                if (this.val[pos] == 0) {
                    int lit = (winner.val[pos] > 0) ? pos : (pos | 1);
                    pushLookaheadDecision(lit);
                }
            }
            this.lastSolveWasSat = true;
            this.satEpoch++;
            this.lastSatNumVars = this.numVars;
            this.lastAssumptions = EMPTY_INT;
        }
    }

    /** Import shared units & short glue clauses from SharedClausePool at depth 0. Returns false on UNSAT. */
    private boolean importSharedClauses() {
        if (sharedPool == null || depth != 0) return true;
        int uEnd = sharedPool.getUnitCount();
        boolean added = false;
        while (sharedUnitCursor < uEnd) {
            int u = sharedPool.getUnitAt(sharedUnitCursor++);
            if (u < 2 || u >= val.length) continue;
            if (val[u] < 0) { inconsistent = true; return false; }
            if (val[u] == 0) {
                assign(u, 0);
                statImportedUnits++;
                added = true;
            }
        }
        if (added && propagate() != 0) {
            inconsistent = true;
            return false;
        }

        int cEnd = sharedPool.getClauseSeq();
        if (sharedClauseCursor < cEnd) {
            sharedClauseCursor = sharedPool.clampClauseCursor(sharedClauseCursor, cEnd);
            int budget = 24;
            while (sharedClauseCursor < cEnd && budget-- > 0) {
                int[] packed = sharedPool.getClauseAt(sharedClauseCursor++);
                if (packed == null || packed[0] == portfolioWorkerId) continue;
                int plen = packed.length - 1;
                if (scratchLits.length < plen) scratchLits = new int[plen * 2];
                int k = 0;
                boolean sat = false;
                for (int i = 1; i < packed.length; i++) {
                    int l = packed[i];
                    byte vl = val[l];
                    if (vl > 0) { sat = true; break; }
                    if (vl == 0) scratchLits[k++] = l;
                }
                if (sat) continue;
                if (k == 0) { inconsistent = true; return false; }
                if (k == 1) {
                    if (val[scratchLits[0]] < 0) { inconsistent = true; return false; }
                    if (val[scratchLits[0]] == 0) {
                        assign(scratchLits[0], 0);
                        if (propagate() != 0) { inconsistent = true; return false; }
                    }
                } else if (k == 2) {
                    addBinWatch(scratchLits[0] ^ 1, scratchLits[1]);
                    addBinWatch(scratchLits[1] ^ 1, scratchLits[0]);
                    statBinaryClauses++;
                    statLearnedBinaryClauses++;
                } else {
                    allocClause(scratchLits, k, true, Math.min(2, k));
                }
            }
        }
        return true;
    }

    /** Entry point for ParallelPortfolio workers (skips preprocessing & re-launching portfolio). */
    int solveWorker(int[] assumptions, long timeoutNanos, boolean useTimeLimit) {
        this.unsatCore = EMPTY_INT;
        this.timedOut = false;
        this.startConflicts = statConflicts;
        this.hasTimeLimit = useTimeLimit;
        this.deadlineNanos = useTimeLimit ? System.nanoTime() + timeoutNanos : 0L;
        this.hasConflictLimit = false;
        this.conflictLimit = Long.MAX_VALUE;
        if (inconsistent) {
            lastSolveWasSat = false;
            if (recordProof && proofClauses.isEmpty()) proofClauses.add(EMPTY_INT);
            return STATUS_UNSAT;
        }
        if (depth > 0) backtrack(0);
        return solveCoreLoop(assumptions);
    }

    void pushLookaheadDecision(int lit) {
        if (depth + 2 >= levelStart.length) {
            levelStart = Arrays.copyOf(levelStart, Math.max(depth + 16, levelStart.length * 2));
        }
        levelStart[++depth] = trailEnd;
        assign(lit, 0);
    }

    void bumpFromCut(int v) {
        bumpActivity(v);
    }

    int computeLbdOfArray(int[] lits, int len) {
        int tick = ++lbdTick;
        int lbd = 0;
        for (int i = 0; i < len; i++) {
            int lv = level[lits[i] >>> 1];
            if (lv > 0 && lbdStamp[lv] != tick) {
                lbdStamp[lv] = tick;
                lbd++;
            }
        }
        return lbd;
    }

    void finishCutBumpAndEma(int lbd) {
        if (varDecay < varDecayMax && (statConflicts & 1023) == 0) {
            varDecay = Math.min(varDecayMax, varDecay + 0.01);
        }
        varInc /= varDecay;
        emaCount++;
        double invN = 1.0 / emaCount;
        fastLbdEma += Math.max(FAST_LBD_ALPHA, invN) * (lbd - fastLbdEma);
        slowLbdEma += Math.max(SLOW_LBD_ALPHA, invN) * (lbd - slowLbdEma);
        slowTrailEma += Math.max(SLOW_TRAIL_ALPHA, invN) * (trailEnd - slowTrailEma);
    }

    /** Install a learned clause derived by CuttingPlanes at current depth (already backjumped!). */
    void installLearnedClauseFromCut(int[] lits, int len, int lbd) {
        statLearnedClauses++;
        statLearnedLiterals += len;
        // Put unassigned literal at slot 0, highest-level false literal at slot 1
        int unIdx = -1;
        for (int i = 0; i < len; i++) {
            if (val[lits[i]] == 0) { unIdx = i; break; }
            if (val[lits[i]] > 0) return; // already satisfied
        }
        if (unIdx < 0) {
            if (depth == 0) inconsistent = true;
            return;
        }
        if (unIdx != 0) {
            int tmp = lits[0]; lits[0] = lits[unIdx]; lits[unIdx] = tmp;
        }
        if (len == 1) {
            assign(lits[0], 0);
            return;
        }
        int bestIdx = 1, bestLvl = level[lits[1] >>> 1];
        for (int i = 2; i < len; i++) {
            int lv = level[lits[i] >>> 1];
            if (lv > bestLvl) { bestLvl = lv; bestIdx = i; }
        }
        if (bestIdx != 1) {
            int tmp = lits[1]; lits[1] = lits[bestIdx]; lits[bestIdx] = tmp;
        }
        if (len == 2) {
            addBinWatch(lits[0] ^ 1, lits[1]);
            addBinWatch(lits[1] ^ 1, lits[0]);
            statBinaryClauses++;
            statLearnedBinaryClauses++;
            assign(lits[0], REASON_BIN_FLAG | (lits[1] ^ 1));
        } else {
            int cref = allocClause(lits, len, true, lbd);
            assign(lits[0], cref);
        }
    }

    /** Install a learned weighted PB constraint derived by CuttingPlanes at current depth! */
    void installLearnedPBFromCut(int[] rawLits, long[] rawCoeffs, int m, long rhs, long wsum, int lbd) {
        statLearnedClauses++;
        statLearnedLiterals += m;
        int[] sl = Arrays.copyOf(rawLits, m);
        long[] sc = Arrays.copyOf(rawCoeffs, m);
        sortDescending(sl, sc, m);

        PBConstr pb = new PBConstr(sl, sc, rhs, wsum, true, lbd);
        // Compute exact current slack at current depth (qhead == trailEnd right after backtrack!)
        long slk = wsum - rhs;
        for (int i = 0; i < m; i++) {
            if (val[sl[i]] < 0) slk -= sc[i];
        }

        int pid = pbs.size();
        pbs.add(pb);
        ensurePbCap(pid);
        pbSlack[pid] = slk;
        pbMaxCoeff[pid] = sc[0];
        learnedPbCount++;
        hasPB = true;
        for (int i = 0; i < m; i++) {
            addPbWatch(sl[i] ^ 1, pid, sc[i]);
        }

        if (slk < 0) {
            if (depth == 0) inconsistent = true;
            return;
        }
        for (int i = 0; i < m && sc[i] > slk; i++) {
            int q = sl[i];
            if (val[q] == 0) {
                assign(q, REASON_PB_FLAG | pid);
            }
        }
    }

    /** Trim learned PB database at depth 0 if it exceeds cap, rebuilding pbWatches cleanly. */
    private void reduceLearnedPBs() {
        int cap = hasOriginalPB ? 96 : 64;
        if (learnedPbCount < cap && !(cuttingPlanes.minedAmoCutsDisabled && learnedPbCount > 0)) return;
        int maxLit = 2 * numVars + 1;
        for (int l = 2; l <= maxLit; l++) pbWatchLen[l] = 0;

        ArrayList<PBConstr> kept = new ArrayList<>(pbs.size());
        ArrayList<PBConstr> learnedList = new ArrayList<>(learnedPbCount);
        boolean purgeLearned = (!hasOriginalPB && cuttingPlanes.minedAmoCutsDisabled);
        for (PBConstr pb : pbs) {
            if (!pb.learned) kept.add(pb);
            else if (purgeLearned) {
                continue; // restore pure-SAT zero-PB speed when mined-AMO cuts were disabled!
            } else if (pb.lbd <= 2 || pb.used > 0) {
                pb.used = Math.max(0, pb.used - 1);
                kept.add(pb);
            } else {
                learnedList.add(pb);
            }
        }
        if (!purgeLearned) {
            learnedList.sort((a, b) -> {
                int c = Integer.compare(a.lbd, b.lbd);
                return c != 0 ? c : Integer.compare(a.lits.length, b.lits.length);
            });
            int keepLearned = Math.min(learnedList.size() / 2, cap / 2);
            for (int i = 0; i < keepLearned; i++) kept.add(learnedList.get(i));
        }

        pbs.clear();
        learnedPbCount = 0;
        ensurePbCap(kept.size());
        for (PBConstr pb : kept) {
            long slk = pb.weightSum - pb.rhs;
            for (int i = 0; i < pb.lits.length; i++) {
                if (val[pb.lits[i]] < 0) slk -= pb.coeffs[i];
            }
            int pid = pbs.size();
            pbs.add(pb);
            pbSlack[pid] = slk;
            pbMaxCoeff[pid] = pb.coeffs[0];
            if (pb.learned) learnedPbCount++;
            for (int i = 0; i < pb.lits.length; i++) {
                addPbWatch(pb.lits[i] ^ 1, pid, pb.coeffs[i]);
            }
        }
        hasPB = !pbs.isEmpty();
    }

    // Package-private helpers for Preprocessor & XorEngine
    void assignLevel0(int lit) {
        assign(lit, 0);
    }

    void assignXor(int lit, int reasonSlot) {
        assign(lit, REASON_XOR_FLAG | reasonSlot);
    }

    void addBinaryDirect(int a, int b) {
        addBinWatch(a ^ 1, b);
        addBinWatch(b ^ 1, a);
        statBinaryClauses++;
    }

    int allocClausePublic(int[] lits, int len, boolean learned, int lbd) {
        return allocClause(lits, len, learned, lbd);
    }

    void onClauseDeleted(int hdr0) {
        if ((hdr0 & CL_LEARNED_BIT) != 0) {
            learnedCount--;
            if (((hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT) == 2) localLearnedCount--;
        } else {
            irredundantClauseCount--;
        }
    }

    void pushVivifyDecision(int lit) {
        if (depth + 2 >= levelStart.length) {
            levelStart = Arrays.copyOf(levelStart, Math.max(depth + 16, levelStart.length * 2));
        }
        levelStart[++depth] = trailEnd;
        xorEngine.onPushDecision(depth);
        assign(lit, 0);
    }

    // -----------------------------------------------------------------------
    // Variable & capacity management
    // -----------------------------------------------------------------------

    public void ensureVars(int n) {
        if (n <= numVars) return;
        if (n > varCap) {
            int newCap = Math.max(n, varCap * 2);
            int newLitCap = 2 * newCap + 2;
            val = Arrays.copyOf(val, newLitCap);
            level = Arrays.copyOf(level, newCap + 1);
            reason = Arrays.copyOf(reason, newCap + 1);
            trailPos = Arrays.copyOf(trailPos, newCap + 1);
            savedPhase = Arrays.copyOf(savedPhase, newCap + 1);
            targetPhase = Arrays.copyOf(targetPhase, newCap + 1);
            bestPhase = Arrays.copyOf(bestPhase, newCap + 1);

            if (trail.length < newCap + 1) trail = Arrays.copyOf(trail, newCap + 1);
            if (levelStart.length < newCap + 2) levelStart = Arrays.copyOf(levelStart, newCap + 2);
            if (lbdStamp.length < newCap + 2) lbdStamp = Arrays.copyOf(lbdStamp, newCap + 2);

            binWatches = Arrays.copyOf(binWatches, newLitCap);
            binLen = Arrays.copyOf(binLen, newLitCap);
            watches = Arrays.copyOf(watches, newLitCap);
            watchLen = Arrays.copyOf(watchLen, newLitCap);
            amoWatches = Arrays.copyOf(amoWatches, newLitCap);
            amoWatchLen = Arrays.copyOf(amoWatchLen, newLitCap);
            cardWatches = Arrays.copyOf(cardWatches, newLitCap);
            cardWatchLen = Arrays.copyOf(cardWatchLen, newLitCap);
            pbWatchPid = Arrays.copyOf(pbWatchPid, newLitCap);
            pbWatchCoeff = Arrays.copyOf(pbWatchCoeff, newLitCap);
            pbWatchLen = Arrays.copyOf(pbWatchLen, newLitCap);
            bigPbWatches = Arrays.copyOf(bigPbWatches, newLitCap);
            bigPbWatchLen = Arrays.copyOf(bigPbWatchLen, newLitCap);

            activity = Arrays.copyOf(activity, newCap + 1);
            heap = Arrays.copyOf(heap, newCap + 1);
            int oldPosLen = heapPos.length;
            heapPos = Arrays.copyOf(heapPos, newCap + 1);
            Arrays.fill(heapPos, oldPosLen, heapPos.length, -1);

            vmtfPrev = Arrays.copyOf(vmtfPrev, newCap + 1);
            vmtfNext = Arrays.copyOf(vmtfNext, newCap + 1);
            vmtfStamp = Arrays.copyOf(vmtfStamp, newCap + 1);

            seen = Arrays.copyOf(seen, newCap + 1);
            minCache = Arrays.copyOf(minCache, newCap + 1);
            if (seenClear.length < newCap + 1) seenClear = Arrays.copyOf(seenClear, newCap + 1);
            if (minClear.length < newCap + 1) minClear = Arrays.copyOf(minClear, newCap + 1);
            if (learnedBuf.length < newCap + 1) learnedBuf = Arrays.copyOf(learnedBuf, newCap + 1);
            if (bumpBuf.length < newCap + 1) bumpBuf = Arrays.copyOf(bumpBuf, newCap + 1);
            varCap = newCap;
        }
        for (int v = numVars + 1; v <= n; v++) {
            savedPhase[v] = 1; // default negative (like MiniSat/Kissat)
            targetPhase[v] = 1;
            bestPhase[v] = 1;
            heapPush(v);
            vmtfAppend(v);
        }
        lastSolveWasSat = false;
        numVars = n;
    }

    public void expectClauses(int count) {
        if (count <= 0) return;
        if (count > clauseRefs.length) {
            clauseRefs = Arrays.copyOf(clauseRefs, Math.max(count + 16, clauseRefs.length * 2));
        }
        long estArena = Math.min(Integer.MAX_VALUE - 16L, arenaUsed + 5L * count);
        if (estArena > arena.length) {
            arena = Arrays.copyOf(arena, (int) Math.max(estArena, Math.min(Integer.MAX_VALUE - 16L, arena.length * 2L)));
        }
    }

    // -----------------------------------------------------------------------
    // EVSIDS binary max-heap
    // -----------------------------------------------------------------------

    private void heapPush(int v) {
        if (heapPos[v] >= 0) return;
        int i = heapSize++;
        heap[i] = v;
        heapPos[v] = i;
        siftUp(i);
    }

    private void siftUp(int i) {
        int v = heap[i];
        double av = activity[v];
        while (i > 0) {
            int p = (i - 1) >>> 1;
            int pv = heap[p];
            if (activity[pv] >= av) break;
            heap[i] = pv;
            heapPos[pv] = i;
            i = p;
        }
        heap[i] = v;
        heapPos[v] = i;
    }

    private void siftDown(int i) {
        int v = heap[i];
        double av = activity[v];
        int half = heapSize >>> 1;
        while (i < half) {
            int c = (i << 1) + 1;
            int cv = heap[c];
            double ac = activity[cv];
            int r = c + 1;
            if (r < heapSize) {
                int rv = heap[r];
                double ar = activity[rv];
                if (ar > ac) {
                    c = r;
                    cv = rv;
                    ac = ar;
                }
            }
            if (av >= ac) break;
            heap[i] = cv;
            heapPos[cv] = i;
            i = c;
        }
        heap[i] = v;
        heapPos[v] = i;
    }

    private int heapPop() {
        int top = heap[0];
        heapPos[top] = -1;
        int last = heap[--heapSize];
        if (heapSize > 0) {
            heap[0] = last;
            heapPos[last] = 0;
            siftDown(0);
        }
        return top;
    }

    private void bumpActivity(int v) {
        double a = activity[v] + varInc;
        activity[v] = a;
        if (a > 1e100) {
            for (int i = 1; i <= numVars; i++) activity[i] *= 1e-100;
            varInc *= 1e-100;
        }
        int pos = heapPos[v];
        if (pos >= 0) siftUp(pos);
    }

    // -----------------------------------------------------------------------
    // VMTF doubly-linked queue
    // -----------------------------------------------------------------------

    private void vmtfAppend(int v) {
        vmtfPrev[v] = vmtfLast;
        vmtfNext[v] = 0;
        if (vmtfLast != 0) vmtfNext[vmtfLast] = v;
        else vmtfFirst = v;
        vmtfLast = v;
        vmtfStamp[v] = ++vmtfTimestamp;
        vmtfSearch = v;
    }

    private void vmtfBump(int v) {
        if (v != vmtfLast) {
            int p = vmtfPrev[v];
            int n = vmtfNext[v];
            if (p != 0) vmtfNext[p] = n;
            else vmtfFirst = n;
            if (n != 0) vmtfPrev[n] = p;
            vmtfPrev[v] = vmtfLast;
            vmtfNext[v] = 0;
            if (vmtfLast != 0) vmtfNext[vmtfLast] = v;
            else vmtfFirst = v;
            vmtfLast = v;
        }
        vmtfStamp[v] = ++vmtfTimestamp;
        if (val[v << 1] == 0) vmtfSearch = v;
    }

    private void vmtfOnUnassign(int v) {
        if (vmtfSearch == 0 || vmtfStamp[v] > vmtfStamp[vmtfSearch]) {
            vmtfSearch = v;
        }
    }

    private int pickVmtfVar() {
        int v = vmtfSearch;
        while (v != 0 && val[v << 1] != 0) {
            v = vmtfPrev[v];
        }
        vmtfSearch = v;
        return v;
    }

    private int pickEvsidsVar() {
        while (heapSize > 0) {
            int v = heapPop();
            if (val[v << 1] == 0) return v;
        }
        return 0;
    }

    // -----------------------------------------------------------------------
    // Watch list push helpers
    // -----------------------------------------------------------------------

    private void addBinWatch(int p, int q) {
        int[] arr = binWatches[p];
        int len = binLen[p];
        if (arr == null) {
            arr = new int[4];
            binWatches[p] = arr;
        } else {
            // Cheap dedup for short lists to prevent redundant binary bloat
            if (len <= 16) {
                for (int i = 0; i < len; i++) {
                    if (arr[i] == q) return;
                }
            }
            if (len == arr.length) {
                arr = Arrays.copyOf(arr, len * 2);
                binWatches[p] = arr;
            }
        }
        arr[len] = q;
        binLen[p] = len + 1;
    }

    private void addClauseWatch(int p, int blocker, int cref) {
        int[] arr = watches[p];
        int len = watchLen[p];
        if (arr == null) {
            arr = new int[8];
            watches[p] = arr;
        } else if (len + 2 > arr.length) {
            arr = Arrays.copyOf(arr, arr.length * 2);
            watches[p] = arr;
        }
        arr[len] = blocker;
        arr[len + 1] = cref;
        watchLen[p] = len + 2;
    }

    private void addAmoWatch(int p, int amoId) {
        int[] arr = amoWatches[p];
        int len = amoWatchLen[p];
        if (arr == null) {
            arr = new int[4];
            amoWatches[p] = arr;
        } else if (len == arr.length) {
            arr = Arrays.copyOf(arr, len * 2);
            amoWatches[p] = arr;
        }
        arr[len] = amoId;
        amoWatchLen[p] = len + 1;
    }

    private void addCardWatch(int p, int cid) {
        int[] arr = cardWatches[p];
        int len = cardWatchLen[p];
        if (arr == null) {
            arr = new int[4];
            cardWatches[p] = arr;
        } else if (len == arr.length) {
            arr = Arrays.copyOf(arr, len * 2);
            cardWatches[p] = arr;
        }
        arr[len] = cid;
        cardWatchLen[p] = len + 1;
    }

    private void addPbWatch(int p, int pid, long coeff) {
        int[] pids = pbWatchPid[p];
        long[] cs = pbWatchCoeff[p];
        int len = pbWatchLen[p];
        if (pids == null) {
            pids = new int[4];
            cs = new long[4];
            pbWatchPid[p] = pids;
            pbWatchCoeff[p] = cs;
        } else if (len == pids.length) {
            int ncap = len * 2;
            pids = Arrays.copyOf(pids, ncap);
            cs = Arrays.copyOf(cs, ncap);
            pbWatchPid[p] = pids;
            pbWatchCoeff[p] = cs;
        }
        pids[len] = pid;
        cs[len] = coeff;
        pbWatchLen[p] = len + 1;
    }

    private void addBigPbWatch(int p, int bpid, int termIdx) {
        int[] arr = bigPbWatches[p];
        int len = bigPbWatchLen[p];
        if (arr == null) {
            arr = new int[8];
            bigPbWatches[p] = arr;
        } else if (len + 2 > arr.length) {
            arr = Arrays.copyOf(arr, arr.length * 2);
            bigPbWatches[p] = arr;
        }
        arr[len] = bpid;
        arr[len + 1] = termIdx;
        bigPbWatchLen[p] = len + 2;
    }

    // -----------------------------------------------------------------------
    // Arena allocation
    // -----------------------------------------------------------------------

    private int allocClause(int[] lits, int len, boolean learned, int lbd) {
        int needed = len + 2;
        if (arenaUsed + needed > arena.length) {
            long newCap = Math.max((long) arenaUsed + needed, arena.length * 2L);
            if (newCap > Integer.MAX_VALUE - 8) {
                throw new OutOfMemoryError("Clause arena exceeded Java array limit");
            }
            arena = Arrays.copyOf(arena, (int) newCap);
        }
        int cref = arenaUsed;
        int tier = 0;
        if (learned) {
            int midCap = (emaCount >= 100) ? Math.max(TIER2_MAX_LBD, (int) (slowLbdEma * 0.85)) : TIER2_MAX_LBD;
            if (lbd <= TIER1_MAX_LBD) tier = 0;
            else if (lbd <= midCap) tier = 1;
            else tier = 2;
        }
        arena[cref] = len | (learned ? CL_LEARNED_BIT : 0) | (tier << CL_TIER_SHIFT);
        int clampedLbd = Math.min(lbd, CL_LBD_MASK);
        arena[cref + 1] = clampedLbd | (2 << CL_POS_SHIFT);
        System.arraycopy(lits, 0, arena, cref + 2, len);
        arenaUsed += needed;

        if (clauseCount == clauseRefs.length) {
            clauseRefs = Arrays.copyOf(clauseRefs, clauseRefs.length * 2);
        }
        clauseRefs[clauseCount++] = cref;
        if (learned) {
            learnedCount++;
            if (tier == 2) localLearnedCount++;
        } else {
            irredundantClauseCount++;
        }
        addClauseWatch(lits[0] ^ 1, lits[1], cref);
        addClauseWatch(lits[1] ^ 1, lits[0], cref);
        return cref;
    }

    // -----------------------------------------------------------------------
    // Assignment & Backtracking
    // -----------------------------------------------------------------------

    private void assign(int lit, int why) {
        val[lit] = 1;
        val[lit ^ 1] = -1;
        int v = lit >>> 1;
        level[v] = depth;
        reason[v] = (depth == 0) ? 0 : why;
        trailPos[v] = trailEnd;
        trail[trailEnd++] = lit;
        if (depth == 0) statRootUnits++;
    }

    void backtrack(int targetLevel) {
        backtrack(targetLevel, true);
    }

    void backtrack(int targetLevel, boolean savePhases) {
        if (depth <= targetLevel) return;
        int keep = levelStart[targetLevel + 1];
        final byte[] val = this.val;
        final int[] trail = this.trail;
        final byte[] savedPhase = this.savedPhase;
        if (!hasPB && !hasBigPB) {
            if (!useVmtfInFocused) {
                for (int i = trailEnd - 1; i >= keep; i--) {
                    int lit = trail[i];
                    int v = lit >>> 1;
                    val[lit] = 0;
                    val[lit ^ 1] = 0;
                    if (savePhases) savedPhase[v] = (byte) (lit & 1);
                    heapPush(v);
                }
            } else {
                for (int i = trailEnd - 1; i >= keep; i--) {
                    int lit = trail[i];
                    int v = lit >>> 1;
                    val[lit] = 0;
                    val[lit ^ 1] = 0;
                    if (savePhases) savedPhase[v] = (byte) (lit & 1);
                    heapPush(v);
                    vmtfOnUnassign(v);
                }
            }
        } else {
            final long[] pbSlack = this.pbSlack;
            for (int i = trailEnd - 1; i >= keep; i--) {
                int lit = trail[i];
                if (i < qhead) {
                    if (hasPB) {
                        int plen = pbWatchLen[lit];
                        if (plen > 0) {
                            int[] pids = pbWatchPid[lit];
                            long[] cs = pbWatchCoeff[lit];
                            for (int j = 0; j < plen; j++) {
                                pbSlack[pids[j]] += cs[j];
                            }
                        }
                    }
                    if (hasBigPB) {
                        int blen = bigPbWatchLen[lit];
                        if (blen > 0) {
                            int[] bw = bigPbWatches[lit];
                            for (int j = 0; j < blen; j += 2) {
                                BigPBConstr bp = bigPbs.get(bw[j]);
                                bp.slack = bp.slack.add(bp.coeffs[bw[j + 1]]);
                            }
                        }
                    }
                }
                int v = lit >>> 1;
                val[lit] = 0;
                val[lit ^ 1] = 0;
                if (savePhases) savedPhase[v] = (byte) (lit & 1);
                heapPush(v);
                if (useVmtfInFocused) vmtfOnUnassign(v);
            }
        }
        trailEnd = keep;
        qhead = keep;
        depth = targetLevel;
        xorEngine.onBacktrack(targetLevel);
    }

    // -----------------------------------------------------------------------
    // Adding constraints (clauses, AMO, Cardinality, PB)
    // Returns false if immediately UNSAT at level 0.
    // -----------------------------------------------------------------------

    int allocVar() {
        int v = numVars + 1;
        ensureVars(v);
        return v;
    }

    int allocInternalAuxVar() {
        return allocVar();
    }

    public boolean addParity(int[] rawLits, int rawLen, boolean even) {
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        totalAddedConstraints++;
        if (depth > 0) backtrack(0);
        if (inconsistent) return false;
        return xorEngine.addExplicitParity(rawLits, rawLen, even);
    }

    public boolean addClause(int[] rawLits, int rawLen) {
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        rawTseitinNoCircuit = false;
        if (depth > 0) backtrack(0);
        totalAddedConstraints++;
        if (recordProof) {
            proofOrigClauses.add(Arrays.copyOf(rawLits, rawLen));
        }
        if (inconsistent) return false;
        if (rawLen == 0) {
            inconsistent = true;
            return false;
        }
        // Fast path for binary / ternary without allocating
        int n = 0;
        if (scratchLits.length < rawLen) {
            scratchLits = new int[Math.max(rawLen, scratchLits.length * 2)];
        }
        boolean taut = false;
        for (int i = 0; i < rawLen; i++) {
            int l = rawLits[i];
            byte vl = val[l];
            if (vl > 0) {
                taut = true;
                break;
            }
            if (vl < 0) continue; // false at level 0
            int v = l >>> 1;
            if (seen[v]) {
                // Check if same or opposite polarity
                boolean opp = false;
                for (int j = 0; j < n; j++) {
                    if ((scratchLits[j] >>> 1) == v) {
                        if (scratchLits[j] != l) opp = true;
                        break;
                    }
                }
                if (opp) {
                    taut = true;
                    break;
                }
                continue; // duplicate literal
            }
            seen[v] = true;
            scratchLits[n++] = l;
        }
        for (int i = 0; i < n; i++) seen[scratchLits[i] >>> 1] = false;
        if (taut) return true;
        if (n == 0) {
            inconsistent = true;
            return false;
        }
        if (n == 1) {
            assign(scratchLits[0], 0);
            if (propagate() != 0) {
                inconsistent = true;
                return false;
            }
            return true;
        }
        if (n == 2) {
            int a = scratchLits[0], b = scratchLits[1];
            addBinWatch(a ^ 1, b);
            addBinWatch(b ^ 1, a);
            statBinaryClauses++;
            return true;
        }
        allocClause(scratchLits, n, false, 0);
        return true;
    }

    /**
     * Add native cardinality constraint: at-least d of lits[0..len-1] must be true.
     * Handles duplicates, complementary pairs, and level-0 assigned literals cleanly.
     */
    public boolean addAtLeast(int[] rawLits, int rawLen, int d) {
        if (recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        if (depth > 0) backtrack(0);
        totalAddedConstraints++;
        if (inconsistent) return false;
        if (d <= 0) return true;

        // Normalize: fold level-0 assigned literals, check for repeated variables
        int[] counts = null; // lazy fallback if duplicate vars exist
        int n = 0;
        if (scratchLits.length < rawLen) {
            scratchLits = new int[Math.max(rawLen, scratchLits.length * 2)];
        }
        boolean hasDuplicates = false;
        for (int i = 0; i < rawLen; i++) {
            int l = rawLits[i];
            byte vl = val[l];
            if (vl > 0) {
                d--;
                continue;
            }
            if (vl < 0) continue;
            int v = l >>> 1;
            if (seen[v]) {
                hasDuplicates = true;
            } else {
                seen[v] = true;
            }
            scratchLits[n++] = l;
        }
        for (int i = 0; i < n; i++) seen[scratchLits[i] >>> 1] = false;

        if (hasDuplicates) {
            // Convert weighted multiplicities cleanly into a normalized PB constraint!
            long[] coeffs = new long[n];
            Arrays.fill(coeffs, 1L);
            return addPBLongInternal(scratchLits, coeffs, n, d);
        }

        if (d <= 0) return true;
        if (d > n) {
            inconsistent = true;
            return false;
        }
        if (d == 1) {
            return addClauseInternalNormalized(scratchLits, n);
        }
        if (d == n) {
            for (int i = 0; i < n; i++) {
                int l = scratchLits[i];
                if (val[l] < 0) {
                    inconsistent = true;
                    return false;
                }
                if (val[l] == 0) assign(l, 0);
            }
            if (propagate() != 0) {
                inconsistent = true;
                return false;
            }
            return true;
        }
        if (d == n - 1) {
            // at-least (n-1) of l_i  <=>  at-most 1 of (~l_i)!
            int[] negs = new int[n];
            for (int i = 0; i < n; i++) negs[i] = scratchLits[i] ^ 1;
            return addAmoNormalized(negs);
        }
        // General native cardinality: at-least d (2 <= d <= n-2), watch d+1 literals
        int[] lits = Arrays.copyOf(scratchLits, n);
        int cid = cards.size();
        cards.add(new CardConstr(lits, d));
        hasCard = true;
        for (int i = 0; i <= d; i++) {
            addCardWatch(lits[i] ^ 1, cid);
        }
        return true;
    }

    public boolean addAtMost(int[] rawLits, int rawLen, int k) {
        if (recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        lastSolveWasSat = false;
        if (k < 0) {
            if (depth > 0) backtrack(0);
            inconsistent = true;
            return false;
        }
        int[] negs = new int[rawLen];
        for (int i = 0; i < rawLen; i++) negs[i] = rawLits[i] ^ 1;
        return addAtLeast(negs, rawLen, rawLen - k);
    }

    private boolean addClauseInternalNormalized(int[] lits, int n) {
        if (n == 0) {
            inconsistent = true;
            return false;
        }
        if (n == 1) {
            assign(lits[0], 0);
            if (propagate() != 0) {
                inconsistent = true;
                return false;
            }
            return true;
        }
        if (n == 2) {
            addBinWatch(lits[0] ^ 1, lits[1]);
            addBinWatch(lits[1] ^ 1, lits[0]);
            statBinaryClauses++;
            return true;
        }
        allocClause(lits, n, false, 0);
        return true;
    }

    /** Native AMO over n distinct unassigned literals (n >= 2). */
    private boolean addAmoNormalized(int[] lits) {
        int n = lits.length;
        if (n <= 3) {
            for (int i = 0; i < n; i++) {
                for (int j = i + 1; j < n; j++) {
                    addBinWatch(lits[i], lits[j] ^ 1);
                    addBinWatch(lits[j], lits[i] ^ 1);
                    statBinaryClauses++;
                }
            }
            return true;
        }
        int amoId = amos.size();
        amos.add(lits);
        hasAMO = true;
        for (int l : lits) {
            addAmoWatch(l, amoId);
        }
        return true;
    }

    /**
     * Add weighted PB constraint sum(coeffs[i] * lits[i]) >= rhs (long fast path).
     * Supports arbitrary signs, repeated variables, and complementary literals.
     */
    public boolean addPBLong(int[] rawLits, long[] rawCoeffs, int rawLen, long rhs) {
        if (recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        if (depth > 0) backtrack(0);
        totalAddedConstraints++;
        if (inconsistent) return false;
        return addPBLongInternal(rawLits, rawCoeffs, rawLen, rhs);
    }

    private boolean addPBLongInternal(int[] rawLits, long[] rawCoeffs, int rawLen, long rhs) {
      while (true) {
        // Combine terms on identical variables using BigInteger only if overflow threatens
        // First pass: check max sum of abs coeffs to ensure safe long arithmetic
        long absSum = 0;
        boolean overflow = false;
        for (int i = 0; i < rawLen; i++) {
            long c = rawCoeffs[i];
            if (c == Long.MIN_VALUE) { overflow = true; break; }
            long ac = c < 0 ? -c : c;
            if (absSum > (Long.MAX_VALUE / 4) - ac) { overflow = true; break; }
            absSum += ac;
        }
        if (overflow || rhs > Long.MAX_VALUE / 4 || rhs < Long.MIN_VALUE / 4) {
            BigInteger[] bc = new BigInteger[rawLen];
            for (int i = 0; i < rawLen; i++) bc[i] = BigInteger.valueOf(rawCoeffs[i]);
            return addPBBigInternal(rawLits, bc, rawLen, BigInteger.valueOf(rhs));
        }

        // Accumulate net coefficient per variable (positive = coeff on pos lit)
        // Use a clean HashMap only when duplicates exist, or direct scan via seen[]!
        int[] touchedVars = new int[rawLen];
        int touchedLen = 0;
        boolean hasDup = false;
        for (int i = 0; i < rawLen; i++) {
            if (rawCoeffs[i] == 0) continue;
            int v = rawLits[i] >>> 1;
            if (seen[v]) { hasDup = true; break; }
            seen[v] = true;
            touchedVars[touchedLen++] = v;
        }
        for (int i = 0; i < touchedLen; i++) seen[touchedVars[i]] = false;

        int[] lits;
        long[] coeffs;
        int m = 0;
        if (!hasDup) {
            lits = new int[rawLen];
            coeffs = new long[rawLen];
            for (int i = 0; i < rawLen; i++) {
                long c = rawCoeffs[i];
                if (c == 0) continue;
                int l = rawLits[i];
                if (c < 0) {
                    c = -c;
                    l = l ^ 1;
                    rhs += c;
                }
                byte vl = val[l];
                if (vl > 0) { rhs -= c; continue; }
                if (vl < 0) continue;
                lits[m] = l;
                coeffs[m] = c;
                m++;
            }
        } else {
            java.util.HashMap<Integer, Long> acc = new java.util.HashMap<>(rawLen * 2);
            for (int i = 0; i < rawLen; i++) {
                long c = rawCoeffs[i];
                if (c == 0) continue;
                int l = rawLits[i];
                int v = l >>> 1;
                if ((l & 1) == 1) {
                    // c * (~v) = c - c * v
                    rhs -= c;
                    c = -c;
                }
                acc.merge(v, c, Long::sum);
            }
            lits = new int[acc.size()];
            coeffs = new long[acc.size()];
            for (java.util.Map.Entry<Integer, Long> e : acc.entrySet()) {
                long c = e.getValue();
                if (c == 0) continue;
                int v = e.getKey();
                int l;
                if (c > 0) {
                    l = v << 1;
                } else {
                    c = -c;
                    l = (v << 1) | 1;
                    rhs += c;
                }
                byte vl = val[l];
                if (vl > 0) { rhs -= c; continue; }
                if (vl < 0) continue;
                lits[m] = l;
                coeffs[m] = c;
                m++;
            }
        }

        if (rhs <= 0) return true;
        if (m == 0) {
            inconsistent = true;
            return false;
        }

        // Saturate coefficients > rhs to rhs, compute GCD and weightSum
        long g = 0;
        long wsum = 0;
        for (int i = 0; i < m; i++) {
            if (coeffs[i] > rhs) coeffs[i] = rhs;
            g = gcdLong(g, coeffs[i]);
            wsum += coeffs[i];
        }
        if (wsum < rhs) {
            inconsistent = true;
            return false;
        }
        if (g > 1) {
            rhs = (rhs + g - 1) / g; // ceil(rhs / g)
            wsum = 0;
            for (int i = 0; i < m; i++) {
                coeffs[i] /= g;
                wsum += coeffs[i];
            }
            if (wsum < rhs) {
                inconsistent = true;
                return false;
            }
        }

        // Check if all coefficients are 1 -> degrade to native Clause / AMO / Card!
        boolean allOnes = true;
        for (int i = 0; i < m; i++) {
            if (coeffs[i] != 1L) { allOnes = false; break; }
        }
        if (allOnes) {
            int d = (int) rhs;
            if (d == 1) return addClauseInternalNormalized(lits, m);
            if (d == m) {
                for (int i = 0; i < m; i++) {
                    if (val[lits[i]] < 0) { inconsistent = true; return false; }
                    if (val[lits[i]] == 0) assign(lits[i], 0);
                }
                if (propagate() != 0) { inconsistent = true; return false; }
                return true;
            }
            if (d == m - 1) {
                int[] negs = new int[m];
                for (int i = 0; i < m; i++) negs[i] = lits[i] ^ 1;
                return addAmoNormalized(negs);
            }
            int[] clits = Arrays.copyOf(lits, m);
            int cid = cards.size();
            cards.add(new CardConstr(clits, d));
            hasCard = true;
            for (int i = 0; i <= d; i++) addCardWatch(clits[i] ^ 1, cid);
            return true;
        }

        // Sort descending by coefficient (insertion sort for small, merge/index sort for large)
        int[] sl = Arrays.copyOf(lits, m);
        long[] sc = Arrays.copyOf(coeffs, m);
        sortDescending(sl, sc, m);

        // Immediately propagate any forced literals at level 0 (where wsum - c_i < rhs)
        long slack = wsum - rhs;
        boolean propagatedUnit = false;
        for (int i = 0; i < m && sc[i] > slack; i++) {
            if (val[sl[i]] < 0) { inconsistent = true; return false; }
            if (val[sl[i]] == 0) {
                assign(sl[i], 0);
                propagatedUnit = true;
            }
        }
        if (propagatedUnit) {
            if (propagate() != 0) { inconsistent = true; return false; }
            // Iteratively re-normalize with newly assigned level-0 literals (O(1) stack)
            rawLits = sl;
            rawCoeffs = sc;
            rawLen = m;
            continue;
        }

        int pid = pbs.size();
        PBConstr pb = new PBConstr(sl, sc, rhs, wsum, false, 0);
        pbs.add(pb);
        ensurePbCap(pid);
        pbSlack[pid] = wsum - rhs;
        pbMaxCoeff[pid] = sc[0];
        hasPB = true;
        hasOriginalPB = true;
        for (int i = 0; i < m; i++) {
            addPbWatch(sl[i] ^ 1, pid, sc[i]);
        }
        return true;
      }
    }

    public boolean addPBBig(int[] rawLits, BigInteger[] rawCoeffs, int rawLen, BigInteger rhs) {
        if (recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        if (depth > 0) backtrack(0);
        totalAddedConstraints++;
        if (inconsistent) return false;
        return addPBBigInternal(rawLits, rawCoeffs, rawLen, rhs);
    }

    private boolean addPBBigInternal(int[] rawLits, BigInteger[] rawCoeffs, int rawLen, BigInteger rhs) {
      while (true) {
        java.util.HashMap<Integer, BigInteger> acc = new java.util.HashMap<>(rawLen * 2);
        for (int i = 0; i < rawLen; i++) {
            BigInteger c = rawCoeffs[i];
            if (c.signum() == 0) continue;
            int l = rawLits[i];
            int v = l >>> 1;
            if ((l & 1) == 1) {
                rhs = rhs.subtract(c);
                c = c.negate();
            }
            acc.merge(v, c, BigInteger::add);
        }
        int[] lits = new int[acc.size()];
        BigInteger[] coeffs = new BigInteger[acc.size()];
        int m = 0;
        for (java.util.Map.Entry<Integer, BigInteger> e : acc.entrySet()) {
            BigInteger c = e.getValue();
            if (c.signum() == 0) continue;
            int v = e.getKey();
            int l;
            if (c.signum() > 0) {
                l = v << 1;
            } else {
                c = c.negate();
                l = (v << 1) | 1;
                rhs = rhs.add(c);
            }
            byte vl = val[l];
            if (vl > 0) { rhs = rhs.subtract(c); continue; }
            if (vl < 0) continue;
            lits[m] = l;
            coeffs[m] = c;
            m++;
        }
        if (rhs.signum() <= 0) return true;
        if (m == 0) { inconsistent = true; return false; }

        BigInteger g = BigInteger.ZERO;
        BigInteger wsum = BigInteger.ZERO;
        for (int i = 0; i < m; i++) {
            if (coeffs[i].compareTo(rhs) > 0) coeffs[i] = rhs;
            g = g.gcd(coeffs[i]);
            wsum = wsum.add(coeffs[i]);
        }
        if (wsum.compareTo(rhs) < 0) { inconsistent = true; return false; }
        if (g.compareTo(BigInteger.ONE) > 0) {
            BigInteger[] qr = rhs.add(g.subtract(BigInteger.ONE)).divideAndRemainder(g);
            rhs = qr[0];
            wsum = BigInteger.ZERO;
            for (int i = 0; i < m; i++) {
                coeffs[i] = coeffs[i].divide(g);
                wsum = wsum.add(coeffs[i]);
            }
            if (wsum.compareTo(rhs) < 0) { inconsistent = true; return false; }
        }

        // If reduced weightSum now fits safely in long, delegate to fast long PB!
        if (wsum.bitLength() <= 60 && rhs.bitLength() <= 60) {
            long[] lc = new long[m];
            for (int i = 0; i < m; i++) lc[i] = coeffs[i].longValue();
            return addPBLongInternal(lits, lc, m, rhs.longValue());
        }

        int[] sl = Arrays.copyOf(lits, m);
        BigInteger[] sc = Arrays.copyOf(coeffs, m);
        sortDescendingBig(sl, sc, m);

        BigInteger slack = wsum.subtract(rhs);
        boolean propagatedUnit = false;
        for (int i = 0; i < m && sc[i].compareTo(slack) > 0; i++) {
            if (val[sl[i]] < 0) { inconsistent = true; return false; }
            if (val[sl[i]] == 0) { assign(sl[i], 0); propagatedUnit = true; }
        }
        if (propagatedUnit) {
            if (propagate() != 0) { inconsistent = true; return false; }
            rawLits = sl;
            rawCoeffs = sc;
            rawLen = m;
            continue;
        }

        int bpid = bigPbs.size();
        bigPbs.add(new BigPBConstr(sl, sc, rhs, wsum));
        hasBigPB = true;
        for (int i = 0; i < m; i++) addBigPbWatch(sl[i] ^ 1, bpid, i);
        return true;
      }
    }

    private static long gcdLong(long a, long b) {
        while (b != 0) {
            long t = a % b;
            a = b;
            b = t;
        }
        return a;
    }

    private static void sortDescending(int[] lits, long[] coeffs, int n) {
        // Insertion sort for small n, Shell/heap sort for large n
        if (n <= 32) {
            for (int i = 1; i < n; i++) {
                long c = coeffs[i];
                int l = lits[i];
                int j = i - 1;
                while (j >= 0 && coeffs[j] < c) {
                    coeffs[j + 1] = coeffs[j];
                    lits[j + 1] = lits[j];
                    j--;
                }
                coeffs[j + 1] = c;
                lits[j + 1] = l;
            }
        } else {
            Integer[] idx = new Integer[n];
            for (int i = 0; i < n; i++) idx[i] = i;
            Arrays.sort(idx, (a, b) -> Long.compare(coeffs[b], coeffs[a]));
            int[] nl = new int[n];
            long[] nc = new long[n];
            for (int i = 0; i < n; i++) {
                nl[i] = lits[idx[i]];
                nc[i] = coeffs[idx[i]];
            }
            System.arraycopy(nl, 0, lits, 0, n);
            System.arraycopy(nc, 0, coeffs, 0, n);
        }
    }

    private static void sortDescendingBig(int[] lits, BigInteger[] coeffs, int n) {
        Integer[] idx = new Integer[n];
        for (int i = 0; i < n; i++) idx[i] = i;
        Arrays.sort(idx, (a, b) -> coeffs[b].compareTo(coeffs[a]));
        int[] nl = new int[n];
        BigInteger[] nc = new BigInteger[n];
        for (int i = 0; i < n; i++) {
            nl[i] = lits[idx[i]];
            nc[i] = coeffs[idx[i]];
        }
        System.arraycopy(nl, 0, lits, 0, n);
        System.arraycopy(nc, 0, coeffs, 0, n);
    }

    // -----------------------------------------------------------------------
    // Boolean Constraint Propagation (BCP) — Ultra-Tight Hot Loop!
    // -----------------------------------------------------------------------

    int propagate() {
        final byte[] val = this.val;
        final int[] arena = this.arena;

        while (qhead < trailEnd) {
            final int p = trail[qhead++];
            statPropagations++;

            // 1. Inline Binary Watches (ZERO arena lookup!)
            final int blen = binLen[p];
            if (blen > 0) {
                final int[] bw = binWatches[p];
                for (int i = 0; i < blen; i++) {
                    final int q = bw[i];
                    final byte vq = val[q];
                    if (vq == 0) {
                        assign(q, REASON_BIN_FLAG | p);
                    } else if (vq < 0) {
                        binConfA = p ^ 1;
                        binConfB = q;
                        if (hasPB || hasBigPB) updatePbSlacksOnly(p);
                        return CONFLICT_BIN;
                    }
                }
            }

            // 2. Native AMO Watches (outlined to keep pure-SAT propagate() tiny for C2!)
            if (hasAMO) {
                final int amoConf = propagateAmo(p);
                if (amoConf != 0) return amoConf;
            }

            // 3. Clause Watches with Blocking Literals
            final int wlen = watchLen[p];
            if (wlen > 0) {
                final int falseLit = p ^ 1;
                final int[] wl = watches[p];
                int out = 0;
                int i = 0;
                while (i < wlen) {
                    final int blocker = wl[i];
                    final int cref = wl[i + 1];
                    i += 2;

                    if (val[blocker] > 0) {
                        wl[out] = blocker;
                        wl[out + 1] = cref;
                        out += 2;
                        continue;
                    }
                    final int hdr0 = arena[cref];
                    if (hdr0 < 0) {
                        if (cref == vivifyHiddenCref) {
                            wl[out] = blocker;
                            wl[out + 1] = cref;
                            out += 2;
                        }
                        continue; // deleted or temporarily hidden during vivification
                    }

                    int lit0 = arena[cref + 2];
                    int lit1 = arena[cref + 3];
                    if (lit0 == falseLit) {
                        arena[cref + 2] = lit1;
                        arena[cref + 3] = falseLit;
                        lit0 = lit1;
                    }
                    final byte v0 = val[lit0];
                    if (v0 > 0) {
                        wl[out] = lit0;
                        wl[out + 1] = cref;
                        out += 2;
                        continue;
                    }

                    final int clen = hdr0 & CL_LEN_MASK;
                    final int base = cref + 2;
                    int foundIdx = -1;
                    if (clen <= 8) {
                        for (int k = 2; k < clen; k++) {
                            if (val[arena[base + k]] >= 0) {
                                foundIdx = k;
                                break;
                            }
                        }
                    } else {
                        int pos = arena[cref + 1] >>> CL_POS_SHIFT;
                        if (pos < 2 || pos >= clen) pos = 2;
                        for (int k = pos; k < clen; k++) {
                            if (val[arena[base + k]] >= 0) { foundIdx = k; break; }
                        }
                        if (foundIdx < 0) {
                            for (int k = 2; k < pos; k++) {
                                if (val[arena[base + k]] >= 0) { foundIdx = k; break; }
                            }
                        }
                        if (foundIdx >= 0) {
                            arena[cref + 1] = (arena[cref + 1] & 0xFFFF) | (foundIdx << CL_POS_SHIFT);
                        }
                    }

                    if (foundIdx >= 0) {
                        final int repl = arena[base + foundIdx];
                        arena[cref + 3] = repl;
                        arena[base + foundIdx] = falseLit;
                        addClauseWatch(repl ^ 1, lit0, cref);
                    } else {
                        wl[out] = lit0;
                        wl[out + 1] = cref;
                        out += 2;
                        if (v0 < 0) {
                            while (i < wlen) {
                                wl[out++] = wl[i++];
                                wl[out++] = wl[i++];
                            }
                            watchLen[p] = out;
                            if (hasPB || hasBigPB) updatePbSlacksOnly(p);
                            return cref;
                        }
                        assign(lit0, cref);
                    }
                }
                watchLen[p] = out;
            }

            // 4-7. Outlined non-clausal propagators (keeps core BCP register-optimal!)
            if (hasCard) {
                final int cConf = propagateCard(p);
                if (cConf != 0) return cConf;
            }
            if (hasPB) {
                final int pbConf = propagatePB(p);
                if (pbConf != 0) return pbConf;
            }
            if (hasBigPB) {
                final int bpConf = propagateBigPB(p);
                if (bpConf != 0) return bpConf;
            }
            if (xorEngine.active) {
                final int xorConf = xorEngine.propagateLit(p);
                if (xorConf >= 0) {
                    return REASON_XOR_FLAG | xorConf;
                }
            }
        }
        return 0;
    }

    private int propagateAmo(int p) {
        final int alen = amoWatchLen[p];
        if (alen == 0) return 0;
        final byte[] val = this.val;
        final int[] aw = amoWatches[p];
        for (int i = 0; i < alen; i++) {
            final int[] lits = amos.get(aw[i]);
            for (int j = 0, m = lits.length; j < m; j++) {
                final int other = lits[j];
                if (other == p) continue;
                final int q = other ^ 1;
                final byte vq = val[q];
                if (vq == 0) {
                    assign(q, REASON_BIN_FLAG | p);
                } else if (vq < 0) {
                    binConfA = p ^ 1;
                    binConfB = q;
                    if (hasPB || hasBigPB) updatePbSlacksOnly(p);
                    return CONFLICT_BIN;
                }
            }
        }
        return 0;
    }

    private int propagateCard(int p) {
        final int clen = cardWatchLen[p];
        if (clen == 0) return 0;
        final byte[] val = this.val;
        final int falseLit = p ^ 1;
        final int[] cw = cardWatches[p];
        int out = 0;
        int i = 0;
        while (i < clen) {
            final int cid = cw[i++];
            final CardConstr card = cards.get(cid);
            final int[] lits = card.lits;
            final int d = card.d;
            final int m = lits.length;

            int slot = -1;
            for (int k = 0; k <= d; k++) {
                if (lits[k] == falseLit) { slot = k; break; }
            }
            if (slot < 0) continue;

            int replIdx = -1;
            for (int k = d + 1; k < m; k++) {
                if (val[lits[k]] >= 0) { replIdx = k; break; }
            }
            if (replIdx >= 0) {
                final int repl = lits[replIdx];
                lits[slot] = repl;
                lits[replIdx] = falseLit;
                addCardWatch(repl ^ 1, cid);
            } else {
                cw[out++] = cid;
                for (int k = 0; k <= d; k++) {
                    if (k == slot) continue;
                    final int q = lits[k];
                    final byte vq = val[q];
                    if (vq == 0) {
                        assign(q, REASON_CARD_FLAG | cid);
                    } else if (vq < 0) {
                        while (i < clen) cw[out++] = cw[i++];
                        cardWatchLen[p] = out;
                        if (hasPB || hasBigPB) updatePbSlacksOnly(p);
                        return REASON_CARD_FLAG | cid;
                    }
                }
            }
        }
        cardWatchLen[p] = out;
        return 0;
    }

    private int propagatePB(int p) {
        final int plen = pbWatchLen[p];
        if (plen == 0) return 0;
        final int[] pids = pbWatchPid[p];
        final long[] cs = pbWatchCoeff[p];
        final long[] slks = this.pbSlack;
        final long[] maxCs = this.pbMaxCoeff;
        boolean anyTrigger = false;
        for (int i = 0; i < plen; i++) {
            final int pid = pids[i];
            final long slk = slks[pid] - cs[i];
            slks[pid] = slk;
            if (slk < maxCs[pid]) anyTrigger = true;
        }
        if (anyTrigger) {
            final byte[] val = this.val;
            for (int i = 0; i < plen; i++) {
                final int pid = pids[i];
                final long slk = slks[pid];
                if (slk < 0) {
                    if (hasBigPB) updateBigPbSlacksOnly(p);
                    return REASON_PB_FLAG | pid;
                }
                if (slk < maxCs[pid]) {
                    final PBConstr pb = pbs.get(pid);
                    final long[] coeffs = pb.coeffs;
                    final int[] lits = pb.lits;
                    final int m = lits.length;
                    for (int j = 0; j < m && coeffs[j] > slk; j++) {
                        final int q = lits[j];
                        if (val[q] == 0) {
                            assign(q, REASON_PB_FLAG | pid);
                        }
                    }
                }
            }
        }
        return 0;
    }

    private int propagateBigPB(int p) {
        final int bplen = bigPbWatchLen[p];
        if (bplen == 0) return 0;
        final byte[] val = this.val;
        final int[] bpw = bigPbWatches[p];
        for (int i = 0; i < bplen; i += 2) {
            final BigPBConstr bp = bigPbs.get(bpw[i]);
            bp.slack = bp.slack.subtract(bp.coeffs[bpw[i + 1]]);
        }
        for (int i = 0; i < bplen; i += 2) {
            final int bpid = bpw[i];
            final BigPBConstr bp = bigPbs.get(bpid);
            final BigInteger slk = bp.slack;
            if (slk.signum() < 0) return REASON_BIGPB_FLAG | bpid;
            final BigInteger[] coeffs = bp.coeffs;
            if (slk.compareTo(coeffs[0]) < 0) {
                final int[] lits = bp.lits;
                for (int j = 0; j < lits.length && coeffs[j].compareTo(slk) > 0; j++) {
                    final int q = lits[j];
                    if (val[q] == 0) assign(q, REASON_BIGPB_FLAG | bpid);
                }
            }
        }
        return 0;
    }

    /** Ensure PB/BigPB slacks are updated for p even when an earlier constraint conflicted. */
    private void updatePbSlacksOnly(int p) {
        if (hasPB) {
            final int plen = pbWatchLen[p];
            if (plen > 0) {
                final int[] pids = pbWatchPid[p];
                final long[] cs = pbWatchCoeff[p];
                final long[] slks = this.pbSlack;
                for (int i = 0; i < plen; i++) {
                    slks[pids[i]] -= cs[i];
                }
            }
        }
        updateBigPbSlacksOnly(p);
    }

    private void updateBigPbSlacksOnly(int p) {
        if (hasBigPB) {
            final int bplen = bigPbWatchLen[p];
            if (bplen > 0) {
                final int[] bpw = bigPbWatches[p];
                for (int i = 0; i < bplen; i += 2) {
                    final BigPBConstr bp = bigPbs.get(bpw[i]);
                    bp.slack = bp.slack.subtract(bp.coeffs[bpw[i + 1]]);
                }
            }
        }
    }

    // -----------------------------------------------------------------------
    // 1-UIP Conflict Analysis + Dynamic LBD + Recursive & Binary Minimization
    // -----------------------------------------------------------------------

    private int analyzePending;

    private void markConflictLit(int lit) {
        int v = lit >>> 1;
        if (seen[v]) return;
        int lv = level[v];
        if (lv == 0) return;
        seen[v] = true;
        seenClear[seenClearLen++] = v;
        bumpBuf[bumpLen++] = v;
        if (lv == depth) {
            analyzePending++;
        } else {
            learnedBuf[learnedLen++] = lit;
        }
    }

    private void expandReason(int cause, int pivotLit) {
        if (cause == CONFLICT_BIN) {
            markConflictLit(binConfA);
            markConflictLit(binConfB);
            return;
        }
        int tag = cause & REASON_TAG_MASK;
        if (tag == 0) {
            // Clause cref in arena
            int hdr0 = arena[cause];
            int len = hdr0 & CL_LEN_MASK;
            int base = cause + 2;
            int startIdx = (pivotLit != 0) ? 1 : 0; // lit0 is always pivotLit when explaining an implication
            if (pivotLit != 0 && arena[base] != pivotLit) startIdx = 0;
            for (int i = startIdx; i < len; i++) {
                int l = arena[base + i];
                if (l != pivotLit) markConflictLit(l);
            }
            // Dynamic LBD update & usage bump for learned clauses (Kissat 2-bit used counter!)
            if ((hdr0 & CL_LEARNED_BIT) != 0) {
                int hdr1 = arena[cause + 1];
                int oldLbd = hdr1 & CL_LBD_MASK;
                int used = (hdr1 & CL_USED_MASK) >>> CL_USED_SHIFT;
                if (used < 2) used++;
                int newLbd = oldLbd;
                if (oldLbd > TIER1_MAX_LBD) {
                    int nl = computeClauseLbd(base, len);
                    if (nl < oldLbd) {
                        newLbd = nl;
                        int midCap = (emaCount >= 100) ? Math.max(TIER2_MAX_LBD, (int) (slowLbdEma * 0.85)) : TIER2_MAX_LBD;
                        int newTier = (nl <= TIER1_MAX_LBD) ? 0 : (nl <= midCap ? 1 : 2);
                        int oldTier = (hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT;
                        if (newTier < oldTier) {
                            if (oldTier == 2) localLearnedCount--;
                            arena[cause] = (hdr0 & ~CL_TIER_MASK) | (newTier << CL_TIER_SHIFT);
                        }
                    }
                }
                arena[cause + 1] = (hdr1 & ~(CL_LBD_MASK | CL_USED_MASK))
                        | Math.min(newLbd, CL_LBD_MASK) | (used << CL_USED_SHIFT);
            }
            return;
        }
        if (tag == REASON_BIN_FLAG) {
            // Implied by true literal p = cause & REASON_VAL_MASK -> reason literal is p ^ 1 (false)
            int p = cause & REASON_VAL_MASK;
            markConflictLit(p ^ 1);
            return;
        }
        if (tag == REASON_XOR_FLAG) {
            int[] cl = xorEngine.getReasonClause(cause & REASON_VAL_MASK);
            for (int l : cl) {
                if (l != pivotLit) markConflictLit(l);
            }
            return;
        }
        if (tag == REASON_CARD_FLAG) {
            int cid = cause & REASON_VAL_MASK;
            CardConstr card = cards.get(cid);
            int[] lits = card.lits;
            int m = lits.length;
            int d = card.d;
            if (pivotLit == 0) {
                // Conflict: need (m - d + 1) falsified literals from card.lits
                int need = m - d + 1;
                // First take level-0 falsified literals (free!)
                for (int i = 0; i < m && need > 0; i++) {
                    int l = lits[i];
                    if (val[l] < 0 && level[l >>> 1] == 0) need--;
                }
                // Then prefer already-seen falsified literals, then remaining falsified literals
                for (int i = 0; i < m && need > 0; i++) {
                    int l = lits[i];
                    if (val[l] < 0 && level[l >>> 1] > 0 && seen[l >>> 1]) need--;
                }
                for (int i = 0; i < m && need > 0; i++) {
                    int l = lits[i];
                    if (val[l] < 0 && level[l >>> 1] > 0 && !seen[l >>> 1]) {
                        markConflictLit(l);
                        need--;
                    }
                }
            } else {
                // Implication of pivotLit: need (m - d) falsified literals assigned BEFORE pivotLit
                int maxPos = trailPos[pivotLit >>> 1];
                int need = m - d;
                for (int i = 0; i < m && need > 0; i++) {
                    int l = lits[i];
                    if (l != pivotLit && val[l] < 0 && level[l >>> 1] == 0) need--;
                }
                for (int i = 0; i < m && need > 0; i++) {
                    int l = lits[i];
                    if (l != pivotLit && val[l] < 0) {
                        int v = l >>> 1;
                        if (level[v] > 0 && trailPos[v] < maxPos && seen[v]) need--;
                    }
                }
                for (int i = 0; i < m && need > 0; i++) {
                    int l = lits[i];
                    if (l != pivotLit && val[l] < 0) {
                        int v = l >>> 1;
                        if (level[v] > 0 && trailPos[v] < maxPos && !seen[v]) {
                            markConflictLit(l);
                            need--;
                        }
                    }
                }
            }
            return;
        }
        if (tag == REASON_PB_FLAG) {
            int pid = cause & REASON_VAL_MASK;
            PBConstr pb = pbs.get(pid);
            int[] lits = pb.lits;
            long[] coeffs = pb.coeffs;
            int m = lits.length;
            long target;
            int maxPos;
            if (pivotLit == 0) {
                target = pb.weightSum - pb.rhs + 1;
                maxPos = trailEnd;
            } else {
                long cp = 0;
                for (int i = 0; i < m; i++) {
                    if (lits[i] == pivotLit) { cp = coeffs[i]; break; }
                }
                target = pb.weightSum - pb.rhs - cp + 1;
                maxPos = trailPos[pivotLit >>> 1];
            }
            long acc = 0;
            // 1. Level-0 falsified literals are FREE
            for (int i = 0; i < m && acc < target; i++) {
                int l = lits[i];
                if (l != pivotLit && val[l] < 0 && level[l >>> 1] == 0) acc += coeffs[i];
            }
            // 2. Already-seen falsified literals assigned before pivotLit
            for (int i = 0; i < m && acc < target; i++) {
                int l = lits[i];
                if (l != pivotLit && val[l] < 0) {
                    int v = l >>> 1;
                    if (level[v] > 0 && trailPos[v] < maxPos && seen[v]) acc += coeffs[i];
                }
            }
            // 3. Remaining falsified literals (already sorted largest coeff first!)
            for (int i = 0; i < m && acc < target; i++) {
                int l = lits[i];
                if (l != pivotLit && val[l] < 0) {
                    int v = l >>> 1;
                    if (level[v] > 0 && trailPos[v] < maxPos && !seen[v]) {
                        markConflictLit(l);
                        acc += coeffs[i];
                    }
                }
            }
            return;
        }
        if (tag == REASON_BIGPB_FLAG) {
            int bpid = cause & REASON_VAL_MASK;
            BigPBConstr bp = bigPbs.get(bpid);
            int[] lits = bp.lits;
            BigInteger[] coeffs = bp.coeffs;
            int m = lits.length;
            BigInteger target;
            int maxPos;
            if (pivotLit == 0) {
                target = bp.weightSum.subtract(bp.rhs).add(BigInteger.ONE);
                maxPos = trailEnd;
            } else {
                BigInteger cp = BigInteger.ZERO;
                for (int i = 0; i < m; i++) {
                    if (lits[i] == pivotLit) { cp = coeffs[i]; break; }
                }
                target = bp.weightSum.subtract(bp.rhs).subtract(cp).add(BigInteger.ONE);
                maxPos = trailPos[pivotLit >>> 1];
            }
            BigInteger acc = BigInteger.ZERO;
            for (int i = 0; i < m && acc.compareTo(target) < 0; i++) {
                int l = lits[i];
                if (l != pivotLit && val[l] < 0 && level[l >>> 1] == 0) acc = acc.add(coeffs[i]);
            }
            for (int i = 0; i < m && acc.compareTo(target) < 0; i++) {
                int l = lits[i];
                if (l != pivotLit && val[l] < 0) {
                    int v = l >>> 1;
                    if (level[v] > 0 && trailPos[v] < maxPos && seen[v]) acc = acc.add(coeffs[i]);
                }
            }
            for (int i = 0; i < m && acc.compareTo(target) < 0; i++) {
                int l = lits[i];
                if (l != pivotLit && val[l] < 0) {
                    int v = l >>> 1;
                    if (level[v] > 0 && trailPos[v] < maxPos && !seen[v]) {
                        markConflictLit(l);
                        acc = acc.add(coeffs[i]);
                    }
                }
            }
        }
    }

    private int computeClauseLbd(int base, int len) {
        int tick = ++lbdTick;
        int lbd = 0;
        for (int i = 0; i < len; i++) {
            int lv = level[arena[base + i] >>> 1];
            if (lv > 0 && lbdStamp[lv] != tick) {
                lbdStamp[lv] = tick;
                lbd++;
            }
        }
        return lbd;
    }

    private int computeLearnedLbd() {
        int tick = ++lbdTick;
        int lbd = 0;
        for (int i = 0; i < learnedLen; i++) {
            int lv = level[learnedBuf[i] >>> 1];
            if (lv > 0 && lbdStamp[lv] != tick) {
                lbdStamp[lv] = tick;
                lbd++;
            }
        }
        return lbd;
    }

    /** Recursive clause minimization with level-bitmask pruning and poisoned cache. */
    private boolean litRedundant(int startVar, long abstractLevels) {
        int r = reason[startVar];
        if (r == 0) return false;
        int top = 0;
        dfsStack[top++] = startVar;
        int savedMinClear = minClearLen;

        while (top > 0) {
            int v = dfsStack[--top];
            int cause = reason[v];
            if (cause == 0) {
                rollbackPoison(savedMinClear);
                return false;
            }
            int tag = cause & REASON_TAG_MASK;
            if (tag == 0) {
                // Clause cref
                int clen = arena[cause] & CL_LEN_MASK;
                int base = cause + 2;
                int pivotLit = (v << 1) | (val[v << 1] > 0 ? 0 : 1);
                for (int i = 0; i < clen; i++) {
                    int l = arena[base + i];
                    if (l == pivotLit) continue;
                    int w = l >>> 1;
                    if (level[w] == 0 || seen[w] || minCache[w] == 1) continue;
                    if (minCache[w] == 2 || reason[w] == 0 || ((1L << (level[w] & 63)) & abstractLevels) == 0) {
                        rollbackPoison(savedMinClear);
                        return false;
                    }
                    minCache[w] = 1;
                    minClear[minClearLen++] = w;
                    if (top == dfsStack.length) dfsStack = Arrays.copyOf(dfsStack, dfsStack.length * 2);
                    dfsStack[top++] = w;
                }
            } else if (tag == REASON_BIN_FLAG) {
                int w = (cause & REASON_VAL_MASK) >>> 1;
                if (level[w] == 0 || seen[w] || minCache[w] == 1) continue;
                if (minCache[w] == 2 || reason[w] == 0 || ((1L << (level[w] & 63)) & abstractLevels) == 0) {
                    rollbackPoison(savedMinClear);
                    return false;
                }
                minCache[w] = 1;
                minClear[minClearLen++] = w;
                if (top == dfsStack.length) dfsStack = Arrays.copyOf(dfsStack, dfsStack.length * 2);
                dfsStack[top++] = w;
            } else if (tag == REASON_XOR_FLAG) {
                int[] cl = xorEngine.getReasonClause(cause & REASON_VAL_MASK);
                int pivotLit = (v << 1) | (val[v << 1] > 0 ? 0 : 1);
                for (int l : cl) {
                    if (l == pivotLit) continue;
                    int w = l >>> 1;
                    if (level[w] == 0 || seen[w] || minCache[w] == 1) continue;
                    if (minCache[w] == 2 || reason[w] == 0 || ((1L << (level[w] & 63)) & abstractLevels) == 0) {
                        rollbackPoison(savedMinClear);
                        return false;
                    }
                    minCache[w] = 1;
                    minClear[minClearLen++] = w;
                    if (top == dfsStack.length) dfsStack = Arrays.copyOf(dfsStack, dfsStack.length * 2);
                    dfsStack[top++] = w;
                }
            } else {
                // For Card / PB reasons during minimization, conservatively stop (fast & safe!)
                rollbackPoison(savedMinClear);
                return false;
            }
        }
        return true;
    }

    private void rollbackPoison(int savedMinClear) {
        for (int i = savedMinClear; i < minClearLen; i++) {
            minCache[minClear[i]] = 2; // mark poisoned so we never re-traverse!
        }
    }

    private void analyze(int conflictCause) {
        analyzePending = 0;
        learnedLen = 1; // slot 0 reserved for asserting 1-UIP literal
        seenClearLen = 0;
        bumpLen = 0;

        int pivotLit = 0;
        int scan = trailEnd;
        int cause = conflictCause;

        do {
            expandReason(cause, pivotLit);
            // Walk trail backwards to find next seen literal at current level
            do {
                pivotLit = trail[--scan];
            } while (!seen[pivotLit >>> 1]);
            int pv = pivotLit >>> 1;
            seen[pv] = false;
            cause = reason[pv];
            analyzePending--;
        } while (analyzePending > 0);

        int uipLit = pivotLit ^ 1;
        learnedBuf[0] = uipLit;

        // Build abstract level bitmask for fast recursive minimization
        long abstractLevels = 0L;
        for (int i = 1; i < learnedLen; i++) {
            abstractLevels |= (1L << (level[learnedBuf[i] >>> 1] & 63));
        }

        // Recursive minimization
        int beforeLen = learnedLen;
        minClearLen = 0;
        int out = 1;
        for (int i = 1; i < learnedLen; i++) {
            int l = learnedBuf[i];
            int v = l >>> 1;
            if (!litRedundant(v, abstractLevels)) {
                learnedBuf[out++] = l;
            }
        }
        learnedLen = out;
        for (int i = 0; i < minClearLen; i++) minCache[minClear[i]] = 0;

        int lbd = computeLearnedLbd();

        // Binary-clause minimization (Glucose / Kissat): if short & low LBD, remove literals implied by ~uipLit
        if (learnedLen > 2 && learnedLen <= 30 && lbd <= 6) {
            int p = uipLit ^ 1; // true literal ~uipLit
            int blen = binLen[p];
            if (blen > 0) {
                // Mark binary consequents of ~uipLit via minCache (using 1 = implied-false in learned clause)
                // If (uipLit | q) exists, i.e., (~uipLit -> q), then ~q in learned clause can be removed?
                // Wait: check polarity carefully!
                // Clause (~uipLit -> q) IS (uipLit | q).
                // Wait: if we have (uipLit | x | y) AND (~uipLit -> ~x) i.e. (uipLit | ~x),
                // resolving (uipLit | x | y) with (uipLit | ~x) gives (uipLit | y)!!
                // So if q = x ^ 1 is in binWatches[uipLit ^ 1] (meaning (uipLit | q) exists),
                // then q ^ 1 (= x) in learned clause is REDUNDANT!!
                int[] bw = binWatches[p];
                int removed = 0;
                for (int i = 0; i < blen; i++) {
                    int target = bw[i] ^ 1; // literal to remove if present in learned[1..]
                    int tv = target >>> 1;
                    if (seen[tv]) {
                        // Use 2-bit polarity mask (1=pos, 2=neg, 3=both) and push tv onto minClear at most once
                        // so duplicate binary clauses in binWatches[p] can never overflow minClear!
                        if (minCache[tv] == 0) {
                            minClear[removed++] = tv;
                        }
                        minCache[tv] |= (byte) (1 << (target & 1));
                    }
                }
                if (removed > 0) {
                    int w = 1;
                    for (int i = 1; i < learnedLen; i++) {
                        int l = learnedBuf[i];
                        int v = l >>> 1;
                        if ((minCache[v] & (1 << (l & 1))) != 0) {
                            continue; // eliminated by binary resolution with (uipLit | ~l)!
                        }
                        learnedBuf[w++] = l;
                    }
                    if (w < learnedLen) {
                        learnedLen = w;
                        lbd = computeLearnedLbd();
                    }
                    for (int i = 0; i < removed; i++) minCache[minClear[i]] = 0;
                }
            }
        }

        statReducedLiterals += (beforeLen - learnedLen);
        statLearnedLiterals += learnedLen;
        statLearnedClauses++;

        // Clear seen marks
        for (int i = 0; i < seenClearLen; i++) seen[seenClear[i]] = false;

        // Find backjump level & place highest lower-level literal into learnedBuf[1]
        int jumpLevel = 0;
        if (learnedLen > 1) {
            int maxIdx = 1;
            jumpLevel = level[learnedBuf[1] >>> 1];
            for (int i = 2; i < learnedLen; i++) {
                int lv = level[learnedBuf[i] >>> 1];
                if (lv > jumpLevel) {
                    jumpLevel = lv;
                    maxIdx = i;
                }
            }
            if (maxIdx != 1) {
                int tmp = learnedBuf[1];
                learnedBuf[1] = learnedBuf[maxIdx];
                learnedBuf[maxIdx] = tmp;
            }
        }

        // Update variable priorities (EVSIDS + Glucose glue-reason extra bump + VMTF)
        for (int i = 0; i < bumpLen; i++) {
            int v = bumpBuf[i];
            bumpActivity(v);
        }
        // Glucose extra bump for learned literals propagated by high-quality (low-LBD) clauses
        for (int i = 1; i < learnedLen; i++) {
            int v = learnedBuf[i] >>> 1;
            int r = reason[v];
            if (r > 0 && (arena[r] & CL_LEARNED_BIT) != 0) {
                int rlbd = arena[r + 1] & CL_LBD_MASK;
                if (rlbd < lbd) bumpActivity(v);
            }
        }
        if (useVmtfInFocused) {
            for (int i = bumpLen - 1; i >= 0; i--) vmtfBump(bumpBuf[i]);
            vmtfBump(uipLit >>> 1);
        }
        // Adaptive VSIDS decay: ramp toward varDecayMax
        if (varDecay < varDecayMax && (statConflicts & 1023) == 0) {
            varDecay = Math.min(varDecayMax, varDecay + 0.01);
        }
        varInc /= varDecay;

        // Proper Kissat warmup EMAs: alpha = max(targetAlpha, 1.0 / emaCount)
        emaCount++;
        double invN = 1.0 / emaCount;
        double aFast = Math.max(FAST_LBD_ALPHA, invN);
        double aSlow = Math.max(SLOW_LBD_ALPHA, invN);
        double aTrail = Math.max(SLOW_TRAIL_ALPHA, invN);
        fastLbdEma += aFast * (lbd - fastLbdEma);
        slowLbdEma += aSlow * (lbd - slowLbdEma);
        slowTrailEma += aTrail * (trailEnd - slowTrailEma);

        // Backjump & assert asserting literal uipLit!
        backtrack(jumpLevel);

        if (recordProof) {
            proofClauses.add(Arrays.copyOf(learnedBuf, learnedLen));
        }

        if (learnedLen == 1) {
            assign(uipLit, 0);
            if (sharedPool != null) sharedPool.publishUnit(uipLit);
        } else if (learnedLen == 2) {
            int a = learnedBuf[0], b = learnedBuf[1];
            addBinWatch(a ^ 1, b);
            addBinWatch(b ^ 1, a);
            statBinaryClauses++;
            statLearnedBinaryClauses++;
            assign(a, REASON_BIN_FLAG | (b ^ 1));
            if (sharedPool != null) sharedPool.publishBinary(a, b, portfolioWorkerId);
        } else {
            int cref = allocClause(learnedBuf, learnedLen, true, lbd);
            assign(uipLit, cref);
            int maxShareLen = hasOriginalPB ? 10 : 5;
            if (sharedPool != null && learnedLen <= maxShareLen && lbd <= 2) {
                sharedPool.publishClause(learnedBuf, learnedLen, portfolioWorkerId);
            }
        }
    }

    /** Extract minimized UNSAT core over assumption literals when failing on assumption failLit. */
    private void analyzeFinal(int failLit) {
        seenClearLen = 0;
        int coreLen = 0;
        if (learnedBuf.length < 16) learnedBuf = new int[64];
        learnedBuf[coreLen++] = failLit;
        int v0 = failLit >>> 1;
        if (level[v0] == 0) {
            // failLit is directly contradicted at level 0 -> singleton core {failLit}!
            unsatCore = new int[]{failLit};
            return;
        }
        seen[v0] = true;
        seenClear[seenClearLen++] = v0;

        for (int i = trailEnd - 1; i >= levelStart[1]; i--) {
            int p = trail[i];
            int v = p >>> 1;
            if (!seen[v]) continue;
            int r = reason[v];
            if (r == 0) {
                // Assumption decision literal!
                if (coreLen == learnedBuf.length) {
                    learnedBuf = Arrays.copyOf(learnedBuf, learnedBuf.length * 2);
                }
                learnedBuf[coreLen++] = p;
            } else {
                // Expand antecedents of p into seen[]
                markReasonVarsForFinal(r, p);
            }
        }
        for (int i = 0; i < seenClearLen; i++) seen[seenClear[i]] = false;
        unsatCore = Arrays.copyOf(learnedBuf, coreLen);
    }

    private void markFinalVar(int v) {
        if (!seen[v] && level[v] > 0) {
            seen[v] = true;
            seenClear[seenClearLen++] = v;
        }
    }

    private void markReasonVarsForFinal(int cause, int pivotLit) {
        int tag = cause & REASON_TAG_MASK;
        if (tag == 0) {
            int clen = arena[cause] & CL_LEN_MASK;
            int base = cause + 2;
            for (int i = 0; i < clen; i++) {
                int l = arena[base + i];
                if (l != pivotLit) markFinalVar(l >>> 1);
            }
        } else if (tag == REASON_BIN_FLAG) {
            markFinalVar((cause & REASON_VAL_MASK) >>> 1);
        } else if (tag == REASON_XOR_FLAG) {
            int[] cl = xorEngine.getReasonClause(cause & REASON_VAL_MASK);
            for (int l : cl) {
                if (l != pivotLit) markFinalVar(l >>> 1);
            }
        } else if (tag == REASON_CARD_FLAG) {
            CardConstr card = cards.get(cause & REASON_VAL_MASK);
            int maxPos = trailPos[pivotLit >>> 1];
            int need = card.lits.length - card.d;
            for (int l : card.lits) {
                if (need <= 0) break;
                if (l != pivotLit && val[l] < 0) {
                    int w = l >>> 1;
                    if (level[w] == 0) need--;
                    else if (trailPos[w] < maxPos) { markFinalVar(w); need--; }
                }
            }
        } else if (tag == REASON_PB_FLAG) {
            PBConstr pb = pbs.get(cause & REASON_VAL_MASK);
            int maxPos = trailPos[pivotLit >>> 1];
            long cp = 0;
            for (int i = 0; i < pb.lits.length; i++) if (pb.lits[i] == pivotLit) { cp = pb.coeffs[i]; break; }
            long target = pb.weightSum - pb.rhs - cp + 1;
            long acc = 0;
            for (int i = 0; i < pb.lits.length && acc < target; i++) {
                int l = pb.lits[i];
                if (l != pivotLit && val[l] < 0) {
                    int w = l >>> 1;
                    if (level[w] == 0) acc += pb.coeffs[i];
                    else if (trailPos[w] < maxPos) { markFinalVar(w); acc += pb.coeffs[i]; }
                }
            }
        } else if (tag == REASON_BIGPB_FLAG) {
            BigPBConstr bp = bigPbs.get(cause & REASON_VAL_MASK);
            int maxPos = trailPos[pivotLit >>> 1];
            BigInteger cp = BigInteger.ZERO;
            for (int i = 0; i < bp.lits.length; i++) if (bp.lits[i] == pivotLit) { cp = bp.coeffs[i]; break; }
            BigInteger target = bp.weightSum.subtract(bp.rhs).subtract(cp).add(BigInteger.ONE);
            BigInteger acc = BigInteger.ZERO;
            for (int i = 0; i < bp.lits.length && acc.compareTo(target) < 0; i++) {
                int l = bp.lits[i];
                if (l != pivotLit && val[l] < 0) {
                    int w = l >>> 1;
                    if (level[w] == 0) acc = acc.add(bp.coeffs[i]);
                    else if (trailPos[w] < maxPos) { markFinalVar(w); acc = acc.add(bp.coeffs[i]); }
                }
            }
        }
    }

    // -----------------------------------------------------------------------
    // 3-Tier Learned Clause Database Reduction & Arena Compaction (at depth 0)
    // -----------------------------------------------------------------------

    private void reduceDB() {
        statReducedDB++;
        reductions++;

        // Collect local (tier 2) clauses and demote unused mid (tier 1) clauses
        int[] locals = new int[Math.max(16, localLearnedCount + 16)];
        int locN = 0;

        for (int i = 0; i < clauseCount; i++) {
            int cref = clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0 || (hdr0 & CL_LEARNED_BIT) == 0) continue;
            int tier = (hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT;
            if (tier == 0) continue; // Core / glue clauses NEVER deleted!
            // When reducing in-place at depth > 0, never delete a clause currently serving as a reason!
            if (depth > 0) {
                int l0 = arena[cref + 2];
                int l1 = arena[cref + 3];
                if ((val[l0] > 0 && reason[l0 >>> 1] == cref) || (val[l1] > 0 && reason[l1 >>> 1] == cref)) {
                    continue;
                }
            }
            int hdr1 = arena[cref + 1];
            int used = (hdr1 & CL_USED_MASK) >>> CL_USED_SHIFT;
            if (tier == 1) {
                if (used > 0) {
                    // Survives; decay usage
                    arena[cref + 1] = (hdr1 & ~CL_USED_MASK) | ((used - 1) << CL_USED_SHIFT);
                } else {
                    // Unused across reduction cycle -> demote to local tier
                    arena[cref] = (hdr0 & ~CL_TIER_MASK) | (2 << CL_TIER_SHIFT);
                    localLearnedCount++;
                    if (locN == locals.length) locals = Arrays.copyOf(locals, locals.length * 2);
                    locals[locN++] = cref;
                }
            } else {
                // Tier 2 (local)
                if (used > 0) {
                    // Recently used local clause gets one reprieve!
                    arena[cref + 1] = (hdr1 & ~CL_USED_MASK) | ((used - 1) << CL_USED_SHIFT);
                } else {
                    if (locN == locals.length) locals = Arrays.copyOf(locals, locals.length * 2);
                    locals[locN++] = cref;
                }
            }
        }

        // Delete worst 50% of candidate local clauses (balanced for both structured & high-LBD random!)
        if (locN > 1) {
            long[] keys = new long[locN];
            for (int i = 0; i < locN; i++) {
                int cref = locals[i];
                long lbd = arena[cref + 1] & CL_LBD_MASK;
                long len = Math.min(arena[cref] & CL_LEN_MASK, 0xFFFFF);
                keys[i] = (lbd << 52) | (len << 32) | (cref & 0xFFFFFFFFL);
            }
            Arrays.sort(keys); // ascending: best first, worst last!
            int toDelete = locN / 2;
            for (int i = locN - toDelete; i < locN; i++) {
                int cref = (int) keys[i];
                int clen = arena[cref] & CL_LEN_MASK;
                arena[cref] |= CL_DEL_BIT;
                arenaDead += clen + 2;
                learnedCount--;
                localLearnedCount--;
            }
        }

        // Compact arena whenever dead space exceeds 20% of used arena (at depth 0 only!)
        if (depth == 0 && arenaDead * 5 > arenaUsed) {
            compactArena();
        }
        if (depth == 0 && learnedPbCount > 0) {
            reduceLearnedPBs();
        }
        nextReduce = statConflicts + 600 + (long) (300.0 * Math.sqrt(reductions));
    }

    /** Compact clause arena at depth 0 (safe: all reasons at depth 0 are 0). */
    void compactArena() {
        // Clear all clause watch lists (will be rebuilt cleanly!)
        int maxLit = 2 * numVars + 1;
        for (int l = 2; l <= maxLit; l++) watchLen[l] = 0;

        int newUsed = 2;
        int newClauseCount = 0;
        for (int i = 0; i < clauseCount; i++) {
            int oldRef = clauseRefs[i];
            int hdr0 = arena[oldRef];
            if (hdr0 < 0) continue; // deleted
            int clen = hdr0 & CL_LEN_MASK;
            int hdr1 = arena[oldRef + 1];
            int base = oldRef + 2;

            // Simplify against level-0 units while compacting!
            boolean sat = false;
            int kept = 0;
            for (int k = 0; k < clen; k++) {
                int lit = arena[base + k];
                byte vl = val[lit];
                if (vl > 0) { sat = true; break; }
                if (vl == 0) {
                    if (kept >= scratchLits.length) scratchLits = Arrays.copyOf(scratchLits, scratchLits.length * 2);
                    scratchLits[kept++] = lit;
                }
            }
            if (sat) {
                if ((hdr0 & CL_LEARNED_BIT) != 0) {
                    learnedCount--;
                    if (((hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT) == 2) localLearnedCount--;
                } else {
                    irredundantClauseCount--;
                }
                continue;
            }
            if (kept == 0) {
                inconsistent = true;
                continue;
            }
            if (kept == 1) {
                if ((hdr0 & CL_LEARNED_BIT) != 0) {
                    learnedCount--;
                    if (((hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT) == 2) localLearnedCount--;
                } else {
                    irredundantClauseCount--;
                }
                if (val[scratchLits[0]] == 0) assign(scratchLits[0], 0);
                else if (val[scratchLits[0]] < 0) inconsistent = true;
                continue;
            }
            if (kept == 2) {
                if ((hdr0 & CL_LEARNED_BIT) != 0) {
                    learnedCount--;
                    if (((hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT) == 2) localLearnedCount--;
                } else {
                    irredundantClauseCount--;
                }
                addBinWatch(scratchLits[0] ^ 1, scratchLits[1]);
                addBinWatch(scratchLits[1] ^ 1, scratchLits[0]);
                statBinaryClauses++;
                continue;
            }

            // Write compacted clause back into arena at newUsed (newUsed <= oldRef always!)
            int newRef = newUsed;
            arena[newRef] = (hdr0 & ~CL_LEN_MASK) | kept;
            arena[newRef + 1] = hdr1;
            System.arraycopy(scratchLits, 0, arena, newRef + 2, kept);
            newUsed += kept + 2;
            clauseRefs[newClauseCount++] = newRef;
            addClauseWatch(scratchLits[0] ^ 1, scratchLits[1], newRef);
            addClauseWatch(scratchLits[1] ^ 1, scratchLits[0], newRef);
        }
        arenaUsed = newUsed;
        arenaDead = 0;
        clauseCount = newClauseCount;
        compactBinWatches();
    }

    /**
     * Prune level-0 satisfied/assigned entries and duplicates from binWatches at depth 0.
     * Always 100% sound (level-0 units are permanent logical consequences of the formula).
     */
    void compactBinWatches() {
        if (depth != 0 || inconsistent) return;
        int maxLit = 2 * numVars + 1;
        if (binCompactStamp.length <= maxLit) {
            binCompactStamp = new int[maxLit + 2];
        }
        int totalEdges = 0;
        for (int p = 2; p <= maxLit; p++) {
            int len = binLen[p];
            if (len == 0) continue;
            int[] bw = binWatches[p];
            byte vp = val[p];
            if (vp < 0) {
                // (~p | q) is already satisfied at level 0 because ~p is true!
                binLen[p] = 0;
                continue;
            }
            if (vp > 0) {
                // p is true at level 0 -> every q in binWatches[p] is already forced true!
                for (int i = 0; i < len; i++) {
                    int q = bw[i];
                    if (val[q] < 0) { inconsistent = true; return; }
                    if (val[q] == 0) assign(q, 0);
                }
                binLen[p] = 0;
                continue;
            }
            int tick = ++binCompactTick;
            int out = 0;
            boolean pForcedFalse = false;
            for (int i = 0; i < len; i++) {
                int q = bw[i];
                byte vq = val[q];
                if (vq > 0) continue; // (~p | true) satisfied at level 0
                if (vq < 0) {
                    // (~p | false) => ~p is a level-0 unit!
                    pForcedFalse = true;
                    break;
                }
                if (binCompactStamp[q] != tick) {
                    binCompactStamp[q] = tick;
                    bw[out++] = q;
                }
            }
            if (pForcedFalse) {
                binLen[p] = 0;
                int np = p ^ 1;
                if (val[np] < 0) { inconsistent = true; return; }
                if (val[np] == 0) assign(np, 0);
            } else {
                binLen[p] = out;
                totalEdges += out;
            }
        }
        statBinaryClauses = totalEdges / 2;
    }

    private int[] binCompactStamp = new int[0];
    private int binCompactTick = 0;

    // -----------------------------------------------------------------------
    // Phase Selection & Rephasing
    // -----------------------------------------------------------------------

    private int chooseLiteral(int v) {
        switch (phaseMode) {
            case PHASE_POSITIVE:
                return v << 1;
            case PHASE_NEGATIVE:
                return (v << 1) | 1;
            case PHASE_RANDOM:
                return (v << 1) | (rng.nextBoolean() ? 1 : 0);
            case PHASE_SAVED:
                return (v << 1) | savedPhase[v];
            default: // PHASE_AUTO
                byte sign = stableMode ? targetPhase[v] : savedPhase[v];
                return (v << 1) | sign;
        }
    }

    private void rephase() {
        rephaseCount++;
        int kind = rephaseCount % 6;
        switch (kind) {
            case 0: // Original (negative)
                for (int v = 1; v <= numVars; v++) savedPhase[v] = 1;
                break;
            case 1: // Best phase seen
                System.arraycopy(bestPhase, 1, savedPhase, 1, numVars);
                break;
            case 2: // Inverted saved
                for (int v = 1; v <= numVars; v++) savedPhase[v] ^= 1;
                break;
            case 3: // Best phase again
                System.arraycopy(bestPhase, 1, savedPhase, 1, numVars);
                break;
            case 4: // Positive
                for (int v = 1; v <= numVars; v++) savedPhase[v] = 0;
                break;
            default: // Best phase
                System.arraycopy(bestPhase, 1, savedPhase, 1, numVars);
                break;
        }
        targetTrailLen = 0;
        nextRephase = statConflicts + 1000L * (1 + rephaseCount);
    }

    // -----------------------------------------------------------------------
    // Restart & Trail Reuse
    // -----------------------------------------------------------------------

    private boolean shouldRestart() {
        if (stableMode) {
            return statConflicts >= nextStableRestart;
        }
        // Kissat / Glucose rapid EMA restart with trail-surge blocking (after 10k conflicts)
        if (conflictsSinceRestart < 30) return false;
        if (statConflicts > 10000 && trailEnd > 1.4 * slowTrailEma) {
            conflictsSinceRestart = 0;
            return false;
        }
        return fastLbdEma > fastLbdMult * slowLbdEma;
    }

    private void advanceReluctant() {
        if ((reluctantU & -reluctantU) == reluctantV) {
            reluctantU++;
            reluctantV = 1;
        } else {
            reluctantV <<= 1;
        }
        nextStableRestart = statConflicts + stableRestartBase * reluctantV;
    }

    /** Partial trail reuse on restart (keep decision levels whose decision var outranks next var). */
    private void restart(int numAssumptions) {
        statStarts++;
        conflictsSinceRestart = 0;
        if (stableMode) advanceReluctant();

        // Check if we need DB reduction or rephasing -> must backtrack all the way to 0!
        if (statConflicts >= nextReduce || (enableRephase && phaseMode == PHASE_AUTO && statConflicts >= nextRephase)) {
            backtrack(0);
            if (statConflicts >= nextReduce) reduceDB();
            if (enableRephase && phaseMode == PHASE_AUTO && statConflicts >= nextRephase) rephase();
            return;
        }

        // Find highest reusable decision level above assumptions
        int minLevel = Math.min(depth, numAssumptions);
        if (depth <= minLevel) return;

        int nextVar = (stableMode || !useVmtfInFocused) ? peekEvsidsVar() : peekVmtfVar();
        if (nextVar == 0) {
            backtrack(minLevel);
            return;
        }

        int target = minLevel;
        if (stableMode || !useVmtfInFocused) {
            double nextAct = activity[nextVar];
            while (target < depth) {
                int start = levelStart[target + 1];
                if (start >= trailEnd) break;
                int decVar = trail[start] >>> 1;
                if (activity[decVar] < nextAct) break;
                target++;
            }
        } else {
            long nextSt = vmtfStamp[nextVar];
            while (target < depth) {
                int start = levelStart[target + 1];
                if (start >= trailEnd) break;
                int decVar = trail[start] >>> 1;
                if (vmtfStamp[decVar] < nextSt) break;
                target++;
            }
        }
        backtrack(target);
    }

    private int peekEvsidsVar() {
        while (heapSize > 0) {
            int v = heap[0];
            if (val[v << 1] == 0) return v;
            heapPop();
        }
        return 0;
    }

    private int peekVmtfVar() {
        int v = vmtfSearch;
        while (v != 0 && val[v << 1] != 0) v = vmtfPrev[v];
        vmtfSearch = v;
        return v;
    }

    private void maybeSwitchMode() {
        if (!enableModeSwitch || statConflicts < nextModeSwitch) return;
        stableMode = !stableMode;
        modePhase++;
        long span = 1000L * modePhase * modePhase;
        nextModeSwitch = statConflicts + Math.min(span, 200000L);
        if (stableMode) {
            reluctantU = 1;
            reluctantV = 1;
            nextStableRestart = statConflicts + stableRestartBase;
            targetTrailLen = 0;
        }
        conflictsSinceRestart = 0;
    }

    // -----------------------------------------------------------------------
    // Main CDCL Solve Loop
    // -----------------------------------------------------------------------

    public int solve(int[] assumptions, long timeoutNanos, long maxConflicts) {
        unsatCore = EMPTY_INT;
        timedOut = false;

        this.startConflicts = statConflicts;
        this.bitsliceAttempted = false;
        this.hasTimeLimit = timeoutNanos > 0;
        this.deadlineNanos = hasTimeLimit ? System.nanoTime() + timeoutNanos : 0;
        this.hasConflictLimit = maxConflicts > 0 && maxConflicts < Long.MAX_VALUE;
        this.conflictLimit = maxConflicts;

        if (inconsistent) {
            lastSolveWasSat = false;
            if (recordProof && proofClauses.isEmpty()) proofClauses.add(EMPTY_INT);
            return STATUS_UNSAT;
        }

        // Fast Path A: O(k) instant SAT reuse if previous complete model already satisfies all assumptions!
        if (lastSolveWasSat && lastSatNumVars == numVars && phaseMode != PHASE_RANDOM) {
            boolean allSat = true;
            for (int i = 0; i < assumptions.length; i++) {
                if (val[assumptions[i]] <= 0) { allSat = false; break; }
            }
            if (allSat) {
                return STATUS_SAT;
            }
        }

        // Fast Path B: Assumption-prefix trail reuse (keep matching assumption prefix on trail!)
        int reuse = 0;
        if (lastSolveWasSat && depth > 0 && assumptions.length > 0 && lastAssumptions.length > 0
                && phaseMode != PHASE_RANDOM) {
            int lim = Math.min(depth, Math.min(assumptions.length, lastAssumptions.length));
            while (reuse < lim && assumptions[reuse] == lastAssumptions[reuse]) {
                reuse++;
            }
        }
        if (depth > reuse) backtrack(reuse);
        lastSolveWasSat = false;
        lastAssumptions = (assumptions.length == 0) ? EMPTY_INT : Arrays.copyOf(assumptions, assumptions.length);

        // Propagate any pending level-0 units (including global units derived by XOR pivots)
        if (!xorEngine.flushDerivedGlobalUnits()) {
            inconsistent = true;
            return STATUS_UNSAT;
        }
        if (depth == 0 && propagate() != 0) {
            inconsistent = true;
            if (recordProof) proofClauses.add(EMPTY_INT);
            return STATUS_UNSAT;
        }

        // One-time safe preprocessing (skipped in pure-CNF RUP proof-recording mode!)
        if (!recordProof && (!preprocessed || xorEngine.explicitDirty)) {
            if (depth > 0) backtrack(0);
            boolean firstTime = !preprocessed;
            preprocessed = true;
            if (!xorEngine.extractAndEliminate()) {
                inconsistent = true;
                return STATUS_UNSAT;
            }
            if (isTimeExpired()) {
                backtrack(0);
                timedOut = true;
                return STATUS_TIMEOUT;
            }
            if (firstTime) {
                // Compact dead level-0 satisfied clauses & binary watches before BIG/BCP!
                if (statRootUnits > 0 && (clauseCount > 0 || statBinaryClauses > 0)) {
                    compactArena();
                    if (inconsistent || propagate() != 0) {
                        inconsistent = true;
                        return STATUS_UNSAT;
                    }
                }
                if (!preprocessor.bigSimplify()) {
                    inconsistent = true;
                    return STATUS_UNSAT;
                }
                if (isTimeExpired()) {
                    backtrack(0);
                    timedOut = true;
                    return STATUS_TIMEOUT;
                }
                // Mine implicit AMO cliques from dense binary CNF for Cutting Planes (zero BCP overhead!)
                if (statBinaryClauses >= 24 && numVars <= 5_000 && clauseCount <= 20_000) {
                    java.util.ArrayList<int[]> cliques = preprocessor.mineBinaryAmoCliques(512);
                    if (!cliques.isEmpty()) {
                        cuttingPlanes.registerMinedAmos(cliques);
                    }
                }
                if (isTimeExpired()) {
                    backtrack(0);
                    timedOut = true;
                    return STATUS_TIMEOUT;
                }
            }
            if (propagate() != 0) {
                inconsistent = true;
                return STATUS_UNSAT;
            }
        }

        return solveCoreLoop(assumptions);
    }

    private int solveCoreLoop(int[] assumptions) {
        // Ensure levelStart has capacity for assumptions + vars
        int needDepth = numVars + assumptions.length + 4;
        if (levelStart.length < needDepth) {
            levelStart = Arrays.copyOf(levelStart, needDepth);
        }
        if (lbdStamp.length < needDepth) {
            lbdStamp = Arrays.copyOf(lbdStamp, needDepth);
        }

        statStarts++;
        int nAssump = assumptions.length;

        for (;;) {
            int conflict = propagate();
            if (conflict != 0) {
                statConflicts++;
                conflictsSinceRestart++;

                if (depth == 0) {
                    inconsistent = true;
                    unsatCore = EMPTY_INT;
                    if (recordProof) proofClauses.add(EMPTY_INT);
                    return STATUS_UNSAT;
                }

                // Update target / best phases on deep conflict-free trail
                if (phaseMode == PHASE_AUTO) {
                    if (trailEnd > targetTrailLen) {
                        targetTrailLen = trailEnd;
                        for (int i = 0; i < trailEnd; i++) {
                            int l = trail[i];
                            targetPhase[l >>> 1] = (byte) (l & 1);
                        }
                    }
                    if (trailEnd > bestTrailLen) {
                        bestTrailLen = trailEnd;
                        for (int i = 0; i < trailEnd; i++) {
                            int l = trail[i];
                            bestPhase[l >>> 1] = (byte) (l & 1);
                        }
                    }
                }

                // Check budgets & portfolio cancellation
                if (externalCancel != null && (statConflicts & 63) == 0 && externalCancel.get()) {
                    backtrack(0);
                    timedOut = true;
                    return STATUS_TIMEOUT;
                }
                if (hasConflictLimit && (statConflicts - startConflicts) >= conflictLimit) {
                    backtrack(0);
                    timedOut = true;
                    return STATUS_TIMEOUT;
                }
                if (hasTimeLimit && (statConflicts & 127) == 0 && (System.nanoTime() - deadlineNanos) >= 0L) {
                    backtrack(0);
                    timedOut = true;
                    return STATUS_TIMEOUT;
                }

                // Use RoundingSat Cutting Planes when conflict involves PB, Card, or AMO!
                if (!recordProof && conflictInvolvesPbCardAmo(conflict)) {
                    if (!cuttingPlanes.analyze(conflict)) {
                        analyze(conflict);
                    } else if (inconsistent) {
                        return STATUS_UNSAT;
                    }
                } else {
                    analyze(conflict);
                }
                maybeSwitchMode();
                continue;
            }

            // No conflict -> check periodic DB reduction, vivification, clause sharing & rephasing
            boolean needPurgePb = (!hasOriginalPB && cuttingPlanes.minedAmoCutsDisabled && learnedPbCount > 0);
            boolean needRephase = (enableRephase && phaseMode == PHASE_AUTO && statConflicts >= nextRephase);
            boolean needVivify = (!recordProof && preprocessor.shouldVivify());
            boolean needReduce = statConflicts >= nextReduce;
            // Only force backtrack(0) for brand-new global UNITS; import short glue clauses opportunistically when at depth 0!
            boolean needUnitImport = (sharedPool != null && sharedPool.getUnitCount() > sharedUnitCursor);
            boolean hasSharedClauses = (sharedPool != null && sharedPool.getClauseSeq() > sharedClauseCursor);
            if (needReduce || needPurgePb || needVivify || needRephase || needUnitImport
                    || (depth == 0 && hasSharedClauses)) {
                backtrack(0);
                if ((needUnitImport || hasSharedClauses) && !importSharedClauses()) return STATUS_UNSAT;
                if (needReduce) reduceDB();
                else if (needPurgePb) reduceLearnedPBs();
                if (!inconsistent && needVivify) {
                    if (!preprocessor.vivify()) return STATUS_UNSAT;
                    if (isTimeExpired()) {
                        backtrack(0);
                        timedOut = true;
                        return STATUS_TIMEOUT;
                    }
                    if (preprocessor.lastVivifyAddedBinaries && !preprocessor.bigSimplify()) return STATUS_UNSAT;
                }
                if (needRephase) rephase();
                if (inconsistent) {
                    lastSolveWasSat = false;
                    if (recordProof && proofClauses.isEmpty()) proofClauses.add(EMPTY_INT);
                    return STATUS_UNSAT;
                }
                if (propagate() != 0) {
                    inconsistent = true;
                    if (recordProof) proofClauses.add(EMPTY_INT);
                    return STATUS_UNSAT;
                }
                continue;
            }

            // Check restart
            if (depth > nAssump && shouldRestart()) {
                restart(nAssump);
                if (inconsistent) {
                    lastSolveWasSat = false;
                    if (recordProof && proofClauses.isEmpty()) proofClauses.add(EMPTY_INT);
                    return STATUS_UNSAT;
                }
                if (propagate() != 0) {
                    inconsistent = true;
                    return STATUS_UNSAT;
                }
                continue;
            }

            // Periodic time & portfolio cancel check even during long conflict-free runs
            if ((statDecisions & 1023) == 0 && isTimeExpired()) {
                backtrack(0);
                timedOut = true;
                return STATUS_TIMEOUT;
            }

            // Check if compact combinational circuit -> 64-wide Java long bitsliced evaluator!
            if (BitsliceCircuitSolver.shouldEngage(this, nAssump)) {
                bitsliceAttempted = true;
                BitsliceCircuitSolver bs = new BitsliceCircuitSolver(this);
                int bsStatus = bs.solveFromEngine(assumptions, threads);
                if (bsStatus != BitsliceCircuitSolver.STATUS_FALLBACK) {
                    if (bsStatus == STATUS_TIMEOUT) {
                        backtrack(0);
                        timedOut = true;
                    } else if (bsStatus == STATUS_SAT) {
                        lastSolveWasSat = true;
                        satEpoch++;
                        lastSatNumVars = numVars;
                        lastAssumptions = EMPTY_INT;
                    }
                    return bsStatus;
                }
            }

            // Delayed multicore launch: Lookahead parallelizes at 250 conflicts; CDCL portfolio at 500 conflicts!
            if (!inPortfolioWorker && threads > 1 && !recordProof && !hasConflictLimit
                    && (statConflicts - startConflicts) >= 250) {
                // Check LookaheadSolver FIRST (uses zero-copy parallel cube-and-conquer!)
                if (LookaheadSolver.shouldEngage(this, nAssump)) {
                    lookaheadAttempted = true;
                    LookaheadSolver la = new LookaheadSolver(this);
                    int laStatus = la.solveFromEngine(threads);
                    if (laStatus != LookaheadSolver.STATUS_FALLBACK) {
                        if (laStatus == STATUS_TIMEOUT) {
                            backtrack(0);
                            timedOut = true;
                        } else if (laStatus == STATUS_SAT) {
                            lastSolveWasSat = true;
                            satEpoch++;
                            lastSatNumVars = numVars;
                        }
                        return laStatus;
                    }
                }
                if (!xorEngine.active && (statConflicts - startConflicts) >= 500) {
                    backtrack(0);
                    if (propagate() != 0) {
                        inconsistent = true;
                        return STATUS_UNSAT;
                    }
                    // Cap CDCL portfolio workers at 6 (memory/GC sweet spot); Lookahead uses full `threads`!
                    return ParallelPortfolio.runPortfolio(this, assumptions, deadlineNanos, hasTimeLimit, Math.min(threads, 6));
                }
            }

            // Place next assumption if any remain
            if (depth < nAssump) {
                int a = assumptions[depth];
                byte va = val[a];
                if (va > 0) {
                    levelStart[++depth] = trailEnd;
                    xorEngine.onPushDecision(depth);
                    continue;
                }
                if (va < 0) {
                    analyzeFinal(a);
                    backtrack(0);
                    return STATUS_UNSAT;
                }
                levelStart[++depth] = trailEnd;
                xorEngine.onPushDecision(depth);
                assign(a, 0);
                continue;
            }

            // Check if compact high-LBD pure-CNF core -> hand off to dedicated L1-hot LookaheadSolver!
            if (!recordProof && !inPortfolioWorker && LookaheadSolver.shouldEngage(this, nAssump)) {
                lookaheadAttempted = true;
                LookaheadSolver la = new LookaheadSolver(this);
                int laStatus = la.solveFromEngine(threads);
                if (laStatus == LookaheadSolver.STATUS_FALLBACK) {
                    // Resume CDCL seamlessly from depth 0!
                    continue;
                }
                if (laStatus == STATUS_TIMEOUT) {
                    backtrack(0);
                    timedOut = true;
                } else if (laStatus == STATUS_SAT) {
                    lastSolveWasSat = true;
                    satEpoch++;
                    lastSatNumVars = numVars;
                }
                return laStatus;
            }

            // Pick next unassigned decision variable
            int v = (stableMode || !useVmtfInFocused) ? pickEvsidsVar() : pickVmtfVar();
            if (v == 0) {
                // Verify all variables assigned (in case heap/vmtf missed any)
                for (int u = 1; u <= numVars; u++) {
                    if (val[u << 1] == 0) { v = u; break; }
                }
                if (v == 0) {
                    lastSolveWasSat = true;
                    satEpoch++;
                    lastSatNumVars = numVars;
                    return STATUS_SAT;
                }
            }
            int decLit = chooseLiteral(v);
            levelStart[++depth] = trailEnd;
            xorEngine.onPushDecision(depth);
            statDecisions++;
            assign(decLit, 0);
        }
    }

    /** Fast adaptive check: should this conflict use RoundingSat Cutting Planes? */
    private boolean conflictInvolvesPbCardAmo(int cause) {
        final boolean useMined = cuttingPlanes.hasMinedAmos && !cuttingPlanes.minedAmoCutsDisabled;
        final boolean anyAmo = (hasAMO && !cuttingPlanes.minedAmoCutsDisabled) || useMined;
        if (!hasPB && !hasCard && !anyAmo) return false;
        int tag = cause & REASON_TAG_MASK;
        if (tag == REASON_PB_FLAG) {
            // If throttled on noisy PB problems, only run cutting planes on every 4th PB conflict
            return !cuttingPlanes.pbClauseCutsThrottled || (statConflicts & 3) == 0;
        }
        if (tag == REASON_CARD_FLAG) {
            return !cuttingPlanes.pbClauseCutsThrottled || (statConflicts & 3) == 0;
        }
        if (cuttingPlanes.pbClauseCutsThrottled) return false;
        if (cause == CONFLICT_BIN) {
            return anyAmo && cuttingPlanes.hasSharedAmo(binConfA ^ 1, binConfB ^ 1);
        }
        if (tag == 0) {
            int len = arena[cause] & CL_LEN_MASK;
            int base = cause + 2;
            for (int i = 0; i < len; i++) {
                int l = arena[base + i];
                int v = l >>> 1;
                if (level[v] != depth) continue;
                int r = reason[v];
                int rtag = r & REASON_TAG_MASK;
                if (rtag == REASON_PB_FLAG || rtag == REASON_CARD_FLAG) return true;
                if (rtag == REASON_BIN_FLAG && anyAmo) {
                    int trig = r & REASON_VAL_MASK;
                    if (cuttingPlanes.hasSharedAmo(trig, l)) return true;
                }
            }
        }
        return false;
    }

    public boolean isTrue(int v) {
        return val[v << 1] > 0;
    }

    /** Diagnostic check: verify XorEngine two-watch invariant for all active rows. */
    public boolean checkXorWatchInvariant() {
        return xorEngine.checkWatchInvariant();
    }

    /**
     * Independent self-verification of the current model in val[] against every active
     * clause, binary watch, AMO, Cardinality, PB, BigPB, and explicit XOR constraint.
     */
    public boolean verifyModel() {
        if (inconsistent) return false;
        for (int v = 1; v <= numVars; v++) {
            if (val[v << 1] == 0) return false;
        }
        // 1. Binary clauses: (~p | q) for every q in binWatches[p]
        int maxLit = 2 * numVars + 1;
        for (int p = 2; p <= maxLit; p++) {
            if (val[p] <= 0) continue; // ~p is true -> satisfied
            int blen = binLen[p];
            if (blen > 0) {
                int[] bw = binWatches[p];
                for (int i = 0; i < blen; i++) {
                    if (val[bw[i]] <= 0) return false;
                }
            }
        }
        // 2. Arena clauses (irredundant & live learned)
        for (int i = 0; i < clauseCount; i++) {
            int cref = clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 < 0) continue;
            int clen = hdr0 & CL_LEN_MASK;
            int base = cref + 2;
            boolean sat = false;
            for (int k = 0; k < clen; k++) {
                if (val[arena[base + k]] > 0) { sat = true; break; }
            }
            if (!sat) return false;
        }
        // 3. Native AMOs (at-most 1 true)
        for (int[] lits : amos) {
            int cnt = 0;
            for (int l : lits) if (val[l] > 0 && ++cnt > 1) return false;
        }
        // 4. Native Cardinality (at-least d true)
        for (CardConstr c : cards) {
            int cnt = 0;
            for (int l : c.lits) if (val[l] > 0) cnt++;
            if (cnt < c.d) return false;
        }
        // 5. Native long PB constraints
        for (PBConstr pb : pbs) {
            long sum = 0;
            for (int i = 0; i < pb.lits.length; i++) {
                if (val[pb.lits[i]] > 0) sum += pb.coeffs[i];
            }
            if (sum < pb.rhs) return false;
        }
        // 6. BigInteger PB constraints
        for (BigPBConstr bp : bigPbs) {
            BigInteger sum = BigInteger.ZERO;
            for (int i = 0; i < bp.lits.length; i++) {
                if (val[bp.lits[i]] > 0) sum = sum.add(bp.coeffs[i]);
            }
            if (sum.compareTo(bp.rhs) < 0) return false;
        }
        // 7. Explicit parity constraints
        if (!xorEngine.verifyExplicitXors(val)) return false;
        return true;
    }

    public boolean verifyUnsatRupProof() {
        return RupChecker.verifyInternal(numVars, proofOrigClauses, proofClauses);
    }

    public void clearLearned() {
        lastSolveWasSat = false;
        lastAssumptions = EMPTY_INT;
        if (depth > 0) backtrack(0);
        for (int i = 0; i < clauseCount; i++) {
            int cref = clauseRefs[i];
            int hdr0 = arena[cref];
            if (hdr0 >= 0 && (hdr0 & CL_LEARNED_BIT) != 0) {
                arena[cref] = hdr0 | CL_DEL_BIT;
                arenaDead += (hdr0 & CL_LEN_MASK) + 2;
                learnedCount--;
                if (((hdr0 & CL_TIER_MASK) >>> CL_TIER_SHIFT) == 2) localLearnedCount--;
            }
        }
        compactArena();
    }

    public void reset() {
        numVars = 0;
        varCap = 16;
        val = new byte[34];
        level = new int[17];
        reason = new int[17];
        trailPos = new int[17];
        savedPhase = new byte[17];
        targetPhase = new byte[17];
        bestPhase = new byte[17];
        trail = new int[32];
        trailEnd = 0;
        qhead = 0;
        levelStart = new int[32];
        depth = 0;
        arena = new int[1024];
        arenaUsed = 2;
        arenaDead = 0;
        clauseRefs = new int[256];
        clauseCount = 0;
        irredundantClauseCount = 0;
        learnedCount = 0;
        localLearnedCount = 0;
        binWatches = new int[34][];
        binLen = new int[34];
        watches = new int[34][];
        watchLen = new int[34];
        amos.clear();
        amoWatches = new int[34][];
        amoWatchLen = new int[34];
        hasAMO = false;
        cards.clear();
        cardWatches = new int[34][];
        cardWatchLen = new int[34];
        hasCard = false;
        pbs.clear();
        pbSlack = new long[16];
        pbMaxCoeff = new long[16];
        learnedPbCount = 0;
        pbWatchPid = new int[34][];
        pbWatchCoeff = new long[34][];
        pbWatchLen = new int[34];
        hasPB = false;
        hasOriginalPB = false;
        bigPbs.clear();
        bigPbWatches = new int[34][];
        bigPbWatchLen = new int[34];
        hasBigPB = false;
        activity = new double[17];
        heap = new int[17];
        heapPos = new int[17];
        Arrays.fill(heapPos, -1);
        heapSize = 0;
        varInc = 1.0;
        varDecay = 0.95;
        varDecayMax = 0.95;
        vmtfPrev = new int[17];
        vmtfNext = new int[17];
        vmtfStamp = new long[17];
        vmtfFirst = 0;
        vmtfLast = 0;
        vmtfSearch = 0;
        vmtfTimestamp = 0;
        stableMode = false;
        useVmtfInFocused = false;
        enableModeSwitch = true;
        enableRephase = true;
        fastLbdMult = 1.25;
        stableRestartBase = 512;
        nextModeSwitch = 2000;
        modePhase = 1;
        fastLbdEma = 0.0;
        slowLbdEma = 0.0;
        slowTrailEma = 0.0;
        emaCount = 0;
        conflictsSinceRestart = 0;
        reluctantU = 1;
        reluctantV = 1;
        nextStableRestart = stableRestartBase;
        targetTrailLen = 0;
        bestTrailLen = 0;
        nextRephase = 1000;
        rephaseCount = 0;
        nextReduce = 1500;
        reductions = 0;
        seen = new boolean[17];
        minCache = new byte[17];
        seenClear = new int[32];
        minClear = new int[32];
        learnedBuf = new int[32];
        bumpBuf = new int[32];
        lbdStamp = new int[32];
        lbdTick = 0;
        unsatCore = EMPTY_INT;
        lastAssumptions = EMPTY_INT;
        lastSolveWasSat = false;
        lastSatNumVars = 0;
        inconsistent = false;
        timedOut = false;
        externalCancel = null;
        sharedPool = null;
        portfolioWorkerId = -1;
        inPortfolioWorker = false;
        statStarts = 0;
        statDecisions = 0;
        statPropagations = 0;
        statConflicts = 0;
        statLearnedClauses = 0;
        statLearnedLiterals = 0;
        statReducedLiterals = 0;
        statReducedDB = 0;
        statRootUnits = 0;
        statImportedUnits = 0;
        statBinaryClauses = 0;
        statLearnedBinaryClauses = 0;
        totalAddedConstraints = 0;
        preprocessor.reset();
        xorEngine.reset();
        cuttingPlanes.reset();
        vivifyHiddenCref = -1;
        lookaheadAttempted = false;
        bitsliceAttempted = false;
        rawTseitinNoCircuit = false;
        explicitGates = EMPTY_INT;
        explicitGateCount = 0;
        preprocessed = false;
        proofOrigClauses.clear();
        proofClauses.clear();
    }
}
