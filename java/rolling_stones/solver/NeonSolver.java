package rolling_stones.solver;

import java.io.PrintStream;
import java.io.PrintWriter;
import java.math.BigInteger;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.Map;
import org.sat4j.core.VecInt;
import org.sat4j.minisat.core.ConflictTimer;
import org.sat4j.minisat.core.DataStructureFactory;
import org.sat4j.minisat.core.ICDCL;
import org.sat4j.minisat.core.ILits;
import org.sat4j.minisat.core.IOrder;
import org.sat4j.minisat.core.IPhaseSelectionStrategy;
import org.sat4j.minisat.core.ISimplifier;
import org.sat4j.minisat.core.LearnedConstraintsDeletionStrategy;
import org.sat4j.minisat.core.LearnedConstraintsEvaluationType;
import org.sat4j.minisat.core.LearningStrategy;
import org.sat4j.minisat.core.RestartStrategy;
import org.sat4j.minisat.core.SearchParams;
import org.sat4j.minisat.core.SimplificationType;
import org.sat4j.minisat.core.SolverStats;
import org.sat4j.minisat.orders.NegativeLiteralSelectionStrategy;
import org.sat4j.minisat.orders.PositiveLiteralSelectionStrategy;
import org.sat4j.minisat.orders.RSATPhaseSelectionStrategy;
import org.sat4j.minisat.orders.RandomLiteralSelectionStrategy;
import org.sat4j.pb.IPBSolver;
import org.sat4j.pb.ObjectiveFunction;
import org.sat4j.specs.AssignmentOrigin;
import org.sat4j.specs.Constr;
import org.sat4j.specs.ContradictionException;
import org.sat4j.specs.IConstr;
import org.sat4j.specs.ILogAble;
import org.sat4j.specs.ISolver;
import org.sat4j.specs.ISolverService;
import org.sat4j.specs.IVec;
import org.sat4j.specs.IVecInt;
import org.sat4j.specs.SearchListener;
import org.sat4j.specs.TimeoutException;
import org.sat4j.specs.UnitClauseConsumer;
import org.sat4j.specs.UnitClauseProvider;

/**
 * High-performance SAT / Cardinality / Pseudo-Boolean / GF(2) XOR solver implementing the
 * Sat4j IPBSolver and ICDCL surface used by rolling-stones.
 *
 * Supports sparse external variable IDs (up to Integer.MAX_VALUE), native AMO/Cardinality/PB
 * constraints, native GF(2) parity constraints, incremental assumptions, UNSAT core extraction,
 * phase strategies, opt-in multicore search, and wall-clock / conflict budgets.
 *
 * Note: Sat4j constraint-removal handles ({@code IConstr}, {@code removeConstr},
 * {@code removeSubsumedConstr}), {@code addConstr}, {@code primeImplicant}, {@code SolverStats},
 * and listener/learner hooks are unsupported stubs; {@code expireTimeout()} clears configured
 * limits for subsequent solves rather than interrupting an in-flight search.
 */
public final class NeonSolver implements IPBSolver, ICDCL<DataStructureFactory> {
    private static final long serialVersionUID = 1L;
    private static final int DENSE_LIMIT = 4_194_304; // direct O(1) mapping up to 4M vars

    private final CdclEngine engine = new CdclEngine();

    // External <-> internal variable mapping (both 1-based; engine may also allocate internal aux vars!)
    private int[] extToInt = new int[64];
    private int[] intToExt = new int[64];
    private int[] mappedIntVars = new int[64]; // dense list of mapped external internal var IDs
    private final HashMap<Integer, Integer> sparseMap = new HashMap<>();
    private int maxExtVar = 0;
    private int declaredVars = 0;
    private int mappedCount = 0;
    private int nextHoleVar = 1;

    // Reusable ingestion buffers
    private int[] litBuf = new int[64];
    private long[] coeffBuf = new long[64];
    private BigInteger[] bigCoeffBuf = new BigInteger[64];

    // Last model cache
    private boolean hasModel = false;
    private int[] cachedModel = null;
    private long cachedModelEpoch = -1L;

    // Objective function (for Sat4j PseudoOptDecorator compatibility)
    private ObjectiveFunction objectiveFunction = null;

    // Timeout configuration
    private long timeoutMs = 0;          // 0 => no wall-clock limit
    private long timeoutConflicts = 0;   // 0 => no conflict limit

    // Misc ISolver flags
    private boolean dbSimplificationAllowed = true;
    private boolean verbose = false;
    private boolean keepHot = false;
    private String logPrefix = "c ";

    // Sat4j ICDCL / IOrder phase-strategy adapter (preserves exact strategy object identity!)
    private final IPhaseSelectionStrategy defaultPhaseStrategy = new RSATPhaseSelectionStrategy();
    private IOrder orderAdapter = new NeonOrder();

    private final class NeonOrder implements IOrder {
        private IPhaseSelectionStrategy strat = defaultPhaseStrategy;

        @Override
        public void setPhaseSelectionStrategy(IPhaseSelectionStrategy strategy) {
            this.strat = (strategy != null) ? strategy : defaultPhaseStrategy;
            if (this.strat == defaultPhaseStrategy) {
                engine.phaseMode = CdclEngine.PHASE_AUTO;
            } else if (this.strat instanceof PositiveLiteralSelectionStrategy) {
                engine.phaseMode = CdclEngine.PHASE_POSITIVE;
            } else if (this.strat instanceof NegativeLiteralSelectionStrategy) {
                engine.phaseMode = CdclEngine.PHASE_NEGATIVE;
            } else if (this.strat instanceof RandomLiteralSelectionStrategy) {
                engine.phaseMode = CdclEngine.PHASE_RANDOM;
            } else if (this.strat instanceof RSATPhaseSelectionStrategy) {
                engine.phaseMode = CdclEngine.PHASE_SAVED;
            } else {
                engine.phaseMode = CdclEngine.PHASE_AUTO;
            }
        }

        @Override
        public IPhaseSelectionStrategy getPhaseSelectionStrategy() {
            return strat;
        }

        @Override public void setLits(ILits lits) {}
        @Override public int select() { return 0; }
        @Override public void undo(int x) {}
        @Override public void updateVar(int p) {}
        @Override public void updateVar(int p, double value) {}
        @Override public void init() {}
        @Override public void printStat(PrintWriter out, String prefix) {}
        @Override public void setVarDecay(double d) {}
        @Override public void varDecayActivity() {}
        @Override public double varActivity(int p) { return 0.0; }
        @Override public void assignLiteral(int p) {}
        @Override public void updateVarAtDecisionLevel(int q) {}
        @Override public double[] getVariableHeuristics() { return new double[0]; }
    }

    public NeonSolver() {}

    public CdclEngine getEngine() {
        return engine;
    }

    // -----------------------------------------------------------------------
    // Phase mode control (called by rolling-stones.pb for :strategy & backbone)
    // -----------------------------------------------------------------------

    public int getPhaseMode() {
        return engine.phaseMode;
    }

    public void setPhaseMode(int mode) {
        engine.phaseMode = mode;
        if (orderAdapter instanceof NeonOrder) {
            NeonOrder no = (NeonOrder) orderAdapter;
            switch (mode) {
                case CdclEngine.PHASE_POSITIVE: no.strat = new PositiveLiteralSelectionStrategy(); break;
                case CdclEngine.PHASE_NEGATIVE: no.strat = new NegativeLiteralSelectionStrategy(); break;
                case CdclEngine.PHASE_RANDOM:   no.strat = new RandomLiteralSelectionStrategy(); break;
                case CdclEngine.PHASE_SAVED:    no.strat = new RSATPhaseSelectionStrategy(); break;
                default:                        no.strat = defaultPhaseStrategy; break;
            }
        }
    }

    public int getThreads() {
        return engine.threads;
    }

    public void setThreads(int threads) {
        engine.threads = Math.max(1, Math.min(threads, 16));
    }

    // -----------------------------------------------------------------------
    // External <-> internal variable translation
    // -----------------------------------------------------------------------

    private int mapExternalVar(int extVar) {
        if (extVar <= 0) throw new IllegalArgumentException("Variable ID must be positive: " + extVar);
        if (extVar > maxExtVar) maxExtVar = extVar;

        if (extVar <= DENSE_LIMIT) {
            if (extVar >= extToInt.length) {
                int newLen = Math.min(DENSE_LIMIT + 1, Math.max(extVar + 1, extToInt.length * 2));
                extToInt = Arrays.copyOf(extToInt, newLen);
            }
            int iv = extToInt[extVar];
            if (iv == 0) {
                iv = engine.allocVar();
                extToInt[extVar] = iv;
                recordIntToExt(iv, extVar);
                hasModel = false;
                cachedModel = null;
            }
            return iv;
        } else {
            Integer boxed = sparseMap.get(extVar);
            if (boxed != null) return boxed;
            int iv = engine.allocVar();
            sparseMap.put(extVar, iv);
            recordIntToExt(iv, extVar);
            hasModel = false;
            cachedModel = null;
            return iv;
        }
    }

    private int lookupExternalVar(int extVar) {
        if (extVar <= 0) return 0;
        if (extVar <= DENSE_LIMIT) {
            return extVar < extToInt.length ? extToInt[extVar] : 0;
        }
        Integer boxed = sparseMap.get(extVar);
        return boxed != null ? boxed : 0;
    }

    private void recordIntToExt(int iv, int extVar) {
        if (iv >= intToExt.length) {
            intToExt = Arrays.copyOf(intToExt, Math.max(iv + 1, intToExt.length * 2));
        }
        intToExt[iv] = extVar;
        if (mappedCount >= mappedIntVars.length) {
            mappedIntVars = Arrays.copyOf(mappedIntVars, Math.max(mappedCount + 1, mappedIntVars.length * 2));
        }
        mappedIntVars[mappedCount++] = iv;
    }

    public int registerAndMapLit(int extLit) {
        return extLitToInt(extLit);
    }

    public int[] extractCurrentModel() {
        if (!engine.lastSolveWasSat || engine.inconsistent) {
            invalidateModel();
            return null;
        }
        hasModel = true;
        cachedModel = null;
        cachedModelEpoch = -1L;
        return model();
    }

    /** Private incumbent snapshot for internal optimizers; does not publish a live wrapper model. */
    int[] snapshotCurrentModel() {
        if (!engine.lastSolveWasSat || engine.inconsistent) return null;
        return buildCurrentModelArray();
    }

    void invalidateModel() {
        hasModel = false;
        cachedModel = null;
        cachedModelEpoch = -1L;
    }

    void clearUnsatExplanation() {
        engine.unsatCore = CdclEngine.EMPTY_INT;
    }

    private boolean hasActiveModel() {
        return hasModel && engine.lastSolveWasSat && !engine.inconsistent;
    }

    private int extLitToInt(int extLit) {
        if (extLit == 0 || extLit == Integer.MIN_VALUE) {
            throw new IllegalArgumentException("Invalid external literal: " + extLit);
        }
        int extVar = extLit > 0 ? extLit : -extLit;
        int iv = mapExternalVar(extVar);
        return extLit > 0 ? (iv << 1) : ((iv << 1) | 1);
    }

    private int intLitToExt(int intLit) {
        int extVar = intToExt[intLit >>> 1];
        return (intLit & 1) == 0 ? extVar : -extVar;
    }

    private void ensureLitBuf(int n) {
        if (litBuf.length < n) {
            litBuf = new int[Math.max(n, litBuf.length * 2)];
        }
    }

    private void ensureCoeffBuf(int n) {
        if (coeffBuf.length < n) {
            coeffBuf = new long[Math.max(n, coeffBuf.length * 2)];
        }
    }

    private void ensureBigCoeffBuf(int n) {
        if (bigCoeffBuf.length < n) {
            bigCoeffBuf = new BigInteger[Math.max(n, bigCoeffBuf.length * 2)];
        }
    }

    // -----------------------------------------------------------------------
    // Direct fast-path ingestion (zero VecInt allocation from Clojure!)
    // -----------------------------------------------------------------------

    public void addClauseArray(int[] extLits, int len) throws ContradictionException {
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(extLits[i]);
        }
        hasModel = false;
        if (!engine.addClause(litBuf, len)) {
            throw new ContradictionException("Contradiction on addClause");
        }
    }

    public void addAtMostArray(int[] extLits, int len, int k) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(extLits[i]);
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addAtMost(litBuf, len, k)) {
            throw new ContradictionException("Contradiction on addAtMost");
        }
    }

    public void addAtLeastArray(int[] extLits, int len, int k) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(extLits[i]);
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addAtLeast(litBuf, len, k)) {
            throw new ContradictionException("Contradiction on addAtLeast");
        }
    }

    public void addExactlyArray(int[] extLits, int len, int k) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        addAtLeastArray(extLits, len, k);
        addAtMostArray(extLits, len, k);
    }

    public void addPBAtLeastLong(int[] extLits, long[] coeffs, int len, long rhs) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(extLits[i]);
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addPBLong(litBuf, coeffs, len, rhs)) {
            throw new ContradictionException("Contradiction on addPBAtLeast");
        }
    }

    public void addParityArray(int[] extLits, int len, boolean even) throws ContradictionException {
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(extLits[i]);
        }
        hasModel = false;
        if (!engine.addParity(litBuf, len, even)) {
            throw new ContradictionException("Contradiction on addParity");
        }
    }

    /** Register compiler-fed combinational gates (flat 5-tuples: [op, outExtLit, in1, in2, in3]). */
    public void addGateArray(int[] extGates, int gateCount) {
        for (int i = 0; i < gateCount; i++) {
            int base = i * 5;
            int op = extGates[base];
            int outExt = extGates[base + 1];
            int in1Ext = extGates[base + 2];
            int in2Ext = extGates[base + 3];
            int in3Ext = extGates[base + 4];
            int outInt = extLitToInt(outExt);
            int in1Int = extLitToInt(in1Ext);
            int in2Int = extLitToInt(in2Ext);
            int in3Int = (in3Ext != 0) ? extLitToInt(in3Ext) : 0;
            engine.addExplicitGate(op, outInt, in1Int, in2Int, in3Int);
        }
    }

    /** Ultra-fast batch ingestion directly from a compiled IntClauseStore (zero per-clause Clojure calls!). */
    public void addClauseStore(IntClauseStore store) throws ContradictionException {
        invalidateModel();
        if (store.isUnsat()) {
            engine.addClause(litBuf, 0); // marks engine inconsistent & records empty clause if proof active
            throw new ContradictionException("Contradiction in IntClauseStore");
        }
        int[] data = store.rawData();
        int used = store.usedInts();
        int p = 0;
        while (p < used) {
            int len = data[p++];
            ensureLitBuf(len);
            for (int i = 0; i < len; i++) {
                litBuf[i] = extLitToInt(data[p++]);
            }
            if (!engine.addClause(litBuf, len)) {
                throw new ContradictionException("Contradiction on addClauseStore");
            }
        }
    }

    public boolean verifyCurrentModel() {
        if (!hasActiveModel()) {
            invalidateModel();
            return false;
        }
        return engine.verifyModel();
    }

    public void setRecordProof(boolean enable) {
        if (enable == engine.recordProof) return; // idempotent: preserve cached model
        engine.setRecordProof(enable);
        if (enable) {
            hasModel = false;
            cachedModel = null;
        }
    }

    public boolean verifyUnsatRupProof() {
        return engine.verifyUnsatRupProof();
    }

    // -----------------------------------------------------------------------
    // ISolver constraint methods
    // -----------------------------------------------------------------------

    @Override
    public int newVar() {
        return nextFreeVarId(true);
    }

    @Override
    public int newVar(int howmany) {
        if (howmany > declaredVars) declaredVars = howmany;
        if (howmany > maxExtVar) maxExtVar = howmany;
        // Pre-allocate dense mapping if reasonable size (avoids huge alloc for Integer.MAX_VALUE)
        if (howmany > 0 && howmany <= DENSE_LIMIT) {
            if (howmany >= extToInt.length) {
                extToInt = Arrays.copyOf(extToInt, howmany + 1);
            }
        }
        return maxExtVar;
    }

    @Override
    public int nextFreeVarId(boolean reserve) {
        int id;
        if (maxExtVar < Integer.MAX_VALUE) {
            id = maxExtVar + 1;
        } else {
            // Sparse high-ID fallback: find an unused positive external ID without overflowing int!
            if (mappedCount >= Integer.MAX_VALUE) {
                throw new IllegalStateException("No free external variable IDs remaining");
            }
            id = nextHoleVar;
            while (id < Integer.MAX_VALUE && lookupExternalVar(id) != 0) {
                id++;
            }
            if (lookupExternalVar(id) != 0) {
                id = 1;
                while (id < nextHoleVar && lookupExternalVar(id) != 0) {
                    id++;
                }
                if (lookupExternalVar(id) != 0) {
                    throw new IllegalStateException("No free external variable IDs remaining");
                }
            }
        }
        if (reserve) {
            if (id > maxExtVar) maxExtVar = id;
            if (id > declaredVars) declaredVars = id;
            if (maxExtVar == Integer.MAX_VALUE && id >= nextHoleVar && id < Integer.MAX_VALUE) {
                nextHoleVar = id + 1;
            }
            mapExternalVar(id);
        }
        return id;
    }

    @Override
    public void registerLiteral(int p) {
        extLitToInt(p);
    }

    @Override
    public void setExpectedNumberOfClauses(int nb) {
        engine.expectClauses(nb);
    }

    @Override
    public IConstr addClause(IVecInt literals) throws ContradictionException {
        int len = literals.size();
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
        }
        hasModel = false;
        if (!engine.addClause(litBuf, len)) {
            throw new ContradictionException("Contradiction on addClause");
        }
        return null;
    }

    @Override
    public IConstr addBlockingClause(IVecInt literals) throws ContradictionException {
        return addClause(literals);
    }

    @Override
    public IConstr discardCurrentModel() throws ContradictionException {
        return addBlockingClause(createBlockingClauseForCurrentModel());
    }

    @Override
    public IVecInt createBlockingClauseForCurrentModel() {
        int[] m = getCachedModelPrivate();
        if (m == null) {
            throw new IllegalStateException("No model available");
        }
        int[] neg = new int[m.length];
        for (int i = 0; i < m.length; i++) neg[i] = -m[i];
        return new VecInt(neg);
    }

    @Override
    public void addAllClauses(IVec<IVecInt> clauses) throws ContradictionException {
        for (int i = 0; i < clauses.size(); i++) {
            addClause(clauses.get(i));
        }
    }

    @Override
    public IConstr addAtMost(IVecInt literals, int degree) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addAtMost(litBuf, len, degree)) {
            throw new ContradictionException("Contradiction on addAtMost");
        }
        return null;
    }

    @Override
    public IConstr addAtLeast(IVecInt literals, int degree) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addAtLeast(litBuf, len, degree)) {
            throw new ContradictionException("Contradiction on addAtLeast");
        }
        return null;
    }

    @Override
    public IConstr addExactly(IVecInt literals, int n) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addAtLeast(litBuf, len, n)) {
            throw new ContradictionException("Contradiction on addExactly (atLeast)");
        }
        if (!engine.addAtMost(litBuf, len, n)) {
            throw new ContradictionException("Contradiction on addExactly (atMost)");
        }
        return null;
    }

    // -----------------------------------------------------------------------
    // IPBSolver weighted constraint methods
    // -----------------------------------------------------------------------

    @Override
    public IConstr addPseudoBoolean(IVecInt lits, IVec<BigInteger> coeffs, boolean moreThan, BigInteger d)
            throws ContradictionException {
        if (moreThan) {
            return addAtLeast(lits, coeffs, d);
        } else {
            return addAtMost(lits, coeffs, d);
        }
    }

    @Override
    public IConstr addAtMost(IVecInt literals, IVecInt coeffs, int degree) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        ensureCoeffBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
            coeffBuf[i] = -(long) coeffs.get(i);
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addPBLong(litBuf, coeffBuf, len, -(long) degree)) {
            throw new ContradictionException("Contradiction on PB addAtMost");
        }
        return null;
    }

    @Override
    public IConstr addAtMost(IVecInt literals, IVec<BigInteger> coeffs, BigInteger degree)
            throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        boolean fitsLong = degree.bitLength() <= 60;
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
            if (fitsLong && coeffs.get(i).bitLength() > 60) fitsLong = false;
        }
        hasModel = false;
        cachedModel = null;
        if (fitsLong) {
            ensureCoeffBuf(len);
            for (int i = 0; i < len; i++) coeffBuf[i] = -coeffs.get(i).longValue();
            if (!engine.addPBLong(litBuf, coeffBuf, len, -degree.longValue())) {
                throw new ContradictionException("Contradiction on PB addAtMost");
            }
        } else {
            ensureBigCoeffBuf(len);
            for (int i = 0; i < len; i++) bigCoeffBuf[i] = coeffs.get(i).negate();
            if (!engine.addPBBig(litBuf, bigCoeffBuf, len, degree.negate())) {
                throw new ContradictionException("Contradiction on PB addAtMost");
            }
        }
        return null;
    }

    @Override
    public IConstr addAtLeast(IVecInt literals, IVecInt coeffs, int degree) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        ensureCoeffBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
            coeffBuf[i] = coeffs.get(i);
        }
        hasModel = false;
        cachedModel = null;
        if (!engine.addPBLong(litBuf, coeffBuf, len, degree)) {
            throw new ContradictionException("Contradiction on PB addAtLeast");
        }
        return null;
    }

    @Override
    public IConstr addAtLeast(IVecInt literals, IVec<BigInteger> coeffs, BigInteger degree)
            throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        int len = literals.size();
        ensureLitBuf(len);
        boolean fitsLong = degree.bitLength() <= 60;
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
            if (fitsLong && coeffs.get(i).bitLength() > 60) fitsLong = false;
        }
        hasModel = false;
        cachedModel = null;
        if (fitsLong) {
            ensureCoeffBuf(len);
            for (int i = 0; i < len; i++) coeffBuf[i] = coeffs.get(i).longValue();
            if (!engine.addPBLong(litBuf, coeffBuf, len, degree.longValue())) {
                throw new ContradictionException("Contradiction on PB addAtLeast");
            }
        } else {
            ensureBigCoeffBuf(len);
            for (int i = 0; i < len; i++) bigCoeffBuf[i] = coeffs.get(i);
            if (!engine.addPBBig(litBuf, bigCoeffBuf, len, degree)) {
                throw new ContradictionException("Contradiction on PB addAtLeast");
            }
        }
        return null;
    }

    @Override
    public IConstr addExactly(IVecInt literals, IVecInt coeffs, int weight) throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        addAtLeast(literals, coeffs, weight);
        addAtMost(literals, coeffs, weight);
        return null;
    }

    @Override
    public IConstr addExactly(IVecInt literals, IVec<BigInteger> coeffs, BigInteger weight)
            throws ContradictionException {
        if (engine.recordProof) {
            throw new UnsupportedOperationException("RUP proof recording only supports pure CNF / parity formulas");
        }
        addAtLeast(literals, coeffs, weight);
        addAtMost(literals, coeffs, weight);
        return null;
    }

    @Override
    public void setObjectiveFunction(ObjectiveFunction obj) {
        this.objectiveFunction = obj;
        if (obj != null) {
            IVecInt vars = obj.getVars();
            for (int i = 0; i < vars.size(); i++) extLitToInt(vars.get(i));
        }
    }

    @Override
    public ObjectiveFunction getObjectiveFunction() {
        return this.objectiveFunction;
    }

    // -----------------------------------------------------------------------
    // Solving & Model Extraction
    // -----------------------------------------------------------------------

    private static final int[] EMPTY_ASSUMPS = new int[0];

    private boolean runSolve(int[] internalAssumps) throws TimeoutException {
        invalidateModel();
        long nanos = CdclEngine.msToNanos(timeoutMs);
        long maxConf = timeoutConflicts > 0 ? timeoutConflicts : Long.MAX_VALUE;
        int status = engine.solve(internalAssumps, nanos, maxConf);
        if (status == CdclEngine.STATUS_TIMEOUT) {
            throw new TimeoutException("NeonSolver timeout");
        }
        if (status == CdclEngine.STATUS_SAT) {
            hasModel = true;
            return true;
        }
        return false;
    }

    @Override
    public boolean isSatisfiable() throws TimeoutException {
        return runSolve(EMPTY_ASSUMPS);
    }

    @Override
    public boolean isSatisfiable(boolean globalTimeout) throws TimeoutException {
        return runSolve(EMPTY_ASSUMPS);
    }

    @Override
    public boolean isSatisfiable(IVecInt assumps) throws TimeoutException {
        if (assumps == null || assumps.size() == 0) {
            return runSolve(EMPTY_ASSUMPS);
        }
        int len = assumps.size();
        int[] ia = new int[len];
        for (int i = 0; i < len; i++) {
            ia[i] = extLitToInt(assumps.get(i));
        }
        return runSolve(ia);
    }

    @Override
    public boolean isSatisfiable(IVecInt assumps, boolean globalTimeout) throws TimeoutException {
        return isSatisfiable(assumps);
    }

    @Override
    public int[] findModel() throws TimeoutException {
        return isSatisfiable() ? model() : null;
    }

    @Override
    public int[] findModel(IVecInt assumps) throws TimeoutException {
        return isSatisfiable(assumps) ? model() : null;
    }

    private int[] buildCurrentModelArray() {
        // Include all mapped external variables sorted by external ID (matches Sat4j convention)
        int[] res = new int[mappedCount];
        boolean sorted = true;
        int prevExt = 0;
        for (int i = 0; i < mappedCount; i++) {
            int iv = mappedIntVars[i];
            int ext = intToExt[iv];
            if (ext < prevExt) sorted = false;
            prevExt = ext;
            res[i] = engine.isTrue(iv) ? ext : -ext;
        }
        if (!sorted) {
            // Zero-boxing sort by abs(lit): pack (extVar << 1) | negBit into long[]
            long[] keys = new long[mappedCount];
            for (int i = 0; i < mappedCount; i++) {
                int lit = res[i];
                int ext = lit > 0 ? lit : -lit;
                keys[i] = (((long) ext) << 1) | (lit < 0 ? 1L : 0L);
            }
            Arrays.sort(keys);
            for (int i = 0; i < mappedCount; i++) {
                long k = keys[i];
                int ext = (int) (k >>> 1);
                res[i] = ((k & 1L) != 0L) ? -ext : ext;
            }
        }
        return res;
    }

    private int[] getCachedModelPrivate() {
        if (!hasActiveModel()) {
            invalidateModel();
            return null;
        }
        if (cachedModel != null && cachedModelEpoch == engine.satEpoch) {
            return cachedModel;
        }
        cachedModel = buildCurrentModelArray();
        cachedModelEpoch = engine.satEpoch;
        return cachedModel;
    }

    @Override
    public int[] model() {
        int[] m = getCachedModelPrivate();
        return m != null ? Arrays.copyOf(m, m.length) : null;
    }

    @Override
    public boolean model(int var) {
        if (!hasActiveModel()) {
            invalidateModel();
            throw new IllegalStateException("No model available");
        }
        int iv = lookupExternalVar(var);
        return iv != 0 && engine.isTrue(iv);
    }

    @Override
    public IVecInt unsatExplanation() {
        int[] core = engine.unsatCore;
        if (core == null || core.length == 0) {
            return new VecInt();
        }
        int[] ext = new int[core.length];
        int out = 0;
        for (int i = 0; i < core.length; i++) {
            int intLit = core[i];
            int iv = intLit >>> 1;
            if (iv > 0 && iv < intToExt.length) {
                int extVar = intToExt[iv];
                if (extVar != 0) {
                    ext[out++] = (intLit & 1) == 0 ? extVar : -extVar;
                }
            }
        }
        return out == ext.length ? new VecInt(ext) : new VecInt(Arrays.copyOf(ext, out));
    }

    // -----------------------------------------------------------------------
    // Timeouts & Lifecycle
    // -----------------------------------------------------------------------

    @Override
    public void setTimeout(int t) {
        this.timeoutMs = t > 0 ? t * 1000L : 0L;
        this.timeoutConflicts = 0;
    }

    @Override
    public void setTimeoutMs(long t) {
        this.timeoutMs = t > 0 ? t : 0L;
        this.timeoutConflicts = 0;
    }

    @Override
    public void setTimeoutOnConflicts(int count) {
        this.timeoutConflicts = count > 0 ? count : 0;
        this.timeoutMs = 0;
    }

    @Override
    public int getTimeout() {
        return timeoutConflicts > 0
                ? (int) Math.min(Integer.MAX_VALUE, timeoutConflicts)
                : (int) Math.min(Integer.MAX_VALUE, timeoutMs / 1000L);
    }

    @Override
    public long getTimeoutMs() {
        return timeoutMs;
    }

    /** Clears configured wall-clock and conflict limits for subsequent solves. */
    @Override
    public void expireTimeout() {
        this.timeoutMs = 0;
        this.timeoutConflicts = 0;
    }

    @Override
    public void reset() {
        engine.reset();
        extToInt = new int[64];
        intToExt = new int[64];
        mappedIntVars = new int[64];
        sparseMap.clear();
        maxExtVar = 0;
        declaredVars = 0;
        mappedCount = 0;
        nextHoleVar = 1;
        hasModel = false;
        cachedModel = null;
        objectiveFunction = null;
        timeoutMs = 0;
        timeoutConflicts = 0;
    }

    @Override
    public void clearLearntClauses() {
        hasModel = false;
        cachedModel = null;
        engine.clearLearned();
    }

    @Override
    public int nVars() {
        return Math.max(declaredVars, maxExtVar);
    }

    @Override
    public int realNumberOfVariables() {
        return mappedCount;
    }

    @Override
    public int nConstraints() {
        return engine.totalAddedConstraints;
    }

    @Override
    public Map<String, Number> getStat() {
        Map<String, Number> m = new LinkedHashMap<>();
        m.put("starts", engine.statStarts);
        m.put("decisions", engine.statDecisions);
        m.put("propagations", engine.statPropagations);
        m.put("conflicts", engine.statConflicts);
        m.put("learnedclauses", engine.statLearnedClauses);
        m.put("learnedliterals", engine.statLearnedLiterals);
        m.put("reducedliterals", engine.statReducedLiterals);
        m.put("reduceddb", engine.statReducedDB);
        m.put("rootSimplifications", engine.statRootUnits);
        m.put("importedUnits", engine.statImportedUnits);
        m.put("learnedbinaryclauses", engine.statLearnedBinaryClauses);
        return m;
    }

    // -----------------------------------------------------------------------
    // Remaining ISolver methods (stubs / standard defaults)
    // -----------------------------------------------------------------------

    @Override public boolean removeConstr(IConstr c) { return false; }
    @Override public boolean removeSubsumedConstr(IConstr c) { return false; }
    @Override public IConstr addParity(IVecInt literals, boolean even) {
        int len = literals.size();
        ensureLitBuf(len);
        for (int i = 0; i < len; i++) {
            litBuf[i] = extLitToInt(literals.get(i));
        }
        hasModel = false;
        engine.addParity(litBuf, len, even);
        return null;
    }
    @Override public IConstr addConstr(Constr constr) {
        throw new UnsupportedOperationException("addConstr not implemented");
    }
    @Override public int[] primeImplicant() {
        throw new UnsupportedOperationException("primeImplicant not supported");
    }
    @Override public boolean primeImplicant(int p) {
        throw new UnsupportedOperationException("primeImplicant not supported");
    }
    @Override public int[] modelWithInternalVariables() { return model(); }
    @Override public void printStat(PrintStream out, String prefix) { out.println(prefix + getStat()); }
    @Override public void printStat(PrintWriter out, String prefix) { out.println(prefix + getStat()); }
    @Override public void printStat(PrintWriter out) { printStat(out, logPrefix); }
    @Override public void printInfos(PrintWriter out, String prefix) { out.println(prefix + "NeonSolver"); }
    @Override public void printInfos(PrintWriter out) { printInfos(out, logPrefix); }
    @Override public String toString(String prefix) { return prefix + "NeonSolver"; }
    @Override public void setDBSimplificationAllowed(boolean status) { this.dbSimplificationAllowed = status; }
    @Override public boolean isDBSimplificationAllowed() { return dbSimplificationAllowed; }
    @Override public <S extends ISolverService> void setSearchListener(SearchListener<S> sl) {}
    @Override public <S extends ISolverService> SearchListener<S> getSearchListener() { return null; }
    @Override public void setUnitClauseProvider(UnitClauseProvider ucp) {}
    @Override public void setUnitClauseConsumer(UnitClauseConsumer ucc) {}
    @Override public boolean isVerbose() { return verbose; }
    @Override public void setVerbose(boolean value) { this.verbose = value; }
    @Override public void setLogPrefix(String prefix) { this.logPrefix = prefix; }
    @Override public String getLogPrefix() { return logPrefix; }
    @Override public boolean isSolverKeptHot() { return keepHot; }
    @Override public void setKeepSolverHot(boolean keepHot) { this.keepHot = keepHot; }
    @Override public ISolver getSolvingEngine() { return this; }
    @Override public AssignmentOrigin getOriginInModel(int p) { return AssignmentOrigin.DECIDED; }

    // -----------------------------------------------------------------------
    // ICDCL / UnitPropagationListener / ActivityListener / Learner adapter
    // -----------------------------------------------------------------------

    @Override public IOrder getOrder() { return orderAdapter; }
    @Override public void setOrder(IOrder h) { if (h != null) orderAdapter = h; }
    @Override public void setDataStructureFactory(DataStructureFactory dsf) {}
    @Override public void setLearner(LearningStrategy<DataStructureFactory> learner) {}
    @Override public void setLearningStrategy(LearningStrategy<DataStructureFactory> strategy) {}
    @Override public void setSearchParams(SearchParams sp) {}
    @Override public SearchParams getSearchParams() { return null; }
    @Override public SolverStats getStats() { return new SolverStats(); }
    @Override public void setRestartStrategy(RestartStrategy restarter) {}
    @Override public RestartStrategy getRestartStrategy() { return null; }
    @Override public void setSimplifier(SimplificationType simp) {}
    @Override public void setSimplifier(ISimplifier simp) {}
    @Override public ISimplifier getSimplifier() { return null; }
    @Override public void setLearnedConstraintsDeletionStrategy(LearnedConstraintsDeletionStrategy lcds) {}
    @Override public void setLearnedConstraintsDeletionStrategy(ConflictTimer timer, LearnedConstraintsEvaluationType evaluation) {}
    @Override public void setLearnedConstraintsDeletionStrategy(LearnedConstraintsEvaluationType evaluation) {}
    @Override public void setNeedToReduceDB(boolean needToReduceDB) {}
    @Override public void setLogger(ILogAble out) {}
    @Override public ILogAble getLogger() { return null; }
    @Override public boolean enqueue(int p) { return true; }
    @Override public boolean enqueue(int p, Constr from) { return true; }
    @Override public void unset(int p) {}
    @Override public int getPropagationLevel() { return engine.depth; }
    @Override public void varBumpActivity(int p) {}
    @Override public void varBumpActivity(Constr c, int i, int p) {}
    @Override public void postBumpActivity(Constr c) {}
    @Override public void claBumpActivity(Constr c) {}
    @Override public void learn(Constr c) {}
}
