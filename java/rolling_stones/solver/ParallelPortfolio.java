package rolling_stones.solver;

import java.util.Arrays;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.ThreadFactory;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Pure-Java Multicore Portfolio & Cooperative Clause-Sharing Coordinator for CdclEngine.
 *
 * Activated ONLY when threads > 1 AND a solve exceeds the lightweight warmup threshold
 * (250 conflicts) — guaranteeing ZERO thread/copy overhead on fast solves!
 *
 * Strategy diversity across workers:
 *   - Worker 0: Default Focused/Stable EVSIDS (continues on calling thread!)
 *   - Worker 1: Pure Glucose Focused (rapid EMA restarts) + phase perturbation
 *   - Worker 2: Pure Stable EVSIDS + Fast Luby 100 (no rephasing)
 *   - Worker 3: Aggressive decay (0.85 -> 0.92) + rapid EMA + inverted initial phase
 *   - Worker 4+: High decay (0.98) + VMTF Focused + randomized EVSIDS tie-break jitter
 *
 * All workers share global level-0 units and short LBD <= 2 glue clauses via SharedClausePool
 * and terminate within <1 ms once the first worker proves SAT or UNSAT.
 */
final class ParallelPortfolio {

    // Shared daemon thread pool so helper threads never block JVM shutdown
    private static final AtomicInteger THREAD_ID = new AtomicInteger(1);
    static final ExecutorService POOL = Executors.newCachedThreadPool(new ThreadFactory() {
        @Override
        public Thread newThread(Runnable r) {
            Thread t = new Thread(r, "neon-solver-" + THREAD_ID.getAndIncrement());
            t.setDaemon(true);
            return t;
        }
    });

    // Diverse search profiles ordered by empirical strength & complementarity (avoiding slow VMTF on early slots)
    private static final int[] WORKER_PROFILES = new int[]{0, 2, 3, 4, 0, 2, 3, 5};

    // Diagnostic hook recording the last unexpected helper exception (if any)
    static volatile Throwable lastHelperError = null;

    static final class Winner {
        final int status;
        final CdclEngine engine;
        Winner(int status, CdclEngine engine) {
            this.status = status;
            this.engine = engine;
        }
    }

    /**
     * Launch a cooperative multicore portfolio from `root` (which MUST be at depth 0!).
     * Worker 0 continues running `root` on the calling thread; Workers 1..(threads-1) run
     * cloned snapshots on daemon pool threads sharing `SharedClausePool`.
     *
     * Returns CdclEngine.STATUS_SAT, STATUS_UNSAT, or STATUS_TIMEOUT, having already
     * transferred the winning model / UNSAT state / unsatCore into `root`.
     */
    static int runPortfolio(final CdclEngine root,
                            final int[] assumptions,
                            final long deadlineNanos,
                            final boolean hasTimeLimit,
                            final int threads) {
        final int nWorkers = Math.max(2, Math.min(threads, 16));
        final AtomicBoolean cancelled = new AtomicBoolean(false);
        final AtomicReference<Winner> winnerRef = new AtomicReference<>(null);
        final SharedClausePool clausePool = new SharedClausePool(root.numVars);
        final CountDownLatch helpersDone = new CountDownLatch(nWorkers - 1);

        // Snapshot (nWorkers - 1) independent helper engines BEFORE Worker 0 resumes!
        final CdclEngine[] helpers = new CdclEngine[nWorkers - 1];
        for (int i = 0; i < nWorkers - 1; i++) {
            int workerId = i + 1;
            int profile = WORKER_PROFILES[workerId % WORKER_PROFILES.length];
            helpers[i] = root.snapshotForWorker(profile, workerId, cancelled, clausePool);
        }

        // Attach cancellation & sharing pool to root (Worker 0)
        root.attachPortfolio(0, cancelled, clausePool);

        // Launch helper workers on daemon pool
        for (int i = 0; i < nWorkers - 1; i++) {
            final CdclEngine helper = helpers[i];
            final int[] assumpsCopy = (assumptions.length == 0) ? assumptions : Arrays.copyOf(assumptions, assumptions.length);
            POOL.execute(new Runnable() {
                @Override
                public void run() {
                    try {
                        long remNanos = hasTimeLimit ? Math.max(1L, deadlineNanos - System.nanoTime()) : 0L;
                        int st = helper.solveWorker(assumpsCopy, remNanos, hasTimeLimit);
                        if ((st == CdclEngine.STATUS_SAT || st == CdclEngine.STATUS_UNSAT)
                                && winnerRef.compareAndSet(null, new Winner(st, helper))) {
                            cancelled.set(true);
                        }
                    } catch (Throwable t) {
                        // Helper failure never crashes the solve; record for diagnostics & let Worker 0 continue!
                        lastHelperError = t;
                    } finally {
                        helpersDone.countDown();
                    }
                }
            });
        }

        // Run Worker 0 directly on the calling thread; always cancel & await helpers and detach root!
        Throwable worker0Error = null;
        try {
            long remNanos0 = hasTimeLimit ? Math.max(1L, deadlineNanos - System.nanoTime()) : 0L;
            int st0 = root.solveWorker(assumptions, remNanos0, hasTimeLimit);
            if ((st0 == CdclEngine.STATUS_SAT || st0 == CdclEngine.STATUS_UNSAT)
                    && winnerRef.compareAndSet(null, new Winner(st0, root))) {
                cancelled.set(true);
            } else if (st0 == CdclEngine.STATUS_TIMEOUT) {
                cancelled.set(true);
            }
        } catch (Throwable t) {
            worker0Error = t;
            cancelled.set(true);
        } finally {
            boolean wasInterrupted = false;
            for (;;) {
                try {
                    helpersDone.await();
                    break;
                } catch (InterruptedException ie) {
                    cancelled.set(true);
                    wasInterrupted = true;
                }
            }
            if (wasInterrupted) Thread.currentThread().interrupt();
            root.detachPortfolio();
        }

        if (worker0Error != null) {
            if (worker0Error instanceof RuntimeException) throw (RuntimeException) worker0Error;
            if (worker0Error instanceof Error) throw (Error) worker0Error;
            throw new RuntimeException(worker0Error);
        }

        Winner w = winnerRef.get();
        if (w == null) {
            root.backtrack(0);
            root.setTimedOut(true);
            return CdclEngine.STATUS_TIMEOUT;
        }

        // Aggregate honest conflict/decision stats from winner if a helper won
        if (w.engine != root) {
            root.absorbWinner(w.status, w.engine, assumptions.length > 0);
        }
        return w.status;
    }
}
