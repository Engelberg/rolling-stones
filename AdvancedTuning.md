# Advanced Tuning Guide

By default, `rolling-stones` analyzes your constraints and automatically picks variable encodings, graph encodings, solver engines, and optimization strategies. For most models you won't need to adjust any of these settings — start by calling `fd/stats` (or inspecting `(meta sol)`) to see what the compiler produced.

When benchmarking or tuning a difficult problem, the options below give you direct control.

---

## 1. Per-Variable Encoding Hints (`:encoding`)

`rolling-stones.fd` compiles each finite-domain integer variable into SAT using one of three encodings (plus `:const` for singleton domains):

| Encoding | SAT Variables | Best For | Trade-offs |
| :--- | :--- | :--- | :--- |
| `:direct` | $\|D\|$ vars (`[x = v]`) | `all-different`, `table-in`, `element`, `cardinality`, `count`, small domains | Strong unit propagation on equalities; grows linearly with $\|D\|$ |
| `:order` | $\|D\| - 1$ vars (`[x <= v]`) | `fd/<`, `fd/<=`, `fd/>`, `fd/>=`, `disjunctive`, `diffn`, `min-of`/`max-of`, single-var optimization | Pure SAT bounds propagation via unit/ternary clauses; grows linearly with $\|D\|$ |
| `:binary` | $\lceil \log_2(\text{hi} - \text{lo} + 1) \rceil$ vars | Large domains (e.g., `0..100000`), nonlinear `fd/*`, `fd/quot`, `fd/rem`, `fd/mod` | Logarithmic variable count; weaker propagation on equality globals |

When a small-domain variable participates in both equality and inequality constraints, the planner automatically creates **channeled `:direct` + `:order`** representations (`:direct+order` in `fd/stats`) so both kinds of constraints get strong propagation.

You can override the automatic planner per variable via an optional map passed to `fd/in` or `fd/in-all`:

```clojure
(fd/in :x 0 1000 {:encoding :binary})
(fd/in-all [:s1 :s2 :s3] 0 50 {:encoding :order})
(fd/in :color #{1 2 3 4} {:encoding :direct})
```

**When to override:**
- Force `{:encoding :binary}` on a moderate-domain variable that only participates in arithmetic or sums if `fd/stats` shows too many SAT variables or clauses.
- Force `{:encoding :order}` on a variable whose domain is slightly above the automatic order threshold if bounds propagation (`fd/<=`, `fd/disjunctive`, single-var `:minimize`) is critical.
- Force `{:encoding :direct}` on a variable involved in `all-different` or `table-in` if you want direct equality literals.

---

## 2. Optimization Strategy (`:opt-strategy`)

When solving with `:minimize` or `:maximize`, `:opt-strategy` controls how the solver searches for the optimum:

```clojure
(fd/solve constraints {:minimize cost-expr :opt-strategy :binary})
```

- **`:auto`** *(default)* — Picks automatically:
  1. **Pure-SAT binary search** (`:sat-order` or `:sat-binary` in `fd/stats`) when optimizing a single `:order` or `:binary` FD variable on a PB-free model — stays in MiniSat (`:solver :sat`) with zero PB constraints!
  2. **Binary PB search** (`:pb-binary`) when a PB objective's weight span is `> 64`.
  3. **Linear PB search** (`:pb-linear`) via Sat4j's `PseudoOptDecorator` when a PB objective's weight span is `<= 64`.
- **`:binary`** — Assumption-guarded binary search over the objective range ($O(\log \text{span})$ solver calls). Typically much faster than `:linear` when the objective spans hundreds or thousands of values.
- **`:linear`** — Linear descending/ascending search via Sat4j's `PseudoOptDecorator` (each step demands a strictly better objective than the previous incumbent). Can outperform `:binary` when the objective has a narrow span or improves in large jumps, and pairs well with `:allow-suboptimal? true` when you want monotonically improving incumbents under a timeout.

---

## 3. Graph Connectivity / Cycle Encoding (`:graph-encoding`)

Subgraph and cycle constraints (`fd/hcp`, `fd/connected`, `fd/path`, `fd/tree`, `fd/acyclic`, `fd/circuit`, `fd/subcircuit`) must prevent disconnected components or subtours. `:graph-encoding` in `fd/solve` / `fd/solutions` controls how connectivity is enforced:

```clojure
(fd/solve [(fd/hcp big-graph {:spanning true})] {:graph-encoding :lazy})
```

- **`:auto`** *(default)* — Uses `:eager` rank/distance variables for graphs with `<= 128` nodes, and switches to `:lazy` incremental subtour/cutset elimination for larger graphs (`> 128` nodes). For `fd/acyclic` specifically (where lazy cuts block individual cycles rather than cutsets, and eager binary ranks take only `O(|E| log n)` clauses), `:auto` stays `:eager` on larger sparse graphs while `|E| * ceil(log2 n) <= 8192` (e.g., grids up to ~400 nodes) before switching to `:lazy`.
- **`:eager`** — Encodes connectivity/single-cycle upfront using order- or binary-encoded rank/distance variables. Often faster on small-to-medium graphs (or dense graphs with tight side constraints) because Sat4j learns from connectivity conflicts immediately.
- **`:lazy`** — Uses a CEGAR (Counterexample-Guided Abstraction Refinement) loop: solves the degree/structural relaxation first, checks if the resulting subgraph is connected / a single cycle, and if not, adds targeted cutset clauses incrementally and re-solves (retaining all learned clauses). Dramatically smaller initial encodings on large sparse graphs (e.g., large grid Hamiltonian cycles or TSP instances).

You can inspect whether lazy cuts are active via `:lazy-graphs` in `fd/stats` and how many refinement rounds occurred via `:lazy-cut-rounds` in `(meta sol)`.

---

## 4. Phase Selection Strategy (`:strategy`)

Supported values for `:strategy` in the solver's options map:

- `:rsat` — RSAT phase saving (remembers each variable's last assigned truth value across backtracks; Sat4j's standard phase-saving strategy).
- `:negative` — Always try `false` first. Often helpful on sparse problems (e.g., selecting small subgraphs or assigning few variables to `true`) or when trying to keep variable values low.
- `:positive` — Always try `true` first. Useful when you want the solver to lean toward enabling variables or exploring denser solutions first.
- `:random` — Pick `true` or `false` randomly on each decision. Especially useful when a problem has many valid solutions and you want to **sample different/random solutions** across calls (for example, generating random Sudoku boards, mazes, or test instances) rather than getting the same deterministic solution every time.
- `:last-learned` — Prefer the polarity in which the variable appeared in the most recently learned conflict clause.
- `:rsat-learned` — Combines RSAT phase saving with `:last-learned` on conflict clauses.
- `:auto-erase` — Phase caching that periodically erases saved phases to avoid getting stuck in a poor region of the search space.
- Any `org.sat4j.minisat.core.IPhaseSelectionStrategy` instance for custom Java strategies.

In practice, you can leave `:strategy` unset for most problems — reach for `:random` when you want solution diversity, or experiment with `:negative`, `:positive`, `:rsat-learned`, or `:auto-erase` when tuning a particularly tough search problem.

---

## 5. Custom Sat4j Solver Engines (`:solver-fn`)

By default, `rolling-stones` dispatches to `org.sat4j.minisat.SolverFactory/newDefault` for pure-SAT models (`:solver :sat`) and `org.sat4j.pb.SolverFactory/newDefault` when PB constraints or a PB objective are present (`:solver :pb`).

You can plug in any alternative Sat4j 2.3.6 solver factory via `:solver-fn`:

```clojure
;; Pure-SAT problems: try Glucose 2.1 (often faster on structured/UNSAT problems)
(fd/solve constraints {:solver-fn #(org.sat4j.minisat.SolverFactory/newGlucose21)})

;; Heavy PB / knapsack / linear problems: try Cutting Planes or RoundingSat
(fd/solve constraints {:minimize obj
                       :solver-fn #(org.sat4j.pb.SolverFactory/newCuttingPlanes)})
(fd/solve constraints {:minimize obj
                       :solver-fn #(org.sat4j.pb.SolverFactory/newRoundingSat)})

;; Parallel portfolio (runs Resolution + CuttingPlanes concurrently)
(fd/solve constraints {:minimize obj
                       :solver-fn #(org.sat4j.pb.SolverFactory/newBoth)})
```

*(Note: `:solver-fn` must return an `IPBSolver` whenever `fd/stats` shows `:solver :pb`.)*

---

## 6. Modeling Tips for Speed

1. **Check `fd/stats` first:** If `:solver` is `:pb` when you expected pure SAT, look at `:pb-constraints` — sometimes rephrasing a single constraint (or using `fd/all-different`, `fd/count`, `fd/cardinality`, or single-variable `:minimize`) keeps the entire model in pure MiniSat (`:sat`), which is often an order of magnitude faster.
2. **Keep domains tight:** Tight initial bounds in `fd/in` shrink `:direct`/`:order` variable counts and tighten intermediate hoisted bounds for `fd/*`, `fd/abs`, and `fd/min-of`.
3. **Break symmetries:** If your model has interchangeable labels (colors, identical machines/bins) or symmetric rows/columns, adding `fd/value-precede-chain`, `fd/increasing`, or `fd/lex<=` can shrink UNSAT and optimization proof times by orders of magnitude.
4. **Prefer `fd/bool-all` + `at-most`/`at-least`/`exactly` for pure 0/1 subproblems:** Native Sat4j cardinality constraints are propagated directly without expanding linear sums.
