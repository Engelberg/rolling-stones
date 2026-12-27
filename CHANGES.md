# Rolling Stones Change Log

## 2.1.0

* Added Rolling Stones' built-in Java hybrid SAT/Cardinality/Pseudo-Boolean/GF(2)-XOR/Lookahead/Bitsliced-Circuit solver (`:neon`) as the default backend, with [`:solver`](AdvancedTopicsTuningDebugging.md#4-solver-backend-selection-solver) (`:neon` or `:sat4j`) on all solvers and `open-session` calls — plus the dynamic var `rolling-stones.sat/*default-solver*` — so Sat4j 2.3.6 remains available on demand.
* Added opt-in multicore solving on `:neon` via [`:threads`](AdvancedTopicsTuningDebugging.md#parallel-solving-threads) (positive integer `N` or `:auto`, defaulting to `1`) across all solvers and `open-session` calls, combining delayed cooperative CDCL portfolio search, parallel Lookahead cube-and-conquer, and parallel 64-wide bitsliced circuit evaluation.
* Added `:engine` (`:neon`, `:sat4j`, or `:custom`) to solver metadata, `stats`, and `:solution-report` maps while preserving existing `:solver` (`:sat`, `:pb`, `:custom`, or `:unsat`) values.
* Optimized Clojure-to-solver compilation with single-pass integer-first `IntClauseStore` emission (eliminating the symbolic-to-integer clause remapping pass), native `XOR`/`IFF` parity chain lowering, `rolling-stones.bv` expression DAG memoization and canonical gate CSE, FD automaton caching and fast desugaring passthrough, and zero-auxiliary-variable direct encodings for 2-column `fd/table-in` (GAC) and deterministic `fd/regular` (DFA) / 3-column functional tables.

## 2.0.1

* Added expression forms for `fd/nvalue` (`(fd/nvalue exprs)`) and `fd/count` (`(fd/count exprs val)`) alongside their existing relational arities, so both can be used directly inside arithmetic expressions, inequalities, reified Boolean formulas, and `:minimize`/`:maximize` objectives.

## 2.0.0

* Added [incremental solving](AdvancedTopicsTuningDebugging.md#incremental-solving) across the SAT, PB, FD and BV solvers. Pass the usual solve function and model to `rolling-stones.core/open-session`, for example `(sat/open-session fd/solve model)`. Use `rolling-stones.core/query-session` to test temporary assumptions. Single-solution calls support [`:return :solution-report`](AdvancedTopicsTuningDebugging.md#solution-reports).
* Added [`:return :unsat-core`](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores) to explain contradictions. Track a literal model vector with `#rs/model`, mark individual constraints with `#rs/track`, or name them with `rolling-stones.core/label`. Use `rolling-stones.core/print-core` to display a report. The core includes `:completed-shrinking?` to indicate whether shrinking finished before timeout.
* Use `:return :unsat-core-all-constraints` to consider every top-level constraint during shrinking. Declarations stay fixed. Untagged constraints appear with their zero-based model index and evaluated value.
* Set `:return` on `open-session` to choose the default for `query-session`. Individual queries can override it. Opening with either core mode retains the model and allows both modes on queries. Otherwise, `:return :unsat-core` shrinks only the assumptions and treats the entire model as fixed. `:unsat-core-all-constraints` requires a retained model.
* After proving a model unsatisfiable, the shrinker reuses a temporary solver to test groups of constraints under assumptions. It recompiles subsets when a constraint cannot be switched off safely. All checks share the solve's timeout.
* Added [backbone functions](AdvancedTopicsTuningDebugging.md#forced-values-backbone) to find the assignments shared by every solution. Use `rolling-stones.core/backbone-session` with any open session. Backbone searches default to random branching. Optional `:vars` and `:sample` control which variables to check and how many extra samples to try first. Use `:return :solution-report` for a full solution and the forced assignments in `:fixed`.

* Major upgrade adding finite-domain constraint programming (`rolling-stones.fd`), fixed-width bitvectors (`rolling-stones.bv`), and a Pseudo-Boolean compilation engine (`rolling-stones.pb`).
* SAT solvers (`rolling-stones.core`) now support weighted maps on `at-most`, `at-least`, `exactly`, `:minimize`/`:maximize` optimization (including optimal solution enumeration), nested/reified cardinality and PB constraints, `IF-ELSE`/`COND` builders, `:timeout-on-conflicts`, `:allow-suboptimal?`, and phase selection `:strategy` options.
* Much of the shared formula/constraint data model moved to `rolling-stones.sat`, while `rolling-stones.core` remains the primary API for SAT solving.

### Migration from 1.0.3

* **`rolling-stones.core/*timeout-on-conflicts*` moved:** The dynamic var now lives at `rolling-stones.sat/*timeout-on-conflicts*`. Prefer the per-call `:timeout-on-conflicts` solver option (e.g., `(sat/solve clauses {:timeout-on-conflicts 1000})`), which is mutually exclusive with `:timeout`.
* **Removed low-level CNF conversion APIs:** `CNF`, `encode-cnf`, `formula->cnf`, and `encode-constraint` were removed from `rolling-stones.core` when the Tseitin encoder was replaced by the polarity-aware compilation pipeline in `rolling-stones.pb`. For programmatic compilation or custom Boolean constraints, use `rolling-stones.pb/IBooleanFormula` (`post-formula`, `reify-formula`), `rolling-stones.pb/compile-symbolic-pb`, and `rolling-stones.pb/compiled->int-ir`.
* **Record classes and constructors moved to `rolling-stones.sat`:** `Constraint`, `Not`, `And`, `Or`, `Xor`, `Imp`, and `Iff` (along with their `->Record` / `map->Record` constructors and JVM classes `rolling_stones.sat.*`) are now defined in `rolling-stones.sat` rather than `rolling-stones.core`. Update any direct `:import`s, constructor calls, `instance?`/`type` checks, or persisted EDN record literals (e.g., `#rolling_stones.core.Not{...}` -> `#rolling_stones.sat.Not{...}`). Prefer the public constructors (`!`, `NOT`, `AND`, `OR`, `XOR`, `IMP`, `IFF`, `at-most`, `at-least`, `exactly`) and predicates (`not?`, `and?`, `or?`, `xor?`, `imp?`, `iff?`, `formula?`, `constraint?`) in `rolling-stones.core`.
* **`temporary?` semantics:** `rolling-stones.core/temporary?` now identifies compiler-generated auxiliary variables (`AuxVar`) rather than symbols whose name begins with `"temp"`, so user variables such as `'temperature` are no longer filtered from solutions.
* **Symbolic CNF variable names.** In 1.0.3, `solve-symbolic-cnf` and `solutions-symbolic-cnf` accepted `true`, `false`, and `nil` as variable names. In 2.0, `true` and `false` are Boolean constants and `nil` is invalid as a literal. If your variable names can include these values, wrap them in tagged vectors such as `[:flag false]`. For example, `[[false]]` is now unsatisfiable, while `[[[:flag false]]]` asserts that the variable `[:flag false]` is true.

## 1.0.3

* Added exclusion for abs to prevent warning on new version of Clojure which has abs in core.

## 1.0.2

* Updated to use version 2.3.6 of SAT4J
* Fixed memory leak that occurred when no timeout is set
* Added note to README that when timeout is set (in milliseconds), solver can't be garbage collected until timeout is reached.
* Added `*timeout-on-conflicts*` dynamic variable to control whether timeout integer is interpreted as number of conflicts instead of milliseconds.

## 1.0.1

### Bugfixes

* Fixed bug in `and?`

## 1.0.0 - Initial Release

