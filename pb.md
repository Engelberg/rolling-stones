# Pseudo-Boolean Engine (`rolling-stones.pb`)

`rolling-stones.pb` is the lower-level Pseudo-Boolean (0–1 linear integer) compilation and solver execution layer that powers `rolling-stones.core`, `rolling-stones.fd`, and `rolling-stones.bv`.

Most users do not need to call `rolling-stones.pb` directly:
- In `rolling-stones.core`, weighted maps on `at-most`, `at-least`, `exactly`, `:minimize`, and `:maximize` cover standard Pseudo-Boolean modeling with a cleaner Clojure interface.
- In `rolling-stones.fd`, full finite-domain arithmetic and `fd/scalar-product` automatically lower linear expressions to PB (or pure SAT) behind the scenes.

However, `rolling-stones.pb` is publicly available if you want direct access to `pb/<=`, `pb/>=`, `pb/=` (accepting either weighted maps `{lit coeff}` or `[coeff lit]` pair vectors), objective constant offsets, custom Sat4j PB solver factories, the [experimental compiler API](#experimental-compiler-api), or the protocols `IBooleanFormula`, `IGuardedPB`, and `IGuardedDirect`.

## Usage

```clojure
(require '[rolling-stones.core :as sat :refer [! NOT AND OR XOR IFF IMP IF-ELSE COND at-most at-least exactly]])
(require '[rolling-stones.pb :as pb])
```

Note that `rolling-stones.pb` defines `pb/<=`, `pb/>=`, and `pb/=` (excluding `clojure.core`'s versions), so always require it with an alias like `:as pb`.

## Pseudo-Boolean Constraints

A Pseudo-Boolean constraint has the form:

$$\sum_i c_i \cdot \ell_i \;\bowtie\; k \qquad (\bowtie \;\in\; \{\le, \ge, =\})$$

where each coefficient $c_i$ and right-hand side $k$ is an arbitrary-precision integer (Clojure `long`, `BigInt`, or `java.math.BigInteger`), and each $\ell_i$ is a Boolean literal (evaluating to `1` when satisfied and `0` when falsified).

- `(pb/<= terms rhs)` — $\sum c_i \ell_i \le \text{rhs}$
- `(pb/>= terms rhs)` — $\sum c_i \ell_i \ge \text{rhs}$
- `(pb/=  terms rhs)` — $\sum c_i \ell_i = \text{rhs}$

where `terms` may be either a weighted map `{lit1 c1, lit2 c2, ...}` or a sequence of `[coeff lit]` pairs `[[c1 l1] [c2 l2] ...]`.

**Important literal semantics:**
- In integer-level PB constraints, a negated literal like `-2` represents $\neg x_2$ (`1` when variable `2` is `false`, `0` when variable `2` is `true`). So `[5 -2]` adds `5` when variable `2` is `false`.
- To subtract `5` when variable `2` is `true`, put the minus sign on the **coefficient** instead: `[-5 2]`.
- Duplicate literals, complementary literals (`[3 1]` and `[2 -1]`), negative coefficients, and GCD tightening/contradictions (e.g., `2*x1 + 2*x2 = 3`) are normalized automatically.

### Integer-Level PB Solving (`pb/solve-pb`, `pb/solutions-pb`)

```clojure
;; 3*x1 + 5*(not x2) + 2*x3 <= 6
=> (pb/solutions-pb [(pb/<= [[3 1] [5 -2] [2 3]] 6)])
([-1 -2 -3] [-1 2 -3] [-1 2 3] [1 2 3] [1 2 -3])

;; 0-1 knapsack: weights [2 3 4 5], values [3 4 5 6], capacity 5
=> (let [sol (pb/solve-pb [(pb/<= [[2 1] [3 2] [4 3] [5 4]] 5)]
                          {:maximize [[3 1] [4 2] [5 3] [6 4]]})]
     [sol (select-keys (meta sol) [:objective :optimal? :solver])])
[[1 2 -3 -4] {:objective 7, :optimal? true, :solver :pb}]
```

### Symbolic PB & Formula Solving (`pb/solve-symbolic-pb`, `pb/solutions-symbolic-pb`)

In symbolic mode, literals can be arbitrary Clojure values, `(! v)` negations, or nested `rolling-stones.sat` formulas. `PBConstraint` participates in polarity-aware compilation:
- Top-level `(IMP guard (pb/<= ...))` and `(OR g1 g2 (pb/>= ...))` use **zero-Tseitin guarded PB** constraints (adding the guard literal directly with weight `rhs` rather than introducing an auxiliary variable).
- Nested PB constraints use **half-reification** when they appear in a single polarity (`:pos` or `:neg`) and full reification only when needed (`:both`, e.g., inside `IFF` or `XOR`).
- Normalized PB constraints whose coefficients all reduce to `1` automatically downgrade to pure SAT clauses or native cardinality constraints, keeping pure-SAT problems in pure-SAT mode (`:solver :sat`, dispatching to `org.sat4j.minisat.SolverFactory/newDefault` when using `:solver :sat4j`).

Objectives in `pb/solve-pb` and `pb/solve-symbolic-pb` accept a weighted map `{lit weight, ...}`, a sequence of `[coeff lit]` pairs `[[coeff lit] ...]`, or `{:terms ... :offset n}` (where `:terms` may also be a weighted map or pair sequence):

```clojure
;; Weighted-map 0-1 knapsack directly in rolling-stones.pb
=> (let [sol (pb/solve-symbolic-pb
               [(pb/<= {:tent 6, :stove 4, :bag 5, :camera 3} 12)]
               {:maximize {:tent 14, :stove 10, :bag 12, :camera 13}})]
     [sol (select-keys (meta sol) [:objective :optimal? :solver])])
[[(! :tent) :stove :bag :camera] {:objective 35, :optimal? true, :solver :pb}]

;; Structured objective with a constant :offset
=> (let [sol (pb/solve-symbolic-pb
               [(IMP :rush (pb/>= [[4 :a] [3 :b] [2 :c]] 5))
                :rush]
               {:minimize {:terms [[10 :a] [3 :b] [7 :c]] :offset 100}})]
     [sol (select-keys (meta sol) [:objective :optimal? :solver])])
[[:rush (! :a) :b :c] {:objective 110, :optimal? true, :solver :pb}]
```

### Incremental PB solving

Use `(sat/open-session pb/solve-pb model)` for integer clauses and `(sat/open-session pb/solve-symbolic-pb model)` for symbolic clauses. For symbolic formulas, pass `{:formula-mode? true}` when opening the session. Call [`rolling-stones.core/query-session`](AdvancedTopicsTuningDebugging.md#incremental-solving) with the session, a collection of temporary assumptions (`[]` for the base model) and an optional options map.

Use [`pb/backbone-pb` or `pb/backbone-symbolic-pb`](AdvancedTopicsTuningDebugging.md#forced-values-backbone) to find the literals shared by every solution. For an open session, use `rolling-stones.core/backbone-session` with a collection of temporary assumptions. Both direct model solves and session queries support [solution reports](AdvancedTopicsTuningDebugging.md#solution-reports).

To explain a contradiction, pass the model to a standalone feasibility solve. Request [`:return :unsat-core`](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores) with `#rs/model`, `#rs/track` or `rolling-stones.core/label`, or use `:return :unsat-core-all-constraints` to consider every top-level constraint.

### Solver Backends (`:solver` and `:solver-fn`)

By default, `rolling-stones.pb` uses the built-in `:neon` backend (`rolling-stones.sat/*default-solver*`). Pass `{:solver :sat4j}` (or bind `rolling-stones.sat/*default-solver*`) to use Sat4j 2.3.6 instead — which auto-dispatches to `org.sat4j.minisat.SolverFactory/newDefault` when no PB constraints or PB objective are present, and to `org.sat4j.pb.SolverFactory/newDefault` otherwise. The active backend is reported as `:engine` (`:neon`, `:sat4j`, or `:custom`) in solution metadata and `pb/ir-stats`. See [Solver Backend Selection](AdvancedTopicsTuningDebugging.md#4-solver-backend-selection-solver) for details. On `:neon`, you can also pass [`:threads`](AdvancedTopicsTuningDebugging.md#parallel-solving-threads) (`N` or `:auto`, defaulting to `1`) to enable opt-in multicore solving on harder problems.

You can also pass `:solver-fn` (mutually exclusive with `:solver`; a 0-arg function returning a Sat4j `ISolver` / `IPBSolver`) in any solver's options map to experiment with specialized Sat4j engines such as Cutting Planes, RoundingSat, Glucose21, or Sat4j's parallel portfolio (`ManyCore` / `newBoth`):

```clojure
=> (let [sol (pb/solve-symbolic-pb
               [(pb/>= [[4 :a] [3 :b] [2 :c]] 5)]
               {:minimize [[10 :a] [3 :b] [7 :c]]
                :solver-fn #(org.sat4j.pb.SolverFactory/newCuttingPlanes)})]
     [sol (select-keys (meta sol) [:objective :optimal? :solver :engine])])
[[(! :a) :b :c] {:objective 10, :optimal? true, :solver :custom, :engine :custom}]
```

*(Note: when passing a custom `:solver-fn` for a problem with PB constraints or a PB objective, make sure the factory returns an `org.sat4j.pb.IPBSolver`.)*

---

## Pseudo-Boolean API Summary

* Constraint Constructors & Predicates
  + `<=`, `>=`, `=` — construct a `PBConstraint` over `{lit coeff, ...}` or `[[coeff lit] ...]` and integer `rhs`
  + `pb-constraint?` — predicate for `PBConstraint`
  + `aux-var?` — predicate for compiler-introduced auxiliary variables
* High-Level PB Solvers
  + `solve-pb`, `solutions-pb` — integer-level CNF / cardinality / PB solving & optimization
  + `solve-symbolic-pb`, `solutions-symbolic-pb` — symbolic CNF / formula / cardinality / PB solving & optimization (accepts `:formula-mode? true|false`)
* Extensibility Protocols (used by `rolling-stones.fd` and `rolling-stones.bv`)
  + `IBooleanFormula` (`post-formula`, `reify-formula`)
  + `IGuardedPB` (`single-pb-ineq?`, `as-norm-ge`)

### Experimental compiler API

The functions below, the compilation context, and the symbolic and integer intermediate representations (IR) may change between minor releases. The constraint constructors and high-level solvers above remain stable.

* Compilation and IR
  + `compile-symbolic-pb` — polarity-aware compilation of symbolic items into `{:clauses :cards :pbs :user-bools :unsat?}`
  + `compiled->int-ir` — maps compiled symbolic structures to an integer-level IR with `:sym->int` / `:int->lit` transforms
  + `solve-ir`, `solutions-ir` — execute the solver directly on an integer-level IR
  + `ir-stats` — compute compiled solver statistics from an IR without invoking the solver
* Compilation context and helpers
  + `make-compile-ctx`, `make-int-compile-ctx`, `finalize-ctx`, `finalize-int-ir`, `ctx-unsat!`, `ctx-unsat?`, `fresh-aux!`, `record-user-bool!`
  + `emit-clause!`, `emit-card!`, `emit-xor!`, `emit-pb-ge!`, `emit-guarded-pb-ge!`, `reify-norm-pb-ge!`
  + `normalize-linear-expr`, `normalize-ge`, `normalize-le`, `normalize-pb-constraint`, `flip-polarity`
