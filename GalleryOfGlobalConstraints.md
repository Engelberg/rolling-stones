# A Gallery of Global Constraints

rolling-stones/fd comes with a number of useful constraints that operate efficiently on multiple variables at once. In constraint programming lingo, these are called "global constraints". Let's tour them by category, starting with distinctness and counting constraints.

---

### Distinctness & Counting

#### all-different

```
-------------------------
rolling-stones.fd/all-different
([exprs])
  Global constraint: all FD variables/expressions in exprs take pairwise distinct values.
```

As the name suggests, `all-different` takes a collection of expressions (which can be variables or more complex expressions) and ensures that all of them take on different values from one another.

**Good for:** Latin squares, Sudoku, N-Queens (using `all-different` on columns and diagonals like `(fd/+ :q_i i)`), cryptarithmetic (`SEND + MORE = MONEY`), assignment problems, and scheduling where every item needs a distinct slot.

```clojure
=> (fd/solutions [(fd/in-all [:a :b :c] 1 3) (fd/all-different [:a :b :c])])
({:a 3, :b 2, :c 1}
 {:a 2, :b 3, :c 1}
 {:a 3, :b 1, :c 2}
 {:a 2, :b 1, :c 3}
 {:a 1, :b 2, :c 3}
 {:a 1, :b 3, :c 2})
```

Using `fd/all-different` is more efficient than writing out every pairwise disequality constraint (e.g., `[(fd/!= :a :b) (fd/!= :a :c) ...]`). [Sudoku puzzles are a classic illustration of how the all-different constraint can be employed.](test/rolling_stones/sudoku.clj)

#### all-different-except-0

```
-------------------------
rolling-stones.fd/all-different-except-0
([exprs])
  Global constraint: all non-zero values among exprs are pairwise distinct (0 may repeat).
```

Like `all-different`, except the value `0` is exempt and may appear any number of times.

**Good for:** Optional assignment problems where `0` represents "unassigned", "empty", or "off duty" (e.g., assigning a subset of tasks to unique rooms, or placing pieces on a board where `0` is an empty square).

```clojure
;; Assign 4 tasks to rooms 1 and 2 (0 = unassigned); schedule as many tasks as possible
=> (fd/solve [(fd/in-all [:t1 :t2 :t3 :t4] 0 2)
              (fd/all-different-except-0 [:t1 :t2 :t3 :t4])]
             {:maximize (fd/+ (fd/> :t1 0) (fd/> :t2 0) (fd/> :t3 0) (fd/> :t4 0))})
{:t1 2, :t2 1, :t3 0, :t4 0}
```

Rooms `1` and `2` are each assigned to a single task, while `0` (unassigned) is allowed to repeat for `:t3` and `:t4`.

#### nvalue

```
-------------------------
rolling-stones.fd/nvalue
([exprs] [exprs cnt])
  Number of distinct integer values taken by `exprs`.
   - 1-arg `(fd/nvalue exprs)`: FD expression equal to the number of distinct values in `exprs`
     (usable in arithmetic, inequalities, objectives, and reified formulas).
   - 2-arg `(fd/nvalue exprs cnt)`: global constraint asserting that the number of distinct
     values equals `cnt`.
   `cnt` may be an integer constant or FD variable/expression.
```

Counts the number of *distinct* values appearing across `exprs`. Use the 1-arg form `(fd/nvalue exprs)` as an FD expression directly inside relations (`fd/=`, `fd/<=`, `fd/>=`), arithmetic, reified formulas, or `:minimize`/`:maximize` objectives, or use the 2-arg relational shorthand `(fd/nvalue exprs cnt)` to assert equality with `cnt`.

**Good for:** Graph coloring (minimizing the number of colors used), bin/machine minimization ("use as few distinct servers or time slots as possible"), and diversity constraints ("at least 3 different categories must be represented").

```clojure
;; Minimize the number of distinct colors used directly as an objective expression
=> (fd/solve [(fd/in-all [:a :b :c :d] 1 5)
              (fd/!= :a :b) (fd/!= :b :c) (fd/!= :a :c)]
             {:minimize (fd/nvalue [:a :b :c :d])})
{:a 3, :b 5, :c 4, :d 3}

;; Or use the 2-arg relational form to bind the count to a variable/constant
=> (fd/solve [(fd/in-all [:a :b :c :d] 1 5)
              (fd/in :k 1 5)
              (fd/!= :a :b) (fd/!= :b :c) (fd/!= :a :c)
              (fd/nvalue [:a :b :c :d] :k)]
             {:minimize :k})
{:a 3, :b 5, :c 2, :d 3, :k 3}
```

#### count

```
-------------------------
rolling-stones.fd/count
([exprs val] [exprs val cnt])
  Count occurrences of `val` in `exprs`.
   - 2-arg `(fd/count exprs val)`: FD expression equal to the number of elements in `exprs`
     equal to `val` (usable in arithmetic, inequalities, objectives, and reified formulas).
   - 3-arg `(fd/count exprs val cnt)`: global constraint asserting that the count equals `cnt`.
   `val` and `cnt` may be integer constants or FD variables/expressions.
```

Counts how many elements in `exprs` take the value `val`. Use the 2-arg form `(fd/count exprs val)` as an FD expression inside relations (`fd/<=`, `fd/>=`, `fd/=`), arithmetic, reified formulas, or `:minimize`/`:maximize` objectives, or use the 3-arg relational form `(fd/count exprs val cnt)` to assert equality with `cnt`. Both `val` and `cnt` can be constants or FD variables/expressions, and both forms can be reified inside logical formulas.

**Good for:** Shift rostering ("each nurse works at most 3 night shifts"), Mastermind/code-breaking clues, quota constraints, and self-referential puzzles (e.g., magic series where `x[i]` equals the count of `i` in `x`).

```clojure
;; 2-arg expression form inside an inequality (1 must occur at least twice)
=> (fd/solutions [(fd/in-all [:a :b :c] 1 2)
                  (fd/>= (fd/count [:a :b :c] 1) 2)])
({:a 1, :b 1, :c 1}
 {:a 1, :b 2, :c 1}
 {:a 1, :b 1, :c 2}
 {:a 2, :b 1, :c 1})

;; 3-arg relational form (1 must occur exactly twice)
=> (fd/solutions [(fd/in-all [:a :b :c] 1 2)
                  (fd/count [:a :b :c] 1 2)])
({:a 1, :b 2, :c 1}
 {:a 1, :b 1, :c 2}
 {:a 2, :b 1, :c 1})
```

#### cardinality

```
-------------------------
rolling-stones.fd/cardinality
([exprs val-counts] [exprs val-counts opts])
  Cardinality constraint (GCC).
   val-counts is a map {val count-expr ...} or sequence of [val count-expr] pairs.
   Optional opts map supports {:closed true} to forbid values outside val-counts.
```

The Global Cardinality Constraint (GCC) generalizes `count` to constrain the occurrence counts of *multiple* values at once. Each count can be an integer constant or an FD variable (letting you bound counts like `(fd/in :c1 2 4)`). Passing `{:closed true}` forbids any value not listed as a key in `val-counts`.

**Good for:** Workforce/shift rostering ("each day needs 2 morning, 2 evening, and 1 night staff"), balanced team/classroom allocation, histogram matching, and distribution puzzles.

```clojure
=> (fd/solve [(fd/in-all [:a :b :c :d :e] 1 3)
              (fd/cardinality [:a :b :c :d :e] {1 2, 2 2, 3 1})])
{:a 2, :b 2, :c 1, :d 1, :e 3}
```

#### sliding-sum

```
-------------------------
rolling-stones.fd/sliding-sum
([lo hi window-len exprs])
  Sliding window sum constraint: every contiguous subsequence of length `window-len`
   in `exprs` sums to at least `lo` and at most `hi` (reifiable).
```

Enforces that the sum of every contiguous window of length `window-len` inside `exprs` lies in `[lo, hi]`.

**Good for:** Nurse and employee rostering ("in any 4 consecutive days, work at least 1 and at most 2 days"), rate limiting, inventory smoothing, and rolling-window budget or workload caps.

```clojure
;; 6 days (0 = off, 1 = work): in every 4-day window work 1..2 days, 3 days total
=> (fd/solve [(fd/in-all [:d1 :d2 :d3 :d4 :d5 :d6] 0 1)
              (fd/sliding-sum 1 2 4 [:d1 :d2 :d3 :d4 :d5 :d6])
              (fd/= (fd/sum [:d1 :d2 :d3 :d4 :d5 :d6]) 3)])
{:d1 0, :d2 1, :d3 0, :d4 0, :d5 1, :d6 1}
```

---

### Membership, Lookup & Tables

#### member

```
-------------------------
rolling-stones.fd/member
([expr vals])
  Membership constraint: expr takes a value in vals (reifiable).
```

Constrains an FD variable or compound expression `expr` to take one of the integer values in `vals`. Because `member` is reifiable, you can use it inside `IMP`, `OR`, `NOT`, etc.

**Good for:** Restricting the result of a calculation to a discrete set of valid values, conditional domain restrictions (e.g., `(IMP :weekend (fd/member :shift #{0 3}))`), and disallowed-value filtering via `(NOT (fd/member ...))`.

```clojure
=> (fd/solutions [(fd/in :x 1 6)
                  (fd/in :y 1 6)
                  (fd/member (fd/+ :x :y) #{3 11})])
({:x 6, :y 5} {:x 5, :y 6} {:x 2, :y 1} {:x 1, :y 2})
```

#### element & nth

```
-------------------------
rolling-stones.fd/element
([idx coll val] [idx coll val opts])
  Element constraint: coll[idx] = val.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
   coll may contain integer constants and/or FD variables/expressions.
-------------------------
rolling-stones.fd/nth
([coll idx] [coll idx opts])
  Expression-valued element lookup: evaluates to `coll[idx]`.
   Usable directly inside relations, arithmetic, and optimization objectives.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
   `coll` may contain integer constants and/or FD variables/expressions.
```

Both perform variable-indexed lookup into a sequence `coll` (of integer constants, FD variables, or expressions): `element` is a relational constraint asserting `coll[idx] = val`, whereas `nth` returns an expression you can nest directly inside `fd/+`, `fd/=`, or `:minimize`/`:maximize`. Both use 0-based indexing by default (pass `{:base 1}` for 1-based). When `fd/nth` appears inside a guarded Boolean formula such as `(IMP (fd/= :x 0) (fd/= (fd/nth [5] :x) 5))`, its in-bounds requirement is scoped to the enclosing atomic relation so out-of-bounds indices are safely guarded.

**Good for:** Distance/cost matrix lookups in routing and TSP, mapping chosen options to prices or weights, dynamic array indexing, and warehouse/facility location problems.

```clojure
;; Relational form: pick an item whose price from the lookup table is <= 30
=> (fd/solve [(fd/in :item 0 3)
              (fd/in :cost 0 100)
              (fd/element :item [15 40 25 60] :cost)
              (fd/<= :cost 30)])
{:item 2, :cost 25}

;; Expression form: pick two distinct items whose prices sum to 65
=> (fd/solve [(fd/in :a 0 3)
              (fd/in :b 0 3)
              (fd/!= :a :b)
              (fd/= (fd/+ (fd/nth [15 40 25 60] :a)
                          (fd/nth [15 40 25 60] :b))
                    65)])
{:a 2, :b 1}
```

#### assignment

```
-------------------------
rolling-stones.fd/assignment
([xs ys] [xs ys opts])
  Inverse permutation / channeling constraint: `xs[i] = j <=> ys[j] = i` (for 0-based indices).
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
```

Channels two equal-length vectors of FD variables so that they represent inverse permutations of each other: `xs[i] = j` if and only if `ys[j] = i` (which also implies both `xs` and `ys` are `all-different`).

**Good for:** Dual-viewpoint modeling in permutation and matching problems — for instance, tracking both "which job worker `i` does" (`xs`) and "which worker is assigned to job `j`" (`ys`), or both "which value is in position `i`" and "where value `j` is located" in ordering puzzles.

```clojure
;; 3 workers (:w0..:w2) matched 1-to-1 with 3 jobs (:j0..:j2)
;; Worker 0 gets job 2, and job 1 cannot go to worker 1
=> (fd/solve [(fd/in-all [:w0 :w1 :w2] 0 2)
              (fd/in-all [:j0 :j1 :j2] 0 2)
              (fd/assignment [:w0 :w1 :w2] [:j0 :j1 :j2])
              (fd/= :w0 2)
              (fd/!= :j1 1)])
{:w0 2, :w1 0, :w2 1, :j0 1, :j1 2, :j2 0}
```

#### table-in & table-notin

```
-------------------------
rolling-stones.fd/table-in
([exprs tuples])
  Extensional positive table constraint: the tuple of values assigned to exprs
   must be one of tuples (collection of integer vectors).
-------------------------
rolling-stones.fd/table-notin
([exprs tuples])
  Extensional negative table constraint: the tuple of values assigned to exprs
   must NOT be any of tuples (collection of integer vectors).
```

Extensional constraints that directly specify the exact list of allowed (`table-in`) or forbidden (`table-notin`) value combinations for a tuple of FD expressions.

**Good for:** Arbitrary business rules that don't have a neat algebraic formula — product configuration compatibility matrices, tiered pricing/tax tables, valid state transitions, and crossword/word-list constraints.

```clojure
;; Only specific [size color] combinations are in stock
=> (fd/solutions [(fd/in :size 1 3)
                  (fd/in :color 1 3)
                  (fd/table-in [:size :color] [[1 1] [1 2] [2 3] [3 3]])])
({:size 1, :color 2} {:size 2, :color 3} {:size 3, :color 3} {:size 1, :color 1})

;; Forbid specific [x y] combinations
=> (fd/solutions [(fd/in :x 1 2)
                  (fd/in :y 1 2)
                  (fd/table-notin [:x :y] [[1 2] [2 1]])])
({:x 1, :y 1} {:x 2, :y 2})
```

---

### Ordering & Symmetry Breaking

Many combinatorial problems have huge families of equivalent solutions (relabeling colors, swapping identical bins, permuting matrix rows). Symmetry-breaking constraints let you prune equivalent solutions so the solver proves optimality or unsatisfiability dramatically faster.

#### increasing, increasing-strict, decreasing & decreasing-strict

```
-------------------------
rolling-stones.fd/increasing
([exprs])
  Ordering constraint: e_0 <= e_1 <= ... <= e_{n-1} (reifiable).
-------------------------
rolling-stones.fd/increasing-strict
([exprs])
  Strict ordering constraint: e_0 < e_1 < ... < e_{n-1} (reifiable).
-------------------------
rolling-stones.fd/decreasing
([exprs])
  Ordering constraint: e_0 >= e_1 >= ... >= e_{n-1} (reifiable).
-------------------------
rolling-stones.fd/decreasing-strict
([exprs])
  Strict ordering constraint: e_0 > e_1 > ... > e_{n-1} (reifiable).
```

Enforce non-decreasing, strictly increasing, non-increasing, or strictly decreasing order across a sequence of FD expressions. All four are reifiable.

**Good for:** Chronological task/milestone sequences, Golomb rulers, breaking symmetry among indistinguishable items or bins (forcing chosen items or bin loads into sorted order), and monotone puzzle constraints.

```clojure
=> (fd/solutions [(fd/in-all [:a :b :c] 1 4)
                  (fd/increasing-strict [:a :b :c])])
({:a 2, :b 3, :c 4}
 {:a 1, :b 3, :c 4}
 {:a 1, :b 2, :c 4}
 {:a 1, :b 2, :c 3})
```

#### lex<= & lex<

```
-------------------------
rolling-stones.fd/lex<=
([xs ys])
  Lexicographic constraint: vector xs is lexicographically <= vector ys (negatable).
-------------------------
rolling-stones.fd/lex<
([xs ys])
  Strict lexicographic constraint: vector xs is lexicographically < vector ys (negatable).
```

Compare two equal-length vectors of FD expressions dictionary-style: at the first index `i` where `xs[i] != ys[i]`, `xs[i] < ys[i]` must hold (and `lex<` forbids the two vectors from being completely equal).

**Good for:** Breaking row and column symmetry in 2D matrix models — sports league scheduling, Balanced Incomplete Block Designs (BIBD), social golfer problems, and timetable grids where swapping two rows or columns produces an identical schedule.

```clojure
=> (fd/solutions [(fd/in-all [:a1 :a2 :b1 :b2] 0 1)
                  (fd/= (fd/+ :a1 :a2) 1)
                  (fd/= (fd/+ :b1 :b2) 1)
                  (fd/lex< [:a1 :a2] [:b1 :b2])])
({:a1 0, :a2 1, :b1 1, :b2 0})
```

#### value-precede & value-precede-chain

```
-------------------------
rolling-stones.fd/value-precede
([s t exprs])
  Value symmetry-breaking constraint: if integer `t` appears in `exprs`, then integer `s`
   must appear at a strictly smaller index than the first occurrence of `t`.
-------------------------
rolling-stones.fd/value-precede-chain
([vals exprs])
  Value symmetry-breaking chain: the first occurrences of values in `vals` appearing in `exprs`
   must follow the order of `vals` (eliminates k! value symmetries).
```

Enforce canonical first-appearance ordering among interchangeable values. `value-precede` ensures `s` appears before `t` (if `t` appears at all), and `value-precede-chain` chains this across a list of values `[v1 v2 ... vk]`, eliminating all `k!` relabeling symmetries.

**Good for:** Graph coloring (so colors `1, 2, 3, ...` are introduced in canonical order rather than exploring all `k!` color permutations), bin packing with identical bins, and partitioning items into unlabeled groups.

```clojure
;; Without symmetry breaking there are 6 permutations; value-precede-chain leaves 1 canonical one
=> (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                  (fd/all-different [:a :b :c])
                  (fd/value-precede-chain [1 2 3] [:a :b :c])])
({:a 1, :b 2, :c 3})
```

---

### Weighted Sums & Aggregation Expressions

These constructors produce FD *expressions* that can be nested inside `fd/=`, `fd/<=`, other arithmetic expressions, and `:minimize`/`:maximize` objectives.

#### sum & scalar-product

```
-------------------------
rolling-stones.fd/sum
([exprs])
  Sum of a collection of FD expressions / integers.
-------------------------
rolling-stones.fd/scalar-product
([weighted-exprs] [coeffs exprs])
  Weighted sum sum(c_i * expr_i) for constant integer coeffs and FD expressions.
   Arities:
     (fd/scalar-product {e1 c1, e2 c2, ...})    ; weighted map {expr integer-weight}
     (fd/scalar-product [[c1 e1] [c2 e2] ...])  ; paired [integer-coeff expr] terms
     (fd/scalar-product coeffs exprs)           ; parallel sequences of integer coeffs and exprs
```

`sum` adds a collection of FD expressions; `scalar-product` computes a constant-weighted linear combination, accepting a `{expr weight}` map (matching `sat/at-most` & friends), a sequence of `[coeff expr]` pairs, or parallel `coeffs` and `exprs` sequences.

**Good for:** Knapsack and integer linear programming (ILP) models, diet/blending problems, portfolio/budget allocation, weighted graph objectives, and cryptarithmetic place-value equations.

```clojure
;; Integer knapsack: maximize value subject to total weight <= 12
=> (fd/solve [(fd/in-all [:apples :bananas :cherries] 0 5)
              (fd/<= (fd/scalar-product {:apples 2, :bananas 3, :cherries 5}) 12)]
             {:maximize (fd/scalar-product {:apples 3, :bananas 5, :cherries 9})})
{:apples 1, :bananas 0, :cherries 2}
```

To accommodate different modeling styles, `fd/scalar-product` can accept its coefficient in three different ways. These all mean exactly the same thing (`3*apples + 5*bananas + 9*cherries`):

- `(fd/scalar-product {:apples 3, :bananas 5, :cherries 9})`
- `(fd/scalar-product [[3 :apples] [5 :bananas] [9 :cherries]])`
- `(fd/scalar-product [3 5 9] [:apples :bananas :cherries])`

Recall that the core namespace :minimize/:maximize keywords can take a weighted map, but fd's :minimize/:maximize keywords require a single expression. `scalar-product` is a convenient way to convert a weighted map into an expression so it can be a target for optimization in fd. Compare:

- `(sat/solve-symbolic-formula ... {:minimize {:x 2, :y 3, :z 5}})` 
- `(fd/solve ... {:minimize (fd/scalar-product {:x 2, :y 3, :z 5})})`

#### min-of, max-of & abs

```
-------------------------
rolling-stones.fd/min-of
([exprs] [a b & more])
  Minimum of a non-empty collection of FD expressions (or 2+ expression arguments).
   Produces an FD expression usable inside relations, arithmetic, and objectives.
-------------------------
rolling-stones.fd/max-of
([exprs] [a b & more])
  Maximum of a non-empty collection of FD expressions (or 2+ expression arguments).
   Produces an FD expression usable inside relations, arithmetic, and objectives.
-------------------------
rolling-stones.fd/abs
([expr])
  Absolute value |expr| of an FD expression.
   Produces an FD expression usable inside relations, arithmetic, and objectives.
```

Compute the minimum, maximum, or absolute value of FD expressions.

**Good for:** Minimizing makespan (`{:minimize (fd/max-of end1 end2 ...)}`), bottleneck/minimax objectives, Manhattan distance (`(fd/+ (fd/abs (fd/- :x1 :x2)) (fd/abs (fd/- :y1 :y2)))`), and bounding deviation from a target value.

```clojure
;; Point at Manhattan distance 2 from (3, 7) that maximizes max(x, y)
=> (fd/solve [(fd/in-all [:x :y] 1 10)
              (fd/= (fd/+ (fd/abs (fd/- :x 3)) (fd/abs (fd/- :y 7))) 2)]
             {:maximize (fd/max-of :x :y)})
{:x 3, :y 9}
```

#### argmax & argmin

```
-------------------------
rolling-stones.fd/argmax
([exprs] [exprs opts])
  Expression-valued index of the first maximum element in `exprs`.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
-------------------------
rolling-stones.fd/argmin
([exprs] [exprs opts])
  Expression-valued index of the first minimum element in `exprs`.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
```

Return an FD expression equal to the index of the maximum (`argmax`) or minimum (`argmin`) element in `exprs`, breaking ties in favor of the smallest index. Pass `{:base 1}` for 1-based indexing.

**Good for:** Modeling winner/selection rules ("the candidate with the highest score wins"), identifying the bottleneck machine or earliest-finishing task, and argmax-based decision logic.

```clojure
=> (fd/solve [(fd/in-all [:a :b :c] 1 5)
              (fd/in :winner 0 2)
              (fd/all-different [:a :b :c])
              (fd/= :winner (fd/argmax [:a :b :c]))
              (fd/= :winner 1)])
{:a 2, :b 3, :c 1, :winner 1}
```

---

### Scheduling & 2D Packing

#### disjunctive

```
-------------------------
rolling-stones.fd/disjunctive
([starts durations])
  1D non-overlapping scheduling constraint: tasks with start times `starts` and
   `durations` do not overlap on a unary resource (zero-duration tasks do not overlap).
```

Ensures that a set of tasks (given by their start-time expressions and durations) never overlap in time on a single exclusive resource — for every pair of tasks `i` and `j`, either task `i` finishes before task `j` starts (`starts[i] + durations[i] <= starts[j]`) or vice versa.

**Good for:** Single-machine scheduling, job-shop scheduling (one `disjunctive` per machine), meeting-room booking, and 1D interval packing.

```clojure
;; Schedule 3 tasks (durations 3, 2, 4) on one machine with task 1 before task 3, minimizing makespan
;; :s1, :s2, :s3 represent the start times of the three tasks
=> (fd/solve [(fd/in-all [:s1 :s2 :s3] 0 10)
              (fd/disjunctive [:s1 :s2 :s3] [3 2 4])
              (fd/< :s1 :s3)]
             {:minimize (fd/max-of (fd/+ :s1 3) (fd/+ :s2 2) (fd/+ :s3 4))})
{:s1 2, :s2 0, :s3 5}
```

#### cumulative

```
-------------------------
rolling-stones.fd/cumulative
([starts durations resources capacity])
  Cumulative resource scheduling constraint: at every time instant t, the sum of
   non-negative `resources` of tasks running at time t (starts[i] <= t < starts[i] + durations[i],
   with non-negative `durations`) does not exceed non-negative `capacity`.
```

Generalizes `disjunctive` to a shared renewable resource with total capacity `capacity` (e.g., crew size, power budget, CPU cores). Tasks *may* overlap as long as the sum of `resources[i]` of all simultaneously active tasks never exceeds `capacity`. Durations, resource demands, and capacity must be non-negative (`>= 0`; start times may be any signed integer).

**Good for:** Resource-Constrained Project Scheduling (RCPSP), parallel compute/cluster job scheduling, power/bandwidth-capped task planning, and workforce scheduling where multiple tasks share a pool of workers.

```clojure
;; 3 tasks (durations [3 2 2], crew needed [2 2 1]) sharing a crew of 3; minimize makespan
=> (fd/solve [(fd/in-all [:s1 :s2 :s3] 0 6)
              (fd/cumulative [:s1 :s2 :s3] [3 2 2] [2 2 1] 3)]
             {:minimize (fd/max-of (fd/+ :s1 3) (fd/+ :s2 2) (fd/+ :s3 2))})
{:s1 0, :s2 3, :s3 2}
```

Notice tasks 1 and 3 overlap at `t = 2` (total crew `2 + 1 = 3 <= 3`), and tasks 2 and 3 overlap at `t = 3` (total crew `2 + 1 = 3 <= 3`), finishing in 5 time units instead of 7!

#### diffn

```
-------------------------
rolling-stones.fd/diffn
([rects] [xs ys dxs dys])
  2D non-overlapping rectangles constraint.
   Arities:
     (fd/diffn xs ys dxs dys)  ; parallel sequences of origins and sizes
     (fd/diffn rects)          ; sequence of [x y dx dy] tuples
```

Ensures that a set of axis-aligned 2D rectangles (each given by its origin `(x, y)` and dimensions `(dx, dy)`) do not overlap each other.

**Good for:** 2D bin packing, cutting-stock problems (cutting sheets of wood/metal/glass), VLSI/PCB floorplanning, warehouse pallet layout, and rectangular tiling puzzles.

```clojure
;; Pack three rectangles (2x2, 2x1, and 1x2) into a 3x3 square
=> (fd/solve [(fd/in :x1 0 1) (fd/in :y1 0 1)
              (fd/in :x2 0 1) (fd/in :y2 0 2)
              (fd/in :x3 0 2) (fd/in :y3 0 1)
              (fd/diffn [[:x1 :y1 2 2] [:x2 :y2 2 1] [:x3 :y3 1 2]])])
{:x1 1, :y1 0, :x2 0, :y2 2, :x3 0, :y3 0}
```

---

### Sequences & Regular Expressions

#### regular (with string->automaton & automaton combinators)

```
-------------------------
rolling-stones.fd/regular
([exprs automaton])
  Finite automaton (DFA/NFA) membership constraint on sequence `exprs` of FD expressions.
   `automaton` may be either:
     - a regex string (compiled via `fd/string->automaton`, e.g. "0*1{2}0+10*"), OR
     - a map:
       {:start       initial-state
        :accept      #{accepting-states...}   ; set or coll of accepting states
        :transitions {state {int-sym-or-:any next-state-or-set-of-next-states ...}}}
-------------------------
rolling-stones.fd/string->automaton
([pattern])
  Compile a regular expression string over integer symbols into an automaton map
   `{:start ..., :accept #{...}, :transitions {...}}` for use with `fd/regular`.
   Supported syntax:
     - Single digits `0`-`9` match integer values 0..9
     - `<n>` matches multi-digit or negative integers (e.g. `<12>`, `<-1>`)
     - `[...]` character classes & ranges (e.g. `[0-2]`, `[135]`, `[<-1>-<1>]`)
     - `.` wildcard matching any integer in the variable's domain (`:any`)
     - `(...)` grouping, `|` alternation, `*`, `+`, `?`, `{n}`, `{n,}`, `{n,m}` quantifiers
     - Whitespace outside `<...>` and `{...}` is ignored.
```

You can also compose automata algebraically before passing them to `fd/regular`:

```
-------------------------
rolling-stones.fd/automaton-cat
([& automata])
  Concatenate one or more automata (regex strings or automaton maps) sequentially.
-------------------------
rolling-stones.fd/automaton-union
([& automata])
  Return an automaton accepting the union (alternation) of one or more automata.
-------------------------
rolling-stones.fd/automaton-intersect
([a] [a b] [a b & more])
  Return an automaton accepting the intersection of two or more automata.
```

`regular` constrains the sequence of values assigned to `exprs` to be accepted by a finite automaton (DFA or NFA), which you can specify concisely as a regex string or explicitly as a state-transition map.

**Good for:** Nonogram (picross) row/column clues, complex shift-rostering rules ("after 2 or 3 night shifts you must have at least 2 rest days"), valid state-machine sequences, run-length constraints, and pattern-matching puzzles.

```clojure
;; Nonogram row of length 5 with clue [2 1] (a block of two 1s, at least one 0, then a single 1)
=> (map (juxt :c0 :c1 :c2 :c3 :c4)
        (fd/solutions [(fd/in-all [:c0 :c1 :c2 :c3 :c4] 0 1)
                       (fd/regular [:c0 :c1 :c2 :c3 :c4] "0*1{2}0+10*")]))
([1 1 0 1 0] [1 1 0 0 1] [0 1 1 0 1])

;; Intersecting two regular patterns on a 4-element sequence:
;; must contain a single run of two 1s AND end with 10
=> (let [a1 (fd/string->automaton "0*1{2}0*")
         a2 (fd/string->automaton ".*10")]
     (fd/solutions [(fd/in-all [:c0 :c1 :c2 :c3] 0 1)
                    (fd/regular [:c0 :c1 :c2 :c3] (fd/automaton-intersect a1 a2))]))
({:c3 0, :c2 1, :c0 0, :c1 1})
```

---

### Graphs, Paths & Circuits

`rolling-stones.fd` provides two complementary families of graph and routing constraints:

1. **Subgraph constraints (`connected`, `acyclic`, `tree`, `path`, `hcp`)** operate directly on graphs specified in [Ubergraph](https://github.com/Engelberg/ubergraph#usage)-style init formats — edge vectors `[[:a :b] [:a :c] [:b :c]]`, adjacency maps `{:a [:b :c], :b [:c]}`, or edge maps `{:src :a :dest :b ...}` (including Ubergraph's own `(uber/edges g)` output, with no dependency on Ubergraph). The constraints also can consume init formats with weighted edges to define the graph, but the constraints do not utilize the weight information.
   - By default, **each node `v` and each edge `[u v]` is its own Boolean decision variable** in the model (true iff included in the selected subgraph), so you can add constraints based on edge weights directly with `fd/scalar-product` or add logical constraints like `(IMP [:a :b] (NOT [:c :d]))`.
   - All five subgraph constraints share a uniform options map:
     - `:directed` — `false` (default, undirected) or `true` (directed)
     - `:multigraph` — `false` (default) or `true` (allow parallel edges with distinguishing third elements/attribute maps)
     - `:spanning` — `false` (default), `true` (all nodes must be included), or a collection/set of required nodes
     - `:node-var-fn` / `:edge-var-fn` — optional functions to customize the Boolean variables associated with the nodes and edges (useful, e.g., when combining two subgraphs over the same underlying graph, or when node/edge labels are booleans, `nil`, or formula records, which cannot be used directly as decision keys — e.g. `:node-var-fn #(vector :node %)`). If your graph uses integer node labels such as `[[1 2] [2 3]]`, they work directly as graph decision variables, but bare integers inside FD arithmetic expressions still denote numeric constants; pass `:node-var-fn #(vector :node %)` (or wrap each variable with `fd/bool->int`) if you want to sum numeric node variables in arithmetic.
   - Helper functions let you inspect variables before solving (`fd/node-vars`, `fd/edge-vars`, `fd/graph-vars`) and cleanly extract the selected subgraph afterward (`fd/subgraph`, `fd/subgraphs`, and `fd/subgraph-inits` for feeding straight into `(apply uber/graph ...)`).
2. **Successor-variable cycle constraints (`circuit`, `subcircuit`)** model single-cycle routing using FD integer variables where `succs[i]` gives the next node visited after node `i`.

#### connected

```
-------------------------
rolling-stones.fd/connected
([g] [g opts])
  Subgraph connectivity constraint over graph `g` (Ubergraph-style inits).
   Options:
     :directed    false (default: undirected connected) | true (strongly connected)
     :multigraph  false (default) | true (allow parallel edges)
     :spanning    false (default) | true (all nodes) | coll of required nodes
     :node-var-fn 1-arg fn of node (default identity)
     :edge-var-fn 1-arg fn of normalized edge descriptor [u v] or [u v extra]
```

Ensures the selected nodes and edges form a single connected subgraph (or strongly connected subgraph when `:directed true`).

**Good for:** Network design and reliability, Steiner subgraphs, territory/districting problems (requiring each region to be contiguous), and logic puzzles like Nurikabe, Yin-Yang, or Heyawake where shaded or unshaded cells must remain connected.

```clojure
;; Minimum-cost connected subgraph joining :a and :c (:a -> :d -> :b -> :c costs 4 vs 5 via :a -> :b -> :c)
=> (let [g [[:a :b] [:b :c] [:c :d] [:a :d] [:b :d]]
         c (fd/connected g {:spanning #{:a :c}})]
     (fd/subgraph
       (fd/solve [c]
                 {:minimize (fd/scalar-product {[:a :b] 3, [:b :c] 2, [:c :d] 5,
                                                [:a :d] 1, [:b :d] 1})})))
{:nodes #{:c :b :d :a}, :edges [[:b :c] [:a :d] [:b :d]]}
```

#### acyclic

```
-------------------------
rolling-stones.fd/acyclic
([g] [g opts])
  Subgraph acyclicity constraint over graph `g` (Ubergraph-style inits).
   Default `:directed false` enforces an undirected forest; `:directed true` enforces a DAG.
   Accepts same options map as `fd/connected`.
```

Ensures the selected subgraph contains no cycles (an undirected forest by default, or a directed acyclic graph when `:directed true`).

**Good for:** Feedback arc/vertex set problems (removing minimum-weight edges to break all cycles), learning/constraining DAG structures (Bayesian networks, build/task dependency graphs), and puzzles that forbid loops.

```clojure
;; Maximum-weight spanning forest (breaks the a-b-c cycle by dropping the cheapest edge [:b :c])
=> (let [g [[:a :b] [:b :c] [:c :a] [:c :d]]
         c (fd/acyclic g {:spanning true})]
     (fd/subgraph
       (fd/solve [c]
                 {:maximize (fd/scalar-product {[:a :b] 5, [:b :c] 3, [:c :a] 4, [:c :d] 6})})))
{:nodes #{:c :b :d :a}, :edges [[:a :b] [:c :a] [:c :d]]}
```

#### tree

```
-------------------------
rolling-stones.fd/tree
([g] [g opts])
  Subgraph tree constraint over graph `g` (Ubergraph-style inits).
   Default `:directed false` enforces an undirected tree; `:directed true` enforces a
   directed rooted tree (arborescence).
   Accepts same options map as `fd/connected` (e.g. `{:spanning true}` for spanning tree,
   or `{:spanning #{:t1 :t2 :t3}}` for Steiner tree).
```

Combines connectivity and acyclicity to require the selected subgraph to be a tree (or directed rooted arborescence when `:directed true`).

**Good for:** Minimum spanning trees with side constraints (degree limits, conflict pairs, hop limits), Steiner trees (`{:spanning #{:terminal1 :terminal2 ...}}`), broadcast/distribution networks, and phylogenetic/hierarchy construction.

```clojure
;; Minimum spanning tree
=> (let [g [[:a :b] [:b :c] [:c :d] [:a :d] [:a :c]]
         c (fd/tree g {:spanning true})]
     (fd/subgraph
       (fd/solve [c]
                 {:minimize (fd/scalar-product {[:a :b] 1, [:b :c] 4, [:c :d] 2,
                                                [:a :d] 5, [:a :c] 3})})))
{:nodes #{:c :b :d :a}, :edges [[:a :b] [:c :d] [:a :c]]}
```

#### path

```
-------------------------
rolling-stones.fd/path
([g source dest] [g source dest opts])
  Simple path constraint over graph `g` (Ubergraph-style inits) from `source` to `dest`.
   Both `source` and `dest` may be:
     - a single node in `g`
     - a collection/set of candidate nodes in `g`
     - a predicate `(fn [node] bool)` matching candidate nodes in `g`
     - a map `{node bool-expr}` mapping candidate nodes to Boolean eligibility vars/formulas
   Default `:directed false` enforces an undirected path; `:directed true` enforces a directed path.
   Accepts same options map as `fd/connected` (e.g. `{:spanning true}` for Hamiltonian path).
```

Constrains the selected subgraph to be a single simple (non-self-intersecting) path starting at `source` and ending at `dest`. Both endpoints are flexible: pass a specific node, a set of candidate nodes, a predicate function, or a `{node bool-expr}` eligibility map.

**Good for:** Constrained shortest paths (e.g., shortest path with negative weights, resource budgets, or mandatory/forbidden waypoints), Hamiltonian paths (`{:spanning true}`), Hidato puzzles, and routing from any of several depots to any of several exits.

```clojure
;; Hamiltonian path from :a to :d visiting every node exactly once
=> (let [g [[:a :b] [:b :c] [:c :d] [:a :d] [:b :d]]
         c (fd/path g :a :d {:spanning true})]
     (fd/subgraph (fd/solve [c])))
{:nodes #{:c :b :d :a}, :edges [[:a :b] [:b :c] [:c :d]]}
```

#### hcp

```
-------------------------
rolling-stones.fd/hcp
([g] [g opts])
  Hamiltonian / single-cycle constraint over graph `g` (Ubergraph-style inits).
   Default `:directed false` enforces an undirected single cycle; `:directed true` enforces
   a directed single cycle. Empty and singleton subgraphs are allowed unless constrained
   (e.g. `{:spanning true}` for a full Hamiltonian cycle, or `(at-least 2 (fd/node-vars c))`).
   Accepts same options map as `fd/connected`.
```

Constrains the selected subgraph to be a single simple cycle (with no disconnected subtours). With `{:spanning true}` it enforces a Hamiltonian cycle visiting every node; without `:spanning` it finds a single cycle over a subset of nodes. Large graphs automatically switch to a strategy of incremental lazy subtour-elimination cuts for better performance.

**Good for:** The Traveling Salesman Problem (TSP) and Prize-Collecting TSP, knight's tours, loop-finding logic puzzles (Slitherlink, Masyu, Yajilin), and single-loop routing with side constraints.

```clojure
;; Minimum-cost Hamiltonian cycle (TSP) on a 4-node graph
=> (let [g [[:a :b] [:b :c] [:c :d] [:d :a] [:a :c] [:b :d]]
         c (fd/hcp g {:spanning true})]
     (fd/subgraph
       (fd/solve [c]
                 {:minimize (fd/scalar-product {[:a :b] 2, [:b :c] 5, [:c :d] 2,
                                                [:d :a] 5, [:a :c] 1, [:b :d] 1})})))
{:nodes #{:c :b :d :a}, :edges [[:a :b] [:c :d] [:a :c] [:b :d]]}
```

#### circuit & subcircuit

```
-------------------------
rolling-stones.fd/circuit
([succs] [succs opts])
  Hamiltonian circuit constraint over FD integer successor variables `succs`.
   `succs[i]` is the index of the successor visited after node `i`.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
-------------------------
rolling-stones.fd/subcircuit
([succs] [succs opts])
  Single subcircuit constraint over FD integer successor variables `succs`.
   Omitted nodes point to themselves (`succs[i] = base + i`); included nodes form at most
   one single directed cycle. Uses 0-based indexing by default (pass {:base 1} for 1-based).
```

Whereas `fd/hcp` models a cycle using Boolean variables on edges of a graph, `circuit` and `subcircuit` use the classic CP successor-variable representation: `succs` is a vector of `n` FD integer variables where `succs[i] = j` means "visit node `j` immediately after node `i`." In `circuit`, all `n` nodes form one single Hamiltonian cycle; in `subcircuit`, nodes may opt out by pointing to themselves (`succs[i] = i`), while all remaining nodes form at most one single cycle. Pass `{:base 1}` for 1-based indexing.

**Good for:** Dense TSP and vehicle routing problems where transition costs are naturally looked up via `(fd/nth (cost-row i) (succs i))`, sequencing problems with sequence-dependent setup times (e.g., changeover costs between jobs on a machine), and optional-visit routing (`subcircuit`).

```clojure
;; All Hamiltonian cycles on 3 nodes (0->1->2->0 and 0->2->1->0)
=> (fd/solutions [(fd/in-all [:s0 :s1 :s2] 0 2)
                  (fd/circuit [:s0 :s1 :s2])])
({:s0 1, :s1 2, :s2 0} {:s0 2, :s1 0, :s2 1})

;; Subcircuit on 4 nodes where node 3 is omitted (:s3 = 3) and node 0 must be included
=> (fd/solve [(fd/in-all [:s0 :s1 :s2 :s3] 0 3)
              (fd/subcircuit [:s0 :s1 :s2 :s3])
              (fd/= :s3 3)
              (fd/!= :s0 0)])
{:s0 1, :s1 0, :s2 2, :s3 3}
```

Here, nodes `0` and `1` form a 2-cycle (`0 -> 1 -> 0`) while nodes `2` and `3` point to themselves (omitted from the cycle).
