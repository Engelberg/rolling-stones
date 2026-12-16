# Rolling Stones

*"I can't get no..."*

Rolling Stones is a Clojure interface to the Sat4j satisfaction solver.

A satisfaction solver uses a combination of brute force searching and clever heuristics to determine whether a given Boolean formula is satisfiable, that is, whether an assignment of truth values for the Boolean variables exists that causes the entire formula to be true.

Satisfiability (aka SAT) was the first computer science problem to be proven NP-complete.  Most other NP-complete problems are proven NP-complete by showing that a reduction to SAT exists.  This makes a SAT solver an especially powerful tool, because many interesting problems (NP-complete and otherwise) can be encoded as a SAT problem.  SAT solving heuristics are an area of intensive study in academic research, and recent advancements in SAT solvers allow us to crack many classes of moderately complex SAT problems in short order.

New to version 2.0: Rolling Stones can also solve many types of constraint programming problems that operate on integers with finite domains. It does this by compiling the constraints into Boolean formulas and then applying the Sat4j solver. The performance of the SAT solver on constraint programming problems is competitive with pure constraint programming solvers. The major features that are new in 2.0 are noted in the documentation with the v2.0 label.

## Usage

Rolling Stones currently requires Clojure 1.9 or higher.

```
[rolling-stones "2.0.0"]

(require '[rolling-stones.core :as sat :refer [! at-least at-most exactly]])
```

### Conjunctive Normal Form

The most efficient way to invoke the SAT solver is to hand it a problem that is already in *conjunctive normal form*, i.e., it is an AND of a bunch ORs.  Each OR is comprised of only plain variables and the NOT of plain variables.

Example of Conjunctive Normal Form (written in infix notation):

p AND (p OR q) AND ((NOT p) OR q OR (NOT r))

SAT4j expects us to use integers (starting from 1) for our variables, and negative integers represent the NOT of a variable.  If we let 1 stand for p, 2 stand for q, and 3 stand for r, the above formula would be expressed in Clojure as:

`[[1] [1 2] [-1 2 -3]]`

In other words, we create a vector of vectors.  Each inner vector represents an OR clause, and the outer vector represents the overall AND.

We can solve this as follows:

```clojure
=> (sat/solve [[1] [1 2] [-1 2 -3]])
[1 -2 -3]
```

This answer tells us that if variable 1 (p) is set to true and variables 2 and 3 (q and r) are set to false, the overall formula will be true.
A variety of statistics about Sat4j's solving process are attached as metadata to the solution:

```clojure
=> (meta (sat/solve [[1] [1 2] [-1 2 -3]]))
{:pb-constraints 0,
 :shortcuts 0,
 :decisions 2,
 :reduced-db 0,
 :learned-ternary-clauses 0,
 :root-simplifications 0,
 :conflicts 0,
 :update-lbd 0,
 :sat-vars 3,
 :reduced-literals 0,
 :card-constraints 0,
 :ignored-clauses 0,
 :imported-units 0,
 :starts 1,
 :clauses 3,
 :changed-reason 0,
 :learned-binary-clauses 0,
 :propagations 3,
 :inspects 1,
 :learned-clauses 0,
 :solver :sat,
 :learned-literals 0}
```

We can get all the true combinations as follows:

```clojure
=> (sat/solutions [[1] [1 2] [-1 2 -3]])
([1 -2 -3] [1 2 -3] [1 2 3])
```

Both functions take an optional second argument, an options map, which offer various ways of controlling or restricting the solving process, such as a timeout after a certain number of milliseconds. These options will be described in more detail below.

Unsatisfiable formulas return nil:

```clojure
=> (sat/solve [[1] [-1]])
nil
```

The underlying SAT solver, Sat4j, is especially interesting because it supports additional *constraints* in which you specify that at least, at most, or exactly some number of a set of variables must be true.

Examples of constraints:

`(exactly 2 [1 2 3])` - exactly 2 of the variables 1, 2, 3 must be true

`(at-least 3 [1 -2 3 -4 5])` - at least 3 of 1, -2, 3, -4, 5 must be true

`(at-most 1 [-1 -2 -3])` - at most 1 of -1, -2, -3 must be true

These constraints can be included inside the outer vector.

```clojure
=> (sat/solutions [[-1 2 -3] [1 2 3 4 5] (at-least 3 [2 3 4 5])])
([-1 2 3 4 -5] [-1 2 3 -4 5] [-1 2 -3 4 5] [-1 -2 3 4 5] [-1 2 3 4 5] [1 2 3 -4 5] [1 2 3 4 -5] [1 2 -3 4 5] [1 2 3 4 5])
```

**v2.0:** `exactly`, `at-least`, and `at-most` constraints can also take *weight maps* which provide a weight for each variable.

Example of weighted constraints:

`(exactly 150 {1 100, -2 50, 3 150})` - the weights must add up to exactly 150, so [1 -2 -3] works (1 is worth 100 and -2 is worth 50) as does [-1 2 3] (3 is worth 150).

**v2.0:** `sat/solve` and `sat/solutions` also can take an options map, allowing you to find solutions that minimize or maximize a collection of variables or a weighted map of variables.

Examples of minimizing/maximizing a solution:

`(sat/solve [[-1 2 -3] [1 2 3 4 5]] {:minimize [2 3 4]})` - finds a solution minimizing how many of variables 2, 3, and 4 are true.

`(sat/solutions [[-1 2 -3] [1 2 3 4 5]] {:maximize {2 100, 3 150, 4 200}})` - finds all solutions tied for the maximum value where variable 2 is counted as weight 100, 3 as weight 150, and 4 as weight 200.

Weighted constraints along with the option to minimize/maximize allow for concise modeling of many basic constraint problems such as subset-sum or knapsack problems. But the `rolling-stones.fd` namespace provides an even more complete toolkit for constraint programming, which will be discussed later.

### Symbolic Conjunctive Normal Form

The underlying Java solver wants the formula in terms of numbers, but in Clojure we're used to working at a higher-level and we want to be able to express variables with arbitrary Clojure data structures, maybe symbols, keywords, numbers, vectors, records, etc.

Rolling Stones lets you use anything you want as variables by calling the more versatile functions `solve-symbolic-cnf` or `solutions-symbolic-cnf`.  Again our input is a vector of vectors, with the inner vectors representing OR, and the outer vector representing AND.  Not is expressed by calling the function `!`.

For the purposes of our example, let's use keywords for our variables (although any valid Clojure data would work).

```clojure
=> (sat/solve-symbolic-cnf [[:p] [:p :q] [(! :p) :q (! :r)]])
[:p (! :q) (! :r)]
=> (sat/solutions-symbolic-cnf [[:p] [:p :q] [(! :p) :q (! :r)]])
([:p (! :q) (! :r)] [:p :q (! :r)] [:p :q :r])
=> (sat/solutions-symbolic-cnf [[:p] [:p :q] [(! :p) :q (! :r)]
                                (at-least 2 [:p :q :r])])
([:p :q (! :r)] [:p :q :r])
```

But remember, you can use any Clojure data you want to denote variables. You don't need to restrict yourself to keywords.  As a somewhat crazy example, let's replace `:p` with `{:name "Bob"}`, `:q` with `[2 6]` and `:r` with `#{4}`.

```clojure
=> (sat/solve-symbolic-cnf [[{:name "Bob"}] [{:name "Bob"} [2 6]]
                            [(! {:name "Bob"}) [2 6] (! #{4})]])
[{:name "Bob"} (! [2 6]) (! #{4})]
```

Behind the scenes, Rolling Stones is simply translating each distinct Clojure value to a distinct integer (negative integer if wrapped in a `!`) and passing it to the integer variable solver discussed above, then translating the output back into the Clojure values you used. `exactly`, `at-least`, and `at-most` work exactly as described for the integer variable solver, and `sat/solve-symbolic-cnf` and `sat/solutions-symbolic-cnf` also support an options map with a collection or weighted map of variables to :minimize or :maximize.

### Symbolic formulas

If you don't have your logical formula in conjunctive normal form, you can build it using the functions AND, OR, NOT (which is just an alias for !), XOR, IFF (if and only if, aka biconditional), IMP (for implies, aka conditional, e.g., P => Q), NOR, and NAND -- Rolling Stones will convert the formula to CNF for you.  These are Clojure functions, so we express our formulas with prefix notation.  AND, OR, NOR, and NAND take any number of inputs, NOT of course takes only one input, and the rest take exactly two inputs.

**v2.0:** IF-ELSE and COND are formula builders for if-then with alternatives.

- `(IMP p q)` - if p, then q
- `(IF-ELSE p q r)` - if p, then q; if not p, then r.
- `(COND t1 e1, t2 e2, ..., :else e3)` - cascading multi-branch conditional

The functions `solve-symbolic-formula` and `solutions-symbolic-formula` can either take a single formula:

```clojure
(require '[rolling-stones.core :as sat :refer [! NOT AND OR XOR IFF IMP NOR NAND IF-ELSE COND at-least at-most exactly]])

=> (sat/solve-symbolic-formula (XOR (AND :p :q (! :r)) (IFF :p (IMP :q :r))))
[:q (! :p) (! :r)]
=> (sat/solutions-symbolic-formula (XOR (AND :p :q (! :r)) (IFF :p (IMP :q :r))))
([:q (! :p) (! :r)] [:q :p (! :r)] [(! :q) :p (! :r)] [(! :q) :p :r] [:q :p :r])
```

or a sequence of formulas and/or constraints which are implicitly joined with AND:

```clojure
=> (sat/solve-symbolic-formula [(XOR :p :q) (NAND :q :r) (at-most 1 [:p :q :r])])
[:p (! :q) (! :r)]
```

In the context of sat/solve-symbolic-formula, `exactly`, `at-least`, `at-most`, `:minimize` and `:maximize` support collections and weighted maps of variables *and formulas*. So for example, this is permitted: `(exactly 1 [(AND :P :Q) (AND :R :S)])`

Behind the scenes, Rolling Stones is expanding the formula into conjunctive normal form by way of something called Tseitin encoding, which introduces a temporary variable for each sub-expression in the formula.  It solves the expression using the above solver, and then reports back the values of all the original variables (ignoring the temporary variables it created).

As you can see, the combination of the speedy underlying Sat4j Java-based solver and the high-level ease of manipulating symbolic data via Clojure makes for a very powerful combination.

### Working with the output

Now that you've solved your logical formula, what do you do with the output?  There are two types of formulas supported by Rolling Stones -- those where the variables are represented by integers, and those where the variables are represented symbolically by arbitrary data.  Let's look at each of these formula types in turn.

#### Integer variable solutions

The output from `solve`, the solver for integer variable CNF inputs, will be a vector of numbers, positive for true and negative for false, e.g., `[1 -2 -3]`.

So Clojure's `pos?` predicate is our tool for testing for a true variable, `neg?` is our tool for testing for a false variable, and `-` is the way we negate variables, changing true to false and false to true.  This gives us everything we need to manipulate the result.

Examples:

```clojure
; Get all true variables
=> (filter pos? [1 -2 -3])

; Get all false variables
=> (filter neg? [1 -2 -3])

; Get all false variables, drop the minus sign
=> (map - (filter neg? [1 -2 -3]))

; Swap true and false variables
=> (mapv - [1 -2 -3])
```

I find that 90% of the time, I want to build up a set of all the true variables so I can query against it.  So I've added a convenience function to do just that, namely `true-integer-variables`.

```clojure
; Collect all the true variables into a set
(def true-set (sat/true-integer-variables [1 -2 -3]))

; Test if a specific variable is true
=> (contains? true-set 1)
true
=> (contains? true-set 2)
false
```

Of course, you can accomplish the same thing nearly as concisely with Clojure's built-in functions:

```clojure
(def true-set (into #{} (filter pos?) [1 -2 -3]))
```

#### Symbolic variable solutions

When you use one of the symbolic solves, you get back a result like `[:p (! :q) (! :r)]`.  What exactly does this mean?  Specifically, how is a not like `(! q)` represented?

Internally, `!` is just a constructor that builds a Not record, and I've tweaked the way it prints.  If the printing weren't tweaked, the output would look like this:

```clojure
=> (! :x)
#rolling_stones.sat.Not{:literal :x}
```

So as you can see, the contents of the Not are stored in a field called `:literal`, so if you need to extract the contents out of a Not, that's one way to do it (we'll see another way in a moment that doesn't require knowing the internal representation of Not).

It is convenient to extend the metaphor of integer variables to symbolic variables, and we can think of true variables as "positive" and false variables as "negative".  So, for symbolic variables, Rolling Stones provides the predicates `positive?` and `negative?` to test symbolic variables, and `negate` which swaps positive with negative and vice versa.

Examples:

```clojure
=> (sat/positive? :x)
true
=> (sat/negative? :x)
false
=> (sat/positive? (! :x))
false
=> (sat/negative? (! :x))
true
=> (sat/negate :x)
(! :x)
=> (sat/negate (! :x))
:x

; ! just builds a Not record, so doesn't have a notion of double negative
=> (! (! :x))
(! (! :x))

; But negate does
=> (sat/negate (sat/negate :x))
:x
```

As demonstrated above, negate is another way to extract the contents of a Not, without needing to know the internal representation of a Not.

With these tools in place, you can do exactly the same sorts of manipulations that we did with integer variable solutions:

```clojure
; Get all true variables
=> (filter sat/positive? [:p (! :q) (! :r)])

; Get all false variables
=> (filter sat/negative? [:p (! :q) (! :r)])

; Get all false variables, drop the minus sign
=> (map sat/negate (filter sat/negative? [:p (! :q) (! :r)]))

; Swap true and false variables
=> (mapv sat/negate [:p (! :q) (! :r)])
```

Again, there is a convenience function to collect the true symbolic variables into a set.

```clojure
; Collect all the true variables into a set
(def true-set (sat/true-symbolic-variables [:p (! :q) (! :r)]))

; or you can use Clojure's functions to accomplish the same thing
(def true-set (into #{} (filter sat/positive?) [:p (! :q) (! :r)]))

; Test if a specific variable is true
=> (contains? true-set :p)
true
=> (contains? true-set :q)
false
```

### More solver options

#### Timeouts & Suboptimal Solutions

All solvers accept timeout controls in their options map:

- `:timeout` — Wall-clock time limit in milliseconds. If a solve times out, it returns `nil` (or stops the lazy sequence in `solutions`). You can also pass an integer directly in place of the options map as a shorthand, e.g. `(sat/solve constraints 5000)`.
- `:timeout-on-conflicts` — Limit on the number of Sat4j search conflicts (mutually exclusive with `:timeout`). Conflict-based limits are reproducible across machines and avoid Sat4j's millisecond timer-thread GC caveat (where a solver with a millisecond timeout remains ineligible for garbage collection until the timeout duration elapses).
- `:timeout-atom` — An atom that is reset to `true` if a timeout occurs, letting you distinguish a timeout from an unsatisfiable model (since both return `nil`).
- `:allow-suboptimal?` — Relevant when optimizing with `:minimize` or `:maximize` under a timeout. By default (`false`), timing out before optimality is *proven* returns `nil`, even if valid solutions were already found. Setting `:allow-suboptimal? true` returns the **best solution found before the timeout** instead, with `:optimal? false` and `:objective <best-value-found>` in its metadata (and `:timeout-atom` still set to `true`). If optimality is proven before the timeout, `:optimal?` is `true`; if no feasible solution was found in time, it still returns `nil`.

```clojure
(let [timed-out? (atom false)
      sol (sat/solve constraints
                    {:minimize cost-expr
                     :timeout 5000
                     :timeout-atom timed-out?
                     :allow-suboptimal? true})]
  (cond
    (nil? sol) (if @timed-out? :timed-out-no-solution :unsatisfiable)
    (:optimal? (meta sol)) [:optimal (:objective (meta sol)) sol]
    :else [:best-so-far (:objective (meta sol)) sol]))
```

Note that `solutions` returns a lazy sequence, so if you pass `:timeout` to `solutions`, make sure to realize the sequence before the timeout elapses.

#### **v2.0:** Strategy selection

When Sat4j branches on a Boolean variable during search, it has to decide whether to try setting that variable to `true` or `false` first. This choice is called the *phase selection strategy*. By default, Sat4j uses its built-in phase-saving heuristic (remembering the last polarity assigned to each variable before backtracking).

You can override this behavior in the options map of any solver by passing `:strategy`. The most interesting alternative strategy to be aware of is `:random` which branches randomly:

```clojure
(sat/solve constraints {:strategy :random})
```

By default, Sat4j uses a fixed seed for the random number generator shared by `:random` searches. Restarting the JVM and repeating the same solver calls under the same conditions can reproduce the sequence of random choices.

See [Phase Selection Strategy](AdvancedTopicsTuningDebugging.md#4-phase-selection-strategy-strategy) for other options.

## SAT Solver API Summary

* Integer Variables, Conjunctive Normal Form
  + [`solve`](#conjunctive-normal-form)
  + [`solutions`](#conjunctive-normal-form)
  + [`backbone`](AdvancedTopicsTuningDebugging.md#forced-values-backbone)
* Symbolic Variables, Conjunctive Normal Form
  + [`solve-symbolic-cnf`](#symbolic-conjunctive-normal-form)
  + [`solutions-symbolic-cnf`](#symbolic-conjunctive-normal-form)
  + [`backbone-symbolic-cnf`](AdvancedTopicsTuningDebugging.md#forced-values-backbone)
  + [`!`](#symbolic-conjunctive-normal-form) to represent the Not of a variable
* Symbolic Variables, any logic formula
  + [`solve-symbolic-formula`](#symbolic-formulas)
  + [`solutions-symbolic-formula`](#symbolic-formulas)
  + [`backbone-symbolic-formula`](AdvancedTopicsTuningDebugging.md#forced-values-backbone)
  + [`NOT`](#symbolic-formulas) (same as `!`), [`AND`](#symbolic-formulas), [`OR`](#symbolic-formulas), [`XOR`](#symbolic-formulas), [`IFF`](#symbolic-formulas), [`IMP`](#symbolic-formulas), [`IF-ELSE`](#symbolic-formulas), [`COND`](#symbolic-formulas), [`NAND`](#symbolic-formulas), [`NOR`](#symbolic-formulas) to build formula
* Constraints
  + [`exactly`](#conjunctive-normal-form), [`at-least`](#conjunctive-normal-form), [`at-most`](#conjunctive-normal-form)
* Solver options
  + [`:minimize`](#conjunctive-normal-form), [`:maximize`](#conjunctive-normal-form)
  + [`:timeout`](#timeouts--suboptimal-solutions), [`:timeout-on-conflicts`](#timeouts--suboptimal-solutions), [`:timeout-atom`](#timeouts--suboptimal-solutions), [`:allow-suboptimal?`](#timeouts--suboptimal-solutions)
  + [`:strategy`](#v20-strategy-selection)
* Manipulating integer solutions
  + Use clojure.core's [`pos?`](#integer-variable-solutions), [`neg?`](#integer-variable-solutions), and [`-`](#integer-variable-solutions)
  + [`true-integer-variables`](#integer-variable-solutions) builds a set of the true integer variables, i.e., the positive integers
* Manipulating symbolic solutions
  + Use rolling-stones.core's [`positive?`](#symbolic-variable-solutions), [`negative?`](#symbolic-variable-solutions), and [`negate`](#symbolic-variable-solutions)
  + [`true-symbolic-variables`](#symbolic-variable-solutions) builds a set of the true symbolic variables, i.e., any Clojure data that isn't a Not.
* Retrieving statistics about the solving process
  + Call clojure.core's [`meta`](#conjunctive-normal-form) on any solution
  + Call solver with `:return :solution-report`
  + Call `stats` on the model for information model's variables and clauses
* Return value of nil indicates no solution
* [Incremental solving](AdvancedTopicsTuningDebugging.md#incremental-solving)
  + `open-session`, `open-symbolic-cnf-session`, `open-symbolic-formula-session`, `session?`
  + `query-session` accepts any session, a collection of temporary assumptions and an optional options map.
  + [`backbone-session`](AdvancedTopicsTuningDebugging.md#forced-values-backbone) finds forced values under temporary assumptions on any session
* [Debugging](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores)
  + `:return :unsat-core/:unsat-core-all-constraints`, `label`, `#rs/track`, `#rs/model` and `print-core`

# **v2.0:** Constraint Programming with rolling-stones

The rolling-stones.core namespace is all about solving formulas involving Boolean variables which can either be true or false. But many logic and discrete optimization problems are best modeled with variables that can take values from a range of integers (known as a "finite domain"). For example, if you wanted to color a map with four colors such that no two adjacent regions share the same color, you might express each region as a variable ranging from 1 to 4, and then set up constraints saying that no two adjacent regions can be an equal number. As another example, one elegant way to solve a sudoku puzzle is to make each cell a variable ranging from 1 to 9, assign the known cells to their specific values, and then add constraints stating that all the cells in a given row/column/sector must be all different.

The rolling-stones.fd namespace (fd stands for "finite domain") is the home for all the functions that let you set up and constrain these integer variables. There are a number of useful built-in constraints in fd, and you can combine these with logical constraints built with the logical formula constructors from rolling-stones.core, so you'll want to require both namespaces.

## Usage

```clojure
(require '[rolling-stones.core :as sat :refer [! NOT AND OR XOR IFF IMP NOR NAND IF-ELSE COND at-least at-most exactly]])
(require '[rolling-stones.fd :as fd])
```

### Setting up the bounds for your variables

As with the other rolling-stones functions, variables in `fd` can be represented by almost any Clojure data. Most commonly, your variables will be keywords (e.g., `:x`), symbols (e.g., `'x`), coordinates (e.g., `[5 7]`), or vectors representing subscripted variables (e.g., `[:a 1]` denoting `a_1`).

> **Reserved variable keys:** Numbers, booleans (`true`/`false`), `nil`, and rolling-stones formula, expression, or constraint records cannot be declared as `fd` variable keys, because integers denote numeric constants in arithmetic expressions and booleans denote logical constants. For integer-indexed variables, use keywords or tagged vectors such as `[:x 1]`. Also, a given key cannot be used as both an FD integer variable and a Boolean variable in the same model.

To solve a constraint programming problem, you'll be creating a collection of *declarative constraints* as data, and then passing that collection of constraints to `fd/solve` or `fd/solutions`, which are rolling-stones' most sophisticated solvers. They process symbolic formulas similarly to `sat/solve-symbolic-formula` and `sat/solutions-symbolic-formula`, respectively, but they can handle constraints on integer variables as well as Booleans.

When working with Boolean variables, you can just start using them in logical formulas because it is implicit from their usage that they were true/false variables. However, with integer variables, it is necessary for your declarative model to contain some information establishing the range of integers for each variable. Here are some ways to do that:

- `(fd/in :x 1 5)` - declares :x as an integer variable ranging from 1 to 5.
- `(fd/in :x #{2 3 5})` - :x must be either 2, 3, or 5
- `(fd/in-all [:x :y :z] 1 10)` - declares :x, :y, and :z as ranging from 1 to 10
- `(fd/in-all [:x :y :z] #{10 20 30})` - declares :x, :y, and :z to be 10, 20, or 30.

### Arithmetic constraints

You add arithmetic constraints to your integer variables using a mix of comparators (`fd/=`, `fd/!=`, `fd/<`, `fd/>`, `fd/<=`, `fd/>=`) and integer arithmetic operators (`fd/+`, `fd/-`, `fd/*`, `fd/quot`, `fd/rem`, `fd/mod`, `fd/pow`).

A simple example (find all pairs of integers 1 to 5 that sum to 7):

```clojure
=> (fd/solutions [(fd/in :x 1 5) (fd/in :y 1 5) (fd/= (fd/+ :x :y) 7)])
({:x 5, :y 2} {:x 4, :y 3} {:x 3, :y 4} {:x 2, :y 5})
```

Notice that the solver returns maps from the variables to their solved values. These comparators and operators handle nested expressions and any mix of variables and integer values. For example, if you wanted to express the constraint of `2*x + y = 8`, you'd write that as `(fd/= (fd/+ (fd/* 2 :x) :y) 8)`.

> **Partial operations (`fd/quot`, `fd/rem`, `fd/mod`, `fd/pow`, `fd/nth`):** At top level (or inside a raw arithmetic optimization objective or non-reifiable global constraint), partial operations require valid operands — nonzero divisors for `quot`/`rem`/`mod`, non-negative exponents for `pow`, and in-bounds indices for `nth`. When a partial operation appears inside a Boolean connective such as `IMP`, `OR`, `IF-ELSE`, or `NOT`, or inside a Boolean formula converted to 0/1 (implicitly or via `fd/bool->int`), its definedness condition is scoped to the enclosing atomic FD relation (relational semantics: an undefined relation evaluates to `false` / `0`), so guards protect partial operations as expected:
> ```clojure
> => (fd/solutions [(fd/in :x 0 1)
>                   (IMP (fd/!= :x 0) (fd/= (fd/quot 1 :x) 1))])
> ({:x 0} {:x 1})
> ```

### Booleans as integer variables

A common modeling trick in constraint programming is to express Booleans as integer variables ranging from 0 to 1. Then, concepts like exactly, at-least, and at-most can be expressed as arithmetic constraints.

Compare

```
=> (sat/solutions-symbolic-formula (exactly 2 [:x :y :z]))
([(! :x) :y :z] [:x (! :y) :z] [:x :y (! :z)])
```

with

```
=> (fd/solutions [(fd/in-all [:x :y :z] 0 1) (fd/= (fd/+ :x :y :z) 2)])
({:x 0, :y 1, :z 1} {:x 1, :y 0, :z 1} {:x 1, :y 1, :z 0})
```

You can see that these two solving approaches generate exactly the same solutions, but the fd solver is treating these variables as integers and returns the solutions as maps.

rolling-stones can auto-promote Boolean variables to integers provided they are used somewhere in a logical formula, which demonstrates clearly that these are Booleans and not a typo or an integer variable where you forgot to declare its range.

```
=> (fd/solutions [(OR :x :y :z) (fd/= (fd/+ :x :y :z) 2)])
({:y true, :z true, :x false}
 {:y false, :z true, :x true}
 {:y true, :z false, :x true})
```

Notice that because :x, :y, :z are used inside the OR, it knows that you intend them to be Booleans. It converts them to 0/1 inside the arithmetic expression, but returns them in the solution map as true/false values.

If you don't use the variable inside a logical formula, the solver will throw an error to warn you that you may have forgotten to declare an integer variable.

```
=> (fd/solutions (fd/= (fd/+ :x :y :z) 2))
Execution error (ExceptionInfo) at rolling-stones.fd/flatten-linear-expr (fd.clj:1510).
Undeclared FD variable in arithmetic expression: :x (integer variables are declared with fd/in, Boolean variables are declared with fd/bool or wrapped with fd/bool->int)
```

Notice that the error message is giving us more options for showing our intent that we mean these variables to be Booleans, either by declaring them as booleans (with fd/bool or fd/bool-all to declare multiple variables at once) or by wrapping them in fd/bool->int. These accomplish the same thing:

``` clojure
=> (fd/solutions (fd/= (fd/+ (fd/bool->int :x) (fd/bool->int :y) (fd/bool->int :z)) 2))
({:y true, :z true, :x false}
 {:y false, :z true, :x true}
 {:y true, :z false, :x true})

=> (fd/solutions [(fd/bool-all [:x :y :z]) (fd/= (fd/+ :x :y :z) 2)])
({:y true, :z true, :x false}
 {:y false, :z true, :x true}
 {:y true, :z false, :x true})
```

If you choose to wrap with `fd/bool->int` and you have multiple occurrences of the same variable, you only need to wrap it one time to show your intent.

Also, fd's arithmetic comparators return Boolean variables which can be auto-converted to integers. So you can do something like:

``` clojure
=> (fd/solve [(fd/in-all [:x :y :z] 1 5) (fd/= (fd/+ (fd/= :x 2) (fd/= :y 3) (fd/= :z 4)) 2)])
{:x 1, :y 3, :z 4}
```

What's going on here? The truthiness of the constraints x=2, y=3, and z=4 are treated as 0/1 integers inside the +, so by stating that these must sum to 2, the overall constraint is asserting that exactly 2 of these equalities must hold.

More commonly, you'll take advantage of comparators returning Boolean variables to use them in logical formulas:

```clojure
=> (fd/solve [(fd/in-all [:x :y :z] 1 5) (OR (fd/= (fd/+ :x :y) 5) (fd/= (fd/+ :x :z) 8))])
{:x 5, :y 1, :z 3}
```

When working with Boolean variables and comparator outputs in fd's solvers, all formula building constructors and the logical constraints `exactly`, `at-least`, and `at-most` behave exactly as they did in core's solvers.

### Conditional arithmetic expressions

Another useful mix of integer and Boolean expressions shows up in `fd/if-else` which makes conditional arithmetic constraints possible.

`(fd/if-else test then-expr else-expr)` constructs an integer expression whose value depends on whether `test` is true or false. The test can be a Boolean variable, a Boolean constant, or any reifiable formula. Both branches can be arbitrary FD arithmetic expressions.

For example, suppose you want to divide 12 by `:n`, with the convention that the result is zero when `:n` is zero.

```clojure
=> (let [cost (fd/if-else (fd/= :n 0) 0 (fd/quot 12 :n))]
     (set (fd/solutions [(fd/in :n 0 2)
                         (fd/in :cost 0 12)
                         (fd/= :cost cost)])))
#{{:n 0, :cost 0} {:n 1, :cost 12} {:n 2, :cost 6}}
```

Notice that `:n` can still be zero. Only the selected branch needs to be defined, so the division by zero in the unselected branch doesn't rule out that solution.

Conditional expressions can be nested and used in arithmetic, comparisons, global constraints, and optimization objectives. For example, you could assign a task a cost only if it is scheduled:

```clojure
(fd/if-else :scheduled (fd/* :hours :rate) 0)
```

Keep in mind that `fd/if-else` is a function, so Clojure evaluates both arguments when constructing the model. The conditional selection happens when solving the model.

Use `sat/IF-ELSE` to construct a Boolean formula and `fd/if-else` to construct an integer expression.

### Working with FD solutions

When a model mixes integer variables and Boolean variables, `fd/solve` returns all of them together in a single map. Two convenience functions help pull out just the part you care about:

- `(fd/int-values sol)` returns a sub-map containing only the integer-valued entries.
- `(fd/true-bools sol)` returns a set of the keys whose value is `true` (analogous to `sat/true-symbolic-variables`).

```clojure
=> (def sol (fd/solve [(fd/in :x 1 5) (fd/bool-all [:a :b]) (OR :a :b) (fd/= (fd/+ :x :a :b) 4)]))
=> sol
{:x 3, :a false, :b true}
=> (fd/int-values sol)
{:x 3}
=> (fd/true-bools sol)
#{:b}
```

### Distinct solutions

Sometimes your model contains auxiliary variables that help express the problem, but whose values you don't really care about when deciding whether two solutions are different. For example, you might be interested in every distinct coloring of a puzzle board, even if there are many ways to assign the other variables in your model for any given coloring.

All five solution enumeration functions (`sat/solutions`, `sat/solutions-symbolic-cnf`, `sat/solutions-symbolic-formula`, `fd/solutions`, and `bv/solutions`) accept a `:distinct-by` option that specifies which variables distinguish solutions.

```clojure
=> (sat/solutions-symbolic-formula (OR :x :y) {:distinct-by [:x]})
([(! :x) :y] [:x (! :y)])
```

Normally, `(OR :x :y)` has three solutions. With `:distinct-by [:x]`, you get just two, one for each possible value of `:x`.

Here's a similar example using finite-domain variables:

```clojure
=> (fd/solutions [(fd/in :digit 1 2) (fd/bool :helper)]
                 {:distinct-by [:digit]})
({:digit 1, :helper false} {:digit 2, :helper false})
```

Without `:distinct-by`, this problem has four solutions. With `:distinct-by [:digit]`, you get just two, one for each possible value of `:digit`.

Notice that each solution is still a **complete solution**, including the values of variables omitted from `:distinct-by`. Which representative of each group you get is unspecified.

This can be considerably more efficient than filtering the solutions yourself, because the solver can rule out all the remaining solutions with the same combination of values in a single step.

- `:distinct-by` accepts a sequence or set of variables.
- For `sat/solutions`, specify positive integer variable IDs, e.g. `{:distinct-by [1 3 5]}`.
- For symbolic, finite-domain, and bitvector solvers, specify variable keys. Vector-valued keys work as usual, e.g. `{:distinct-by [[:cell 2 3] [:cell 2 4]]}`.
- Repeated keys are ignored. Unknown keys result in an exception.
- `:distinct-by []` returns at most one solution.
- Omitting `:distinct-by` or passing `nil` gives the usual behavior of enumerating all distinct solutions.

When combined with `:minimize` or `:maximize`, the solver first finds the global optimum and then enumerates distinct solutions having that optimum, even if the objective depends on variables omitted from `:distinct-by`.



### Minimize/Maximize

As with the sat solvers, `fd/solve` (and `fd/solutions`) can minimize or maximize an objective. However, where the sat solvers accept a collection of variables or a weighted map of variables, `fd/solve` takes a *single variable or expression* to optimize. This is not limiting because you have the full machinery of fd's arithmetic operators available to construct your expression to optimize. This expression could be a weighted sum of variables or something more complex, for example:

```clojure
=> (fd/solve [(fd/in-all [:x :y] 1 10) (fd/= (fd/+ :x :y) 15)] {:maximize (fd/* :x :y)})
{:x 7, :y 8}
```

### Stats

Behind the scenes, integer variables may be compiled into one of three different underlying representations (`:direct`, `:order`, or `:binary`, plus `:const` for singleton domains) depending on the size of the finite domain and types of constraints the variable is involved in. Many constraints produce intermediate variables and some complex constraints are decomposed into simpler constraints. With all this machinery going on, it can sometimes be hard to know exactly how big the underlying model that the sat solver sees really is. `fd/stats` is designed to answer those questions.

```clojure
=> (fd/stats [(fd/in-all [:a :b :c] 1 4)
              (fd/bool :flag)
              (fd/all-different [:a :b :c])
              (IMP :flag (fd/< :a :b))])
{:unsat? false,
 :solver :sat,
 :fd-vars 3,
 :aux-fd-vars 0,
 :bool-vars 1,
 :sat-vars 20,
 :aux-sat-vars 1,
 :encodings {:direct+order 2, :direct 1},
 :clauses 29,
 :clause-literals 64,
 :card-constraints 7,
 :pb-constraints 0,
 :total-constraints 36,
 :compile-ms 19.4023}
```

## A Gallery of Global Constraints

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
([exprs cnt])
  Global constraint: the number of distinct integer values taken by `exprs` equals `cnt`.
   `cnt` may be an integer constant or FD variable/expression.
```

Constrains the exact number of *distinct* values appearing across `exprs` to equal `cnt`.

**Good for:** Graph coloring (minimizing the number of colors used), bin/machine minimization ("use as few distinct servers or time slots as possible"), and diversity constraints ("at least 3 different categories must be represented").

```clojure
;; Minimize the number of distinct colors used, subject to other constraints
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
([exprs val cnt])
  Global constraint: the number of elements in exprs equal to val equals cnt.
   val and cnt may be integer constants or FD variables/expressions.
```

Constrains how many elements in `exprs` take the value `val` to equal `cnt`. Both `val` and `cnt` can be constants or FD variables/expressions, and `count` can be reified inside logical formulas.

**Good for:** Shift rostering ("each nurse works exactly 3 night shifts"), Mastermind/code-breaking clues, quota constraints, and self-referential puzzles (e.g., magic series where `x[i]` equals the count of `i` in `x`).

```clojure
=> (fd/solutions [(fd/in-all [:a :b :c] 1 2)
                  (fd/count [:a :b :c] 1 2)]) ;; 1 must occur twice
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
   `resources` of tasks running at time t (starts[i] <= t < starts[i] + durations[i])
   does not exceed `capacity`.
```

Generalizes `disjunctive` to a shared renewable resource with total capacity `capacity` (e.g., crew size, power budget, CPU cores). Tasks *may* overlap as long as the sum of `resources[i]` of all simultaneously active tasks never exceeds `capacity`.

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

---

### Negating and reifying FD constraints

Not every FD constraint can appear inside an arbitrary Boolean formula. **Direct negation** means wrapping a top-level constraint in `NOT` (or `!`), whereas **reification** means introducing a Boolean truth value for the constraint so it can appear inside `IMP`, `OR`, `IFF`, `XOR`, `IF-ELSE`, `at-most`/`at-least`/`exactly`, the test position of `fd/if-else`, or arithmetic via `fd/bool->int`. Constraints that support neither must be posted as positive top-level constraints (or inside a top-level `AND`).

| Construct | Direct negation | Reification |
| :--- | :---: | :---: |
| FD relations (`=`, `!=`, `<`, `<=`, `>`, `>=`), `member`, `count`, `increasing`/`decreasing` variants, `sliding-sum` | Yes | Yes |
| `table-in`, `table-notin`, `lex<`, `lex<=` | Yes | No |
| `all-different`, `all-different-except-0`, `cardinality`, `element`, `disjunctive`, `diffn`, `cumulative` | No | No |
| Graph constraints (`connected`, `acyclic`, `tree`, `path`, `hcp`), `circuit`, `subcircuit`, `regular`, `nvalue`, `assignment`, `value-precede`, `value-precede-chain` | No | No |

```clojure
;; Direct negation of a negatable constraint (equivalent to (fd/lex< [:c :d] [:a :b]))
=> (fd/solve [(fd/in-all [:a :b :c :d] 0 1)
              (NOT (fd/lex<= [:a :b] [:c :d]))])
{:a 1, :b 1, :c 0, :d 1}

;; Reifying a constraint inside an implication
=> (fd/solutions [(fd/in :x 1 3)
                  (fd/bool :restricted)
                  (IMP :restricted (fd/member :x #{1 3}))])
({:x 1, :restricted false}
 {:x 3, :restricted false}
 {:x 2, :restricted false}
 {:x 3, :restricted true}
 {:x 1, :restricted true})
```

## FD Solver API Summary

* Declaring variables
  + [`in`](#setting-up-the-bounds-for-your-variables), [`in-all`](#setting-up-the-bounds-for-your-variables) to declare finite-domain integer variables (contiguous ranges `[lo hi]` or discrete collections, with optional [`{:encoding :direct|:order|:binary}`](AdvancedTopicsTuningDebugging.md#1-per-variable-encoding-hints-encoding) hint)
  + [`bool`](#booleans-as-integer-variables), [`bool-all`](#booleans-as-integer-variables) to declare Boolean variables usable directly in arithmetic and logic
  + [`bool->int`](#booleans-as-integer-variables) to coerce a Boolean variable or formula into a 0/1 integer expression
* Arithmetic & Aggregation Expressions
  + [`+`](#arithmetic-constraints), [`-`](#arithmetic-constraints), [`*`](#arithmetic-constraints), [`quot`](#arithmetic-constraints), [`rem`](#arithmetic-constraints), [`mod`](#arithmetic-constraints), [`pow`](#arithmetic-constraints)
  + [`sum`](#sum--scalar-product), [`scalar-product`](#sum--scalar-product)
  + [`min-of`](#min-of-max-of--abs), [`max-of`](#min-of-max-of--abs), [`abs`](#min-of-max-of--abs)
  + [`nth`](#element--nth), [`argmax`](#argmax--argmin), [`argmin`](#argmax--argmin)
* Relational Constraints (reifiable, combinable with `rolling-stones.core` logical connectives)
  + [`=`](#arithmetic-constraints), [`!=`](#arithmetic-constraints), [`<`](#arithmetic-constraints), [`<=`](#arithmetic-constraints), [`>`](#arithmetic-constraints), [`>=`](#arithmetic-constraints)
* Global Constraints
  + [Distinctness & counting](#distinctness--counting): [`all-different`](#all-different), [`all-different-except-0`](#all-different-except-0), [`nvalue`](#nvalue), [`count`](#count), [`cardinality`](#cardinality), [`sliding-sum`](#sliding-sum)
  + [Membership, lookup & tables](#membership-lookup--tables): [`member`](#member), [`element`](#element--nth), [`assignment`](#assignment), [`table-in`](#table-in--table-notin), [`table-notin`](#table-in--table-notin)
  + [Ordering & symmetry breaking](#ordering--symmetry-breaking): [`increasing`](#increasing-increasing-strict-decreasing--decreasing-strict), [`increasing-strict`](#increasing-increasing-strict-decreasing--decreasing-strict), [`decreasing`](#increasing-increasing-strict-decreasing--decreasing-strict), [`decreasing-strict`](#increasing-increasing-strict-decreasing--decreasing-strict), [`lex<=`](#lex--lex), [`lex<`](#lex--lex), [`value-precede`](#value-precede--value-precede-chain), [`value-precede-chain`](#value-precede--value-precede-chain)
  + [Scheduling & 2D packing](#scheduling--2d-packing): [`disjunctive`](#disjunctive), [`cumulative`](#cumulative), [`diffn`](#diffn)
  + [Sequences & regular expressions](#sequences--regular-expressions): [`regular`](#regular-with-string-automaton--automaton-combinators), [`string->automaton`](#regular-with-string-automaton--automaton-combinators), [`automaton-cat`](#regular-with-string-automaton--automaton-combinators), [`automaton-union`](#regular-with-string-automaton--automaton-combinators), [`automaton-intersect`](#regular-with-string-automaton--automaton-combinators)
  + [Graphs, paths & circuits](#graphs-paths--circuits): [`connected`](#connected), [`acyclic`](#acyclic), [`tree`](#tree), [`path`](#path), [`hcp`](#hcp), [`circuit`](#circuit--subcircuit), [`subcircuit`](#circuit--subcircuit)
* Solving & Diagnostics
  + [`open-session` and `sat/query-session`](AdvancedTopicsTuningDebugging.md#incremental-solving) support repeated feasibility queries against a fixed model
  + [`backbone` and `sat/backbone-session`](AdvancedTopicsTuningDebugging.md#forced-values-backbone) find forced assignments
  + [`:return :solution-report`](#solution-reports) provides explicit status and [`:return :unsat-core`](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores) also explains contradictions
  + [`solve`](#setting-up-the-bounds-for-your-variables) returns a `{var value ...}` solution map (or `nil` if unsatisfiable/timed out); supports [`:timeout`](#timeouts--suboptimal-solutions), [`:timeout-on-conflicts`](#timeouts--suboptimal-solutions), [`:timeout-atom`](#timeouts--suboptimal-solutions), [`:minimize`](#minimizemaximize), [`:maximize`](#minimizemaximize), [`:allow-suboptimal?`](#timeouts--suboptimal-solutions), [`:strategy`](#v20-strategy-selection), [`:opt-strategy`](AdvancedTopicsTuningDebugging.md#2-optimization-strategy-opt-strategy), [`:graph-encoding`](AdvancedTopicsTuningDebugging.md#3-graph-connectivity--cycle-encoding-graph-encoding)
  + [`solutions`](#setting-up-the-bounds-for-your-variables) returns a lazy sequence of all distinct solution maps (or all tied optimal solutions when [`:minimize`](#minimizemaximize) or [`:maximize`](#minimizemaximize) is given)
  + [`stats`](#stats) compiles the model without invoking Sat4j and returns a map of variable, encoding, and constraint counts
  + Call `clojure.core/meta` on any solution to inspect solver statistics (plus `:objective` and `:optimal?` when optimizing)
* Working with Solutions & Graph Constraints
  + [`int-values`](#working-with-fd-solutions) extracts a sub-map of integer-valued keys from a solution
  + [`true-bools`](#working-with-fd-solutions) extracts a set of keys whose value is `true` from a solution
  + [`node-vars`](#graphs-paths--circuits), [`edge-vars`](#graphs-paths--circuits), [`graph-vars`](#graphs-paths--circuits) inspect a graph constraint's Boolean decision variables
  + [`subgraph`](#graphs-paths--circuits), [`subgraphs`](#graphs-paths--circuits), [`subgraph-inits`](#graphs-paths--circuits) extract selected subgraphs from a solution (with `subgraph-inits` ready for Ubergraph)
* Predicates
  + `domain-decl?`, `bool-decl?`, `fd-expr?`, `fd-constraint?`

## Additional Documentation

* [Fixed-Width Bitvectors (`rolling-stones.bv`)](bv.md) — unsigned modular arithmetic and bitwise constraints (`bv/and`, `bv/xor`, `bv/shl`, `bv/rol`, `bv/slice`, `bv/concat`, etc.)
* [Pseudo-Boolean Engine (`rolling-stones.pb`)](pb.md) — lower-level `pb/<=`, `pb/>=`, `pb/=` (accepting weighted maps `{lit coeff}` or `[coeff lit]` pairs), `:minimize`/`:maximize` optimization, IR compilation, and custom Sat4j solver integration
* [Advanced Topics, Tuning, and Debugging](AdvancedTopicsTuningDebugging.md) — solver settings, modeling tips, incremental solving, forced values, and unsatisfiable cores

## AI Disclosure

Version 2.0 was primarily written by Gemini Neon, with design direction from me.
Version 1.0.3 is the most recent version written without the use of AI.

## Acknowledgements

Rolling Stones is built on top of [Sat4j](https://www.sat4j.org/) by Daniel Le Berre and Anne Parrain.

Version 2.0 was inspired by my experience with the Picat programming language, a Prolog dialect with an integrated SAT solver. The finite-domain constraint-to-SAT compiler (`rolling-stones.fd`) draws heavily on research from the SAT-based constraint programming community, in particular:

* Neng-Fa Zhou & Hakan Kjellerstrand, [*Optimizing SAT Encodings for Arithmetic Constraints*](https://doi.org/10.1007/978-3-319-66158-2_43) (CP 2017) -- PicatSAT's binary/log arithmetic encodings, common subexpression elimination, and circuit optimizations.
* Neng-Fa Zhou, [*In Pursuit of an Efficient SAT Encoding for the Hamiltonian Cycle Problem*](https://doi.org/10.1007/978-3-030-58475-7_34) (CP 2020) -- graph preprocessing and distance-based cycle encodings.
* Naoyuki Tamura, Akiko Taga, Satoshi Kitagawa & Mutsunori Banbara, [*Compiling Finite Linear CSP into SAT*](https://doi.org/10.1007/s10601-008-9061-0) (*Constraints* 14(2), 2009; originally CP 2006) -- Sugar's order encoding for finite-domain linear constraints.
* Amit Metodi & Michael Codish, [*Compiling Finite Domain Constraints to SAT with BEE*](https://arxiv.org/abs/1206.3883) (*TPLP* 2012), and the extended version by Michael Codish, Yoav Fekete & Amit Metodi ([arXiv:1308.3937](https://arxiv.org/abs/1308.3937)) -- hybrid SAT encodings and modeling-level constraint simplification.

Several API ergonomics (including regex-to-automaton compilation via `fd/string->automaton`) were also inspired by Alex Engelberg's [Loco](https://github.com/aengelberg/loco) constraint programming library for Clojure.

## License

Copyright © 2016 Mark Engelberg

Distributed under the Eclipse Public License either version 1.0 or (at
your option) any later version.

