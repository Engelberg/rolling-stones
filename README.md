# Rolling Stones

*"I can't get no..."*

Rolling Stones is a Clojure interface to a Java satisfaction solver.

A satisfaction solver uses a combination of brute force searching and clever heuristics to determine whether a given Boolean formula is satisfiable, that is, whether an assignment of truth values for the Boolean variables exists that causes the entire formula to be true.

Satisfiability (aka SAT) was the first computer science problem to be proven NP-complete.  Most other NP-complete problems are proven NP-complete by showing that a reduction to SAT exists.  This makes a SAT solver an especially powerful tool, because many interesting problems (NP-complete and otherwise) can be encoded as a SAT problem.  SAT solving heuristics are an area of intensive study in academic research, and recent advancements in SAT solvers allow us to crack many classes of moderately complex SAT problems in short order.

New to version 2.0: Rolling Stones can also solve many types of constraint programming problems that operate on integers with finite domains. It does this by compiling the constraints into Boolean formulas and then applying the Java SAT solver. The performance of the SAT solver on constraint programming problems is competitive with pure constraint programming solvers. The major features that are new in 2.0 are noted in the documentation with the v2.0 label.

New to version 2.0.2: Rolling Stones originally was a wrapper for the Sat4j solver, but now ships with its own SAT solver (also written in Java for speed) as the default solver. Sat4j is still available as an option.

## Usage

Rolling Stones currently requires Clojure 1.9 or higher.

```
[rolling-stones "2.0.2"]

(require '[rolling-stones.core :as sat :refer [! at-least at-most exactly]])
```

### Conjunctive Normal Form

The most efficient way to invoke the SAT solver is to hand it a problem that is already in *conjunctive normal form*, i.e., it is an AND of a bunch ORs.  Each OR is comprised of only plain variables and the NOT of plain variables.

Example of Conjunctive Normal Form (written in infix notation):

p AND (p OR q) AND ((NOT p) OR q OR (NOT r))

The SAT solver expects us to use integers (starting from 1) for our variables, and negative integers represent the NOT of a variable.  If we let 1 stand for p, 2 stand for q, and 3 stand for r, the above formula would be expressed in Clojure as:

`[[1] [1 2] [-1 2 -3]]`

In other words, we create a vector of vectors.  Each inner vector represents an OR clause, and the outer vector represents the overall AND.

We can solve this as follows:

```clojure
=> (sat/solve [[1] [1 2] [-1 2 -3]])
[1 -2 -3]
```

This answer tells us that if variable 1 (p) is set to true and variables 2 and 3 (q and r) are set to false, the overall formula will be true.
A variety of statistics about the solving process are attached as metadata to the solution:

```clojure
=> (meta (sat/solve [[1] [1 2] [-1 2 -3]]))
{:pb-constraints 0,
 :decisions 2,
 :reduced-db 0,
 :root-simplifications 1,
 :conflicts 0,
 :sat-vars 3,
 :reduced-literals 0,
 :card-constraints 0,
 :imported-units 1,
 :starts 1,
 :clauses 3,
 :engine :neon,
 :learned-binary-clauses 1,
 :propagations 3,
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

#### Cardinality Constraints

The underlying SAT solver is especially interesting because it supports additional *constraints* in which you specify that at least, at most, or exactly some number of a set of variables must be true.

Examples of constraints:

`(exactly 2 [1 2 3])` - exactly 2 of the variables 1, 2, 3 must be true

`(at-least 3 [1 -2 3 -4 5])` - at least 3 of 1, -2, 3, -4, 5 must be true

`(at-most 1 [-1 -2 -3])` - at most 1 of -1, -2, -3 must be true

These constraints can be included inside the outer vector.

```clojure
=> (sat/solutions [[-1 2 -3] [1 2 3 4 5] (at-least 3 [2 3 4 5])])
([-1 2 3 4 -5] [-1 2 3 -4 5] [-1 2 -3 4 5] [-1 -2 3 4 5] [-1 2 3 4 5] [1 2 3 -4 5] [1 2 3 4 -5] [1 2 -3 4 5] [1 2 3 4 5])
```

#### Weighted Cardinality Constraints

**v2.0:** `exactly`, `at-least`, and `at-most` constraints can also take *weight maps* which provide a weight for each variable.

Example of weighted constraints:

`(exactly 150 {1 100, -2 50, 3 150})` - the weights must add up to exactly 150, so [1 -2 -3] works (1 is worth 100 and -2 is worth 50) as does [-1 2 3] (3 is worth 150).

#### Optimization

**v2.0:** `sat/solve` and `sat/solutions` also can take an options map, allowing you to find solutions that minimize or maximize the number of true variables from a collection of variables or a weighted map of variables.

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

As you can see, the combination of the speedy underlying Java-based SAT solver and the high-level ease of manipulating symbolic data via Clojure makes for a very powerful combination.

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
- `:timeout-on-conflicts` — Limit on the number of search conflicts (mutually exclusive with `:timeout`). Conflict-based limits are reproducible across machines.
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

When the SAT solver branches on a Boolean variable during search, it has to decide whether to try setting that variable to `true` or `false` first. This choice is called the *phase selection strategy*. By default, the solver uses its built-in phase-saving heuristic (remembering the last polarity assigned to each variable before backtracking).

You can override this behavior in the options map of any solver by passing `:strategy`. The most interesting alternative strategy to be aware of is `:random` which branches randomly:

```clojure
(sat/solve constraints {:strategy :random})
```

See [Phase Selection Strategy](AdvancedTopicsTuningDebugging.md#5-phase-selection-strategy-strategy) for other options.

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
  + [`exactly`](#cardinality-constraints), [`at-least`](#cardinality-constraints), [`at-most`](#cardinality-constraints) (unweighted or [weighted](#weighted-cardinality-constraints))
* Solver options
  + [`:minimize`](#optimization), [`:maximize`](#optimization)
  + [`:timeout`](#timeouts--suboptimal-solutions), [`:timeout-on-conflicts`](#timeouts--suboptimal-solutions), [`:timeout-atom`](#timeouts--suboptimal-solutions), [`:allow-suboptimal?`](#timeouts--suboptimal-solutions)
  + [`:strategy`](#v20-strategy-selection)
  + [`:solver`](AdvancedTopicsTuningDebugging.md#4-solver-backend-selection-solver), [`:threads`](AdvancedTopicsTuningDebugging.md#parallel-solving-threads)
* Manipulating integer solutions
  + Use clojure.core's [`pos?`](#integer-variable-solutions), [`neg?`](#integer-variable-solutions), and [`-`](#integer-variable-solutions)
  + [`true-integer-variables`](#integer-variable-solutions) builds a set of the true integer variables, i.e., the positive integers
* Manipulating symbolic solutions
  + Use rolling-stones.core's [`positive?`](#symbolic-variable-solutions), [`negative?`](#symbolic-variable-solutions), and [`negate`](#symbolic-variable-solutions)
  + [`true-symbolic-variables`](#symbolic-variable-solutions) builds a set of the true symbolic variables, i.e., any Clojure data that isn't a Not.
* Retrieving statistics about the solving process
  + Call clojure.core's [`meta`](#conjunctive-normal-form) on any solution
  + Call solver with `:return :solution-report`
* Return value of nil indicates no solution
* [Incremental solving](AdvancedTopicsTuningDebugging.md#incremental-solving)
  + `open-session`, `session?`, `query-session`, `backbone-session`
  + [`backbone-session`](AdvancedTopicsTuningDebugging.md#forced-values-backbone) finds forced values under temporary assumptions on any session
* [Debugging](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores)
  + `:return :unsat-core/:unsat-core-all-constraints`, `label`, `#rs/track`, `#rs/model` and `print-core`

# **v2.0:** Constraint Programming with rolling-stones

The rolling-stones.core namespace is all about solving formulas involving Boolean variables which can either be true or false. But many logic and discrete optimization problems are best modeled with variables that can take values from a range of integers (known as a "finite domain"). For example, if you wanted to color a map with four colors such that no two adjacent regions share the same color, you might express each region as a variable ranging from 1 to 4, and then set up constraints saying that no two adjacent regions can be an equal number. As another example, one elegant way to solve a sudoku puzzle is to make each cell a variable ranging from 1 to 9, assign the known cells to their specific values, and then add constraints stating that all the cells in a given row/column/sector must be all different.

You can learn more about how integer variables are encoded in the [advanced guide](AdvancedTopicsTuningDebugging.md#1-per-variable-encoding-hints-encoding).

The rolling-stones.fd namespace (fd stands for "finite domain") is the home for all the functions that let you set up and constrain these integer variables. There are a number of useful built-in constraints in fd, and you can combine these with logical constraints built with the logical formula constructors from rolling-stones.core, so you'll want to require both namespaces.

## Usage

```clojure
(require '[rolling-stones.core :as sat :refer [! NOT AND OR XOR IFF IMP NOR NAND IF-ELSE COND at-least at-most exactly]])
(require '[rolling-stones.fd :as fd])
```

### Setting up the bounds for your variables

As with the other rolling-stones functions, variables in `fd` can be represented by almost any Clojure data. Most commonly, your variables will be keywords (e.g., `:x`), symbols (e.g., `'x`), coordinates (e.g., `[5 7]`), or vectors representing subscripted variables (e.g., `[:a 1]` denoting `a_1`).

Some things you can't use as variable names: numbers, Booleans (`true`/`false`), `nil`, and rolling-stones formula, expression, or constraint records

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

Another useful mix of integer and Boolean expressions can be seen in `fd/if-else`, which makes conditional arithmetic constraints possible.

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

rolling-stones/fd comes with a number of useful constraints that operate efficiently on multiple variables at once. In constraint programming lingo, these are called "global constraints".

If you're new to constraint programming, I recommend checking out the in-depth [Gallery of Global Constraints](GalleryOfGlobalConstraints.md) which gives an explanation and brief example of each constraint. If you're already familiar with constraint programming, this brief summary of the supported constraints may suffice.

---

### Distinctness & Counting

* [`all-different`](GalleryOfGlobalConstraints.md#all-different) - `(fd/all-different [:a :b :c])` - `:a`, `:b`, `:c` all take distinct values (e.g., [Sudoku](test/rolling_stones/sudoku.clj))
* [`all-different-except-0`](GalleryOfGlobalConstraints.md#all-different-except-0) - `(fd/all-different-except-0 [:t1 :t2 :t3 :t4])` - all non-zero values are distinct, while `0` may repeat (e.g., unassigned slots)
* [`nvalue`](GalleryOfGlobalConstraints.md#nvalue) - `(fd/nvalue [:a :b :c :d])` (expression) or `(fd/nvalue [:a :b :c :d] :k)` (constraint) - number of distinct values taken across `[:a :b :c :d]` (e.g., `{:minimize (fd/nvalue colors)}`)
* [`count`](GalleryOfGlobalConstraints.md#count) - `(fd/count [:a :b :c] 1)` (expression) or `(fd/count [:a :b :c] 1 2)` (constraint) - number of elements in `[:a :b :c]` equal to `1` (value and count may be constants or expressions)
* [`cardinality`](GalleryOfGlobalConstraints.md#cardinality) - `(fd/cardinality [:a :b :c :d :e] {1 2, 2 2, 3 1})` - global cardinality constraint (GCC): `1` appears 2 times, `2` appears 2 times, `3` appears 1 time (optional `{:closed true}`)
* [`sliding-sum`](GalleryOfGlobalConstraints.md#sliding-sum) - `(fd/sliding-sum 1 2 4 [:d1 :d2 :d3 :d4 :d5 :d6])` - every contiguous 4-element window sums to between `1` and `2` (e.g., shift rostering)

### Membership, Lookup & Tables

* [`member`](GalleryOfGlobalConstraints.md#member) - `(fd/member (fd/+ :x :y) #{3 11})` - expression takes a value in the given set/collection (reifiable)
* [`element`](GalleryOfGlobalConstraints.md#element--nth) - `(fd/element :item [15 40 25 60] :cost)` - relational lookup: `coll[:item] = :cost` (0-based; optional `{:base 1}`)
* [`nth`](GalleryOfGlobalConstraints.md#element--nth) - `(fd/nth [15 40 25 60] :item)` - expression-valued lookup `coll[:item]` usable inside arithmetic and objectives (0-based; optional `{:base 1}`)
* [`assignment`](GalleryOfGlobalConstraints.md#assignment) - `(fd/assignment [:w0 :w1 :w2] [:j0 :j1 :j2])` - inverse permutation channeling: `workers[i] = j` iff `jobs[j] = i` (0-based; optional `{:base 1}`)
* [`table-in`](GalleryOfGlobalConstraints.md#table-in--table-notin) - `(fd/table-in [:size :color] [[1 1] [1 2] [2 3]])` - `[:size :color]` must equal one of the allowed integer tuples
* [`table-notin`](GalleryOfGlobalConstraints.md#table-in--table-notin) - `(fd/table-notin [:x :y] [[1 2] [2 1]])` - `[:x :y]` must not equal any of the forbidden integer tuples

### Ordering & Symmetry Breaking

* [`increasing`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict) / [`increasing-strict`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict) - `(fd/increasing [:a :b :c])` / `(fd/increasing-strict [:a :b :c])` - `:a <= :b <= :c` or `:a < :b < :c` (reifiable)
* [`decreasing`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict) / [`decreasing-strict`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict) - `(fd/decreasing [:a :b :c])` / `(fd/decreasing-strict [:a :b :c])` - `:a >= :b >= :c` or `:a > :b > :c` (reifiable)
* [`lex<=`](GalleryOfGlobalConstraints.md#lex--lex) / [`lex<`](GalleryOfGlobalConstraints.md#lex--lex) - `(fd/lex<= [:a1 :a2] [:b1 :b2])` / `(fd/lex< [:a1 :a2] [:b1 :b2])` - lexicographic (dictionary) comparison of two vectors (e.g., breaking row/column symmetry)
* [`value-precede`](GalleryOfGlobalConstraints.md#value-precede--value-precede-chain) - `(fd/value-precede 1 2 [:a :b :c])` - if `2` appears in `[:a :b :c]`, `1` must appear at an earlier index
* [`value-precede-chain`](GalleryOfGlobalConstraints.md#value-precede--value-precede-chain) - `(fd/value-precede-chain [1 2 3] [:a :b :c])` - first occurrences of `1`, `2`, `3` appear in that order (eliminates `k!` label symmetries)

### Weighted Sums & Aggregation Expressions

* [`sum`](GalleryOfGlobalConstraints.md#sum--scalar-product) - `(fd/sum [:a :b :c])` - `:a + :b + :c`
* [`scalar-product`](GalleryOfGlobalConstraints.md#sum--scalar-product) - `(fd/scalar-product {:apples 3, :bananas 5, :cherries 9})` - `3*apples + 5*bananas + 9*cherries` (also accepts `[[3 :apples] ...]` or `[3 5 9] [:apples :bananas :cherries]`; e.g., Knapsack problem)
* [`min-of`](GalleryOfGlobalConstraints.md#min-of-max-of--abs) / [`max-of`](GalleryOfGlobalConstraints.md#min-of-max-of--abs) - `(fd/min-of :x :y :z)` / `(fd/max-of :x :y :z)` - minimum or maximum of FD expressions (also accepts a collection; e.g., makespan)
* [`abs`](GalleryOfGlobalConstraints.md#min-of-max-of--abs) - `(fd/abs (fd/- :x 3))` - absolute value `|:x - 3|` (e.g., Manhattan distance)
* [`argmax`](GalleryOfGlobalConstraints.md#argmax--argmin) / [`argmin`](GalleryOfGlobalConstraints.md#argmax--argmin) - `(fd/argmax [:a :b :c])` / `(fd/argmin [:a :b :c])` - `0` if `:a` is the max/min, `1` if `:b` is the max/min, etc. (first index on ties; optional `{:base 1}`)

### Scheduling & 2D Packing

* [`disjunctive`](GalleryOfGlobalConstraints.md#disjunctive) - `(fd/disjunctive [:s1 :s2 :s3] [3 2 4])` - 1D non-overlapping tasks with given start times and durations on a single machine
* [`cumulative`](GalleryOfGlobalConstraints.md#cumulative) - `(fd/cumulative [:s1 :s2 :s3] [3 2 2] [2 2 1] 3)` - tasks with given start times, durations, and resource demands may overlap as long as total simultaneous usage stays `<= 3` (e.g., crew or CPU scheduling)
* [`diffn`](GalleryOfGlobalConstraints.md#diffn) - `(fd/diffn [[:x1 :y1 2 2] [:x2 :y2 2 1]])` - 2D non-overlapping rectangles `[x y width height]` (also accepts 4-arg `xs ys dxs dys`; e.g., 2D packing/tiling)

### Sequences & Regular Expressions

* [`regular`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators) - `(fd/regular [:c0 :c1 :c2 :c3 :c4] "0*1{2}0+10*")` - sequence matches a regex string or DFA/NFA automaton map (e.g., Nonograms, shift patterns)
* [`string->automaton`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators) - `(fd/string->automaton "0*1{2}0*")` - compiles an integer-symbol regex string into an automaton map
* [`automaton-cat`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators) / [`automaton-union`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators) / [`automaton-intersect`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators) - compose automata by concatenation, alternation, or intersection

### Graphs, Paths & Circuits

Graph constraints accept [Ubergraph](https://github.com/Engelberg/ubergraph#usage)-style inputs (edge lists, adjacency maps, or edge maps), use nodes `v` and edges `[u v]` as Boolean decision variables, accept `{:directed :multigraph :spanning :node-var-fn :edge-var-fn}`, and work with `fd/subgraph`, `fd/subgraphs`, `fd/subgraph-inits`, `fd/node-vars`, `fd/edge-vars`, and `fd/graph-vars`.

* [`connected`](GalleryOfGlobalConstraints.md#connected) - `(fd/connected g {:spanning #{:a :c}})` - selected subgraph is connected (or strongly connected if `:directed true`)
* [`acyclic`](GalleryOfGlobalConstraints.md#acyclic) - `(fd/acyclic g {:spanning true})` - selected subgraph has no cycles (forest, or DAG if `:directed true`)
* [`tree`](GalleryOfGlobalConstraints.md#tree) - `(fd/tree g {:spanning true})` - selected subgraph is a tree (spanning tree with `:spanning true`, Steiner tree with `:spanning #{...}`, or arborescence if `:directed true`)
* [`path`](GalleryOfGlobalConstraints.md#path) - `(fd/path g :a :d {:spanning true})` - simple path from source to dest (endpoints may be a node, collection/set, predicate, or `{node bool-expr}` map)
* [`hcp`](GalleryOfGlobalConstraints.md#hcp) - `(fd/hcp g {:spanning true})` - single cycle over graph `g` (Hamiltonian cycle / TSP with `:spanning true`)
* [`circuit`](GalleryOfGlobalConstraints.md#circuit--subcircuit) / [`subcircuit`](GalleryOfGlobalConstraints.md#circuit--subcircuit) - `(fd/circuit [:s0 :s1 :s2])` / `(fd/subcircuit [:s0 :s1 :s2 :s3])` - single Hamiltonian cycle (or optional-visit subcircuit where omitted nodes satisfy `s[i] = i`) over successor variables (0-based; optional `{:base 1}`)

---

### Negating and reifying FD constraints

Not every FD constraint can appear inside an arbitrary Boolean formula. **Direct negation** means wrapping a top-level constraint in `NOT` (or `!`), whereas **reification** means introducing a Boolean truth value for the constraint so it can appear inside `IMP`, `OR`, `IFF`, `XOR`, `IF-ELSE`, `at-most`/`at-least`/`exactly`, the test position of `fd/if-else`, or arithmetic via `fd/bool->int`. Constraints that support neither must be posted as positive top-level constraints (or inside a top-level `AND`).

| Construct | Direct negation | Reification |
| :--- | :---: | :---: |
| FD relations (`=`, `!=`, `<`, `<=`, `>`, `>=`), `member`, `count`, `increasing`/`decreasing` variants, `sliding-sum` | Yes | Yes |
| `table-in`, `table-notin`, `lex<`, `lex<=` | Yes | No |
| `all-different`, `all-different-except-0`, `cardinality`, `element`, `disjunctive`, `diffn`, `cumulative` | No | No |
| Graph constraints (`connected`, `acyclic`, `tree`, `path`, `hcp`), `circuit`, `subcircuit`, `regular`, 2-arg `nvalue` (use `(fd/= (fd/nvalue xs) k)` to reify), `assignment`, `value-precede`, `value-precede-chain` | No | No |

```clojure
;; Direct negation of a negatable constraint (equivalent to (fd/lex< [:c :d] [:a :b]))
=> (fd/solve [(fd/in-all [:a :b :c :d] 0 1)
              (NOT (fd/lex<= [:a :b] [:c :d]))])
{:a 1, :b 1, :c 0, :d 1}

;; Reification example: a constraint inside an implication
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
  + [`sum`](GalleryOfGlobalConstraints.md#sum--scalar-product), [`scalar-product`](GalleryOfGlobalConstraints.md#sum--scalar-product)
  + [`min-of`](GalleryOfGlobalConstraints.md#min-of-max-of--abs), [`max-of`](GalleryOfGlobalConstraints.md#min-of-max-of--abs), [`abs`](GalleryOfGlobalConstraints.md#min-of-max-of--abs)
  + [`nth`](GalleryOfGlobalConstraints.md#element--nth), [`argmax`](GalleryOfGlobalConstraints.md#argmax--argmin), [`argmin`](GalleryOfGlobalConstraints.md#argmax--argmin), 1-arg [`nvalue`](GalleryOfGlobalConstraints.md#nvalue), 2-arg [`count`](GalleryOfGlobalConstraints.md#count)
* Relational Constraints (reifiable, combinable with `rolling-stones.core` logical connectives)
  + [`=`](#arithmetic-constraints), [`!=`](#arithmetic-constraints), [`<`](#arithmetic-constraints), [`<=`](#arithmetic-constraints), [`>`](#arithmetic-constraints), [`>=`](#arithmetic-constraints)
* Global Constraints
  + [Distinctness & counting](#distinctness--counting): [`all-different`](GalleryOfGlobalConstraints.md#all-different), [`all-different-except-0`](GalleryOfGlobalConstraints.md#all-different-except-0), [`nvalue`](GalleryOfGlobalConstraints.md#nvalue), [`count`](GalleryOfGlobalConstraints.md#count), [`cardinality`](GalleryOfGlobalConstraints.md#cardinality), [`sliding-sum`](GalleryOfGlobalConstraints.md#sliding-sum)
  + [Membership, lookup & tables](#membership-lookup--tables): [`member`](GalleryOfGlobalConstraints.md#member), [`element`](GalleryOfGlobalConstraints.md#element--nth), [`assignment`](GalleryOfGlobalConstraints.md#assignment), [`table-in`](GalleryOfGlobalConstraints.md#table-in--table-notin), [`table-notin`](GalleryOfGlobalConstraints.md#table-in--table-notin)
  + [Ordering & symmetry breaking](#ordering--symmetry-breaking): [`increasing`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict), [`increasing-strict`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict), [`decreasing`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict), [`decreasing-strict`](GalleryOfGlobalConstraints.md#increasing-increasing-strict-decreasing--decreasing-strict), [`lex<=`](GalleryOfGlobalConstraints.md#lex--lex), [`lex<`](GalleryOfGlobalConstraints.md#lex--lex), [`value-precede`](GalleryOfGlobalConstraints.md#value-precede--value-precede-chain), [`value-precede-chain`](GalleryOfGlobalConstraints.md#value-precede--value-precede-chain)
  + [Scheduling & 2D packing](#scheduling--2d-packing): [`disjunctive`](GalleryOfGlobalConstraints.md#disjunctive), [`cumulative`](GalleryOfGlobalConstraints.md#cumulative), [`diffn`](GalleryOfGlobalConstraints.md#diffn)
  + [Sequences & regular expressions](#sequences--regular-expressions): [`regular`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators), [`string->automaton`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators), [`automaton-cat`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators), [`automaton-union`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators), [`automaton-intersect`](GalleryOfGlobalConstraints.md#regular-with-string-automaton--automaton-combinators)
  + [Graphs, paths & circuits](#graphs-paths--circuits): [`connected`](GalleryOfGlobalConstraints.md#connected), [`acyclic`](GalleryOfGlobalConstraints.md#acyclic), [`tree`](GalleryOfGlobalConstraints.md#tree), [`path`](GalleryOfGlobalConstraints.md#path), [`hcp`](GalleryOfGlobalConstraints.md#hcp), [`circuit`](GalleryOfGlobalConstraints.md#circuit--subcircuit), [`subcircuit`](GalleryOfGlobalConstraints.md#circuit--subcircuit)
* Solving & Diagnostics
  + [`backbone`](AdvancedTopicsTuningDebugging.md#forced-values-backbone) find forced assignments
  + [`solve`](#setting-up-the-bounds-for-your-variables) returns a `{var value ...}` solution map (or `nil` if unsatisfiable/timed out); supports [`:timeout`](#timeouts--suboptimal-solutions), [`:timeout-on-conflicts`](#timeouts--suboptimal-solutions), [`:timeout-atom`](#timeouts--suboptimal-solutions), [`:minimize`](#minimizemaximize), [`:maximize`](#minimizemaximize), [`:allow-suboptimal?`](#timeouts--suboptimal-solutions), [`:solver`](AdvancedTopicsTuningDebugging.md#4-solver-backend-selection-solver), [`:threads`](AdvancedTopicsTuningDebugging.md#parallel-solving-threads), [`:strategy`](#v20-strategy-selection), [`:opt-strategy`](AdvancedTopicsTuningDebugging.md#2-optimization-strategy-opt-strategy), [`:graph-encoding`](AdvancedTopicsTuningDebugging.md#3-graph-connectivity--cycle-encoding-graph-encoding), [`:return :solution-report`](AdvancedTopicsTuningDebugging.md#solution-reports), [`:return :unsat-core`](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores).
  + [`solutions`](#setting-up-the-bounds-for-your-variables) returns a lazy sequence of all distinct solution maps (or all tied optimal solutions when [`:minimize`](#minimizemaximize) or [`:maximize`](#minimizemaximize) is given)
  + [`stats`](#stats) compiles the model without invoking the SAT solver and returns a map of variable, encoding, and constraint counts
  + Call `clojure.core/meta` on any solution to inspect solver statistics (plus `:objective` and `:optimal?` when optimizing)
* Working with Solutions & Graph Constraints
  + [`int-values`](#working-with-fd-solutions) extracts a sub-map of integer-valued keys from a solution
  + [`true-bools`](#working-with-fd-solutions) extracts a set of keys whose value is `true` from a solution
  + [`node-vars`](GalleryOfGlobalConstraints.md#graphs-paths--circuits), [`edge-vars`](GalleryOfGlobalConstraints.md#graphs-paths--circuits), [`graph-vars`](GalleryOfGlobalConstraints.md#graphs-paths--circuits) inspect a graph constraint's Boolean decision variables
  + [`subgraph`](GalleryOfGlobalConstraints.md#graphs-paths--circuits), [`subgraphs`](GalleryOfGlobalConstraints.md#graphs-paths--circuits), [`subgraph-inits`](GalleryOfGlobalConstraints.md#graphs-paths--circuits) extract selected subgraphs from a solution (with `subgraph-inits` ready for Ubergraph)
* Predicates
  + `domain-decl?`, `bool-decl?`, `fd-expr?`, `fd-constraint?`

## Additional Documentation

* [Gallery of Global Constraints](GalleryOfGlobalConstraints.md) — in-depth guide with docstrings, use cases, and runnable examples for every global constraint in `rolling-stones.fd`
* [Fixed-Width Bitvectors (`rolling-stones.bv`)](bv.md) — unsigned modular arithmetic and bitwise constraints (`bv/and`, `bv/xor`, `bv/shl`, `bv/rol`, `bv/slice`, `bv/concat`, etc.)
* [Pseudo-Boolean Engine (`rolling-stones.pb`)](pb.md) — lower-level `pb/<=`, `pb/>=`, `pb/=` (accepting weighted maps `{lit coeff}` or `[coeff lit]` pairs), `:minimize`/`:maximize` optimization, IR compilation, and custom Sat4j solver integration
* [Advanced Topics, Tuning, and Debugging](AdvancedTopicsTuningDebugging.md) — solver settings, modeling tips, incremental solving, forced values, and unsatisfiable cores
* [Plethora of Puzzles](https://github.com/Engelberg/plethora-of-puzzles) — a companion repository of logic, constraint, and optimization puzzles solved with Rolling Stones

## AI Disclosure

Version 2.0 was primarily written by Gemini Neon, with design direction from me. Incremental solving and unsatisfiable core features were primarily written by Astra 6.3.
Version 2.0.2 features a new SAT solver written by Gemini Neon.
Version 1.0.3 is the most recent version written without the use of AI.

## Acknowledgements

Rolling Stones was originally built on top of [Sat4j](https://www.sat4j.org/) by Daniel Le Berre and Anne Parrain.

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

