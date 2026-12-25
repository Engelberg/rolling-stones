(ns rolling-stones.sat
  (:require [clojure.pprint]))

(def ^:dynamic *timeout-on-conflicts* false)

(def ^:dynamic *default-solver*
  "Default underlying SAT/PB solver backend: :neon (default) or :sat4j."
  :neon)

;; ---------------------------------------------------------------------------
;; Cardinality & Pseudo-Boolean constraints
;; ---------------------------------------------------------------------------

(defrecord Constraint [type n literals])
(defrecord PBConstraint [op terms rhs])

(defn pb-constraint?
  "Returns true if x is a PBConstraint."
  [x]
  (instance? PBConstraint x))

(defn constraint?
  "Returns true if c is a cardinality or Pseudo-Boolean constraint."
  [c]
  (or (instance? Constraint c) (instance? PBConstraint c)))

(defn- weighted-map->terms [m fn-name]
  (persistent!
    (reduce-kv
      (fn [acc lit weight]
        (when-not (integer? weight)
          (throw (ex-info (str fn-name " weighted map expects {literal integer-weight} entries, "
                               "got non-integer weight " (pr-str weight) " for key " (pr-str lit))
                          {:key lit :weight weight :map m})))
        (conj! acc [weight lit]))
      (transient [])
      m)))

(defn- check-no-map-entries! [literals fn-name]
  (doseq [l literals]
    (when (instance? java.util.Map$Entry l)
      (throw (ex-info (str fn-name " received a MapEntry (e.g. from filtering/seqing a map); "
                           "pass a map {literal weight} for a weighted constraint, "
                           "or regular vectors for unweighted literals")
                      {:entry l})))))

(defn- build-bound-constraint [n literals card-type pb-op fn-name]
  (when-not (integer? n)
    (throw (ex-info (str fn-name " expects an integer bound as its first argument") {:n n})))
  (when (record? literals)
    (throw (ex-info (str fn-name " expects a collection of literals or a weighted map {literal weight}, "
                         "got " (pr-str literals))
                    {:literals literals})))
  (if (map? literals)
    (->PBConstraint pb-op (weighted-map->terms literals fn-name) n)
    (do
      (check-no-map-entries! literals fn-name)
      (->Constraint card-type n literals))))

(defn at-most
  "Cardinality or weighted Pseudo-Boolean upper bound:
   - `(at-most n literals)`: at most `n` literals in `literals` are true.
   - `(at-most n {lit weight, ...})`: weighted sum `sum(weight * lit) <= n`."
  [n literals]
  (build-bound-constraint n literals :at-most :<= "at-most"))

(defn at-least
  "Cardinality or weighted Pseudo-Boolean lower bound:
   - `(at-least n literals)`: at least `n` literals in `literals` are true.
   - `(at-least n {lit weight, ...})`: weighted sum `sum(weight * lit) >= n`."
  [n literals]
  (build-bound-constraint n literals :at-least :>= "at-least"))

(defn exactly
  "Cardinality or weighted Pseudo-Boolean equality:
   - `(exactly n literals)`: exactly `n` literals in `literals` are true.
   - `(exactly n {lit weight, ...})`: weighted sum `sum(weight * lit) = n`."
  [n literals]
  (build-bound-constraint n literals :exactly := "exactly"))

;; ---------------------------------------------------------------------------
;; Symbolic Boolean formulas & literals
;; ---------------------------------------------------------------------------

(defrecord Not [literal])
(def ! ->Not)
(def NOT ->Not)
(defn not? [r] (instance? Not r))

(defmethod clojure.core/print-method Not [x writer]
  (binding [*out* writer]
    (print "(! ")
    (pr (:literal x))
    (print ")")))

(defmethod clojure.pprint/simple-dispatch Not [x]
  (clojure.core/print-method x *out*))

(defrecord And [literals])
(defn AND [& literals]
  (->And literals))
(defn and? [x]
  (instance? And x))

(defrecord Or [literals])
(defn OR [& literals]
  (->Or literals))
(defn or? [x]
  (instance? Or x))

(defrecord Xor [literal1 literal2])
(def XOR ->Xor)
(defn xor? [x]
  (instance? Xor x))

(defrecord Imp [literal1 literal2])
(def IMP ->Imp)
(defn imp? [x]
  (instance? Imp x))

(defrecord Iff [literal1 literal2])
(def IFF ->Iff)
(defn iff? [x]
  (instance? Iff x))

(defn NOR [& literals]
  (NOT (apply OR literals)))

(defn NAND [& literals]
  (NOT (apply AND literals)))

(defn IF-ELSE
  "Logical if-then-else formula:
   `(IF-ELSE test then else)` is `(AND (IMP test then) (IMP (NOT test) else))`."
  [test then else]
  (AND (IMP test then)
       (IMP (NOT test) else)))

(defn COND
  "Cascading mutually-exclusive conditional formula over test/consequent pairs.
   Use `:else` (or `true`) as the test of an optional final fallback branch:
     (COND t1 e1
           t2 e2
           :else e3)
   Note: only `:else` and boolean `true` are treated as unconditional fallbacks;
   other keywords (such as `:raining`) are treated as ordinary Boolean variables."
  [& clauses]
  (when (odd? (count clauses))
    (throw (ex-info "COND requires an even number of test/consequent forms"
                    {:count (count clauses)})))
  (letfn [(step [xs]
            (if (empty? xs)
              true
              (let [[t e & more] xs]
                (cond
                  (or (= t :else) (true? t)) e
                  (false? t) (step more)
                  (empty? more) (IMP t e)
                  :else (IF-ELSE t e (step more))))))]
    (step clauses)))

(defrecord AuxVar [id])

(defn aux-var?
  "Returns true if x is an internal auxiliary variable introduced during compilation."
  [x]
  (let [v (if (not? x) (:literal x) x)]
    (instance? AuxVar v)))

(defn temporary?
  "Returns true if var is a compiler-generated temporary/auxiliary variable."
  [var]
  (aux-var? var))

(defn formula? [x]
  (and (instance? clojure.lang.IRecord x)
       (or (instance? Not x)
           (instance? And x)
           (instance? Or x)
           (instance? Xor x)
           (instance? Imp x)
           (instance? Iff x))))

;; ---------------------------------------------------------------------------
;; Marker protocols for reserved library AST/constraint/literal records
;; ---------------------------------------------------------------------------

(defprotocol ILibraryNode
  "Marker protocol for rolling-stones AST, formula, constraint, expression,
   declaration, and internal literal/variable records."
  (-library-node? [this]))

(defprotocol IInternalLit
  "Marker protocol for internal compiler-generated SAT literals
   (AuxVar, DirectLit, OrderLit, BitLit, BVBitLit)."
  (-internal-lit? [this]))

(defprotocol IDeclaration
  "Marker for variable declarations, which always belong to the background."
  (-declaration? [this]))

(defrecord Labeled [label constraint]
  ILibraryNode
  (-library-node? [_] true))

(defrecord ^:no-doc Tracked [source constraint]
  ILibraryNode
  (-library-node? [_] true))

(defn labeled? [x] (or (instance? Labeled x) (instance? Tracked x)))

(defn label
  "Give one top-level constraint a unique, non-nil label for reports requested
   with :return :unsat-core or :return :unsat-core-all-constraints.
   The constraint is enforced on every solve. Labels never become variables."
  [id constraint]
  (when (nil? id)
    (throw (ex-info "A constraint label cannot be nil" {:label id})))
  (when (or (labeled? constraint) (satisfies? IDeclaration constraint))
    (throw (ex-info "Cannot label a declaration or another labeled constraint"
                    {:label id :constraint constraint})))
  (->Labeled id constraint))

(defn ^:no-doc unlabel [seen item]
  (cond
    (instance? Tracked item) (:constraint item)
    (instance? Labeled item)
    (let [id (:label item)]
      (when (contains? @seen id)
        (throw (ex-info "Duplicate constraint label" {:label id})))
      (vswap! seen conj id)
      (:constraint item))
    :else item))

;; Reader tags expand to ordinary calls. The user's expression runs once,
;; in its original lexical scope, even inside a loop or lazy comprehension.
(defn ^:no-doc track [source constraint]
  (if (or (labeled? constraint) (satisfies? IDeclaration constraint))
    constraint
    (->Tracked source constraint)))

(defn ^:no-doc read-track [form]
  (let [source (cond-> (assoc (select-keys (meta form) [:line :column]) :form form)
                 (and *file* (not= *file* "NO_SOURCE_PATH")) (assoc :file *file*))]
    (list 'rolling-stones.sat/track (list 'quote source) form)))

(defn ^:no-doc read-model [forms]
  (when-not (vector? forms)
    (throw (ex-info "#rs/model expects a literal model vector. Use #rs/track on generated constraints."
                    {:form forms})))
  (with-meta (mapv read-track forms) (meta forms)))

;; Render evaluated comparisons without requiring the FD or BV compilers in core.
(defmulti ^:no-doc diagnostic-form class)
(defmethod diagnostic-form :default [x] x)
(defmethod diagnostic-form Not [x] (list 'sat/! (diagnostic-form (:literal x))))

;; Untagged constraints have only their evaluated value to print.
(doseq [[node op] [[And 'sat/AND] [Or 'sat/OR]]]
  (defmethod diagnostic-form node [{:keys [literals]}]
    (cons op (map diagnostic-form literals))))

(doseq [[node op] [[Xor 'sat/XOR] [Imp 'sat/IMP] [Iff 'sat/IFF]]]
  (defmethod diagnostic-form node [{:keys [literal1 literal2]}]
    (list op (diagnostic-form literal1) (diagnostic-form literal2))))

(defmethod diagnostic-form Constraint [{:keys [type n literals]}]
  (list (symbol "sat" (name type)) n (mapv diagnostic-form literals)))

(defmethod diagnostic-form PBConstraint [{:keys [op terms rhs]}]
  (list (symbol "pb" (name op))
        (mapv (fn [[weight lit]] [weight (diagnostic-form lit)]) terms)
        rhs))

(extend-protocol ILibraryNode
  nil          (-library-node? [_] false)
  Object       (-library-node? [_] false)
  Constraint   (-library-node? [_] true)
  PBConstraint (-library-node? [_] true)
  Not          (-library-node? [_] true)
  And          (-library-node? [_] true)
  Or           (-library-node? [_] true)
  Xor          (-library-node? [_] true)
  Imp          (-library-node? [_] true)
  Iff          (-library-node? [_] true)
  AuxVar       (-library-node? [_] true))

(extend-protocol IInternalLit
  nil          (-internal-lit? [_] false)
  Object       (-internal-lit? [_] false)
  AuxVar       (-internal-lit? [_] true))

(defn library-node?
  "Returns true if x is a rolling-stones formula, constraint, expression,
   declaration, or internal literal record (reserved; not a valid user variable key)."
  [x]
  (and (instance? clojure.lang.IRecord x)
       (boolean (-library-node? x))))

(defn internal-lit?
  "Returns true if x (or its unwrapped literal if negated) is an internal
   compiler-generated SAT literal."
  [x]
  (let [v (if (instance? Not x) (:literal x) x)]
    (and (instance? clojure.lang.IRecord v)
         (boolean (-internal-lit? v)))))

;; ---------------------------------------------------------------------------
;; Tools for working with integer & symbolic variables
;; ---------------------------------------------------------------------------

(def positive? (complement not?))
(def negative? not?)
(defn negate [x] (if (not? x) (:literal x) (NOT x)))

(defn true-integer-variables
  "Returns a set of all the true variables from a collection of integer variables.
   Returns nil if passed nil."
  [coll]
  (when coll
    (into #{} (filter pos?) coll)))

(defn true-symbolic-variables
  "Returns a set of all the true variables from a collection of symbolic variables.
   Returns nil if passed nil."
  [coll]
  (when coll
    (into #{} (remove not?) coll)))
