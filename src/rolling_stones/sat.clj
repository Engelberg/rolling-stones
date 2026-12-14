(ns rolling-stones.sat
  (:require [clojure.pprint]
            [clojure.string :as str]))

(def ^:dynamic *timeout-on-conflicts* false)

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

(defn IF
  "Logical conditional formula:
   2-arg `(IF test then)` is `(IMP test then)`.
   3-arg `(IF test then else)` is `(AND (IMP test then) (IMP (NOT test) else))`."
  ([test then]
   (IMP test then))
  ([test then else]
   (AND (IMP test then)
        (IMP (NOT test) else))))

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
                  :else (IF t e (step more))))))]
    (step clauses)))

(defn temporary? [var]
  (let [literal (if-let [literal (:literal var)] literal var)]
    (and (symbol? literal)
         (str/starts-with? (name literal) "temp"))))

(defn formula? [x]
  (contains? #{Not And Or Xor Imp Iff} (type x)))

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
