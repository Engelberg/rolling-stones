(ns rolling-stones.sat
  (:require [clojure.pprint]
            [clojure.string :as str]))

(def ^:dynamic *timeout-on-conflicts* false)

;; ---------------------------------------------------------------------------
;; Cardinality constraints
;; ---------------------------------------------------------------------------

(defrecord Constraint [type n literals])

(defn at-most [n literals] (->Constraint :at-most n literals))
(defn at-least [n literals] (->Constraint :at-least n literals))
(defn exactly [n literals] (->Constraint :exactly n literals))
(defn constraint? [c] (instance? Constraint c))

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
