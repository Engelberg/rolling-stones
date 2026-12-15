(ns rolling-stones.core
  (:require [clojure.spec.alpha :as s]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]))

(defmacro ^:private defclone
  "Clone a var from another namespace, preserving its metadata."
  [name orig]
  `(do
     (def ~name ~orig)
     (alter-meta! (var ~name) merge (dissoc (meta (var ~orig)) :name :ns))))

;; ---------------------------------------------------------------------------
;; Cloned formula, constraint, and variable-manipulation API from rolling-stones.sat
;; ---------------------------------------------------------------------------

(defclone at-most sat/at-most)
(defclone at-least sat/at-least)
(defclone exactly sat/exactly)
(defclone constraint? sat/constraint?)

(defclone ! sat/!)
(defclone NOT sat/NOT)
(defclone not? sat/not?)

(defclone AND sat/AND)
(defclone and? sat/and?)
(defclone OR sat/OR)
(defclone or? sat/or?)
(defclone XOR sat/XOR)
(defclone xor? sat/xor?)
(defclone IMP sat/IMP)
(defclone imp? sat/imp?)
(defclone IFF sat/IFF)
(defclone iff? sat/iff?)
(defclone NOR sat/NOR)
(defclone NAND sat/NAND)
(defclone IF-ELSE sat/IF-ELSE)
(defclone COND sat/COND)

(defclone temporary? sat/temporary?)
(defclone formula? sat/formula?)

(defclone positive? sat/positive?)
(defclone negative? sat/negative?)
(defclone negate sat/negate)
(defclone true-integer-variables sat/true-integer-variables)
(defclone true-symbolic-variables sat/true-symbolic-variables)

;; ---------------------------------------------------------------------------
;; Option normalization helper for 1-, 2-, and 3-arity core solver entry points
;; ---------------------------------------------------------------------------

(defn- normalize-core-objective
  "Convert a core :minimize / :maximize specification into pb's [[weight lit] ...] form.
   Accepts either:
   - a weighted map {literal integer-weight, ...}
   - an unweighted collection of literals (each with weight 1)"
  [opt-key obj int-mode?]
  (cond
    (record? obj)
    (throw (ex-info (str opt-key " expects a weighted map {literal weight} or a collection of literals, "
                         "got " (pr-str obj))
                    {:opt opt-key :objective obj}))

    (map? obj)
    (persistent!
      (reduce-kv
        (fn [acc lit weight]
          (when-not (integer? weight)
            (throw (ex-info (str opt-key " weighted map expects {literal integer-weight} entries, "
                                 "got non-integer weight " (pr-str weight) " for key " (pr-str lit))
                            {:opt opt-key :key lit :weight weight :objective obj})))
          (when (and int-mode? (not (and (integer? lit) (not (zero? lit)))))
            (throw (ex-info (str opt-key " in rolling-stones.core/solve expects non-zero integer literals as map keys, "
                                 "got " (pr-str lit))
                            {:opt opt-key :key lit :weight weight :objective obj})))
          (conj! acc [weight lit]))
        (transient [])
        obj))

    (coll? obj)
    (persistent!
      (reduce
        (fn [acc lit]
          (when (instance? java.util.Map$Entry lit)
            (throw (ex-info (str opt-key " received a MapEntry (e.g. from filtering/seqing a map); "
                                 "pass a map {literal weight} for a weighted objective, "
                                 "or regular literals for unweighted counting")
                            {:opt opt-key :entry lit})))
          (when (and int-mode? (not (and (integer? lit) (not (zero? lit)))))
            (throw (ex-info (str opt-key " in rolling-stones.core/solve expects a weighted map {int-lit weight} "
                                 "or a collection of non-zero integer literals, got " (pr-str lit))
                            {:opt opt-key :literal lit :objective obj})))
          (conj! acc [1 lit]))
        (transient [])
        obj))

    :else
    (throw (ex-info (str opt-key " expects a weighted map {literal weight} or a collection of literals, "
                         "got " (pr-str obj))
                    {:opt opt-key :objective obj}))))

(defn- normalize-core-opts [opts int-mode?]
  (let [opts (pb/validate-solver-opts! opts)]
    (cond-> opts
      (some? (:minimize opts))
      (assoc :minimize (normalize-core-objective :minimize (:minimize opts) int-mode?))
      (some? (:maximize opts))
      (assoc :maximize (normalize-core-objective :maximize (:maximize opts) int-mode?)))))

(defn- ->opts
  ([timeout-or-opts int-mode?]
   (cond
     (nil? timeout-or-opts) {}
     (map? timeout-or-opts) (normalize-core-opts timeout-or-opts int-mode?)
     :else (pb/validate-solver-opts! timeout-or-opts)))
  ([timeout timeout-atom _int-mode?]
   (pb/validate-solver-opts!
     (cond-> {}
       (some? timeout) (assoc :timeout timeout)
       (some? timeout-atom) (assoc :timeout-atom timeout-atom)))))

;; ---------------------------------------------------------------------------
;; Specs
;; ---------------------------------------------------------------------------

(s/def ::constraint sat/constraint?)
(s/def ::pb-constraint pb/pb-constraint?)
(s/def ::numeric-clause (s/coll-of (s/and int? #(not= % 0))
                                   :into []))
(s/def ::symbolic-clause (s/coll-of any? :into []))
(s/def ::symbolic-formula sat/formula?)
(s/def ::timeout-or-opts (s/nilable (s/or :timeout pos-int? :opts map?)))
(s/def ::timeout-atom (s/nilable #(instance? clojure.lang.IAtom %)))

;; ---------------------------------------------------------------------------
;; Integer CNF / PB solvers
;; ---------------------------------------------------------------------------

(s/fdef solve
        :args (s/cat :clauses (s/coll-of (s/or :constraint ::constraint
                                               :pb-constraint ::pb-constraint
                                               :clause ::numeric-clause)
                                         :into ())
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/nilable ::numeric-clause))

(defn solve
  "Takes a formula in integer CNF form (vector of clauses, cardinality constraints,
   and/or PBConstraints) and optional timeout (ms) or options map (supporting
   :timeout, :timeout-on-conflicts, :timeout-atom, :minimize, :maximize,
   :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy), or timeout + timeout-atom.
   :minimize and :maximize accept a weighted map {int-lit weight} or a collection of int literals.
   Returns solution vector or nil if no solution exists. Stats attached as metadata."
  ([clauses] (pb/solve-pb clauses))
  ([clauses timeout-or-opts] (pb/solve-pb clauses (->opts timeout-or-opts true)))
  ([clauses timeout timeout-atom] (pb/solve-pb clauses (->opts timeout timeout-atom true))))

(s/fdef solutions
        :args (s/cat :clauses (s/coll-of (s/or :constraint ::constraint
                                               :pb-constraint ::pb-constraint
                                               :clause ::numeric-clause)
                                         :into ())
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/* ::numeric-clause))

(defn solutions
  "Takes a formula in integer CNF form (vector of clauses, cardinality constraints,
   and/or PBConstraints) and optional timeout (ms) or options map (supporting
   :timeout, :timeout-on-conflicts, :timeout-atom, :minimize, :maximize,
   :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy), or timeout + timeout-atom.
   With :minimize or :maximize, enumerate only globally optimal solutions.
   :distinct-by accepts a sequence or set of positive variable IDs from the model
   or objective. Return one complete solution per combination of their values.
   [] yields at most one solution.
   Returns lazy sequence of solutions. Stats attached as metadata to each solution."
  ([clauses] (pb/solutions-pb clauses))
  ([clauses timeout-or-opts] (pb/solutions-pb clauses (->opts timeout-or-opts true)))
  ([clauses timeout timeout-atom] (pb/solutions-pb clauses (->opts timeout timeout-atom true))))

;; ---------------------------------------------------------------------------
;; Symbolic CNF / PB solvers
;; ---------------------------------------------------------------------------

(s/fdef solve-symbolic-cnf
        :args (s/cat :clauses (s/coll-of (s/or :clause ::symbolic-clause
                                               :constraint ::constraint
                                               :pb-constraint ::pb-constraint)
                                         :into ())
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/nilable ::symbolic-clause))

(defn solve-symbolic-cnf
  "Takes a formula in symbolic CNF form (vector of clauses, cardinality constraints,
   and/or PBConstraints over arbitrary Clojure data and ! literals) and optional
   timeout (ms) or options map (supporting :timeout, :timeout-on-conflicts, :timeout-atom,
   :minimize, :maximize, :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy),
   or timeout + timeout-atom.
   :minimize and :maximize accept a weighted map {literal weight} or a collection of literals.
   Returns solution or nil if no solution exists. Stats attached as metadata."
  ([clauses] (pb/solve-symbolic-pb clauses {:formula-mode? false}))
  ([clauses timeout-or-opts]
   (pb/solve-symbolic-pb clauses (assoc (->opts timeout-or-opts false) :formula-mode? false)))
  ([clauses timeout timeout-atom]
   (pb/solve-symbolic-pb clauses (assoc (->opts timeout timeout-atom false) :formula-mode? false))))

(s/fdef solutions-symbolic-cnf
        :args (s/cat :clauses (s/coll-of (s/or :clause ::symbolic-clause
                                               :constraint ::constraint
                                               :pb-constraint ::pb-constraint)
                                         :into ())
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/* ::symbolic-clause))

(defn solutions-symbolic-cnf
  "Takes a formula in symbolic CNF form (vector of clauses, cardinality constraints,
   and/or PBConstraints over arbitrary Clojure data and ! literals) and optional
   timeout (ms) or options map (supporting :timeout, :timeout-on-conflicts, :timeout-atom,
   :minimize, :maximize, :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy),
   or timeout + timeout-atom.
   With :minimize or :maximize, enumerate only globally optimal solutions.
   :distinct-by accepts a sequence or set of symbolic variable keys. Return one
   complete solution per combination of their values. [] yields at most one solution.
   Returns lazy sequence of solutions. Stats attached as metadata to each solution."
  ([clauses] (pb/solutions-symbolic-pb clauses {:formula-mode? false}))
  ([clauses timeout-or-opts]
   (pb/solutions-symbolic-pb clauses (assoc (->opts timeout-or-opts false) :formula-mode? false)))
  ([clauses timeout timeout-atom]
   (pb/solutions-symbolic-pb clauses (assoc (->opts timeout timeout-atom false) :formula-mode? false))))

;; ---------------------------------------------------------------------------
;; Symbolic Formula solvers (polarity-aware post/reify + PB + cardinality)
;; ---------------------------------------------------------------------------

(s/fdef solve-symbolic-formula
        :args (s/cat :formula-or-formulas
                     (s/alt :single-formula (s/or :formula ::symbolic-formula
                                                  :constraint ::constraint
                                                  :pb-constraint ::pb-constraint
                                                  :boolean boolean?
                                                  :var (complement sequential?))
                            :multiple-formulas (s/coll-of any? :into ()))
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/nilable ::symbolic-clause))

(defn solve-symbolic-formula
  "Takes a symbolic formula or collection of formulas, cardinality constraints,
   and/or PBConstraints built with AND, OR, XOR, IFF, NAND, NOR, IMP, IF-ELSE, COND, NOT,
   at-most, at-least, exactly, and arbitrary Clojure variables.
   Supports nested/reified cardinality and PB constraints, plus optional timeout (ms),
   options map (:timeout, :timeout-on-conflicts, :timeout-atom, :minimize, :maximize,
   :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy), or timeout + timeout-atom.
   :minimize and :maximize accept a weighted map {formula-or-literal weight} or a collection of literals/formulas.
   Returns solution or nil if no solution exists. Stats attached as metadata."
  ([wffs] (pb/solve-symbolic-pb wffs {:formula-mode? true}))
  ([wffs timeout-or-opts]
   (pb/solve-symbolic-pb wffs (assoc (->opts timeout-or-opts false) :formula-mode? true)))
  ([wffs timeout timeout-atom]
   (pb/solve-symbolic-pb wffs (assoc (->opts timeout timeout-atom false) :formula-mode? true))))

(s/fdef solutions-symbolic-formula
        :args (s/cat :formula-or-formulas
                     (s/alt :single-formula (s/or :formula ::symbolic-formula
                                                  :constraint ::constraint
                                                  :pb-constraint ::pb-constraint
                                                  :boolean boolean?
                                                  :var (complement sequential?))
                            :multiple-formulas (s/coll-of any? :into ()))
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/* ::symbolic-clause))

(defn solutions-symbolic-formula
  "Takes a symbolic formula or collection of formulas, cardinality constraints,
   and/or PBConstraints and optional timeout (ms), options map (supporting :timeout,
   :timeout-on-conflicts, :timeout-atom, :minimize, :maximize, :allow-suboptimal?,
   :opt-strategy, :solver-fn, :strategy), or timeout + timeout-atom.
   With :minimize or :maximize, enumerate only globally optimal solutions.
   :distinct-by accepts a sequence or set of symbolic variable keys. Return one
   complete solution per combination of their values. [] yields at most one solution.
   Returns lazy sequence of distinct solutions. Stats attached as metadata."
  ([wffs] (pb/solutions-symbolic-pb wffs {:formula-mode? true}))
  ([wffs timeout-or-opts]
   (pb/solutions-symbolic-pb wffs (assoc (->opts timeout-or-opts false) :formula-mode? true)))
  ([wffs timeout timeout-atom]
   (pb/solutions-symbolic-pb wffs (assoc (->opts timeout timeout-atom false) :formula-mode? true))))
