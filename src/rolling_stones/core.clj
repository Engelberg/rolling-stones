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
(defclone IF sat/IF)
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

(defn- ->opts
  ([timeout-or-opts]
   (cond
     (nil? timeout-or-opts) {}
     (map? timeout-or-opts) timeout-or-opts
     :else {:timeout timeout-or-opts}))
  ([timeout timeout-atom]
   (cond-> {}
     timeout (assoc :timeout timeout)
     timeout-atom (assoc :timeout-atom timeout-atom))))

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
   :timeout, :timeout-atom, :minimize, :maximize, :solver-fn, :strategy), or timeout + timeout-atom.
   Returns solution vector or nil if no solution exists. Stats attached as metadata."
  ([clauses] (pb/solve-pb clauses))
  ([clauses timeout-or-opts] (pb/solve-pb clauses (->opts timeout-or-opts)))
  ([clauses timeout timeout-atom] (pb/solve-pb clauses (->opts timeout timeout-atom))))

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
   and/or PBConstraints) and optional timeout (ms) or options map, or timeout + timeout-atom.
   Returns lazy sequence of all solutions. Stats attached as metadata to each solution."
  ([clauses] (pb/solutions-pb clauses))
  ([clauses timeout-or-opts] (pb/solutions-pb clauses (->opts timeout-or-opts)))
  ([clauses timeout timeout-atom] (pb/solutions-pb clauses (->opts timeout timeout-atom))))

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
   timeout (ms) or options map, or timeout + timeout-atom.
   Returns solution or nil if no solution exists. Stats attached as metadata."
  ([clauses] (pb/solve-symbolic-pb clauses {:formula-mode? false}))
  ([clauses timeout-or-opts]
   (pb/solve-symbolic-pb clauses (assoc (->opts timeout-or-opts) :formula-mode? false)))
  ([clauses timeout timeout-atom]
   (pb/solve-symbolic-pb clauses (assoc (->opts timeout timeout-atom) :formula-mode? false))))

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
   timeout (ms) or options map, or timeout + timeout-atom.
   Returns lazy sequence of solutions. Stats attached as metadata to each solution."
  ([clauses] (pb/solutions-symbolic-pb clauses {:formula-mode? false}))
  ([clauses timeout-or-opts]
   (pb/solutions-symbolic-pb clauses (assoc (->opts timeout-or-opts) :formula-mode? false)))
  ([clauses timeout timeout-atom]
   (pb/solutions-symbolic-pb clauses (assoc (->opts timeout timeout-atom) :formula-mode? false))))

;; ---------------------------------------------------------------------------
;; Symbolic Formula solvers (polarity-aware post/reify + PB + cardinality)
;; ---------------------------------------------------------------------------

(s/fdef solve-symbolic-formula
        :args (s/cat :formula-or-formulas
                     (s/alt :single-formula (s/or :formula ::symbolic-formula
                                                  :constraint ::constraint
                                                  :pb-constraint ::pb-constraint)
                            :multiple-formulas (s/coll-of any? :into ()))
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/nilable ::symbolic-clause))

(defn solve-symbolic-formula
  "Takes a symbolic formula or collection of formulas, cardinality constraints,
   and/or PBConstraints built with AND, OR, XOR, IFF, NAND, NOR, IMP, NOT,
   at-most, at-least, exactly, and arbitrary Clojure variables.
   Supports nested/reified cardinality and PB constraints, plus optional timeout (ms),
   options map (:timeout, :timeout-atom, :minimize, :maximize, :solver-fn, :strategy),
   or timeout + timeout-atom.
   Returns solution or nil if no solution exists. Stats attached as metadata."
  ([wffs] (pb/solve-symbolic-pb wffs {:formula-mode? true}))
  ([wffs timeout-or-opts]
   (pb/solve-symbolic-pb wffs (assoc (->opts timeout-or-opts) :formula-mode? true)))
  ([wffs timeout timeout-atom]
   (pb/solve-symbolic-pb wffs (assoc (->opts timeout timeout-atom) :formula-mode? true))))

(s/fdef solutions-symbolic-formula
        :args (s/cat :formula-or-formulas
                     (s/alt :single-formula (s/or :formula ::symbolic-formula
                                                  :constraint ::constraint
                                                  :pb-constraint ::pb-constraint)
                            :multiple-formulas (s/coll-of any? :into ()))
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret (s/* ::symbolic-clause))

(defn solutions-symbolic-formula
  "Takes a symbolic formula or collection of formulas, cardinality constraints,
   and/or PBConstraints and optional timeout (ms), options map, or timeout + timeout-atom.
   Returns lazy sequence of all distinct solutions. Stats attached as metadata."
  ([wffs] (pb/solutions-symbolic-pb wffs {:formula-mode? true}))
  ([wffs timeout-or-opts]
   (pb/solutions-symbolic-pb wffs (assoc (->opts timeout-or-opts) :formula-mode? true)))
  ([wffs timeout timeout-atom]
   (pb/solutions-symbolic-pb wffs (assoc (->opts timeout timeout-atom) :formula-mode? true))))
