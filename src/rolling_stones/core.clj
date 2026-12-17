(ns rolling-stones.core
  (:require [clojure.spec.alpha :as s]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]
            [rolling-stones.session :as session]))

(defmacro ^:private defclone
  "Clone a var from another namespace, preserving its metadata."
  [name orig]
  `(do
     (def ~name ~orig)
     (alter-meta! (var ~name) merge (dissoc (meta (var ~orig)) :name :ns))))

;; ---------------------------------------------------------------------------
;; Cloned formula, constraint, and variable-manipulation API from rolling-stones.sat
;; ---------------------------------------------------------------------------

(defclone label sat/label)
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
(s/def ::solution-report
  (s/and map? #(every? (partial contains? %) [:status :solution :objective :stats])))
(s/def ::pb-constraint pb/pb-constraint?)
(s/def ::numeric-clause (s/coll-of (s/and int? #(not= % 0))
                                   :into []))
(s/def ::symbolic-clause (s/coll-of any? :into []))
(s/def ::integer-model
  (s/coll-of (s/or :labeled sat/labeled? :constraint ::constraint
                   :pb-constraint ::pb-constraint :clause ::numeric-clause)))
(s/def ::symbolic-model
  (s/coll-of (s/or :labeled sat/labeled? :constraint ::constraint
                   :pb-constraint ::pb-constraint :clause ::symbolic-clause)))
(s/def ::single-result
  (s/nilable (s/or :report ::solution-report :literals vector?)))
(s/def ::symbolic-formula sat/formula?)
(s/def ::timeout-or-opts (s/nilable (s/or :timeout pos-int? :opts map?)))
(s/def ::timeout-atom (s/nilable #(instance? clojure.lang.IAtom %)))

;; ---------------------------------------------------------------------------
;; Sessions
;; ---------------------------------------------------------------------------

(defn session?
  "True for a solver session, including a closed session."
  [x] (session/session? x))

(s/def ::formula-or-formulas
  (s/or :single-formula (s/or :formula ::symbolic-formula
                              :constraint ::constraint
                              :pb-constraint ::pb-constraint
                              :boolean boolean?
                              :var #(not (or (sequential? %) (session? %))))
        :multiple-formulas (s/coll-of any? :into ())))

(defn stats
  "Return the cached compilation statistics of a session from any solver."
  [s] (session/stats s))

(defn- print-tracked [{:keys [index file line column form constraint] :as entry} repeated?]
  (let [location (cond
                   (and file line) (str file ":" line)
                   line (str "Line " line)
                   :else file)
        value (sat/diagnostic-form constraint)]
    (println (str (when location (str location (when column (str ":" column)) "  "))
                  "model[" index "]"))
    (println "  " (pr-str (get entry :form value)))
    (when (and (contains? entry :form) (not= form value) (or repeated? (not (record? value))))
      (println "   =>" (pr-str value)))))

(defn print-core
  "Print an :unsat-core or :unsat-core-all-constraints report to *out*.
   Shows constraints, labels, assumptions and whether shrinking finished.
   Reader tags supply source forms. Other constraints show evaluated values.
   Returns nil. Model indices are zero-based and include declarations."
  [{:keys [status core]}]
  (if core
    (let [{:keys [constraints labels assumptions completed-shrinking?]} core
          occurrences (frequencies (map :form constraints))]
      (if (or (seq constraints) (seq labels) (seq assumptions))
        (do
          (println "These requirements cannot all hold under the background constraints.")
          (doseq [entry constraints]
            (println)
            (print-tracked entry (> (occurrences (:form entry)) 1)))
          (doseq [id labels] (println "  Label" (pr-str id)))
          (doseq [a assumptions] (println "  Assumption" (pr-str (sat/diagnostic-form a))))
          (println)
          (if completed-shrinking?
            (println "Removing any one listed requirement resolves this conflict.")
            (println "Shrinking timed out. Some listed requirements may be unnecessary.")))
        (println "The background constraints alone are inconsistent.")))
    (println (case status
               :unsat "To request a core, pass :return :unsat-core to a feasibility solve or query-session."
               :timeout "The search timed out before it could establish a contradiction."
               (:sat :optimal :feasible) "The model is satisfiable."
               "Expected a solution report."))))

(s/fdef open-session
        :args (s/cat :solve-fn (s/or :fn fn? :var var?) :model any? :opts (s/? (s/nilable map?)))
        :ret session?)

(defn open-session
  "Compile model once using a rolling-stones single-solution function.
   Pass solve, solve-symbolic-cnf, solve-symbolic-formula, fd/solve, bv/solve,
   pb/solve-pb or pb/solve-symbolic-pb. The chosen function determines how
   to interpret the model, assumptions and solutions. Opening runs no search.

   Use with-open. Supply :strategy, :solver-fn and FD :graph-encoding here.
   Supply timeouts on individual calls to query-session or backbone-session.

   :return sets the default for query-session only. Choose :solution (default),
   :solution-report, :unsat-core or :unsat-core-all-constraints. Only the two
   core modes retain the model for shrinking. A custom :solver-fn must supply
   a separate solver for temporary model checks.

   (with-open [s (open-session solve [[1 2] [-1 3]])]
     (query-session s [-2]))"
  ([solve-fn model] (open-session solve-fn model {}))
  ([solve-fn model opts]
   (when-not (or (fn? solve-fn) (var? solve-fn))
     (throw (ex-info "open-session expects a rolling-stones solve function as its first argument" {})))
   (when-not (or (nil? opts) (map? opts))
     (throw (ex-info "open-session expects an options map as its third argument" {:opts opts})))
   (pb/open-with solve-fn model opts)))

(s/fdef query-session
        :args (s/cat :session session? :assumptions (s/or :sequence sequential? :set set?)
                     :opts (s/? (s/nilable map?)))
        :ret (s/nilable (s/or :report ::solution-report :assignment map? :literals vector?)))

(defn query-session
  "Query a session from any solver under temporary assumptions.
   Pass a sequence or set of conditions, or [] for the base model.
   Integer SAT accepts signed literals. Symbolic models accept Boolean keys
   or their negations. FD and BV also accept variable/constant comparisons
   in either order. BV supports individual bits and their negations.

   Override the session's :return for this query with :solution (assignment or
   nil), :solution-report (status, solution and statistics), or a core mode.
   :unsat-core shrinks the assumptions. If the session was opened with either
   core mode, it also shrinks labeled and tracked constraints. Otherwise the
   entire model stays fixed and an empty core means the model itself is UNSAT.
   :unsat-core-all-constraints requires a session opened with either core mode
   and also considers unmarked constraints. Declarations always stay fixed.

   Each call has its own :timeout or :timeout-on-conflicts
   and optional :timeout-atom. Shrinking shares that budget. Only one query
   may use a session at a time."
  ([s assumptions] (query-session s assumptions {}))
  ([s assumptions opts]
   (when-not (or (nil? opts) (map? opts))
     (throw (ex-info "query-session expects an options map as its third argument" {:opts opts})))
   (pb/query-session s assumptions (pb/validate-solver-opts! opts))))

(s/fdef backbone-session
        :args (s/cat :session session? :assumptions (s/or :sequence sequential? :set set?)
                     :opts (s/? (s/nilable map?)))
        :ret (s/nilable (s/or :report ::solution-report :assignment map? :literals vector?)))

(defn backbone-session
  "Find forced assignments under temporary assumptions on any session.
   Pass [] for the base model. Returns a vector of signed literals for SAT
   and PB or a map of fixed values for FD and BV. Returns nil if infeasible
   or interrupted. Use :return :solution-report to retain partial results.
   Uses random branching for this call unless the session was opened with
   an explicit :strategy or a custom :solver-fn.
   Supports :vars, :sample and the per-query timeout options described by backbone."
  ([s assumptions] (backbone-session s assumptions {}))
  ([s assumptions opts]
   (when-not (or (nil? opts) (map? opts))
     (throw (ex-info "backbone-session expects an options map as its third argument" {:opts opts})))
   (pb/backbone-session s assumptions (pb/validate-solver-opts! opts))))

(s/fdef backbone
        :args (s/cat :clauses ::integer-model :opts (s/? ::timeout-or-opts))
        :ret (s/nilable (s/or :report ::solution-report :literals ::numeric-clause)))

(defn backbone
  "Return a vector of signed integer literals true in every solution.
   Negative literals denote variables forced false. An empty vector means
   nothing is forced. Infeasibility or a timeout returns nil.
   :vars selects positive variable IDs. :sample n tries up to n additional
   random solutions before exact checks (default 0). Branching defaults
   to :random unless you supply :strategy or :solver-fn. Timeout options
   work as for solve. With :return :solution-report, :solution holds one
   full solution. Once found, the report also includes :fixed, :varying,
   :unknown and :complete? for the selected variables."
  ([clauses] (backbone clauses nil))
  ([clauses opts] (pb/backbone-pb clauses opts)))

(s/fdef backbone-symbolic-cnf
        :args (s/cat :clauses ::symbolic-model :opts (s/? ::timeout-or-opts))
        :ret ::single-result)

(defn backbone-symbolic-cnf
  "Like backbone for symbolic CNF. Returns forced literals, with (! key)
   for keys forced false. Select symbolic keys with :vars."
  ([clauses] (backbone-symbolic-cnf clauses nil))
  ([clauses opts]
   (pb/backbone-symbolic-pb clauses (assoc (pb/validate-solver-opts! opts) :formula-mode? false))))

(s/fdef backbone-symbolic-formula
        :args (s/cat :formula-or-formulas ::formula-or-formulas :opts (s/? ::timeout-or-opts))
        :ret ::single-result)

(defn backbone-symbolic-formula
  "Like backbone for symbolic formulas. Returns forced literals, with (! key)
   for keys forced false. Select symbolic keys with :vars."
  ([formulas] (backbone-symbolic-formula formulas nil))
  ([formulas opts]
   (pb/backbone-symbolic-pb formulas (assoc (pb/validate-solver-opts! opts) :formula-mode? true))))

;; ---------------------------------------------------------------------------
;; Integer CNF / PB solvers
;; ---------------------------------------------------------------------------

(s/fdef solve
        :args (s/cat :clauses ::integer-model
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret ::single-result)

(defn solve
  "Takes a formula in integer CNF form (vector of clauses, cardinality constraints,
   and/or PBConstraints) and optional timeout (ms) or options map (supporting
   :timeout, :timeout-on-conflicts, :timeout-atom, :minimize, :maximize,
   :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy), or timeout + timeout-atom.
   :minimize and :maximize accept a weighted map {int-lit weight} or a collection of int literals.
   :return :solution-report includes status, solution, objective and statistics.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Returns solution vector or nil if no solution exists. Stats attached as metadata."
  ([clauses] (pb/solve-pb clauses))
  ([clauses timeout-or-opts] (pb/solve-pb clauses (->opts timeout-or-opts true)))
  ([clauses timeout timeout-atom] (pb/solve-pb clauses (->opts timeout timeout-atom true))))

(s/fdef solutions
        :args (s/cat :clauses ::integer-model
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
        :args (s/cat :clauses ::symbolic-model
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret ::single-result)

(defn solve-symbolic-cnf
  "Takes a formula in symbolic CNF form (vector of clauses, cardinality constraints,
   and/or PBConstraints over arbitrary Clojure data and ! literals) and optional
   timeout (ms) or options map (supporting :timeout, :timeout-on-conflicts, :timeout-atom,
   :minimize, :maximize, :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy),
   or timeout + timeout-atom.
   :minimize and :maximize accept a weighted map {literal weight} or a collection of literals.
   Use :return :solution-report for status, solution, objective and statistics.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Returns solution or nil if no solution exists. Stats attached as metadata."
  ([clauses] (pb/solve-symbolic-pb clauses {:formula-mode? false}))
  ([clauses timeout-or-opts]
   (pb/solve-symbolic-pb clauses (assoc (->opts timeout-or-opts false) :formula-mode? false)))
  ([clauses timeout timeout-atom]
   (pb/solve-symbolic-pb clauses (assoc (->opts timeout timeout-atom false) :formula-mode? false))))

(s/fdef solutions-symbolic-cnf
        :args (s/cat :clauses ::symbolic-model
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
        :args (s/cat :formula-or-formulas ::formula-or-formulas
                     :timeout-or-opts (s/? ::timeout-or-opts)
                     :timeout-atom (s/? ::timeout-atom))
        :ret ::single-result)

(defn solve-symbolic-formula
  "Takes a symbolic formula or collection of formulas, cardinality constraints,
   and/or PBConstraints built with AND, OR, XOR, IFF, NAND, NOR, IMP, IF-ELSE, COND, NOT,
   at-most, at-least, exactly, and arbitrary Clojure variables.
   Supports nested/reified cardinality and PB constraints, plus optional timeout (ms),
   options map (:timeout, :timeout-on-conflicts, :timeout-atom, :minimize, :maximize,
   :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy), or timeout + timeout-atom.
   :minimize and :maximize accept a weighted map {formula-or-literal weight} or a collection of literals/formulas.
   Use :return :solution-report for status, solution, objective and statistics.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Returns solution or nil if no solution exists. Stats attached as metadata."
  ([wffs] (pb/solve-symbolic-pb wffs {:formula-mode? true}))
  ([wffs timeout-or-opts]
   (pb/solve-symbolic-pb wffs (assoc (->opts timeout-or-opts false) :formula-mode? true)))
  ([wffs timeout timeout-atom]
   (pb/solve-symbolic-pb wffs (assoc (->opts timeout timeout-atom false) :formula-mode? true))))

(s/fdef solutions-symbolic-formula
        :args (s/cat :formula-or-formulas ::formula-or-formulas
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
