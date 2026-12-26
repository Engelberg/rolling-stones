(ns ^:no-doc rolling-stones.session
  "Exclusive access, assumption validation and proofs shared by all model types.
   The PB engine supplies the search operations. Each compiler translates its
   own assumptions and decodes the resulting assignment."
  (:require [rolling-stones.sat :as sat])
  (:import [java.io Closeable]))

(def open-options [:strategy :solver :solver-fn :threads :graph-encoding :formula-mode?])
(def ^:private timeout-options [:timeout :timeout-on-conflicts :timeout-atom])
(def query-options (conj timeout-options :return))
(def backbone-options (conj query-options :sample :vars))
(def ^:private unsupported-options
  [:minimize :maximize :distinct-by :allow-suboptimal? :opt-strategy :block-vars])

(defn- reject-options! [opts ks context]
  (doseq [k ks :when (some? (get opts k))]
    (throw (ex-info (str k " is not supported " context) {:option k :value (get opts k)}))))

(defn core-return? [value]
  (contains? #{:unsat-core :unsat-core-all-constraints} value))

(defn- validate-return! [opts]
  (let [value (get opts :return :solution)]
    (when-not (or (#{:solution :solution-report} value) (core-return? value))
      (throw (ex-info "Expected :return :solution, :solution-report, :unsat-core or :unsat-core-all-constraints"
                      {:option :return :value value})))))

(defn check-return! [opts]
  (reject-options! opts [:backbone? :backbone-vars] "on a solve call. Use a backbone function")
  (reject-options! opts [:unsat-core?] "on a solve call. Use :return :unsat-core")
  (validate-return! opts))

(defn check-backbone! [opts]
  (reject-options! opts (concat unsupported-options [:unsat-core? :backbone? :backbone-vars])
                   "for backbone extraction")
  (when (core-return? (:return opts))
    (throw (ex-info "Request an unsatisfiable core on a feasibility solve or query-session" {:option :return})))
  ;; Preserve the existing explicit request for just the forced assignments.
  (when-not (= :backbone (:return opts))
    (check-return! opts))
  (let [n (get opts :sample 0)]
    (when-not (and (integer? n) (not (neg? n)))
      (throw (ex-info ":sample must be a nonnegative integer" {:option :sample :value n})))))

(defn- check-query-return! [opts]
  (reject-options! opts [:backbone? :backbone-vars] "on a session query. Use backbone-session")
  (reject-options! opts [:unsat-core?] "on a session query. Use :return :unsat-core")
  (validate-return! opts))

(defn- acquire! [state]
  (let [ctx @state]
    (when (= ::closed ctx)
      (throw (ex-info "Solver session is closed" {:reason :closed})))
    (when (or (= ::busy ctx) (not (compare-and-set! state ctx ::busy)))
      (throw (ex-info "Solver session is already in use" {:reason :busy})))
    ctx))

(defn- release-search! [ctx]
  (let [slot (:search ctx)
        search @slot]
    (vreset! slot ::rebuild)
    (when (map? search) ((:close! ctx) search))))

(deftype ^:private Session [state]
  Closeable
  (close [_]
    (loop []
      (let [ctx @state]
        (cond
          (= ::closed ctx) nil
          (= ::busy ctx) (throw (ex-info "Cannot close a session in use" {:reason :busy}))
          (compare-and-set! state ctx ::closed) (release-search! ctx)
          :else (recur))))))

(defn session? [x] (instance? Session x))

(defn- use-session [^Session session f]
  (let [state (.-state session)
        ctx (acquire! state)]
    (try (f ctx)
         (finally (reset! state ctx)))))

(defn stats [s]
  (when-not (session? s)
    (throw (ex-info "Expected an open solver session" {})))
  (use-session s :stats))

(defn validate-open! [model opts]
  (when (session? model)
    (throw (ex-info "Expected a model, got an existing session" {})))
  (reject-options! opts (concat timeout-options unsupported-options [:backbone? :backbone-vars :sample :unsat-core?])
                   "when opening a session")
  (validate-return! opts))

(defn validate-enumeration! [model opts]
  (when (session? model)
    (throw (ex-info "Enumeration requires a model. Use query-session or backbone-session with a session" {})))
  (reject-options! opts [:return :backbone? :backbone-vars :unsat-core?]
                   "on an enumeration call"))

(defn open [adapter compiled stats opts build close! core-input]
  (->Session
    (atom (cond-> {:compiled compiled :adapter adapter :stats stats
                   :random-backbone? (and (nil? (:strategy opts)) (nil? (:solver-fn opts)))
                   :build build :close! close!
                   :search (volatile! (build compiled nil))}
            (not= :solution (get opts :return :solution)) (assoc :default-return (:return opts))
            core-input (assoc :core-input core-input)))))

(defn- search-for! [{:keys [compiled search build]}]
  (if (= ::rebuild @search)
    (vreset! search (build compiled nil))
    @search))

(defn- temporary-search [{:keys [build search]} problem]
  (build problem (:solver @search)))

(defn- query-forms [option xs]
  (when-not (or (sequential? xs) (set? xs))
    (throw (ex-info (str option " expects an outer sequence or set")
                    {:option option :value xs})))
  (vec (distinct (seq xs))))

(defn validate-bool! [{:keys [user-bools]} a]
  (let [k (if (sat/not? a) (:literal a) a)]
    (when-not (contains? user-bools k)
      (throw (ex-info "Expected an existing Boolean variable or its negation"
                      {:option :assumptions :assumption a :key k})))))

(defn bool-lits [{:keys [sym->int]} _ a]
  [(if (sat/not? a) (- (sym->int (:literal a))) (sym->int a))])

(defn- selected-keys [{:keys [compiled]} requested]
  (let [all (:user-keys compiled)]
    (if (nil? requested)
      (vec all)
      (let [ks (query-forms :vars requested)]
        (doseq [k ks]
          (when-not (contains? all k)
            (throw (ex-info "Unknown variable in :vars"
                            {:option :vars :key k}))))
        ks))))

(defn- contradictory? [lits]
  (let [known (set lits)]
    (or (contains? known false) (some #(contains? known (- %)) known))))

(defn- probe-literals! [compiled search groups run! equal-lits]
  (let [lits (into [] (comp cat (remove true?) (distinct)) groups)]
    (if (contradictory? lits)
      {:status :unsat}
      (run! compiled search lits equal-lits))))

(defn- probe! [{:keys [compiled adapter] :as ctx} assumptions run! equal-lits]
  (try
    (if-let [search (search-for! ctx)]
      (let [translate (:translate adapter)]
        (probe-literals! compiled search (map #(translate compiled search %) assumptions)
                         run! equal-lits))
      {:status :unsat})
    (catch Throwable e
      ;; An interrupted clause definition or failed backend call must
      ;; not poison the next query or its cache.
      (release-search! ctx)
      (throw e))))

(defn- describe-core [items {:keys [indices] :as core}]
  (reduce (fn [out i]
            ;; Automatic entries have a value and index but no source form.
            ;; track preserves existing labels and reader-tag metadata.
            (let [item (sat/track {} (nth items i))]
              (if-let [source (:source item)]
                (update out :constraints (fnil conj [])
                        (assoc source :index i :constraint (:constraint item)))
                (update out :labels conj (:label item)))))
          (assoc (dissoc core :indices) :labels [])
          indices))

(defn- subset-items [items removed switches embedded-declarations]
  (into []
        (mapcat (fn [i]
                  (let [item (nth items i)]
                    (cond
                      (contains? removed i)
                      (when-let [decls (and embedded-declarations (embedded-declarations item))]
                        [decls])
                      (contains? switches i) (:post (get switches i))
                      :else [item]))))
        (range (count items))))

(defn formula-switch
  "Use a plain literal directly. Otherwise a fresh, private Boolean enables
   the formula. Omitting its assumption lets the solver disable the formula."
  [{:keys [user-bools]} form]
  (if (or (boolean? form)
          (contains? user-bools (if (sat/not? form) (:literal form) form)))
    {:assume form}
    (let [gate (Object.)]
      {:assume gate :post [(sat/IMP gate form)]})))

(defn- fixed-groups [{:keys [adapter fixed-assumptions]} problem search]
  ;; Removing a constraint can change variable numbers, encodings, and even
  ;; whether a comparison is constant. Translate anew for each compilation.
  (let [translate (:translate adapter)]
    (mapv #(translate problem search %) fixed-assumptions)))

(defn- check-subset! [{:keys [adapter close!] :as ctx} items opts run! expired?]
  ;; Recompile from scratch to undo domain tightening. Keep implicit Boolean
  ;; keys available to arithmetic even when their defining formula is gone.
  (if (expired?)
    :timeout
    (let [other ((:compile adapter) items opts)]
      (if (expired?)
        :timeout
        (if-let [search (temporary-search ctx other)]
          (try (:status (probe-literals! other search (fixed-groups ctx other search) run! nil))
               (finally (close! search)))
          :unsat)))))

(defn- shrink [indices removed check!]
  ;; Grow the batch during a run of redundant constraints. An UNSAT result
  ;; proves every deletion in the batch. A SAT result proves necessity only
  ;; for a singleton, so retry a smaller prefix before moving past it.
  (loop [todo (seq indices) removed removed size 1]
    (if todo
      (let [batch (take size todo)
            n (count batch)
            omit (into removed batch)]
        (case (check! omit)
          :timeout {:removed removed :complete? false}
          :unsat (recur (nthnext todo n) omit (* 2 n))
          :sat (if (= n 1)
                 (recur (next todo) removed 1)
                 (recur todo removed (quot n 2)))))
      {:removed removed :complete? true})))

(defn- compile-switched [{:keys [compiled adapter]} items opts]
  ;; Reification can require a different encoding or a PB engine. If the
  ;; guarded version is unsupported, keep using exact unguarded subsets.
  (try
    (let [other ((:compile adapter) items opts)]
      (when-not (and (:solver-fn opts) (seq (get-in other [:ir :pbs]))
                     (empty? (get-in compiled [:ir :pbs])))
        other))
    (catch clojure.lang.ExceptionInfo _ nil)
    (catch UnsupportedOperationException _ nil)
    (catch ArithmeticException _ nil)))

(defn- shrink-switched
  [{:keys [adapter close!] :as ctx} items opts switches indices removed run! expired?]
  (let [timeout {:removed removed :complete? false}
        problem (when-not (expired?)
                  (compile-switched ctx
                    (subset-items items removed switches (:embedded-declarations adapter))
                    opts))]
    (cond
      (expired?) timeout
      (nil? problem) nil
      :else
      (let [search (try (temporary-search ctx problem)
                        (catch clojure.lang.ExceptionInfo _ ::unsupported))]
        (cond
          (identical? search ::unsupported) nil
          (some? search)
          (try
            ;; Translate once per occurrence. A single FD or BV comparison can
            ;; require several literals, and distinct occurrences can share them.
            (let [fixed (fixed-groups ctx problem search)
                  translate (:translate adapter)
                  groups (into {} (for [[i {:keys [assume]}] switches :while (not (expired?))]
                                    [i (if (boolean? assume) [assume]
                                         (translate problem search assume))]))]
              (shrink indices removed
                      (fn [omit]
                        (if (expired?)
                          :timeout
                          (:status (probe-literals! problem search
                                     (concat fixed (map groups (remove omit indices))) run! nil))))))
            (finally (close! search)))
          :else
          ;; Even with every switch off the fixed background contradicts itself.
          {:removed (into removed indices) :complete? true})))))

(defn- shrink-model
  [{:keys [adapter compiled core-input] :as ctx} indices run! expired?]
  (let [{:keys [items opts]} core-input
        opts (assoc opts ::background-bools (:user-bools compiled))
        check! (fn [omit]
                 (check-subset! ctx (subset-items items omit nil (:embedded-declarations adapter))
                                opts run! expired?))
        switches (when (and (> (count indices) 1) (not (expired?)))
                   (let [switch ((:core-switch adapter) compiled opts)]
                     (into {} (for [i indices :while (not (expired?))
                                    :let [x (nth items i)
                                          plan (switch (if (sat/labeled? x) (:constraint x) x))]
                                    :when plan]
                                [i plan]))))]
    ;; Settle non-reifiable items first. The survivors can stay fixed.
    (if (< (count switches) 2)
      (shrink indices #{} check!)
      (let [fixed (shrink (remove switches indices) #{} check!)
            remaining (filterv switches indices)]
        (if (:complete? fixed)
          (or (shrink-switched ctx items opts switches remaining (:removed fixed) run! expired?)
              (shrink remaining (:removed fixed) check!))
          fixed)))))

(defn- explain-unsat
  "Shrink assumptions on the live solver, then shrink retained model items
   separately. If omitting a requirement was SAT, removing more requirements
   cannot make that omission UNSAT. Keep the last proven conflict on timeout."
  [{:keys [core-input] :as ctx} assumptions all? run! expired?]
  (let [items (:items core-input)
        candidate? (if all? #(not (satisfies? sat/IDeclaration %)) sat/labeled?)
        ;; Positions distinguish equal constraints generated from the same form.
        indices (into [] (keep-indexed #(when (candidate? %2) %1)) items)
        ids (range (count assumptions))
        keep-assumptions (fn [omit] (mapv assumptions (remove omit ids)))
        tested (shrink ids #{}
                       (fn [omit]
                         (if (expired?)
                           :timeout
                           (:status (probe! ctx (keep-assumptions omit) run! nil)))))
        fixed (keep-assumptions (:removed tested))
        result (if (and (:complete? tested) (seq indices))
                 (shrink-model (assoc ctx :fixed-assumptions fixed) indices run! expired?)
                 {:removed #{} :complete? (:complete? tested)})]
    (describe-core items {:indices (filterv (complement (:removed result)) indices)
                          :assumptions fixed :completed-shrinking? (:complete? result)})))

;; Bound the size of each retained change clause when few values change at
;; once. A counterexample can still settle variables outside the batch.
(def ^:private batch-size 64)

(defn- backbone
  "Samples can only establish variation. Only an UNSAT change probe can
   establish that the original values in a batch are fixed."
  [{:keys [adapter compiled]} witness ks samples sample! change!]
  (let [as-map (get adapter :as-map identity)
        original (as-map witness)
        match (fn [k]
                (let [v (get original k)]
                  (if (boolean? v)
                    (let [id ((:sym->int compiled) k)]
                      [(if v id (- id))])
                    ((:match adapter) compiled k v))))]
    (loop [pending ks fixed {} varying #{} remaining samples]
      (if (empty? pending)
        {:fixed fixed :varying varying :unknown #{} :complete? true}
        (let [sampling? (pos? remaining)
              batch (when-not sampling? (take batch-size pending))
              result (if sampling? (sample!) (change! (into [] (mapcat match) batch)))]
          (case (:status result)
            :timeout {:fixed fixed :varying varying :unknown (set pending) :complete? false}
            :unsat
            (if sampling?
              (throw (ex-info "Sampling contradicted the initial solution" {}))
              (recur (drop batch-size pending) (into fixed (select-keys original batch)) varying 0))
            :sat
            (let [alternative (as-map ((:decode adapter) compiled (:model result)))
                  changed (into #{} (filter #(not= (get original %) (get alternative %))) pending)]
              (when (and batch (not (some #(contains? changed %) batch)))
                (throw (ex-info "Backbone probe failed to change a selected value" {})))
              (recur (if (empty? changed) pending (remove #(contains? changed %) pending))
                     fixed (into varying changed) (if sampling? (dec remaining) 0)))))))))

(defn- fixed-values [adapter solution fixed stats]
  ;; Retain the solution's literal order and polarity, including negative
  ;; literals for variables forced false. FD and BV already use maps.
  (with-meta
    (if-let [key-of (:literal-key adapter)]
      (filterv #(contains? fixed (key-of %)) solution)
      fixed)
    stats))

(def ^:private initial-counters {:starts 0 :decisions 0 :propagations 0 :conflicts 0})

(defn report-stats [stats counters]
  (merge (if (:unsat? stats)
           stats
           (select-keys stats [:solver :engine :sat-vars :clauses :card-constraints :pb-constraints :xor-constraints]))
         initial-counters counters))

(defn- query!
  [{:keys [stats compiled adapter default-return core-input] :as ctx}
   forms {:keys [sample vars] :or {sample 0} :as opts}
   {:keys [run! expired? with-random backbone? standalone?]}]
  (let [return (get opts :return (if backbone? :backbone (or default-return :solution)))
        core? (core-return? return)
        all? (= :unsat-core-all-constraints return)
        _ (when (and all? (nil? core-input))
            (throw (ex-info (str "This session did not retain the model. Call open-session with "
                                 ":return :unsat-core or :unsat-core-all-constraints to include all constraints.")
                            {:option :return :value return :reason :model-not-retained})))
        assumptions (query-forms :assumptions forms)
        _ (doseq [a assumptions] ((:validate adapter) compiled a))
        ks (when backbone? (selected-keys ctx vars))
        counters (volatile! {})
        search! (fn [problem search lits equal-lits]
                  (let [res (run! problem search lits equal-lits)]
                    (when-let [delta (:stats res)]
                      (vswap! counters #(merge-with + % delta)))
                    res))
        probe (fn [equal-lits]
                (if (expired?)
                  {:status :timeout}
                  (probe! ctx assumptions search! equal-lits)))
        initial (probe nil)
        witness (when-let [model (:model initial)] ((:decode adapter) compiled model))
        forced (when (and backbone? witness)
                 (backbone ctx witness ks sample
                           #(with-random @(:search ctx) (fn [] (probe nil)))
                           probe))
        core (when (and core? (= :unsat (:status initial)))
               ;; Only a standalone solve is finished with its original search.
               (when standalone? (release-search! ctx))
               (explain-unsat ctx assumptions all? search! expired?))
        report-stats (report-stats stats @counters)
        solution (when witness
                   (with-meta witness (cond-> report-stats
                                        (seq (:graphs compiled)) (assoc :graphs (:graphs compiled)))))
        fixed (when forced (fixed-values adapter solution (:fixed forced) report-stats))]
    (cond
      (or core? (= :solution-report return))
      (cond-> {:status (:status initial) :solution solution :objective nil :stats report-stats}
        core (assoc :core core)
        forced (merge (assoc forced :fixed fixed)))
      backbone? (when (:complete? forced) fixed)
      :else solution)))

(defn query [s assumptions opts operations]
  (when-not (session? s)
    (throw (ex-info "Expected a solver session as the first argument" {})))
  (when-not (or (:backbone? operations) (:standalone? operations))
    (check-query-return! opts))
  (reject-options! opts (concat open-options unsupported-options) "on a session query")
  (use-session s
    (fn [ctx]
      (let [run #(query! ctx assumptions opts operations)]
        ;; Switch only for this call, including the first solution. A model
        ;; proven inconsistent during compilation has no search to configure.
        (if-let [search (and (:backbone? operations) (:random-backbone? ctx) (search-for! ctx))]
          ((:with-random operations) search run)
          (run))))))
