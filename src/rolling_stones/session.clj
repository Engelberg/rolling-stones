(ns ^:no-doc rolling-stones.session
  "Exclusive access, assumption validation and proofs shared by all model types.
   The PB engine supplies the search operations. Each compiler translates its
   own assumptions and decodes the resulting assignment."
  (:require [rolling-stones.sat :as sat])
  (:import [java.io Closeable]))

(def open-options [:strategy :solver-fn :graph-encoding :formula-mode?])
(def query-options [:timeout :timeout-on-conflicts :timeout-atom :return])
(def backbone-options [:timeout :timeout-on-conflicts :timeout-atom :return :sample :vars])
(def ^:private unsupported-options
  [:minimize :maximize :distinct-by :allow-suboptimal? :opt-strategy :block-vars])

(defn- reject-options! [opts ks context]
  (doseq [k ks :when (some? (get opts k))]
    (throw (ex-info (str k " is not supported " context) {:option k :value (get opts k)}))))

(defn core-return? [value]
  (contains? #{:unsat-core :unsat-core-all-constraints} value))

(defn check-return! [opts]
  (reject-options! opts [:backbone? :backbone-vars] "on a solve call. Use a backbone function")
  (reject-options! opts [:unsat-core?] "on a solve call. Use :return :unsat-core")
  (let [value (get opts :return :solution)]
    (when-not (or (#{:solution :solution-report} value) (core-return? value))
      (throw (ex-info "Expected :return :solution, :solution-report, :unsat-core or :unsat-core-all-constraints"
                      {:option :return :value value})))))

(defn check-backbone! [opts]
  (reject-options! opts (concat unsupported-options [:unsat-core? :backbone? :backbone-vars])
                   "for backbone extraction")
  (when (core-return? (:return opts))
    (throw (ex-info "Unsatisfiable cores require a standalone feasibility solve" {:option :return})))
  ;; Preserve the existing explicit request for just the forced assignments.
  (when-not (= :backbone (:return opts))
    (check-return! opts))
  (let [n (get opts :sample 0)]
    (when-not (and (integer? n) (not (neg? n)))
      (throw (ex-info ":sample must be a nonnegative integer" {:option :sample :value n})))))

(defn- check-query-return! [opts]
  (reject-options! opts [:backbone? :backbone-vars] "on a session query. Use backbone-session")
  (reject-options! opts [:unsat-core?] "on a session query. Request cores on a standalone solve")
  (let [value (get opts :return :solution)]
    (when-not (#{:solution :solution-report} value)
      (throw (ex-info (if (core-return? value)
                        "Unsatisfiable cores require a standalone feasibility solve. Pass the model to solve."
                        "Expected :return :solution or :solution-report on a session query")
                      {:option :return :value value})))))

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
  (reject-options! opts (concat query-options unsupported-options [:backbone? :backbone-vars :sample :unsat-core?])
                   "when opening a session"))

(defn validate-enumeration! [model opts]
  (when (session? model)
    (throw (ex-info "Enumeration requires a model. Use query-session or backbone-session with a session" {})))
  (reject-options! opts [:return :backbone? :backbone-vars :unsat-core?]
                   "on an enumeration call"))

(defn open [adapter compiled stats opts build close!]
  (->Session (atom {:compiled compiled :adapter adapter :stats stats
                    :random-backbone? (and (nil? (:strategy opts)) (nil? (:solver-fn opts)))
                    :build build :close! close!
                    :search (volatile! (build compiled))})))

(defn- search-for! [{:keys [compiled search build]}]
  (if (= ::rebuild @search)
    (vreset! search (build compiled))
    @search))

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

(defn- probe! [{:keys [compiled adapter] :as ctx} assumptions run! equal-lits]
  (try
    (if-let [search (search-for! ctx)]
      (let [translate (:translate adapter)
            lits (into [] (comp (mapcat #(translate compiled search %))
                                (remove true?) (distinct))
                       assumptions)]
        (if (contradictory? lits)
          {:status :unsat}
          (run! compiled search lits equal-lits)))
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

(defn- subset-items [items removed embedded-declarations]
  (keep-indexed (fn [i item]
                  (if (contains? removed i)
                    (when embedded-declarations (embedded-declarations item))
                    item))
                items))

(defn- check-subset! [{:keys [adapter compiled build close!]} items opts run! expired?]
  ;; Recompile from scratch to undo domain tightening. Keep implicit Boolean
  ;; keys available to arithmetic even when their defining formula is gone.
  (if (expired?)
    :timeout
    (let [other ((:compile adapter) items (assoc opts ::background-bools (:user-bools compiled)))]
      (if (expired?)
        :timeout
        (if-let [search (build other)]
          (try (:status (run! other search [] nil))
               (finally (close! search)))
          :unsat)))))

(defn- explain-unsat
  "Only a standalone solve supplies the original items. Keep the last
   proven inconsistent subset if a removal check times out."
  [{:keys [adapter] :as ctx} {:keys [items opts]} all? run! expired?]
  ;; Positions distinguish equal constraints generated from the same form.
  (let [candidate? (if all? #(not (satisfies? sat/IDeclaration %)) sat/labeled?)
        indices (into [] (keep-indexed #(when (candidate? %2) %1)) items)
        result (fn [removed complete?]
                 (describe-core items {:indices (filterv (complement removed) indices)
                                       :assumptions [] :completed-shrinking? complete?}))]
    (loop [todo (seq indices) removed #{}]
      (if-let [i (first todo)]
        (let [omit (conj removed i)
              remaining (subset-items items omit (:embedded-declarations adapter))]
          (case (check-subset! ctx remaining opts run! expired?)
            :timeout (result removed false)
            :unsat (recur (next todo) omit)
            :sat (recur (next todo) removed)))
        (result removed true)))))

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

(defn- query!
  [{:keys [stats compiled adapter] :as ctx}
   forms {:keys [return sample vars] :or {sample 0}}
  {:keys [run! expired? with-random backbone? core-input]}]
  (let [assumptions (query-forms :assumptions forms)
        _ (doseq [a assumptions] ((:validate adapter) compiled a))
        ks (when backbone? (selected-keys ctx vars))
        counters (volatile! {:starts 0 :decisions 0 :propagations 0 :conflicts 0})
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
        core (when (and core-input (= :unsat (:status initial)))
               (explain-unsat ctx core-input (= :unsat-core-all-constraints return)
                              search! expired?))
        report-stats (merge (if (:unsat? stats)
                              stats
                              (select-keys stats [:solver :sat-vars :clauses :card-constraints :pb-constraints]))
                            @counters)
        solution (when witness
                   (with-meta witness (cond-> report-stats
                                        (seq (:graphs compiled)) (assoc :graphs (:graphs compiled)))))
        fixed (when forced (fixed-values adapter solution (:fixed forced) report-stats))]
    (cond
      (or core-input (= :solution-report return))
      (cond-> {:status (:status initial) :solution solution :objective nil :stats report-stats}
        core (assoc :core core)
        forced (merge (assoc forced :fixed fixed)))
      backbone? (when (:complete? forced) fixed)
      :else solution)))

(defn query [s assumptions opts operations]
  (when-not (session? s)
    (throw (ex-info "Expected a solver session as the first argument" {})))
  (when-not (or (:backbone? operations) (:core-input operations))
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
