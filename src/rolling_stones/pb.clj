(ns rolling-stones.pb
  (:refer-clojure :exclude [<= >= =])
  (:require [better-cond.core :as b]
            [rolling-stones.sat :as sat]
            [rolling-stones.session :as session])
  (:import [clojure.lang IPersistentVector ITransientMap]
           [java.math BigInteger]
           [java.util BitSet TreeSet]
           [org.sat4j.core Vec VecInt]
           [org.sat4j.minisat.core ICDCL IPhaseSelectionStrategy]
           [org.sat4j.minisat.orders NegativeLiteralSelectionStrategy
                                     PhaseCachingAutoEraseStrategy
                                     PhaseInLastLearnedClauseSelectionStrategy
                                     PositiveLiteralSelectionStrategy
                                     RSATLastLearnedClausesPhaseSelectionStrategy
                                     RSATPhaseSelectionStrategy
                                     RandomLiteralSelectionStrategy]
           [org.sat4j.pb IPBSolver ObjectiveFunction PseudoOptDecorator SolverFactory]
           [org.sat4j.specs ContradictionException ISolver IVec IVecInt TimeoutException]
           [org.sat4j.tools ManyCore]
           [rolling_stones.sat AuxVar Not PBConstraint]
           [rolling_stones.solver CdclEngine CoreGuidedOpt CoreGuidedOpt$LazyCutCallback CoreGuidedOpt$OptResult IntClauseStore NeonSolver]))

;; ---------------------------------------------------------------------------
;; Data types
;; ---------------------------------------------------------------------------

(defn- validate-int-num! [x context]
  (when-not (integer? x)
    (throw (ex-info (str context " must be an integer, got " (pr-str x))
                    {:value x :context context})))
  x)

(defn- ->pb-terms
  "Normalize PB terms from either a weighted map `{lit coeff, ...}` or a sequence
   of `[coeff lit]` pairs into a vector of `[coeff lit]` pairs."
  [terms]
  (if (map? terms)
    (mapv (fn [[lit coeff]]
            (when-not (integer? coeff)
              (throw (ex-info "Weighted PB map values must be integers"
                              {:literal lit :weight coeff})))
            [coeff lit])
          terms)
    (mapv (fn [[coeff lit :as pair]]
            (when-not (integer? coeff)
              (throw (ex-info "PB term coefficients must be integers"
                              {:term pair :coeff coeff})))
            [coeff lit])
          terms)))

(defn <=
  "Construct a Pseudo-Boolean constraint sum(c_i * lit_i) <= rhs.
   `terms` may be either a weighted map `{lit coeff, ...}` or a sequence of `[coeff lit]` pairs."
  [terms rhs]
  (sat/->PBConstraint :<= (->pb-terms terms) (validate-int-num! rhs "PB constraint RHS")))

(defn >=
  "Construct a Pseudo-Boolean constraint sum(c_i * lit_i) >= rhs.
   `terms` may be either a weighted map `{lit coeff, ...}` or a sequence of `[coeff lit]` pairs."
  [terms rhs]
  (sat/->PBConstraint :>= (->pb-terms terms) (validate-int-num! rhs "PB constraint RHS")))

(defn =
  "Construct a Pseudo-Boolean equality sum(c_i * lit_i) = rhs.
   `terms` may be either a weighted map `{lit coeff, ...}` or a sequence of `[coeff lit]` pairs."
  [terms rhs]
  (sat/->PBConstraint := (->pb-terms terms) (validate-int-num! rhs "PB constraint RHS")))

(defn pb-constraint?
  "Returns true if x is a PBConstraint."
  [x]
  (sat/pb-constraint? x))

(def ->AuxVar sat/->AuxVar)
(def map->AuxVar sat/map->AuxVar)

(defn aux-var?
  "Returns true if x is an internal auxiliary variable introduced during compilation."
  [x]
  (sat/aux-var? x))

;; ---------------------------------------------------------------------------
;; Numeric & Sat4j boundary helpers
;; ---------------------------------------------------------------------------

(defn ^BigInteger ->bigint
  "Convert a Clojure integer / BigInt / BigInteger to java.math.BigInteger
   (used only at the Sat4j-PB Java boundary)."
  [n]
  (cond
    (instance? BigInteger n) n
    (instance? clojure.lang.BigInt n) (.toBigInteger ^clojure.lang.BigInt n)
    (integer? n) (BigInteger/valueOf (long n))
    :else (throw (ex-info (str "Expected an integer value, got " (pr-str n))
                          {:value n}))))

(defn ->num
  "Normalize an integer (including java.math.BigInteger) to Clojure long or BigInt."
  [n]
  (cond
    (instance? BigInteger n)
    (let [^BigInteger b n]
      (if (and (clojure.core/<= (.compareTo b (BigInteger/valueOf Long/MAX_VALUE)) 0)
               (clojure.core/>= (.compareTo b (BigInteger/valueOf Long/MIN_VALUE)) 0))
        (.longValue b)
        (bigint b)))

    (instance? clojure.lang.BigInt n)
    (let [^clojure.lang.BigInt bi n]
      (if (nil? (.bipart bi))
        (.lpart bi)
        (->num (.bipart bi))))

    (integer? n) n

    :else
    (throw (ex-info (str "Expected an integer value, got " (pr-str n))
                    {:value n}))))

(defn bit-length
  "Number of bits needed to represent non-negative integer n."
  ^long [n]
  (.bitLength (->bigint n)))

(defn pow2
  "Exact 2^j as a Clojure long (or BigInt if j >= 62)."
  [j]
  (let [j (int j)]
    (if (clojure.core/< j 62)
      (bit-shift-left 1 j)
      (->num (.shiftLeft BigInteger/ONE j)))))

(defn- abs-num [n]
  (if (neg? n) (-' n) n))

(defn- gcd-num [a b]
  (loop [a (abs-num a)
         b (abs-num b)]
    (if (zero? b) a (recur b (rem a b)))))

(defn- ceil-div
  "Exact ceil(a / b) for positive integers a, b."
  [a b]
  (quot (+' a (dec' b)) b))

(defn- checked-int-lit ^long [l]
  (if (and (instance? Long l)
           (let [v (.longValue ^Long l)]
             (and (not (zero? v))
                  (clojure.core/>= v (clojure.core/- Integer/MAX_VALUE))
                  (clojure.core/<= v Integer/MAX_VALUE))))
    (.longValue ^Long l)
    (if (and (integer? l)
             (not (zero? l))
             (clojure.core/>= l (clojure.core/- Integer/MAX_VALUE))
             (clojure.core/<= l Integer/MAX_VALUE))
      (long l)
      (throw (ex-info (str "Expected a non-zero 32-bit integer literal, got " (pr-str l))
                      {:literal l})))))

(defn- ^VecInt vec-int [coll]
  (if (vector? coll)
    (let [n (count coll)
          arr (int-array n)]
      (dotimes [i n]
        (aset arr i (int (checked-int-lit (nth coll i)))))
      (VecInt. arr))
    (let [v (vec coll)
          n (count v)
          arr (int-array n)]
      (dotimes [i n]
        (aset arr i (int (checked-int-lit (nth v i)))))
      (VecInt. arr))))

(defn- ^Vec vec-bigint [coll]
  (let [^"[Ljava.math.BigInteger;" arr (into-array BigInteger (map ->bigint coll))]
    (Vec. arr)))

(def ^:private sat4j-stat-key-map
  {"starts"                :starts
   "decisions"             :decisions
   "propagations"          :propagations
   "inspects"              :inspects
   "shortcuts"             :shortcuts
   "conflicts"             :conflicts
   "learnedliterals"       :learned-literals
   "learnedclauses"        :learned-clauses
   "ignoredclauses"        :ignored-clauses
   "learnedbinaryclauses"  :learned-binary-clauses
   "learnedternaryclauses" :learned-ternary-clauses
   "rootSimplifications"   :root-simplifications
   "reducedliterals"       :reduced-literals
   "changedreason"         :changed-reason
   "reduceddb"             :reduced-db
   "updateLBD"             :update-lbd
   "importedUnits"         :imported-units})

(defn- solver-stats [^ISolver solver]
  ;; ManyCore.getStat requires a winner, which may change between probes.
  ;; Sum the workers' counters so both snapshots measure the same solvers.
  (if (instance? ManyCore solver)
    (reduce (fn [stats worker] (merge-with + stats (solver-stats worker)))
            {} (.getSolvers ^ManyCore solver))
    (.getStat solver)))

(defn- stats-map [^ISolver solver]
  (into {}
        (map (fn [[k v]]
               [(get sat4j-stat-key-map k (keyword k)) v]))
        (solver-stats solver)))

(def ^:private valid-opt-strategies #{:auto :binary :linear})

(def ^:private max-timeout-ms 4000000000000) ; ~126 years; avoids System/nanoTime arithmetic overflow

(defn resolve-timeout-spec
  "Validate and resolve :timeout / :timeout-on-conflicts options into
   nil, {:mode :ms :limit n}, or {:mode :conflicts :limit n}.
   Throws if both :timeout and :timeout-on-conflicts are specified."
  [{:keys [timeout timeout-on-conflicts]}]
  (when (and (some? timeout) (some? timeout-on-conflicts))
    (throw (ex-info "Cannot specify both :timeout and :timeout-on-conflicts"
                    {:timeout timeout :timeout-on-conflicts timeout-on-conflicts})))
  (cond
    (some? timeout-on-conflicts)
    (do
      (when-not (and (integer? timeout-on-conflicts)
                     (pos? timeout-on-conflicts)
                     (clojure.core/<= timeout-on-conflicts Integer/MAX_VALUE))
        (throw (ex-info ":timeout-on-conflicts must be a positive 32-bit integer"
                        {:option :timeout-on-conflicts :value timeout-on-conflicts})))
      {:mode :conflicts :limit (long timeout-on-conflicts)})

    (some? timeout)
    (do
      (when-not (and (integer? timeout)
                     (pos? timeout)
                     (if sat/*timeout-on-conflicts*
                       (clojure.core/<= timeout Integer/MAX_VALUE)
                       (clojure.core/<= timeout Long/MAX_VALUE)))
        (throw (ex-info (if sat/*timeout-on-conflicts*
                          ":timeout (conflicts mode) must be a positive 32-bit integer"
                          ":timeout must be a positive integer")
                        {:option :timeout :value timeout})))
      {:mode (if sat/*timeout-on-conflicts* :conflicts :ms)
       :limit (long timeout)})

    :else nil))

(defn- resolve-phase-strategy
  "Resolve a :strategy option (keyword or IPhaseSelectionStrategy instance)
   into a Sat4j IPhaseSelectionStrategy, or nil."
  ^IPhaseSelectionStrategy [strategy]
  (cond
    (nil? strategy) nil
    (instance? IPhaseSelectionStrategy strategy) strategy
    :else
    (case strategy
      :positive     (PositiveLiteralSelectionStrategy.)
      :negative     (NegativeLiteralSelectionStrategy.)
      :random       (RandomLiteralSelectionStrategy.)
      :rsat         (RSATPhaseSelectionStrategy.)
      :rsat-learned (RSATLastLearnedClausesPhaseSelectionStrategy.)
      :last-learned (PhaseInLastLearnedClauseSelectionStrategy.)
      :auto-erase   (PhaseCachingAutoEraseStrategy.)
      (throw (ex-info (str "Unknown :strategy " (pr-str strategy)
                           "; expected one of :positive, :negative, :random, :rsat, "
                           ":rsat-learned, :last-learned, :auto-erase, or an IPhaseSelectionStrategy")
                      {:option :strategy
                       :value strategy
                       :supported #{:positive :negative :random :rsat :rsat-learned :last-learned :auto-erase}})))))

(def ^:dynamic *use-neon-solver*
  "Deprecated compatibility flag. Prefer `:solver :neon|:sat4j` or `rolling-stones.sat/*default-solver*`."
  true)

(def ^:private valid-solvers #{:neon :sat4j})

(defn validate-solver-choice!
  "Validate :solver / :solver-fn options and resolve the effective backend (:neon, :sat4j, or :custom)."
  [{:keys [solver solver-fn]}]
  (when (and (some? solver) (some? solver-fn))
    (throw (ex-info "Cannot specify both :solver and :solver-fn"
                    {:solver solver :solver-fn solver-fn})))
  (when (and (some? solver) (not (contains? valid-solvers solver)))
    (throw (ex-info (str "Unknown :solver " (pr-str solver)
                         "; expected :neon or :sat4j")
                    {:option :solver
                     :value solver
                     :supported valid-solvers})))
  (if solver-fn
    :custom
    (let [chosen (or solver
                     (when (false? *use-neon-solver*) :sat4j)
                     sat/*default-solver*)]
      (when-not (contains? valid-solvers chosen)
        (throw (ex-info (str "Unknown rolling-stones.sat/*default-solver* " (pr-str chosen)
                             "; expected :neon or :sat4j")
                        {:option :solver
                         :value chosen
                         :supported valid-solvers})))
      chosen)))

(defn resolve-threads
  "Validate and resolve `:threads` option (`nil` -> 1, positive int -> clamped [1..16],
   `:auto` -> min(8, availableProcessors))."
  ^long [threads]
  (cond
    (nil? threads) 1
    (clojure.core/= threads :auto)
    (long (min 8 (max 1 (.availableProcessors (Runtime/getRuntime)))))
    (and (integer? threads) (pos? threads))
    (if (clojure.core/>= threads 16) 16 (long threads))
    :else
    (throw (ex-info (str "Invalid :threads " (pr-str threads)
                         "; expected a positive integer or :auto")
                    {:option :threads :value threads}))))

(defn validate-opt-strategy!
  "Validate :opt-strategy value when provided."
  [opt-strategy]
  (when (and (some? opt-strategy) (not (contains? valid-opt-strategies opt-strategy)))
    (throw (ex-info (str "Unknown :opt-strategy " (pr-str opt-strategy)
                         "; expected one of :auto, :binary, or :linear")
                    {:option :opt-strategy
                     :value opt-strategy
                     :supported valid-opt-strategies})))
  opt-strategy)

(defn ^:no-doc solution-keys
  "Choose user variables for blocking clauses. Decoding always uses the full model."
  ([requested vars]
   (if (nil? requested)
     vars
     (do
       (when-not (or (sequential? requested) (set? requested))
         (throw (ex-info ":distinct-by expects a sequence or set of variable keys"
                         {:option :distinct-by :value requested})))
       (let [known (set vars)]
         (doseq [k requested]
           (when-not (contains? known k)
             (throw (ex-info (str "Unknown variable in :distinct-by: " (pr-str k))
                             {:option :distinct-by :key k}))))
         (distinct (seq requested))))))
  ([requested vars bools]
   (solution-keys requested (concat vars bools))))

(defn- validate-block-vars!
  "Validate :block-vars option when supplied (must be a collection of positive 32-bit integers).
   Returns a vector of distinct int variable IDs, or nil when block-vars is nil."
  [block-vars]
  (when (some? block-vars)
    (when-not (and (coll? block-vars) (not (map? block-vars)) (not (record? block-vars)))
      (throw (ex-info (str ":block-vars must be a collection of positive 32-bit integers, got "
                           (pr-str block-vars))
                      {:option :block-vars :value block-vars})))
    (vec (distinct
           (map (fn [v]
                  (when-not (and (integer? v)
                                 (pos? v)
                                 (clojure.core/<= v Integer/MAX_VALUE))
                    (throw (ex-info (str ":block-vars entries must be positive 32-bit integers, got "
                                         (pr-str v))
                                    {:option :block-vars :entry v :block-vars block-vars})))
                  (int v))
                block-vars)))))

(defn validate-solver-opts!
  "Normalize and validate common solver options across core, pb, fd, and bv entry points."
  [opts]
  (let [m (cond
            (nil? opts) {}
            (integer? opts) {:timeout opts}
            (map? opts) opts
            :else (throw (ex-info (str "Invalid solver options: " (pr-str opts)
                                       "; expected nil, a positive integer timeout, or an options map")
                                  {:opts opts})))]
    (when (contains? m :assumptions)
      (throw (ex-info "Pass assumptions as the second argument to rolling-stones.core/query-session or backbone-session"
                      {:option :assumptions})))
    (resolve-timeout-spec m)
    (when (and (some? (:minimize m)) (some? (:maximize m)))
      (throw (ex-info "Cannot specify both :minimize and :maximize"
                      {:minimize (:minimize m) :maximize (:maximize m)})))
    (validate-opt-strategy! (:opt-strategy m))
    (validate-solver-choice! m)
    (resolve-threads (:threads m))
    (resolve-phase-strategy (:strategy m))
    (when (some? (:block-vars m))
      (validate-block-vars! (:block-vars m)))
    (when (and (some? (:timeout-atom m))
               (not (instance? clojure.lang.IAtom (:timeout-atom m))))
      (throw (ex-info ":timeout-atom must be an atom"
                      {:option :timeout-atom :value (:timeout-atom m)})))
    m))

(defn- make-budget [timeout-spec]
  (when timeout-spec
    (case (:mode timeout-spec)
      :ms
      (let [lim (min (long (:limit timeout-spec)) (long max-timeout-ms))]
        {:mode :ms
         :deadline-ns (clojure.core/+ (System/nanoTime) (clojure.core/* lim 1000000))})
      :conflicts
      {:mode :conflicts
       :limit (long (:limit timeout-spec))
       :used-conflicts 0})))

(defn- solver-conflicts ^long [^ISolver solver]
  (let [c (get (solver-stats solver) "conflicts")]
    (if (number? c) (long c) 0)))

(defn- set-timeout-atom! [timeout-atom]
  (when timeout-atom
    (reset! timeout-atom true))
  nil)

(defn- init-solver-timeout! [^ISolver solver budget]
  (when (and (not budget) (not (instance? NeonSolver solver)))
    (.setTimeoutOnConflicts solver Integer/MAX_VALUE)))

(defn- apply-remaining-timeout!
  "Apply remaining wall-clock or conflict budget to `solver` before a Sat4j search call.
   Returns true if budget remains, or sets `timeout-atom` and returns false if exhausted."
  [^ISolver solver budget timeout-atom]
  (if-not budget
    true
    (case (:mode budget)
      :ms
      (let [rem-ns (clojure.core/- (long (:deadline-ns budget)) (System/nanoTime))]
        (if (clojure.core/<= rem-ns 0)
          (do (set-timeout-atom! timeout-atom) false)
          (do (.setTimeoutMs solver (max 1 (quot rem-ns 1000000)))
              true)))

      :conflicts
      (let [used (clojure.core/+ (long (:used-conflicts budget))
                                 (max 0 (clojure.core/- (solver-conflicts solver)
                                                        (long (:start-conflicts budget 0)))))
            rem (clojure.core/- (long (:limit budget)) used)]
        (if (clojure.core/<= rem 0)
          (do (set-timeout-atom! timeout-atom) false)
          (do (.setTimeoutOnConflicts solver (int (min Integer/MAX_VALUE rem)))
              true))))))

(defn- advance-conflict-budget [budget used-in-phase]
  (if (and budget (clojure.core/= (:mode budget) :conflicts))
    (update budget :used-conflicts clojure.core/+ (long used-in-phase))
    budget))

(defn- budget-exhausted? [budget]
  (boolean
    (when budget
      (case (:mode budget)
        :ms        (clojure.core/<= (clojure.core/- (long (:deadline-ns budget)) (System/nanoTime)) 0)
        :conflicts (clojure.core/<= (clojure.core/- (long (:limit budget)) (long (:used-conflicts budget))) 0)))))

;; ---------------------------------------------------------------------------
;; Linear & PB normalization
;; ---------------------------------------------------------------------------

(defn- fold-lit-const [l]
  (if (and (instance? Not l) (boolean? (.-literal ^Not l)))
    (not (.-literal ^Not l))
    l))

(defn normalize-linear-expr
  "Experimental. Normalize an expression `offset + sum(c_i * lit_i)` into strictly positive
   integer weights over distinct variables.
   var-fn extracts the underlying variable from a literal,
   neg?-fn checks if a literal is negated,
   negate-fn returns the negated literal.
   Returns {:terms [[coeff lit] ...] :const n :weight-sum w}."
  [terms offset var-fn neg?-fn negate-fn]
  (let [init-const (->num offset)
        [var->coeff const]
        (reduce
          (fn [[m cacc] [coeff lit]]
            (let [c (->num coeff)
                  lit (fold-lit-const lit)]
              (cond
                (zero? c) [m cacc]
                (true? lit)  [m (+' cacc c)]
                (false? lit) [m cacc]
                (neg?-fn lit)
                (let [v (var-fn lit)
                      nxt (-' (get m v 0) c)]
                  [(if (zero? nxt) (dissoc m v) (assoc m v nxt))
                   (+' cacc c)])
                :else
                (let [v (var-fn lit)
                      nxt (+' (get m v 0) c)]
                  [(if (zero? nxt) (dissoc m v) (assoc m v nxt))
                   cacc]))))
          [{} init-const]
          terms)]
    (loop [kvs (seq var->coeff)
           pos-terms (transient [])
           pos-const const
           wsum (num 0)]
      (if-let [[v c] (first kvs)]
        (if (pos? c)
          (recur (next kvs)
                 (conj! pos-terms [c v])
                 pos-const
                 (+' wsum c))
          (let [ac (-' c)]
            (recur (next kvs)
                   (conj! pos-terms [ac (negate-fn v)])
                   (-' pos-const ac)
                   (+' wsum ac))))
        {:terms (persistent! pos-terms)
         :const pos-const
         :weight-sum wsum}))))

(defn- gcd-terms [terms]
  (reduce (fn [g [c _]]
            (if (clojure.core/= g 1)
              (reduced 1)
              (gcd-num g c)))
          0
          terms))

(defn normalize-ge
  "Experimental. Normalize `sum(c_i * lit_i) >= rhs` to positive-coeff >= form.
   Returns one of:
     {:status :tautology}
     {:status :contradiction}
     {:status :ok :terms [[coeff lit] ...] :rhs k :weight-sum w}"
  [terms rhs var-fn neg?-fn negate-fn]
  (b/cond
    :let [{:keys [terms const weight-sum]}
          (normalize-linear-expr terms 0 var-fn neg?-fn negate-fn)
          k (-' (->num rhs) const)]
    (clojure.core/<= k 0) {:status :tautology}
    (clojure.core/> k weight-sum) {:status :contradiction}
    :let [g (gcd-terms terms)]
    (clojure.core/<= g 1) {:status :ok :terms terms :rhs k :weight-sum weight-sum}
    :let [k' (ceil-div k g)
          w' (quot weight-sum g)]
    (clojure.core/> k' w') {:status :contradiction}
    {:status :ok
     :terms (mapv (fn [[c l]] [(quot c g) l]) terms)
     :rhs k'
     :weight-sum w'}))

(defn normalize-le
  "Experimental. Normalize `sum(c_i * lit_i) <= rhs` to positive-coeff >= form."
  [terms rhs var-fn neg?-fn negate-fn]
  (let [neg-terms (mapv (fn [[c l]] [(-' (->num c)) l]) terms)
        neg-rhs (-' (->num rhs))]
    (normalize-ge neg-terms neg-rhs var-fn neg?-fn negate-fn)))

(defn normalize-pb-constraint
  "Experimental. Normalize a PBConstraint into a vector of positive-coeff >= specs,
   or :tautology / :contradiction."
  [^PBConstraint pbc var-fn neg?-fn negate-fn]
  (case (:op pbc)
    :>=
    (let [res (normalize-ge (:terms pbc) (:rhs pbc) var-fn neg?-fn negate-fn)]
      (case (:status res)
        :tautology :tautology
        :contradiction :contradiction
        [res]))
    :<=
    (let [res (normalize-le (:terms pbc) (:rhs pbc) var-fn neg?-fn negate-fn)]
      (case (:status res)
        :tautology :tautology
        :contradiction :contradiction
        [res]))
    :=
    (let [ge (normalize-ge (:terms pbc) (:rhs pbc) var-fn neg?-fn negate-fn)
          le (normalize-le (:terms pbc) (:rhs pbc) var-fn neg?-fn negate-fn)]
      (cond
        (or (clojure.core/= (:status ge) :contradiction)
            (clojure.core/= (:status le) :contradiction))
        :contradiction

        (and (clojure.core/= (:status ge) :tautology)
             (clojure.core/= (:status le) :tautology))
        :tautology

        (clojure.core/= (:status ge) :tautology) [le]
        (clojure.core/= (:status le) :tautology) [ge]
        :else [ge le]))))

(defn- int-var-fn [lit] (Math/abs (int lit)))
(defn- int-neg?-fn [lit] (neg? (int lit)))
(defn- int-negate-fn [lit] (- (int lit)))

(defn- sym-var-fn [lit] (if (sat/not? lit) (:literal lit) lit))
(defn- sym-neg?-fn [lit] (sat/not? lit))
(defn- sym-negate-fn [lit] (sat/negate lit))

;; ---------------------------------------------------------------------------
;; Polarity-aware compilation context & protocol
;; ---------------------------------------------------------------------------

(defn flip-polarity
  "Experimental. Swap :pos and :neg, preserving :both."
  [pol]
  (case pol
    :pos :neg
    :neg :pos
    :both :both))

(def ^:private aux-sentinel (sat/->AuxVar 0))

(deftype EquivKey [x ^int h]
  Object
  (hashCode [_] h)
  (equals [_ other]
    (and (instance? EquivKey other)
         (clojure.lang.Util/equiv x (.-x ^EquivKey other)))))

(defn equiv-key
  "Experimental. Wrap a Clojure value for use as a key in a java.util.HashMap
   using Clojure equiv/hasheq semantics (so distinct defrecord classes with
   identical fields never collide under Java .equals)."
  ^EquivKey [x]
  (EquivKey. x (clojure.lang.Util/hasheq x)))

(defn make-compile-ctx
  "Experimental. Create a fresh compilation context for polarity-aware lowering."
  ([] (make-compile-ctx nil))
  ([ext]
   {:clauses    (volatile! (transient []))
    :cards      (volatile! (transient []))
    :pbs        (volatile! (transient []))
    :xors       (volatile! (transient []))
    :unsat?     (volatile! false)
    :aux-ctr    (volatile! 0)
    :user-bools (volatile! (transient #{}))
    :gate-cache (java.util.HashMap.)
    :ext        ext}))

(defn make-int-compile-ctx
  "Experimental. Create an integer-first compilation context writing clauses directly
   into an IntClauseStore with single-pass variable ID assignment."
  ([] (make-int-compile-ctx nil))
  ([ext]
   {:store      (IntClauseStore. 512)
    :sym->id    (volatile! (transient {}))
    :id->sym    (volatile! (transient []))
    :num-vars   (int-array 1)
    :scratch    (volatile! (int-array 64))
    :cards      (volatile! (transient []))
    :pbs        (volatile! (transient []))
    :xors       (volatile! (transient []))
    :gates      (volatile! (transient []))
    :unsat?     (volatile! false)
    :aux-ctr    (volatile! 0)
    :user-bools (volatile! (transient #{}))
    :gate-cache (java.util.HashMap.)
    :ext        ext}))

(defn ctx-unsat!
  "Experimental. Mark the current compilation context as unsatisfiable."
  [ctx]
  (vreset! (:unsat? ctx) true)
  (when-let [^IntClauseStore st (:store ctx)]
    (.markUnsat st))
  nil)

(defn ctx-unsat?
  "Experimental. Return whether the compiler has detected a contradiction in this context."
  [ctx]
  (or @(:unsat? ctx)
      (when-let [^IntClauseStore st (:store ctx)]
        (.isUnsat st))))

(defn intern-var!
  "Experimental. Intern a symbolic variable in an integer-first ctx and return its positive int ID."
  ^long [ctx v]
  (if (and (instance? AuxVar v) (instance? Integer (.-id ^AuxVar v)))
    (.longValue ^Integer (.-id ^AuxVar v))
    (let [ids-vol (:sym->id ctx)
          ^ITransientMap m @ids-vol
          existing (.valAt m v)]
      (if (some? existing)
        (.longValue ^Number existing)
        (let [^ints nv (:num-vars ctx)
              id (unchecked-inc-int (aget nv 0))]
          (aset nv 0 id)
          (vreset! ids-vol (assoc! m v id))
          (vswap! (:id->sym ctx) conj! v)
          (long id))))))

(defn intern-lit!
  "Experimental. Intern a symbolic literal (var or Not) in an integer-first ctx and return its signed int ID."
  ^long [ctx l]
  (if (instance? Not l)
    (clojure.core/- (intern-var! ctx (.-literal ^Not l)))
    (intern-var! ctx l)))

(defn emit-gate!
  "Experimental. Record a combinational gate definition [op out in1 in2 in3] in an integer-first ctx."
  ([ctx op out in1 in2] (emit-gate! ctx op out in1 in2 nil))
  ([ctx op out in1 in2 in3]
   (when-let [gv (:gates ctx)]
     (vswap! gv conj! (int op))
     (vswap! gv conj! (int (intern-lit! ctx out)))
     (vswap! gv conj! (int (intern-lit! ctx in1)))
     (vswap! gv conj! (int (intern-lit! ctx in2)))
     (vswap! gv conj! (if (some? in3) (int (intern-lit! ctx in3)) 0)))
   nil))

(defn fresh-aux!
  "Experimental. Allocate a fresh auxiliary Boolean variable in this context."
  [ctx]
  (if-let [^ints nv (:num-vars ctx)]
    (let [id (unchecked-inc-int (aget nv 0))
          aux (->AuxVar (Integer/valueOf id))]
      (aset nv 0 id)
      (vswap! (:id->sym ctx) conj! aux)
      aux)
    (->AuxVar (vswap! (:aux-ctr ctx) inc))))

(defn fresh-aux-int!
  "Experimental. Allocate a fresh anonymous auxiliary SAT variable directly as a positive int ID."
  ^long [ctx]
  (let [^ints nv (:num-vars ctx)
        id (unchecked-inc-int (aget nv 0))]
    (aset nv 0 id)
    (vswap! (:id->sym ctx) conj! aux-sentinel)
    (long id)))

(defn record-user-bool!
  "Experimental. Register a user Boolean variable for solution decoding."
  [ctx v]
  (when (nil? v)
    (throw (ex-info "nil is not a valid Boolean variable" {:item nil})))
  (when-not (sat/internal-lit? v)
    (vswap! (:user-bools ctx) conj! v)))

(defn- complementary-lits? [a b]
  (let [na (sat/not? a)
        nb (sat/not? b)]
    (and (not= na nb)
         (clojure.core/= (if na (:literal a) a)
                         (if nb (:literal b) b)))))

(defn- emit-clause-int-general! [ctx ^IntClauseStore store lits]
  (let [s-vol (:scratch ctx)]
    (loop [ls (seq lits)
           ^ints buf @s-vol
           n (int 0)]
      (if ls
        (let [l (fold-lit-const (first ls))]
          (cond
            (true? l) nil
            (false? l) (recur (next ls) buf n)
            :else
            (let [il (int (intern-lit! ctx l))
                  ^ints buf (if (clojure.core/== n (alength buf))
                              (let [nb (java.util.Arrays/copyOf buf (clojure.core/* 2 (alength buf)))]
                                (vreset! s-vol nb)
                                nb)
                              buf)]
              (aset buf n il)
              (recur (next ls) buf (unchecked-inc-int n)))))
        (if (zero? n)
          (ctx-unsat! ctx)
          (do (.addClause store buf n)
              (when (.isUnsat store)
                (ctx-unsat! ctx))))))))

(defn- emit-clause-general! [ctx lits]
  (loop [ls (seq lits)
         acc (transient [])
         seen (transient #{})]
    (if ls
      (let [l (fold-lit-const (first ls))]
        (cond
          (true? l) nil ; clause is satisfied
          (false? l) (recur (next ls) acc seen)
          (contains? seen (sat/negate l)) nil ; tautology (x or !x)
          (contains? seen l) (recur (next ls) acc seen)
          :else (recur (next ls) (conj! acc l) (conj! seen l))))
      (let [cl (persistent! acc)]
        (if (empty? cl)
          (ctx-unsat! ctx)
          (vswap! (:clauses ctx) conj! cl))))))

(defn emit-clause!
  "Experimental. Emit a symbolic CNF clause, performing boolean constant folding."
  [ctx lits]
  (when-not @(:unsat? ctx)
    (if-let [^IntClauseStore store (:store ctx)]
      (if (vector? lits)
        (let [^IPersistentVector v lits]
          (case (.count v)
            0 (ctx-unsat! ctx)
            1 (let [a (fold-lit-const (.nth v 0))]
                (cond
                  (true? a) nil
                  (false? a) (ctx-unsat! ctx)
                  :else (.addUnit store (int (intern-lit! ctx a)))))
            2 (let [a (fold-lit-const (.nth v 0))
                    b (fold-lit-const (.nth v 1))]
                (if (or (boolean? a) (boolean? b))
                  (emit-clause-int-general! ctx store lits)
                  (.addBinary store (int (intern-lit! ctx a)) (int (intern-lit! ctx b)))))
            3 (let [a (fold-lit-const (.nth v 0))
                    b (fold-lit-const (.nth v 1))
                    c (fold-lit-const (.nth v 2))]
                (if (or (boolean? a) (boolean? b) (boolean? c))
                  (emit-clause-int-general! ctx store lits)
                  (.addTernary store
                               (int (intern-lit! ctx a))
                               (int (intern-lit! ctx b))
                               (int (intern-lit! ctx c)))))
            4 (let [a (fold-lit-const (.nth v 0))
                    b (fold-lit-const (.nth v 1))
                    c (fold-lit-const (.nth v 2))
                    d (fold-lit-const (.nth v 3))]
                (if (or (boolean? a) (boolean? b) (boolean? c) (boolean? d))
                  (emit-clause-int-general! ctx store lits)
                  (.addQuad store
                            (int (intern-lit! ctx a))
                            (int (intern-lit! ctx b))
                            (int (intern-lit! ctx c))
                            (int (intern-lit! ctx d)))))
            (emit-clause-int-general! ctx store lits)))
        (emit-clause-int-general! ctx store lits))
      (if (vector? lits)
        (case (count lits)
          0 (ctx-unsat! ctx)
          1 (let [a (fold-lit-const (nth lits 0))]
              (cond
                (true? a) nil
                (false? a) (ctx-unsat! ctx)
                :else (vswap! (:clauses ctx) conj! [a])))
          2 (let [a (fold-lit-const (nth lits 0))
                  b (fold-lit-const (nth lits 1))]
              (if (or (boolean? a) (boolean? b))
                (emit-clause-general! ctx lits)
                (cond
                  (clojure.core/= a b) (vswap! (:clauses ctx) conj! [a])
                  (complementary-lits? a b) nil
                  :else (vswap! (:clauses ctx) conj! [a b]))))
          3 (let [a (fold-lit-const (nth lits 0))
                  b (fold-lit-const (nth lits 1))
                  c (fold-lit-const (nth lits 2))]
              (if (or (boolean? a) (boolean? b) (boolean? c))
                (emit-clause-general! ctx lits)
                (cond
                  (or (complementary-lits? a b)
                      (complementary-lits? a c)
                      (complementary-lits? b c)) nil
                  (and (not= a b) (not= a c) (not= b c))
                  (vswap! (:clauses ctx) conj! [a b c])
                  :else (emit-clause-general! ctx lits))))
          (emit-clause-general! ctx lits))
        (emit-clause-general! ctx lits)))))

(declare emit-pb-ge!)

(defn- distinct-sym-vars? [lits]
  (let [n (count lits)]
    (or (clojure.core/<= n 1)
        (loop [xs (seq lits) seen (transient #{})]
          (if xs
            (let [v (sym-var-fn (first xs))]
              (if (contains? seen v)
                false
                (recur (next xs) (conj! seen v))))
            true)))))

(defn emit-card!
  "Experimental. Emit a native rolling-stones.core/Constraint over plain symbolic literals.
   Folds Boolean constants (including negated Booleans) into the threshold before storing,
   and normalizes repeated/complementary variables via PB constraints so Sat4j and Neon agree."
  [ctx constraint]
  (when-not @(:unsat? ctx)
    (loop [xs (seq (:literals constraint))
           trues (long 0)
           rem (transient [])]
      (if xs
        (let [l (fold-lit-const (first xs))]
          (cond
            (true? l)  (recur (next xs) (unchecked-inc trues) rem)
            (false? l) (recur (next xs) trues rem)
            :else      (recur (next xs) trues (conj! rem l))))
        (let [clean (persistent! rem)
              m (count clean)
              k (-' (->num (:n constraint)) trues)
              distinct? (distinct-sym-vars? clean)
              emit-native! (fn []
                             (let [nk (long k)]
                               (if (:store ctx)
                                 (let [int-lits (mapv #(int (intern-lit! ctx %)) clean)]
                                   (vswap! (:cards ctx) conj! (assoc constraint :n nk :literals int-lits)))
                                 (vswap! (:cards ctx) conj! (assoc constraint :n nk :literals clean)))))]
          (case (:type constraint)
            :at-least
            (cond
              (clojure.core/<= k 0) nil
              (clojure.core/> k m) (ctx-unsat! ctx)
              (not distinct?)
              (emit-pb-ge! ctx (normalize-ge (mapv (fn [l] [1 l]) clean) k
                                             sym-var-fn sym-neg?-fn sym-negate-fn))
              (clojure.core/= k 1) (emit-clause! ctx clean)
              (clojure.core/= k m) (doseq [l clean] (emit-clause! ctx [l]))
              :else (emit-native!))
            :at-most
            (cond
              (neg? k) (ctx-unsat! ctx)
              (clojure.core/>= k m) nil
              (not distinct?)
              (emit-pb-ge! ctx (normalize-le (mapv (fn [l] [1 l]) clean) k
                                             sym-var-fn sym-neg?-fn sym-negate-fn))
              (zero? k) (doseq [l clean] (emit-clause! ctx [(sat/negate l)]))
              :else (emit-native!))
            :exactly
            (cond
              (or (neg? k) (clojure.core/> k m)) (ctx-unsat! ctx)
              (not distinct?)
              (let [terms (mapv (fn [l] [1 l]) clean)]
                (emit-pb-ge! ctx (normalize-ge terms k sym-var-fn sym-neg?-fn sym-negate-fn))
                (emit-pb-ge! ctx (normalize-le terms k sym-var-fn sym-neg?-fn sym-negate-fn)))
              (zero? k) (doseq [l clean] (emit-clause! ctx [(sat/negate l)]))
              (clojure.core/= k m) (doseq [l clean] (emit-clause! ctx [l]))
              :else (emit-native!))))))))

(defn emit-int-card!
  "Experimental. Emit a native cardinality constraint whose literals are already signed ints."
  [ctx constraint]
  (when-not @(:unsat? ctx)
    (vswap! (:cards ctx) conj! constraint)))

(defn emit-xor!
  "Experimental. Emit a native GF(2) parity constraint: even? true => sum(lits) == 0 mod 2.
   Folds Boolean constants (true toggles parity, false is dropped) before storing."
  [ctx even? lits]
  (when-not @(:unsat? ctx)
    (loop [xs (seq lits)
           ev? (boolean even?)
           kept (transient [])]
      (if xs
        (let [raw (first xs)
              l (if (and (sat/not? raw) (boolean? (:literal raw)))
                  (not (:literal raw))
                  raw)]
          (cond
            (false? l) (recur (next xs) ev? kept)
            (true? l)  (recur (next xs) (boolean (not ev?)) kept)
            :else      (recur (next xs) ev? (conj! kept l))))
        (let [clean (persistent! kept)]
          (cond
            (empty? clean)
            (when-not ev? (ctx-unsat! ctx))

            (clojure.core/= 1 (count clean))
            (let [l (nth clean 0)]
              (emit-clause! ctx [(if ev? (sat/negate l) l)]))

            (:store ctx)
            (let [int-lits (mapv #(int (intern-lit! ctx %)) clean)]
              (vswap! (:xors ctx) conj! [ev? int-lits]))

            :else
            (vswap! (:xors ctx) conj! [ev? clean])))))))

(defn emit-pb-ge!
  "Experimental. Emit a normalized positive-coeff PB inequality {:terms [[coeff lit] ...] :rhs k}."
  [ctx norm]
  (b/cond
    @(:unsat? ctx) nil
    (clojure.core/= (:status norm) :tautology) nil
    (clojure.core/= (:status norm) :contradiction) (ctx-unsat! ctx)
    :let [terms (:terms norm)
          rhs (:rhs norm)]
    ;; All coefficients equal 1 -> pure cardinality or clause!
    (every? (fn [[c _]] (clojure.core/= c 1)) terms)
    (let [lits (mapv second terms)
          k (int rhs)]
      (cond
        (clojure.core/= k 1) (emit-clause! ctx lits)
        (clojure.core/= k (count lits)) (doseq [l lits] (emit-clause! ctx [l]))
        :else (emit-card! ctx (sat/at-least k lits))))
    (:store ctx)
    (let [int-terms (mapv (fn [[c l]] [c (int (intern-lit! ctx l))]) terms)]
      (vswap! (:pbs ctx) conj! (assoc norm :terms int-terms)))
    (vswap! (:pbs ctx) conj! norm)))

(defn finalize-ctx
  "Experimental. Consume the transient collections in ctx and return the compiled symbolic model."
  [ctx]
  (let [xors (persistent! @(:xors ctx))]
    (cond-> {:unsat?     @(:unsat? ctx)
             :clauses    (persistent! @(:clauses ctx))
             :cards      (persistent! @(:cards ctx))
             :pbs        (persistent! @(:pbs ctx))
             :user-bools (persistent! @(:user-bools ctx))}
      (seq xors) (assoc :xors xors))))

(defn- encode-objective-spec
  "Encode a symbolic objective {:sense :terms [[coeff lit] ...] :offset n}, folding
   Boolean constants (including (! true)/(! false)) into :offset without interning them."
  [obj-spec encode-lit!]
  (when obj-spec
    (let [init-off (->num (or (:offset obj-spec) 0))
          [ts off]
          (reduce (fn [[acc o] [coeff l]]
                    (let [c (->num coeff)
                          fl (fold-lit-const l)]
                      (cond
                        (zero? c) [acc o]
                        (true? fl) [acc (+' o c)]
                        (false? fl) [acc o]
                        :else [(conj! acc [c (encode-lit! fl)]) o])))
                  [(transient []) init-off]
                  (:terms obj-spec))]
      (assoc obj-spec :terms (persistent! ts) :offset off))))

(defn finalize-int-ir
  "Experimental. Finalize an integer-first compile context directly into an integer IR map."
  ([ctx] (finalize-int-ir ctx nil nil))
  ([ctx obj-spec] (finalize-int-ir ctx obj-spec nil))
  ([ctx obj-spec extra-vars]
   (let [^IntClauseStore store (:store ctx)
         unsat? (or @(:unsat? ctx) (.isUnsat store))
         user-bools (persistent! @(:user-bools ctx))]
     (if unsat?
       {:ir {:unsat? true}
        :user-bools user-bools}
       (let [int-obj (encode-objective-spec obj-spec #(int (intern-lit! ctx %)))
             _ (doseq [v extra-vars] (intern-var! ctx v))
             _ (doseq [v user-bools] (intern-var! ctx v))
             vars (persistent! @(:id->sym ctx))
             sym->int-map (persistent! @(:sym->id ctx))
             nvars (count vars)
             cards (persistent! @(:cards ctx))
             pbs (persistent! @(:pbs ctx))
             xors (persistent! @(:xors ctx))
             gates-vec (when-let [gv (:gates ctx)] (persistent! @gv))
             gates-arr (when (seq gates-vec)
                         (let [gn (count gates-vec)
                               ^ints ga (int-array gn)]
                           (loop [i 0]
                             (when (clojure.core/< i gn)
                               (aset ga i (.intValue ^Number (nth gates-vec i)))
                               (recur (unchecked-inc i))))
                           ga))
             sym-at (fn [^long idx]
                      (let [s (vars (dec idx))]
                        (if (identical? s aux-sentinel)
                          (->AuxVar (Integer/valueOf (int idx)))
                          s)))
             var->int (fn [v]
                        (if (and (instance? AuxVar v) (instance? Integer (.-id ^AuxVar v)))
                          (let [id (.intValue ^Integer (.-id ^AuxVar v))]
                            (if (and (pos? id) (clojure.core/<= id nvars)
                                     (let [slot (vars (dec id))]
                                       (or (identical? slot aux-sentinel)
                                           (clojure.core/= slot v))))
                              id
                              (int (sym->int-map v))))
                          (int (sym->int-map v))))
             lit->int (fn [l]
                        (if (sat/not? l)
                          (clojure.core/- (int (var->int (:literal l))))
                          (int (var->int l))))
             int->lit (fn [i]
                        (let [i (int i)]
                          (if (neg? i)
                            (sat/! (sym-at (clojure.core/- i)))
                            (sym-at i))))]
         {:ir (cond-> {:unsat? false
                       :num-vars nvars
                       :model-vars (vec (range 1 (inc nvars)))
                       :clause-store store
                       :clauses []
                       :cards cards
                       :pbs pbs}
                (seq xors) (assoc :xors xors)
                gates-arr  (assoc :gates gates-arr))
          :vars vars
          :sym->int sym->int-map
          :lit->int lit->int
          :int->lit int->lit
          :int-obj int-obj
          :user-bools user-bools})))))

(defprotocol IBooleanFormula
  (post-formula [this ctx polarity]
    "Assert this formula holds (:pos) or fails (:neg) directly in ctx.")
  (reify-formula [this ctx polarity]
    "Return a symbolic literal (or boolean true/false) representing this formula under polarity (:pos, :neg, or :both)."))

;; Helper to check if a collection of literals has distinct underlying variables
(defn- distinct-vars? [lits]
  (let [vars (map sym-var-fn lits)]
    (clojure.core/= (count vars) (count (set vars)))))

;; Emit guarded PB constraint: (OR guard-lits (sum c_i * lit_i >= rhs))
;; i.e., rhs * g_1 + ... + rhs * g_m + sum c_i * lit_i >= rhs
(defn emit-guarded-pb-ge!
  "Experimental. Emit the disjunction of guard-lits and a normalized PB inequality."
  [ctx guard-lits norm]
  (when-not @(:unsat? ctx)
    (case (:status norm)
      :tautology nil
      :contradiction (emit-clause! ctx guard-lits)
      :ok
      (loop [gs (seq guard-lits)
             kept (transient [])]
        (if gs
          (let [g (fold-lit-const (first gs))]
            (cond
              (true? g) nil ; guard is true -> disjunction is a tautology
              (false? g) (recur (next gs) kept)
              :else (recur (next gs) (conj! kept g))))
          (let [clean-guards (persistent! kept)]
            (if (empty? clean-guards)
              (emit-pb-ge! ctx norm)
              (let [k (:rhs norm)
                    guarded-terms (into (mapv (fn [g] [k g]) clean-guards) (:terms norm))
                    combined (normalize-ge guarded-terms k sym-var-fn sym-neg?-fn sym-negate-fn)]
                (emit-pb-ge! ctx combined)))))))))

;; Reify a normalized positive-coeff PB >= constraint under polarity (:pos, :neg, :both)
(defn reify-norm-pb-ge!
  "Experimental. Return a literal or Boolean representing a normalized PB inequality under polarity."
  [ctx norm polarity]
  (b/cond
    (clojure.core/= (:status norm) :tautology) true
    (clojure.core/= (:status norm) :contradiction) false
    :let [terms (:terms norm)
          k (:rhs norm)
          w (:weight-sum norm)]
    ;; 1 * l >= 1 is literally just l!
    (and (clojure.core/= (count terms) 1)
         (clojure.core/= (first (first terms)) 1)
         (clojure.core/= k 1))
    (second (first terms))
    :let [r (fresh-aux! ctx)]
    ;; Forward: r => (sum c_i l_i >= k)  <=>  k * (!r) + sum c_i l_i >= k
    :do (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
          (emit-guarded-pb-ge! ctx [(sat/negate r)] norm))
    ;; Reverse: (sum c_i l_i >= k) => r  <=>  (!r) => (sum c_i l_i <= k - 1)
    ;; <=> (w - k + 1) * r + sum c_i (!l_i) >= w - k + 1
    :do (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
          (let [rev-k (inc' (-' w k))
                rev-terms (into [[rev-k r]]
                                (map (fn [[c l]] [c (sat/negate l)]) terms))
                rev-norm (normalize-ge rev-terms rev-k sym-var-fn sym-neg?-fn sym-negate-fn)]
            (emit-pb-ge! ctx rev-norm)))
    r))

;; Convert a Constraint (at-least / at-most) to a normalized PB >= spec (or nil if :exactly)
(defn- reify-constraint-lits [ctx lits child-pol]
  (mapv #(reify-formula % ctx child-pol) lits))

(defn- constraint->norm-ge [ctx c polarity]
  (let [t (:type c)
        n (->num (:n c))
        lits (:literals c)]
    (case t
      :at-least
      (if (clojure.core/= polarity :pos)
        (let [rlits (reify-constraint-lits ctx lits :pos)]
          (normalize-ge (mapv (fn [l] [1 l]) rlits) n
                        sym-var-fn sym-neg?-fn sym-negate-fn))
        (let [rlits (reify-constraint-lits ctx lits :neg)]
          (normalize-le (mapv (fn [l] [1 l]) rlits) (dec' n)
                        sym-var-fn sym-neg?-fn sym-negate-fn)))
      :at-most
      (if (clojure.core/= polarity :pos)
        (let [rlits (reify-constraint-lits ctx lits :neg)]
          (normalize-le (mapv (fn [l] [1 l]) rlits) n
                        sym-var-fn sym-neg?-fn sym-negate-fn))
        (let [rlits (reify-constraint-lits ctx lits :pos)]
          (normalize-ge (mapv (fn [l] [1 l]) rlits) (inc' n)
                        sym-var-fn sym-neg?-fn sym-negate-fn)))
      nil)))

(defn- reify-pb-terms [ctx terms op polarity]
  ;; op is :>=, :<=, or :=
  (mapv (fn [[coeff expr]]
          (let [c (->num coeff)
                child-pol (cond
                            (clojure.core/= op :=) :both
                            (clojure.core/= polarity :both) :both
                            (zero? c) :pos
                            :else
                            (let [same-sign? (if (clojure.core/= op :>=) (pos? c) (neg? c))]
                              (if same-sign? polarity (flip-polarity polarity))))]
            [c (reify-formula expr ctx child-pol)]))
        terms))

(defn- pb->norm-ge [ctx ^PBConstraint pbc polarity]
  (case (:op pbc)
    :>=
    (if (clojure.core/= polarity :pos)
      (let [rterms (reify-pb-terms ctx (:terms pbc) :>= :pos)]
        (normalize-ge rterms (:rhs pbc) sym-var-fn sym-neg?-fn sym-negate-fn))
      (let [rterms (reify-pb-terms ctx (:terms pbc) :>= :neg)]
        (normalize-le rterms (dec' (->num (:rhs pbc)))
                      sym-var-fn sym-neg?-fn sym-negate-fn)))
    :<=
    (if (clojure.core/= polarity :pos)
      (let [rterms (reify-pb-terms ctx (:terms pbc) :<= :pos)]
        (normalize-le rterms (:rhs pbc) sym-var-fn sym-neg?-fn sym-negate-fn))
      (let [rterms (reify-pb-terms ctx (:terms pbc) :<= :neg)]
        (normalize-ge rterms (inc' (->num (:rhs pbc)))
                      sym-var-fn sym-neg?-fn sym-negate-fn)))
    nil))

(defprotocol IGuardedDirect
  (try-post-guarded! [this ctx guard-lits polarity]
    "Optionally post (OR guard-lits this) directly in pure CNF without allocating a
     Tseitin aux variable or PB constraint. Returns true if handled, false otherwise."))

(extend-protocol IGuardedDirect
  Object
  (try-post-guarded! [_ _ _ _] false)

  rolling_stones.sat.Not
  (try-post-guarded! [this ctx guard-lits polarity]
    (try-post-guarded! (:literal this) ctx guard-lits (flip-polarity polarity))))

(defprotocol IGuardedPB
  (single-pb-ineq? [this]
    "Pure predicate: true if this formula lowers to a single PB >= inequality under :pos or :neg.")
  (as-norm-ge [this ctx polarity]
    "Lower this single PB inequality under polarity (:pos or :neg) to a normalized PB >= spec."))

(extend-protocol IGuardedPB
  Object
  (single-pb-ineq? [_] false)
  (as-norm-ge [_ _ _] nil)

  rolling_stones.sat.Not
  (single-pb-ineq? [this] (single-pb-ineq? (:literal this)))
  (as-norm-ge [this ctx polarity] (as-norm-ge (:literal this) ctx (flip-polarity polarity)))

  rolling_stones.sat.Constraint
  (single-pb-ineq? [this]
    (or (clojure.core/= (:type this) :at-least)
        (clojure.core/= (:type this) :at-most)))
  (as-norm-ge [this ctx polarity]
    (constraint->norm-ge ctx this polarity))

  PBConstraint
  (single-pb-ineq? [this]
    (or (clojure.core/= (:op this) :>=)
        (clojure.core/= (:op this) :<=)))
  (as-norm-ge [this ctx polarity]
    (pb->norm-ge ctx this polarity)))

(defn- flatten-or-disjuncts-into! [acc exprs]
  (reduce (fn [a e]
            (cond
              (sat/or? e)  (flatten-or-disjuncts-into! a (:literals e))
              (sat/imp? e) (flatten-or-disjuncts-into! (conj! a (sat/NOT (:literal1 e))) [(:literal2 e)])
              :else (conj! a e)))
          acc
          exprs))

(def ^:private plain-impls-cache (volatile! nil))

(defn- only-record-and-default-impls? [impls]
  (let [cached @plain-impls-cache]
    (if (and cached (identical? (first cached) impls))
      (second cached)
      (let [ok? (every? (fn [cls]
                          (or (nil? cls)
                              (identical? cls Object)
                              (identical? cls Boolean)
                              (.isAssignableFrom clojure.lang.IRecord ^Class cls)))
                        (keys impls))]
        (vreset! plain-impls-cache [impls ok?])
        ok?))))

(defn ^:no-doc custom-boolean-formula?
  "True if non-nil, non-Boolean v implements IBooleanFormula directly or via extend-type/extend-protocol
   (beyond the default Object fallback)."
  [v]
  (or (instance? rolling_stones.pb.IBooleanFormula v)
      (let [impls (:impls IBooleanFormula)]
        (if (instance? clojure.lang.IRecord v)
          (not (identical? (find-protocol-impl IBooleanFormula v)
                           (get impls Object)))
          (and (not (only-record-and-default-impls? impls))
               (not (identical? (find-protocol-impl IBooleanFormula v)
                                (get impls Object))))))))

(defprotocol IUserBoolCollector
  (record-formula-user-bools! [this ctx]
    "Record all user Boolean variables occurring in this formula without emitting clauses."))

(extend-protocol IUserBoolCollector
  nil
  (record-formula-user-bools! [_ _ctx]
    (throw (ex-info "nil is not a valid Boolean variable or formula" {:item nil})))

  Boolean
  (record-formula-user-bools! [_ _ctx] nil)

  Object
  (record-formula-user-bools! [this ctx]
    (cond
      (sat/internal-lit? this) nil
      (sat/library-node? this)
      (throw (ex-info (str "Unsupported or misplaced constraint, expression, or declaration in Boolean formula: "
                           (pr-str this))
                      {:item this}))
      (custom-boolean-formula? this)
      (do (reify-formula this ctx :pos) nil)
      :else
      (record-user-bool! ctx this)))

  rolling_stones.sat.Not
  (record-formula-user-bools! [this ctx]
    (record-formula-user-bools! (:literal this) ctx))

  rolling_stones.sat.And
  (record-formula-user-bools! [this ctx]
    (doseq [e (:literals this)]
      (record-formula-user-bools! e ctx)))

  rolling_stones.sat.Or
  (record-formula-user-bools! [this ctx]
    (doseq [e (:literals this)]
      (record-formula-user-bools! e ctx)))

  rolling_stones.sat.Imp
  (record-formula-user-bools! [this ctx]
    (record-formula-user-bools! (:literal1 this) ctx)
    (record-formula-user-bools! (:literal2 this) ctx))

  rolling_stones.sat.Iff
  (record-formula-user-bools! [this ctx]
    (record-formula-user-bools! (:literal1 this) ctx)
    (record-formula-user-bools! (:literal2 this) ctx))

  rolling_stones.sat.Xor
  (record-formula-user-bools! [this ctx]
    (record-formula-user-bools! (:literal1 this) ctx)
    (record-formula-user-bools! (:literal2 this) ctx))

  rolling_stones.sat.Constraint
  (record-formula-user-bools! [this ctx]
    (doseq [e (:literals this)]
      (record-formula-user-bools! e ctx)))

  PBConstraint
  (record-formula-user-bools! [this ctx]
    (doseq [[_ e] (:terms this)]
      (record-formula-user-bools! e ctx))))

(defn- plain-non-record-lit? [l]
  (let [v (if (instance? Not l) (.-literal ^Not l) l)]
    (and (some? v)
         (not (boolean? v))
         (not (instance? clojure.lang.IRecord v))
         (not (sat/internal-lit? v))
         (not (sat/library-node? v))
         (not (custom-boolean-formula? v)))))

(defn- intern-plain-user-lit! ^long [ctx l]
  (let [neg? (instance? Not l)
        v (if neg? (.-literal ^Not l) l)
        ids-vol (:sym->id ctx)
        ^ITransientMap m @ids-vol
        existing (.valAt m v)
        id (if (some? existing)
             (.longValue ^Number existing)
             (let [^ints nv (:num-vars ctx)
                   nid (unchecked-inc-int (aget nv 0))]
               (aset nv 0 nid)
               (vreset! ids-vol (assoc! m v nid))
               (vswap! (:id->sym ctx) conj! v)
               (vswap! (:user-bools ctx) conj! v)
               (long nid)))]
    (if neg? (clojure.core/- id) id)))

(defn- try-post-plain-or-int! [ctx ^IntClauseStore store exprs]
  (when-not @(:unsat? ctx)
    (if (vector? exprs)
      (let [^IPersistentVector ev exprs
            n (.count ev)]
        (when (loop [i 0]
                (if (clojure.core/< i n)
                  (if (plain-non-record-lit? (.nth ev i))
                    (recur (unchecked-inc i))
                    false)
                  true))
          (case n
            0 (ctx-unsat! ctx)
            1 (.addUnit store (int (intern-plain-user-lit! ctx (.nth ev 0))))
            2 (.addBinary store
                          (int (intern-plain-user-lit! ctx (.nth ev 0)))
                          (int (intern-plain-user-lit! ctx (.nth ev 1))))
            3 (.addTernary store
                           (int (intern-plain-user-lit! ctx (.nth ev 0)))
                           (int (intern-plain-user-lit! ctx (.nth ev 1)))
                           (int (intern-plain-user-lit! ctx (.nth ev 2))))
            4 (.addQuad store
                        (int (intern-plain-user-lit! ctx (.nth ev 0)))
                        (int (intern-plain-user-lit! ctx (.nth ev 1)))
                        (int (intern-plain-user-lit! ctx (.nth ev 2)))
                        (int (intern-plain-user-lit! ctx (.nth ev 3))))
            (let [s-vol (:scratch ctx)
                  ^ints buf (let [^ints b @s-vol]
                              (if (clojure.core/> n (alength b))
                                (vreset! s-vol (int-array (max n (clojure.core/* 2 (alength b)))))
                                b))]
              (loop [i 0]
                (when (clojure.core/< i n)
                  (aset buf i (int (intern-plain-user-lit! ctx (.nth ev i))))
                  (recur (unchecked-inc i))))
              (.addClause store buf n)))
          true))
      (when (loop [ls (seq exprs)]
              (if ls
                (if (plain-non-record-lit? (first ls))
                  (recur (next ls))
                  false)
                true))
        (let [s-vol (:scratch ctx)]
          (loop [ls (seq exprs)
                 ^ints buf @s-vol
                 n (int 0)]
            (if ls
              (let [^ints buf (if (clojure.core/== n (alength buf))
                                (let [nb (java.util.Arrays/copyOf buf (clojure.core/* 2 (alength buf)))]
                                  (vreset! s-vol nb)
                                  nb)
                                buf)]
                (aset buf n (int (intern-plain-user-lit! ctx (first ls))))
                (recur (next ls) buf (unchecked-inc-int n)))
              (if (zero? n)
                (ctx-unsat! ctx)
                (.addClause store buf n)))))
        true))))

(defn- post-or-pos! [ctx exprs]
  (when-not (when-let [^IntClauseStore store (:store ctx)]
              (try-post-plain-or-int! ctx store exprs))
    (let [flat (persistent! (flatten-or-disjuncts-into! (transient []) exprs))
          n    (count flat)]
      ;; Single-pass scan for single-pb-ineq? without allocating intermediate lazy seqs
      (loop [i 0, ineq-idx -1, ineq-cnt 0]
        (if (< i n)
          (if (single-pb-ineq? (nth flat i))
            (if (zero? ineq-cnt)
              (recur (inc i) i 1)
              ;; > 1 PB inequalities: standard disjunction
              (emit-clause! ctx (mapv #(reify-formula % ctx :pos) flat)))
            (recur (inc i) ineq-idx ineq-cnt))
          (if (not= ineq-cnt 1)
            (emit-clause! ctx (mapv #(reify-formula % ctx :pos) flat))
            ;; Zero-Tseitin guarded direct or PB constraint!
            (let [node (nth flat ineq-idx)
                  guard-lits (loop [j 0, acc (transient [])]
                               (if (< j n)
                                 (if (clojure.core/= j ineq-idx)
                                   (recur (inc j) acc)
                                   (let [gl (reify-formula (nth flat j) ctx :pos)]
                                     (if (true? gl)
                                       (do
                                         ;; Record user Boolean variables from any unvisited remaining guards!
                                         (loop [k (inc j)]
                                           (when (< k n)
                                             (record-formula-user-bools! (nth flat k) ctx)
                                             (recur (inc k))))
                                         ::tautology)
                                       (recur (inc j) (if (false? gl) acc (conj! acc gl))))))
                                 (persistent! acc)))]
              (if (identical? guard-lits ::tautology)
                (do (record-formula-user-bools! node ctx) nil)
                (when-not (try-post-guarded! node ctx guard-lits :pos)
                  (let [norm (as-norm-ge node ctx :pos)]
                    (cond
                      (nil? norm) (emit-clause! ctx (conj guard-lits (reify-formula node ctx :pos)))
                      (empty? guard-lits) (emit-pb-ge! ctx norm)
                      :else (emit-guarded-pb-ge! ctx guard-lits norm))))))))))))

(defn- post-eq-neg!
  "Assert (sum c_i l_i != rhs) via 1 aux var and 2 guarded PB constraints."
  [ctx terms rhs]
  (b/cond
    :let [r (->num rhs)
          lt-norm (normalize-le terms (dec' r) sym-var-fn sym-neg?-fn sym-negate-fn)
          gt-norm (normalize-ge terms (inc' r) sym-var-fn sym-neg?-fn sym-negate-fn)]
    (or (clojure.core/= (:status lt-norm) :tautology)
        (clojure.core/= (:status gt-norm) :tautology))
    nil
    (and (clojure.core/= (:status lt-norm) :contradiction)
         (clojure.core/= (:status gt-norm) :contradiction))
    (ctx-unsat! ctx)
    (clojure.core/= (:status lt-norm) :contradiction)
    (emit-pb-ge! ctx gt-norm)
    (clojure.core/= (:status gt-norm) :contradiction)
    (emit-pb-ge! ctx lt-norm)
    :let [aux (fresh-aux! ctx)]
    :do (emit-guarded-pb-ge! ctx [(sat/negate aux)] lt-norm)
    (emit-guarded-pb-ge! ctx [aux] gt-norm)))

(defn- reify-eq!
  "Reify (sum c_i l_i = rhs) under polarity (:pos, :neg, :both)."
  [ctx terms rhs polarity]
  (let [ge-norm (normalize-ge terms rhs sym-var-fn sym-neg?-fn sym-negate-fn)
        le-norm (normalize-le terms rhs sym-var-fn sym-neg?-fn sym-negate-fn)]
    (cond
      (or (clojure.core/= (:status ge-norm) :contradiction)
          (clojure.core/= (:status le-norm) :contradiction))
      false

      (and (clojure.core/= (:status ge-norm) :tautology)
           (clojure.core/= (:status le-norm) :tautology))
      true

      (clojure.core/= (:status ge-norm) :tautology)
      (reify-norm-pb-ge! ctx le-norm polarity)

      (clojure.core/= (:status le-norm) :tautology)
      (reify-norm-pb-ge! ctx ge-norm polarity)

      (clojure.core/= polarity :pos)
      ;; Positive half-reification: r => (sum >= rhs) AND r => (sum <= rhs), 0 extra aux vars!
      (let [r (fresh-aux! ctx)]
        (emit-guarded-pb-ge! ctx [(sat/negate r)] ge-norm)
        (emit-guarded-pb-ge! ctx [(sat/negate r)] le-norm)
        r)

      :else
      ;; :neg or :both -> r <=> (r_ge /\ r_le)
      (let [r-ge (reify-norm-pb-ge! ctx ge-norm polarity)
            r-le (reify-norm-pb-ge! ctx le-norm polarity)]
        (reify-formula (sat/AND r-ge r-le) ctx polarity)))))

(defn- post-xor-chain!
  "Flatten nested XOR / IFF / NOT chains and emit a native GF(2) parity constraint
   (for length >= 3) or direct unit/binary clauses (for length <= 2)."
  [ctx root polarity]
  (let [stack (java.util.ArrayList. 16)]
    (.add stack root)
    (loop [odd? (clojure.core/= polarity :pos)
           seen (transient #{})
           order (transient [])]
      (if (pos? (.size stack))
        (let [e (.remove stack (dec (.size stack)))]
          (cond
            (sat/xor? e)
            (do (.add stack (:literal2 e))
                (.add stack (:literal1 e))
                (recur odd? seen order))

            (sat/iff? e)
            (do (.add stack (:literal2 e))
                (.add stack (:literal1 e))
                (recur (boolean (not odd?)) seen order))

            (sat/not? e)
            (do (.add stack (:literal e))
                (recur (boolean (not odd?)) seen order))

            (boolean? e)
            (recur (boolean (if (true? e) (not odd?) odd?)) seen order)

            :else
            (let [l (reify-formula e ctx :both)]
              (if (boolean? l)
                (recur (boolean (if (true? l) (not odd?) odd?)) seen order)
                (let [neg? (sat/not? l)
                      v (if neg? (:literal l) l)
                      odd1 (boolean (if neg? (not odd?) odd?))]
                  (if (contains? seen v)
                    (recur odd1 (disj! seen v) order)
                    (recur odd1 (conj! seen v) (conj! order v))))))))
        (let [kept-set (persistent! seen)
              raw-vars (filterv #(contains? kept-set %) (persistent! order))
              vars (if (clojure.core/= (count raw-vars) (count kept-set))
                     raw-vars
                     (vec (distinct raw-vars)))
              n (count vars)]
          (case n
            0 (when odd? (ctx-unsat! ctx))
            1 (let [v (nth vars 0)]
                (emit-clause! ctx [(if odd? v (sat/negate v))]))
            2 (let [a (nth vars 0)
                    b (nth vars 1)]
                (if odd?
                  (do (emit-clause! ctx [a b])
                      (emit-clause! ctx [(sat/negate a) (sat/negate b)]))
                  (do (emit-clause! ctx [(sat/negate a) b])
                      (emit-clause! ctx [a (sat/negate b)]))))
            (emit-xor! ctx (not odd?) vars)))))))

(extend-protocol IBooleanFormula
  nil
  (post-formula [_ _ctx _polarity]
    (throw (ex-info "nil is not a valid Boolean variable or formula" {:item nil})))
  (reify-formula [_ _ctx _polarity]
    (throw (ex-info "nil is not a valid Boolean variable or formula" {:item nil})))

  Boolean
  (post-formula [this ctx polarity]
    (when (or (and (clojure.core/= polarity :pos) (false? this))
              (and (clojure.core/= polarity :neg) (true? this)))
      (ctx-unsat! ctx)))
  (reify-formula [this _ctx _polarity]
    this)

  Object
  (post-formula [this ctx polarity]
    (cond
      (sat/internal-lit? this)
      (emit-clause! ctx [(if (clojure.core/= polarity :pos) this (sat/negate this))])
      (sat/library-node? this)
      (throw (ex-info (str "Unsupported or misplaced constraint, expression, or declaration in Boolean formula: "
                           (pr-str this))
                      {:item this}))
      :else
      (do (record-user-bool! ctx this)
          (emit-clause! ctx [(if (clojure.core/= polarity :pos) this (sat/negate this))]))))
  (reify-formula [this ctx _polarity]
    (cond
      (sat/internal-lit? this) this
      (sat/library-node? this)
      (throw (ex-info (str "Unsupported or misplaced constraint, expression, or declaration in Boolean formula: "
                           (pr-str this))
                      {:item this}))
      :else
      (do (record-user-bool! ctx this)
          this)))

  rolling_stones.sat.Not
  (post-formula [this ctx polarity]
    (post-formula (:literal this) ctx (flip-polarity polarity)))
  (reify-formula [this ctx polarity]
    (let [l (reify-formula (:literal this) ctx (flip-polarity polarity))]
      (cond
        (true? l) false
        (false? l) true
        :else (sat/negate l))))

  rolling_stones.sat.And
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (doseq [e (:literals this)]
        (post-formula e ctx :pos))
      (post-or-pos! ctx (mapv sat/NOT (:literals this)))))
  (reify-formula [this ctx polarity]
    (let [ls (mapv #(reify-formula % ctx polarity) (:literals this))]
      (cond
        (some false? ls) false
        :else
        (let [clean (filterv #(not (true? %)) ls)]
          (case (count clean)
            0 true
            1 (first clean)
            (let [r (fresh-aux! ctx)]
              (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
                (doseq [l clean]
                  (emit-clause! ctx [(sat/negate r) l])))
              (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
                (emit-clause! ctx (into [r] (map sat/negate clean))))
              r))))))

  rolling_stones.sat.Or
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-or-pos! ctx (:literals this))
      (doseq [e (:literals this)]
        (post-formula e ctx :neg))))
  (reify-formula [this ctx polarity]
    (let [ls (mapv #(reify-formula % ctx polarity) (:literals this))]
      (cond
        (some true? ls) true
        :else
        (let [clean (filterv #(not (false? %)) ls)]
          (case (count clean)
            0 false
            1 (first clean)
            (let [r (fresh-aux! ctx)]
              (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
                (emit-clause! ctx (into [(sat/negate r)] clean)))
              (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
                (doseq [l clean]
                  (emit-clause! ctx [r (sat/negate l)])))
              r))))))

  rolling_stones.sat.Imp
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-or-pos! ctx [(sat/NOT (:literal1 this)) (:literal2 this)])
      (do
        (post-formula (:literal1 this) ctx :pos)
        (post-formula (:literal2 this) ctx :neg))))
  (reify-formula [this ctx polarity]
    (let [la (reify-formula (:literal1 this) ctx (flip-polarity polarity))
          lb (reify-formula (:literal2 this) ctx polarity)]
      (cond
        (or (false? la) (true? lb)) true
        (true? la) lb
        (false? lb) (sat/negate la)
        :else
        (let [r (fresh-aux! ctx)]
          (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
            (emit-clause! ctx [(sat/negate r) (sat/negate la) lb]))
          (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
            (emit-clause! ctx [r la])
            (emit-clause! ctx [r (sat/negate lb)]))
          r))))

  rolling_stones.sat.Iff
  (post-formula [this ctx polarity]
    (post-xor-chain! ctx this polarity))
  (reify-formula [this ctx polarity]
    (let [la (reify-formula (:literal1 this) ctx :both)
          lb (reify-formula (:literal2 this) ctx :both)]
      (cond
        (true? la) lb
        (false? la) (if (boolean? lb) (not lb) (sat/negate lb))
        (true? lb) la
        (false? lb) (sat/negate la)
        :else
        (let [r (fresh-aux! ctx)]
          (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
            (emit-clause! ctx [(sat/negate r) (sat/negate la) lb])
            (emit-clause! ctx [(sat/negate r) la (sat/negate lb)]))
          (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
            (emit-clause! ctx [r la lb])
            (emit-clause! ctx [r (sat/negate la) (sat/negate lb)]))
          r))))

  rolling_stones.sat.Xor
  (post-formula [this ctx polarity]
    (post-xor-chain! ctx this polarity))
  (reify-formula [this ctx polarity]
    (let [la (reify-formula (:literal1 this) ctx :both)
          lb (reify-formula (:literal2 this) ctx :both)]
      (cond
        (false? la) lb
        (true? la) (if (boolean? lb) (not lb) (sat/negate lb))
        (false? lb) la
        (true? lb) (sat/negate la)
        :else
        (let [r (fresh-aux! ctx)]
          (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
            (emit-clause! ctx [(sat/negate r) (sat/negate la) (sat/negate lb)])
            (emit-clause! ctx [(sat/negate r) la lb]))
          (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
            (emit-clause! ctx [r (sat/negate la) lb])
            (emit-clause! ctx [r la (sat/negate lb)]))
          r))))

  rolling_stones.sat.Constraint
  (post-formula [this ctx polarity]
    (let [t (:type this)
          n (->num (:n this))
          lits (:literals this)]
      (cond
        (and (clojure.core/= t :at-least) (clojure.core/= polarity :pos))
        (let [rlits (reify-constraint-lits ctx lits :pos)
              trues (count (filter true? rlits))
              rem (filterv #(not (boolean? %)) rlits)
              k (-' n trues)]
          (cond
            (clojure.core/<= k 0) nil
            (clojure.core/> k (count rem)) (ctx-unsat! ctx)
            (not (distinct-vars? rem))
            (emit-pb-ge! ctx (normalize-ge (mapv (fn [l] [1 l]) rem) k
                                           sym-var-fn sym-neg?-fn sym-negate-fn))
            (clojure.core/= k 1) (emit-clause! ctx rem)
            (clojure.core/= k (count rem)) (doseq [l rem] (emit-clause! ctx [l]))
            :else (emit-card! ctx (sat/at-least (long k) rem))))

        (and (clojure.core/= t :at-least) (clojure.core/= polarity :neg))
        (post-formula (sat/at-most (dec' n) lits) ctx :pos)

        (and (clojure.core/= t :at-most) (clojure.core/= polarity :pos))
        (let [rlits (reify-constraint-lits ctx lits :neg)
              trues (count (filter true? rlits))
              rem (filterv #(not (boolean? %)) rlits)
              k (-' n trues)]
          (cond
            (neg? k) (ctx-unsat! ctx)
            (clojure.core/>= k (count rem)) nil
            (not (distinct-vars? rem))
            (emit-pb-ge! ctx (normalize-le (mapv (fn [l] [1 l]) rem) k
                                           sym-var-fn sym-neg?-fn sym-negate-fn))
            (zero? k) (doseq [l rem] (emit-clause! ctx [(sat/negate l)]))
            :else (emit-card! ctx (sat/at-most (long k) rem))))

        (and (clojure.core/= t :at-most) (clojure.core/= polarity :neg))
        (post-formula (sat/at-least (inc' n) lits) ctx :pos)

        (and (clojure.core/= t :exactly) (clojure.core/= polarity :pos))
        (let [rlits (reify-constraint-lits ctx lits :both)
              trues (count (filter true? rlits))
              rem (filterv #(not (boolean? %)) rlits)
              k (-' n trues)]
          (cond
            (or (neg? k) (clojure.core/> k (count rem))) (ctx-unsat! ctx)
            (not (distinct-vars? rem))
            (let [terms (mapv (fn [l] [1 l]) rem)]
              (emit-pb-ge! ctx (normalize-ge terms k sym-var-fn sym-neg?-fn sym-negate-fn))
              (emit-pb-ge! ctx (normalize-le terms k sym-var-fn sym-neg?-fn sym-negate-fn)))
            (zero? k) (doseq [l rem] (emit-clause! ctx [(sat/negate l)]))
            (clojure.core/= k (count rem)) (doseq [l rem] (emit-clause! ctx [l]))
            :else (emit-card! ctx (sat/exactly (long k) rem))))

        (and (clojure.core/= t :exactly) (clojure.core/= polarity :neg))
        (let [rlits (reify-constraint-lits ctx lits :both)
              terms (mapv (fn [l] [1 l]) rlits)]
          (post-eq-neg! ctx terms n)))))

  (reify-formula [this ctx polarity]
    (let [t (:type this)
          n (->num (:n this))
          lits (:literals this)]
      (case t
        :at-least
        (let [rlits (reify-constraint-lits ctx lits polarity)
              norm (normalize-ge (mapv (fn [l] [1 l]) rlits) n
                                 sym-var-fn sym-neg?-fn sym-negate-fn)]
          (reify-norm-pb-ge! ctx norm polarity))

        :at-most
        (let [rlits (reify-constraint-lits ctx lits (flip-polarity polarity))
              norm (normalize-le (mapv (fn [l] [1 l]) rlits) n
                                 sym-var-fn sym-neg?-fn sym-negate-fn)]
          (reify-norm-pb-ge! ctx norm polarity))

        :exactly
        (let [rlits (reify-constraint-lits ctx lits :both)
              terms (mapv (fn [l] [1 l]) rlits)]
          (reify-eq! ctx terms n polarity)))))

  PBConstraint
  (post-formula [this ctx polarity]
    (case (:op this)
      :>=
      (if (clojure.core/= polarity :pos)
        (let [rterms (reify-pb-terms ctx (:terms this) :>= :pos)]
          (emit-pb-ge! ctx (normalize-ge rterms (:rhs this) sym-var-fn sym-neg?-fn sym-negate-fn)))
        (let [rterms (reify-pb-terms ctx (:terms this) :>= :neg)]
          (emit-pb-ge! ctx (normalize-le rterms (dec' (->num (:rhs this)))
                                         sym-var-fn sym-neg?-fn sym-negate-fn))))
      :<=
      (if (clojure.core/= polarity :pos)
        (let [rterms (reify-pb-terms ctx (:terms this) :<= :pos)]
          (emit-pb-ge! ctx (normalize-le rterms (:rhs this) sym-var-fn sym-neg?-fn sym-negate-fn)))
        (let [rterms (reify-pb-terms ctx (:terms this) :<= :neg)]
          (emit-pb-ge! ctx (normalize-ge rterms (inc' (->num (:rhs this)))
                                         sym-var-fn sym-neg?-fn sym-negate-fn))))
      :=
      (let [rterms (reify-pb-terms ctx (:terms this) := :both)]
        (if (clojure.core/= polarity :pos)
          (do
            (emit-pb-ge! ctx (normalize-ge rterms (:rhs this) sym-var-fn sym-neg?-fn sym-negate-fn))
            (emit-pb-ge! ctx (normalize-le rterms (:rhs this) sym-var-fn sym-neg?-fn sym-negate-fn)))
          (post-eq-neg! ctx rterms (:rhs this))))))

  (reify-formula [this ctx polarity]
    (case (:op this)
      :>=
      (let [rterms (reify-pb-terms ctx (:terms this) :>= polarity)
            norm (normalize-ge rterms (:rhs this) sym-var-fn sym-neg?-fn sym-negate-fn)]
        (reify-norm-pb-ge! ctx norm polarity))
      :<=
      (let [rterms (reify-pb-terms ctx (:terms this) :<= polarity)
            norm (normalize-le rterms (:rhs this) sym-var-fn sym-neg?-fn sym-negate-fn)]
        (reify-norm-pb-ge! ctx norm polarity))
      :=
      (let [rterms (reify-pb-terms ctx (:terms this) := :both)]
        (reify-eq! ctx rterms (:rhs this) polarity)))))

;; ---------------------------------------------------------------------------
;; Low-level Sat4j IPBSolver execution (integer DIMACS IR)
;; ---------------------------------------------------------------------------

(defn- distinct-int-vars? [lits]
  (let [n (count lits)]
    (or (clojure.core/<= n 1)
        (loop [xs (seq lits) seen (transient #{})]
          (if xs
            (let [v (int-var-fn (int (checked-int-lit (first xs))))]
              (if (contains? seen v)
                false
                (recur (next xs) (conj! seen v))))
            true)))))

(defn- cards-need-pb? [cards]
  (boolean (some #(not (distinct-int-vars? (:literals %))) cards)))

(declare add-norm-pb-to-solver!)

(defn- add-pb-to-sat-solver!
  "Pure-CNF BDD encoding of a normalized positive-coeff PB inequality sum(c_i * l_i) >= rhs
   for plain ISolver instances (e.g. lazy cardinality cuts with repeated variables on Sat4j MiniSat)."
  [^ISolver solver {:keys [terms rhs]}]
  (let [n (count terms)
        suf (long-array (inc n))]
    (loop [i (dec n) acc (long 0)]
      (when (clojure.core/>= i 0)
        (let [s (+ acc (long (first (nth terms i))))]
          (aset suf i s)
          (recur (dec i) s))))
    (let [^java.util.HashMap memo (java.util.HashMap.)
          build (fn build [^long i ^long rem]
                  (cond
                    (clojure.core/<= rem 0) true
                    (clojure.core/> rem (aget suf i)) false
                    (clojure.core/== i (dec n)) (int (checked-int-lit (second (nth terms i))))
                    :else
                    (let [k [i rem]
                          cached (.get memo k)]
                      (if (some? cached)
                        cached
                        (let [[c l] (nth terms i)
                              li (int (checked-int-lit l))
                              hi (build (inc i) (- rem (long c)))
                              lo (build (inc i) rem)
                              res (cond
                                    (clojure.core/= hi lo) lo
                                    (and (true? hi) (false? lo)) li
                                    :else
                                    (let [v (.nextFreeVarId solver true)
                                          nv (- v)]
                                      (if (false? lo)
                                        (.addClause solver (vec-int [nv li]))
                                        (.addClause solver (vec-int [nv li (int lo)])))
                                      (when-not (true? hi)
                                        (.addClause solver (vec-int [nv (- li) (int hi)])))
                                      v))]
                          (.put memo k res)
                          res)))))
          root (build 0 (long rhs))]
      (cond
        (false? root) (throw (ContradictionException. "Contradiction on normalized PB cut"))
        (true? root) nil
        :else (.addClause solver (vec-int [(int root)]))))))

(defn- add-card-to-solver! [^ISolver solver constraint]
  (let [raw-lits (:literals constraint)
        cnt (count raw-lits)
        k-num (->num (:n constraint))
        t (:type constraint)]
    (if-not (distinct-int-vars? raw-lits)
      (let [op (case t :at-most :<= :at-least :>= :exactly :=)
            pbc (sat/->PBConstraint op (mapv (fn [l] [1 (int (checked-int-lit l))]) raw-lits) k-num)
            norm (normalize-pb-constraint pbc int-var-fn int-neg?-fn int-negate-fn)]
        (cond
          (clojure.core/= norm :tautology) nil
          (clojure.core/= norm :contradiction)
          (throw (ContradictionException. "Contradiction on normalized cardinality constraint"))
          :else
          (doseq [nr norm]
            (let [ts (:terms nr)
                  rhs (:rhs nr)]
              (cond
                (every? (fn [[c _]] (clojure.core/= c 1)) ts)
                (let [ls (mapv (fn [[_ l]] (int l)) ts)]
                  (cond
                    (clojure.core/= rhs 1) (.addClause solver (vec-int ls))
                    (clojure.core/= rhs (count ls)) (doseq [l ls] (.addClause solver (vec-int [l])))
                    :else (.addAtLeast solver (vec-int ls) (int rhs))))

                (instance? IPBSolver solver)
                (add-norm-pb-to-solver! ^IPBSolver solver nr)

                :else
                (add-pb-to-sat-solver! solver nr))))))
      (case t
        :at-most
        (cond
          (neg? k-num) (throw (ContradictionException. "Contradiction on at-most with negative bound"))
          (clojure.core/>= k-num cnt) nil
          :else (.addAtMost solver (vec-int raw-lits) (int k-num)))
        :at-least
        (cond
          (clojure.core/<= k-num 0) nil
          (clojure.core/> k-num cnt) (throw (ContradictionException. "Contradiction on at-least exceeding literal count"))
          :else (.addAtLeast solver (vec-int raw-lits) (int k-num)))
        :exactly
        (cond
          (or (neg? k-num) (clojure.core/> k-num cnt))
          (throw (ContradictionException. "Contradiction on exactly with out-of-range bound"))
          :else (.addExactly solver (vec-int raw-lits) (int k-num)))))))

(defn- reduce-pb-gcd [terms rhs]
  (let [g (gcd-terms terms)]
    (if (clojure.core/> g 1)
      [(mapv (fn [[c l]] [(quot (->num c) g) l]) terms)
       (ceil-div (->num rhs) g)]
      [terms (->num rhs)])))

(defn- check-sat4j-pb-bounds!
  "Guard Sat4j 2.3.6 against its signed 32-bit cardinality degree and 64-bit PB overflow bugs:
   after GCD reduction, reject PB constraints whose RHS exceeds Integer/MAX_VALUE (2^31 - 1,
   where residual cardinality simplification calls intValue() and wraps) or whose weight sum
   exceeds Long/MAX_VALUE (2^63 - 1, where long PB propagation wraps)."
  [terms rhs]
  (when (seq terms)
    (let [wsum (reduce +' 0 (map (comp ->num first) terms))
          r (->num rhs)]
      (when (or (clojure.core/> wsum Long/MAX_VALUE)
                (clojure.core/> r Integer/MAX_VALUE))
        (throw (ex-info (str "Sat4j 2.3.6 overflows large PB bounds (reduced RHS > Integer/MAX_VALUE "
                             "or weight sum > Long/MAX_VALUE); use :solver :neon for exact "
                             "arbitrary-precision PB arithmetic")
                        {:rhs r :weight-sum wsum :solver :sat4j}))))))

(defn- add-norm-pb-to-solver! [^IPBSolver solver norm]
  (let [terms (:terms norm)
        rhs (:rhs norm)]
    (if (instance? NeonSolver solver)
      (let [lits (vec-int (map second terms))
            coeffs (vec-bigint (map first terms))
            ^BigInteger brhs (->bigint rhs)]
        (.addAtLeast solver lits coeffs brhs))
      (let [[rterms rrhs] (reduce-pb-gcd terms rhs)
            wsum (reduce +' 0 (map (comp ->num first) rterms))]
        (cond
          (clojure.core/<= rrhs 0) nil
          (clojure.core/> rrhs wsum) (throw (ContradictionException. "Contradiction on reduced PB constraint"))
          :else
          (do
            (check-sat4j-pb-bounds! rterms rrhs)
            (let [lits (vec-int (map second rterms))
                  coeffs (vec-bigint (map first rterms))
                  ^BigInteger brhs (->bigint rrhs)]
              (.addAtLeast solver lits coeffs brhs))))))))

(defn- configure-strategy! [^ISolver solver strategy]
  (when-let [^IPhaseSelectionStrategy strat (resolve-phase-strategy strategy)]
    (if (instance? ICDCL solver)
      (.setPhaseSelectionStrategy (.getOrder ^ICDCL solver) strat)
      (throw (ex-info "Cannot set :strategy on a solver that does not implement org.sat4j.minisat.core.ICDCL"
                      {:strategy strategy :solver-class (class solver)})))))

(defn- add-clauses-fast! [^NeonSolver solver clauses]
  (let [buf-vol (volatile! (int-array 64))]
    (doseq [cl clauses]
      (if (vector? cl)
        (let [^IPersistentVector v cl
              n (.count v)
              ^ints buf (let [^ints b @buf-vol]
                          (if (clojure.core/> n (alength b))
                            (vreset! buf-vol (int-array (max n (* 2 (alength b)))))
                            b))]
          (loop [i 0]
            (when (clojure.core/< i n)
              (aset buf i (int (checked-int-lit (.nth v i))))
              (recur (unchecked-inc i))))
          (.addClauseArray solver buf n))
        (.addClause solver (vec-int cl))))))

(defn- add-card-fast! [^NeonSolver solver constraint]
  (let [lits (:literals constraint)
        n (count lits)
        k-num (->num (:n constraint))
        t (:type constraint)]
    (cond
      (and (clojure.core/= t :at-most) (neg? k-num))
      (throw (ContradictionException. "Contradiction on at-most with negative bound"))
      (and (clojure.core/= t :at-most) (clojure.core/>= k-num n))
      nil
      (and (clojure.core/= t :at-least) (clojure.core/<= k-num 0))
      nil
      (and (clojure.core/= t :at-least) (clojure.core/> k-num n))
      (throw (ContradictionException. "Contradiction on at-least exceeding literal count"))
      (and (clojure.core/= t :exactly) (or (neg? k-num) (clojure.core/> k-num n)))
      (throw (ContradictionException. "Contradiction on exactly with out-of-range bound"))
      :else
      (let [^ints arr (int-array n)
            k (int k-num)]
        (if (vector? lits)
          (let [^IPersistentVector v lits]
            (loop [i 0]
              (when (clojure.core/< i n)
                (aset arr i (int (checked-int-lit (.nth v i))))
                (recur (unchecked-inc i)))))
          (loop [xs (seq lits) i 0]
            (when xs
              (aset arr i (int (checked-int-lit (first xs))))
              (recur (next xs) (unchecked-inc i)))))
        (case t
          :at-most (.addAtMostArray solver arr n k)
          :at-least (.addAtLeastArray solver arr n k)
          :exactly (.addExactlyArray solver arr n k))))))

(defn- add-3xor-to-solver! [^ISolver solver a b c even?]
  (let [a (int a) b (int b) c (int c)
        na (- a) nb (- b) nc (- c)]
    (if even?
      (do
        (.addClause solver (vec-int [na nb nc]))
        (.addClause solver (vec-int [na b c]))
        (.addClause solver (vec-int [a nb c]))
        (.addClause solver (vec-int [a b nc])))
      (do
        (.addClause solver (vec-int [a b c]))
        (.addClause solver (vec-int [na nb c]))
        (.addClause solver (vec-int [na b nc]))
        (.addClause solver (vec-int [a nb nc]))))))

(defn- add-xor-to-solver!
  "Lower a parity constraint [even? int-lits] into Tseitin 3-XOR clauses for non-Neon solvers."
  [^ISolver solver even? lits]
  (let [n (count lits)]
    (case n
      0 (when-not even? (throw (ContradictionException. "Empty odd parity")))
      1 (let [a (int (nth lits 0))]
          (.addClause solver (vec-int [(if even? (- a) a)])))
      2 (let [a (int (nth lits 0))
              b (int (nth lits 1))]
          (if even?
            (do (.addClause solver (vec-int [(- a) b]))
                (.addClause solver (vec-int [a (- b)])))
            (do (.addClause solver (vec-int [a b]))
                (.addClause solver (vec-int [(- a) (- b)])))))
      (loop [i 1
             cur (int (nth lits 0))]
        (if (clojure.core/< i (clojure.core/- n 2))
          (let [aux (.nextFreeVarId solver true)]
            ;; aux <=> cur ^ lits[i]  <=>  cur ^ lits[i] ^ aux == 0 (even)
            (add-3xor-to-solver! solver cur (int (nth lits i)) aux true)
            (recur (inc i) aux))
          (add-3xor-to-solver! solver cur (int (nth lits i)) (int (nth lits (inc i))) even?))))))

(defn- build-solver
  "Create and populate a solver from integer-level IR:
   {:num-vars n, :clauses [...], :clause-store IntClauseStore, :cards [...], :pbs [...], :xors [...]}.
   Returns ISolver (IPBSolver when PB is needed) or nil on ContradictionException."
  [{:keys [num-vars clauses clause-store cards pbs xors gates model-vars reserve-vars
           solver solver-fn strategy threads needs-pb?]}]
  (let [backend (validate-solver-choice! {:solver solver :solver-fn solver-fn})
        n-threads (resolve-threads threads)
        ^ISolver s (cond
                     solver-fn (solver-fn)
                     (clojure.core/= backend :neon) (NeonSolver.)
                     needs-pb? (SolverFactory/newDefault)
                     :else (org.sat4j.minisat.SolverFactory/newDefault))
        nvars (max 1 (int (or num-vars 1)))
        n-clauses (+ (if clause-store (.clauseCount ^IntClauseStore clause-store) 0)
                     (count clauses))]
    (when (and (nil? solver-fn) (instance? NeonSolver s) (clojure.core/> n-threads 1))
      (.setThreads ^NeonSolver s (int n-threads)))
    (configure-strategy! s strategy)
    (.newVar s nvars)
    (.setExpectedNumberOfClauses s (+ n-clauses (count cards) (count pbs) (count xors)))
    (try
      (if (instance? NeonSolver s)
        (let [^NeonSolver ns s]
          (when clause-store
            (.addClauseStore ns ^IntClauseStore clause-store))
          (when (seq clauses)
            (add-clauses-fast! ns clauses))
          (doseq [c cards]
            (add-card-fast! ns c))
          (when (seq pbs)
            (doseq [pb pbs]
              (add-norm-pb-to-solver! ns pb)))
          (when (seq xors)
            (let [buf-vol (volatile! (int-array 32))]
              (doseq [[even? lits] xors]
                (let [n (count lits)
                      ^ints buf (let [^ints b @buf-vol]
                                  (if (clojure.core/> n (alength b))
                                    (vreset! buf-vol (int-array (max n (* 2 (alength b)))))
                                    b))]
                  (dotimes [i n]
                    (aset buf i (int (nth lits i))))
                  (.addParityArray ns buf n (boolean even?))))))
          (when gates
            (let [^ints ga gates]
              (.addGateArray ns ga (quot (alength ga) 5))))
          ;; Reserve all user/objective/projection variable IDs before any guard allocation
          ;; so sparse nextFreeVarId hole-scanning at Integer/MAX_VALUE can never steal them!
          (when (seq model-vars)
            (doseq [v model-vars]
              (.registerLiteral ns (int v))))
          (when (seq reserve-vars)
            (doseq [v reserve-vars]
              (.registerLiteral ns (int v)))))
        (do
          (when clause-store
            (.loadIntoSolver ^IntClauseStore clause-store s))
          (doseq [cl clauses]
            (.addClause s (vec-int cl)))
          (doseq [c cards]
            (add-card-to-solver! s c))
          (when (seq pbs)
            (let [^IPBSolver pb-solver s]
              (doseq [pb pbs]
                (add-norm-pb-to-solver! pb-solver pb))))
          (when (seq xors)
            (doseq [[even? lits] xors]
              (add-xor-to-solver! s even? lits)))))
      s
      (catch ContradictionException _
        (.reset s)
        nil))))

(defn- normalize-objective
  "Normalize an optimization objective spec into:
   {:sense :min|:max, :terms [[coeff int-lit] ...], :const n, :negate-result? bool}.
   Input objective-spec is {:sense :min|:max :terms [[coeff int-lit] ...] :offset n}."
  [{:keys [sense terms offset]}]
  (let [off (->num (or offset 0))
        [adj-terms adj-off neg-res?]
        (if (clojure.core/= sense :max)
          [(mapv (fn [[c l]] [(-' (->num c)) l]) terms)
           (-' off)
           true]
          [(mapv (fn [[c l]] [(->num c) l]) terms)
           off
           false])
        {:keys [terms const]}
        (normalize-linear-expr adj-terms adj-off int-var-fn int-neg?-fn int-negate-fn)]
    {:sense sense
     :terms terms
     :const const
     :negate-result? neg-res?}))

(defn- compute-user-objective [{:keys [const negate-result?]} solver-obj]
  (let [v (+' const (->num solver-obj))]
    (->num (if negate-result? (-' v) v))))

(defn- add-lazy-cuts!
  "Add lazy cut clauses and/or cardinality constraints incrementally to an active solver.
   Returns true on success, or false if a ContradictionException is thrown."
  [^ISolver solver {:keys [clauses cards]}]
  (try
    (doseq [cl clauses]
      (.addClause solver (vec-int cl)))
    (doseq [c cards]
      (add-card-to-solver! solver c))
    true
    (catch ContradictionException _ false)))

(defn- non-empty-cuts? [cuts]
  (and (some? cuts)
       (or (seq (:clauses cuts))
           (seq (:cards cuts)))))

(defn- run-pb-optimization
  [^IPBSolver solver norm-obj budget timeout-atom allow-suboptimal? lazy-cuts-fn]
  (let [terms (:terms norm-obj)]
    (init-solver-timeout! solver budget)
    (if (empty? terms)
      ;; Constant objective — any feasible model is optimal
      (loop [cut-rounds 0]
        (if-not (apply-remaining-timeout! solver budget timeout-atom)
          nil
          (let [m (try (.findModel solver)
                       (catch TimeoutException _
                         (set-timeout-atom! timeout-atom)
                         ::timeout))]
            (cond
              (clojure.core/= m ::timeout) nil
              (nil? m) nil
              :else
              (let [mv (vec m)
                    cuts (when lazy-cuts-fn (lazy-cuts-fn mv))]
                (if (non-empty-cuts? cuts)
                  (when (add-lazy-cuts! solver cuts)
                    (recur (inc cut-rounds)))
                  {:model mv
                   :objective (compute-user-objective norm-obj 0)
                   :optimal? true
                   :lazy-cut-rounds cut-rounds}))))))
      ;; Non-trivial objective via PseudoOptDecorator
      (let [g (gcd-terms terms)
            rterms (if (clojure.core/> g 1)
                     (mapv (fn [[c l]] [(quot (->num c) g) l]) terms)
                     terms)
            rwsum (reduce +' 0 (map (comp ->num first) rterms))
            _ (check-sat4j-pb-bounds! rterms rwsum)
            obj-fn (ObjectiveFunction. (vec-int (map second rterms))
                                       (vec-bigint (map first rterms)))
            _ (.setObjectiveFunction solver obj-fn)
            opt (PseudoOptDecorator. solver)]
        (loop [best-model nil
               best-obj nil
               cut-rounds 0]
          (let [res (if-not (apply-remaining-timeout! solver budget timeout-atom)
                      [:timeout]
                      (try
                        (if (.admitABetterSolution opt)
                          [:better (vec (.model opt)) (*' g (->num (.getObjectiveValue opt)))]
                          [:done])
                        (catch ContradictionException _ [:done])
                        (catch TimeoutException _ [:timeout])))]
              (case (first res)
                :better
                (let [[_ m obj] res
                      cuts (when lazy-cuts-fn (lazy-cuts-fn m))]
                  (if (non-empty-cuts? cuts)
                    (if (add-lazy-cuts! solver cuts)
                      (recur best-model best-obj (inc cut-rounds))
                      (when best-model
                        {:model best-model
                         :objective (compute-user-objective norm-obj best-obj)
                         :optimal? true
                         :lazy-cut-rounds (inc cut-rounds)}))
                    (do
                      (when (and (some? best-obj) (clojure.core/>= obj best-obj))
                        (throw (ex-info (str "Sat4j PseudoOptDecorator failed to make strict objective progress "
                                             "(previous=" best-obj ", returned=" obj "); "
                                             "use :solver :neon or :opt-strategy :binary")
                                        {:previous-objective best-obj
                                         :returned-objective obj
                                         :solver :sat4j})))
                      (let [discarded? (try
                                         (.discardCurrentSolution opt)
                                         true
                                         (catch ContradictionException _ false))]
                        (if discarded?
                          (recur m obj cut-rounds)
                          {:model m
                           :objective (compute-user-objective norm-obj obj)
                           :optimal? true
                           :lazy-cut-rounds cut-rounds})))))

                :done
                (when best-model
                  {:model best-model
                   :objective (compute-user-objective norm-obj best-obj)
                   :optimal? true
                   :lazy-cut-rounds cut-rounds})

                :timeout
                (do
                  (when timeout-atom (reset! timeout-atom true))
                  (when (and allow-suboptimal? best-model)
                    {:model best-model
                     :objective (compute-user-objective norm-obj best-obj)
                     :optimal? false
                     :lazy-cut-rounds cut-rounds})))))))))

(defn- trim-model [raw-model ^long num-vars]
  (if (clojure.core/<= (count raw-model) num-vars)
    raw-model
    (filterv (fn [l]
               (let [li (int l)]
                 (clojure.core/<= (if (neg? li) (- li) li) num-vars)))
             raw-model)))

(defn- complete-int-model [raw-model model-vars]
  (if model-vars
    (let [true-vars (into #{} (filter pos?) raw-model)]
      (mapv (fn [v]
              (let [vi (int v)]
                (if (contains? true-vars vi) vi (- vi))))
            model-vars))
    raw-model))

(defn- eval-norm-obj
  "Evaluate normalized minimization objective sum(c_i * lit_i) on raw-model."
  [{:keys [terms]} raw-model]
  (let [true-vars (into #{} (filter pos?) raw-model)]
    (reduce (fn [acc [c l]]
              (let [li (int l)
                    sat? (if (pos? li)
                           (contains? true-vars li)
                           (not (contains? true-vars (- li))))]
                (if sat? (+' acc c) acc)))
            0
            terms)))

(defn- find-valid-model-with-assumps!
  "Find a model satisfying `solver` under optional `assumps` (seq of int lits) and `lazy-cuts-fn`.
   Returns model vector, nil (UNSAT), or :timeout."
  [^ISolver solver assumps lazy-cuts-fn budget timeout-atom cut-rounds-vol]
  (let [^IVecInt a-vec (when (seq assumps) (vec-int assumps))]
    (loop []
      (init-solver-timeout! solver budget)
      (if-not (apply-remaining-timeout! solver budget timeout-atom)
        :timeout
        (let [res (try
                    (if (if a-vec (.isSatisfiable solver a-vec) (.isSatisfiable solver))
                      [:sat (vec (.model solver))]
                      [:unsat])
                    (catch TimeoutException _
                      (set-timeout-atom! timeout-atom)
                      [:timeout])
                    ;; Sat4j 2.3.6 can leave an unexpired conflict timer installed
                    ;; even on success. Retire it before any retry or mode change.
                    (finally (.expireTimeout solver)))]
          (case (first res)
            :timeout :timeout
            :unsat nil
            :sat
            (let [mv (second res)
                  cuts (when lazy-cuts-fn (lazy-cuts-fn mv))]
              (if (non-empty-cuts? cuts)
                (if (add-lazy-cuts! solver cuts)
                  (do (vswap! cut-rounds-vol inc) (recur))
                  nil)
                mv))))))))

(defn- emit-int-ult-const!
  "Add pure-CNF clauses to `solver` defining a fresh/existing int literal (or boolean constant)
   <=> (bit-lits < bound) for unsigned LSB-first `bit-lits` and integer `bound`."
  [^ISolver solver bit-lits bound]
  (let [nbits (count bit-lits)]
    (cond
      (clojure.core/<= bound 0) false
      (clojure.core/>= bound (pow2 nbits)) true
      :else
      (let [^BigInteger bi (->bigint bound)]
        (loop [i 0
               borrow nil] ;; nil means false
          (if (clojure.core/< i nbits)
            (let [b (int (nth bit-lits i))
                  nb (- b)
                  t? (.testBit bi i)
                  next-b (cond
                           (and t? (nil? borrow)) nb
                           (and (not t?) (nil? borrow)) nil
                           t?
                           ;; r <=> (nb OR borrow)
                           (let [r (.nextFreeVarId solver true)
                                 nr (- r)]
                             (.addClause solver (vec-int [nr nb (int borrow)]))
                             (.addClause solver (vec-int [r b]))
                             (.addClause solver (vec-int [r (- (int borrow))]))
                             r)
                           :else
                           ;; r <=> (nb AND borrow)
                           (let [r (.nextFreeVarId solver true)
                                 nr (- r)]
                             (.addClause solver (vec-int [nr nb]))
                             (.addClause solver (vec-int [nr (int borrow)]))
                             (.addClause solver (vec-int [r b (- (int borrow))]))
                             r))]
              (recur (inc i) next-b))
            borrow))))))

;; ---------------------------------------------------------------------------
;; Reusable feasibility searches. Only permanent definitions and valid graph
;; cuts go into the solver. All other restrictions are assumption literals.
;; ---------------------------------------------------------------------------

(defn ^:no-doc open-search [ir opts]
  (when-not (:unsat? ir)
    (when-let [solver (build-solver (assoc ir
                                         :solver (:solver opts)
                                         :solver-fn (:solver-fn opts)
                                         :strategy (:strategy opts)
                                         :threads (:threads opts)
                                         :needs-pb? (boolean (seq (:pbs ir)))))]
      {:solver solver :definitions (volatile! {})})))

(defn ^:no-doc close-search! [{:keys [^ISolver solver]}]
  (when solver
    (try (.expireTimeout solver)
         (finally (.reset solver)))))

(defn- cached-literal! [{:keys [solver definitions]} k define]
  (if-some [lit (get @definitions k)]
    lit
    (let [lit (define solver)]
      (vswap! definitions assoc k lit)
      lit)))

(defn ^:no-doc unsigned-lt!
  "A reusable literal for unsigned LSB-first bits < bound."
  [search bits bound]
  (cached-literal! search [:lt bits bound] #(emit-int-ult-const! % bits bound)))

(defn ^:no-doc conjunction!
  "Define a single literal for a conjunction when its negation is needed."
  [search lits]
  (if (clojure.core/= 1 (count lits))
    (first lits)
    (cached-literal! search [:and lits]
      (fn [^ISolver solver]
        (let [v (.nextFreeVarId solver true)]
          (doseq [l lits] (.addClause solver (vec-int [(- v) l])))
          (.addClause solver (vec-int (into [v] (map -) lits)))
          v)))))

(defn ^:no-doc query-budget [opts]
  (volatile! (make-budget (resolve-timeout-spec opts))))

(defn ^:no-doc query-expired? [budget timeout-atom]
  (when (budget-exhausted? @budget)
    (set-timeout-atom! timeout-atom)
    true))

(defn- counter-deltas [before after]
  (reduce-kv (fn [m k v]
               (if (and (number? v) (number? (get before k)))
                 (assoc m k (max 0 (- v (get before k))))
                 m))
             {} after))

(defn ^:no-doc search!
  "Run one assumption probe. A query can share its budget across probes on
   different solvers. Each probe includes all retries after lazy graph cuts."
  [{:keys [^ISolver solver]} lits lazy-cuts-fn budget timeout-atom]
  (let [before (stats-map solver)
        local (when-let [b @budget]
                (assoc b :start-conflicts (get before :conflicts 0)))
        rounds (volatile! 0)
        model (find-valid-model-with-assumps! solver lits lazy-cuts-fn local timeout-atom rounds)
        delta (counter-deltas before (stats-map solver))
        stats (cond-> delta (pos? @rounds) (assoc :lazy-cut-rounds @rounds))]
    (vswap! budget advance-conflict-budget (get delta :conflicts 0))
    (cond
      (clojure.core/= :timeout model) {:status :timeout :stats stats}
      (some? model) {:status :sat :model model :stats stats}
      :else {:status :unsat :stats stats})))

(defn- run-sat-var-optimization
  "Pure-SAT binary-search optimization over a single :order or :binary FD variable
   (0 PB constraints, runs directly in MiniSat)."
  [^ISolver solver sat-opt num-vars budget timeout-atom allow-suboptimal? lazy-cuts-fn]
  (let [cut-rounds (volatile! 0)
        {:keys [kind sense]} sat-opt
        min? (clojure.core/= sense :min)
        init-m (find-valid-model-with-assumps! solver nil lazy-cuts-fn budget timeout-atom cut-rounds)]
    (cond
      (or (nil? init-m) (clojure.core/= init-m :timeout)) nil
      (clojure.core/= kind :order)
      (let [{:keys [vals le-lits]} sat-opt
            k (count vals)
            decode-idx (fn [m]
                         (let [tv (into #{} (filter pos?) m)]
                           (loop [i 0]
                             (if (clojure.core/< i (dec k))
                               (let [l (int (nth le-lits i))
                                     sat? (if (pos? l) (contains? tv l) (not (contains? tv (- l))))]
                                 (if sat? i (recur (inc i))))
                               (dec k)))))
            init-idx (decode-idx init-m)]
        (if min?
          (loop [lo (long 0)
                 hi (long init-idx)
                 best-m init-m]
            (if (clojure.core/>= lo hi)
              {:model (trim-model best-m num-vars)
               :objective (nth vals hi)
               :optimal? true
               :lazy-cut-rounds @cut-rounds}
              (let [mid (long (clojure.core/+ lo (quot (clojure.core/- hi lo) 2)))
                    probe-lit (int (nth le-lits mid))
                    res (find-valid-model-with-assumps! solver [probe-lit] lazy-cuts-fn budget timeout-atom cut-rounds)]
                (cond
                  (clojure.core/= res :timeout)
                  (when allow-suboptimal?
                    {:model (trim-model best-m num-vars)
                     :objective (nth vals hi)
                     :optimal? false
                     :lazy-cut-rounds @cut-rounds})

                  (nil? res)
                  (let [next-lo (inc mid)
                        ok? (try (.addClause solver (vec-int [(- probe-lit)])) true
                                 (catch ContradictionException _ false))]
                    (assert (clojure.core/> next-lo lo) "Binary search failed to make progress")
                    (if ok?
                      (recur next-lo hi best-m)
                      {:model (trim-model best-m num-vars)
                       :objective (nth vals hi)
                       :optimal? true
                       :lazy-cut-rounds @cut-rounds}))

                  :else
                  (let [actual (long (decode-idx res))
                        next-hi (long (min mid actual))
                        ok? (try (.addClause solver (vec-int [probe-lit])) true
                                 (catch ContradictionException _ false))]
                    (assert (clojure.core/< next-hi hi) "Binary search failed to make progress")
                    (if ok?
                      (recur lo next-hi res)
                      {:model (trim-model res num-vars)
                       :objective (nth vals actual)
                       :optimal? true
                       :lazy-cut-rounds @cut-rounds}))))))
          ;; :max on :order var: probe (v >= vals[mid]) <=> !(v <= vals[mid - 1])
          (loop [lo (long init-idx)
                 hi (long (dec k))
                 best-m init-m]
            (if (clojure.core/>= lo hi)
              {:model (trim-model best-m num-vars)
               :objective (nth vals lo)
               :optimal? true
               :lazy-cut-rounds @cut-rounds}
              (let [mid (long (clojure.core/+ lo (quot (clojure.core/+ (clojure.core/- hi lo) 1) 2)))
                    probe-lit (- (int (nth le-lits (dec mid))))
                    res (find-valid-model-with-assumps! solver [probe-lit] lazy-cuts-fn budget timeout-atom cut-rounds)]
                (cond
                  (clojure.core/= res :timeout)
                  (when allow-suboptimal?
                    {:model (trim-model best-m num-vars)
                     :objective (nth vals lo)
                     :optimal? false
                     :lazy-cut-rounds @cut-rounds})

                  (nil? res)
                  (let [next-hi (dec mid)
                        ok? (try (.addClause solver (vec-int [(- probe-lit)])) true
                                 (catch ContradictionException _ false))]
                    (assert (clojure.core/< next-hi hi) "Binary search failed to make progress")
                    (if ok?
                      (recur lo next-hi best-m)
                      {:model (trim-model best-m num-vars)
                       :objective (nth vals lo)
                       :optimal? true
                       :lazy-cut-rounds @cut-rounds}))

                  :else
                  (let [actual (long (decode-idx res))
                        next-lo (long (max mid actual))
                        ok? (try (.addClause solver (vec-int [probe-lit])) true
                                 (catch ContradictionException _ false))]
                    (assert (clojure.core/> next-lo lo) "Binary search failed to make progress")
                    (if ok?
                      (recur next-lo hi res)
                      {:model (trim-model res num-vars)
                       :objective (nth vals actual)
                       :optimal? true
                       :lazy-cut-rounds @cut-rounds}))))))))

      ;; :binary single var
      :else
      (let [{:keys [lo hi bit-lits]} sat-opt
            lo (->num lo)
            hi (->num hi)
            nbits (count bit-lits)
            decode-val (fn [m]
                         (let [tv (into #{} (filter pos?) m)]
                           (reduce (fn [acc j]
                                     (let [bl (int (nth bit-lits j))
                                           sat? (if (pos? bl)
                                                  (contains? tv bl)
                                                  (not (contains? tv (- bl))))]
                                       (if sat? (+' acc (pow2 j)) acc)))
                                   lo
                                   (range nbits))))
            init-val (decode-val init-m)]
        (if min?
          (loop [cur-lo lo
                 cur-hi init-val
                 best-m init-m]
            (if (clojure.core/>= cur-lo cur-hi)
              {:model (trim-model best-m num-vars)
               :objective (->num cur-hi)
               :optimal? true
               :lazy-cut-rounds @cut-rounds}
              (let [;; Floor midpoint: cur-lo <= mid < cur-hi even for negative bounds
                    mid (+' cur-lo (quot (-' cur-hi cur-lo) 2))
                    ;; v <= mid  <=>  u_v < (mid - lo + 1)
                    bound (inc' (-' mid lo))
                    probe-lit (try (emit-int-ult-const! solver bit-lits bound)
                                   (catch ContradictionException _ ::contra))]
                (cond
                  (clojure.core/= probe-lit ::contra)
                  {:model (trim-model best-m num-vars)
                   :objective (->num cur-hi)
                   :optimal? true
                   :lazy-cut-rounds @cut-rounds}

                  (false? probe-lit)
                  (let [next-lo (inc' mid)]
                    (assert (clojure.core/> next-lo cur-lo) "Binary search failed to make progress")
                    (recur next-lo cur-hi best-m))

                  :else
                  (let [assumps (when-not (true? probe-lit) [(int probe-lit)])
                        res (find-valid-model-with-assumps! solver assumps lazy-cuts-fn budget timeout-atom cut-rounds)]
                    (cond
                      (clojure.core/= res :timeout)
                      (when allow-suboptimal?
                        {:model (trim-model best-m num-vars)
                         :objective (->num cur-hi)
                         :optimal? false
                         :lazy-cut-rounds @cut-rounds})

                      (nil? res)
                      (let [next-lo (inc' mid)
                            ok? (if (true? probe-lit)
                                  false
                                  (try (.addClause solver (vec-int [(- (int probe-lit))])) true
                                       (catch ContradictionException _ false)))]
                        (assert (clojure.core/> next-lo cur-lo) "Binary search failed to make progress")
                        (if ok?
                          (recur next-lo cur-hi best-m)
                          {:model (trim-model best-m num-vars)
                           :objective (->num cur-hi)
                           :optimal? true
                           :lazy-cut-rounds @cut-rounds}))

                      :else
                      (let [actual (decode-val res)
                            next-hi (min mid actual)
                            ok? (if (true? probe-lit)
                                  true
                                  (try (.addClause solver (vec-int [(int probe-lit)])) true
                                       (catch ContradictionException _ false)))]
                        (assert (clojure.core/< next-hi cur-hi) "Binary search failed to make progress")
                        (if ok?
                          (recur cur-lo next-hi res)
                          {:model (trim-model res num-vars)
                           :objective (->num actual)
                           :optimal? true
                           :lazy-cut-rounds @cut-rounds}))))))))
          ;; :max on :binary var: v >= mid <=> !(u_v < (mid - lo))
          (loop [cur-lo init-val
                 cur-hi hi
                 best-m init-m]
            (if (clojure.core/>= cur-lo cur-hi)
              {:model (trim-model best-m num-vars)
               :objective (->num cur-lo)
               :optimal? true
               :lazy-cut-rounds @cut-rounds}
              (let [;; Ceiling midpoint: cur-lo < mid <= cur-hi even for negative bounds
                    mid (+' cur-lo (quot (inc' (-' cur-hi cur-lo)) 2))
                    bound (-' mid lo)
                    lt-lit (try (emit-int-ult-const! solver bit-lits bound)
                                (catch ContradictionException _ ::contra))]
                (cond
                  (clojure.core/= lt-lit ::contra)
                  {:model (trim-model best-m num-vars)
                   :objective (->num cur-lo)
                   :optimal? true
                   :lazy-cut-rounds @cut-rounds}

                  (true? lt-lit)
                  (let [next-hi (dec' mid)]
                    (assert (clojure.core/< next-hi cur-hi) "Binary search failed to make progress")
                    (recur cur-lo next-hi best-m))

                  :else
                  (let [probe-lit (if (false? lt-lit) true (- (int lt-lit)))
                        assumps (when-not (true? probe-lit) [(int probe-lit)])
                        res (find-valid-model-with-assumps! solver assumps lazy-cuts-fn budget timeout-atom cut-rounds)]
                    (cond
                      (clojure.core/= res :timeout)
                      (when allow-suboptimal?
                        {:model (trim-model best-m num-vars)
                         :objective (->num cur-lo)
                         :optimal? false
                         :lazy-cut-rounds @cut-rounds})

                      (nil? res)
                      (let [next-hi (dec' mid)
                            ok? (if (false? lt-lit)
                                  false
                                  (try (.addClause solver (vec-int [(int lt-lit)])) true
                                       (catch ContradictionException _ false)))]
                        (assert (clojure.core/< next-hi cur-hi) "Binary search failed to make progress")
                        (if ok?
                          (recur cur-lo next-hi best-m)
                          {:model (trim-model best-m num-vars)
                           :objective (->num cur-lo)
                           :optimal? true
                           :lazy-cut-rounds @cut-rounds}))

                      :else
                      (let [actual (decode-val res)
                            next-lo (max mid actual)
                            ok? (if (true? probe-lit)
                                  true
                                  (try (.addClause solver (vec-int [(int probe-lit)])) true
                                       (catch ContradictionException _ false)))]
                        (assert (clojure.core/> next-lo cur-lo) "Binary search failed to make progress")
                        (if ok?
                          (recur next-lo cur-hi res)
                          {:model (trim-model res num-vars)
                           :objective (->num actual)
                           :optimal? true
                           :lazy-cut-rounds @cut-rounds})))))))))))))

(defn- run-pb-binary-optimization
  "Assumption-guarded binary-search optimization over a normalized PB minimization objective.
   Factors out the GCD of objective coefficients so scaled objectives probe only achievable values."
  [^IPBSolver solver norm-obj num-vars budget timeout-atom allow-suboptimal? lazy-cuts-fn]
  (let [cut-rounds (volatile! 0)
        raw-terms (:terms norm-obj)
        _ (when (instance? NeonSolver solver)
            (doseq [[_ l] raw-terms]
              (.registerLiteral ^NeonSolver solver (int (int-var-fn l)))))
        g (let [gv (gcd-terms raw-terms)] (if (clojure.core/> gv 1) gv 1))
        terms (if (clojure.core/> g 1)
                (mapv (fn [[c l]] [(quot (->num c) g) l]) raw-terms)
                raw-terms)
        scaled-norm (if (clojure.core/> g 1) (assoc norm-obj :terms terms) norm-obj)
        sum-c (reduce +' 0 (map first terms))
        neg-terms (mapv (fn [[c l]] [c (- (int l))]) terms)
        to-user-obj (fn [scaled-val] (compute-user-objective norm-obj (*' g scaled-val)))
        init-m (find-valid-model-with-assumps! solver nil lazy-cuts-fn budget timeout-atom cut-rounds)]
    (cond
      (or (nil? init-m) (clojure.core/= init-m :timeout)) nil
      :else
      (let [init-obj (eval-norm-obj scaled-norm init-m)]
        (loop [lo (num 0)
               hi (num init-obj)
               best-m init-m]
          (if (clojure.core/>= lo hi)
            {:model (trim-model best-m num-vars)
             :objective (to-user-obj hi)
             :optimal? true
             :lazy-cut-rounds @cut-rounds}
            (let [mid (+' lo (quot (-' hi lo) 2))
                  rhs (-' sum-c mid)
                  g-var (.nextFreeVarId solver true)
                  ;; g-var => (sum(c_i * l_i) <= mid)  <=>  sum(c_i * !l_i) + rhs * !g-var >= rhs
                  added? (try
                           (add-norm-pb-to-solver! solver {:terms (conj neg-terms [rhs (- g-var)]) :rhs rhs})
                           true
                           (catch ContradictionException _ false))]
              (if (not added?)
                {:model (trim-model best-m num-vars)
                 :objective (to-user-obj hi)
                 :optimal? true
                 :lazy-cut-rounds @cut-rounds}
                (let [res (find-valid-model-with-assumps! solver [g-var] lazy-cuts-fn budget timeout-atom cut-rounds)]
                  (cond
                    (clojure.core/= res :timeout)
                    (when allow-suboptimal?
                      {:model (trim-model best-m num-vars)
                       :objective (to-user-obj hi)
                       :optimal? false
                       :lazy-cut-rounds @cut-rounds})

                    (nil? res)
                    (let [next-lo (inc' mid)
                          ok? (try
                                (.addClause solver (vec-int [(- g-var)]))
                                ;; Also add permanent lower bound: sum(terms) >= mid + 1
                                (add-norm-pb-to-solver! solver {:terms terms :rhs next-lo})
                                true
                                (catch ContradictionException _ false))]
                      (assert (clojure.core/> next-lo lo) "Binary search failed to make progress")
                      (if ok?
                        (recur next-lo hi best-m)
                        {:model (trim-model best-m num-vars)
                         :objective (to-user-obj hi)
                         :optimal? true
                         :lazy-cut-rounds @cut-rounds}))

                    :else
                    (let [actual (eval-norm-obj scaled-norm res)
                          next-hi (min mid actual)
                          ok? (try (.addClause solver (vec-int [g-var])) true
                                   (catch ContradictionException _ false))]
                      (assert (clojure.core/< next-hi hi) "Binary search failed to make progress")
                      (if ok?
                        (recur lo next-hi res)
                        {:model (trim-model res num-vars)
                         :objective (to-user-obj actual)
                         :optimal? true
                         :lazy-cut-rounds @cut-rounds}))))))))))))

(defn- run-pb-linear-neon
  "Sparse-aware arbitrary-precision linear PB optimization on NeonSolver
   (avoids Sat4j PseudoOptDecorator's new boolean[nVars()] allocation on sparse high IDs)."
  [^NeonSolver solver norm-obj num-vars budget timeout-atom allow-suboptimal? lazy-cuts-fn]
  (let [cut-rounds (volatile! 0)
        terms (:terms norm-obj)
        _ (doseq [[_ l] terms]
            (.registerLiteral solver (int (int-var-fn l))))
        sum-c (reduce +' 0 (map first terms))
        neg-terms (mapv (fn [[c l]] [c (- (int l))]) terms)
        init-m (find-valid-model-with-assumps! solver nil lazy-cuts-fn budget timeout-atom cut-rounds)]
    (cond
      (or (nil? init-m) (clojure.core/= init-m :timeout)) nil
      :else
      (loop [best-m init-m
             best-obj (eval-norm-obj norm-obj init-m)]
        (if (zero? best-obj)
          {:model (trim-model best-m num-vars)
           :objective (compute-user-objective norm-obj 0)
           :optimal? true
           :lazy-cut-rounds @cut-rounds}
          (let [rhs (-' sum-c (dec' best-obj))
                added? (try
                         (add-norm-pb-to-solver! solver {:terms neg-terms :rhs rhs})
                         true
                         (catch ContradictionException _ false))]
            (if-not added?
              {:model (trim-model best-m num-vars)
               :objective (compute-user-objective norm-obj best-obj)
               :optimal? true
               :lazy-cut-rounds @cut-rounds}
              (let [res (find-valid-model-with-assumps! solver nil lazy-cuts-fn budget timeout-atom cut-rounds)]
                (cond
                  (clojure.core/= res :timeout)
                  (when allow-suboptimal?
                    {:model (trim-model best-m num-vars)
                     :objective (compute-user-objective norm-obj best-obj)
                     :optimal? false
                     :lazy-cut-rounds @cut-rounds})

                  (nil? res)
                  {:model (trim-model best-m num-vars)
                   :objective (compute-user-objective norm-obj best-obj)
                   :optimal? true
                   :lazy-cut-rounds @cut-rounds}

                  :else
                  (recur res (eval-norm-obj norm-obj res)))))))))))

(defn- distinct-powers-of-two? [terms]
  (let [n (count terms)]
    (and (clojure.core/>= n 2)
         (clojure.core/<= n 60)
         (loop [xs (seq terms)
                seen 0]
           (if-not xs
             true
             (let [c (first (first xs))]
               (if (and (integer? c) (pos? c))
                 (let [cl (long c)]
                   (if (zero? (bit-and cl (dec cl)))
                     (let [bit (Long/numberOfTrailingZeros cl)
                           mask (bit-shift-left 1 bit)]
                       (if (zero? (bit-and seen mask))
                         (recur (next xs) (bit-or seen mask))
                         false))
                     false))
                 false)))))))

(defn- norm-obj-fits-long? [norm-obj]
  (let [terms (:terms norm-obj)
        limit 288230376151711744] ;; 2^58: plenty of headroom for 2*weightSum in signed long
    (and (every? (fn [[c _]] (and (integer? c) (clojure.core/<= c limit))) terms)
         (clojure.core/<= (reduce +' 0 (map first terms)) limit))))

(defn- sat-opt->objective
  "Derive an equivalent PB {:sense :terms :offset} objective from a standalone :sat-opt spec."
  [sat-opt]
  (when sat-opt
    (case (:kind sat-opt)
      :binary
      (let [{:keys [sense lo bit-lits]} sat-opt]
        {:sense sense
         :terms (mapv (fn [j] [(pow2 j) (int (nth bit-lits j))])
                      (range (count bit-lits)))
         :offset (->num lo)})
      :order
      (let [{:keys [sense vals le-lits]} sat-opt
            k (count vals)]
        {:sense sense
         :terms (if (clojure.core/> k 1)
                  (mapv (fn [i]
                          [(-' (->num (nth vals (inc i))) (->num (nth vals i)))
                           (- (int (nth le-lits i)))])
                        (range (dec k)))
                  [])
         :offset (->num (nth vals 0))}))))

(defn- use-sat-opt-plan?
  "True iff pure-SAT single-var binary search (:sat-order or :sat-binary) is selected by both ir-stats and solve-ir."
  [ir sat-opt objective opt-mode backend]
  (and (some? sat-opt)
       (empty? (:pbs ir))
       (not= opt-mode :linear)
       (not (and (clojure.core/= backend :neon)
                 (clojure.core/= (:kind sat-opt) :binary)
                 (some? objective)))))

(defn- plan-opt-mode
  "Determine optimization dispatch and solver classification identically for ir-stats and solve-ir."
  [ir sat-opt objective effective-objective opt-mode backend]
  (let [base-pb? (boolean (or (seq (:pbs ir))
                              (and (not= backend :neon) (cards-need-pb? (:cards ir)))))
        use-sat-opt? (use-sat-opt-plan? ir sat-opt objective opt-mode backend)]
    (cond
      (nil? effective-objective)
      {:use-sat-opt? false :opt-mode nil :needs-pb? base-pb?}

      use-sat-opt?
      {:use-sat-opt? true
       :opt-mode (if (clojure.core/= (:kind sat-opt) :order) :sat-order :sat-binary)
       :needs-pb? base-pb?}

      :else
      (let [norm-obj (normalize-objective effective-objective)
            terms (:terms norm-obj)
            obj-span (reduce +' 0 (map first terms))
            neon-native? (and (clojure.core/= backend :neon)
                              (norm-obj-fits-long? norm-obj))
            mode (cond
                   (empty? terms) :const
                   (and neon-native?
                        (not= opt-mode :linear)
                        (distinct-powers-of-two? terms))
                   :sat-binary
                   (or (clojure.core/= opt-mode :binary)
                       (and (clojure.core/= opt-mode :auto)
                            (clojure.core/> obj-span (if neon-native? 32 64))))
                   :pb-binary
                   :else :pb-linear)
            ;; Pure-SAT single-var (:sat-opt) Lex-Bit (:sat-binary) and constant objectives need 0 PB constraints;
            ;; general PB objectives (without :sat-opt) continue reporting :solver :pb.
            needs-pb? (boolean (or base-pb?
                                   (and (not= mode :const)
                                        (not (and (some? sat-opt)
                                                  (clojure.core/= mode :sat-binary))))))]
        {:use-sat-opt? false :opt-mode mode :needs-pb? needs-pb?}))))

(defn ir-stats
  "Experimental. Compute a map of compiled solver statistics for an integer-level IR without invoking the solver.
   Optional opts map may contain :objective, :sat-opt, :opt-strategy, :solver-fn."
  ([ir] (ir-stats ir nil))
  ([ir opts]
   (let [opts (validate-solver-opts! opts)
         backend (validate-solver-choice! opts)]
     (if (:unsat? ir)
       {:unsat? true
        :solver :unsat
        :engine backend
        :sat-vars 0
        :clauses 0
        :clause-literals 0
        :card-constraints 0
        :pb-constraints 0
        :total-constraints 0}
       (let [{:keys [objective sat-opt opt-strategy solver-fn]} opts
             effective-objective (or objective (sat-opt->objective sat-opt))
             opt-mode (or opt-strategy :auto)
             {:keys [needs-pb? opt-mode]} (plan-opt-mode ir sat-opt objective effective-objective opt-mode backend)
             ^IntClauseStore cstore (:clause-store ir)
             clauses (:clauses ir)
             n-clauses (+ (if cstore (.clauseCount cstore) 0) (count clauses))
             n-cards (count (:cards ir))
             n-pbs (count (:pbs ir))
             n-xors (count (:xors ir))
             clause-lits (+ (if cstore (.totalLiterals cstore) 0)
                            (long (reduce (fn [^long acc cl] (+ acc (count cl))) 0 clauses)))
             base (cond-> {:unsat? false
                           :solver (cond solver-fn :custom, needs-pb? :pb, :else :sat)
                           :engine backend
                           :sat-vars (int (or (:num-vars ir) 0))
                           :clauses n-clauses
                           :clause-literals clause-lits
                           :card-constraints n-cards
                           :pb-constraints n-pbs
                           :total-constraints (+ n-clauses n-cards n-pbs n-xors)}
                    (pos? n-xors) (assoc :xor-constraints n-xors))]
         (if effective-objective
           (assoc base
                  :opt-mode opt-mode
                  :objective-terms (count (:terms effective-objective)))
           base))))))

(defn- ir-model-vars
  "Determine the ordered integer variable IDs to populate in returned models for `ir`.
   Preserves an explicit `:model-vars` list (merging any explicit `block-var-vec`);
   when `:model-vars` is absent, defaults to dense `1 .. max(:num-vars, block-var-vec)`."
  [ir block-var-vec]
  (let [explicit (:model-vars ir)]
    (if (some? explicit)
      (if (seq block-var-vec)
        (vec (sort (into (set explicit) block-var-vec)))
        explicit)
      (let [nv (int (or (:num-vars ir) 0))
            max-id (if (seq block-var-vec)
                     (max nv (int (apply max block-var-vec)))
                     nv)]
        (vec (range 1 (inc max-id)))))))

(defn- remaining-budget-ms
  "Convert remaining nanosecond budget to ms for CoreGuidedOpt:
   returns -1 when expired (<= 0 ns), otherwise at least 1 ms (matching apply-remaining-timeout!)."
  ^long [^long rem-ns]
  (if (clojure.core/<= rem-ns 0)
    -1
    (max 1 (quot rem-ns 1000000))))

(defn- run-neon-optimization
  "Native Java optimization on NeonSolver (Lex-Bit, Stratified OLL, Native Long Binary/Linear PB)."
  [^NeonSolver solver norm-obj num-vars opt-mode budget timeout-atom allow-suboptimal? lazy-cuts-fn]
  (let [terms (:terms norm-obj)
        n (count terms)
        ^ints ext-lits (int-array n)
        ^longs coeffs (long-array n)
        _ (loop [i 0 xs (seq terms)]
            (when xs
              (let [[c l] (first xs)]
                (aset coeffs i (long c))
                (aset ext-lits i (int l)))
              (recur (unchecked-inc i) (next xs))))
        mode-int (case opt-mode :binary 1 :linear 2 0)
        rem-ms (long (if (and budget (clojure.core/= (:mode budget) :ms))
                       (remaining-budget-ms (clojure.core/- (long (:deadline-ns budget)) (System/nanoTime)))
                       0))
        rem-conf (long (if (and budget (clojure.core/= (:mode budget) :conflicts))
                         (let [used (clojure.core/+ (long (:used-conflicts budget))
                                                    (max 0 (clojure.core/- (solver-conflicts solver)
                                                                           (long (:start-conflicts budget 0)))))
                               r (clojure.core/- (long (:limit budget)) used)]
                           (if (clojure.core/<= r 0) -1 r))
                         0))]
    (if (or (neg? rem-ms) (neg? rem-conf))
      (do (set-timeout-atom! timeout-atom) nil)
      (let [^CoreGuidedOpt$LazyCutCallback cb
            (when lazy-cuts-fn
              (reify CoreGuidedOpt$LazyCutCallback
                (checkAndAddCuts [_ raw-arr]
                  (let [cuts (lazy-cuts-fn (vec raw-arr))]
                    (if (non-empty-cuts? cuts)
                      (if (add-lazy-cuts! solver cuts) 1 -1)
                      0)))))
            ^CoreGuidedOpt$OptResult res
            (CoreGuidedOpt/optimize solver ext-lits coeffs n (int mode-int)
                                    rem-ms rem-conf (boolean allow-suboptimal?) cb)]
        (when (.timedOut res)
          (set-timeout-atom! timeout-atom))
        (when-let [m (.model res)]
          {:model (trim-model (vec m) num-vars)
           :objective (compute-user-objective norm-obj (.objective res))
           :optimal? (.optimal res)
           :lazy-cut-rounds (.lazyCutRounds res)})))))

(defn solve-ir
  "Experimental. Solve a compiled integer-level IR:
   {:num-vars n :clauses [...] :cards [...] :pbs [...] :unsat? bool}
   Options map:
     :timeout              ms (or conflicts when sat/*timeout-on-conflicts* is true)
     :timeout-on-conflicts conflict limit (mutually exclusive with :timeout)
     :timeout-atom         atom reset to true on timeout
     :objective            {:sense :min|:max :terms [[coeff int-lit] ...] :offset n}
     :sat-opt              optional pure-SAT single-var optimization spec (:order or :binary)
     :opt-strategy         :auto (default) | :binary | :linear
     :allow-suboptimal?    bool
     :solver-fn            (fn [] ISolver)
     :strategy             :positive|:negative|:random|:rsat|:rsat-learned|:last-learned|:auto-erase or IPhaseSelectionStrategy
     :lazy-cuts-fn         (fn [raw-model] nil | {:clauses [...] :cards [...]})
   Returns nil if UNSAT/timeout, or {:model [int...] :stats {...} :objective n :optimal? bool}."
  ([ir] (solve-ir ir nil))
  ([ir opts]
   (b/cond
     :let [opts (validate-solver-opts! opts)
           budget (or (::budget opts) (make-budget (resolve-timeout-spec opts)))]
     (:unsat? ir) nil
     :let [{:keys [timeout-atom objective sat-opt opt-strategy allow-suboptimal? solver solver-fn strategy threads lazy-cuts-fn]} opts
           effective-objective (or objective (sat-opt->objective sat-opt))
           backend (validate-solver-choice! {:solver solver :solver-fn solver-fn})
           opt-mode (or opt-strategy :auto)
           {:keys [use-sat-opt? needs-pb?]} (plan-opt-mode ir sat-opt objective effective-objective opt-mode backend)
           num-vars (int (or (:num-vars ir) 0))
           model-vars (ir-model-vars ir nil)
           ^IntClauseStore cstore (:clause-store ir)
           n-clauses (+ (if cstore (.clauseCount cstore) 0) (count (:clauses ir)))
           n-xors (count (:xors ir))
           reserve-vars (cond-> []
                          effective-objective (into (map (comp int-var-fn second)) (:terms effective-objective))
                          sat-opt (into (map int-var-fn) (or (:le-lits sat-opt) (:bit-lits sat-opt))))
           encoding-stats (cond-> {:sat-vars num-vars
                                   :clauses n-clauses
                                   :card-constraints (count (:cards ir))
                                   :pb-constraints (count (:pbs ir))
                                   :solver (cond solver-fn :custom, needs-pb? :pb, :else :sat)
                                   :engine backend}
                            (pos? n-xors) (assoc :xor-constraints n-xors))]
     :when-let [^ISolver solver (build-solver (assoc ir :reserve-vars reserve-vars :solver solver :solver-fn solver-fn :strategy strategy :threads threads :needs-pb? needs-pb?))]
     ;; solve-ir returns nil on failure. A one-shot report still needs the
     ;; counters of this search, including any optimization probes.
     :do (when-let [slot (::report-solver opts)] (vreset! slot solver))
     use-sat-opt?
     (b/cond
       :when-let [res (run-sat-var-optimization solver sat-opt num-vars budget timeout-atom allow-suboptimal? lazy-cuts-fn)]
       (-> res
           (update :model complete-int-model model-vars)
           (assoc :stats (cond-> (merge (stats-map solver)
                                        encoding-stats
                                        {:objective (:objective res)
                                         :optimal? (:optimal? res)})
                           (pos? (long (or (:lazy-cut-rounds res) 0)))
                           (assoc :lazy-cut-rounds (:lazy-cut-rounds res))))))
     effective-objective
     (b/cond
       :let [norm-obj (normalize-objective effective-objective)
             terms (:terms norm-obj)
             obj-span (reduce +' 0 (map first terms))
             use-neon-opt? (and (instance? NeonSolver solver)
                                (norm-obj-fits-long? norm-obj))
             use-bin-pb? (and (seq terms)
                              (or (clojure.core/= opt-mode :binary)
                                  (and (clojure.core/= opt-mode :auto)
                                       (clojure.core/> obj-span 64))))]
       :when-let [res (cond
                        use-neon-opt?
                        (run-neon-optimization ^NeonSolver solver norm-obj num-vars opt-mode budget timeout-atom allow-suboptimal? lazy-cuts-fn)
                        use-bin-pb?
                        (run-pb-binary-optimization ^IPBSolver solver norm-obj num-vars budget timeout-atom allow-suboptimal? lazy-cuts-fn)
                        (instance? NeonSolver solver)
                        (run-pb-linear-neon ^NeonSolver solver norm-obj num-vars budget timeout-atom allow-suboptimal? lazy-cuts-fn)
                        :else
                        (run-pb-optimization ^IPBSolver solver norm-obj budget timeout-atom allow-suboptimal? lazy-cuts-fn))]
       (-> res
           (update :model complete-int-model model-vars)
           (assoc :stats (cond-> (merge (stats-map solver)
                                        encoding-stats
                                        {:objective (:objective res)
                                         :optimal? (:optimal? res)})
                           (pos? (long (or (:lazy-cut-rounds res) 0)))
                           (assoc :lazy-cut-rounds (:lazy-cut-rounds res))))))
     :do (init-solver-timeout! solver budget)
     (loop [cut-rounds 0]
       (if-not (apply-remaining-timeout! solver budget timeout-atom)
         nil
         (let [m (try (.findModel solver)
                      (catch TimeoutException _
                        (set-timeout-atom! timeout-atom)
                        ::timeout))]
           (cond
             (clojure.core/= m ::timeout) nil
             (nil? m) nil
             :else
             (let [mv (vec m)
                   cuts (when lazy-cuts-fn (lazy-cuts-fn mv))]
               (if (non-empty-cuts? cuts)
                 (when (add-lazy-cuts! solver cuts)
                   (recur (inc cut-rounds)))
                 {:model (complete-int-model mv model-vars)
                  :stats (cond-> (merge (stats-map solver) encoding-stats)
                           (pos? cut-rounds)
                           (assoc :lazy-cut-rounds cut-rounds))})))))))))

(defn- build-blocking-clause
  "Given Sat4j's raw model vector [l1 l2 ...] and an optional collection of
   positive integer variable IDs to project onto, return a VecInt blocking clause."
  [raw-model block-vars]
  (if block-vars
    (let [true-vars (into #{} (filter pos?) raw-model)]
      (vec-int (map (fn [v]
                      (let [id (int v)]
                        (if (contains? true-vars id) (- id) id)))
                    block-vars)))
    (vec-int (map (fn [l] (- (int l))) raw-model))))

(defn- pin-objective-ir
  "Return a new IR with the optimization objective pinned to `best-val`, or nil on contradiction."
  [ir objective sat-opt use-sat-opt? best-val]
  (if use-sat-opt?
    (let [extra-clauses
          (if (clojure.core/= (:kind sat-opt) :order)
            (let [{:keys [vals le-lits]} sat-opt
                  k (count vals)
                  idx (loop [i 0]
                        (cond
                          (clojure.core/>= i k) nil
                          (clojure.core/= (nth vals i) best-val) i
                          :else (recur (inc i))))]
              (when (some? idx)
                (cond-> []
                  (clojure.core/< idx (dec k)) (conj [(int (nth le-lits idx))])
                  (pos? idx) (conj [(- (int (nth le-lits (dec idx))))]))))
            (let [{:keys [lo bit-lits]} sat-opt
                  ^BigInteger bi (->bigint (-' best-val lo))
                  nbits (count bit-lits)]
              (mapv (fn [j]
                      (let [bl (int (nth bit-lits j))]
                        [(if (.testBit bi (int j)) bl (- bl))]))
                    (range nbits))))]
      (when extra-clauses
        (update ir :clauses into extra-clauses)))
    (let [rhs (-' best-val (->num (or (:offset objective) 0)))
          pbc (sat/->PBConstraint := (:terms objective) rhs)
          norm (normalize-pb-constraint pbc int-var-fn int-neg?-fn int-negate-fn)]
      (cond
        (clojure.core/= norm :tautology) ir
        (clojure.core/= norm :contradiction) nil
        :else (update ir :pbs into norm)))))

(defn- enumerate-ir-solutions
  [ir opts budget ^VecInt initial-bc extra-stats]
  (b/cond
    (:unsat? ir) nil
    :let [{:keys [timeout-atom block-vars solver solver-fn strategy threads lazy-cuts-fn]} opts
          backend (validate-solver-choice! {:solver solver :solver-fn solver-fn})
          needs-pb? (boolean (or (seq (:pbs ir))
                                 (and (not= backend :neon) (cards-need-pb? (:cards ir)))))
          num-vars (int (or (:num-vars ir) 0))
          model-vars (:model-vars ir)
          ^IntClauseStore cstore (:clause-store ir)
          n-clauses (+ (if cstore (.clauseCount cstore) 0) (count (:clauses ir)))
          n-xors (count (:xors ir))
          encoding-stats (cond-> {:sat-vars num-vars
                                  :clauses n-clauses
                                  :card-constraints (count (:cards ir))
                                  :pb-constraints (count (:pbs ir))
                                  :solver (cond solver-fn :custom, needs-pb? :pb, :else :sat)
                                  :engine backend}
                           (pos? n-xors) (assoc :xor-constraints n-xors))]
    :when-let [^ISolver solver (build-solver (assoc ir :solver solver :solver-fn solver-fn :strategy strategy :threads threads :needs-pb? needs-pb?))]
    :when (if initial-bc
            (try (.addBlockingClause solver initial-bc) true
                 (catch ContradictionException _ false))
            true)
    :do (init-solver-timeout! solver budget)
    :let [effective-block-vars (if (some? block-vars) block-vars model-vars)
          block-var-vec (when effective-block-vars (vec (distinct effective-block-vars)))
          next-valid (fn []
                       (loop []
                         (if-not (apply-remaining-timeout! solver budget timeout-atom)
                           nil
                           (let [found (try
                                         (when (.isSatisfiable solver)
                                           (vec (.model solver)))
                                         (catch TimeoutException _
                                           (set-timeout-atom! timeout-atom)
                                           ::timeout))]
                             (cond
                               (clojure.core/= found ::timeout) nil
                               (nil? found) nil
                               :else
                               (let [cuts (when lazy-cuts-fn (lazy-cuts-fn found))]
                                 (if (non-empty-cuts? cuts)
                                   (when (add-lazy-cuts! solver cuts)
                                     (recur))
                                   (complete-int-model found model-vars))))))))
          step (fn step []
                 (lazy-seq
                   (b/cond
                     :when-let [found (next-valid)]
                     :let [entry {:model found
                                  :stats (merge (stats-map solver) encoding-stats extra-stats)}]
                     ;; Zero projected user variables -> at most 1 distinct solution!
                     (and block-var-vec (empty? block-var-vec)) (list entry)
                     :let [^VecInt bc (build-blocking-clause found block-var-vec)
                           more? (try
                                   (if (zero? (.size bc))
                                     false
                                     (do (.addBlockingClause solver bc) true))
                                   (catch ContradictionException _ false))]
                     more? (cons entry (step))
                     (list entry))))]
    (step)))

(defn- prepare-ir-for-block-vars
  "Ensure IR allocates and retains model/projection variable IDs so blocking clauses
   and returned models always agree on all modeled and projected variables."
  [ir block-var-vec]
  (let [mvs (ir-model-vars ir block-var-vec)
        max-id (if (seq mvs) (int (apply max mvs)) 0)]
    (-> ir
        (update :num-vars (fn [nv] (max (int (or nv 0)) max-id)))
        (assoc :model-vars mvs))))

(defn solutions-ir
  "Experimental. Return a lazy sequence of {:model [int...] :stats {...}} for an integer-level IR.
   If :block-vars (collection of positive int var IDs) is given in opts, blocks only
   on those variables so auxiliary variables never cause duplicate user-level solutions.
   If :objective (and optionally :sat-opt) is given, finds the optimal objective value
   and lazily enumerates all distinct optimal solutions."
  ([ir] (solutions-ir ir nil))
  ([ir opts]
   (b/cond
     :let [opts (validate-solver-opts! opts)
           backend (validate-solver-choice! opts)
           ;; Capture dynamic *default-solver* eagerly so lazy optimal enumeration never switches engines mid-seq
           opts (if (:solver-fn opts) opts (assoc opts :solver backend))
           timeout-spec (resolve-timeout-spec opts)
           budget (make-budget timeout-spec)]
     (:unsat? ir) nil
     :let [{:keys [objective sat-opt timeout-atom block-vars opt-strategy]} opts
           explicit-block-vars (validate-block-vars! block-vars)
           ir (prepare-ir-for-block-vars ir explicit-block-vars)
           effective-block-vars (if (some? explicit-block-vars) explicit-block-vars (:model-vars ir))]
     (or objective sat-opt)
     (lazy-seq
       (let [first-res (solve-ir ir (assoc opts ::budget budget))]
         (when first-res
           (let [best-val (:objective first-res)
                 opt? (:optimal? first-res)
                 block-var-vec (when effective-block-vars (vec (distinct effective-block-vars)))
                 rem-budget (advance-conflict-budget budget (or (:conflicts (:stats first-res)) 0))]
             (if (or (not opt?)
                     (and block-var-vec (empty? block-var-vec)))
               (list first-res)
               (if (budget-exhausted? rem-budget)
                 (do (set-timeout-atom! timeout-atom)
                     (list first-res))
                 (let [use-sat-opt? (and (some? sat-opt)
                                         (empty? (:pbs ir))
                                         (not= (or opt-strategy :auto) :linear))
                       effective-objective (or objective (sat-opt->objective sat-opt))
                       pinned-ir (pin-objective-ir ir effective-objective sat-opt use-sat-opt? best-val)]
                   (if-not pinned-ir
                     (list first-res)
                     (cons first-res
                           (lazy-seq
                             (if (budget-exhausted? rem-budget)
                               (do (set-timeout-atom! timeout-atom) nil)
                               (let [^VecInt first-bc (build-blocking-clause (:model first-res) block-var-vec)]
                                 (when (pos? (.size first-bc))
                                   (enumerate-ir-solutions
                                     pinned-ir
                                     opts
                                     rem-budget
                                     first-bc
                                     {:objective best-val :optimal? true}))))))))))))))
     (enumerate-ir-solutions ir opts budget nil nil))))

;; ---------------------------------------------------------------------------
;; Public Integer-level PB API
;; ---------------------------------------------------------------------------

(defn- normalize-opts [opts]
  (validate-solver-opts! opts))

(defn- structured-objective-map? [o]
  (and (map? o)
       (contains? o :terms)
       (not (integer? (:terms o)))
       (every? #{:terms :offset :sense} (keys o))))

(defn- normalize-objective-spec [sense o]
  (cond
    (structured-objective-map? o)
    (-> o
        (assoc :sense sense)
        (update :terms ->pb-terms)
        (update :offset #(validate-int-num! (or % 0) "PB objective offset")))

    (map? o)
    {:sense sense :terms (->pb-terms o) :offset 0}

    :else
    {:sense sense :terms (->pb-terms o) :offset 0}))

(defn- parse-objective-opt [opts]
  (when (and (some? (:minimize opts)) (some? (:maximize opts)))
    (throw (ex-info "Cannot specify both :minimize and :maximize"
                    {:minimize (:minimize opts) :maximize (:maximize opts)})))
  (cond
    (some? (:minimize opts)) (normalize-objective-spec :min (:minimize opts))
    (some? (:maximize opts)) (normalize-objective-spec :max (:maximize opts))
    :else nil))

(defn- valid-int-lit? [x]
  (and (integer? x)
       (not (zero? x))
       (clojure.core/>= x (clojure.core/- Integer/MAX_VALUE))
       (clojure.core/<= x Integer/MAX_VALUE)))

(defn- validate-int-lit! [lit context-map]
  (when-not (valid-int-lit? lit)
    (throw (ex-info (str "Expected a non-zero 32-bit integer literal, got " (pr-str lit))
                    (assoc context-map :literal lit))))
  (int lit))

(defn- add-norm-pb-to-ir! [norm clauses cards pbs]
  (let [terms (:terms norm)
        rhs (:rhs norm)]
    (if (every? (fn [[c _]] (clojure.core/= c 1)) terms)
      (let [lits (mapv (fn [[_ l]] (int l)) terms)
            k (int rhs)]
        (cond
          (clojure.core/= k 1) [(conj! clauses lits) cards pbs]
          (clojure.core/= k (count lits))
          [(reduce (fn [cs l] (conj! cs [l])) clauses lits) cards pbs]
          :else [clauses (conj! cards (sat/at-least k lits)) pbs]))
      [clauses cards (conj! pbs norm)])))

(defn- general-integer-items->ir [items opts prefix prefix-ids]
  (let [obj (parse-objective-opt opts)
        labels (volatile! #{})
        bvars (validate-block-vars! (:block-vars opts))
        [init-mentioned init-max]
        (reduce (fn [[seen mv] [_ l]]
                  (let [li (validate-int-lit! l {:objective obj})
                        v (int-var-fn li)]
                    [(conj! seen v) (max mv v)]))
                [(transient (set prefix-ids)) (or (peek prefix-ids) 0)]
                (:terms obj))
        [init-mentioned init-max]
        (reduce (fn [[seen mv] v]
                  [(conj! seen v) (max mv v)])
                [init-mentioned init-max]
                bvars)]
    (loop [xs (seq items)
           idx (count prefix)
           unsat? false
           clauses (reduce conj! (transient []) prefix)
           cards (transient [])
           pbs (transient [])
           mentioned init-mentioned
           max-var init-max]
      (if (seq xs)
        (let [x (sat/unlabel labels (first xs))]
          (cond
            (pb-constraint? x)
            (let [[seen' mv']
                  (reduce (fn [[s mv] [c l]]
                            (when-not (integer? c)
                              (throw (ex-info (str "PBConstraint coefficient at index " idx
                                                   " must be an integer, got " (pr-str c))
                                              {:index idx :item x :coeff c})))
                            (let [li (validate-int-lit! l {:index idx :item x})
                                  v (int-var-fn li)]
                              [(conj! s v) (max mv v)]))
                          [mentioned max-var]
                          (:terms x))]
              (if unsat?
                (recur (next xs) (inc idx) true clauses cards pbs seen' mv')
                (let [norm (normalize-pb-constraint x int-var-fn int-neg?-fn int-negate-fn)]
                  (cond
                    (clojure.core/= norm :contradiction)
                    (recur (next xs) (inc idx) true clauses cards pbs seen' mv')

                    (clojure.core/= norm :tautology)
                    (recur (next xs) (inc idx) false clauses cards pbs seen' mv')

                    :else
                    (recur (next xs) (inc idx) false clauses cards (reduce conj! pbs norm) seen' mv')))))

            (sat/constraint? x)
            (let [[lits seen' mv']
                  (reduce (fn [[ls s mv] l]
                            (let [li (validate-int-lit! l {:index idx :item x})
                                  v (int-var-fn li)]
                              [(conj! ls li) (conj! s v) (max mv v)]))
                          [(transient []) mentioned max-var]
                          (:literals x))
                  lits (persistent! lits)]
              (if unsat?
                (recur (next xs) (inc idx) true clauses cards pbs seen' mv')
                (let [n (->num (:n x))
                      t (:type x)
                      cnt (count lits)
                      distinct-vars? (clojure.core/= cnt (count (into #{} (map int-var-fn) lits)))]
                  (if distinct-vars?
                    (case t
                      :at-least
                      (cond
                        (clojure.core/<= n 0) (recur (next xs) (inc idx) false clauses cards pbs seen' mv')
                        (clojure.core/> n cnt) (recur (next xs) (inc idx) true clauses cards pbs seen' mv')
                        (clojure.core/= n 1) (recur (next xs) (inc idx) false (conj! clauses lits) cards pbs seen' mv')
                        (clojure.core/= n cnt)
                        (recur (next xs) (inc idx) false
                               (reduce (fn [cs l] (conj! cs [l])) clauses lits)
                               cards pbs seen' mv')
                        :else
                        (recur (next xs) (inc idx) false clauses (conj! cards (sat/at-least (int n) lits)) pbs seen' mv'))

                      :at-most
                      (cond
                        (neg? n) (recur (next xs) (inc idx) true clauses cards pbs seen' mv')
                        (clojure.core/>= n cnt) (recur (next xs) (inc idx) false clauses cards pbs seen' mv')
                        (zero? n)
                        (recur (next xs) (inc idx) false
                               (reduce (fn [cs l] (conj! cs [(- (int l))])) clauses lits)
                               cards pbs seen' mv')
                        :else
                        (recur (next xs) (inc idx) false clauses (conj! cards (sat/at-most (int n) lits)) pbs seen' mv'))

                      :exactly
                      (cond
                        (or (neg? n) (clojure.core/> n cnt))
                        (recur (next xs) (inc idx) true clauses cards pbs seen' mv')
                        (zero? n)
                        (recur (next xs) (inc idx) false
                               (reduce (fn [cs l] (conj! cs [(- (int l))])) clauses lits)
                               cards pbs seen' mv')
                        (clojure.core/= n cnt)
                        (recur (next xs) (inc idx) false
                               (reduce (fn [cs l] (conj! cs [l])) clauses lits)
                               cards pbs seen' mv')
                        :else
                        (recur (next xs) (inc idx) false clauses (conj! cards (sat/exactly (int n) lits)) pbs seen' mv')))
                    ;; Repeated or complementary literals: normalize multiplicities via PB engine
                    (let [op (case t :at-most :<= :at-least :>= :exactly :=)
                          pbc (sat/->PBConstraint op (mapv (fn [l] [1 l]) lits) n)
                          norm (normalize-pb-constraint pbc int-var-fn int-neg?-fn int-negate-fn)]
                      (cond
                        (clojure.core/= norm :contradiction)
                        (recur (next xs) (inc idx) true clauses cards pbs seen' mv')

                        (clojure.core/= norm :tautology)
                        (recur (next xs) (inc idx) false clauses cards pbs seen' mv')

                        :else
                        (let [[cl' cd' pb']
                              (reduce (fn [[cl cd pb] nr] (add-norm-pb-to-ir! nr cl cd pb))
                                      [clauses cards pbs]
                                      norm)]
                          (recur (next xs) (inc idx) false cl' cd' pb' seen' mv'))))))))

            (and (coll? x) (not (map? x)) (not (record? x)))
            (let [[cl seen' mv']
                  (reduce (fn [[acc s mv] l]
                            (let [li (validate-int-lit! l {:index idx :item x})
                                  v (int-var-fn li)]
                              [(conj! acc li) (conj! s v) (max mv v)]))
                          [(transient []) mentioned max-var]
                          x)
                  cl (persistent! cl)]
              (if (or unsat? (empty? cl))
                (recur (next xs) (inc idx) true clauses cards pbs seen' mv')
                (recur (next xs) (inc idx) false (conj! clauses cl) cards pbs seen' mv')))

            :else
            (throw (ex-info (str "Invalid integer CNF/PB item at index " idx ": " (pr-str x)
                                 "; expected a clause collection of non-zero integers, cardinality constraint, or PBConstraint")
                            {:index idx :item x}))))
        (if unsat?
          ;; Retain even variables encountered after a contradiction for :distinct-by validation.
          {:unsat? true :model-vars (persistent! mentioned)}
          {:unsat? false
           :num-vars max-var
           :model-vars (vec (sort (persistent! mentioned)))
           :clauses (persistent! clauses)
           :cards (persistent! cards)
           :pbs (persistent! pbs)})))))

(defn- scan-integer-clause! [^IPersistentVector clause ^BitSet seen ^TreeSet overflow ^long limit]
  ;; Only narrow after checking the signed range. Leave other numeric types
  ;; and invalid literals to the general compiler for its indexed diagnostics.
  (let [n (.count clause)]
    (loop [i 0]
      (if (< i n)
        (let [lit (.nth clause (unchecked-int i))]
          (when (or (instance? Long lit) (instance? Integer lit))
            (let [v (.longValue ^Number lit)]
              (when (and (not (zero? v)) (> v Integer/MIN_VALUE) (clojure.core/<= v Integer/MAX_VALUE))
                (let [id (Math/abs (unchecked-int v))]
                  (if (< id limit) (.set seen id) (.add overflow id)))
                (recur (unchecked-inc i))))))
        (pos? n)))))

(defn- integer-vector->ir [^IPersistentVector items opts]
  (let [n (.count items)
        ;; Scale the dense range with the model so a few high IDs in a small
        ;; input cannot force a large allocation. BitSet grows on demand.
        limit (min 1048576 (max 4096 (* 16 n)))
        seen (BitSet.)
        overflow (TreeSet.)
        end (loop [i 0]
              (if (< i n)
                (let [clause (.nth items (unchecked-int i))]
                  (if (and (vector? clause) (scan-integer-clause! clause seen overflow limit))
                    (recur (unchecked-inc i))
                    i))
                i))
        ids (loop [id (.nextSetBit seen 0) acc (transient [])]
              (if (neg? id)
                (persistent! (reduce conj! acc overflow))
                (recur (.nextSetBit seen (inc id)) (conj! acc (int id)))))]
    (if (clojure.core/= end n)
      {:unsat? false :num-vars (or (peek ids) 0) :model-vars ids
       :clauses items :cards [] :pbs []}
      ;; Resume at the first unsupported item. Any IDs already seen in a
      ;; partially scanned clause are harmless when inserted into the set again.
      (general-integer-items->ir (subvec items end) opts (subvec items 0 end) ids))))

(defn- integer-items->ir [items opts]
  ;; Plain vectors can go straight to vec-int at the Sat4j boundary. Objectives
  ;; and blocking variables can introduce IDs absent from the clauses.
  (if (and (vector? items) (vector? (first items))
           (nil? (:minimize opts)) (nil? (:maximize opts)) (nil? (:block-vars opts)))
    (integer-vector->ir items opts)
    (general-integer-items->ir items opts nil nil)))

;; Shared entry points for the public solvers. An adapter supplies the input
;; compiler, decoder and operations specific to its variable representation.
(defn- change-literal! [search equal-lits]
  ;; Only the implication is needed. The guard is assumed on this probe alone.
  (if (clojure.core/= 1 (count equal-lits))
    (- (first equal-lits))
    (cached-literal! search [:change equal-lits]
      (fn [^ISolver solver]
        (let [gate (.nextFreeVarId solver true)]
          (.addClause solver (vec-int (into [(- gate)] (map -) equal-lits)))
          gate)))))

(defn- with-random-phase [{:keys [solver]} f]
  (when-not (instance? ICDCL solver)
    (throw (ex-info "Random sampling requires a solver with phase selection"
                    {:option :sample :solver-class (class solver)})))
  (let [order (.getOrder ^ICDCL solver)
        previous (.getPhaseSelectionStrategy order)
        neon? (instance? NeonSolver solver)
        prev-mode (when neon? (.getPhaseMode ^NeonSolver solver))]
    (if (if neon?
          (clojure.core/== (int prev-mode) CdclEngine/PHASE_RANDOM)
          (instance? RandomLiteralSelectionStrategy previous))
      (f)
      (try
        (.setPhaseSelectionStrategy order (RandomLiteralSelectionStrategy.))
        (f)
        (finally
          (.setPhaseSelectionStrategy order previous)
          (when (and neon? (not (clojure.core/== (.getPhaseMode ^NeonSolver solver) (int prev-mode))))
            (.setPhaseMode ^NeonSolver solver (int prev-mode))))))))

(defn- run-query [s assumptions opts operations]
  (let [budget (query-budget opts)
        ta (:timeout-atom opts)
        run! (fn [compiled search lits equal-lits]
               (if (and (some? equal-lits) (empty? equal-lits))
                 {:status :unsat}
                 (let [assumed (cond-> lits equal-lits (conj (change-literal! search equal-lits)))]
                   (search! search assumed (:lazy-cuts-fn compiled) budget ta))))]
    (session/query s assumptions opts
                   (assoc operations :run! run! :expired? #(query-expired? budget ta)
                          :with-random with-random-phase))))

(defn ^:no-doc query-session [s assumptions opts]
  (run-query s assumptions opts {}))

(defn ^:no-doc backbone-session [s assumptions opts]
  (session/check-backbone! opts)
  (run-query s assumptions opts {:backbone? true}))

(defn- model-stats [adapter compiled opts start]
  (let [elapsed (/ (double (- (System/nanoTime) start)) 1e6)]
    (if-let [statistics (:stats adapter)]
      (statistics compiled opts elapsed)
      (assoc (ir-stats (:ir compiled) (assoc opts :objective (:int-obj compiled)))
             :compile-ms elapsed
             :bool-vars (count (or (:user-bools compiled) (get-in compiled [:ir :model-vars])))))))

(defn- build-search [opts problem live-solver]
  (when-not (:unsat? problem)
    ;; A factory that always returns the same instance would overwrite the
    ;; live session before the first removal check, then reset it on close.
    (if-let [factory (and live-solver (:solver-fn opts))]
      (let [solver (factory)]
        (when (identical? solver live-solver)
          (throw (ex-info "Core shrinking requires :solver-fn to create a separate solver"
                          {:option :solver-fn})))
        (open-search (:ir problem) (assoc opts :solver-fn (constantly solver))))
      (open-search (:ir problem) opts))))

;; Send a private request through the solver's ordinary option normalization.
;; This keeps dispatch local to the chosen solver, including symbolic CNF vs
;; formula mode, without a registry of function identities or a dependency on FD.
(deftype ^:private SessionRequest [default-return])

(defn ^:no-doc open-with [solve-fn model opts]
  (let [request (SessionRequest. (get opts :return :solution))
        s (try
            (solve-fn model (assoc opts :return request))
            (catch clojure.lang.ExceptionInfo e
              ;; Enumeration and backbone reject the private return value.
              ;; Keep genuine validation errors from the chosen solver intact.
              (when-not (identical? request (:value (ex-data e)))
                (throw e))))]
    (when-not (session/session? s)
      (throw (ex-info "open-session requires a rolling-stones single-solution function" {})))
    s))

(defn- open-model [adapter model opts]
  (session/validate-open! model opts)
  (let [start (System/nanoTime)
        retain? (session/core-return? (:return opts))
        ;; Pin dynamic *default-solver* once at open-session so core shrinking and recovery never switch engines!
        backend (validate-solver-choice! opts)
        resolved-opts (if (:solver-fn opts) opts (assoc opts :solver backend))
        compile-opts (assoc (select-keys resolved-opts (conj session/open-options ::free-ids)) ::session/open true)
        items (cond-> ((:items adapter) model compile-opts) retain? vec)
        compiled ((:compile adapter) items compile-opts)
        stats (model-stats adapter compiled compile-opts start)
        all (into (:user-bools compiled) ((:variables adapter) compiled))
        ;; Keep arbitrary caller options and lazy model inputs out of ordinary sessions.
        build (partial build-search (select-keys resolved-opts [:strategy :solver :solver-fn :threads]))]
    (session/open adapter (assoc compiled :user-keys all) stats resolved-opts build close-search!
                  (when retain? {:items items :opts compile-opts}))))

(defn ^:no-doc backbone-model [adapter model opts]
  (session/check-backbone! opts)
  (with-open [^java.io.Closeable s (open-model adapter model (select-keys opts session/open-options))]
    (run-query s [] (select-keys opts session/backbone-options) {:backbone? true})))

(defn- solve-once [adapter model opts report?]
  (let [start (when report? (System/nanoTime))
        compiled ((:compile adapter) ((:items adapter) model opts) opts)
        stats (when report? (model-stats adapter compiled opts start))
        ;; A caller's timeout atom may already be true from an earlier call.
        timed-out (when report? (atom false))
        report-solver (when report? (volatile! nil))
        result (when-not (:unsat? compiled)
                 (solve-ir (:ir compiled)
                           (cond-> (assoc opts :objective (:int-obj compiled))
                             (:sat-opt compiled) (assoc :sat-opt (:sat-opt compiled))
                             (:lazy-cuts-fn compiled) (assoc :lazy-cuts-fn (:lazy-cuts-fn compiled))
                             report? (assoc :timeout-atom timed-out ::report-solver report-solver))))
        solution (when result
                   (with-meta ((:decode adapter) compiled (:model result))
                     (cond-> (:stats result)
                       (seq (:graphs compiled)) (assoc :graphs (:graphs compiled)))))]
    (if report?
      (do
        (when @timed-out (set-timeout-atom! (:timeout-atom opts)))
        {:status (cond (nil? result) (if @timed-out :timeout :unsat)
                       (:optimal? result) :optimal
                       :else :feasible)
         :solution solution :objective (:objective result)
         :stats (or (:stats result)
                    (session/report-stats stats (some-> @report-solver stats-map)))})
      solution)))

(defn- solve-standalone [adapter model opts]
  (when (session/session? model)
    (throw (ex-info "Expected a model. Use rolling-stones.core/query-session for an open session"
                    {:reason :expected-model})))
  (session/check-return! opts)
  (let [report? (not= :solution (get opts :return :solution))]
    (cond
      (or (some? (:minimize opts)) (some? (:maximize opts)))
      (do
        (when (session/core-return? (:return opts))
          (throw (ex-info "Unsatisfiable cores require a feasibility query" {})))
        (solve-once adapter model opts report?))
      report?
      (let [open-opts (cond-> (select-keys opts (conj session/open-options :return))
                        (:block-vars opts) (assoc ::free-ids (:block-vars opts)))]
        (with-open [^java.io.Closeable s (open-model adapter model open-opts)]
          (run-query s [] (select-keys opts session/query-options) {:standalone? true})))
      :else (solve-once adapter model opts false))))

(defn ^:no-doc solve-model [adapter model opts]
  (let [request (:return opts)]
    (if (instance? SessionRequest request)
      (open-model adapter model (assoc opts :return (.-default-return ^SessionRequest request)))
      (solve-standalone adapter model opts))))

(defn- integer-compile [items opts]
  (let [opts (cond-> opts
               (::free-ids opts) (assoc :block-vars (::free-ids opts))
               (::session/background-bools opts) (assoc :block-vars (::session/background-bools opts)))
        ir (integer-items->ir items opts)]
    {:ir ir :unsat? (:unsat? ir) :int-obj (parse-objective-opt opts)
     :sym->int identity :user-bools (when (::session/open opts) (set (:model-vars ir)))}))

(defn- validate-int-assumption! [{:keys [user-bools]} a]
  (let [id (int-var-fn (validate-int-lit! a {:option :assumptions}))]
    (when-not (contains? user-bools id)
      (throw (ex-info "Unknown integer variable in session assumptions" {:key id :assumption a})))))

(defn- guarded-integer-bound [form gate]
  ;; Normalize first so a negative coefficient or a complemented literal
  ;; cannot invalidate the guard. Both halves of an equality use one gate.
  (let [pbc (if (pb-constraint? form)
              form
              (sat/->PBConstraint ({:at-most :<= :at-least :>= :exactly :=} (:type form))
                                  (mapv #(vector 1 %) (:literals form)) (:n form)))
        bounds (normalize-pb-constraint pbc int-var-fn int-neg?-fn int-negate-fn)]
    (case bounds
      :tautology {:assume true}
      :contradiction {:assume false}
      {:assume gate
       :post (mapv (fn [{:keys [terms rhs]}]
                     (sat/->PBConstraint :>= (conj terms [rhs (- gate)]) rhs))
                   bounds)})))

(defn- integer-core-switch [compiled _]
  (let [last-id (volatile! (reduce max 0 (:user-bools compiled)))]
    (fn [form]
      (cond
        (and (not (sat/constraint? form)) (empty? form)) {:assume false}
        (and (not (sat/constraint? form)) (nil? (next form))) {:assume (first form)}
        (clojure.core/< @last-id Integer/MAX_VALUE)
        (let [gate (vswap! last-id inc)]
          (if (sat/constraint? form)
            (guarded-integer-bound form gate)
            {:assume gate :post [(into [(- gate)] form)]}))))))

(def ^:private integer-adapter
  {:items (fn [items _] items)
   :core-switch integer-core-switch
   :compile integer-compile
   :variables (constantly nil)
   :literal-key int-var-fn
   :validate validate-int-assumption!
   :translate (fn [_ _ a] [(int a)])
   ;; solve-ir already completes one-shot models. Session searches return
   ;; Sat4j's raw assignment, including possible gaps and auxiliary guards.
   :decode (fn [compiled model]
             (if (:user-bools compiled)
               (complete-int-model model (get-in compiled [:ir :model-vars]))
               model))
   :as-map (fn [solution] (into {} (map (fn [l] [(int-var-fn l) (pos? l)])) solution))})

(defn backbone-pb
  "Return the signed integer literals shared by every solution of a CNF/PB
   model, or nil on infeasibility or timeout. See rolling-stones.core/backbone."
  ([items] (backbone-pb items nil))
  ([items opts] (backbone-model integer-adapter items (normalize-opts opts))))

(defn solve-pb
  "Solve integer-level clauses, cardinality constraints, and PBConstraints.
   Optional opts map supports :timeout, :timeout-on-conflicts, :timeout-atom,
   :minimize, :maximize, :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy.
   `:minimize` and `:maximize` accept a weighted map `{int-lit weight}`, a sequence
   of `[weight int-lit]` pairs, or `{:terms ... :offset n}`.
   Use :return :solution-report for status, solution, objective and statistics.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Returns vector of integer literals with stats metadata, or nil if UNSAT/timeout."
  ([items] (solve-pb items nil))
  ([items opts]
   (solve-model integer-adapter items (normalize-opts opts))))

(defn solutions-pb
  "Return lazy sequence of all solutions (or all optimal solutions when :minimize
   or :maximize is specified) to integer-level PB/CNF items.
   Optional opts map supports :timeout, :timeout-on-conflicts, :timeout-atom,
   :minimize, :maximize, :allow-suboptimal?, :opt-strategy, :block-vars, :solver-fn, :strategy.
   :distinct-by selects existing positive variable IDs for uniqueness and takes
   precedence over :block-vars. Results still include every modeled variable.
   `:minimize` and `:maximize` accept a weighted map `{int-lit weight}`, a sequence
   of `[weight int-lit]` pairs, or `{:terms ... :offset n}`."
  ([items] (solutions-pb items nil))
  ([items opts]
   (let [opts (normalize-opts opts)
         _ (session/validate-enumeration! items opts)
         requested (:distinct-by opts)
         ;; Only the low-level :block-vars option can introduce free variables.
         ir (integer-items->ir items (if (some? requested) (dissoc opts :block-vars) opts))
         opts (cond-> (assoc opts :objective (parse-objective-opt opts))
                (some? requested) (assoc :block-vars (solution-keys requested (:model-vars ir))))]
     (map (fn [res] (with-meta (:model res) (:stats res)))
          (solutions-ir ir opts)))))

;; ---------------------------------------------------------------------------
;; Symbolic PB & Formula compilation -> Integer IR
;; ---------------------------------------------------------------------------

(defn- encode-clause [encode! ^IPersistentVector clause]
  (if (vector? clause)
    (let [n (.count clause)]
      ;; Most generated clauses are short. Build those vectors directly to
      ;; avoid allocating a transient vector for every clause.
      (case n
        0 []
        1 [(encode! (.nth clause 0))]
        2 [(encode! (.nth clause 0)) (encode! (.nth clause 1))]
        3 [(encode! (.nth clause 0)) (encode! (.nth clause 1)) (encode! (.nth clause 2))]
        4 [(encode! (.nth clause 0)) (encode! (.nth clause 1))
           (encode! (.nth clause 2)) (encode! (.nth clause 3))]
        (loop [i 0 acc (transient [])]
          (if (< i n)
            (recur (inc i) (conj! acc (encode! (.nth clause i))))
            (persistent! acc)))))
    (mapv encode! clause)))

(defn compiled->int-ir
  "Experimental. Map a finalized symbolic compilation result (plus optional symbolic objective terms)
   into an integer-level IR with bidirectional transforms."
  ([compiled] (compiled->int-ir compiled nil))
  ([compiled obj-spec]
   (if (:unsat? compiled)
     {:ir {:unsat? true}}
     (let [ids (volatile! (transient {}))
           order (volatile! (transient []))
           encode! (fn [l]
                     (let [neg (instance? Not l)
                           v (if neg (.-literal ^Not l) l)
                           ^ITransientMap m @ids
                           id (or (.valAt m v)
                                  (let [i (inc (.count m))]
                                    (vreset! ids (assoc! m v i))
                                    (vswap! order conj! v)
                                    i))]
                       (if neg (- (int id)) (int id))))
           encode-terms! (fn [terms]
                           (mapv (fn [[c l]] [c (encode! l)]) terms))
           ;; First occurrence determines the ID. Keep this traversal order,
           ;; including variables that survived only in the compiler's metadata.
           int-clauses (mapv #(encode-clause encode! %) (:clauses compiled))
           int-cards (mapv (fn [c] (update c :literals #(mapv encode! %))) (:cards compiled))
           int-pbs (mapv #(update % :terms encode-terms!) (:pbs compiled))
           int-xors (when (seq (:xors compiled))
                      (mapv (fn [[even? ls]] [even? (mapv encode! ls)]) (:xors compiled)))
           int-obj (encode-objective-spec obj-spec encode!)
           _ (doseq [v (:extra-vars compiled)] (encode! v))
           _ (doseq [v (:user-bools compiled)] (encode! v))
           vars (persistent! @order)
           sym->int-map (persistent! @ids)
           lit->int (fn [l]
                      (if (sat/not? l)
                        (- (int (sym->int-map (:literal l))))
                        (int (sym->int-map l))))
           int->lit (fn [i]
                      (let [i (int i)]
                        (if (neg? i)
                          (sat/! (vars (dec (- i))))
                          (vars (dec i)))))]
       {:ir (cond-> {:unsat? false
                     :num-vars (count vars)
                     :model-vars (vec (range 1 (inc (count vars))))
                     :clauses int-clauses
                     :cards int-cards
                     :pbs int-pbs}
              int-xors (assoc :xors int-xors))
        :vars vars
        :sym->int sym->int-map
        :lit->int lit->int
        :int->lit int->lit
        :int-obj int-obj}))))

(defn- symbolic-pb-item?
  "Is this item a structured formula/constraint rather than a raw CNF clause vector?"
  [x]
  (or (boolean? x)
      (and (not (sat/internal-lit? x))
           (or (and (instance? clojure.lang.IRecord x)
                    (or (instance? PBConstraint x)
                        (sat/constraint? x)
                        (sat/formula? x)))
               (custom-boolean-formula? x)))))

(defn- plain-var?
  "True if v is a valid plain symbolic variable (not nil, boolean, formula, or library node)."
  [v]
  (and (some? v)
       (not (boolean? v))
       (or (sat/internal-lit? v)
           (and (not (sat/library-node? v))
                (not (custom-boolean-formula? v))))))

(defn- plain-literal?
  "True if x is a plain symbolic variable or (! plain-symbolic-variable)."
  [x]
  (if (sat/not? x)
    (plain-var? (:literal x))
    (plain-var? x)))

(defn- post-symbolic-items! [ctx items formula-mode?]
  (let [ub-vol (:user-bools ctx)
        labels (volatile! #{})]
    (loop [xs (seq items)
           idx 0]
      (when (seq xs)
        (let [item (sat/unlabel labels (first xs))]
          (when (nil? item)
            (throw (ex-info (str "Invalid nil item at index " idx) {:index idx :item nil})))
          (cond
            (symbolic-pb-item? item)
            (post-formula item ctx :pos)

            (and (not formula-mode?) (or (sequential? item) (set? item)))
            (if-not (and (:store ctx) (try-post-plain-or-int! ctx (:store ctx) item))
              (let [check-nil! (fn [l]
                               (when (or (nil? l) (and (sat/not? l) (nil? (:literal l))))
                                 (throw (ex-info (str "Invalid nil literal in clause at index " idx)
                                                 {:index idx :clause item :literal l}))))
                  all-plain?
                  (if (vector? item)
                    (let [n (count item)]
                      (loop [i 0]
                        (if (clojure.core/< i n)
                          (let [l (nth item i)]
                            (check-nil! l)
                            (if (plain-literal? l)
                              (recur (inc i))
                              (do (loop [j (inc i)]
                                    (when (clojure.core/< j n)
                                      (check-nil! (nth item j))
                                      (recur (inc j))))
                                  false)))
                          true)))
                    (loop [ls (seq item)]
                      (if ls
                        (let [l (first ls)]
                          (check-nil! l)
                          (if (plain-literal? l)
                            (recur (next ls))
                            (do (doseq [rem-l (next ls)] (check-nil! rem-l))
                                false)))
                        true)))]
              (if all-plain?
                (do
                  (if (vector? item)
                    (let [n (count item)]
                      (dotimes [i n]
                        (let [l (nth item i)
                              v (if (sat/not? l) (:literal l) l)]
                          (when-not (and (instance? clojure.lang.IRecord v) (sat/internal-lit? v))
                            (vswap! ub-vol conj! v)))))
                    (doseq [l item]
                      (let [v (if (sat/not? l) (:literal l) l)]
                        (when-not (and (instance? clojure.lang.IRecord v) (sat/internal-lit? v))
                          (vswap! ub-vol conj! v)))))
                  (emit-clause! ctx item))
                (post-formula (apply sat/OR item) ctx :pos))))

            :else
            (post-formula item ctx :pos)))
        (recur (next xs) (inc idx))))))

(defn compile-symbolic-pb
  "Experimental. Compile a collection of symbolic CNF clauses, cardinality constraints,
   PBConstraints, and/or rolling-stones.sat formulas via polarity-aware post/reify.
   When :formula-mode? is true, top-level vectors are treated as symbolic variables
   (unit assertions) rather than CNF clauses."
  ([items] (compile-symbolic-pb items nil))
  ([items {:keys [formula-mode?]}]
   (let [ctx (make-compile-ctx)]
     (post-symbolic-items! ctx items formula-mode?)
     (finalize-ctx ctx))))

(defn- compile-symbolic-objective [ctx obj-spec]
  (when obj-spec
    (let [compiled-terms
          (reduce
            (fn [acc [coeff expr]]
              (let [c (->num coeff)
                    l (reify-formula expr ctx :both)]
                (cond
                  (zero? c) acc
                  (true? l) (update acc :offset +' c)
                  (false? l) acc
                  :else (update acc :terms conj [c l]))))
            {:terms [] :offset (->num (or (:offset obj-spec) 0))}
            (:terms obj-spec))]
      (assoc obj-spec
             :terms (:terms compiled-terms)
             :offset (:offset compiled-terms)))))

(defn- filter-user-model [raw-model vars sym->int]
  (let [true-vars (into #{} (filter pos?) raw-model)]
    (into []
          (comp (remove aux-var?)
                (map (fn [v]
                       (if (contains? true-vars (int (sym->int v)))
                         v
                         (sat/! v)))))
          vars)))

(defn- normalize-symbolic-items [items formula-mode?]
  (if (or (sat/labeled? items) (symbolic-pb-item? items)
          (and formula-mode? (not (sequential? items))))
    [items]
    items))

(defn- symbolic-compile [items opts]
  (let [ctx (make-int-compile-ctx)
        _ (doseq [v (::session/background-bools opts)] (record-user-bool! ctx v))
        _ (post-symbolic-items! ctx items (:formula-mode? opts))
        obj (compile-symbolic-objective ctx (parse-objective-opt opts))
        mapped (finalize-int-ir ctx obj)]
    (assoc mapped :unsat? (:unsat? (:ir mapped)))))

(defn- symbolic-core-switch [compiled {:keys [formula-mode?]}]
  (fn [form]
    (if (and (not formula-mode?) (or (sequential? form) (set? form)))
      (cond
        (empty? form) {:assume false}
        (nil? (next form)) (session/formula-switch compiled (first form))
        :else (let [gate (Object.)]
                {:assume gate :post [(into [(sat/! gate)] form)]}))
      (session/formula-switch compiled form))))

(def ^:private symbolic-adapter
  {:items (fn [items opts] (normalize-symbolic-items items (:formula-mode? opts)))
   :core-switch symbolic-core-switch
   :compile symbolic-compile
   :variables (constantly nil)
   :literal-key (fn [l] (if (sat/not? l) (:literal l) l))
   :validate session/validate-bool!
   :translate session/bool-lits
   :decode (fn [{:keys [vars sym->int]} model] (filter-user-model model vars sym->int))
   :as-map (fn [solution]
             (into {} (map #(if (sat/not? %) [(:literal %) false] [% true])) solution))})

(defn backbone-symbolic-pb
  "Return the symbolic literals shared by every solution, or nil on infeasibility
   or timeout. Set :formula-mode? true for formulas instead of CNF clauses."
  ([items] (backbone-symbolic-pb items nil))
  ([items opts] (backbone-model symbolic-adapter items (normalize-opts opts))))

(defn solve-symbolic-pb
  "Solve symbolic CNF clauses, cardinality constraints, PBConstraints, and
   rolling-stones.sat formulas (including nested/reified cardinality and PB).
   Optional opts map supports :timeout, :timeout-on-conflicts, :timeout-atom,
   :minimize, :maximize, :allow-suboptimal?, :opt-strategy, :formula-mode?, :solver-fn, :strategy.
   `:minimize` and `:maximize` accept a weighted map `{lit weight}`, a sequence of
   `[weight lit]` pairs, or `{:terms ... :offset n}`.
   Use :return :solution-report for status, solution, objective and statistics.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Returns vector of symbolic literals with stats metadata, or nil if UNSAT/timeout."
  ([items] (solve-symbolic-pb items nil))
  ([items opts]
   (solve-model symbolic-adapter items (normalize-opts opts))))

(defn solutions-symbolic-pb
  "Return a lazy sequence of distinct solutions to symbolic CNF/PB/cardinality/formula
   constraints. :distinct-by selects which user variables distinguish solutions.
   Each result still contains all user variables.
   When :minimize or :maximize is specified (accepting a weighted map `{lit weight}`,
   a sequence of `[weight lit]` pairs, or `{:terms ... :offset n}`), lazily enumerates
   all distinct optimal solutions."
  ([items] (solutions-symbolic-pb items nil))
  ([items opts]
   (let [opts (normalize-opts opts)
         _ (session/validate-enumeration! items opts)
         formula-mode? (:formula-mode? opts)
         items (normalize-symbolic-items items formula-mode?)
         ctx (make-int-compile-ctx)
         _ (post-symbolic-items! ctx items formula-mode?)
         obj-spec (compile-symbolic-objective ctx (parse-objective-opt opts))
         {:keys [ir vars sym->int int-obj user-bools]} (finalize-int-ir ctx obj-spec)
         block-keys (solution-keys (:distinct-by opts) user-bools)
         user-var-ids (when-not (:unsat? ir)
                        (keep sym->int block-keys))]
     (map (fn [res]
            (with-meta (filter-user-model (:model res) vars sym->int)
                       (:stats res)))
          (solutions-ir ir (assoc opts
                                  :objective int-obj
                                  :block-vars user-var-ids))))))
