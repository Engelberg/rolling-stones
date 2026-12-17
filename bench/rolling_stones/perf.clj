(ns rolling-stones.perf
  "Standalone performance benchmark suite for rolling-stones 2.0.
   Measures compilation and search time separately along with deterministic
   encoding metrics (SAT vars, clauses, PB constraints, conflicts, lazy rounds).

   Usage (from repo root, with src and bench on classpath):
     clojure.main -m rolling-stones.perf               ; run all benchmarks
     clojure.main -m rolling-stones.perf --runs 3      ; median of 3 measured runs
     clojure.main -m rolling-stones.perf --edn         ; also emit EDN summary
     clojure.main -m rolling-stones.perf raw-cnf-159k  ; filter by benchmark name(s)"
  (:require [rolling-stones.core :as sat :refer [! NOT OR IMP exactly]]
            [rolling-stones.fd :as fd]
            [rolling-stones.pb :as pb]
            [rolling-stones.puzzle-benchmarks :as puzzles]))

;; ---------------------------------------------------------------------------
;; Timing & Measurement Harness
;; ---------------------------------------------------------------------------

(defn- ms-since ^double [^long t0]
  (/ (double (- (System/nanoTime) t0)) 1e6))

(defn- median [xs]
  (let [s (vec (sort xs))
        n (count s)
        mid (quot n 2)]
    (if (odd? n)
      (nth s mid)
      (/ (+ (nth s (dec mid)) (nth s mid)) 2.0))))

(defn- measure-sat [compile-model verify-fn]
  (let [t0 (System/nanoTime)
        {:keys [ir int->lit]} (compile-model)
        compile-ms (ms-since t0)
        t1 (System/nanoTime)
        res (pb/solve-ir ir)
        search-ms (ms-since t1)]
    (when-not (:model res)
      (throw (ex-info "Benchmark unexpectedly returned nil" {:ir-stats (pb/ir-stats ir)})))
    (when verify-fn
      (let [positive (filter pos? (:model res))
            chosen (if int->lit
                     (into #{} (comp (map int->lit) (remove sat/temporary?)) positive)
                     (set positive))]
        (when-not (verify-fn chosen)
          (throw (ex-info "Benchmark verification failed" {:stats (:stats res)})))))
    (let [st (:stats res)]
      {:compile-ms      compile-ms
       :search-ms       search-ms
       :total-ms        (+ compile-ms search-ms)
       :solver          (:solver st)
       :sat-vars        (:sat-vars st)
       :clauses         (:clauses st)
       :card-constraints (or (:card-constraints st) 0)
       :pb-constraints  (:pb-constraints st)
       :conflicts       (or (:conflicts st) 0)
       :lazy-cut-rounds (or (:lazy-cut-rounds st) 0)
       :objective       (:objective st)})))

(defn- measure-fd
  "Compile and solve an FD model with separate compile/search timings."
  [constraints opts verify-fn]
  (let [norm-opts (#'fd/normalize-fd-opts opts)
        t0 (System/nanoTime)
        compiled (#'fd/compile-fd-problem constraints norm-opts)
        compile-ms (ms-since t0)]
    (when (:unsat? compiled)
      (throw (ex-info "Benchmark proved UNSAT during compilation" {})))
    (let [ir (:ir compiled)
          solve-opts (cond-> (assoc norm-opts :objective (:int-obj compiled))
                       (:sat-opt compiled)
                       (assoc :sat-opt (:sat-opt compiled))
                       (:lazy-cuts-fn compiled)
                       (assoc :lazy-cuts-fn (:lazy-cuts-fn compiled)))
          t1 (System/nanoTime)
          res (pb/solve-ir ir solve-opts)
          search-ms (ms-since t1)]
      (when-not res
        (throw (ex-info "Benchmark unexpectedly returned nil" {})))
      (let [sol (#'fd/attach-solution-meta compiled
                                           (#'fd/decode-solution-map compiled (:model res))
                                           (:stats res))
            st (meta sol)]
        (when verify-fn
          (when-not (verify-fn sol)
            (throw (ex-info "Benchmark verification failed" {:stats st}))))
        {:compile-ms      compile-ms
         :search-ms       search-ms
         :total-ms        (+ compile-ms search-ms)
         :solver          (:solver st)
         :sat-vars        (:sat-vars st)
         :clauses         (:clauses st)
         :card-constraints (or (:card-constraints st) 0)
         :pb-constraints  (:pb-constraints st)
         :conflicts       (or (:conflicts st) 0)
         :lazy-cut-rounds (or (:lazy-cut-rounds st) 0)
         :objective       (:objective st)}))))

;; ---------------------------------------------------------------------------
;; 1. Large raw CNF (159k ternary clauses, symbolic and integer inputs)
;; ---------------------------------------------------------------------------

(defn- make-raw-cnf-159k
  ([] (make-raw-cnf-159k (vec (for [r (range 15) c (range 15) k (range 15)] [:cell r c k])) !))
  ([vars negate]
   (let [n (count vars)]
     (vec (for [i (range 159000)]
            [(negate (vars (mod i n)))
             (vars (mod (+ i 1) n))
             (negate (vars (mod (+ i 7) n)))])))))

(defn- bench-raw-cnf-159k []
  (let [clauses (make-raw-cnf-159k)]
    (fn []
      (measure-sat #(-> clauses pb/compile-symbolic-pb pb/compiled->int-ir) nil))))

(defn- measure-integer-cnf [clauses verify-fn]
  (measure-sat (fn [] {:ir (#'pb/integer-items->ir clauses {})}) verify-fn))

(defn- bench-integer-cnf-159k []
  (let [clauses (make-raw-cnf-159k (vec (range 1 3376)) -)]
    (fn []
      (measure-integer-cnf clauses nil))))

;; ---------------------------------------------------------------------------
;; 2. Flow Free (10x10, 9 colors — explicit levels vs fd/acyclic)
;; ---------------------------------------------------------------------------

(def ^:private flow-10x10-grid
  [".........B"
   ".........."
   "........A."
   ".........."
   "A...F....G"
   "H..E......"
   ".........."
   "....IED..."
   ".CDF..ICB."
   "....HG...."])

(defn- parse-flow-puzzle [rows]
  (let [R (count rows)
        C (count (first rows))
        cells (vec (for [r (range R) c (range C)] [r c]))
        cell-set (set cells)
        ch (fn [[r c]] (.charAt ^String (nth rows r) (int c)))
        nbrs (fn [[r c]]
               (filterv cell-set [[(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))
        by-color (group-by ch (filter #(not= \. (ch %)) cells))
        colors (vec (sort (keys by-color)))
        src (into #{} (map (fn [k] (first (get by-color k)))) colors)
        snk (into #{} (map (fn [k] (second (get by-color k)))) colors)]
    {:R R :C C :cells cells :nbrs nbrs :colors colors :ch ch :src src :snk snk}))

(defn- flow-x [p k] [:x p k])
(defn- flow-d [p q] [:d p q])
(defn- flow-lvl [p] [:lvl p])

(defn- flow-base-constraints
  "Shared Flow Free constraints: color assignment, endpoint clues, flow propagation,
   degree constraints, 2-cycle exclusion, and optional no-2x2-block pruning."
  [{:keys [R C cells nbrs colors ch src snk]} {:keys [no-2x2?]}]
  (concat
    ;; colors
    (for [p cells] (exactly 1 (map #(flow-x p %) colors)))
    (for [p cells :when (not= \. (ch p))] (flow-x p (ch p)))
    (for [p cells q (nbrs p) k colors]
      (OR (NOT (flow-d p q)) (NOT (flow-x p k)) (flow-x q k)))
    ;; degrees
    (for [p cells
          c [(exactly (if (src p) 0 1) (map #(flow-d % p) (nbrs p)))
             (exactly (if (snk p) 0 1) (map #(flow-d p %) (nbrs p)))]]
      c)
    ;; direct 2-cycle exclusion
    (for [p cells
          q (nbrs p)
          :when (neg? (compare p q))]
      (OR (NOT (flow-d p q)) (NOT (flow-d q p))))
    ;; optional no 2x2 monochromatic block
    (when no-2x2?
      (for [r (range (dec R))
            c (range (dec C))
            k colors]
        (OR (NOT (flow-x [r c] k))
            (NOT (flow-x [r (inc c)] k))
            (NOT (flow-x [(inc r) c] k))
            (NOT (flow-x [(inc r) (inc c)] k)))))))

(defn- flow-model-levels
  "Flow Free model using strictly increasing integer levels to prevent cycles."
  [pz opts]
  (let [{:keys [cells nbrs src]} pz
        N (count cells)]
    (vec
      (concat
        (flow-base-constraints pz opts)
        (for [p cells]
          (if (src p) (fd/in (flow-lvl p) 0 0) (fd/in (flow-lvl p) 1 (dec N))))
        (for [p cells q (nbrs p)]
          (IMP (flow-d p q) (fd/< (flow-lvl p) (flow-lvl q))))))))

(defn- flow-model-acyclic
  "Flow Free model using directed fd/acyclic over the flow edges."
  [pz opts]
  (let [{:keys [cells nbrs]} pz
        dir-edges (vec (for [p cells q (nbrs p)] [p q]))]
    (vec
      (conj (vec (flow-base-constraints pz opts))
            (fd/acyclic dir-edges {:directed true
                                   :spanning true
                                   :node-var-fn (fn [p] [:n p])
                                   :edge-var-fn (fn [[p q]] (flow-d p q))})))))

(defn- verify-flow-solution [pz sol]
  (let [{:keys [cells nbrs colors ch src snk]} pz
        color-of (into {} (for [p cells]
                            [p (first (filter #(true? (get sol (flow-x p %))) colors))]))
        next-of (into {} (for [p cells :when (not (snk p))]
                           [p (first (filter #(true? (get sol (flow-d p %))) (nbrs p)))]))]
    (and (= (count cells) (count (filter some? (vals color-of))))
         (every? (fn [s]
                   (let [k (ch s)]
                     (loop [cur s seen #{s}]
                       (cond
                         (not= (color-of cur) k) false
                         (snk cur) true
                         :else
                         (let [nxt (next-of cur)]
                           (and nxt
                                (not (contains? seen nxt))
                                (recur nxt (conj seen nxt))))))))
                 src))))

(defn- bench-flow-10x10-levels []
  (let [pz (parse-flow-puzzle flow-10x10-grid)
        model (flow-model-levels pz {:no-2x2? true})]
    (fn []
      (measure-fd model nil #(verify-flow-solution pz %)))))

(defn- bench-flow-10x10-acyclic []
  (let [pz (parse-flow-puzzle flow-10x10-grid)
        model (flow-model-acyclic pz {:no-2x2? true})]
    (fn []
      (measure-fd model nil #(verify-flow-solution pz %)))))

;; ---------------------------------------------------------------------------
;; 3. Sparse 180-node Grid Acyclicity (fd/acyclic :auto lazy cycle cuts)
;; ---------------------------------------------------------------------------

(defn- make-grid-12x15-acyclic []
  (let [R 12 C 15
        cells (vec (for [r (range R) c (range C)] [r c]))
        cell-set (set cells)
        nbrs (fn [[r c]]
               (filterv cell-set [[(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))
        dir-edges (vec (for [p cells q (nbrs p)] [p q]))
        src #{[0 0] [4 0] [8 0]}
        snk #{[3 14] [7 14] [11 14]}
        c (fd/acyclic dir-edges {:directed true
                                 :spanning true
                                 :node-var-fn (fn [p] [:n p])
                                 :edge-var-fn (fn [[p q]] [:e p q])})]
    (vec
      (concat
        [c]
        (for [p cells]
          (exactly (if (src p) 0 1) (map (fn [q] [:e q p]) (nbrs p))))
        (for [p cells]
          (exactly (if (snk p) 0 1) (map (fn [q] [:e p q]) (nbrs p))))
        (for [p cells q (nbrs p) :when (neg? (compare p q))]
          (OR (NOT [:e p q]) (NOT [:e q p])))))))

(defn- bench-grid-180-acyclic-auto []
  (let [model (make-grid-12x15-acyclic)]
    (fn []
      (measure-fd model nil (fn [sol] (= 177 (count (:edges (fd/subgraph sol)))))))))

;; ---------------------------------------------------------------------------
;; 4. Hard 9x9 Sudoku (21-clue puzzle)
;; ---------------------------------------------------------------------------

(def ^:private hard-sudoku
  '[[- - -   - - -   - - -]
    [- - -   - - 3   - 8 5]
    [- - 1   - 2 -   - - -]
    [- - -   5 - 7   - - -]
    [- - 4   - - -   1 - -]
    [- 9 -   - - -   - - -]
    [5 - -   - - -   - 7 3]
    [- - 2   - 1 -   - - -]
    [- - -   - 4 -   - - 9]])

(defn- bench-sudoku-9x9-hard []
  (let [model (vec
                (concat
                  [(fd/in-all (for [i (range 9) j (range 9)] [:cell i j]) 1 9)]
                  (for [i (range 9)] (fd/all-different (for [j (range 9)] [:cell i j])))
                  (for [j (range 9)] (fd/all-different (for [i (range 9)] [:cell i j])))
                  (for [x (range 3) y (range 3)]
                    (fd/all-different (for [i (range (* x 3) (* (inc x) 3))
                                            j (range (* y 3) (* (inc y) 3))]
                                        [:cell i j])))
                  (for [i (range 9) j (range 9)
                        :let [v (get-in hard-sudoku [i j])]
                        :when (integer? v)]
                    (fd/= [:cell i j] v))))]
    (fn []
      (measure-fd model nil
                  (fn [sol]
                    (and (every? #(= (set (range 1 10))
                                     (set (for [j (range 9)] (sol [:cell % j]))))
                                 (range 9))
                         (every? #(= (set (range 1 10))
                                     (set (for [i (range 9)] (sol [:cell i %]))))
                                 (range 9))))))))

;; ---------------------------------------------------------------------------
;; 5. Graph Connectivity / HCP / Spanning Tree (large lazy CEGAR)
;; ---------------------------------------------------------------------------

(defn- bench-hcp-14x14 []
  (let [R 14 C 14
        edges (vec (concat (for [r (range R) c (range (dec C))] [[r c] [r (inc c)]])
                           (for [r (range (dec R)) c (range C)] [[r c] [(inc r) c]])))
        model [(fd/hcp edges {:spanning true})]]
    (fn []
      (measure-fd model nil
                  (fn [sol]
                    (let [sg (fd/subgraph sol)]
                      (and (= (* R C) (count (:nodes sg)))
                           (= (* R C) (count (:edges sg))))))))))

(defn- bench-tree-200 []
  (let [n 200
        edges (vec (concat (for [i (range (dec n))] [i (inc i)])
                           (for [i (range 0 (- n 3) 3)] [i (+ i 3)])))
        model [(fd/tree edges {:spanning true})]]
    (fn []
      (measure-fd model nil
                  (fn [sol]
                    (let [sg (fd/subgraph sol)]
                      (and (= n (count (:nodes sg)))
                           (= (dec n) (count (:edges sg))))))))))

;; ---------------------------------------------------------------------------
;; 6. Scheduling (4x4 Job-Shop disjunctive + long-horizon cumulative)
;; ---------------------------------------------------------------------------

(defn- bench-sched-jobshop-4x4 []
  ;; 4 jobs x 4 machines = 16 operations, minimizing makespan via pure-SAT order opt
  (let [jobs [[[0 3] [1 2] [2 4] [3 2]]
              [[1 4] [2 3] [3 2] [0 3]]
              [[2 2] [0 4] [3 3] [1 2]]
              [[3 3] [1 3] [0 2] [2 4]]]
        n-jobs (count jobs)
        n-ops (count (first jobs))
        horizon (reduce + (for [j jobs [_ d] j] d))
        op-var (fn [j o] [:s j o])
        by-machine (group-by (fn [[_ _ m _]] m)
                             (for [j (range n-jobs)
                                   o (range n-ops)
                                   :let [[m d] (get-in jobs [j o])]]
                               [j o m d]))
        model (vec
                (concat
                  (for [j (range n-jobs) o (range n-ops)
                        :let [[_ d] (get-in jobs [j o])]]
                    (fd/in (op-var j o) 0 (- horizon d)))
                  [(fd/in :makespan 0 horizon)]
                  ;; Intra-job precedence + makespan bound
                  (for [j (range n-jobs) o (range (dec n-ops))
                        :let [[_ d] (get-in jobs [j o])]]
                    (fd/<= (fd/+ (op-var j o) d) (op-var j (inc o))))
                  (for [j (range n-jobs)
                        :let [last-o (dec n-ops)
                              [_ d] (get-in jobs [j last-o])]]
                    (fd/<= (fd/+ (op-var j last-o) d) :makespan))
                  ;; Per-machine disjunctive constraints
                  (for [[_ ops] by-machine]
                    (fd/disjunctive (mapv (fn [[j o _ _]] (op-var j o)) ops)
                                    (mapv (fn [[_ _ _ d]] d) ops)))))]
    (fn []
      (measure-fd model {:minimize :makespan}
                  (fn [sol]
                    (let [ms (:makespan sol)]
                      (and (true? (:optimal? (meta sol)))
                           (every? (fn [j]
                                     (let [last-o (dec n-ops)
                                           [_ d] (get-in jobs [j last-o])]
                                       (<= (+ (sol (op-var j last-o)) d) ms)))
                                   (range n-jobs)))))))))

(defn- bench-sched-cumulative-long []
  ;; Horizon > 1000 triggers O(n^2) event-point cumulative decomposition
  (let [n 8
        durs [300 400 250 350 500 200 450 300]
        reqs [2 3 2 1 3 2 2 1]
        cap 4
        starts (mapv #(keyword (str "t" %)) (range n))
        max-t 2000
        model (vec
                (concat
                  (for [i (range n)] (fd/in (starts i) 0 (- max-t (durs i))))
                  [(fd/in :end 0 max-t)
                   (fd/cumulative starts durs reqs cap)]
                  ;; Pairwise precedence chains
                  (for [i [0 2 4 6]]
                    (fd/<= (fd/+ (starts i) (durs i)) (starts (inc i))))
                  (for [i (range n)] (fd/<= (fd/+ (starts i) (durs i)) :end))))]
    (fn []
      (measure-fd model {:minimize :end}
                  (fn [sol]
                    (let [e (:end sol)]
                      (and (true? (:optimal? (meta sol)))
                           (every? #(<= (+ (sol (starts %)) (durs %)) e) (range n)))))))))

;; ---------------------------------------------------------------------------
;; 7. Optimization (Weighted PB binary optimization)
;; ---------------------------------------------------------------------------

(defn- bench-opt-pb-knapsack []
  (let [n 22
        weights (mapv #(+ 17 (mod (* % 31) 83)) (range n))
        values  (mapv #(+ 100 (mod (* % 97) 900)) (range n))
        cap (quot (reduce + weights) 2)
        items (mapv #(keyword (str "item" %)) (range n))
        model [(fd/bool-all items)
               (fd/<= (fd/scalar-product weights items) cap)]
        obj (fd/scalar-product values items)]
    (fn []
      (measure-fd model {:maximize obj}
                  (fn [sol]
                    (let [w (reduce + (for [i (range n) :when (true? (sol (items i)))] (weights i)))
                          v (reduce + (for [i (range n) :when (true? (sol (items i)))] (values i)))]
                      (and (<= w cap)
                           (= v (:objective (meta sol)))
                           (true? (:optimal? (meta sol))))))))))

;; ---------------------------------------------------------------------------
;; 8. Puzzle models. Construct each instance once, outside the timed region.
;; ---------------------------------------------------------------------------

(defn- puzzle-builder [kind build]
  (fn []
    (let [{:keys [model verify]} (build)]
      (case kind
        :integer (fn [] (measure-integer-cnf model verify))
        :formula (fn [] (measure-sat #(#'pb/symbolic-compile model {:formula-mode? true}) verify))
        :fd      (fn [] (measure-fd model nil verify))))))

;; ---------------------------------------------------------------------------
;; Suite Registry & CLI Runner
;; ---------------------------------------------------------------------------

(def benchmarks
  [{:name "raw-cnf-159k"          :builder bench-raw-cnf-159k}
   {:name "integer-cnf-159k"      :builder bench-integer-cnf-159k}
   {:name "flow-10x10-levels"     :builder bench-flow-10x10-levels}
   {:name "flow-10x10-acyclic"    :builder bench-flow-10x10-acyclic}
   {:name "grid-180-acyclic-auto" :builder bench-grid-180-acyclic-auto}
   {:name "sudoku-9x9-hard"       :builder bench-sudoku-9x9-hard}
   {:name "hcp-14x14-lazy"        :builder bench-hcp-14x14}
   {:name "tree-200-lazy"         :builder bench-tree-200}
   {:name "sched-jobshop-4x4"     :builder bench-sched-jobshop-4x4}
   {:name "sched-cumulative-long" :builder bench-sched-cumulative-long}
   {:name "opt-pb-knapsack-22"    :builder bench-opt-pb-knapsack}
   {:name "dominosa-13x14"        :builder (puzzle-builder :integer puzzles/dominosa)}
   {:name "lights-out-6x10"       :builder (puzzle-builder :formula puzzles/lights-out)}
   {:name "nonogram-15x15"        :builder (puzzle-builder :fd puzzles/nonogram)}
   {:name "mastermind-8x6"        :builder (puzzle-builder :fd puzzles/mastermind)}
   {:name "binairo-12x12"         :builder (puzzle-builder :fd puzzles/binairo)}])

(defn run-benchmark [{:keys [name builder]} runs]
  (let [f (builder)
        ;; 1 warmup run to JIT-compile hot paths
        _ (f)
        samples (vec (repeatedly runs f))
        last-s (peek samples)]
    (assoc last-s
           :name name
           :runs runs
           :compile-ms (median (map :compile-ms samples))
           :search-ms  (median (map :search-ms samples))
           :total-ms   (median (map :total-ms samples)))))

(defn- print-table-header []
  (println (format "%-22s %9s %9s %9s %7s %8s %9s %6s %5s %9s %6s"
                   "Benchmark" "Compile" "Search" "Total" "Solver"
                   "SATVars" "Clauses" "Cards" "PBs" "Conflicts" "Rounds"))
  (println (apply str (repeat 111 "-")))
  (flush))

(defn- print-table-row [{:keys [name compile-ms search-ms total-ms solver sat-vars clauses
                                card-constraints pb-constraints conflicts lazy-cut-rounds]}]
  (println (format "%-22s %7.1fms %7.1fms %7.1fms %7s %8d %9d %6d %5d %9d %6d"
                   name
                   (double compile-ms)
                   (double search-ms)
                   (double total-ms)
                   (clojure.core/name (or solver :?))
                   (long (or sat-vars 0))
                   (long (or clauses 0))
                   (long (or card-constraints 0))
                   (long (or pb-constraints 0))
                   (long (or conflicts 0))
                   (long (or lazy-cut-rounds 0))))
  (flush))

(defn- parse-args [args]
  (loop [xs (seq args)
         opts {:runs 1 :edn? false :filters []}]
    (if-not xs
      opts
      (let [a (first xs)]
        (cond
          (= a "--edn")  (recur (next xs) (assoc opts :edn? true))
          (= a "--runs") (recur (nnext xs) (assoc opts :runs (Long/parseLong (second xs))))
          :else          (recur (next xs) (update opts :filters conj a)))))))

(defn -main [& args]
  (let [{:keys [runs edn? filters]} (parse-args args)
        selected (if (seq filters)
                   (let [fset (set filters)]
                     (filterv #(contains? fset (:name %)) benchmarks))
                   benchmarks)]
    (when (empty? selected)
      (binding [*out* *err*]
        (println "No matching benchmarks. Available:" (mapv :name benchmarks)))
      (System/exit 1))
    (println (format "rolling-stones 2.0 benchmark suite (Clojure %s, Java %s, median of %d run%s)"
                     (clojure-version) (System/getProperty "java.version")
                     runs (if (= runs 1) "" "s")))
    (println)
    (print-table-header)
    (let [results (mapv (fn [b]
                          (let [r (run-benchmark b runs)]
                            (print-table-row r)
                            r))
                        selected)]
      (when edn?
        (println)
        (prn results)))))
