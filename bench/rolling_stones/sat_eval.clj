(ns rolling-stones.sat-eval
  "Broad, multi-category SAT/Card/PB/Opt/Incremental benchmark harness for evaluating
   solver engines against Sat4j with strict verification and holdout discipline.

   Usage:
     clojure.main -m rolling-stones.sat-eval [--suite dev|holdout|all|quick]
                                             [--solver sat4j|neon|both]
                                             [--threads 1|auto|N]
                                             [--timeout-ms 20000]
                                             [--runs 1]
                                             [--filter name1,name2]"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [rolling-stones.core :as sat :refer [! NOT OR AND IMP IFF XOR at-most at-least exactly]]
            [rolling-stones.bv :as bv]
            [rolling-stones.fd :as fd]
            [rolling-stones.pb :as pb]
            [rolling-stones.puzzle-benchmarks :as pz]
            [plethora-of-puzzles.benchmarks.bibd :as bibd]
            [plethora-of-puzzles.benchmarks.golomb-ruler :as golomb]
            [plethora-of-puzzles.benchmarks.graph-coloring :as gcol]
            [plethora-of-puzzles.benchmarks.job-shop :as jssp-bench]
            [plethora-of-puzzles.benchmarks.nurse-rostering :as nurse]
            [plethora-of-puzzles.benchmarks.packing :as packing]
            [plethora-of-puzzles.benchmarks.rcpsp :as rcpsp]
            [plethora-of-puzzles.benchmarks.tsp :as tsp]
            [plethora-of-puzzles.formats.dimacs :as dimacs-col]
            [plethora-of-puzzles.formats.jssp :as jssp-fmt]
            [plethora-of-puzzles.formats.psplib :as psplib]
            [plethora-of-puzzles.formats.tsplib :as tsplib]
            [plethora-of-puzzles.puzzles.bv-crypto :as bvc]
            [plethora-of-puzzles.puzzles.knights-tour :as kt]
            [plethora-of-puzzles.puzzles.lights-out :as lo]
            [plethora-of-puzzles.puzzles.sudoku :as sdk]))

;; ---------------------------------------------------------------------------
;; DIMACS CNF reader & verifier
;; ---------------------------------------------------------------------------

(def ^:private dimacs-dir "target/tmp/cdcl/satlib-pilot")

(defn parse-dimacs [path]
  (with-open [r (io/reader path)]
    (let [clauses (transient [])
          max-v (volatile! 0)
          declared-vars (volatile! nil)
          declared-clauses (volatile! nil)
          finish (fn [cur]
                   (let [rem (persistent! cur)
                         cl-vec (persistent! (if (seq rem) (conj! clauses rem) clauses))
                         dv @declared-vars
                         dc @declared-clauses
                         mv @max-v]
                     (when (and (some? dv) (> mv dv))
                       (throw (ex-info (str "DIMACS literal variable " mv " exceeds declared num-vars " dv)
                                       {:path (str path) :max-var mv :declared-vars dv})))
                     (when (and (some? dc) (not= (count cl-vec) dc))
                       (throw (ex-info (str "DIMACS clause count " (count cl-vec) " does not match declared " dc)
                                       {:path (str path) :clause-count (count cl-vec) :declared-clauses dc})))
                     {:num-vars (if (some? dv) dv mv)
                      :clauses cl-vec}))]
      (loop [lines (line-seq r) cur (transient [])]
        (if-not lines
          (finish cur)
          (let [line (str/trim (first lines))]
            (cond
              (or (empty? line) (.startsWith line "c"))
              (recur (next lines) cur)

              (.startsWith line "p")
              (let [[_ fmt v-str c-str] (str/split line #"\s+")]
                (when-not (and (= fmt "cnf") v-str c-str)
                  (throw (ex-info (str "Invalid DIMACS problem line: " line) {:path (str path) :line line})))
                (vreset! declared-vars (Integer/parseInt v-str))
                (vreset! declared-clauses (Integer/parseInt c-str))
                (recur (next lines) cur))

              (.startsWith line "%")
              (finish cur)

              :else
              (let [next-cur
                    (reduce (fn [c tok]
                              (let [n (Long/parseLong tok)]
                                (if (zero? n)
                                  (do (conj! clauses (persistent! c))
                                      (transient []))
                                  (do
                                    (when (or (< n (- Integer/MAX_VALUE)) (> n Integer/MAX_VALUE))
                                      (throw (ex-info (str "DIMACS literal out of valid 32-bit signed range: " n)
                                                      {:path (str path) :literal n})))
                                    (let [ni (int n)
                                          a (Math/abs ni)]
                                      (when (> a @max-v) (vreset! max-v a))
                                      (conj! c ni))))))
                            cur
                            (str/split line #"\s+"))]
                (recur (next lines) next-cur)))))))))

(defn- valid-dimacs-lit? [lit num-vars]
  (and (integer? lit)
       (not (zero? lit))
       (>= lit (- Integer/MAX_VALUE))
       (<= lit Integer/MAX_VALUE)
       (or (nil? num-vars)
           (<= (Math/abs (long lit)) (long num-vars)))))

(defn verify-cnf-model
  "Verify that `model` is a consistent assignment (no 0, no contradictory v and -v, all valid
   32-bit DIMACS IDs within 1..num-vars when supplied) and satisfies every clause in `clauses`
   via an explicitly supplied literal. When `num-vars` is provided, also requires every variable
   1..num-vars to be assigned and every clause literal to fall in 1..num-vars."
  ([clauses model] (verify-cnf-model clauses model nil))
  ([clauses model num-vars]
   (let [assigned (reduce (fn [m lit]
                            (if-not (valid-dimacs-lit? lit num-vars)
                              (reduced ::invalid)
                              (let [li (int lit)
                                    v (Math/abs li)
                                    sign (pos? li)
                                    prev (get m v)]
                                (if (and (some? prev) (not= prev sign))
                                  (reduced ::invalid)
                                  (assoc m v sign)))))
                          {}
                          model)]
     (and (not= assigned ::invalid)
          (or (nil? num-vars)
              (every? #(contains? assigned %) (range 1 (inc (int num-vars)))))
          (every? (fn [cl]
                    (and (every? #(valid-dimacs-lit? % num-vars) cl)
                         (some (fn [l]
                                 (let [li (int l)
                                       v (Math/abs li)
                                       want (pos? li)
                                       actual (get assigned v)]
                                   (and (some? actual) (= actual want))))
                               cl)))
                  clauses)))))

;; ---------------------------------------------------------------------------
;; Timing & solver dispatch helpers
;; ---------------------------------------------------------------------------

(defn- ms-since ^double [^long t0]
  (/ (double (- (System/nanoTime) t0)) 1e6))

(defn- sat4j-solver-fn [needs-pb?]
  (if needs-pb?
    #(org.sat4j.pb.SolverFactory/newDefault)
    #(org.sat4j.minisat.SolverFactory/newDefault)))

(defn- resolve-neon-factory []
  (try
    (let [cls (Class/forName "rolling_stones.solver.NeonSolver")
          ctor (.getDeclaredConstructor cls (into-array Class []))
          empty-args (into-array Object [])]
      (fn [_needs-pb?]
        (fn [] (.newInstance ctor empty-args))))
    (catch ClassNotFoundException _ nil)))

(def ^:private ^:dynamic *eval-threads* 1)

(defn- make-solver-opts [solver-kind needs-pb? timeout-ms]
  (let [ta (atom false)
        base {:timeout timeout-ms :timeout-atom ta}]
    (case solver-kind
      :sat4j (assoc base :solver-fn (sat4j-solver-fn needs-pb?))
      :neon  (if-let [mk (resolve-neon-factory)]
               (assoc base :solver-fn
                      (fn []
                        (let [s ((mk needs-pb?))]
                          (when (not= *eval-threads* 1)
                            (.setThreads ^rolling_stones.solver.NeonSolver s
                                         (int (pb/resolve-threads *eval-threads*))))
                          s)))
               (throw (ex-info "NeonSolver class not compiled on classpath" {})))
      :default base)))

(defn- eval-ir
  "Benchmark a pre-compiled integer IR so we measure pure search+load time cleanly."
  [ir expected-sat? solver-kind timeout-ms extra-opts verify-model-fn]
  (let [needs-pb? (boolean (or (seq (:pbs ir))
                               (and (:objective extra-opts)
                                    (not (and (:sat-opt extra-opts) (empty? (:pbs ir)))))))
        report-slot (volatile! nil)
        sopts (assoc (merge extra-opts (make-solver-opts solver-kind needs-pb? timeout-ms))
                     ::pb/report-solver report-slot)
        ta (:timeout-atom sopts)
        t0 (System/nanoTime)
        res (pb/solve-ir ir sopts)
        elapsed (ms-since t0)
        timed-out? @ta
        confs (long (or (get-in res [:stats :conflicts])
                        (when-let [s @report-slot]
                          (get (#'pb/stats-map s) :conflicts))
                        0))]
    (cond
      timed-out?
      {:status :timeout :ms elapsed :conflicts confs}

      (nil? res)
      (do
        (when (= expected-sat? true)
          (throw (ex-info "WRONG ANSWER: expected SAT, got UNSAT" {:solver solver-kind})))
        {:status :unsat :ms elapsed :conflicts confs})

      :else
      (do
        (when (= expected-sat? false)
          (throw (ex-info "WRONG ANSWER: expected UNSAT, got SAT" {:solver solver-kind})))
        (when verify-model-fn
          (when-not (verify-model-fn (:model res) res)
            (throw (ex-info "INVALID MODEL returned by solver" {:solver solver-kind}))))
        {:status :sat :ms elapsed
         :conflicts confs
         :objective (:objective res)}))))

;; ---------------------------------------------------------------------------
;; Benchmark builders
;; ---------------------------------------------------------------------------

(defn- dimacs-bench [cat name filename expected-sat?]
  {:category cat
   :name name
   :build (fn []
            (let [path (str dimacs-dir "/" filename)
                  {:keys [num-vars clauses]} (parse-dimacs path)
                  ir {:unsat? false :num-vars num-vars
                      :model-vars (vec (range 1 (inc num-vars)))
                      :clauses clauses :cards [] :pbs []}]
              (fn [solver-kind timeout-ms]
                (eval-ir ir expected-sat? solver-kind timeout-ms {}
                         (fn [m _] (verify-cnf-model clauses m num-vars))))))})

(defn- fd-bench [cat name model opts expected-obj verify-sol-fn]
  {:category cat
   :name name
   :build (fn []
            (let [norm-opts (#'fd/normalize-fd-opts opts)
                  compiled (#'fd/compile-fd-problem model norm-opts)
                  ir (:ir compiled)
                  extra (cond-> (assoc norm-opts :objective (:int-obj compiled))
                          (:sat-opt compiled) (assoc :sat-opt (:sat-opt compiled))
                          (:lazy-cuts-fn compiled) (assoc :lazy-cuts-fn (:lazy-cuts-fn compiled)))]
              (fn [solver-kind timeout-ms]
                (eval-ir ir true solver-kind timeout-ms extra
                         (fn [raw-m res]
                           (let [sol (#'fd/attach-solution-meta
                                      compiled
                                      (#'fd/decode-solution-map compiled raw-m)
                                      (:stats res))]
                             (and (or (nil? expected-obj)
                                      (and (= expected-obj (:objective res))
                                           (true? (:optimal? res))))
                                  (or (nil? verify-sol-fn) (verify-sol-fn sol)))))))))})

(defn- bv-bench [cat name model opts expected-obj verify-sol-fn]
  {:category cat
   :name name
   :build (fn []
            (let [norm-opts (pb/validate-solver-opts! opts)
                  compiled (#'bv/compile-bv-problem model norm-opts)
                  ir (:ir compiled)
                  extra (cond-> (assoc norm-opts :objective (:int-obj compiled))
                          (:sat-opt compiled) (assoc :sat-opt (:sat-opt compiled)))]
              (fn [solver-kind timeout-ms]
                (eval-ir ir true solver-kind timeout-ms extra
                         (fn [raw-m res]
                           (let [sol (#'bv/decode-bv-solution compiled raw-m)]
                             (and (or (nil? expected-obj)
                                      (and (= expected-obj (:objective res))
                                           (true? (:optimal? res))))
                                  (or (nil? verify-sol-fn) (verify-sol-fn sol)))))))))})

(defn- cnf-bench [cat name items opts expected-sat? expected-obj verify-true-fn]
  {:category cat
   :name name
   :build (fn []
            (let [norm-opts (pb/validate-solver-opts! (assoc opts :formula-mode? false))
                  compiled (#'pb/symbolic-compile items norm-opts)
                  ir (:ir compiled)
                  {:keys [vars sym->int int-obj]} compiled
                  extra (cond-> norm-opts int-obj (assoc :objective int-obj))]
              (fn [solver-kind timeout-ms]
                (eval-ir ir expected-sat? solver-kind timeout-ms extra
                         (fn [raw-m res]
                           (let [sol (#'pb/filter-user-model raw-m vars sym->int)
                                 trues (sat/true-symbolic-variables sol)]
                             (and (or (nil? expected-obj)
                                      (and (= expected-obj (:objective res))
                                           (true? (:optimal? res))))
                                  (or (nil? verify-true-fn) (verify-true-fn trues)))))))))})

(defn- formula-bench [cat name model opts expected-sat? expected-obj verify-true-fn]
  {:category cat
   :name name
   :build (fn []
            (let [norm-opts (pb/validate-solver-opts! (assoc opts :formula-mode? true))
                  compiled (#'pb/symbolic-compile model norm-opts)
                  ir (:ir compiled)
                  {:keys [vars sym->int int-obj]} compiled
                  extra (cond-> norm-opts int-obj (assoc :objective int-obj))]
              (fn [solver-kind timeout-ms]
                (eval-ir ir expected-sat? solver-kind timeout-ms extra
                         (fn [raw-m res]
                           (let [sol (#'pb/filter-user-model raw-m vars sym->int)
                                 trues (sat/true-symbolic-variables sol)]
                             (and (or (nil? expected-obj)
                                      (and (= expected-obj (:objective res))
                                           (true? (:optimal? res))))
                                  (or (nil? verify-true-fn) (verify-true-fn trues)))))))))})

;; Synthetic problem generators (clean classic problems, no tuning tricks!)

(defn- php-model [pigeons holes native-card?]
  (let [at-least-one (for [p (range pigeons)]
                       (vec (for [h (range holes)] [:p p h])))
        at-most-one (if native-card?
                      (for [h (range holes)]
                        (at-most 1 (for [p (range pigeons)] [:p p h])))
                      (for [h (range holes) p1 (range pigeons) p2 (range (inc p1) pigeons)]
                        [(! [:p p1 h]) (! [:p p2 h])]))]
    {:clauses (vec (concat at-least-one at-most-one))}))

(defn- nqueens-model [n]
  (let [cell (fn [r c] [:q r c])
        rows (for [r (range n)] (exactly 1 (for [c (range n)] (cell r c))))
        cols (for [c (range n)] (exactly 1 (for [r (range n)] (cell r c))))
        d1   (for [d (range (- 1 n) n)
                   :let [cs (for [r (range n) :let [c (- r d)] :when (<= 0 c (dec n))] (cell r c))]
                   :when (> (count cs) 1)]
               (at-most 1 cs))
        d2   (for [s (range (* 2 n))
                   :let [cs (for [r (range n) :let [c (- s r)] :when (<= 0 c (dec n))] (cell r c))]
                   :when (> (count cs) 1)]
               (at-most 1 cs))]
    (vec (concat rows cols d1 d2))))

(defn- tseitin-grid-xor-model
  "Tseitin parity UNSAT formula on an R x C grid graph (edges = vars, vertices = XOR constraints,
   total charge = odd -> UNSAT!). Classic exponential lower bound for resolution/CDCL, instant for GF(2)."
  [R C]
  (let [edges (vec (concat (for [r (range R) c (range (dec C))] [:h r c])
                           (for [r (range (dec R)) c (range C)] [:v r c])))
        inc-edges (fn [r c]
                    (cond-> []
                      (pos? c) (conj [:h r (dec c)])
                      (< c (dec C)) (conj [:h r c])
                      (pos? r) (conj [:v (dec r) c])
                      (< r (dec R)) (conj [:v r c])))]
    (vec (for [r (range R) c (range C)
               :let [es (inc-edges r c)
                     parity (reduce XOR es)
                     odd-charge? (and (zero? r) (zero? c))]]
           (if odd-charge? parity (! parity))))))

(defn- queen-graph [n]
  (let [nodes (vec (range 1 (inc (* n n))))
        idx (fn [r c] (inc (+ (* r n) c)))
        edges (vec (for [r1 (range n) c1 (range n)
                         r2 (range n) c2 (range n)
                         :let [u (idx r1 c1) v (idx r2 c2)]
                         :when (and (< u v)
                                    (or (= r1 r2) (= c1 c2)
                                        (= (Math/abs (- r1 r2)) (Math/abs (- c1 c2)))))]
                     [u v]))]
    {:nodes nodes :edges edges}))

(defn- knapsack-model [n]
  (let [weights (mapv #(+ 17 (mod (* % 31) 83)) (range n))
        values  (mapv #(+ 100 (mod (* % 97) 900)) (range n))
        cap (quot (reduce + weights) 2)
        items (mapv #(keyword (str "item" %)) (range n))]
    {:model [(fd/bool-all items)
             (fd/<= (fd/scalar-product weights items) cap)]
     :obj (fd/scalar-product values items)
     :weights weights :values values :cap cap :items items}))

(defn- random-lights-out-board [R C seed]
  (let [rng (java.util.Random. seed)
        presses (set (for [r (range R) c (range C) :when (.nextBoolean rng)] [r c]))]
    (mapv (fn [r]
            (mapv (fn [c]
                    (let [cnt (count (filter presses [[r c] [(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))]
                      (mod cnt 2)))
                  (range C)))
          (range R))))

(defn- verify-lights-out [board trues]
  (let [R (count board) C (count (first board))]
    (every? true?
            (for [r (range R) c (range C)]
              (let [cnt (count (filter #(contains? trues [:press (first %) (second %)])
                                       [[r c] [(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))]
                (= (get-in board [r c]) (mod cnt 2)))))))

;; Session & backbone benchmarks

(defn- session-sudoku-bench []
  {:category :incremental
   :name "session-sudoku-60q"
   :build (fn []
            (let [board '[[- - -  - - -  - - -]
                          [- - -  - - 3  - 8 5]
                          [- - 1  - 2 -  - - -]
                          [- - -  5 - 7  - - -]
                          [- - 4  - - -  1 - -]
                          [- 9 -  - - -  - - -]
                          [5 - -  - - -  - 7 3]
                          [- - 2  - 1 -  - - -]
                          [- - -  - 4 -  - - 9]]
                  model (sdk/puzzle->model board)
                  ;; 60 single-cell probing assumptions across empty cells (mix of SAT and UNSAT)
                  probes (vec (for [r [0 1 2 3] c [0 1 2] v [1 3 5 7 9]]
                                [(fd/= [:cell r c] v)]))]
              (fn [solver-kind timeout-ms]
                (let [sopts (make-solver-opts solver-kind false timeout-ms)
                      t0 (System/nanoTime)]
                  (with-open [s (sat/open-session fd/solve model (select-keys sopts [:solver-fn]))]
                    (loop [ps (seq probes)
                           sats 0
                           unsats 0
                           confs 0]
                      (let [elapsed (ms-since t0)]
                        (cond
                          (not ps)
                          {:status :sat :ms elapsed :conflicts confs :objective sats}

                          (>= elapsed timeout-ms)
                          {:status :timeout :ms elapsed :conflicts confs}

                          :else
                          (let [rem-ms (max 1 (long (- timeout-ms elapsed)))
                                r (sat/query-session s (first ps) {:return :solution-report :timeout rem-ms})
                                st (:status r)
                                confs' (+ confs (long (or (get-in r [:stats :conflicts]) 0)))]
                            (case st
                              :sat (recur (next ps) (inc sats) unsats confs')
                              :unsat (recur (next ps) sats (inc unsats) confs')
                              :timeout {:status :timeout :ms (ms-since t0) :conflicts confs'}
                              (throw (ex-info (str "Unexpected session query status: " (pr-str st))
                                              {:status st :sats sats :unsats unsats}))))))))))))})

(defn- backbone-sudoku-bench []
  {:category :incremental
   :name "backbone-sudoku-partial"
   :build (fn []
            ;; Partial Sudoku with multiple solutions (remove 4 clues from hard puzzle)
            (let [board '[[- - -  - - -  - - -]
                          [- - -  - - 3  - 8 5]
                          [- - 1  - 2 -  - - -]
                          [- - -  5 - 7  - - -]
                          [- - 4  - - -  1 - -]
                          [- 9 -  - - -  - - -]
                          [5 - -  - - -  - - -]
                          [- - 2  - 1 -  - - -]
                          [- - -  - - -  - - 9]]
                  model (sdk/puzzle->model board)]
              (fn [solver-kind timeout-ms]
                (let [sopts (make-solver-opts solver-kind false timeout-ms)
                      t0 (System/nanoTime)
                      res (fd/backbone model (assoc sopts :return :solution-report))
                      elapsed (ms-since t0)]
                  (cond
                    (:complete? res)
                    {:status :sat :ms elapsed
                     :conflicts (long (or (get-in res [:stats :conflicts]) 0))
                     :objective (count (:fixed res))}

                    (or (= :timeout (:status res))
                        (= :sat (:status res)))
                    {:status :timeout :ms elapsed
                     :conflicts (long (or (get-in res [:stats :conflicts]) 0))}

                    :else
                    (throw (ex-info (str "Backbone incomplete with unexpected status: " (pr-str (:status res)))
                                    {:status (:status res)})))))))})

;; ---------------------------------------------------------------------------
;; Suites: Dev (diverse, multi-category) and Holdout (untouched validation)
;; ---------------------------------------------------------------------------

(def ^:private miracle-board
  '[[- - -  - - -  - - -]
    [- - -  - - -  - - -]
    [- - -  - - -  - - -]
    [- - -  - - -  - - -]
    [- - 1  - - -  - - -]
    [- - -  - - -  2 - -]
    [- - -  - - -  - - -]
    [- - -  - - -  - - -]
    [- - -  - - -  - - -]])

(def ^:private killer-sample
  {:cages [{:sum 17 :cells [[8 8] [7 8]]} {:sum 11 :cells [[7 6] [7 7]]}
           {:sum 3  :cells [[8 7] [8 6]]} {:sum 19 :cells [[7 1] [6 1] [8 1] [6 0]]}
           {:sum 19 :cells [[4 3] [5 3] [6 3] [3 3]]} {:sum 20 :cells [[2 2] [1 2] [1 1] [2 3]]}
           {:sum 17 :cells [[0 0] [0 1]]} {:sum 19 :cells [[2 8] [2 7] [3 7]]}
           {:sum 12 :cells [[1 0] [2 0] [3 0] [4 0]]} {:sum 9  :cells [[8 4] [8 5]]}
           {:sum 11 :cells [[2 5] [1 5]]} {:sum 5  :cells [[7 2] [8 2]]}
           {:sum 12 :cells [[6 7] [5 7] [5 8]]} {:sum 9  :cells [[7 4] [6 4]]}
           {:sum 10 :cells [[8 3] [7 3]]} {:sum 10 :cells [[0 6] [0 5] [0 7] [0 8]]}
           {:sum 7  :cells [[5 4] [5 5]]} {:sum 10 :cells [[3 4] [3 5]]}
           {:sum 15 :cells [[4 2] [3 2] [4 1]]} {:sum 10 :cells [[6 6] [6 5]]}
           {:sum 6  :cells [[4 7] [4 6]]} {:sum 12 :cells [[8 0] [7 0]]}
           {:sum 21 :cells [[5 2] [5 1] [5 0]]} {:sum 15 :cells [[1 4] [2 4] [0 4] [1 3]]}
           {:sum 11 :cells [[4 8] [3 8]]} {:sum 13 :cells [[1 8] [1 7]]}
           {:sum 13 :cells [[0 3] [0 2]]} {:sum 8  :cells [[5 6]]}
           {:sum 3  :cells [[6 8]]} {:sum 13 :cells [[3 6] [2 6]]}
           {:sum 11 :cells [[4 5] [4 4]]} {:sum 7  :cells [[3 1] [2 1]]}
           {:sum 9  :cells [[1 6]]} {:sum 9  :cells [[7 5]]}
           {:sum 9  :cells [[6 2]]}]})

(defn dev-suite []
  (let [gr10 (tsplib/load-resource "benchmarks/tsplib/gr10_euc.tsp")
        ft06 (jssp-fmt/load-resource "benchmarks/jssp/ft06.txt")
        ks24 (knapsack-model 24)
        lo10 (random-lights-out-board 10 10 42)
        lo7  (random-lights-out-board 7 7 17)
        q6   (queen-graph 6)
        raw159 (let [vars (vec (range 1 3376)) n (count vars)]
                 (vec (for [i (range 159000)]
                        [(- (vars (mod i n)))
                         (vars (mod (+ i 1) n))
                         (- (vars (mod (+ i 7) n)))])))
        sched-cum-model
        (let [n 8 durs [300 400 250 350 500 200 450 300]
              reqs [2 3 2 1 3 2 2 1] cap 4
              starts (mapv #(keyword (str "t" %)) (range n))
              max-t 2000]
          (vec (concat
                 (for [i (range n)] (fd/in (starts i) 0 (- max-t (durs i))))
                 [(fd/in :end 0 max-t) (fd/cumulative starts durs reqs cap)]
                 (for [i [0 2 4 6]] (fd/<= (fd/+ (starts i) (durs i)) (starts (inc i))))
                 (for [i (range n)] (fd/<= (fd/+ (starts i) (durs i)) :end)))))]
    [;; 1. SATLIB Random UNSAT
     (dimacs-bench :satlib-rand "uuf200-01" "uuf200-01.cnf" false)
     (dimacs-bench :satlib-rand "uuf225-01" "uuf225-01.cnf" false)
     (dimacs-bench :satlib-rand "uuf225-02" "uuf225-02.cnf" false)
     (dimacs-bench :satlib-rand "uuf225-09" "uuf225-09.cnf" false)
     (dimacs-bench :satlib-rand "uuf250-01" "uuf250-01.cnf" false)

     ;; 2. SATLIB Crafted / Structured
     (dimacs-bench :satlib-struct "qg5-11" "qg5-11.cnf" true)
     (dimacs-bench :satlib-struct "qg5-13" "qg5-13.cnf" false)
     (dimacs-bench :satlib-struct "qg7-12" "qg7-12.cnf" false)
     (dimacs-bench :satlib-struct "qg7-13" "qg7-13.cnf" true)
     (dimacs-bench :satlib-struct "bw_large.c" "bw_large.c.cnf" true)
     (dimacs-bench :satlib-struct "bw_large.d" "bw_large.d.cnf" true)
     (dimacs-bench :satlib-struct "flat200-1" "flat200-1.cnf" true)
     (dimacs-bench :satlib-struct "ais12" "ais12.cnf" true)

     ;; 3. SAT + Cardinality + Puzzles
     (cnf-bench :puzzles-card "php-10-9-card" (:clauses (php-model 10 9 true)) {} false nil nil)
     (cnf-bench :puzzles-card "php-10-9-cnf" (:clauses (php-model 10 9 false)) {} false nil nil)
     (formula-bench :puzzles-card "nqueens-32" (nqueens-model 32) {} true nil nil)
     (fd-bench :puzzles-card "knights-8x8-hcp" (kt/hcp->model 8 8) {} nil nil)
     (fd-bench :puzzles-card "knights-8x8-circuit" (kt/circuit->model 8 8) {} nil nil)
     (fd-bench :puzzles-card "miracle-sudoku" (sdk/miracle->model miracle-board) {} nil nil)
     (fd-bench :puzzles-card "killer-sudoku" (sdk/killer->model killer-sample) {} nil nil)
     (fd-bench :puzzles-card "queen6-min-color" (gcol/base-model q6 8)
               {:minimize (fd/nvalue (mapv #(vector :c %) (:nodes q6)))} 7 nil)
     (fd-bench :puzzles-card "bibd-ag23" (bibd/puzzle->model bibd/affine-9-12) {} nil nil)
     {:category :puzzles-card
      :name "integer-cnf-159k"
      :build (fn []
               (let [ir (#'pb/integer-items->ir raw159 {})]
                 (fn [solver-kind timeout-ms]
                   (eval-ir ir true solver-kind timeout-ms {}
                            (fn [m _] (verify-cnf-model raw159 m (:num-vars ir)))))))}

     ;; 4. XOR / Parity / BV Crypto
     (formula-bench :xor-bv "lights-out-10x10" (lo/puzzle->model lo10) {} true nil
                    #(verify-lights-out lo10 %))
     (formula-bench :xor-bv "lights-out-7x7-min" (lo/puzzle->model lo7)
                    {:minimize (vec (for [r (range 7) c (range 7)] [1 [:press r c]]))}
                    true nil #(verify-lights-out lo7 %))
     (formula-bench :xor-bv "tseitin-grid-5x6" (tseitin-grid-xor-model 5 6) {} false nil nil)
     (bv-bench :xor-bv "bv-mixer-16" (bvc/invert-mixer->model (bvc/forward-mix16 0xCAFE))
               {} nil #(= 0xCAFE (:x %)))
     (bv-bench :xor-bv "bv-hash-coll-min" (bvc/collision->model 0x42)
               {:minimize :x} nil #(= (bvc/forward-weak-hash8 (:x %)) (bvc/forward-weak-hash8 (:y %)) 0x42))
     (bv-bench :xor-bv "bv-xorshift16" (bvc/crack-xorshift16->model (bvc/xorshift16-low-bytes 0xBEEF 3))
               {} nil #(= 0xBEEF (:seed %)))

     ;; 5. PB & Combinatorial Optimization
     (fd-bench :pb-opt "tsp-gr10-hcp" (tsp/hcp->model gr10) {:minimize :total-cost} 241 nil)
     (fd-bench :pb-opt "tsp-gr10-circuit" (tsp/circuit->model gr10) {:minimize :total-cost} 241 nil)
     (fd-bench :pb-opt "golomb-7" (golomb/puzzle->model 7) {:minimize [:m 6]} 25 nil)
     (fd-bench :pb-opt "golomb-8" (golomb/puzzle->model 8) {:minimize [:m 7]} 34 nil)
     (fd-bench :pb-opt "sched-cumulative-long" sched-cum-model {:minimize :end} nil nil)
     (fd-bench :pb-opt "opt-pb-knapsack-24" (:model ks24) {:maximize (:obj ks24)} nil nil)
     (fd-bench :pb-opt "strip-pack-8-fixed" (packing/pack-2d->model packing/sample-strip-2d)
               {:minimize :height} 7 nil)
     (fd-bench :pb-opt "strip-pack-8-rot"
               (packing/pack-2d->model (assoc packing/sample-strip-2d :allow-rotate? true))
               {:minimize :height} 6 nil)
     (fd-bench :pb-opt "jssp-ft06" (jssp-bench/puzzle->model ft06) {:minimize :makespan} 55 nil)
     (fd-bench :pb-opt "nurse-rostering" (nurse/puzzle->model nurse/sample-instance)
               {:minimize :total-cost} 7 nil)

     ;; 6. Incremental / Backbone
     (session-sudoku-bench)
     (backbone-sudoku-bench)]))

(defn holdout-suite []
  (let [m4 (dimacs-col/load-resource "benchmarks/dimacs/myciel4.col")
        q5 (dimacs-col/load-resource "benchmarks/dimacs/queen5_5.col")
        fri8 (tsplib/load-resource "benchmarks/tsplib/fri8_explicit.tsp")
        j10 (psplib/load-resource "benchmarks/psplib/j10_sample.sm")]
    [(dimacs-bench :holdout-rand "uuf225-03" "uuf225-03.cnf" false)
     (dimacs-bench :holdout-rand "uuf225-04" "uuf225-04.cnf" false)
     (dimacs-bench :holdout-rand "uuf225-06" "uuf225-06.cnf" false)
     (dimacs-bench :holdout-rand "uuf225-07" "uuf225-07.cnf" false)
     (dimacs-bench :holdout-rand "uuf250-02" "uuf250-02.cnf" false)
     (dimacs-bench :holdout-rand "uuf250-03" "uuf250-03.cnf" false)
     (dimacs-bench :holdout-struct "qg2-08" "qg2-08.cnf" nil)
     (dimacs-bench :holdout-struct "qg5-12" "qg5-12.cnf" nil)
     (dimacs-bench :holdout-struct "qg6-11" "qg6-11.cnf" nil)
     (dimacs-bench :holdout-struct "qg6-12" "qg6-12.cnf" nil)
     (dimacs-bench :holdout-struct "flat200-3" "flat200-3.cnf" true)
     (dimacs-bench :holdout-struct "flat200-4" "flat200-4.cnf" true)
     (dimacs-bench :holdout-struct "ais10" "ais10.cnf" true)
     (fd-bench :holdout-cp "myciel4-min-color" (gcol/base-model m4 6)
               {:minimize (fd/nvalue (mapv #(vector :c %) (:nodes m4)))} 5 nil)
     (fd-bench :holdout-cp "queen5-min-color" (gcol/base-model q5 7)
               {:minimize (fd/nvalue (mapv #(vector :c %) (:nodes q5)))} 5 nil)
     (fd-bench :holdout-cp "tsp-fri8-hcp" (tsp/hcp->model fri8) {:minimize :total-cost} 98 nil)
     (fd-bench :holdout-cp "rcpsp-j10" (rcpsp/puzzle->model j10) {:minimize [:s (apply max (keys (:jobs j10)))]} 23 nil)
     (fd-bench :holdout-cp "nonogram-15x15" (:model (pz/nonogram)) {} nil (:verify (pz/nonogram)))
     (fd-bench :holdout-cp "binairo-12x12" (:model (pz/binairo)) {} nil (:verify (pz/binairo)))
     (fd-bench :holdout-cp "mastermind-8x6" (:model (pz/mastermind)) {} nil (:verify (pz/mastermind)))]))

(defn quick-suite
  "Fast self-contained smoke benchmark subset across categories (no external SATLIB files required)."
  []
  (let [gr10 (tsplib/load-resource "benchmarks/tsplib/gr10_euc.tsp")
        lo10 (random-lights-out-board 10 10 42)]
    [(formula-bench :xor-bv "lights-out-10x10" (lo/puzzle->model lo10) {} true nil
                    #(verify-lights-out lo10 %))
     (bv-bench :xor-bv "bv-mixer-16" (bvc/invert-mixer->model (bvc/forward-mix16 0xCAFE))
               {} nil #(= 0xCAFE (:x %)))
     (fd-bench :pb-opt "tsp-gr10-hcp" (tsp/hcp->model gr10) {:minimize :total-cost} 241 nil)
     (fd-bench :pb-opt "golomb-7" (golomb/puzzle->model 7) {:minimize [:m 6]} 25 nil)
     (session-sudoku-bench)
     (backbone-sudoku-bench)]))

(defn select-suite [suite]
  (case suite
    :dev (dev-suite)
    :holdout (holdout-suite)
    :all (into (dev-suite) (holdout-suite))
    :quick (quick-suite)
    (throw (ex-info (str "Unknown --suite " (pr-str suite)
                         "; expected one of :dev, :holdout, :all, or :quick")
                    {:suite suite :supported [:dev :holdout :all :quick]}))))

;; ---------------------------------------------------------------------------
;; Runner & Reporting
;; ---------------------------------------------------------------------------

(defn- geomean [xs]
  (if (empty? xs)
    1.0
    (Math/exp (/ (reduce + 0.0 (map #(Math/log (max 1e-6 (double %))) xs))
                 (count xs)))))

(defn- median [xs]
  (let [s (vec (sort xs)) n (count s) m (quot n 2)]
    (if (odd? n) (nth s m) (/ (+ (nth s (dec m)) (nth s m)) 2.0))))

(defn- run-one [runner solver-kind timeout-ms runs]
  ;; 1 quick warmup only for fast problems (<500ms) so JIT is warm without wasting minutes
  (let [r0 (runner solver-kind timeout-ms)]
    (if (or (<= runs 1) (> (:ms r0) 500.0) (= :timeout (:status r0)))
      (assoc r0
             :runs 1
             :ok-runs (if (= :timeout (:status r0)) 0 1)
             :timeouts (if (= :timeout (:status r0)) 1 0))
      (let [samples (vec (repeatedly runs #(runner solver-kind timeout-ms)))
            timeouts (filterv #(= :timeout (:status %)) samples)
            ok (filterv #(not= :timeout (:status %)) samples)
            n-to (count timeouts)]
        (if (empty? ok)
          (let [sorted-to (vec (sort-by :ms timeouts))
                chosen (nth sorted-to (quot (count sorted-to) 2))]
            (assoc chosen
                   :status :timeout
                   :ms (median (map :ms timeouts))
                   :runs runs
                   :ok-runs 0
                   :timeouts n-to))
          (let [statuses (distinct (map :status ok))
                _ (when (> (count statuses) 1)
                    (throw (ex-info "Inconsistent status across repeated runs!"
                                    {:solver solver-kind :samples samples})))
                objs (distinct (remove nil? (map :objective ok)))
                _ (when (> (count objs) 1)
                    (throw (ex-info "Inconsistent objective across repeated runs!"
                                    {:solver solver-kind :samples samples})))
                sorted-ok (vec (sort-by :ms ok))
                chosen (nth sorted-ok (quot (count sorted-ok) 2))
                ok-status (:status chosen)
                base (assoc chosen
                            :ms (median (map :ms ok))
                            :runs runs
                            :ok-runs (count ok)
                            :timeouts n-to)]
            (if (pos? n-to)
              (assoc base :status :partial-timeout :ok-status ok-status)
              base)))))))

(defn- complete-result? [res]
  (and (not= :timeout (:status res))
       (not= :partial-timeout (:status res))
       (zero? (long (or (:timeouts res) 0)))))

(defn- summarize-comparison [rows]
  (let [complete (filterv :complete? rows)
        excluded (- (count rows) (count complete))]
    {:total (count rows)
     :complete (count complete)
     :excluded excluded
     :geomean (when (seq complete) (geomean (map :ratio complete)))
     :sat4j-sum (reduce + 0.0 (map #(get-in % [:sat4j :ms]) complete))
     :neon-sum (reduce + 0.0 (map #(get-in % [:neon :ms]) complete))}))

(defn- parse-args [args]
  (loop [xs (seq args)
         opts {:suite :dev :solver :sat4j :timeout-ms 20000 :runs 1 :filter nil :threads 1}]
    (if-not xs
      opts
      (let [a (first xs)]
        (case a
          "--suite" (recur (nnext xs) (assoc opts :suite (keyword (second xs))))
          "--solver" (recur (nnext xs) (assoc opts :solver (keyword (second xs))))
          "--timeout-ms" (recur (nnext xs) (assoc opts :timeout-ms (Long/parseLong (second xs))))
          "--runs" (recur (nnext xs) (assoc opts :runs (Long/parseLong (second xs))))
          "--threads" (let [tv (second xs)]
                        (recur (nnext xs)
                               (assoc opts :threads (if (= tv "auto") :auto (Long/parseLong tv)))))
          "--filter" (recur (nnext xs) (assoc opts :filter (set (str/split (second xs) #","))))
          (recur (next xs) opts))))))

(defn -main [& args]
  (let [{:keys [suite solver timeout-ms runs filter threads]} (parse-args args)
        all-benches (select-suite suite)
        benches (if filter
                  (filterv #(or (contains? filter (:name %))
                                (contains? filter (name (:category %))))
                           all-benches)
                  all-benches)]
    (binding [*eval-threads* threads]
      (println (format "=== sat-eval: suite=%s solver=%s threads=%s timeout=%dms runs=%d (%d cases) ==="
                       (name suite) (name solver) (pr-str threads) timeout-ms runs (count benches)))
    (if (= solver :both)
      (do
        (println (format "%-14s %-22s %9s %9s %8s %9s %9s %s"
                         "Category" "Benchmark" "Sat4j" "Neon" "Speedup" "S4J-Conf" "Neon-Conf" "Status"))
        (println (apply str (repeat 96 "-")))
        (flush)
        (let [rows
              (mapv (fn [{:keys [category name build]}]
                      (let [runner (build)
                            s4j (run-one runner :sat4j timeout-ms runs)
                            neo (run-one runner :neon timeout-ms runs)
                            complete? (and (complete-result? s4j) (complete-result? neo))
                            ratio (when complete? (/ (max 0.1 (:ms s4j)) (max 0.1 (:ms neo))))
                            s4j-st (or (:ok-status s4j) (:status s4j))
                            neo-st (or (:ok-status neo) (:status neo))
                            fmt-st (fn [r]
                                     (let [base (clojure.core/name (:status r))
                                           to (long (or (:timeouts r) 0))]
                                       (if (and (= :partial-timeout (:status r)) (pos? to))
                                         (str base "(" to "/" (:runs r) ")")
                                         base)))
                            st (str (fmt-st s4j) "/" (fmt-st neo))]
                        (when (and (not= :timeout s4j-st) (not= :timeout neo-st)
                                   (not= s4j-st neo-st))
                          (throw (ex-info "DISAGREEMENT between Sat4j and Neon!"
                                          {:name name :sat4j s4j :neon neo})))
                        (when (and (some? (:objective s4j)) (some? (:objective neo))
                                   (not= (:objective s4j) (:objective neo)))
                          (throw (ex-info "OBJECTIVE DISAGREEMENT!"
                                          {:name name :sat4j s4j :neon neo})))
                        (println (format "%-14s %-22s %7.1fms %7.1fms %8s %9d %9d %s"
                                         (clojure.core/name category) name
                                         (double (:ms s4j)) (double (:ms neo))
                                         (if ratio (format "%7.2fx" ratio) "     n/a")
                                         (long (or (:conflicts s4j) 0))
                                         (long (or (:conflicts neo) 0))
                                         st))
                        (flush)
                        {:category category :name name :sat4j s4j :neon neo
                         :complete? complete? :ratio ratio}))
                    benches)
              overall (summarize-comparison rows)]
          (println (apply str (repeat 96 "-")))
          (doseq [[cat rs] (group-by :category rows)]
            (let [s (summarize-comparison rs)]
              (println (format "  Category %-16s geomean speedup: %7s  (sum: %.1fms -> %.1fms; %d/%d complete)"
                               (clojure.core/name cat)
                               (if (:geomean s) (format "%6.2fx" (:geomean s)) "    n/a")
                               (:sat4j-sum s) (:neon-sum s) (:complete s) (:total s)))))
          (println (format "  OVERALL (%d/%d complete) geomean speedup: %7s  (sum: %.1fms -> %.1fms)"
                           (:complete overall) (:total overall)
                           (if (:geomean overall) (format "%6.2fx" (:geomean overall)) "    n/a")
                           (:sat4j-sum overall) (:neon-sum overall)))))
      (do
        (println (format "%-14s %-22s %9s %9s %8s %s"
                         "Category" "Benchmark" "Time" "Conflicts" "Status" "Obj"))
        (println (apply str (repeat 74 "-")))
        (flush)
        (let [rows (mapv (fn [{:keys [category name build]}]
                           (let [runner (build)
                                 res (run-one runner solver timeout-ms runs)]
                             (println (format "%-14s %-22s %7.1fms %9d %8s %s"
                                              (clojure.core/name category) name
                                              (double (:ms res)) (long (or (:conflicts res) 0))
                                              (clojure.core/name (:status res)) (or (:objective res) "")))
                             (flush)
                             res))
                         benches)]
          (println (apply str (repeat 74 "-")))
          (println (format "  TOTAL (%d cases): %.1fms"
                           (count rows)
                           (reduce + 0.0 (map :ms rows))))))))
    (shutdown-agents)))
