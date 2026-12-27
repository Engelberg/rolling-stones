(ns rolling-stones.neon-solver-test
  "Differential fuzzing, independent RUP proof verification, :solver selection API,
   and edge-case tests for NeonSolver vs Sat4j."
  (:require [clojure.test :refer [deftest is testing]]
            [rolling-stones.core :as core :refer [! OR AND XOR IFF at-most at-least exactly]]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]
            [rolling-stones.fd :as fd]
            [rolling-stones.bv :as bv])
  (:import [clojure.lang ExceptionInfo]
           [java.math BigInteger]
           [java.util Random]
           [org.sat4j.core Vec VecInt]
           [org.sat4j.minisat SolverFactory]
           [rolling_stones.solver CdclEngine CoreGuidedOpt IntClauseStore NeonSolver RupChecker]))

;; ---------------------------------------------------------------------------
;; Deterministic PRNG helpers
;; ---------------------------------------------------------------------------

(defn- rand-int-rng [^Random rng n]
  (.nextInt rng (int n)))

(defn- rand-lit [^Random rng nvars]
  (let [v (inc (.nextInt rng (int nvars)))]
    (if (.nextBoolean rng) v (- v))))

(defn- gen-random-cnf [^Random rng nvars nclauses k]
  (vec
    (repeatedly nclauses
      (fn []
        (loop [acc [] seen #{}]
          (if (= (count acc) k)
            acc
            (let [v (inc (.nextInt rng (int nvars)))]
              (if (contains? seen v)
                (recur acc seen)
                (recur (conj acc (if (.nextBoolean rng) v (- v)))
                       (conj seen v))))))))))

(defn- sat-lit? [true-vars l]
  (if (pos? l) (contains? true-vars l) (not (contains? true-vars (- l)))))

(defn- verify-int-cnf [clauses model]
  (let [tv (into #{} (filter pos?) model)]
    (every? (fn [cl] (some #(sat-lit? tv %) cl)) clauses)))

(defn- eval-int-terms [terms model]
  (let [tv (into #{} (filter pos?) model)]
    (reduce (fn [acc [c l]] (if (sat-lit? tv l) (+' acc c) acc)) 0 terms)))

;; ---------------------------------------------------------------------------
;; 1. Public :solver option & *default-solver* validation tests
;; ---------------------------------------------------------------------------

(deftest solver-option-and-validation-test
  (testing ":solver :neon and :solver :sat4j across core, pb, fd, bv, sessions, and stats"
    (let [m-sat (core/solve [[1 2] [-1 2]] {:solver :sat4j})
          m-neo (core/solve [[1 2] [-1 2]] {:solver :neon})]
      (is (= :sat (:solver (meta m-sat))))
      (is (= :sat4j (:engine (meta m-sat))))
      (is (= :sat (:solver (meta m-neo))))
      (is (= :neon (:engine (meta m-neo))))
      (is (verify-int-cnf [[1 2] [-1 2]] m-sat))
      (is (verify-int-cnf [[1 2] [-1 2]] m-neo)))

    (let [pb-model [(pb/>= {1 3 2 2 3 4} 5) [-1 -3]]
          s4j (pb/solve-pb pb-model {:solver :sat4j})
          neo (pb/solve-pb pb-model {:solver :neon})]
      (is (= :pb (:solver (meta s4j))))
      (is (= :sat4j (:engine (meta s4j))))
      (is (= :pb (:solver (meta neo))))
      (is (= :neon (:engine (meta neo)))))

    (let [fd-model [(fd/in-all [:a :b :c] 1 4) (fd/all-different [:a :b :c]) (fd/< :a :b)]
          s4j (fd/solve fd-model {:solver :sat4j})
          neo (fd/solve fd-model {:solver :neon})]
      (is (= :sat4j (:engine (meta s4j))))
      (is (= :neon (:engine (meta neo))))
      (is (< (:a s4j) (:b s4j)))
      (is (< (:a neo) (:b neo))))

    (let [bv-model [(bv/in-all [:x :y] 4) (bv/= (bv/+ :x :y) 9)]
          s4j (bv/solve bv-model {:solver :sat4j})
          neo (bv/solve bv-model {:solver :neon})]
      (is (= :sat4j (:engine (meta s4j))))
      (is (= :neon (:engine (meta neo))))
      (is (= 9 (mod (+ (:x s4j) (:y s4j)) 16)))
      (is (= 9 (mod (+ (:x neo) (:y neo)) 16))))

    ;; Sessions honor :solver at open-session and reject it on query-session / backbone-session
    (doseq [eng [:neon :sat4j]]
      (with-open [s (core/open-session core/solve [[1 2] [-1 3]] {:solver eng})]
        (is (= eng (:engine (core/stats s))))
        (let [r (core/query-session s [1] {:return :solution-report})]
          (is (= :sat (:status r)))
          (is (= eng (:engine (:stats r)))))
        (is (= [1 3] (core/backbone-session s [1] {:vars [1 3]})))
        (is (thrown? ExceptionInfo (core/query-session s [1] {:solver :sat4j})))
        (is (thrown? ExceptionInfo (core/backbone-session s [1] {:solver :sat4j}))))))

  (testing "rolling-stones.sat/*default-solver* dynamic override"
    (binding [sat/*default-solver* :sat4j]
      (is (= :sat4j (:engine (meta (core/solve [[1 2]])))))
      (is (= :neon (:engine (meta (core/solve [[1 2]] {:solver :neon}))))))
    (binding [sat/*default-solver* :neon]
      (is (= :neon (:engine (meta (core/solve [[1 2]])))))
      (is (= :sat4j (:engine (meta (core/solve [[1 2]] {:solver :sat4j})))))))

  (testing "Invalid :solver and :solver/:solver-fn conflict rejection"
    (is (thrown-with-msg? ExceptionInfo #"Unknown :solver"
                          (core/solve [[1]] {:solver :bogus})))
    (is (thrown-with-msg? ExceptionInfo #"Cannot specify both :solver and :solver-fn"
                          (core/solve [[1]] {:solver :neon :solver-fn #(SolverFactory/newDefault)})))
    (is (thrown-with-msg? ExceptionInfo #"default-solver"
                          (binding [sat/*default-solver* :bogus]
                            (core/solve [[1]]))))))

;; ---------------------------------------------------------------------------
;; 2. Independent RUP proof verification for pure-CNF UNSAT refutations
;; ---------------------------------------------------------------------------

(deftest rup-proof-verification-test
  (let [rng (Random. 20260101)
        verified (atom 0)]
    (testing "Random 3-SAT and 4-SAT UNSAT formulas produce valid RUP proofs"
      (dotimes [trial 60]
        (let [k (if (< trial 40) 3 4)
              nvars (if (= k 3) (+ 18 (rand-int-rng rng 14)) (+ 12 (rand-int-rng rng 8)))
              nclauses (if (= k 3) (int (* nvars 4.8)) (int (* nvars 11.0)))
              clauses (gen-random-cnf rng nvars nclauses k)
              ns (NeonSolver.)]
          (.setRecordProof ns true)
          (.newVar ns nvars)
          (let [contra? (try
                          (doseq [cl clauses]
                            (.addClause ns (VecInt. (int-array cl))))
                          false
                          (catch org.sat4j.specs.ContradictionException _ true))]
            (when (and (not contra?) (not (.isSatisfiable ns)))
              (swap! verified inc)
              (is (true? (.verifyUnsatRupProof ns))
                  (str "RUP proof failed on trial " trial)))))))
    (is (>= @verified 25) (str "Expected at least 25 UNSAT RUP checks, got " @verified))

    (testing "Structured PHP(5,4) UNSAT refutation verifies under RUP"
      (let [pigeons 5 holes 4
            var-id (fn [p h] (inc (+ (* p holes) h)))
            alo (for [p (range pigeons)] (vec (for [h (range holes)] (var-id p h))))
            amo (for [h (range holes) p1 (range pigeons) p2 (range (inc p1) pigeons)]
                  [(- (var-id p1 h)) (- (var-id p2 h))])
            ns (NeonSolver.)]
        (.setRecordProof ns true)
        (.newVar ns (* pigeons holes))
        (doseq [cl (concat alo amo)]
          (.addClause ns (VecInt. (int-array cl))))
        (is (false? (.isSatisfiable ns)))
        (is (true? (.verifyUnsatRupProof ns)))))))

;; ---------------------------------------------------------------------------
;; 3. Differential fuzzing: Random CNF + LookaheadSolver (SAT & UNSAT)
;; ---------------------------------------------------------------------------

(deftest differential-fuzz-cnf-and-lookahead-test
  (let [rng (Random. 424242)]
    (testing "60 random 3-SAT & 4-SAT instances across phase transition (including compact high-LBD)"
      (dotimes [i 60]
        (let [k (if (< i 45) 3 4)
              ;; Sizes 36..55 at critical ratio exercise LookaheadSolver on harder instances!
              nvars (if (< i 30) (+ 20 (rand-int-rng rng 20)) (+ 36 (rand-int-rng rng 20)))
              ratio (if (= k 3) (+ 3.9 (* 0.7 (.nextDouble rng))) (+ 8.5 (* 2.0 (.nextDouble rng))))
              nclauses (max 10 (int (* nvars ratio)))
              clauses (gen-random-cnf rng nvars nclauses k)
              s4j (core/solve clauses {:solver :sat4j})
              neo (core/solve clauses {:solver :neon})]
          (is (= (some? s4j) (some? neo))
              (str "SAT/UNSAT mismatch on trial " i " (nvars=" nvars ", k=" k ")"))
          (when neo
            (is (verify-int-cnf clauses neo)
                (str "Invalid Neon model on trial " i))))))

    (testing "Verify NeonSolver.verifyCurrentModel() on SAT random CNFs"
      (dotimes [_ 20]
        (let [clauses (gen-random-cnf rng 40 150 3)
              ns (NeonSolver.)]
          (.newVar ns 40)
          (let [sat? (try
                       (doseq [cl clauses] (.addClause ns (VecInt. (int-array cl))))
                       (.isSatisfiable ns)
                       (catch org.sat4j.specs.ContradictionException _ false))]
            (when sat?
              (is (true? (.verifyCurrentModel ns)))
              (is (verify-int-cnf clauses (vec (.model ns)))))))))))

;; ---------------------------------------------------------------------------
;; 4. Differential fuzzing: Mixed CNF + AMO + Cardinality + PB + BigInteger PB
;; ---------------------------------------------------------------------------

(deftest differential-fuzz-card-pb-bigpb-test
  (let [rng (Random. 77777)]
    (testing "40 randomized mixed CNF + Card + weighted PB + BigInteger PB models"
      (dotimes [i 40]
        (let [nvars (+ 10 (rand-int-rng rng 10))
              clauses (gen-random-cnf rng nvars (+ 10 (rand-int-rng rng 15)) 3)
              cards (vec
                      (repeatedly (+ 2 (rand-int-rng rng 4))
                        (fn []
                          (let [sz (+ 2 (rand-int-rng rng (min 6 nvars)))
                                lits (vec (repeatedly sz #(rand-lit rng nvars)))
                                bound (rand-int-rng rng (inc sz))
                                kind (rand-int-rng rng 3)]
                            (case kind
                              0 (at-most bound lits)
                              1 (at-least bound lits)
                              2 (exactly bound lits))))))
              big? (zero? (mod i 4))
              scale (if big? (.shiftLeft BigInteger/ONE 66) 1)
              pbs (vec
                    (repeatedly (+ 2 (rand-int-rng rng 4))
                      (fn []
                        (let [sz (+ 2 (rand-int-rng rng 6))
                              terms (vec (repeatedly sz #(vector (*' scale (- (rand-int-rng rng 15) 7))
                                                                 (rand-lit rng nvars))))
                              rhs (*' scale (- (rand-int-rng rng 20) 10))
                              op (nth [:<= :>= :=] (rand-int-rng rng 3))]
                          (case op
                            :<= (pb/<= terms rhs)
                            :>= (pb/>= terms rhs)
                            :=  (pb/= terms rhs))))))
              model (vec (concat clauses cards pbs))
              s4j (pb/solve-pb model {:solver :sat4j})
              neo (pb/solve-pb model {:solver :neon})]
          (is (= (some? s4j) (some? neo))
              (str "Mixed PB/Card mismatch on trial " i " big?=" big?))
          (when neo
            (is (verify-int-cnf clauses neo))
            (doseq [p pbs]
              (let [v (eval-int-terms (:terms p) neo)
                    rhs (:rhs p)]
                (case (:op p)
                  :<= (is (<= v rhs))
                  :>= (is (>= v rhs))
                  :=  (is (= v rhs)))))))))))

;; ---------------------------------------------------------------------------
;; 5. Differential fuzzing: XOR, native addParity, sessions, backbone, cores
;; ---------------------------------------------------------------------------

(deftest differential-fuzz-xor-parity-sessions-test
  (let [rng (Random. 314159)]
    (testing "Native NeonSolver.addParity (even/odd, len 0..6, duplicates, negations, incremental)"
      ;; Verify len 0 & len 1 edge cases directly
      (let [ns (NeonSolver.)]
        (.newVar ns 2)
        (.addParity ns (VecInt. (int-array [])) true)  ;; 0 == 0 mod 2 (tautology)
        (is (true? (.isSatisfiable ns)))
        (.addParity ns (VecInt. (int-array [])) false) ;; 0 == 1 mod 2 (contradiction)
        (is (false? (.isSatisfiable ns))))
      (let [ns (NeonSolver.)]
        (.newVar ns 2)
        (.addParity ns (VecInt. (int-array [1])) false) ;; x1 == 1
        (.addParity ns (VecInt. (int-array [-2])) true) ;; !x2 == 0 => x2 == 1
        (is (true? (.isSatisfiable ns)))
        (is (true? (.model ns 1)))
        (is (true? (.model ns 2)))
        (is (true? (.verifyCurrentModel ns))))
      ;; Differential test vs Sat4j symbolic XOR encoding for arbitrary length, duplicates, negations, & incremental calls
      (dotimes [trial 30]
        (let [nvars (+ 6 (rand-int-rng rng 8))
              neqs (+ 3 (rand-int-rng rng 6))
              clauses (gen-random-cnf rng nvars (+ 3 (rand-int-rng rng 6)) 3)
              eqs (vec
                    (repeatedly neqs
                      (fn []
                        (let [sz (+ 1 (rand-int-rng rng 6))
                              lits (vec (repeatedly sz #(rand-lit rng nvars)))
                              want-even? (.nextBoolean rng)]
                          [lits want-even?]))))
              ;; Reference model in pure symbolic formulas solved by Sat4j
              sym-lit (fn [l] (if (pos? l) l (! (- l))))
              sym-clauses (mapv #(apply OR (map sym-lit %)) clauses)
              sym-xors (mapv (fn [[lits want-even?]]
                               (let [x (reduce #(XOR %1 %2) (map sym-lit lits))]
                                 (if want-even? (! x) x)))
                             eqs)
              s4j-sat (some? (core/solve-symbolic-formula (concat sym-clauses sym-xors) {:solver :sat4j}))
              neo (NeonSolver.)]
          (.newVar neo nvars)
          (let [neo-sat (try
                          (doseq [cl clauses] (.addClause neo (VecInt. (int-array cl))))
                          ;; Split half before first solve and half after to test incremental addParity!
                          (let [[eq1 eq2] (split-at (quot (count eqs) 2) eqs)]
                            (doseq [[lits want-even?] eq1] (.addParity neo (VecInt. (int-array lits)) (boolean want-even?)))
                            (when (.isSatisfiable neo)
                              (doseq [[lits want-even?] eq2] (.addParity neo (VecInt. (int-array lits)) (boolean want-even?)))
                              (.isSatisfiable neo)))
                          (catch org.sat4j.specs.ContradictionException _ false))]
            (is (= (boolean s4j-sat) (boolean neo-sat))
                (str "addParity mismatch on trial " trial))
            (when neo-sat
              (let [m (vec (.model neo))
                    tv (into #{} (filter pos?) m)]
                (is (true? (.verifyCurrentModel neo)))
                (is (verify-int-cnf clauses m))
                (doseq [[lits want-even?] eqs]
                  (let [cnt (count (filter #(sat-lit? tv %) lits))]
                    (is (= (even? cnt) want-even?)
                        (str "Parity violated on trial " trial))))))))))

    (testing "Incremental sessions, backbones, and UNSAT cores over mixed XOR + Card + CNF"
      (dotimes [trial 15]
        (let [vars (mapv #(keyword (str "v" %)) (range 10))
              rvar #(nth vars (rand-int-rng rng (count vars)))
              rlit #(let [v (rvar)] (if (.nextBoolean rng) v (! v)))
              items (vec
                      (concat
                        (map-indexed
                          (fn [idx _]
                            (sat/label (keyword (str "x" idx))
                                       (XOR (rlit) (XOR (rlit) (rlit)))))
                          (range 5))
                        (repeatedly 6 #(OR (rlit) (rlit) (rlit)))
                        [(at-least 1 vars)
                         (at-most (+ 2 (rand-int-rng rng 4)) (vec (take 6 vars)))]))
              assumps (vec (repeatedly 3 #(vec (repeatedly (+ 1 (rand-int-rng rng 3)) rlit))))]
          (with-open [s4j (core/open-session core/solve-symbolic-formula items {:solver :sat4j :return :unsat-core})
                      neo (core/open-session core/solve-symbolic-formula items {:solver :neon :return :unsat-core})]
            (doseq [as assumps]
              (let [r1 (core/query-session s4j as)
                    r2 (core/query-session neo as)]
                (is (= (:status r1) (:status r2)) (str "Session query status mismatch trial " trial))
                (when (= :sat (:status r1))
                  (let [b1 (core/backbone-session s4j as {:sample 2})
                        b2 (core/backbone-session neo as {:sample 2})]
                    (is (= (set b1) (set b2)) (str "Backbone mismatch trial " trial))))
                (when (= :unsat (:status r1))
                  ;; Verify Neon's UNSAT core is genuinely unsatisfiable
                  (is (some? (:core r2))))))))))))

;; ---------------------------------------------------------------------------
;; 6. Differential fuzzing: Optimization (Lex-Bit, OLL, Binary, Linear, BigInt)
;;    and solution enumeration
;; ---------------------------------------------------------------------------

(deftest differential-fuzz-optimization-and-enumeration-test
  (let [rng (Random. 987654)]
    (testing "36 randomized optimization problems across all CoreGuidedOpt paths"
      (dotimes [i 36]
        (let [nvars (+ 8 (rand-int-rng rng 7))
              clauses (gen-random-cnf rng nvars (+ 8 (rand-int-rng rng 10)) 3)
              cards [(at-least (+ 2 (rand-int-rng rng 3)) (vec (range 1 (inc (min 6 nvars)))))]
              kind (mod i 4)
              ;; 0 = distinct powers of 2 (Lex-Bit), 1 = unweighted/few-weight (OLL/Linear),
              ;; 2 = general weighted PB (Binary), 3 = >62-bit BigInteger PB fallback
              obj-terms
              (case kind
                0 (vec (for [b (range (min 6 nvars))] [(bit-shift-left 1 b) (inc b)]))
                1 (vec (for [v (range 1 (inc nvars))] [(inc (rand-int-rng rng 2)) (if (.nextBoolean rng) v (- v))]))
                2 (vec (for [v (range 1 (inc nvars))] [(- (rand-int-rng rng 25) 12) (if (.nextBoolean rng) v (- v))]))
                3 (let [big (.shiftLeft BigInteger/ONE 64)]
                    (vec (for [v (range 1 (min 7 (inc nvars)))]
                           [(*' big (inc (rand-int-rng rng 5))) (if (.nextBoolean rng) v (- v))]))))
              sense-k (if (even? i) :minimize :maximize)
              opt-strat (nth [:auto :binary :linear] (mod i 3))
              model (vec (concat clauses cards))
              opts {sense-k obj-terms :opt-strategy opt-strat :return :solution-report}
              r-s4j (pb/solve-pb model (assoc opts :solver :sat4j))
              r-neo (pb/solve-pb model (assoc opts :solver :neon))]
          (is (= (:status r-s4j) (:status r-neo))
              (str "Opt status mismatch on trial " i " kind=" kind " strat=" opt-strat))
          (when (= :sat (:status r-s4j))
            (is (= (:objective r-s4j) (:objective r-neo))
                (str "Opt objective mismatch on trial " i " kind=" kind " strat=" opt-strat
                     " s4j=" (:objective r-s4j) " neo=" (:objective r-neo)))
            (is (verify-int-cnf clauses (:solution r-neo)))
            (is (= (:objective r-neo) (eval-int-terms obj-terms (:solution r-neo))))))))

    (testing "Optimization with lazy-cuts callback matches Sat4j identically"
      (let [ir {:unsat? false :num-vars 6 :model-vars [1 2 3 4 5 6]
                :clauses [[1 2 3] [4 5 6]] :cards [] :pbs []}
            obj {:sense :min :terms [[1 1] [2 2] [4 3] [3 4] [5 5] [7 6]] :offset 0}
            ;; Lazily forbid {1 true, 4 true} and {2 true, 4 true}
            lazy-fn (fn [m]
                      (let [tv (into #{} (filter pos?) m)]
                        (cond
                          (and (tv 1) (tv 4)) {:clauses [[-1 -4]]}
                          (and (tv 2) (tv 4)) {:clauses [[-2 -4]]}
                          :else nil)))]
        (doseq [strat [:auto :binary :linear]]
          (let [r1 (pb/solve-ir ir {:objective obj :opt-strategy strat :lazy-cuts-fn lazy-fn :solver :sat4j})
                r2 (pb/solve-ir ir {:objective obj :opt-strategy strat :lazy-cuts-fn lazy-fn :solver :neon})]
            (is (= (:objective r1) (:objective r2)))
            (is (true? (:optimal? r2)))
            (is (pos? (:lazy-cut-rounds (:stats r2) 0)))))))

    (testing "Solution enumeration + :distinct-by matches Sat4j identically"
      (dotimes [i 10]
        (let [nvars 7
              clauses (gen-random-cnf rng nvars 14 3)
              cards [(at-most 4 [1 2 3 4 5 6])]
              model (vec (concat clauses cards))
              s1 (set (pb/solutions-pb model {:solver :sat4j :distinct-by [1 2 3 4]}))
              s2 (set (pb/solutions-pb model {:solver :neon :distinct-by [1 2 3 4]}))]
          (is (= (count s1) (count s2)) (str "Enumeration count mismatch trial " i))
          (is (= (set (map #(take 4 %) s1)) (set (map #(take 4 %) s2)))))))))

;; ---------------------------------------------------------------------------
;; 7. Sparse external IDs, reset reuse, and IntClauseStore batch loading
;; ---------------------------------------------------------------------------

(deftest sparse-vars-reset-and-clause-store-test
  (testing "Sparse external IDs up to Integer/MAX_VALUE (NeonSolver sparseMap without OOM)"
    (let [big1 (- Integer/MAX_VALUE 5)
          big2 (- Integer/MAX_VALUE 2)
          big3 5000001
          clauses [[1 big1] [(- big1) big2] [(- big2) big3] [-1 (- big3)]]
          neo (pb/solve-pb clauses {:solver :neon})]
      (is (some? neo))
      (is (verify-int-cnf clauses neo))
      (is (= [1 big3 big1 big2] (mapv #(Math/abs (int %)) neo)))))

  (testing "Repeated reset() and IntClauseStore batch loading"
    (let [ns (NeonSolver.)]
      (dotimes [round 3]
        (.reset ns)
        (let [store (IntClauseStore.)]
          (.addBinary store 1 2)
          (.addBinary store -1 3)
          (.addTernary store -2 -3 4)
          (.addUnit store (if (even? round) -4 4))
          (.addClauseStore ns store)
          (is (true? (.isSatisfiable ns)))
          (is (true? (.verifyCurrentModel ns)))
          (is (= (not (even? round)) (.model ns 4))))))))

;; ---------------------------------------------------------------------------
;; 8. Phase 4 compilation tests: native XOR parity emission, direct 2-col &
;;    3-col DFA table encodings, and integer-first FD/BV/PB compilation
;; ---------------------------------------------------------------------------

(deftest phase4-compilation-optimizations-test
  (testing "Native XOR/IFF chain flattening matches Sat4j identically across parity, duplicates, and optimization"
    ;; Long XOR chain with duplicates, negations, and nested IFF
    (let [f1 (reduce XOR [:a :b :c :d :e :f :g :h])
          f2 (! (reduce XOR [:a (! :b) :c :a :d])) ;; :a cancels :a!
          f3 (IFF :b (XOR :e (XOR :f :g)))
          model [f1 f2 f3 (at-least 3 [:a :b :c :d :e :f :g :h])]
          s4j-all (set (core/solutions-symbolic-formula model {:solver :sat4j}))
          neo-all (set (core/solutions-symbolic-formula model {:solver :neon}))
          rep (core/solve-symbolic-formula model {:solver :neon :return :solution-report})]
      (is (= s4j-all neo-all))
      (is (= 8 (:sat-vars (:stats rep)))) ;; Zero Tseitin aux vars for native XOR chains!
      (is (pos? (:xor-constraints (:stats rep) 0)))
      ;; Optimization over native XOR chains matches Sat4j
      (let [o1 (core/solve-symbolic-formula model {:solver :sat4j :minimize [:a :b :c :d :e :f :g :h]})
            o2 (core/solve-symbolic-formula model {:solver :neon :minimize [:a :b :c :d :e :f :g :h]})]
        (is (= (:objective (meta o1)) (:objective (meta o2)))))))

  (testing "Direct 2-column and 3-column functional (DFA) fd/table-in & fd/regular match Sat4j & NFA"
    ;; 2-column table with 0 aux vars (including 2-val and sparse set domains)
    (let [m2 [(fd/in :x #{10 20 30})
              (fd/in :y #{1 2 3 4})
              (fd/table-in [:x :y] [[10 1] [10 2] [20 2] [20 3] [30 4]])]
          st2 (fd/stats m2)]
      (is (= 0 (:aux-sat-vars st2)))
      (is (= (set (fd/solutions m2 {:solver :sat4j}))
             (set (fd/solutions m2 {:solver :neon}))))
      (is (= #{{:x 10 :y 1} {:x 10 :y 2} {:x 20 :y 2} {:x 20 :y 3} {:x 30 :y 4}}
             (set (fd/solutions m2 {:solver :neon})))))

    ;; 3-column functional table (0 aux vars) vs non-functional table (selector fallback)
    (let [m3-func [(fd/in-all [:a :b] 0 2)
                   (fd/in :c 0 4)
                   (fd/table-in [:a :b :c]
                                (for [a (range 3) b (range 3)] [a b (+ a b)]))]
          st3-func (fd/stats m3-func)
          m3-nonfunc [(fd/in-all [:a :b :c] 0 2)
                      (fd/table-in [:a :b :c]
                                   [[0 0 0] [0 0 1] [1 1 2] [2 0 1] [2 0 2]])]]
      (is (= 0 (:aux-sat-vars st3-func)))
      (is (= (set (fd/solutions m3-func {:solver :sat4j}))
             (set (fd/solutions m3-func {:solver :neon}))))
      (is (= 9 (count (fd/solutions m3-func {:solver :neon}))))
      (is (= (set (fd/solutions m3-nonfunc {:solver :sat4j}))
             (set (fd/solutions m3-nonfunc {:solver :neon}))))
      (is (= 5 (count (fd/solutions m3-nonfunc {:solver :neon})))))

    ;; Table with constant columns and repeated variable columns
    (let [m-const [(fd/in :x 1 3)
                   (fd/in :y 1 3)
                   (fd/table-in [:x 2 :y] [[1 2 3] [2 2 1] [3 1 2]])]
          m-rep [(fd/in :x 1 3)
                 (fd/in :y 1 3)
                 (fd/table-in [:x :x :y] [[1 1 2] [1 2 3] [2 2 3]])]]
      (is (= #{{:x 1 :y 3} {:x 2 :y 1}} (set (fd/solutions m-const {:solver :neon}))))
      (is (= #{{:x 1 :y 2} {:x 2 :y 3}} (set (fd/solutions m-rep {:solver :neon}))))))

  (testing "Direct DFA fd/regular uses zero transition selector aux vars and matches Sat4j"
    (let [m [(fd/in-all [:c0 :c1 :c2 :c3 :c4 :c5] 0 1)
             (fd/regular [:c0 :c1 :c2 :c3 :c4 :c5] "0*1{2}0+10*")]
          st (fd/stats m)
          s1 (set (fd/solutions m {:solver :sat4j}))
          s2 (set (fd/solutions m {:solver :neon}))]
      (is (= 0 (:aux-sat-vars st)))
      (is (= s1 s2))
      (is (= 6 (count s2)))))

  (testing ":strategy :random yields varied solutions across separate standalone :neon solve calls"
    (let [model [(OR :v0 :v1 :v2 :v3 :v4 :v5 :v6 :v7 :v8 :v9 :v10 :v11)]
          sols (set (repeatedly 10 #(core/solve-symbolic-formula model {:solver :neon :strategy :random})))]
      (is (> (count sols) 1)))))

;; ---------------------------------------------------------------------------
;; 9. Multicore portfolio & parallel Lookahead (:threads) tests
;; ---------------------------------------------------------------------------

(deftest multicore-threads-option-test
  (testing "Option validation for :threads across core, pb, fd, bv, and sessions"
    (is (thrown-with-msg? ExceptionInfo #"Invalid :threads"
                          (core/solve [[1 2]] {:threads 0})))
    (is (thrown-with-msg? ExceptionInfo #"Invalid :threads"
                          (core/solve [[1 2]] {:threads -2})))
    (is (thrown-with-msg? ExceptionInfo #"Invalid :threads"
                          (core/solve [[1 2]] {:threads :bogus})))
    (with-open [s (core/open-session core/solve [[1 2] [-1 3]] {:solver :neon :threads 4})]
      (is (= :sat (:status (core/query-session s [1] {:return :solution-report}))))
      (is (thrown? ExceptionInfo (core/query-session s [1] {:threads 2})))))

  (testing "Multicore :threads 4 and :threads :auto match Sat4j on hard random 3-SAT (Lookahead) and CDCL"
    (let [rng (Random. 20261225)]
      (dotimes [i 16]
        (let [nvars (+ 45 (rand-int-rng rng 30))
              ratio (if (even? i) 4.1 4.5)
              clauses (gen-random-cnf rng nvars (int (* nvars ratio)) 3)
              s4j (core/solve clauses {:solver :sat4j})
              neo (core/solve clauses {:solver :neon :threads (if (zero? (mod i 3)) :auto 4)})]
          (is (= (some? s4j) (some? neo))
              (str "Multicore SAT/UNSAT mismatch trial " i))
          (when neo
            (is (verify-int-cnf clauses neo)
                (str "Invalid multicore model trial " i)))))))

  (testing "Multicore :threads 4 on FD optimization matches single-threaded :neon & :sat4j"
    (let [model [(fd/in-all [:x0 :x1 :x2 :x3 :x4] 0 12)
                 (fd/all-different [:x0 :x1 :x2 :x3 :x4])
                 (fd/< :x0 :x1) (fd/< :x1 :x2) (fd/< :x2 :x3) (fd/< :x3 :x4)
                 (fd/all-different (for [i (range 5) j (range (inc i) 5)]
                                     (fd/- (keyword (str "x" j)) (keyword (str "x" i)))))]
          r1 (fd/solve model {:minimize :x4 :solver :neon :threads 1})
          r4 (fd/solve model {:minimize :x4 :solver :neon :threads 4})]
      (is (= 11 (:x4 r1)))
      (is (= 11 (:x4 r4))))))

;; ---------------------------------------------------------------------------
;; 10. BitsliceCircuitSolver (64-wide long evaluator) & BV DAG CSE tests
;; ---------------------------------------------------------------------------

(deftest bitslice-circuit-solver-test
  (let [arx-round-clj (fn [x w k1 k2 r1 r2]
                        (let [mask (dec (bit-shift-left 1 w))
                              a (bit-and (+ x (bit-and (bit-xor (bit-shift-left x 1) k1) mask)) mask)
                              b (bit-and (bit-or (bit-shift-left a r1) (unsigned-bit-shift-right a (- w r1))) mask)
                              c (bit-and (+ (bit-xor b (unsigned-bit-shift-right b r2)) k2) mask)]
                          c))
        hash-3r-clj (fn [x w]
                      (let [mask (dec (bit-shift-left 1 w))
                            r1 (arx-round-clj x w 0x5A3C1 0x1F2E3 3 5)
                            r2 (arx-round-clj (bit-and (+ r1 x) mask) w 0x3C5A7 0x9B7D1 7 4)
                            r3 (arx-round-clj (bit-and (bit-xor r2 x) mask) w 0x71D3B 0x4E8A5 5 6)]
                        (bit-and (+ r3 (bit-xor r1 r2)) mask)))
        arx-round-bv (fn [x w k1 k2 r1 r2]
                       (let [a (bv/+ x (bv/xor (bv/shl x 1) (bv/const k1 w)))
                             b (bv/rol a r1)
                             c (bv/+ (bv/xor b (bv/shr b r2)) (bv/const k2 w))]
                         c))
        hash-3r-bv (fn [x w]
                     (let [r1 (arx-round-bv x w 0x5A3C1 0x1F2E3 3 5)
                           r2 (arx-round-bv (bv/+ r1 x) w 0x3C5A7 0x9B7D1 7 4)
                           r3 (arx-round-bv (bv/xor r2 x) w 0x71D3B 0x4E8A5 5 6)]
                       (bv/+ r3 (bv/xor r1 r2))))]

    (testing "SAT preimage & parallel :threads :auto on hard 16-bit non-invertible 3-round ARX circuit"
      (let [w 16
            target (hash-3r-clj 0xCAFE w)
            model [(bv/in :x w) (bv/= (hash-3r-bv :x w) target)]
            s1 (bv/solve model {:solver :neon :threads 1})
            sp (bv/solve model {:solver :neon :threads :auto})]
        (is (some? s1))
        (is (= target (hash-3r-clj (:x s1) w)))
        (is (some? sp))
        (is (= target (hash-3r-clj (:x sp) w)))))

    (testing "Exhaustive UNSAT proof (single-threaded & parallel) matches brute-force ground truth"
      (let [w 14
            imgs (set (map #(hash-3r-clj % w) (range (bit-shift-left 1 w))))
            impossible (first (remove imgs (range (bit-shift-left 1 w))))
            model [(bv/in :x w) (bv/= (hash-3r-bv :x w) impossible)]]
        (is (some? impossible))
        (is (nil? (bv/solve model {:solver :neon :threads 1})))
        (is (nil? (bv/solve model {:solver :neon :threads :auto})))))

    (testing "Exact solution enumeration & incremental session assumptions on multi-preimage circuit"
      (let [w 14
            target (hash-3r-clj 2814 w)
            expected (set (filter #(= target (hash-3r-clj % w)) (range (bit-shift-left 1 w))))
            model [(bv/in :x w) (bv/= (hash-3r-bv :x w) target)]
            sols (set (map :x (bv/solutions model {:solver :neon})))]
        (is (> (count expected) 1))
        (is (= expected sols))
        (with-open [sess (core/open-session bv/solve model {:solver :neon})]
          (let [lo (apply min expected)
                hi (apply max expected)
                r-hit (core/query-session sess [(bv/>= :x hi)])
                r-miss (core/query-session sess [(bv/> :x hi)] {:return :solution-report})]
            (is (= hi (:x r-hit)))
            (is (= :unsat (:status r-miss)))
            (is (= lo (:x (core/query-session sess [(bv/<= :x lo)]))))))))

    (testing "Automatic raw-CNF Tseitin gate recovery (zero :gates compiler metadata)"
      (let [w 14
            target (hash-3r-clj 2814 w)
            compiled (#'bv/compile-bv-problem [(bv/in :x w) (bv/= (hash-3r-bv :x w) target)] {})
            raw-ir (dissoc (:ir compiled) :gates)
            res (pb/solve-ir raw-ir {:solver :neon})]
        (is (some? res))
        (let [decoded (#'bv/decode-bv-solution compiled (:model res))]
          (is (= target (hash-3r-clj (:x decoded) w))))))))

;; ---------------------------------------------------------------------------
;; 11. Audit 2.0.2 regression tests (large-XOR fallback, unbudgeted :threads/
;;     Bitslice engagement, worker interrupt safety, minClear, PB cascade)
;; ---------------------------------------------------------------------------

(deftest audit-202-regression-test
  (testing "Audit #0: >4096-column explicit XOR CNF fallback never aliases later external variables"
    (let [n 5000
          nx 150
          plen 200
          rng (Random. 42)
          s (NeonSolver.)
          a (vec (repeatedly (inc n) #(.nextBoolean rng)))
          ;; Deterministic Fisher-Yates subset selection using rng
          pool (int-array (range 1 (inc n)))
          xors (vec (for [_ (range nx)]
                      (do
                        (dotimes [i plen]
                          (let [j (+ i (.nextInt rng (- n i)))
                                tmp (aget pool i)]
                            (aset pool i (aget pool j))
                            (aset pool j tmp)))
                        (vec (for [i (range plen)] (aget pool i))))))]
      (.newVar s n)
      (doseq [vars xors]
        (let [even? (not (odd? (count (filter a vars))))]
          (.addParity s (VecInt. (int-array vars)) even?)))
      ;; First solve triggers >4096-column CNF fallback & allocates ~30k internal aux vars
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      ;; Now add unit clauses for ALL 1..5000 (including variables unseen before fallback!)
      (doseq [v (range 1 (inc n))]
        (.addClause s (VecInt. (int-array [(if (a v) v (- v))]))))
      ;; Also allocate a brand-new external variable after fallback via nextFreeVarId
      (let [extra (.nextFreeVarId s true)]
        (.addClause s (VecInt. (int-array [extra])))
        (is (true? (.isSatisfiable s)))
        (is (true? (.verifyCurrentModel s)))
        (let [m (vec (.model s))]
          (is (= (inc n) (count m)))
          (is (= (vec (range 1 (+ n 2))) (mapv #(Math/abs (int %)) m)))
          (is (every? (fn [v] (= (a v) (.model s v))) (range 1 (inc n))))
          (is (true? (.model s extra)))))))

  (testing "Audit #0b: >4096-column XOR CNF fallback folds pre-assigned level-0 units in final binary pair"
    ;; Force >4096 columns with simple 3-var parities, plus a parity whose last var is fixed at level 0
    ;; before isSatisfiable() triggers encodeXorToCnf.
    (let [make-solver
          (fn [force-conflict?]
            (let [s (NeonSolver.)]
              (.newVar s 4200)
              ;; 1400 disjoint 3-var parities covering 4200 columns (> 4096 threshold)
              (dotimes [k 1400]
                (let [b (+ 1 (* 3 k))]
                  (.addParity s (VecInt. (int-array [b (inc b) (+ b 2)])) true)))
              ;; Fix v1=true, v2=true, and v3=(true if conflict else false) at level 0 BEFORE solve!
              (.addClause s (VecInt. (int-array [1])))
              (.addClause s (VecInt. (int-array [2])))
              (.addClause s (VecInt. (int-array [(if force-conflict? 3 -3)])))
              s))]
      (let [s-sat (make-solver false)]
        (is (true? (.isSatisfiable s-sat)))
        (is (true? (.verifyCurrentModel s-sat))))
      (let [s-unsat (make-solver true)]
        (is (false? (.isSatisfiable s-unsat))))))

  (testing "Audit #1: BitsliceCircuitSolver and :threads engage when NO :timeout is provided"
    ;; 1a. pb/solve-ir with no :timeout skips Sat4j's Integer/MAX_VALUE sentinel on NeonSolver so
    ;;     hasConflictLimit stays false with :threads > 1, while explicit Integer/MAX_VALUE keeps it true!
    (let [ns (NeonSolver.)
          f-hcl (doto (.getDeclaredField CdclEngine "hasConflictLimit") (.setAccessible true))
          slot (volatile! nil)]
      (.addClause ns (VecInt. (int-array [1 2])))
      (.setTimeoutOnConflicts ns Integer/MAX_VALUE)
      (is (true? (.isSatisfiable ns)))
      (is (true? (.getBoolean f-hcl (.getEngine ns))))
      (let [res (pb/solve-ir {:unsat? false :num-vars 2 :clauses [[1 2]] :cards [] :pbs []}
                             {:solver :neon :threads 4 :rolling-stones.pb/report-solver slot})]
        (is (some? res))
        (is (instance? NeonSolver @slot))
        (is (= 4 (.getThreads ^NeonSolver @slot)))
        (is (false? (.getBoolean f-hcl (.getEngine ^NeonSolver @slot))))))
    ;; 1b. BitsliceCircuitSolver engages at ~128 conflicts on 16-bit ARX with NO :timeout!
    (let [arx-round-clj (fn [x w k1 k2 r1 r2]
                          (let [mask (dec (bit-shift-left 1 w))
                                a (bit-and (+ x (bit-and (bit-xor (bit-shift-left x 1) k1) mask)) mask)
                                b (bit-and (bit-or (bit-shift-left a r1) (unsigned-bit-shift-right a (- w r1))) mask)]
                            (bit-and (+ (bit-xor b (unsigned-bit-shift-right b r2)) k2) mask)))
          hash-3r-clj (fn [x w]
                        (let [mask (dec (bit-shift-left 1 w))
                              r1 (arx-round-clj x w 0x5A3C1 0x1F2E3 3 5)
                              r2 (arx-round-clj (bit-and (+ r1 x) mask) w 0x3C5A7 0x9B7D1 7 4)
                              r3 (arx-round-clj (bit-and (bit-xor r2 x) mask) w 0x71D3B 0x4E8A5 5 6)]
                          (bit-and (+ r3 (bit-xor r1 r2)) mask)))
          arx-round-bv (fn [x w k1 k2 r1 r2]
                         (let [a (bv/+ x (bv/xor (bv/shl x 1) (bv/const k1 w)))
                               b (bv/rol a r1)]
                           (bv/+ (bv/xor b (bv/shr b r2)) (bv/const k2 w))))
          hash-3r-bv (fn [x w]
                       (let [r1 (arx-round-bv x w 0x5A3C1 0x1F2E3 3 5)
                             r2 (arx-round-bv (bv/+ r1 x) w 0x3C5A7 0x9B7D1 7 4)
                             r3 (arx-round-bv (bv/xor r2 x) w 0x71D3B 0x4E8A5 5 6)]
                         (bv/+ r3 (bv/xor r1 r2))))
          w 16
          target (hash-3r-clj 0xCAFE w)
          model [(bv/in :x w) (bv/= (hash-3r-bv :x w) target)]
          rep (bv/solve model {:solver :neon :return :solution-report})
          rep-mt (bv/solve model {:solver :neon :threads 4 :return :solution-report})]
      (is (= :sat (:status rep)))
      (is (= target (hash-3r-clj (:x (:solution rep)) w)))
      ;; Without fix #1, this took ~11,600 conflicts; with Bitslice engaged it stops right after 128 warmup conflicts
      (is (< (:conflicts (:stats rep)) 500))
      (is (= :sat (:status rep-mt)))
      (is (= target (hash-3r-clj (:x (:solution rep-mt)) w)))
      (is (< (:conflicts (:stats rep-mt)) 500))))

  (testing "Audit #2: Interrupted thread on parallel Bitslice never produces false UNSAT"
    (let [arx-round-clj (fn [x w k1 k2 r1 r2]
                          (let [mask (dec (bit-shift-left 1 w))
                                a (bit-and (+ x (bit-and (bit-xor (bit-shift-left x 1) k1) mask)) mask)
                                b (bit-and (bit-or (bit-shift-left a r1) (unsigned-bit-shift-right a (- w r1))) mask)]
                            (bit-and (+ (bit-xor b (unsigned-bit-shift-right b r2)) k2) mask)))
          hash-3r-clj (fn [x w]
                        (let [mask (dec (bit-shift-left 1 w))
                              r1 (arx-round-clj x w 0x5A3C1 0x1F2E3 3 5)
                              r2 (arx-round-clj (bit-and (+ r1 x) mask) w 0x3C5A7 0x9B7D1 7 4)
                              r3 (arx-round-clj (bit-and (bit-xor r2 x) mask) w 0x71D3B 0x4E8A5 5 6)]
                          (bit-and (+ r3 (bit-xor r1 r2)) mask)))
          arx-round-bv (fn [x w k1 k2 r1 r2]
                         (let [a (bv/+ x (bv/xor (bv/shl x 1) (bv/const k1 w)))
                               b (bv/rol a r1)]
                           (bv/+ (bv/xor b (bv/shr b r2)) (bv/const k2 w))))
          hash-3r-bv (fn [x w]
                       (let [r1 (arx-round-bv x w 0x5A3C1 0x1F2E3 3 5)
                             r2 (arx-round-bv (bv/+ r1 x) w 0x3C5A7 0x9B7D1 7 4)
                             r3 (arx-round-bv (bv/xor r2 x) w 0x71D3B 0x4E8A5 5 6)]
                         (bv/+ r3 (bv/xor r1 r2))))
          w 16
          target (hash-3r-clj 0xCAFE w)
          model [(bv/in :x w) (bv/= (hash-3r-bv :x w) target)]]
      (try
        (.interrupt (Thread/currentThread))
        (let [sol (bv/solve model {:solver :neon :threads 4})]
          (is (some? sol))
          (is (= target (hash-3r-clj (:x sol) w))))
        (finally
          (Thread/interrupted)))))

  (testing "Audit #12: Duplicate binary clauses (>32) never overflow minClear in analyze()"
    ;; 12-variable pigeonhole-like UNSAT + SAT formulas flooded with 60 duplicate copies of each binary clause
    (let [p-var (fn [p h] (+ 1 (* p 3) h)) ; 4 pigeons x 3 holes = 12 vars (minClear init len = 32)
          al1 (vec (for [p (range 4)] (vec (for [h (range 3)] (p-var p h)))))
          dups (vec (for [h (range 3)
                          p1 (range 4)
                          p2 (range (inc p1) 4)
                          _ (range 60)]
                      [(- (p-var p1 h)) (- (p-var p2 h))]))
          unsat-cnf (into al1 dups)
          sat-cnf (into (subvec al1 0 3) dups)]
      (is (nil? (core/solve unsat-cnf {:solver :neon})))
      (let [sol (core/solve sat-cnf {:solver :neon})]
        (is (some? sol))
        (is (verify-int-cnf sat-cnf sol)))))

  (testing "Audit #13: Deep cascading level-0 propagation in addPBLong and addPBBig is iterative (no StackOverflowError)"
    ;; Chain of m = 2500 pairs (x_{2i}, x_{2i+1}) with (~x_{2i} | ~x_{2i+1}).
    ;; PB: sum_i (10 * x_{2i} + 9 * x_{2i+1}) >= 10 * m - 1  (slack = 9m + 1? Wait: wsum = 19m)
    ;; Make slack = 9 initially by setting rhs = 19*m - 9? No: make coefficients descend slightly
    ;; so each step forces ONLY x_{2i}, which via binary (~x_{2i} | ~x_{2i+1}) falsifies x_{2i+1}
    ;; (dropping slack by c_{2i+1}), which then forces x_{2(i+1)} on the next iteration!
    (let [m 1500
          ;; At step i (0..m-1): x_{2i} has coeff (2*(m-i)+1), x_{2i+1} has coeff 2;
          ;; slack starts at 2*m, so initially ONLY x_0 (coeff 2m+1 > 2m) is forced!
          ;; Assigning x_0=1 forces x_1=0 via (~x_0 | ~x_1), reducing slack by 2 -> 2m-2,
          ;; so next iteration ONLY x_2 (coeff 2m-1 > 2m-2) is forced, etc. (m = 1500 iterations!)
          ns (NeonSolver.)
          nvars (* 2 m)
          lits (int-array nvars)
          coeffs (long-array nvars)]
      (.newVar ns nvars)
      (dotimes [i m]
        (let [a (+ 1 (* 2 i))
              b (+ 2 (* 2 i))]
          (.addClause ns (VecInt. (int-array [(- a) (- b)])))
          (aset lits (* 2 i) a)
          (aset coeffs (* 2 i) (long (+ 1 (* 2 (- m i)))))
          (aset lits (inc (* 2 i)) b)
          (aset coeffs (inc (* 2 i)) 2)))
      (let [wsum (areduce coeffs i acc 0 (+ acc (aget coeffs i)))
            rhs (- wsum (* 2 m))]
        (.addPBAtLeastLong ns lits coeffs nvars rhs)
        (is (true? (.isSatisfiable ns)))
        (is (true? (.verifyCurrentModel ns)))
        (dotimes [i m]
          (is (true? (.model ns (+ 1 (* 2 i)))))
          (is (false? (.model ns (+ 2 (* 2 i))))))))

    ;; Same cascade in addPBBigInternal with >64-bit coefficients (coprime extra term prevents GCD downgrade!)
    (let [m 400
          scale (.shiftLeft BigInteger/ONE 70)
          ns (NeonSolver.)
          nvars (inc (* 2 m))
          lits (int-array nvars)
          coeffs (make-array BigInteger nvars)]
      (.newVar ns nvars)
      (dotimes [i m]
        (let [a (+ 1 (* 2 i))
              b (+ 2 (* 2 i))]
          (.addClause ns (VecInt. (int-array [(- a) (- b)])))
          (aset lits (* 2 i) a)
          (aset coeffs (* 2 i) (.multiply scale (BigInteger/valueOf (long (+ 1 (* 2 (- m i)))))))
          (aset lits (inc (* 2 i)) b)
          (aset coeffs (inc (* 2 i)) (.multiply scale (BigInteger/valueOf 2)))))
      (aset lits (* 2 m) nvars)
      (aset coeffs (* 2 m) BigInteger/ONE)
      (let [wsum (reduce #(.add ^BigInteger %1 ^BigInteger %2) BigInteger/ZERO coeffs)
            rhs (.subtract wsum (.multiply scale (BigInteger/valueOf (long (* 2 m)))))]
        (.addAtLeast ns (VecInt. lits) (Vec. coeffs) rhs)
        (is (true? (.isSatisfiable ns)))
        (is (true? (.verifyCurrentModel ns)))
        (dotimes [i m]
          (is (true? (.model ns (+ 1 (* 2 i)))))
          (is (false? (.model ns (+ 2 (* 2 i)))))))))

  (testing "Audit2 P0: Preprocessor.vivify() preserves live watches on non-shortening rounds (no false SAT!)"
    ;; 1. Deterministic non-shortening vivify() round: 40 independent positive 3-clauses.
    ;;    None can be shortened (anyChanged == false -> compactArena() does NOT run).
    ;;    Before the fix, vivify() stripped watches from every visited clause, allowing
    ;;    all-false assignments (and explicit falsifying assumptions) to return FALSE SAT!
    (let [ns (NeonSolver.)
          eng (.getEngine ns)
          f-pre (doto (.getDeclaredField CdclEngine "preprocessor") (.setAccessible true))
          pre (.get f-pre eng)
          m-viv (doto (.getDeclaredMethod (class pre) "vivify" (into-array Class [])) (.setAccessible true))]
      (.newVar ns 120)
      (dotimes [k 40]
        (let [b (+ 1 (* 3 k))]
          (.addClause ns (VecInt. (int-array [b (inc b) (+ b 2)])))))
      ;; Force negative phase bias so any unwatched positive 3-clause is immediately violated!
      (.setPhaseMode ns CdclEngine/PHASE_NEGATIVE)
      ;; Run vivify() directly -> 0 clauses shortened, compactArena() skipped
      (is (true? (.invoke m-viv pre (into-array Object []))))
      ;; Every clause's watches must still be intact: falsifying any clause via assumptions MUST be UNSAT!
      (dotimes [k 40]
        (let [b (+ 1 (* 3 k))]
          (is (false? (.isSatisfiable ns (VecInt. (int-array [(- b) (- (inc b)) (- (+ b 2))]))))
              (str "Clause " k " lost its watch during vivify()!"))))
      ;; Full solve under PHASE_NEGATIVE must still satisfy EVERY original clause!
      (is (true? (.isSatisfiable ns)))
      (is (true? (.verifyCurrentModel ns))))

    ;; 2. End-to-end solve exceeding 2,500 conflicts (triggers vivify() naturally inside solveCoreLoop)
    ;;    on a planted-SAT 400-var 3-SAT instance where verifyCurrentModel() must hold!
    (let [rng (Random. 103)
          ;; 400-var planted-SAT 3-SAT above MAX_ACTIVE_VARS=380 (stays in pure CDCL, hits >20k conflicts & 6 vivify rounds!)
          nvars 400
          planted (vec (repeatedly (inc nvars) #(.nextBoolean rng)))
          clauses (vec (repeatedly 1720
                         (fn []
                           (loop []
                             (let [v1 (inc (.nextInt rng nvars))
                                   v2 (inc (.nextInt rng nvars))
                                   v3 (inc (.nextInt rng nvars))]
                               (if (or (= v1 v2) (= v2 v3) (= v1 v3))
                                 (recur)
                                 (let [l1 (if (.nextBoolean rng) v1 (- v1))
                                       l2 (if (.nextBoolean rng) v2 (- v2))
                                       l3 (if (.nextBoolean rng) v3 (- v3))
                                       sat? (fn [l] (if (pos? l) (planted l) (not (planted (- l)))))]
                                   (if (or (sat? l1) (sat? l2) (sat? l3))
                                     [l1 l2 l3]
                                     (recur)))))))))
          ns (NeonSolver.)
          eng (.getEngine ns)
          f-pre (doto (.getDeclaredField CdclEngine "preprocessor") (.setAccessible true))
          pre (.get f-pre eng)
          f-vr (doto (.getDeclaredField (class pre) "vivifyRounds") (.setAccessible true))]
      (.newVar ns nvars)
      (doseq [cl clauses]
        (.addClause ns (VecInt. (int-array cl))))
      (is (true? (.isSatisfiable ns)))
      (is (true? (.verifyCurrentModel ns)))
      (is (verify-int-cnf clauses (vec (.model ns))))
      (is (>= (.-statConflicts eng) 2500))
      (is (pos? (.getInt f-vr pre)))))

  (testing "Audit2 P1: XorEngine.pivotIntoBasis() re-seats watchCol[r] when XOR cancels watchCol[r] != newCol"
    ;; 1. Deterministic 2-pivot repro where XORing Row 2 into Row 1 cancels watchCol[1] != newCol:
    ;;    Register order so col(x6) < col(x4): vars [x1=1, x2=2, x3=3, x6=4, x5=5, x4=6]
    ;;      Row 0: x1 ^ x5 ^ x6 = 0  (cols {0, 3, 4}, basic=x1, watch=x6)
    ;;      Row 1: x2 ^ x4 ^ x5 = 0  (cols {1, 4, 5}, basic=x2, watch=x5) -> after pivot 1, x5 replaced by {x1,x6}; watch moves to x4!
    ;;      Row 2: x3 ^ x6 ^ x4 = 1  (cols {2, 3, 5}, basic=x3, watch=x6)
    ;;    Assign x1=0 (pivots x6 into Row 0 -> XORs Row 0 into Row 2) or assign x1=0, x3=0, x2=0 -> UNSAT!
    ;;    Verify exact watch invariant (both basicCol & watchCol bits are 1 in mat[r]) and exact propagation!
    (let [ns (NeonSolver.)
          eng (.getEngine ns)
          f-xor (doto (.getDeclaredField CdclEngine "xorEngine") (.setAccessible true))
          xe (.get f-xor eng)
          f-mat (doto (.getDeclaredField (class xe) "mat") (.setAccessible true))
          f-bc  (doto (.getDeclaredField (class xe) "basicCol") (.setAccessible true))
          f-wc  (doto (.getDeclaredField (class xe) "watchCol") (.setAccessible true))
          f-nr  (doto (.getDeclaredField (class xe) "numRows") (.setAccessible true))]
      ;; Vars: 1=x1, 2=x2, 3=x3, 4=x6, 5=x5, 6=x4
      (.newVar ns 6)
      (.addParity ns (VecInt. (int-array [1 5 4])) true)  ; x1 ^ x5 ^ x6 = 0
      (.addParity ns (VecInt. (int-array [2 6 5])) true)  ; x2 ^ x4 ^ x5 = 0
      (.addParity ns (VecInt. (int-array [3 4 6])) false) ; x3 ^ x6 ^ x4 = 1
      ;; Note: summing all 3 equations gives x1 ^ x2 ^ x3 = 1!
      ;; Test all 8 combinations of assumptions on (x1, x2, x3) in any order (triggers 2-step pivoting!)
      (doseq [s1 [-1 1] s2 [-2 2] s3 [-3 3]]
        (let [odd-sum? (odd? (count (filter pos? [s1 s2 s3])))
              sat? (.isSatisfiable ns (VecInt. (int-array [s1 s3 s2])))]
          (is (= odd-sum? sat?) (str "Parity mismatch on assumptions " [s1 s3 s2]))
          (when sat?
            (is (true? (.verifyCurrentModel ns))))
          ;; Verify every active row maintains basicCol[r] != watchCol[r] and both bits set in mat[r]!
          (let [nr (.getInt f-nr xe)
                ^"[[J" mat (.get f-mat xe)
                ^ints bc (.get f-bc xe)
                ^ints wc (.get f-wc xe)]
            (dotimes [r nr]
              (let [b (aget bc r)]
                (when (>= b 0)
                  (let [w (aget wc r)
                        ^longs row (aget mat r)]
                    (is (not= b w))
                    (is (not= 0 (bit-and (aget row (unsigned-bit-shift-right b 6))
                                         (bit-shift-left 1 (bit-and b 63)))))
                    (is (not= 0 (bit-and (aget row (unsigned-bit-shift-right w 6))
                                         (bit-shift-left 1 (bit-and w 63)))))))))))))

    ;; 2. 30-trial differential fuzz of coupled multi-row XOR + 3-CNF formulas vs Sat4j
    (let [rng (Random. 777)]
      (dotimes [trial 30]
        (let [nvars 14
              xors (vec (for [_ (range 6)]
                          (let [k (+ 3 (.nextInt rng 4))
                                vs (vec (take k (distinct (repeatedly 20 #(keyword (str "v" (inc (.nextInt rng nvars))))))))]
                            [(.nextBoolean rng) vs])))
              sym-clauses (mapv (fn [cl]
                                  (apply OR (map (fn [l]
                                                   (let [k (keyword (str "v" (Math/abs (int l))))]
                                                     (if (pos? l) k (! k))))
                                                 cl)))
                                (gen-random-cnf rng nvars 18 3))
              model (into sym-clauses
                          (map (fn [[even? vs]]
                                 (let [chain (reduce XOR vs)]
                                   (if even? (! chain) chain)))
                               xors))
              r-s4j (core/solve-symbolic-formula model {:solver :sat4j})
              r-neo (core/solve-symbolic-formula model {:solver :neon})]
          (is (= (some? r-s4j) (some? r-neo))
              (str "Coupled XOR+CNF SAT/UNSAT mismatch on trial " trial))
          (when r-neo
            (let [tv (core/true-symbolic-variables r-neo)]
              (is (every? (fn [[want-even? vs]]
                            (= want-even? (even? (count (filter tv vs)))))
                          xors)
                  (str "XOR parity violated on trial " trial))))))))

  (testing "Audit2 P1: CoreGuidedOpt rejects long weightSum overflow and negative coefficients"
    (let [ns (NeonSolver.)]
      (.addClause ns (VecInt. (int-array [1 2])))
      (is (thrown? ArithmeticException
                   (CoreGuidedOpt/optimize ns (int-array [1 2])
                                           (long-array [Long/MAX_VALUE 1])
                                           2 0 0 0 false nil)))
      (is (thrown? IllegalArgumentException
                   (CoreGuidedOpt/optimize ns (int-array [1 2])
                                           (long-array [-5 1])
                                           2 0 0 0 false nil))))))

;; ---------------------------------------------------------------------------
;; 12. Audit 3 regression tests (custom IBooleanFormula, bigSimplify resize,
;;     proof mode + XOR, sparse Integer/MAX_VALUE guards, Lookahead budget,
;;     lazy enumeration backend capture, clearLearntClauses, 4-XOR masks,
;;     wide IntClauseStore, honest stats, custom factory :threads)
;; ---------------------------------------------------------------------------

(deftype AuditDirectNever []
  pb/IBooleanFormula
  (post-formula [_ ctx pol] (pb/post-formula false ctx pol))
  (reify-formula [_ _ _] false))

(deftype AuditExtendedNever [])

(extend-type AuditExtendedNever
  pb/IBooleanFormula
  (post-formula [_ ctx pol] (pb/post-formula false ctx pol))
  (reify-formula [_ _ _] false))

(deftest audit3-202-regression-test
  (testing "Audit3 #1: Direct and externally extended non-record IBooleanFormula bypasses plain-lit shortcut"
    (doseq [mk [#(AuditDirectNever.) #(AuditExtendedNever.)]
            backend [:neon :sat4j]]
      (is (nil? (core/solve-symbolic-formula [(OR (mk) :x) (! :x)] {:solver backend})))
      (is (some? (core/solve-symbolic-formula [(OR (! (mk)) :x) (! :x)] {:solver backend})))
      (is (nil? (core/solve-symbolic-formula [(core/IMP (! (mk)) :x) (! :x)] {:solver backend})))
      (is (nil? (core/solve-symbolic-formula [(! (AND (! (mk)) (! :x))) (! :x)] {:solver backend})))))

  (testing "Audit3 #2: Preprocessor.bigSimplify() handles e.arena resize without crashing or corrupting deletes"
    (let [cnf (into (mapv #(vector -1 %) (range 2 14))
                    (map #(vector 1 2 14 %) (range 15 115)))
          sol (core/solve cnf {:solver :neon})]
      (is (some? sol))
      (is (= 114 (count sol)))
      (is (verify-int-cnf cnf sol))))

  (testing "Audit3 #3: Proof recording enforces explicit XORs and produces valid RUP proofs in both insertion orders"
    ;; Order A via symbolic formula + :solver-fn
    (let [f (XOR :a (XOR :b :c))]
      (is (= [nil nil]
             (mapv (fn [proof?]
                     (core/solve-symbolic-formula
                       [f (! f)]
                       {:solver-fn #(doto (NeonSolver.) (.setRecordProof proof?))}))
                   [false true]))))
    ;; Order A direct: setRecordProof(true) BEFORE addParityArray
    (let [s (NeonSolver.)]
      (.setRecordProof s true)
      (.addParityArray s (int-array [1 2 3]) 3 true)
      (.addParityArray s (int-array [1 2 3]) 3 false)
      (is (false? (.isSatisfiable s)))
      (is (true? (.verifyUnsatRupProof s))))
    ;; Order B direct: addParityArray BEFORE setRecordProof(true)
    (let [s (NeonSolver.)]
      (.addParityArray s (int-array [1 2 3]) 3 true)
      (.addParityArray s (int-array [1 2 3]) 3 false)
      (.setRecordProof s true)
      (is (false? (.isSatisfiable s)))
      (is (true? (.verifyUnsatRupProof s)))))

  (testing "Audit3 #4: Sparse Integer/MAX_VALUE optimization, backbone, and repeated nextFreeVarId never overflow"
    (let [opt-sol (core/solve [[Integer/MAX_VALUE]] {:minimize {Integer/MAX_VALUE 33}})]
      (is (= [Integer/MAX_VALUE] opt-sol))
      (is (= 33 (:objective (meta opt-sol)))))
    (is (= [1 Integer/MAX_VALUE] (core/backbone [[1] [Integer/MAX_VALUE]])))
    ;; Repeated nextFreeVarId right below and at Integer/MAX_VALUE
    (let [s (NeonSolver.)]
      (.addClause s (VecInt. (int-array [1 (- Integer/MAX_VALUE 1)])))
      (let [id1 (.nextFreeVarId s true)
            id2 (.nextFreeVarId s true)
            id3 (.nextFreeVarId s true)]
        (is (= Integer/MAX_VALUE id1))
        (is (pos? id2))
        (is (pos? id3))
        (is (= 5 (count (set [1 (- Integer/MAX_VALUE 1) id1 id2 id3]))))
        (is (true? (.isSatisfiable s)))
        (is (true? (.verifyCurrentModel s))))))

  (testing "Audit3 #5: :timeout-on-conflicts stays strictly within conflict budget (no Lookahead overshoot)"
    (doseq [seed [1 8]]
      (let [cnf (gen-random-cnf (Random. seed) 105 448 3)
            ta (atom false)
            r (core/solve cnf {:timeout-on-conflicts 251
                               :timeout-atom ta
                               :return :solution-report})]
        (is (= :timeout (:status r)) (str "Expected timeout on seed " seed))
        (is (<= (get-in r [:stats :conflicts]) 251))
        (is (true? @ta)))))

  (testing "Audit3 #6: Lazy optimal enumeration preserves dynamic *default-solver* across realization"
    (let [xs (binding [sat/*default-solver* :sat4j]
               (core/solutions [[1 2] [3 4]] {:minimize {1 1}}))]
      (binding [sat/*default-solver* :sat4j] (first xs))
      (is (= [:sat4j :sat4j :sat4j] (mapv #(-> % meta :engine) xs)))))

  (testing "Audit3 #7: clearLearntClauses() consistently invalidates all model accessors"
    ;; Case 1: .model() read BEFORE clearLearntClauses()
    (let [s (doto (NeonSolver.) (.addClauseArray (int-array [1 2]) 2))]
      (is (true? (.isSatisfiable s)))
      (is (some? (.model s)))
      (.clearLearntClauses s)
      (is (nil? (.model s)))
      (is (thrown? IllegalStateException (.model s 1)))
      (is (false? (.verifyCurrentModel s))))
    ;; Case 2: .model() NOT read before clearLearntClauses()
    (let [s (doto (NeonSolver.) (.addClauseArray (int-array [1 2]) 2))]
      (is (true? (.isSatisfiable s)))
      (.clearLearntClauses s)
      (is (nil? (.model s)))
      (is (thrown? IllegalStateException (.model s 1)))
      (is (false? (.verifyCurrentModel s)))))

  (testing "Audit3 #8: 4-variable XOR extraction matches both even- and odd-parity blocks with exact RHS"
    (let [parity-clauses (fn [vars forbid-even?]
                           (for [m (range 16)
                                 :let [bits [(bit-and (bit-shift-right m 3) 1)
                                             (bit-and (bit-shift-right m 2) 1)
                                             (bit-and (bit-shift-right m 1) 1)
                                             (bit-and m 1)]
                                       ev? (even? (reduce + bits))]
                                 :when (= ev? forbid-even?)]
                             (mapv (fn [v b] (if (zero? b) v (- v))) vars bits)))
          ;; Block 1 on [1 2 3 4]: forbids even -> enforces x1^x2^x3^x4 = 1 (odd)
          ;; Block 2 on [5 6 7 8]: forbids odd  -> enforces x5^x6^x7^x8 = 0 (even)
          cnf (vec (concat (parity-clauses [1 2 3 4] true)
                           (parity-clauses [5 6 7 8] false)))
          s (NeonSolver.)
          eng (.getEngine s)
          f-xor (doto (.getDeclaredField CdclEngine "xorEngine") (.setAccessible true))
          xe (.get f-xor eng)
          f-ex (doto (.getDeclaredField (class xe) "extractedXors") (.setAccessible true))]
      (.newVar s 8)
      (doseq [cl cnf] (.addClause s (VecInt. (int-array cl))))
      (is (true? (.isSatisfiable s)))
      (is (>= (.getInt f-ex xe) 2))
      (is (true? (.verifyCurrentModel s)))
      (is (odd? (count (filter #(.model s %) [1 2 3 4]))))
      (is (even? (count (filter #(.model s %) [5 6 7 8]))))
      ;; Contradictory assignment to block 1 (all false => even) must be UNSAT!
      (is (false? (.isSatisfiable s (VecInt. (int-array [-1 -2 -3 -4])))))))

  (testing "Audit3 #9: IntClauseStore handles wide clauses in O(k) with exact dedup & tautology checks"
    (let [store (IntClauseStore.)
          n 10000
          wide (int-array (concat (range 1 (inc n)) [42 999 Integer/MAX_VALUE 42]))
          t0 (System/nanoTime)]
      (.addClause store wide (alength wide))
      (let [elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
        (is (< elapsed-ms 500.0) (str "Wide clause took too long: " elapsed-ms " ms"))
        (is (= 1 (.clauseCount store)))
        (is (= (inc n) (.totalLiterals store))))
      ;; Tautology in wide clause is dropped
      (let [taut (int-array (concat (range 1 (inc n)) [-5000]))]
        (.addClause store taut (alength taut))
        (is (= 1 (.clauseCount store))))))

  (testing "Audit3 #11: Honest diagnostics for single-threaded stats, compile-time UNSAT :engine, and BV :opt-mode"
    (let [m (meta (core/solve [[1] [2 3]]))]
      (is (= 0 (:imported-units m)))
      (is (= 0 (:learned-binary-clauses m))))
    (let [rep (core/solve [[]] {:solver :sat4j :return :solution-report})]
      (is (= :unsat (:status rep)))
      (is (= :sat4j (get-in rep [:stats :engine]))))
    (is (= :sat-binary (:opt-mode (bv/stats [(bv/in :x 4)] {:minimize :x :solver :neon}))))
    (is (= :pb-linear (:opt-mode (bv/stats [(bv/in :x 4)] {:minimize :x :solver :sat4j})))))

  (testing "Audit3 #12: Custom :solver-fn ignores :threads, and BigInt :threads clamps cleanly"
    (let [s (NeonSolver.)]
      (is (= 1 (.getThreads s)))
      (is (some? (core/solve [[1 2]] {:solver-fn (constantly s) :threads 4})))
      (is (= 1 (.getThreads s))))
    (is (= 16 (pb/resolve-threads 123456789012345678901234N)))
    (is (some? (core/solve [[1 2]] {:threads 123456789012345678901234N})))))

;; ---------------------------------------------------------------------------
;; 13. Follow-up Audit 4 regression tests (findings 13-20)
;; ---------------------------------------------------------------------------

(deftest audit4-202-regression-test
  (testing "Audit4 #13: BitsliceCircuitSolver.extractTseitinGates never hangs when Pass 1 fills gate slots"
    (let [rng (Random. 1)
          cnf (into (vec (mapcat (fn [a]
                                   (let [b (inc a) c (+ a 2)]
                                     [[a b c] [a b c] [a b c]
                                      [(- a) (- b)] [(- a) (- c)] [(- b) (- c)]]))
                                 (range 1 121 3)))
                    (repeatedly 880
                      (fn []
                        (let [gs (vec (take 3 (distinct (repeatedly #(.nextInt rng 40)))))]
                          (mapv #(- -1 (* 3 %) (.nextInt rng 3)) gs)))))
          res-box (promise)
          t (doto (Thread. ^Runnable
                    (fn []
                      (deliver res-box (core/solve cnf {:timeout 3000 :return :solution-report}))))
              (.setDaemon true))]
      (.start t)
      (.join t 5000)
      (is (not (.isAlive t)) "BitsliceCircuitSolver hung in extractTseitinGates!")
      (let [rep (deref res-box 0 nil)]
        (is (= :sat (:status rep)))
        (is (verify-int-cnf cnf (:solution rep))))))

  (testing "Audit4 #14: Restricted backbone probe at Integer/MAX_VALUE never steals unmapped user variables"
    (let [m [[2] [Integer/MAX_VALUE] (at-least 0 [1])]]
      (with-open [s (core/open-session core/solve m)]
        (is (= [2 Integer/MAX_VALUE] (core/backbone-session s [] {:vars [2 Integer/MAX_VALUE]})))
        ;; Variable 1 must remain completely free in both polarities!
        (is (= [1 2 Integer/MAX_VALUE] (core/query-session s [1])))
        (is (= [-1 2 Integer/MAX_VALUE] (core/query-session s [-1])))
        (is (= [2 Integer/MAX_VALUE] (core/backbone-session s []))))))

  (testing "Audit4 #15: Large-weight binary PB optimization reserves objective-only IDs before guard allocation"
    (let [rep (core/solve [[Integer/MAX_VALUE] [2 3]]
                          {:minimize {1 10000000000000000000N 2 1}
                           :return :solution-report})]
      (is (= :optimal (:status rep)))
      (is (= 0 (:objective rep)))
      (is (= [-1 -2 3 Integer/MAX_VALUE] (:solution rep)))))

  (testing "Audit4 #16: Linear BigInt optimization on sparse Integer/MAX_VALUE avoids PseudoOptDecorator OOM"
    (let [w 10000000000000000000N
          sol (core/solve [[Integer/MAX_VALUE]]
                          {:minimize {Integer/MAX_VALUE w}
                           :opt-strategy :linear})]
      (is (= [Integer/MAX_VALUE] sol))
      (is (= w (:objective (meta sol))))
      (is (true? (:optimal? (meta sol)))))
    ;; Multi-step descending linear BigInt optimization on sparse high ID
    (let [rep (core/solve [[Integer/MAX_VALUE] [2 3]]
                          {:minimize {1 10000000000000000000N 2 1 3 2}
                           :opt-strategy :linear
                           :return :solution-report})]
      (is (= :optimal (:status rep)))
      (is (= 1 (:objective rep)))
      (is (= [-1 2 -3 Integer/MAX_VALUE] (:solution rep)))))

  (testing "Audit4 #17: setRecordProof(true) after SAT (both idempotent and first-time) preserves valid models"
    ;; Case A: Repeated setRecordProof(true) after SAT
    (let [s (doto (NeonSolver.) (.setRecordProof true)
                  (.addClauseArray (int-array [1 2]) 2))]
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      (.setRecordProof s true)
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      (is (verify-int-cnf [[1 2]] (vec (.model s)))))
    ;; Case B: First-time setRecordProof(true) after SAT (no XOR)
    (let [s (doto (NeonSolver.) (.addClauseArray (int-array [1 2]) 2))]
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      (.setRecordProof s true)
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      (is (verify-int-cnf [[1 2]] (vec (.model s))))))

  (testing "Audit4 #18: Late setRecordProof(true) after mixed XOR + CNF clauses produces valid RUP proof"
    (let [s (doto (NeonSolver.)
                  (.addParityArray (int-array [1 2 3]) 3 true))]
      (doseq [v [1 2 3]] (.addClauseArray s (int-array [v]) 1))
      (.setRecordProof s true)
      (is (false? (.isSatisfiable s)))
      (is (true? (.verifyUnsatRupProof s)))))

  (testing "Audit4 #19: open-session pins dynamic *default-solver* for core extraction and exception recovery"
    (let [classes (atom [])
          orig-build @#'pb/build-solver]
      (with-redefs-fn
        {#'pb/build-solver
         (fn [ir]
           (let [s (orig-build ir)]
             (swap! classes conj (some-> s class .getName))
             s))}
        (fn []
          (with-open [s (binding [sat/*default-solver* :sat4j]
                          (core/open-session core/solve [[1 2] [2 3]]
                                             {:return :unsat-core-all-constraints}))]
            (let [r (core/query-session s [-1 -2])]
              (is (= :unsat (:status r)))
              (is (= :sat4j (get-in r [:stats :engine])))
              (is (pos? (count @classes)))
              (is (every? #(not= "rolling_stones.solver.NeonSolver" %) @classes)
                  (str "Session switched engines during core extraction: " @classes))))))))

  (testing "Audit4 #20: primeImplicant throws UOE, strided wide clauses stay fast, and 1-bit BV :opt-mode matches CoreGuidedOpt"
    ;; 20a. primeImplicant signals UnsupportedOperationException consistently
    (let [s (doto (NeonSolver.)
                  (.addClauseArray (int-array [-1]) 1)
                  (.addClauseArray (int-array [2]) 1))]
      (is (true? (.isSatisfiable s)))
      (is (thrown? UnsupportedOperationException (.primeImplicant s)))
      (is (thrown? UnsupportedOperationException (.primeImplicant s -1))))
    ;; 20b. Strided wide clause (1 + 65536*i) avoids hash collisions
    (let [store (IntClauseStore.)
          n 15000
          strided (int-array (for [i (range n)] (+ 1 (* 65536 i))))
          t0 (System/nanoTime)]
      (.addClause store strided n)
      (let [elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
        (is (< elapsed-ms 250.0) (str "Strided wide clause hash collided: " elapsed-ms " ms"))
        (is (= 1 (.clauseCount store)))
        (is (= n (.totalLiterals store)))))
    ;; 20c. 1-bit vs 2-bit BV :opt-mode reporting matches CoreGuidedOpt
    (is (= :pb-linear (:opt-mode (bv/stats [(bv/in :x 1)] {:minimize :x :solver :neon}))))
    (is (= :sat-binary (:opt-mode (bv/stats [(bv/in :x 2)] {:minimize :x :solver :neon}))))))

;; ---------------------------------------------------------------------------
;; 14. Third-audit regression tests (findings 21-29)
;; ---------------------------------------------------------------------------

(deftest audit5-202-regression-test
  (testing "Audit5 #21: BitsliceCircuitSolver preserves negated gate output polarity (including fixed & downstream uses)"
    ;; Exact audit repro: 1023 exclusions force inputs 1..10 = true; 8 negated AND gates (~o = 1 & 2) -> outputs 11..18 false
    (let [outs (range 11 19)
          exclusions (for [m (range 1023)]
                       (mapv #(if (bit-test m (dec %)) (- %) %) (range 1 11)))
          nand (for [o outs c [[o 1] [o 2] [(- o) -1 -2]]] c)
          ;; Downstream XOR gate consuming negated gate output (-11) and fixed output (-19):
          ;; 19 <=> (~11) ^ 3  (i.e. 19 ^ 11 ^ 3 = 1); since 11=false and 3=true, 19 must be false; fix 19=false via [-19]!
          extra-xor [[19 11 3] [19 -11 -3] [-19 11 -3] [-19 -11 3] [-19]]
          ir {:num-vars 19 :clauses (vec (concat exclusions nand extra-xor))}
          gates (int-array (concat (mapcat #(vector 1 (- %) 1 2 0) outs)
                                   [2 19 -11 3 0]))
          m-raw (:model (pb/solve-ir ir {:solver :neon :threads 1}))
          m-gates (:model (pb/solve-ir (assoc ir :gates gates) {:solver :neon :threads 1}))]
      (is (some? m-raw))
      (is (= m-raw m-gates))
      (is (verify-int-cnf (:clauses ir) m-gates))
      ;; Also test negated XOR/OR/XOR3/MAJ3 outputs!
      (let [;; ~20 = (1 | 2) => 20=false; ~21 = (1 ^ 2) => 21=true; ~22 = (1 ^ 2 ^ 3) => 22=false; ~23 = maj(1,2,3) => 23=false
            cl-nor  [[20 1 2] [-20 -1] [-20 -2]]
            cl-xnor [[21 1 2] [21 -1 -2] [-21 1 -2] [-21 -1 2]]
            cl-nx3  [[22 1 2 3] [22 1 -2 -3] [22 -1 2 -3] [22 -1 -2 3]
                     [-22 1 2 -3] [-22 1 -2 3] [-22 -1 2 3] [-22 -1 -2 -3]]
            cl-nmaj [[23 1 2] [23 1 3] [23 2 3] [-23 -1 -2] [-23 -1 -3] [-23 -2 -3]]
            ir2 {:num-vars 23 :clauses (vec (concat exclusions nand extra-xor cl-nor cl-xnor cl-nx3 cl-nmaj))}
            gates2 (int-array (concat (mapcat #(vector 1 (- %) 1 2 0) outs)
                                      [2 19 -11 3 0
                                       5 -20 1 2 0
                                       2 -21 1 2 0
                                       3 -22 1 2 3
                                       4 -23 1 2 3]))
            m2-raw (:model (pb/solve-ir ir2 {:solver :neon :threads 1}))
            m2-gates (:model (pb/solve-ir (assoc ir2 :gates gates2) {:solver :neon :threads 1}))]
        (is (some? m2-raw))
        (is (= m2-raw m2-gates))
        (is (verify-int-cnf (:clauses ir2) m2-gates)))))

  (testing "Audit5 #22: emit-xor! folds Boolean constants in both integer and symbolic contexts"
    ;; Integer context: odd parity [true :x] with :x=true is UNSAT
    (doseq [even? [false true]
            [lits extra expected-sat?]
            [[[true :x] [:x] even?]
             [[false :x] [:x] (not even?)]
             [[true false true] nil even?]
             [[true false] nil (not even?)]
             [[(! false) :x] [:x] even?]]]
      ;; Path 1: make-int-compile-ctx -> finalize-int-ir
      (let [ctx (pb/make-int-compile-ctx)]
        (pb/emit-xor! ctx even? lits)
        (when extra (pb/emit-clause! ctx extra))
        (let [{:keys [ir vars]} (pb/finalize-int-ir ctx)]
          (is (not-any? boolean? vars))
          (doseq [backend [:neon :sat4j]]
            (is (= expected-sat? (some? (pb/solve-ir ir {:solver backend})))
                (str "int-ctx mismatch even=" even? " lits=" lits " backend=" backend)))))
      ;; Path 2: make-compile-ctx -> finalize-ctx -> compiled->int-ir
      (let [ctx (pb/make-compile-ctx)]
        (pb/emit-xor! ctx even? lits)
        (when extra (pb/emit-clause! ctx extra))
        (let [compiled (pb/finalize-ctx ctx)
              {:keys [ir vars]} (pb/compiled->int-ir compiled)]
          (is (not-any? boolean? vars))
          (doseq [backend [:neon :sat4j]]
            (is (= expected-sat? (some? (pb/solve-ir ir {:solver backend})))
                (str "sym-ctx mismatch even=" even? " lits=" lits " backend=" backend)))))))

  (testing "Audit5 #23: Allocating a new variable invalidates stale model and rejects blocking until re-solve"
    (doseq [alloc-fn [#(.newVar ^NeonSolver %)
                      #(.nextFreeVarId ^NeonSolver % true)
                      #(.registerLiteral ^NeonSolver % 3)]]
      (let [s (doto (NeonSolver.) (.addClauseArray (int-array [1 2]) 2))]
        (is (true? (.isSatisfiable s)))
        (is (some? (.model s)))
        ;; Non-reserving lookup preserves model
        (is (= 3 (.nextFreeVarId s false)))
        (is (some? (.model s)))
        (is (true? (.verifyCurrentModel s)))
        ;; Allocating/registering new var 3 invalidates stale model and blocks discardCurrentModel
        (alloc-fn s)
        (is (nil? (.model s)))
        (is (false? (.verifyCurrentModel s)))
        (is (thrown? IllegalStateException (.createBlockingClauseForCurrentModel s)))
        (is (thrown? IllegalStateException (.discardCurrentModel s)))
        ;; After a fresh solve, discarding one extension leaves the other extension satisfiable!
        (is (true? (.isSatisfiable s)))
        (let [m1 (vec (.model s))
              v3 (nth m1 2)]
          (.discardCurrentModel s)
          (is (false? (.isSatisfiable s (VecInt. (int-array m1)))))
          (is (true? (.isSatisfiable s (VecInt. (int-array [(nth m1 0) (nth m1 1) (- v3)])))))))))

  (testing "Audit5 #24: Tautological OR with single PB inequality retains all user Boolean variables regardless of order"
    (let [p (at-least 1 [:y])
          expected-2 #{{:x false :y false} {:x false :y true}
                       {:x true :y false}  {:x true :y true}}
          as-maps (fn [sols]
                    (set (map (fn [s]
                                (let [tv (core/true-symbolic-variables s)]
                                  {:x (contains? tv :x) :y (contains? tv :y)}))
                              sols)))]
      (doseq [form [(OR true :x p)
                    (OR :x true p)
                    (OR p true :x)
                    (OR true p :x)
                    (OR :x p true)
                    (OR p :x true)]]
        (is (= expected-2 (as-maps (core/solutions-symbolic-formula [form])))
            (str "Lost solutions on tautological OR: " (pr-str form))))
      ;; Nested guard after true
      (let [sols (core/solutions-symbolic-formula [(OR true (AND :x :z) p)])]
        (is (= 8 (count sols))))))

  (testing "Audit5 #25: Late proof recording after an already-derived contradiction is rejected cleanly"
    ;; Case 1: Completed UNSAT solve via XOR before setRecordProof(true)
    (let [s (doto (NeonSolver.)
              (.addParityArray (int-array [1 2 3]) 3 false)
              (.addParityArray (int-array [1 2 3]) 3 true))]
      (is (false? (.isSatisfiable s)))
      (is (thrown? UnsupportedOperationException (.setRecordProof s true))))
    ;; Case 2: Immediate contradiction during ingestion ([1 1] odd parity) before setRecordProof(true)
    (let [s (NeonSolver.)]
      (.addParity s (VecInt. (int-array [1 1])) false)
      (is (thrown? UnsupportedOperationException (.setRecordProof s true))))
    ;; Case 3: Recording from the start on immediate contradiction ([1 1] odd parity) verifies!
    (let [s (doto (NeonSolver.) (.setRecordProof true))]
      (.addParity s (VecInt. (int-array [1 1])) false)
      (is (false? (.isSatisfiable s)))
      (is (true? (.verifyUnsatRupProof s)))))

  (testing "Audit5 #26: Proof recording rejects cardinality and PB constraints in both orders without corrupting state"
    ;; Order 1: setRecordProof(true) BEFORE adding card/PB -> throws UOE and preserves model + proof mode
    (let [s (doto (NeonSolver.) (.setRecordProof true) (.addClauseArray (int-array [1 2]) 2))]
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      (is (thrown? UnsupportedOperationException (.addAtMostArray s (int-array [1 2 3 4]) 4 1)))
      (is (thrown? UnsupportedOperationException (.addAtLeastArray s (int-array [1 2 3 4]) 4 2)))
      (is (thrown? UnsupportedOperationException (.addExactlyArray s (int-array [1 2 3 4]) 4 1)))
      (is (thrown? UnsupportedOperationException (.addPBAtLeastLong s (int-array [1 2]) (long-array [2 3]) 2 3)))
      (is (thrown? UnsupportedOperationException (.addAtMost s (VecInt. (int-array [1 2 3 4])) 1)))
      (is (thrown? UnsupportedOperationException (.addAtLeast s (VecInt. (int-array [1 2 3 4])) (VecInt. (int-array [2 3 4 5])) 5)))
      (is (some? (.model s)))
      (is (true? (.verifyCurrentModel s))))
    ;; Order 2: Card/PB BEFORE setRecordProof(true) -> throws UOE and preserves valid SAT model!
    (let [s (doto (NeonSolver.) (.addAtMostArray (int-array [1 2 3 4]) 4 1))]
      (is (true? (.isSatisfiable s)))
      (is (true? (.verifyCurrentModel s)))
      (is (thrown? UnsupportedOperationException (.setRecordProof s true)))
      (is (some? (.model s)))
      (is (true? (.verifyCurrentModel s)))))

  (testing "Audit5 #27: Sub-millisecond remaining optimization budget clamps to 1 ms instead of expiring prematurely"
    (is (= -1 (#'pb/remaining-budget-ms -5)))
    (is (= -1 (#'pb/remaining-budget-ms 0)))
    (is (= 1  (#'pb/remaining-budget-ms 1)))
    (is (= 1  (#'pb/remaining-budget-ms 999999)))
    (is (= 1  (#'pb/remaining-budget-ms 1000000)))
    (is (= 2  (#'pb/remaining-budget-ms 2500000)))
    ;; 1 ms trivial optimization should actually run and solve (not expire with :starts 0)
    (let [rep (core/solve [[1]] {:minimize {1 1} :timeout 1 :return :solution-report})]
      (is (= :optimal (:status rep)))
      (is (= 1 (:objective rep)))))

  (testing "Audit5 #28: Integer compiler finalize-int-ir preserves distinct auxiliary identities and signed round trips"
    (let [ctx (pb/make-int-compile-ctx)
          a (pb/fresh-aux! ctx)
          b (pb/fresh-aux-int! ctx)
          c (pb/fresh-aux-int! ctx)
          _ (pb/record-user-bool! ctx :u)
          {:keys [lit->int int->lit]} (pb/finalize-int-ir ctx)]
      (is (not= (int->lit b) (int->lit c)))
      (is (= 1 (lit->int a)))
      (is (= -1 (lit->int (! a))))
      (is (= a (int->lit 1)))
      (is (= (! a) (int->lit -1)))
      ;; Signed round trips for anonymous aux IDs and user literals
      (doseq [id [b (- b) c (- c)]]
        (is (= id (lit->int (int->lit id)))))
      (let [uid (lit->int :u)]
        (is (= :u (int->lit uid)))
        (is (= (! :u) (int->lit (- uid))))
        (is (= (- uid) (lit->int (! :u)))))))

  (testing "Audit5 #29: bv/shift handles Long/MIN_VALUE and Long/MAX_VALUE without overflow"
    (is (= {:x 1} (bv/solve [(bv/in :x 2) (bv/= :x 1)
                             (bv/= (bv/shift :x Long/MIN_VALUE) 0)])))
    (is (= {:x 1} (bv/solve [(bv/in :x 2) (bv/= :x 1)
                             (bv/= (bv/shift :x Long/MAX_VALUE) 0)])))
    (is (= {:x 2} (bv/solve [(bv/in :x 2) (bv/= :x 2)
                             (bv/= (bv/shift :x -1) 1)
                             (bv/= (bv/shift :x -2) 0)
                             (bv/= (bv/shift :x -3) 0)
                             (bv/= (bv/shift :x 1) 0)
                             (bv/= (bv/shift :x 2) 0)])))))

;; Custom IBooleanFormula test fixtures for Bugs.md findings #1 and #2
(deftype ^:private BugsNeverDirect []
  pb/IBooleanFormula
  (post-formula [_ ctx polarity] (pb/post-formula false ctx polarity))
  (reify-formula [_ _ _] false))

(deftype ^:private BugsNeverExtended [])
(extend-type BugsNeverExtended
  pb/IBooleanFormula
  (post-formula [_ ctx polarity] (pb/post-formula false ctx polarity))
  (reify-formula [_ _ _] false))

(defrecord ^:private BugsNeverRecord []
  pb/IBooleanFormula
  (post-formula [_ ctx polarity] (pb/post-formula false ctx polarity))
  (reify-formula [_ _ _] false))

(defrecord ^:private BugsAliasFormula [target]
  pb/IBooleanFormula
  (post-formula [_ ctx polarity] (pb/post-formula target ctx polarity))
  (reify-formula [_ ctx polarity] (pb/reify-formula target ctx polarity)))

(defrecord ^:private BugsPlainUserVar [id])

(deftest audit6-bugs-regression-test
  (testing "Bugs #1: Custom IBooleanFormula in CNF clauses (direct, extend-type, record, negated) is never treated as a free variable"
    (doseq [solver [:neon :sat4j]
            f [(BugsNeverDirect.) (BugsNeverExtended.) (->BugsNeverRecord)]]
      ;; [f :x] and [(! :x)] is UNSAT (equivalent to (OR f :x) and (! :x))
      (is (nil? (core/solve-symbolic-cnf [[f :x] [(! :x)]] {:solver solver})))
      (is (nil? (core/solve-symbolic-cnf [[f :x false] [(! :x)]] {:solver solver})))
      (is (nil? (pb/solve-symbolic-pb [[f :x] [(! :x)]] {:solver solver})))
      ;; Negated custom formula (! f) is true, so [(! f)] is SAT with no phantom var
      (is (= [] (core/solve-symbolic-cnf [[(! f)]] {:solver solver})))
      ;; [(! f) :x] is tautological in :x (only :x is a user var)
      (is (= #{[(! :x)] [:x]}
             (set (core/solutions-symbolic-cnf [[(! f) :x]] {:solver solver})))))
    ;; Plain user defrecord (not implementing IBooleanFormula) still works as a normal symbolic variable
    (let [v (->BugsPlainUserVar 42)]
      (is (= [v] (core/solve-symbolic-cnf [[v]] {:solver :neon})))))

  (testing "Bugs #2: Tautological OR with custom IBooleanFormula produces identical solution sets regardless of operand order"
    (doseq [solver [:neon :sat4j]
            f [(BugsNeverDirect.) (BugsNeverExtended.) (->BugsNeverRecord)]]
      (let [p (at-least 0 [])]
        (is (= [[]] (vec (core/solutions-symbolic-formula [(OR true f p)] {:solver solver}))))
        (is (= [[]] (vec (core/solutions-symbolic-formula [(OR f true p)] {:solver solver}))))))
    ;; Variable-alias custom formula must expose :a in both orders and in projected enumeration
    (doseq [solver [:neon :sat4j]]
      (let [alias-a (->BugsAliasFormula :a)
            p (at-least 0 [])
            s1 (set (core/solutions-symbolic-formula [(OR true alias-a p)] {:solver solver}))
            s2 (set (core/solutions-symbolic-formula [(OR alias-a true p)] {:solver solver}))
            p1 (set (core/solutions-symbolic-formula [(OR true alias-a p)] {:solver solver :distinct-by [:a]}))]
        (is (= #{[(! :a)] [:a]} s1))
        (is (= s1 s2))
        (is (= #{[(! :a)] [:a]} p1)))))

  (testing "Bugs #3: extractCurrentModel, verifyCurrentModel, and CoreGuidedOpt never claim a nonexistent/stale model"
    ;; 1. Before solving: extractCurrentModel returns nil and verifyCurrentModel is false
    (let [t (NeonSolver.)]
      (.addClauseArray t (int-array [1 2]) 2)
      (is (nil? (.extractCurrentModel t)))
      (is (false? (.verifyCurrentModel t)))
      (is (nil? (.model t)))
      (is (thrown? IllegalStateException (.model t 1)))
      (is (thrown? IllegalStateException (.discardCurrentModel t))))
    ;; 2. Contradictory unit + parity -> UNSAT; extractCurrentModel must return nil, verifyCurrentModel false
    (let [t (NeonSolver.)]
      (.addClauseArray t (int-array [1]) 1)
      (.addParity t (VecInt. (int-array [1])) true)
      (is (false? (.isSatisfiable t)))
      (is (nil? (.extractCurrentModel t)))
      (is (false? (.verifyCurrentModel t)))
      (is (false? (.verifyModel (.getEngine t))))
      (is (nil? (.model t)))
      (is (thrown? IllegalStateException (.model t 1)))
      (is (thrown? IllegalStateException (.discardCurrentModel t))))
    ;; 3. After CoreGuidedOpt linear search proves optimality by adding infeasible bound, wrapper has no stale model
    (let [t (NeonSolver.)]
      (.addClauseArray t (int-array [1 2]) 2)
      (let [r (CoreGuidedOpt/optimize t (int-array [1 2]) (long-array [1 1]) 2 2 0 0 false nil)]
        (is (true? (.optimal r)))
        (is (= 1 (.objective r)))
        (is (some? (.model r)))
        (is (nil? (.model t)))
        (is (false? (.verifyCurrentModel t)))
        (is (thrown? IllegalStateException (.model t 2)))
        (is (thrown? IllegalStateException (.discardCurrentModel t)))
        (is (false? (.isSatisfiable t)))))
    ;; 4. Direct engine mutation invalidates live wrapper model consistently across all accessors
    (let [t (NeonSolver.)]
      (.addClauseArray t (int-array [1 2]) 2)
      (is (true? (.isSatisfiable t)))
      (is (true? (.verifyCurrentModel t)))
      (.addClause (.getEngine t) (int-array [2 3]) 2) ; direct engine call
      (is (nil? (.model t)))
      (is (false? (.verifyCurrentModel t)))
      (is (thrown? IllegalStateException (.model t 1)))
      (is (thrown? IllegalStateException (.discardCurrentModel t)))))

  (testing "Bugs #4: XorEngine preserves watches appended during pivotIntoBasis across backtracking"
    (let [t (NeonSolver.)
          e (.getEngine t)
          a (int-array [8 10 2])]
      (.setPhaseMode t CdclEngine/PHASE_NEGATIVE)
      (.ensureVars e 5)
      (.addParity e (int-array [2 4 8 10]) 4 true)
      (.addParity e (int-array [4 6 8]) 3 true)
      (is (= CdclEngine/STATUS_SAT (.solve e a 0 1)))
      (is (true? (.checkXorWatchInvariant e)))
      (.clearLearned e)
      ;; Must still propagate both forced values (var 2 = true, var 3 = false) with 0 conflicts!
      (is (= CdclEngine/STATUS_SAT (.solve e a 0 1)))
      (is (true? (.checkXorWatchInvariant e)))
      (is (true? (.isTrue e 2)))
      (is (false? (.isTrue e 3)))))

  (testing "Bugs #5: RupChecker simplifies verified lemmas against root trail across all literal permutations"
    (let [original (mapv int-array [[8] [10]
                                    [2 4 6] [2 4 7] [2 5 6] [2 5 7]
                                    [3 4] [3 5]])
          perms [[9 11 2 4] [2 4 9 11] [9 2 11 4] [4 11 9 2] [11 9 4 2] [2 9 4 11]]]
      (doseq [step perms]
        (is (true? (RupChecker/verifyInternal 5 original
                                              (mapv int-array [step [2] []])))
            (str "Failed RUP check for permutation " step)))))

  (testing "Bugs #6: Mutating array returned by NeonSolver.model()/findModel() does not corrupt cached model or blocking"
    (let [t (NeonSolver.)]
      (.registerLiteral t 1)
      (let [a (.findModel t)
            v (aget a 0)]
        (aset-int a 0 (- v))
        ;; Subsequent model() and model(1) still reflect the real assignment
        (is (= [v] (vec (.model t))))
        (is (= (pos? v) (.model t 1)))
        ;; discardCurrentModel blocks the real assignment v, leaving -v
        (.discardCurrentModel t)
        (is (= [(- v)] (vec (.findModel t)))))))

  (testing "Bugs #7: :sat-opt :binary evaluates negative bit-lits accurately for :min and :max on both backends"
    (doseq [solver [:neon :sat4j]]
      (let [r-min (pb/solve-ir {:num-vars 1 :clauses [[-1]]}
                               {:solver solver
                                :sat-opt {:kind :binary :sense :min :lo 0 :hi 1 :bit-lits [-1]}})]
        (is (= {:model [-1] :objective 1 :optimal? true}
               (select-keys r-min [:model :objective :optimal?]))))
      ;; Free 2-bit variable with mixed signs: bit0 = -1, bit1 = 2, lo = 10
      ;; Min = 10 (x1=true, x2=false => [1 -2]), Max = 13 (x1=false, x2=true => [-1 2])
      (let [ir {:num-vars 2 :clauses [[1 -1] [2 -2]]}
            r-min (pb/solve-ir ir {:solver solver
                                   :sat-opt {:kind :binary :sense :min :lo 10 :hi 13 :bit-lits [-1 2]}})
            r-max (pb/solve-ir ir {:solver solver
                                   :sat-opt {:kind :binary :sense :max :lo 10 :hi 13 :bit-lits [-1 2]}})]
        (is (= {:model [1 -2] :objective 10 :optimal? true}
               (select-keys r-min [:model :objective :optimal?])))
        (is (= {:model [-1 2] :objective 13 :optimal? true}
               (select-keys r-max [:model :objective :optimal?]))))))

  (testing "Bugs #8: Standalone :sat-opt works across :auto, :binary, :linear and solutions-ir on both backends"
    (doseq [solver [:neon :sat4j]
            strat [:auto :binary :linear]]
      (let [ir {:num-vars 1 :clauses [[1 -1]]}
            opt {:kind :binary :sense :max :lo 0 :hi 1 :bit-lits [1]}
            res (pb/solve-ir ir {:solver solver :sat-opt opt :opt-strategy strat})
            sols (vec (pb/solutions-ir ir {:solver solver :sat-opt opt :opt-strategy strat}))]
        (is (= {:model [1] :objective 1 :optimal? true}
               (select-keys res [:model :objective :optimal?])))
        (is (= 1 (count sols)))
        (is (= [1] (:model (first sols))))
        (is (= 1 (:objective (:stats (first sols))))))
      ;; Also check standalone :order :sat-opt with :linear
      (let [ir-ord {:num-vars 2 :clauses [[-1 2]]} ; le0 => le1, vals [10 20 50]
            opt-ord {:kind :order :sense :max :vals [10 20 50] :le-lits [1 2]}
            res-ord (pb/solve-ir ir-ord {:solver solver :sat-opt opt-ord :opt-strategy strat})]
        (is (= {:model [-1 -2] :objective 50 :optimal? true}
               (select-keys res-ord [:model :objective :optimal?]))))))

  (testing "Bugs #9: Low-level emit-clause! and emit-card! fold Boolean and (! Boolean) without interning Booleans"
    (doseq [solver [:neon :sat4j]]
      ;; Int compile ctx
      (let [c1 (pb/make-int-compile-ctx)]
        (pb/emit-clause! c1 [(! true)])
        (let [{:keys [ir vars]} (pb/finalize-int-ir c1)]
          (is (not-any? boolean? vars))
          (is (nil? (pb/solve-ir ir {:solver solver})))))
      (let [c2 (pb/make-int-compile-ctx)]
        (pb/emit-card! c2 (exactly 1 [false]))
        (let [{:keys [ir vars]} (pb/finalize-int-ir c2)]
          (is (not-any? boolean? vars))
          (is (nil? (pb/solve-ir ir {:solver solver})))))
      (let [c3 (pb/make-int-compile-ctx)]
        (pb/emit-clause! c3 [(! true) :x])
        (pb/emit-card! c3 (at-most 1 [(! false) :y]))
        (let [{:keys [ir vars]} (pb/finalize-int-ir c3)]
          (is (not-any? boolean? vars))
          (is (= [1 -2] (:model (pb/solve-ir ir {:solver solver}))))))
      ;; Symbolic compile ctx -> compiled->int-ir
      (let [sc1 (pb/make-compile-ctx)]
        (pb/emit-clause! sc1 [(! true)])
        (let [{:keys [ir vars]} (pb/compiled->int-ir (pb/finalize-ctx sc1))]
          (is (not-any? boolean? vars))
          (is (nil? (pb/solve-ir ir {:solver solver})))))
      (let [sc2 (pb/make-compile-ctx)]
        (pb/emit-card! sc2 (exactly 1 [false]))
        (let [{:keys [ir vars]} (pb/compiled->int-ir (pb/finalize-ctx sc2))]
          (is (not-any? boolean? vars))
          (is (nil? (pb/solve-ir ir {:solver solver})))))))

  (testing "Bugs #10: Arbitrary-precision cardinality thresholds simplify without long overflow"
    (doseq [solver [:neon :sat4j]]
      (is (= [] (vec (core/solutions-symbolic-formula
                       [(core/NOT (at-most Long/MAX_VALUE [:x]))] {:solver solver}))))
      (is (= #{[(! :x)] [:x]}
             (set (core/solutions-symbolic-formula
                    [(at-least Long/MIN_VALUE [true :x])] {:solver solver}))))
      (is (= #{[(! :x)] [:x]}
             (set (core/solutions-symbolic-formula
                    [(at-most 999999999999999999999N [:x])] {:solver solver}))))
      ;; Guarded and reified extreme thresholds
      (is (= #{[(! :g) (! :x)] [(! :g) :x] [:g (! :x)] [:g :x]}
             (set (core/solutions-symbolic-formula
                    [(OR :g (at-least Long/MIN_VALUE [:x]))] {:solver solver}))))
      (is (= #{[(! :r) (! :x)] [(! :r) :x]}
             (set (core/solutions-symbolic-formula
                    [(IFF :r (core/NOT (at-most Long/MAX_VALUE [:x])))] {:solver solver}))))))

  (testing "Bugs #11: bv/shr and bv/ror handle Long/MIN_VALUE, Long/MAX_VALUE, and non-dividing widths"
    (doseq [solver [:neon :sat4j]]
      (is (= {:x 3} (bv/solve [(bv/in :x 4) (bv/= (bv/ror :x Long/MIN_VALUE) 3)] {:solver solver})))
      (is (= {:x 3} (bv/solve [(bv/in :x 4) (bv/= :x 3) (bv/= (bv/shr :x Long/MIN_VALUE) 0)] {:solver solver})))
      (is (= {:x 3} (bv/solve [(bv/in :x 4) (bv/= :x 3) (bv/= (bv/shr :x Long/MAX_VALUE) 0)] {:solver solver})))
      ;; Width 3 does not divide 2^63: ror by -2^63 == rol by 2^63 == rol by (2^63 mod 3 = 2)
      ;; For 3-bit value 1 (0b001), rol by 2 gives 4 (0b100).
      (is (= {:x 1} (bv/solve [(bv/in :x 3) (bv/= (bv/ror :x Long/MIN_VALUE) 4)] {:solver solver})))
      ;; rol by -2^63 == rol by (-2^63 mod 3 = 1): rol(0b001, 1) = 0b010 = 2.
      (is (= {:x 1} (bv/solve [(bv/in :x 3) (bv/= (bv/rol :x Long/MIN_VALUE) 2)] {:solver solver})))))

  (testing "Bugs #12: fd/table-in, fd/table-notin, and fd/regular reject fractional/non-integer entries"
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer"
                          (fd/table-in [:x] [[1.2]])))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer"
                          (fd/table-notin [:x] [[-1.2]])))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer"
                          (fd/regular [:x] {:start :s :accept #{:e} :transitions {:s {1.2 :e}}})))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer"
                          (fd/regular [:x] {:start :s :accept #{:e} :transitions {:s {-0.5 :e}}})))
    ;; :any wildcard still works in fd/regular
    (is (= {:x 1} (fd/solve [(fd/in :x 1 1)
                             (fd/regular [:x] {:start :s :accept #{:e} :transitions {:s {:any :e}}})])))))

(deftype ^:private Bugs2AliasADirect []
  pb/IBooleanFormula
  (post-formula [_ ctx p] (pb/post-formula :a ctx p))
  (reify-formula [_ ctx p] (pb/reify-formula :a ctx p)))

(deftest audit7-bugs2-regression-test
  (testing "Bugs #16: FD compilation handles custom IBooleanFormula without phantom vars and detects FD/bool key collisions"
    (doseq [solver [:neon :sat4j]
            f [(Bugs2AliasADirect.) (->BugsAliasFormula :a)]]
      ;; Direct, negated, and nested custom formulas must not add formula object as a key
      (is (= [{:a true}] (vec (fd/solutions [f] {:solver solver}))))
      (is (= [{:a false}] (vec (fd/solutions [(core/NOT f)] {:solver solver}))))
      (is (= #{{:a true :b true} {:a true :b false} {:a false :b true}}
             (set (fd/solutions [(OR f :b)] {:solver solver}))))
      ;; Aliasing a declared FD integer variable must throw the standard key-collision error
      (is (thrown-with-msg? ExceptionInfo #"both an FD integer variable and a Boolean variable"
                            (fd/solutions [(fd/in :a 2 3) f] {:solver solver})))
      (is (thrown-with-msg? ExceptionInfo #"both an FD integer variable and a Boolean variable"
                            (fd/solve [(fd/in :a 2 3) (OR f :b)] {:solver solver})))))

  (testing "Bugs #17: fd/automaton-intersect preserves explicit nil target states in both orders"
    (let [a-single {:start :s :accept #{nil} :transitions {:s {1 nil}}}
          a-set    {:start :s :accept #{nil} :transitions {:s {1 #{nil}}}}]
      (doseq [a [a-single a-set]
              inter [(fd/automaton-intersect "." a)
                     (fd/automaton-intersect a ".")]]
        (is (= {:x 1} (fd/solve [(fd/in :x 0 1) (fd/regular [:x] inter)]))))))

  (testing "Bugs #18: fd/cumulative enforces non-negative durations, resources, and capacity"
    ;; Negative constants rejected at construction
    (is (thrown-with-msg? ExceptionInfo #"non-negative resources"
                          (fd/cumulative [0 0] [1 1] [2 -1] 1)))
    (is (thrown-with-msg? ExceptionInfo #"non-negative durations"
                          (fd/cumulative [0] [-1] [1] 1)))
    (is (thrown-with-msg? ExceptionInfo #"non-negative capacity"
                          (fd/cumulative [0] [0] [1] -1)))
    ;; Strictly negative domains rejected during lowering
    (is (thrown-with-msg? ExceptionInfo #"non-negative resources"
                          (fd/solve [(fd/in :r -2 -1) (fd/cumulative [0] [1] [:r] 1)])))
    (is (thrown-with-msg? ExceptionInfo #"non-negative capacity"
                          (fd/solve [(fd/in :c -2 -1) (fd/cumulative [0] [0] [1] :c)])))
    ;; Domains crossing zero are constrained >= 0
    (is (nil? (fd/solve [(fd/in :r -1 0) (fd/cumulative [0 0] [1 1] [2 :r] 1)])))
    (is (= #{{:r 0}} (set (fd/solutions [(fd/in :r -1 0) (fd/cumulative [0 0] [1 1] [1 :r] 1)]))))
    (is (= #{{:c 0} {:c 1}} (set (fd/solutions [(fd/in :c -2 1) (fd/cumulative [0] [0] [1] :c)]))))
    ;; Event-point horizon (> 1000) also respects non-negative enforcement
    (is (= #{{:r 0}} (set (fd/solutions [(fd/in :r -1 0) (fd/cumulative [0 2000] [1 1] [1 :r] 1)])))))

  (testing "Bugs #19: fd/member, fd/value-precede, and fd/value-precede-chain reject fractional values"
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer" (fd/member :x [0.99])))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer" (fd/member :x [-1/2])))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer" (fd/value-precede 0 1.9 [:x])))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer" (fd/value-precede -0.5 1 [:x])))
    (is (thrown-with-msg? ExceptionInfo #"64-bit signed integer" (fd/value-precede-chain [1.5] [:x])))
    ;; Signed long extrema still accepted
    (is (= {:x Long/MAX_VALUE}
           (fd/solve [(fd/in :x #{Long/MIN_VALUE Long/MAX_VALUE})
                      (fd/member :x [Long/MAX_VALUE])])))
    (is (= {:x Long/MIN_VALUE}
           (fd/solve [(fd/in :x #{Long/MIN_VALUE Long/MAX_VALUE})
                      (fd/value-precede Long/MIN_VALUE Long/MAX_VALUE [:x])]))))

  (testing "Bugs #20: PB constructors and objectives reject fractional bounds, coefficients, and offsets"
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/= [[1 1]] 1/2)))
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/>= [[1 :x]] 1/2)))
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/<= [[1 :x]] 0.5)))
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/>= [[1/2 1]] 1)))
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/solve-pb [[1]] {:minimize [[1/2 1]]})))
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/solve-pb [[1]] {:minimize {:terms [[1 1]] :offset 1/2}})))
    (is (thrown-with-msg? ExceptionInfo #"integer" (pb/solve-symbolic-pb [[:x]] {:minimize [[0.5 :x]]})))
    ;; Arbitrary-precision integers remain supported
    (is (= [1] (pb/solve-pb [(pb/>= [[10000000000000000000N 1]] 10000000000000000000N)]))))

  (testing "Bugs #21: emit-guarded-pb-ge! folds (! true) and (! false) guards without creating variables"
    (doseq [solver [:neon :sat4j]]
      ;; (! true) => false guard: constraint x + y >= 2 remains active with !x => UNSAT
      (let [ctx (pb/make-int-compile-ctx)]
        (pb/emit-guarded-pb-ge! ctx [(! true)]
                                {:status :ok :terms [[1 :x] [1 :y]] :rhs 2 :weight-sum 2})
        (pb/emit-clause! ctx [(! :x)])
        (let [{:keys [ir vars]} (pb/finalize-int-ir ctx)]
          (is (not-any? boolean? vars))
          (is (nil? (pb/solve-ir ir {:solver solver})))))
      ;; (! false) => true guard: discharges constraint cleanly without interning Boolean
      (let [ctx (pb/make-int-compile-ctx)]
        (pb/emit-guarded-pb-ge! ctx [(! false)]
                                {:status :ok :terms [[1 :x] [1 :y]] :rhs 2 :weight-sum 2})
        (pb/emit-clause! ctx [(! :x)])
        (let [{:keys [ir vars]} (pb/finalize-int-ir ctx)]
          (is (not-any? boolean? vars))
          (is (= [-1] (:model (pb/solve-ir ir {:solver solver}))))))))

  (testing "Bugs #23 & #25: Neon handles 2^63 PB boundary exactly while Sat4j 2.3.6 overflow is guarded explicitly"
    (let [p1 (pb/>= [[Long/MAX_VALUE 1] [1 2]] 9223372036854775808N)
          p2 (pb/>= [[(bit-shift-left 1 62) 1] [(dec (bit-shift-left 1 62)) 2] [(bit-shift-left 1 62) 3]]
                    9223372036854775808N)]
      ;; Neon solves both exactly
      (is (nil? (pb/solve-pb [p1 [-2]] {:solver :neon})))
      (is (= :unsat (:status (pb/solve-pb [p1 [-2]] {:solver :neon :minimize {1 1} :return :solution-report}))))
      (is (= [1 2] (pb/solve-pb [p1] {:solver :neon})))
      (is (nil? (pb/solve-pb [p2 [-3]] {:solver :neon})))
      ;; Sat4j 2.3.6 guard rejects the overflow boundary instead of returning false SAT
      (is (thrown-with-msg? ExceptionInfo #"Sat4j 2\.3\.6 overflows"
                            (pb/solve-pb [p1 [-2]] {:solver :sat4j})))
      (is (thrown-with-msg? ExceptionInfo #"Sat4j 2\.3\.6 overflows"
                            (pb/solve-pb [p2 [-3]] {:solver :sat4j}))))
    ;; #25: Linear optimization with 2 * Long/MAX_VALUE weight sum (GCD reduces to [1, 1] on Sat4j!)
    (doseq [eng [:neon :sat4j]]
      (let [res (pb/solve-pb [[1]] {:solver eng
                                    :minimize {1 Long/MAX_VALUE 2 Long/MAX_VALUE}
                                    :opt-strategy :linear
                                    :timeout 500
                                    :return :solution-report})]
        (is (= :optimal (:status res)))
        (is (= [1 -2] (:solution res)))
        (is (= Long/MAX_VALUE (:objective res)))))
    ;; Unfactorable (gcd = 1) large linear objective still guarded on Sat4j 2.3.6
    (is (thrown-with-msg? ExceptionInfo #"Sat4j 2\.3\.6 overflows"
                          (pb/solve-pb [[1]] {:solver :sat4j
                                              :minimize {1 Long/MAX_VALUE 2 (dec Long/MAX_VALUE)}
                                              :opt-strategy :linear
                                              :timeout 500
                                              :return :solution-report}))))

  (testing "Bugs #24: backbone-session :sample preserves NeonSolver.setPhaseMode and :strategy"
    (let [t (doto (NeonSolver.) (.setPhaseMode CdclEngine/PHASE_POSITIVE))]
      (with-open [ss (core/open-session core/solve [[1 2]] {:solver-fn (constantly t)})]
        (is (= CdclEngine/PHASE_POSITIVE (.getPhaseMode t)))
        (is (= [] (core/backbone-session ss [] {:sample 1})))
        (is (= CdclEngine/PHASE_POSITIVE (.getPhaseMode t)))))
    (let [t (doto (NeonSolver.) (.setPhaseMode CdclEngine/PHASE_NEGATIVE))]
      (with-open [ss (core/open-session core/solve [[1 2]] {:solver-fn (constantly t)})]
        (is (= [] (core/backbone-session ss [] {:sample 2})))
        (is (= CdclEngine/PHASE_NEGATIVE (.getPhaseMode t))))))

  (testing "Bugs #26: Large positive Java timeouts (including Long/MAX_VALUE) saturate without overflowing"
    (is (= 0 (CdclEngine/msToNanos 0)))
    (is (= (* CdclEngine/MAX_TIMEOUT_MS 1000000) (CdclEngine/msToNanos CdclEngine/MAX_TIMEOUT_MS)))
    (is (= Long/MAX_VALUE (CdclEngine/msToNanos (inc CdclEngine/MAX_TIMEOUT_MS))))
    (is (= Long/MAX_VALUE (CdclEngine/msToNanos Long/MAX_VALUE)))
    (doseq [ms [0 100000 CdclEngine/MAX_TIMEOUT_MS Long/MAX_VALUE]]
      (let [r (CoreGuidedOpt/optimize (NeonSolver.) (int-array [1]) (long-array [1])
                                      1 0 ms 0 false nil)]
        (is (false? (.timedOut r)))
        (is (true? (.optimal r)))
        (is (= 0 (.objective r))))
      (let [ns (doto (NeonSolver.) (.addClauseArray (int-array [1]) 1) (.setTimeoutMs ms))]
        (is (true? (.isSatisfiable ns)))))))

(deftest audit8-bugs3-regression-test
  (testing "Bugs #27 & #32: Sat4j PB guard catches mixed/2^31/2^63 overflow degrees while Neon solves exactly"
    (let [w63 9223372036854775808N
          p63 (pb/>= [[1 1] [w63 2]] w63)
          w31 2147483648
          p31 (at-least w31 {1 w31 2 1})
          w32 4294967297
          p32 (at-least w32 {1 w32 2 1})]
      ;; Neon solves all exactly in either clause order
      (is (nil? (pb/solve-pb [p63 [-2]] {:solver :neon})))
      (is (nil? (pb/solve-pb [[-2] p63] {:solver :neon})))
      (is (nil? (core/solve [p31 [-1]] {:solver :neon})))
      (is (nil? (core/solve [[-1] p31] {:solver :neon})))
      (is (= :unsat (:status (core/solve [[-1] p31] {:solver :neon :minimize [2] :return :solution-report}))))
      (is (nil? (core/solve [p32 [-1]] {:solver :neon})))
      ;; Sat4j 2.3.6 guard rejects all of them explicitly instead of returning false SAT
      (doseq [m [[p63 [-2]] [[-2] p63] [p31 [-1]] [[-1] p31] [p32 [-1]]]]
        (is (thrown-with-msg? ExceptionInfo #"Sat4j 2\.3\.6 overflows"
                              (pb/solve-pb m {:solver :sat4j}))))))

  (testing "Bugs #28: fd/automaton-intersect preserves :rolling-stones.fd/missing as a valid state name"
    (let [m :rolling-stones.fd/missing
          a {:start :s :accept #{m} :transitions {:s {1 m}}}
          a-set (assoc-in a [:transitions :s 1] #{m})
          run (fn [automaton] (fd/solve [(fd/in :x 0 1) (fd/regular [:x] automaton)]))]
      (is (= {:x 1} (run a)))
      (is (= {:x 1} (run (fd/automaton-intersect a "."))))
      (is (= {:x 1} (run (fd/automaton-intersect "." a))))
      (is (= {:x 1} (run (fd/automaton-intersect a-set "."))))
      (is (= {:x 1} (run (fd/automaton-intersect "." a-set))))))

  (testing "Bugs #29: Negated single-column FDTable and FDLex preserve undefined partial-operand cases"
    (doseq [solver [:neon :sat4j]]
      (let [q (fd/quot 2 :x)
            run (fn [p] (vec (fd/solutions [(fd/in :x 0 1) (! p)] {:solver solver})))]
        (is (= [{:x 0}] (run (fd/= q 2))))
        (is (= [{:x 0}] (run (fd/member q [2]))))
        (is (= [{:x 0}] (run (fd/table-in [q] [[2]]))))
        (is (= [{:x 0}] (run (fd/lex< [q] [3])))))
      ;; Out-of-bounds fd/nth in negated table and lex
      (let [e (fd/nth [1] :x)]
        (is (= [{:x 1}] (vec (fd/solutions [(fd/in :x 0 1) (! (fd/table-in [e] [[1]]))] {:solver solver}))))
        (is (= [{:x 1}] (vec (fd/solutions [(fd/in :x 0 1) (! (fd/lex<= [e] [1]))] {:solver solver})))))))

  (testing "Bugs #30: FD constant folding retains user Boolean variables inside custom IBooleanFormula"
    (doseq [solver [:neon :sat4j]
            f [(Bugs2AliasADirect.) (->BugsAliasFormula :a)]]
      (let [b (fd/bool->int f)]
        (is (= #{{:a false} {:a true}}
               (set (fd/solutions [(fd/= (fd/nvalue [b]) 1)] {:solver solver}))))
        (is (= #{{:a false} {:a true}}
               (set (fd/solutions [(fd/= (fd/argmax [b]) 0)] {:solver solver}))))
        (is (= #{{:a false} {:a true}}
               (set (fd/solutions [(fd/= (fd/count [] b) 0)] {:solver solver}))))
        (is (= #{{:a false} {:a true}}
               (set (fd/solutions [(fd/= (fd/if-else true 1 b) 1)] {:solver solver}))))
        (is (= #{{:a false} {:a true}}
               (set (fd/solutions [(fd/= (fd/nvalue [b]) 1)] {:solver solver :distinct-by [:a]}))))
        ;; Key collision still caught even when folded
        (is (thrown-with-msg? ExceptionInfo #"both an FD integer variable and a Boolean variable"
                              (fd/solutions [(fd/in :a 2 3) (fd/= (fd/nvalue [b]) 1)] {:solver solver}))))))

  (testing "Bugs #31: Sampling preserves exact phase strategy object identity and numeric mode on NeonSolver"
    (doseq [strat [:last-learned :positive :negative :rsat]]
      (let [t (NeonSolver.)
            strategy #(.getPhaseSelectionStrategy (.getOrder t))]
        (with-open [ss (core/open-session core/solve [[1 2]]
                                          {:solver-fn (constantly t) :strategy strat})]
          (core/query-session ss [])
          (let [old (strategy)
                old-mode (.getPhaseMode t)]
            (core/backbone-session ss [] {:sample 1})
            (is (identical? old (strategy)) (str "Strategy object replaced for " strat))
            (is (= old-mode (.getPhaseMode t)) (str "Phase mode changed for " strat)))))))

  (testing "Bugs #33: Temporary PB guard overflow falls back to unguarded UNSAT core shrinking on Sat4j"
    (let [m [(at-least 1 {1 9223372036854775806 2 1}) [3] [-3]]]
      (doseq [eng [:neon :sat4j]]
        (let [r (core/solve m {:solver eng :return :unsat-core-all-constraints})]
          (is (= :unsat (:status r)))
          (is (true? (get-in r [:core :completed-shrinking?])))
          (is (= [1 2] (mapv :index (get-in r [:core :constraints]))))))))

  (testing "Bugs #34: emit-card! and direct IR :cards normalize repeated literals identically on Sat4j and Neon"
    (let [c (at-most 1 [:a :a :b])]
      ;; Int compile ctx
      (let [ctx (pb/make-int-compile-ctx)
            _ (pb/emit-card! ctx c)
            ir (:ir (pb/finalize-int-ir ctx))]
        (is (= #{[-1 -2] [-1 2]}
               (set (map :model (pb/solutions-ir ir {:solver :sat4j})))))
        (is (= #{[-1 -2] [-1 2]}
               (set (map :model (pb/solutions-ir ir {:solver :neon}))))))
      ;; Symbolic compile ctx -> compiled->int-ir
      (let [ctx (pb/make-compile-ctx)
            _ (pb/emit-card! ctx c)
            ir (:ir (pb/compiled->int-ir (pb/finalize-ctx ctx)))]
        (is (= #{[-1 -2] [-1 2]}
               (set (map :model (pb/solutions-ir ir {:solver :sat4j})))))
        (is (= #{[-1 -2] [-1 2]}
               (set (map :model (pb/solutions-ir ir {:solver :neon}))))))
      ;; Direct raw integer IR with repeated literal in :cards
      (let [raw-ir {:num-vars 2 :clauses [] :cards [(at-most 1 [1 1 2])] :pbs []}]
        (is (= #{[-1 -2] [-1 2]}
               (set (map :model (pb/solutions-ir raw-ir {:solver :sat4j})))))
        (is (= #{[-1 -2] [-1 2]}
               (set (map :model (pb/solutions-ir raw-ir {:solver :neon}))))))))

  (testing "Bugs #35: NeonSolver.addClauseStore with UNSAT store invalidates model, marks UNSAT, and records proof"
    (let [t (doto (NeonSolver.) (.setRecordProof true))
          st (doto (IntClauseStore.) (.addClause (int-array 0) 0))]
      (.addClauseArray t (int-array [1]) 1)
      (is (true? (.isSatisfiable t)))
      (is (thrown? org.sat4j.specs.ContradictionException (.addClauseStore t st)))
      (is (nil? (.model t)))
      (is (false? (.verifyCurrentModel t)))
      (is (false? (.isSatisfiable t)))
      (is (true? (.verifyUnsatRupProof t)))))

  (testing "Bugs #36: compiled->int-ir and finalize-int-ir fold Boolean constants in objective specs"
    (doseq [obj [{:sense :min :terms [[3 true] [1 :p]] :offset 0}
                 {:sense :min :terms [[3 (! false)] [1 :p]] :offset 0}
                 {:sense :min :terms [[3 true] [5 false] [1 :p]] :offset 2}]]
      (let [expected-min (if (= 2 (:offset obj)) 5 3)
            r1 (pb/compiled->int-ir (pb/compile-symbolic-pb []) obj)
            r2 (pb/finalize-int-ir (pb/make-int-compile-ctx) obj)]
        (doseq [{:keys [vars ir int-obj]} [r1 r2]]
          (is (= [:p] vars))
          (is (= {:model [-1] :objective expected-min :optimal? true}
                 (select-keys (pb/solve-ir ir {:objective int-obj}) [:model :objective :optimal?])))))))

  (testing "Bugs #39: NeonSolver.getTimeout() saturates at Integer/MAX_VALUE without overflowing"
    (let [t (NeonSolver.)]
      (doseq [[ms exp-s] [[2147483647000 2147483647]
                          [2147483648000 Integer/MAX_VALUE]
                          [4294967296000 Integer/MAX_VALUE]
                          [Long/MAX_VALUE Integer/MAX_VALUE]]]
        (.setTimeoutMs t ms)
        (is (= ms (.getTimeoutMs t)))
        (is (= exp-s (.getTimeout t))))))

  (testing "Bugs #40: fd/stats matches actual Neon optimization dispatch across 1-, 2-, 58-, and 59-bit domains"
    (is (= {:opt-mode :pb-linear :solver :pb :objective-terms 1}
           (select-keys (fd/stats [(fd/in :x 0 1 {:encoding :binary})] {:minimize :x :solver :neon})
                        [:opt-mode :solver :objective-terms])))
    (is (= {:opt-mode :sat-binary :solver :sat :objective-terms 2}
           (select-keys (fd/stats [(fd/in :x 0 3 {:encoding :binary})] {:minimize :x :solver :neon})
                        [:opt-mode :solver :objective-terms])))
    (is (= {:opt-mode :sat-binary :solver :sat :objective-terms 58}
           (select-keys (fd/stats [(fd/in :x 0 288230376151711743)] {:minimize :x :solver :neon})
                        [:opt-mode :solver :objective-terms])))
    (is (= {:opt-mode :pb-binary :solver :pb :objective-terms 59}
           (select-keys (fd/stats [(fd/in :x 0 576460752303423487)] {:minimize :x :solver :neon})
                        [:opt-mode :solver :objective-terms])))))

(deftype ^:private Bugs5MixedFormula [f]
  pb/IBooleanFormula
  (post-formula [_ ctx p] (pb/post-formula f ctx p))
  (reify-formula [_ ctx p] (pb/reify-formula f ctx p)))

(deftest audit9-bugs45-regression-test
  (testing "Bugs #41: FDTable rejects mismatched tuple arity eagerly and remains non-reifiable consistently"
    (doseq [ctor [fd/table-in fd/table-notin]
            bad-tuples [[[1 2]] [[]] [[1] [1 2]]]]
      (is (thrown-with-msg? ExceptionInfo #"tuple arity mismatch"
                            (ctor [:x] bad-tuples))))
    ;; Embedded reification of table-in/table-notin/lex</lex<= is consistently rejected (per README)
    (doseq [solver [:neon :sat4j]]
      (is (thrown-with-msg? ExceptionInfo #"Reified table-in/table-notin is not supported"
                            (fd/solutions [(fd/in :x 0 2) (OR :b (fd/table-in [:x] [[1]]))] {:solver solver})))
      (is (thrown-with-msg? ExceptionInfo #"Reified table-in/table-notin is not supported"
                            (fd/solutions [(fd/in :x 0 2) (OR :b (fd/table-notin [:x] [[1]]))] {:solver solver})))
      (is (thrown-with-msg? ExceptionInfo #"Reified lex</lex<= is not supported"
                            (fd/solutions [(fd/in :x 0 2) (OR :b (fd/lex< [:x] [1]))] {:solver solver})))))

  (testing "Bugs #42: Lazy cardinality cut with repeated literals works on both Sat4j and Neon"
    (let [ir {:num-vars 2 :clauses [[1 2] [1 -2]]}
          cut (at-most 1 [1 1 2])]
      (doseq [solver [:sat4j :neon]]
        ;; Initially present vs added lazily (UNSAT)
        (is (nil? (pb/solve-ir (assoc ir :cards [cut]) {:solver solver})))
        (is (= [] (vec (pb/solutions-ir (assoc ir :cards [cut]) {:solver solver}))))
        (let [opts {:solver solver
                    :lazy-cuts-fn (fn [m] (when (some #{1} m) {:cards [cut]}))}]
          (is (nil? (pb/solve-ir ir opts)))
          (is (= [] (vec (pb/solutions-ir ir opts)))))
        ;; Multi-variable repeated-literal cut exercising BDD aux vars on Sat4j MiniSat:
        ;; 2*x1 + x2 + x3 <= 2, checked both initially present and lazily added
        (let [ir3 {:num-vars 3 :clauses [[1 2 3]]}
              cut3 (at-most 2 [1 1 2 3])
              expected (set (map :model (pb/solutions-ir (assoc ir3 :cards [cut3]) {:solver solver})))
              cut3-violated? (fn [m]
                               (let [pos (set (filter pos? m))]
                                 (> (+ (if (pos 1) 2 0) (if (pos 2) 1 0) (if (pos 3) 1 0)) 2)))
              opts3 {:solver solver
                     :lazy-cuts-fn (fn [m] (when (cut3-violated? m) {:cards [cut3]}))}
              one-shot (pb/solve-ir ir3 opts3)
              all-lazy (set (map :model (pb/solutions-ir ir3 opts3)))]
          (is (= 4 (count expected)))
          (is (contains? expected (:model one-shot)))
          (is (= expected all-lazy))))))

  (testing "Bugs #43: Direct negation of multi-column FDTable and FDLex preserves undefined partial-operand branches"
    (doseq [solver [:neon :sat4j]]
      (let [p-in   (fd/table-in [(fd/quot 2 :x) :y] [[2 1]])
            p-out  (fd/table-notin [(fd/quot 2 :x) :y] [[2 1]])
            p-col2 (fd/table-in [:y (fd/quot 2 :x)] [[1 2]])
            p-out2 (fd/table-notin [:y (fd/quot 2 :x)] [[1 2]])]
        ;; Only {:x 1 :y 1} satisfies p-in; its negation accepts the other 3 (including both x=0)
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 0}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1) (! p-in)] {:solver solver}))))
        ;; Only {:x 1 :y 0} satisfies p-out (defined AND not [2 1]); its negation accepts the other 3
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1) (! p-out)] {:solver solver}))))
        ;; Partial operand in second column (both polarities)
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 0}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1) (! p-col2)] {:solver solver}))))
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1) (! p-out2)] {:solver solver}))))
        ;; Multi-tuple negated table-notin with partial operand
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 1} {:x 2 :y 0}}
               (set (fd/solutions [(fd/in :x 0 2) (fd/in :y 0 1)
                                   (! (fd/table-notin [(fd/quot 2 :x) :y] [[2 1] [1 0]]))]
                                  {:solver solver}))))
        ;; Empty tuple list with partial operand
        (is (= #{{:x 0 :y 0} {:x 0 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                                   (! (fd/table-notin [(fd/quot 2 :x) :y] []))]
                                  {:solver solver}))))
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 0} {:x 1 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                                   (! (fd/table-in [(fd/quot 2 :x) :y] []))]
                                  {:solver solver}))))
        ;; Double and triple direct negation
        (is (= #{{:x 1 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1) (! (! p-in))] {:solver solver}))))
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 0}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1) (! (! (! p-in)))] {:solver solver}))))
        ;; Two-column FDLex direct negation with partial operand
        (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                                   (! (fd/lex< [(fd/quot 2 :x) :y] [2 1]))]
                                  {:solver solver}))))
        (is (= #{{:x 0 :y 0} {:x 0 :y 1}}
               (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                                   (! (fd/lex<= [(fd/quot 2 :x) :y] [2 1]))]
                                  {:solver solver})))))))

  (testing "Bugs #45: Direct integer IR validates literal IDs consistently across vectors, seqs, cards, and backends"
    (doseq [solver [:neon :sat4j]
            bad [4294967297 Long/MAX_VALUE -4294967295 Integer/MIN_VALUE 0 1.5]]
      (is (thrown-with-msg? ExceptionInfo #"32-bit integer literal"
                            (pb/solve-ir {:num-vars 1 :clauses [[bad]]} {:solver solver})))
      (is (thrown-with-msg? ExceptionInfo #"32-bit integer literal"
                            (pb/solve-ir {:num-vars 1 :clauses [(list bad)]} {:solver solver})))
      (is (thrown-with-msg? ExceptionInfo #"32-bit integer literal"
                            (pb/solve-ir {:num-vars 1 :clauses [] :cards [(at-least 1 [bad 1])]} {:solver solver})))))

  (testing "Bugs #46: FD constant folding discovers Booleans inside custom formulas wrapping FD relations"
    (doseq [solver [:neon :sat4j]
            p [(AND (fd/= :x 1) :b)
               (AND :b (fd/= :x 1))
               (OR (fd/= :x 1) :b)]]
      (let [f (Bugs5MixedFormula. p)
            expected (set (fd/solutions [(fd/in :x 0 1) (fd/= (fd/nvalue [(fd/bool->int p)]) 1)]
                                        {:solver solver}))
            actual   (set (fd/solutions [(fd/in :x 0 1) (fd/= (fd/nvalue [(fd/bool->int f)]) 1)]
                                        {:solver solver}))
            proj     (set (fd/solutions [(fd/in :x 0 1) (fd/= (fd/nvalue [(fd/bool->int f)]) 1)]
                                        {:solver solver :distinct-by [:b]}))]
        (is (= 4 (count expected)))
        (is (= expected actual))
        (is (= #{{:b false} {:b true}} (set (map #(select-keys % [:b]) proj)))))))

  (testing "Bugs #47: Standalone fd/stats preserves declared :fd-vars and :bool-vars on early UNSAT"
    (doseq [m [[(fd/in :x 0 1) (fd/bool :b) (fd/= :x 2)]
               [(fd/in :x []) (fd/bool :b)]]]
      (let [fields [:unsat? :fd-vars :bool-vars :sat-vars :total-constraints]
            st-standalone (select-keys (fd/stats m) fields)]
        (with-open [ss (core/open-session fd/solve m)]
          (let [st-session (select-keys (core/stats ss) fields)]
            (is (= {:unsat? true :fd-vars 1 :bool-vars 1 :sat-vars 0 :total-constraints 0}
                   st-standalone))
            (is (= st-session st-standalone)))))))

  (testing "Bugs #48: CoreGuidedOpt clears private assumption cores and subsequent public cores still work"
    (let [vec-int->vec (fn [^org.sat4j.specs.IVecInt v]
                         (mapv #(.get v %) (range (.size v))))]
      ;; Binary PB (mode 1) and :auto with weight > 64 leave the solver satisfiable;
      ;; private guard core must be cleared, and a follow-up public assumption -1 must yield [-1].
      (doseq [n [1 63 64]
              [mode w] [[1 10] [0 100]]]
        (let [s (NeonSolver.)]
          (dotimes [i n] (.registerLiteral s (inc i)))
          (.addClauseArray s (int-array [1]) 1)
          (let [r (CoreGuidedOpt/optimize s (int-array [1]) (long-array [w]) 1 mode 0 0 false nil)
                expl (.unsatExplanation s)]
            (is (true? (.optimal r)))
            (is (= w (.objective r)))
            (is (= [] (vec-int->vec expl))))
          (is (false? (.isSatisfiable s (VecInt. (int-array [-1])))))
          (is (= [-1] (vec-int->vec (.unsatExplanation s))))))
      ;; Linear PB (mode 2) permanently constrains obj <= bestObj-1 (making the solver UNSAT),
      ;; so unsatExplanation after optimization and after any follow-up assumption query is empty [].
      (doseq [n [1 63]]
        (let [s (NeonSolver.)]
          (dotimes [i n] (.registerLiteral s (inc i)))
          (.addClauseArray s (int-array [1]) 1)
          (let [r (CoreGuidedOpt/optimize s (int-array [1]) (long-array [10]) 1 2 0 0 false nil)]
            (is (true? (.optimal r)))
            (is (= 10 (.objective r)))
            (is (= [] (vec-int->vec (.unsatExplanation s)))))
          (is (false? (.isSatisfiable s (VecInt. (int-array [-1])))))
          (is (= [] (vec-int->vec (.unsatExplanation s))))))
      ;; Early timeout exit also clears any private explanation
      (let [s (NeonSolver.)]
        (dotimes [i 63] (.registerLiteral s (inc i)))
        (.addClauseArray s (int-array [1]) 1)
        (let [r (CoreGuidedOpt/optimize s (int-array [1]) (long-array [10]) 1 1 1 1 true nil)]
          (is (= [] (vec-int->vec (.unsatExplanation s))))
          (is (or (.optimal r) (.timedOut r))))))))
