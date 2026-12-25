(ns rolling-stones.pb-test
  (:require [clojure.test :refer [deftest is testing]]
            [rolling-stones.core :as core :refer [! AND OR NOT IMP IFF XOR NAND NOR
                                                  at-most at-least exactly]]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]))

(defn- truth-table-solutions
  "Brute-force all truth assignments over `vars` satisfying `pred` (taking map {v bool})."
  [vars pred]
  (let [n (count vars)]
    (into #{}
          (for [mask (range (bit-shift-left 1 n))
                :let [m (into {} (map-indexed (fn [i v] [v (bit-test mask i)]) vars))]
                :when (pred m)]
            m))))

(defn- sol-vec->map [sol]
  (into {}
        (map (fn [l]
               (if (sat/not? l)
                 [(:literal l) false]
                 [l true])))
        sol))

(deftest integer-cnf-compilation-test
  (testing "Plain integer vectors are reused and only mentioned IDs are returned"
    ;; Check extreme IDs at compilation only, without allocating a Sat4j solver.
    (let [clauses [[(int 7) -2 7] [5000000 -5000000] [-2147483647 1 2147483647]
                   [4096 -4095] [70000 (int -70000)]]
          ir (#'pb/integer-items->ir clauses {})]
      (is (identical? clauses (:clauses ir)))
      (is (= [1 2 7 4095 4096 70000 5000000 2147483647] (:model-vars ir)))
      (is (= Integer/MAX_VALUE (:num-vars ir)))
      (is (= ir (#'pb/integer-items->ir (seq clauses) {})))))
  (testing "A late fallback preserves earlier clauses, indices, and variable IDs"
    (let [prefix [[5 -2 5] [-9 9] [2]]]
      (doseq [item [(at-most 1 [1 3]) (pb/>= [[2 1] [3 4]] 3)
                    (core/label :last [1 3]) [] '(6 7) #{-1 4}
                    [8 -3N (biginteger 6)] [(short 3) (byte -4)]]]
        (let [items (conj prefix item [-7])]
          (is (= (#'pb/integer-items->ir (seq items) {})
                 (#'pb/integer-items->ir items {})))))
      (doseq [lit [0 Integer/MIN_VALUE 2147483648 Long/MIN_VALUE 99999999999999999999N 2.5 :bad nil]
              extra [[] [[]]]]
        (let [clause [3 lit]
              items (into prefix extra)]
          (is (= {:index (count items) :item clause :literal lit}
                 (try (core/solve (conj items clause))
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))))))))
  (testing "A lazy outer input is consumed once"
    (let [calls (atom 0)
          items (map (fn [id] (swap! calls inc) [id]) [1 3 5])]
      (is (= [1 3 5] (core/solve items)))
      (is (= 3 @calls))))
  (testing "Solver options and sessions retain their original variable sets"
    (let [items [[1 1] [-4 4] [7 -7]]]
      (is (= 2 (count (core/solutions items {:distinct-by [4]}))))
      (is (= [1] (core/backbone items)))
      (is (= [1 -3] (core/solve [[1]] {:minimize [3]})))
      (is (= #{[1 3] [1 -3]} (set (pb/solutions-pb [[1]] {:block-vars [3]}))))
      (with-open [s (core/open-session core/solve items)]
        (is (= [1 -4 7] (core/query-session s [-4 7])))
        (is (thrown? clojure.lang.ExceptionInfo (core/query-session s [3])))))))

(deftest integer-pb-basic-test
  (testing "Integer-level PB <=, >=, =, negative coefficients, duplicates"
    ;; 3*x1 + 5*(~x2) + 2*x3 <= 6, with x1=1, x2=0 -> 3+5=8 > 6 (invalid)
    (let [sols (vec (pb/solutions-pb [(pb/<= [[3 1] [5 -2] [2 3]] 6)]))
          valid? (fn [[l1 l2 l3]]
                   (let [x1 (if (pos? l1) 1 0)
                         x2 (if (pos? l2) 1 0)
                         x3 (if (pos? l3) 1 0)]
                     (<= (+ (* 3 x1) (* 5 (- 1 x2)) (* 2 x3)) 6)))]
      (is (= 5 (count sols)))
      (is (every? valid? sols)))

    ;; Duplicate and complementary literals: 3*x1 + 2*(~x1) = 2 + x1 >= 3 => x1 = 1
    (let [sol (pb/solve-pb [(pb/>= [[3 1] [2 -1]] 3)])]
      (is (= [1] sol))
      (is (map? (meta sol)))
      (is (contains? (meta sol) :decisions)))

    ;; GCD contradiction: 2*x1 + 2*x2 = 3 is UNSAT
    (is (nil? (pb/solve-pb [(pb/= [[2 1] [2 2]] 3)])))

    ;; GCD tightening: 2*x1 + 2*x2 >= 1 <=> x1 + x2 >= 1 (3 solutions)
    (is (= 3 (count (pb/solutions-pb [(pb/>= [[2 1] [2 2]] 1)]))))

    ;; Negative coefficients: -4*x1 + 2*x2 >= -1
    (let [sols (pb/solutions-pb [(pb/>= [[-4 1] [2 2]] -1)])
          expected (for [x1 [0 1] x2 [0 1]
                         :when (>= (+ (* -4 x1) (* 2 x2)) -1)]
                     [(if (= x1 1) 1 -1) (if (= x2 1) 2 -2)])]
      (is (= (set expected) (set sols))))))

(deftest big-integer-coefficients-test
  (testing "Weights exceeding 64-bit long range work via BigInteger"
    (let [big (BigInteger. "100000000000000000000") ; 10^20
          big2 (.multiply big (BigInteger/valueOf 2))
          sol (pb/solve-pb [(pb/>= [[big 1] [big2 2]] big2)
                            (pb/<= [[big 1] [big2 2]] big2)])]
      (is (= [-1 2] sol)))))

(deftest integer-pb-optimization-test
  (testing "Minimize and maximize on integer PB problems"
    ;; 0-1 knapsack: weights [2 3 4 5], values [3 4 5 6], capacity 5
    ;; Best value is 7 (items 1 and 2: weight 2+3=5, value 3+4=7)
    (let [sol (pb/solve-pb [(pb/<= [[2 1] [3 2] [4 3] [5 4]] 5)]
                           {:maximize [[3 1] [4 2] [5 3] [6 4]]})]
      (is (= #{1 2} (sat/true-integer-variables sol)))
      (is (= 7 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol)))))

    ;; Minimize with negative coefficients and offset: minimize (-5*x1 + 3*x2 + 10)
    ;; subject to x1 + x2 >= 1 -> x1=1, x2=0 -> obj = 5
    (let [sol (pb/solve-pb [[1 2]]
                           {:minimize {:terms [[-5 1] [3 2]] :offset 10}})]
      (is (= #{1} (sat/true-integer-variables sol)))
      (is (= 5 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol)))))

    ;; Constant objective (after cancellation): 3*x1 + 3*(~x1) = 3
    (let [sol (pb/solve-pb [[1 2]]
                           {:minimize [[3 1] [3 -1]]})]
      (is (some? sol))
      (is (= 3 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol)))))))

(deftest symbolic-id-translation-test
  (testing "First occurrence determines the ID across all literal sources"
    (let [compiled {:clauses [[] [(! [:a 1])] [[:a 1N] :b] [:c (! :b) :d]
                              [:e :d :c :e] [:f :g (! :f) :h :i] (list :j (! :i))]
                    :cards [(at-most 1 [:c (! :k)])]
                    :pbs [(pb/>= [[5 :l] [3 (! :j)]] 3)]
                    :extra-vars [:m :extra]
                    :user-bools [:b :user]}
          obj {:sense :min :terms [[9 (! :m)] [2 :l]] :offset 3}
          {:keys [ir vars sym->int lit->int int->lit int-obj]} (pb/compiled->int-ir compiled obj)
          expected [[:a 1] :b :c :d :e :f :g :h :i :j :k :l :m :extra :user]]
      (is (= expected vars))
      (is (= (zipmap expected (range 1 16)) sym->int))
      (is (= {:unsat? false :num-vars 15 :model-vars (vec (range 1 16))
              :clauses [[] [-1] [1 2] [3 -2 4] [5 4 3 5] [6 7 -6 8 9] [10 -9]]
              :cards [(at-most 1 [3 -11])]
              :pbs [(pb/>= [[5 12] [3 -10]] 3)]}
             ir))
      (is (= (assoc obj :terms [[9 -13] [2 12]]) int-obj))
      (doseq [[v id] sym->int]
        (is (= [v (! v)] (mapv int->lit [id (- id)])))
        (is (= [id (- id)] (mapv lit->int [v (! v)]))))))
  (testing "Variables from tautologies and objectives alone still reach the solver"
    (is (= #{[:a] [(! :a)]} (set (pb/solutions-symbolic-pb [[:a (! :a)]]))))
    (is (= [:a (! :cost)] (pb/solve-symbolic-pb [[:a]] {:minimize [[1 :cost]]})))
    (is (= [:a :cost] (pb/solve-symbolic-pb [[:a]] {:maximize [[1 :cost]]}))))
  (is (= {:ir {:unsat? true}} (pb/compiled->int-ir {:unsat? true}))))

(deftest symbolic-pb-and-optimization-test
  (testing "Symbolic PB constraints and optimization with arbitrary Clojure keys"
    (let [sol (pb/solve-symbolic-pb
                [(pb/>= [[4 [:item :a]] [3 [:item :b]] [2 [:item :c]]] 5)]
                {:minimize [[10 [:item :a]] [3 [:item :b]] [7 [:item :c]]]})]
      ;; Wait: a=1 (cost 10, w=4) + c=1 (cost 7) = 17; a=1 + b=1 (cost 13, w=7); b=1 + c=1 (cost 10, w=5)!
      (is (= #{[:item :b] [:item :c]} (sat/true-symbolic-variables sol)))
      (is (= 10 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol)))))))

(deftest polarity-aware-zero-overhead-test
  (testing "Top-level cardinality and guarded IMP/OR emit zero Tseitin aux vars"
    ;; Top-level at-least uses 0 aux vars (only 3 user vars)
    (let [sol (pb/solve-symbolic-pb [(at-least 2 [:a :b :c])])]
      (is (= 3 (:sat-vars (meta sol))))
      (is (= 1 (:card-constraints (meta sol))))
      (is (= 0 (:pb-constraints (meta sol)))))

    ;; Guarded (IMP :p (at-least 2 [:a :b :c])) uses 0 aux vars (only 4 user vars)!
    (let [sol (pb/solve-symbolic-pb [(IMP :p (at-least 2 [:a :b :c]))])]
      (is (= 4 (:sat-vars (meta sol)))))

    ;; Guarded (OR :p1 :p2 (at-most 1 [:a :b :c])) uses 0 aux vars (only 5 user vars)!
    (let [sol (pb/solve-symbolic-pb [(OR :p1 :p2 (at-most 1 [:a :b :c]))])]
      (is (= 5 (:sat-vars (meta sol)))))))

(deftest reified-cardinality-and-pb-truth-table-test
  (let [vars [:a :b :c :r]]
    (testing "IFF reification of at-least, at-most, exactly"
      ;; r <=> at-least 2 [a b c]
      (let [sols (pb/solutions-symbolic-pb [(IFF :r (at-least 2 [:a :b :c]))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       vars
                       (fn [{:keys [a b c r]}]
                         (= r (>= (+ (if a 1 0) (if b 1 0) (if c 1 0)) 2))))]
        (is (= (count expected) (count got)))
        (is (= expected (set got))))

      ;; r <=> at-most 1 [a b c]
      (let [sols (pb/solutions-symbolic-pb [(IFF :r (at-most 1 [:a :b :c]))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       vars
                       (fn [{:keys [a b c r]}]
                         (= r (<= (+ (if a 1 0) (if b 1 0) (if c 1 0)) 1))))]
        (is (= (count expected) (count got)))
        (is (= expected (set got))))

      ;; r <=> exactly 2 [a b c]
      (let [sols (pb/solutions-symbolic-pb [(IFF :r (exactly 2 [:a :b :c]))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       vars
                       (fn [{:keys [a b c r]}]
                         (= r (= (+ (if a 1 0) (if b 1 0) (if c 1 0)) 2))))]
        (is (= (count expected) (count got)))
        (is (= expected (set got)))))

    (testing "Negated top-level cardinality & PB"
      ;; NOT (exactly 2 [a b c])
      (let [sols (pb/solutions-symbolic-pb [(NOT (exactly 2 [:a :b :c]))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       [:a :b :c]
                       (fn [{:keys [a b c]}]
                         (not= (+ (if a 1 0) (if b 1 0) (if c 1 0)) 2)))]
        (is (= (count expected) (count got)))
        (is (= expected (set got))))

      ;; NOT (pb/= [[2 :a] [1 :b] [1 :c]] 2)
      (let [sols (pb/solutions-symbolic-pb [(NOT (pb/= [[2 :a] [1 :b] [1 :c]] 2))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       [:a :b :c]
                       (fn [{:keys [a b c]}]
                         (not= (+ (if a 2 0) (if b 1 0) (if c 1 0)) 2)))]
        (is (= (count expected) (count got)))
        (is (= expected (set got)))))

    (testing "Reified weighted PB inside IFF and XOR"
      ;; r <=> (2a + 3b + c >= 3)
      (let [sols (pb/solutions-symbolic-pb [(IFF :r (pb/>= [[2 :a] [3 :b] [1 :c]] 3))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       vars
                       (fn [{:keys [a b c r]}]
                         (= r (>= (+ (if a 2 0) (if b 3 0) (if c 1 0)) 3))))]
        (is (= (count expected) (count got)))
        (is (= expected (set got))))

      ;; (XOR (at-least 2 [:a :b :c]) (pb/<= [[2 :a] [1 :b]] 1))
      (let [sols (pb/solutions-symbolic-pb
                   [(XOR (at-least 2 [:a :b :c])
                         (pb/<= [[2 :a] [1 :b]] 1))])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       [:a :b :c]
                       (fn [{:keys [a b c]}]
                         (not= (>= (+ (if a 1 0) (if b 1 0) (if c 1 0)) 2)
                               (<= (+ (if a 2 0) (if b 1 0)) 1))))]
        (is (= (count expected) (count got)))
        (is (= expected (set got)))))

    (testing "Nested cardinality inside cardinality & half-reified solutions have zero duplicates"
      (let [sols (pb/solutions-symbolic-pb
                   [(at-least 2 [(at-most 1 [:a :b]) (exactly 1 [:c :r])])])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       vars
                       (fn [{:keys [a b c r]}]
                         (and (<= (+ (if a 1 0) (if b 1 0)) 1)
                              (= (+ (if c 1 0) (if r 1 0)) 1))))]
        (is (= (count expected) (count got)))
        (is (= expected (set got))))

      ;; Half-reified (IMP (at-least 2 [:a :b :c]) :r)
      (let [sols (pb/solutions-symbolic-pb [(IMP (at-least 2 [:a :b :c]) :r)])
            got (mapv sol-vec->map sols)
            expected (truth-table-solutions
                       vars
                       (fn [{:keys [a b c r]}]
                         (or (< (+ (if a 1 0) (if b 1 0) (if c 1 0)) 2) r)))]
        (is (= (count expected) (count got)))
        (is (= expected (set got)))))))

(deftest core-backwards-compatibility-test
  (testing "Existing rolling-stones.core API continues to work identically"
    (is (= [1 -2 -3] (core/solve [[1] [1 2] [-1 2 -3]])))
    (is (= 3 (count (core/solutions [[1] [1 2] [-1 2 -3]]))))
    (is (= 5 (count (core/solutions-symbolic-formula
                      (XOR (AND :p :q (! :r)) (IFF :p (IMP :q :r)))))))))

(deftest edge-cases-and-timeout-test
  (testing "Empty input and single-formula input"
    (is (= [] (pb/solve-symbolic-pb [])))
    (is (= [[]] (vec (pb/solutions-symbolic-pb []))))
    (let [sol (pb/solve-symbolic-pb (IMP :a (at-most 1 [:b :c])))]
      (is (some? sol))
      (is (= 3 (:sat-vars (meta sol))))
      ;; (at-most 1 [:b :c]) has k=1, so guarded form simplifies to a single CNF clause -> :sat!
      (is (= :sat (:solver (meta sol)))))
    (is (= 7 (count (pb/solutions-symbolic-pb (IMP :a (at-most 1 [:b :c])))))))

  (testing "Automatic dispatch selects :sat for pure CNF/cardinality and :pb when PB/objective needed"
    (is (= :sat (:solver (meta (pb/solve-symbolic-pb [(at-least 2 [:a :b :c])])))))
    (is (= :sat (:solver (meta (first (pb/solutions-symbolic-pb [(at-least 2 [:a :b :c])]))))))
    (is (= :pb (:solver (meta (pb/solve-symbolic-pb (IMP :a (at-least 2 [:b :c :d])))))))
    (is (= :pb (:solver (meta (pb/solve-symbolic-pb [(pb/>= [[2 :a] [3 :b]] 3)])))))
    (is (= :pb (:solver (meta (pb/solve-symbolic-pb [(at-least 1 [:a :b])]
                                                    {:minimize [[1 :a] [2 :b]]})))))
    (is (= :custom (:solver (meta (pb/solve-symbolic-pb [(at-least 1 [:a :b])]
                                                        {:solver-fn #(org.sat4j.pb.SolverFactory/newCuttingPlanes)}))))))

  (testing "Integer solve-pb & solutions-pb match core on empty input and gap variable IDs"
    (is (= [] (pb/solve-pb [])))
    (is (= [[]] (vec (pb/solutions-pb []))))
    (is (= [-1 3] (pb/solve-pb [[1 3]])))
    (is (= #{[-1 3] [1 -3] [1 3]} (set (pb/solutions-pb [[1 3]]))))
    (is (= 3 (count (pb/solutions-pb [[1 3]])))))

  (testing "Conflict timeout sets timeout-atom and returns nil"
    ;; Pigeonhole PHP(10, 9) using clauses (hard for resolution without PB):
    ;; 10 pigeons into 9 holes using pairwise clauses (not PB cardinality)
    (let [pigeons 9
          holes 8
          at-least-one (for [p (range pigeons)]
                         (vec (for [h (range holes)] [:p p h])))
          at-most-one (for [h (range holes)
                            p1 (range pigeons)
                            p2 (range (inc p1) pigeons)]
                        [(! [:p p1 h]) (! [:p p2 h])])
          ta (atom false)]
      (binding [sat/*timeout-on-conflicts* true]
        (let [res (pb/solve-symbolic-pb (concat at-least-one at-most-one)
                                        {:timeout 1 :timeout-atom ta})]
          (is (nil? res))
          (is (true? @ta)))))))

(deftest phase-selection-strategy-test
  (testing ":positive and :negative strategies bias unconstrained variables as expected"
    (is (= [1 2 3] (core/solve [[1 2 3]] {:strategy :positive})))
    (is (= #{:a :b :c} (set (core/solve-symbolic-formula (OR :a :b :c) {:strategy :positive}))))
    ;; With :negative on (OR :a :b :c), two variables stay false and only one is forced true
    (let [sol (core/solve-symbolic-formula (OR :a :b :c) {:strategy :negative})]
      (is (= 1 (count (sat/true-symbolic-variables sol))))))

  (testing "All keyword strategies and IPhaseSelectionStrategy instances work for SAT and PB"
    (doseq [strat [:positive :negative :random :rsat :rsat-learned :last-learned :auto-erase
                   (org.sat4j.minisat.orders.PositiveLiteralSelectionStrategy.)]]
      (is (some? (core/solve-symbolic-formula (OR :a :b :c) {:strategy strat})))
      (is (some? (pb/solve-symbolic-pb [(pb/>= [[2 :a] [3 :b]] 3)] {:strategy strat})))
      (is (= 7 (count (core/solutions-symbolic-formula (OR :a :b :c) {:strategy strat}))))))

  (testing "Unknown :strategy throws ex-info"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :strategy"
                          (core/solve [[1 2]] {:strategy :nonexistent})))))

(deftest audit-regression-pb-test
  (testing "#18: PB entry points reject conflicting objectives and unknown option values"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :minimize and :maximize"
                          (pb/solve-pb [[1 2]] {:minimize [[1 1]] :maximize [[1 2]]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :minimize and :maximize"
                          (pb/solve-symbolic-pb [(OR :a :b)] {:minimize [[1 :a]] :maximize [[1 :b]]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :opt-strategy"
                          (pb/solve-pb [[1 2]] {:minimize [[1 1]] :opt-strategy :wrong})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :opt-strategy"
                          (pb/ir-stats {:unsat? false :num-vars 1 :clauses [[1]] :cards [] :pbs []}
                                       {:opt-strategy :wrong}))))

  (testing "#17: Repeated optimization probes honor single monotonic wall-clock deadline"
    ;; PHP(9,8) is hard for pure resolution (Sat4j), whereas NeonSolver proves it UNSAT in <1ms via
    ;; Cutting Planes. Test Sat4j on unguarded PHP(9,8) and NeonSolver on guarded PHP(9,8) so BOTH
    ;; solvers exercise repeated optimization probes against a monotonic wall-clock deadline.
    (let [pigeons 9
          holes 8
          at-least-one (for [p (range pigeons)]
                         (vec (for [h (range holes)] [:p p h])))
          at-most-one (for [h (range holes)
                            p1 (range pigeons)
                            p2 (range (inc p1) pigeons)]
                        [(! [:p p1 h]) (! [:p p2 h])])
          ta-sat4j (atom false)
          t0 (System/nanoTime)
          res-sat4j (pb/solve-symbolic-pb (concat at-least-one at-most-one)
                                          {:minimize [[1 [:p 0 0]]]
                                           :opt-strategy :binary
                                           :solver :sat4j
                                           :timeout 60
                                           :timeout-atom ta-sat4j})
          elapsed-sat4j (/ (- (System/nanoTime) t0) 1e6)
          guarded-alo (for [p (range pigeons)]
                        (into [:escape] (for [h (range holes)] [:p p h])))
          guarded-amo (for [h (range holes)
                            p1 (range pigeons)
                            p2 (range (inc p1) pigeons)]
                        [:escape (! [:p p1 h]) (! [:p p2 h])])
          ta-neon (atom false)
          t1 (System/nanoTime)
          res-neon (pb/solve-symbolic-pb (concat guarded-alo guarded-amo)
                                         {:minimize [[1 :escape]]
                                          :opt-strategy :binary
                                          :solver :neon
                                          :strategy :positive
                                          :timeout 60
                                          :timeout-atom ta-neon})
          elapsed-neon (/ (- (System/nanoTime) t1) 1e6)]
      (is (nil? res-sat4j))
      (is (true? @ta-sat4j))
      (is (< elapsed-sat4j 2000))
      (is (nil? res-neon))
      (is (true? @ta-neon))
      (is (< elapsed-neon 2000))))

  (testing "#17: :allow-suboptimal? returns feasible incumbent on wall-clock and conflict timeouts"
    ;; Guard PHP(9,8) with :escape so :escape=true is immediately feasible (0 conflicts with :positive),
    ;; while proving :escape=false UNSAT requires solving PHP(9,8).
    (let [pigeons 9
          holes 8
          at-least-one (for [p (range pigeons)]
                         (into [:escape] (for [h (range holes)] [:p p h])))
          at-most-one (for [h (range holes)
                            p1 (range pigeons)
                            p2 (range (inc p1) pigeons)]
                        [:escape (! [:p p1 h]) (! [:p p2 h])])
          formula (vec (concat at-least-one at-most-one))]
      (doseq [opt-strat [:binary :linear]
              timeout-opts [{:timeout 40} {:timeout-on-conflicts 20}]]
        ;; Without :allow-suboptimal? -> nil and timeout-atom true
        (let [ta (atom false)
              t0 (System/nanoTime)
              res (pb/solve-symbolic-pb formula
                                        (merge {:minimize [[1 :escape]]
                                                :opt-strategy opt-strat
                                                :strategy :positive
                                                :timeout-atom ta}
                                               timeout-opts))
              elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
          (is (nil? res) (str "Expected nil without :allow-suboptimal? for " opt-strat " " timeout-opts))
          (is (true? @ta))
          (is (< elapsed-ms 2000)))
        ;; With :allow-suboptimal? true -> feasible incumbent with :optimal? false and timeout-atom true
        (let [ta (atom false)
              t0 (System/nanoTime)
              res (pb/solve-symbolic-pb formula
                                        (merge {:minimize [[1 :escape]]
                                                :opt-strategy opt-strat
                                                :strategy :positive
                                                :allow-suboptimal? true
                                                :timeout-atom ta}
                                               timeout-opts))
              elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
          (is (some? res) (str "Expected incumbent with :allow-suboptimal? for " opt-strat " " timeout-opts))
          (is (contains? (set res) :escape))
          (is (= 1 (:objective (meta res))))
          (is (false? (:optimal? (meta res))))
          (is (true? @ta))
          (is (< elapsed-ms 2000))))))

  (testing "#17: Lazy enumeration after optimization respects monotonic wall-clock timeout"
    (let [ta (atom false)
          ;; 2^8 - 1 = 255 optimal models with :z = false
          sols (pb/solutions-symbolic-pb
                 [(vec (for [i (range 8)] [:x i]))]
                 {:minimize [[1 :z]] :timeout 50 :timeout-atom ta})
          m1 (first sols)]
      (is (some? m1))
      (is (true? (:optimal? (meta m1))))
      (Thread/sleep 90)
      (is (empty? (doall (rest sols))))
      (is (true? @ta))))

  (testing "#28: Integer PB enumeration with explicit :block-vars terminates and retains projected vars"
    (let [s1 (doall (take 10 (pb/solutions-pb [[1 3]] {:block-vars [2]})))]
      (is (= 2 (count s1)))
      (is (= 2 (count (set s1))))
      (is (= #{-2 2} (set (map second s1))))
      (is (every? #(= [1 2 3] (mapv (fn [l] (Math/abs (int l))) %)) s1)))
    (let [s2 (doall (take 10 (pb/solutions-pb [[1 3]] {:block-vars [2] :minimize [[1 1]]})))]
      (is (= 2 (count s2)))
      (is (= #{[-1 -2 3] [-1 2 3]} (set s2))))
    (let [s3 (doall (take 10 (pb/solutions-pb [[1 3]] {:block-vars [2] :maximize [[1 1]]})))]
      (is (= 2 (count s3)))
      (is (= #{-2 2} (set (map second s3))))
      (is (every? #(some #{1} %) s3)))
    ;; Projection variable beyond max clause variable
    (let [s4 (doall (take 10 (pb/solutions-pb [[1 3]] {:block-vars [5]})))]
      (is (= 2 (count s4)))
      (is (= #{-5 5} (set (map #(nth % 2) s4)))))
    ;; Invalid :block-vars rejected
    (doseq [bad [[0] [-1] [:x] false :not-a-coll]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (pb/solutions-pb [[1 3]] {:block-vars bad})))))

  (testing "#36: pb/solutions-ir enumerates all signed assignments for free variables with and without optimization"
    (let [cs [[:a (! :a)] [:b (! :b)]]
          compiled-ir (:ir (pb/compiled->int-ir (pb/compile-symbolic-pb cs)))
          hand-ir {:unsat? false :num-vars 2 :clauses [] :cards [] :pbs []}
          expected-all #{[-1 -2] [-1 2] [1 -2] [1 2]}
          expected-min1 #{[-1 -2] [-1 2]}]
      (doseq [ir [compiled-ir hand-ir]]
        (let [m-default (mapv :model (take 10 (pb/solutions-ir ir nil)))
              m-block   (mapv :model (take 10 (pb/solutions-ir ir {:block-vars [1 2]})))
              m-opt     (mapv :model (take 10 (pb/solutions-ir ir {:objective {:sense :min :terms [[1 1]] :offset 0}})))
              m-opt-blk (mapv :model (take 10 (pb/solutions-ir ir {:objective {:sense :min :terms [[1 1]] :offset 0}
                                                                   :block-vars [1 2]})))]
          (is (= 4 (count m-default)))
          (is (= expected-all (set m-default)))
          (is (= 4 (count m-block)))
          (is (= expected-all (set m-block)))
          (is (= 2 (count m-opt)))
          (is (= expected-min1 (set m-opt)))
          (is (= 2 (count m-opt-blk)))
          (is (= expected-min1 (set m-opt-blk))))
        ;; Direct solve-ir also returns full signed model
        (is (= [-1 -2] (:model (pb/solve-ir ir)))))
      ;; Sparse integer PB list is still preserved (variable 2 omitted unless requested)
      (is (= #{[-1 3] [1 -3] [1 3]} (set (pb/solutions-pb [[1 3]]))))))

  (testing "ISolver.getStat works uniformly across Solver and ISolver decorators for stats and conflict budgets"
    (let [mk-dec #(proxy [org.sat4j.tools.SolverDecorator]
                    [(org.sat4j.minisat.SolverFactory/newDefault)])
          sol-std (pb/solve-pb [[1 2] [-1 2]])
          sol-dec (pb/solve-pb [[1 2] [-1 2]] {:solver-fn mk-dec})]
      (doseq [m [(meta sol-std) (meta sol-dec)]]
        (doseq [k [:starts :decisions :propagations :conflicts :learned-clauses
                   :learned-literals :root-simplifications :imported-units]]
          (is (number? (get m k)) (str "Missing or non-numeric stat " k))))
      ;; Conflict budget works with non-Solver ISolver decorator
      (let [pigeons 9
            holes 8
            at-least-one (for [p (range pigeons)]
                           (vec (for [h (range holes)] [:p p h])))
            at-most-one (for [h (range holes)
                              p1 (range pigeons)
                              p2 (range (inc p1) pigeons)]
                          [(! [:p p1 h]) (! [:p p2 h])])
            ta (atom false)
            res (pb/solve-symbolic-pb (concat at-least-one at-most-one)
                                      {:solver-fn mk-dec
                                       :timeout-on-conflicts 5
                                       :timeout-atom ta})]
        (is (nil? res))
        (is (true? @ta))))))

(deftest weighted-map-pb-and-objectives-test
  (testing "pb/<=, pb/>=, pb/= and :minimize/:maximize accept weighted maps {lit weight} cleanly"
    ;; Symbolic knapsack via weighted maps in both constraints and objective
    (let [sol (pb/solve-symbolic-pb
                [(pb/<= {:tent 6, :stove 4, :bag 5, :camera 3} 12)]
                {:maximize {:tent 14, :stove 10, :bag 12, :camera 13}})]
      (is (= 35 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol))))
      (is (= #{:stove :bag :camera}
             (into #{} (remove sat/not?) sol))))
    ;; Integer-level PB with weighted maps
    (let [sol (pb/solve-pb [(pb/<= {1 2, 2 3, 3 4, 4 5} 5)]
                           {:maximize {1 3, 2 4, 3 5, 4 6}})]
      (is (= 7 (:objective (meta sol))))
      (is (= [1 2 -3 -4] sol)))
    ;; Structured {:terms ... :offset ...} accepts a weighted map in :terms too
    (let [sol (pb/solve-symbolic-pb
                [(pb/>= {:a 4, :b 3, :c 2} 5)]
                {:minimize {:terms {:a 10, :b 3, :c 7} :offset 100}})]
      (is (= 110 (:objective (meta sol)))))
    ;; A symbolic variable literally named :terms with an integer weight is treated as a weighted map
    (let [sol (pb/solve-symbolic-pb
                [(pb/= {:terms 1, :other 1} 1)]
                {:maximize {:terms 5, :other 2}})]
      (is (= 5 (:objective (meta sol))))
      (is (= #{:terms} (into #{} (remove sat/not?) sol))))
    ;; Non-integer weight throws a clear error instead of silently optimizing 0
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Weighted PB map values must be integers"
                          (pb/solve-symbolic-pb [(pb/<= {:a 1} 1)] {:maximize {:a :bad}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Weighted PB map values must be integers"
                          (pb/<= {:a "bad"} 1)))))
