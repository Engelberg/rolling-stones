(ns rolling-stones.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [rolling-stones.core :as core :refer [! NOT AND OR XOR IFF IMP NAND NOR
                                                  at-most at-least exactly]]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]))

(deftest integer-cnf-and-pb-via-core-test
  (testing "Standard integer CNF, empty input, and gap variable IDs"
    (is (= [1 -2 -3] (core/solve [[1] [1 2] [-1 2 -3]])))
    (is (= [[1 -2 -3] [1 2 -3] [1 2 3]] (vec (core/solutions [[1] [1 2] [-1 2 -3]]))))
    (is (nil? (core/solve [[1] [-1]])))
    (is (= [] (core/solve [])))
    (is (= [[]] (vec (core/solutions []))))
    (is (= [-1 3] (core/solve [[1 3]])))
    (is (= #{[-1 3] [1 -3] [1 3]} (set (core/solutions [[1 3]]))))
    (is (= 3 (count (core/solutions [[1 3]]))))
    (is (= :sat (:solver (meta (core/solve [[1 2]]))))))

  (testing "PB constraints and optimization directly through core/solve"
    (let [sol (core/solve [(pb/<= [[2 1] [3 2] [4 3] [5 4]] 5)]
                          {:maximize {1 3, 2 4, 3 5, 4 6}})]
      (is (= #{1 2} (core/true-integer-variables sol)))
      (is (= 7 (:objective (meta sol))))
      (is (= :pb (:solver (meta sol))))))

  (testing "3-arity timeout + timeout-atom backwards compatibility"
    (let [pigeons 9 holes 8
          v (fn [p h] (+ (* p holes) h 1))
          cl (vec (concat (for [p (range pigeons)] (vec (for [h (range holes)] (v p h))))
                          (for [h (range holes) p1 (range pigeons) p2 (range (inc p1) pigeons)]
                            [(- (v p1 h)) (- (v p2 h))])))
          ta (atom false)]
      (binding [sat/*timeout-on-conflicts* true]
        (is (nil? (core/solve cl 1 ta)))
        (is (true? @ta)))

      ;; :timeout-on-conflicts option works without dynamic binding
      (let [ta2 (atom false)]
        (is (nil? (core/solve cl {:timeout-on-conflicts 1 :timeout-atom ta2})))
        (is (true? @ta2)))

      ;; Specifying both :timeout and :timeout-on-conflicts throws
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :timeout and :timeout-on-conflicts"
                            (core/solve [[1 2]] {:timeout 1000 :timeout-on-conflicts 10}))))))

(deftest symbolic-cnf-and-pb-via-core-test
  (testing "Symbolic CNF with keywords and arbitrary Clojure data (vectors, maps, sets)"
    (is (= [:p (! :q) (! :r)]
           (core/solve-symbolic-cnf [[:p] [:p :q] [(! :p) :q (! :r)]])))
    (is (= 3 (count (core/solutions-symbolic-cnf [[:p] [:p :q] [(! :p) :q (! :r)]]))))
    (is (= 2 (count (core/solutions-symbolic-cnf
                      [[:p] [:p :q] [(! :p) :q (! :r)] (at-least 2 [:p :q :r])]))))

    ;; Arbitrary Clojure data as variables (including vectors like [2 6]!)
    (let [sol (core/solve-symbolic-cnf
                [[{:name "Bob"}]
                 [{:name "Bob"} [2 6]]
                 [(! {:name "Bob"}) [2 6] (! #{4})]])]
      (is (contains? (core/true-symbolic-variables sol) {:name "Bob"}))
      (is (= "(! :x)" (pr-str (! :x))))))

  (testing "PB constraints and optimization directly through core/solve-symbolic-cnf"
    (let [sol (core/solve-symbolic-cnf
                [(pb/>= [[4 :a] [3 :b] [2 :c]] 5)]
                {:minimize {:a 10, :b 3, :c 7}})]
      (is (= #{:b :c} (core/true-symbolic-variables sol)))
      (is (= 10 (:objective (meta sol)))))))

(deftest symbolic-formula-and-reification-via-core-test
  (testing "Classic symbolic formulas preserve metadata and match exact solutions"
    (let [f (XOR (AND :p :q (! :r)) (IFF :p (IMP :q :r)))
          sol (core/solve-symbolic-formula f)
          sols (vec (core/solutions-symbolic-formula f))]
      (is (some? sol))
      (is (map? (meta sol)))
      (is (contains? (meta sol) :decisions))
      (is (= 5 (count sols)))
      (is (= 5 (count (set sols))))))

  (testing "Nested/reified cardinality and PB inside core/solve-symbolic-formula"
    ;; (at-most 1 [(OR :x :y) (OR :p :q)]) -> 7 distinct solutions
    (let [sols (vec (core/solutions-symbolic-formula [(at-most 1 [(OR :x :y) (OR :p :q)])]))]
      (is (= 7 (count sols)))
      (is (= 7 (count (set sols)))))

    ;; (IMP :a (at-most 1 [:b :c])) -> 7 distinct solutions
    (let [sols (vec (core/solutions-symbolic-formula (IMP :a (at-most 1 [:b :c]))))]
      (is (= 7 (count sols)))
      (is (= 7 (count (set sols)))))

    ;; Optimization via core/solve-symbolic-formula
    (let [sol (core/solve-symbolic-formula
                [(IMP :a (at-least 2 [:b :c :d]))
                 :a]
                {:minimize {:a 1, :b 5, :c 2, :d 3}})]
      (is (= #{:a :c :d} (core/true-symbolic-variables sol)))
      (is (= 6 (:objective (meta sol)))))))

(deftest core-does-not-expose-pb-comparison-clones-test
  (testing "core keeps clojure.core comparison names clean (pb/<= etc. live in rolling-stones.pb)"
    (is (nil? (get (ns-publics 'rolling-stones.core) '<=)))
    (is (nil? (get (ns-publics 'rolling-stones.core) '>=)))
    (is (nil? (get (ns-publics 'rolling-stones.core) '=)))))

(deftest weighted-map-cardinality-constraints-test
  (testing "Integer solver: at-most / at-least / exactly with weighted maps"
    ;; 3*x1 + 5*(not x2) + 2*x3 <= 6
    (let [sols (set (core/solutions [(at-most 6 {1 3, -2 5, 3 2})]))
          exp (into #{}
                    (for [x1 [0 1] x2 [0 1] x3 [0 1]
                          :when (<= (+ (* 3 x1) (* 5 (- 1 x2)) (* 2 x3)) 6)]
                      [(if (= x1 1) 1 -1)
                       (if (= x2 1) 2 -2)
                       (if (= x3 1) 3 -3)]))]
      (is (= exp sols)))

    ;; Knapsack using core/at-most without requiring pb/<=
    (let [sol (core/solve [(at-most 5 {1 2, 2 3, 3 4, 4 5})]
                          {:maximize {1 3, 2 4, 3 5, 4 6}})]
      (is (= #{1 2} (core/true-integer-variables sol)))
      (is (= 7 (:objective (meta sol)))))

    ;; exactly & at-least with negative weights
    (let [sols (set (core/solutions [(exactly 1 {1 3, 2 -2})]))]
      (is (= #{[1 2]} sols)))
    (let [sols (set (core/solutions [(at-least 5 {1 4, 2 3, 3 2})]))
          exp (into #{}
                    (for [x1 [0 1] x2 [0 1] x3 [0 1]
                          :when (>= (+ (* 4 x1) (* 3 x2) (* 2 x3)) 5)]
                      [(if (= x1 1) 1 -1)
                       (if (= x2 1) 2 -2)
                       (if (= x3 1) 3 -3)]))]
      (is (= exp sols))))

  (testing "Symbolic CNF and formula solvers: weighted maps, vector vars, and reification"
    (is (core/constraint? (at-most 6 {:a 3, :b 5})))
    (is (pb/pb-constraint? (at-most 6 {:a 3, :b 5})))
    (is (core/constraint? (at-least 4 {:a 2, :b 3})))
    (is (core/constraint? (exactly 5 {:a 2, :b 3})))

    ;; Symbolic CNF with vector variable names and negated literals
    (let [sols (set (map core/true-symbolic-variables
                         (core/solutions-symbolic-cnf
                           [(at-most 4 {[0 1] 2, [0 2] 3, (! :c) 2})])))]
      (is (= (into #{}
                   (for [a [false true] b [false true] c [false true]
                         :when (<= (+ (if a 2 0) (if b 3 0) (if (not c) 2 0)) 4)]
                     (cond-> #{} a (conj [0 1]) b (conj [0 2]) c (conj :c))))
             sols)))

    ;; Nested/reified inside IMP, NOT, IFF and compound formula keys
    (let [sols (set (map core/true-symbolic-variables
                         (core/solutions-symbolic-formula
                           [(IMP :p (at-least 5 {:a 3, :b 4, :c 2}))
                            (IFF :eq (exactly 5 {:a 3, :b 4, :c 2}))])))
          exp (into #{}
                    (for [p [false true] eq [false true]
                          a [false true] b [false true] c [false true]
                          :let [s (+ (if a 3 0) (if b 4 0) (if c 2 0))]
                          :when (and (or (not p) (>= s 5))
                                     (= eq (= s 5)))]
                      (cond-> #{} p (conj :p) eq (conj :eq) a (conj :a) b (conj :b) c (conj :c))))]
      (is (= exp sols)))

    ;; All unit weights downgrade automatically to pure :sat
    (let [sol (core/solve-symbolic-formula [(at-least 2 {:a 1, :b 1, :c 1})])]
      (is (= :sat (:solver (meta sol)))))

    ;; Unweighted 2-arg vector variables remain completely unambiguous
    (let [sols (vec (core/solutions-symbolic-cnf [(exactly 1 [[1 :a] [1 :b] [1 :c]])]))]
      (is (= 3 (count sols)))
      (is (= #{#{[1 :a]} #{[1 :b]} #{[1 :c]}}
             (set (map core/true-symbolic-variables sols))))))

  (testing "Flipped-order and MapEntry guards throw informative errors"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer weight"
                          (at-most 6 {3 :a})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer weight"
                          (at-least 6 {3 :a})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer weight"
                          (exactly 6 {3 :a})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"integer bound"
                          (at-most {:a 3} 6)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"MapEntry"
                          (at-most 6 (filter (comp pos? val) {:a 3, :b 0}))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"MapEntry"
                          (at-least 2 (seq {:a 3, :b 5}))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"MapEntry"
                          (exactly 3 (seq {:a 3})))))

  (testing "core :minimize / :maximize accept unweighted collections and weighted maps, rejecting invalid inputs"
    ;; Integer unweighted collection
    (let [sol (core/solve [[1 2] [2 3] [1 3]] {:minimize [1 2 3]})]
      (is (= 2 (count (core/true-integer-variables sol))))
      (is (= 2 (:objective (meta sol)))))

    ;; Symbolic CNF unweighted collection with vector variables (unambiguous!)
    (let [sol (core/solve-symbolic-cnf
                [[[0 1] [0 2]] [[0 2] [1 2]] [[0 1] [1 2]]]
                {:minimize [[0 1] [0 2] [1 2]]})]
      (is (= 2 (count (core/true-symbolic-variables sol))))
      (is (= 2 (:objective (meta sol)))))

    ;; Symbolic CNF unweighted set of map variables
    (let [v1 {:r 0 :c 1}
          v2 {:r 0 :c 2}
          v3 {:r 1 :c 2}
          sol (core/solve-symbolic-cnf
                [[v1 v2] [v2 v3] [v1 v3]]
                {:minimize #{v1 v2 v3}})]
      (is (= 2 (count (core/true-symbolic-variables sol))))
      (is (= 2 (:objective (meta sol)))))

    ;; Symbolic formula with compound formulas in unweighted collection and weighted map
    (let [sol1 (core/solve-symbolic-formula
                 [(at-most 2 [:a :b :c :d])]
                 {:maximize [(AND :a :b) (AND :c :d) :a]})
          sol2 (core/solve-symbolic-formula
                 [(at-most 2 [:a :b :c :d])]
                 {:maximize {(AND :a :b) 10, (AND :c :d) 4, :c 3}})]
      (is (= 2 (:objective (meta sol1))))
      (is (= #{:a :b} (core/true-symbolic-variables sol1)))
      (is (= 10 (:objective (meta sol2))))
      (is (= #{:a :b} (core/true-symbolic-variables sol2))))

    ;; Integer solve rejects old [[weight lit] ...] pair-vector form
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-zero integer literals"
                          (core/solve [[1 2]] {:maximize [[3 1] [4 2]]})))
    ;; Flipped map order rejected
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer weight"
                          (core/solve-symbolic-formula [:a] {:minimize {3 :a}})))
    ;; pb's internal {:terms ... :offset ...} map rejected in core
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer weight"
                          (core/solve [[1 2]] {:minimize {:terms [[3 1]] :offset 5}})))
    ;; MapEntry guard on :minimize / :maximize
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"MapEntry"
                          (core/solve-symbolic-formula [:a] {:minimize (filter (comp pos? val) {:a 3 :b 0})})))
    ;; Bare scalar variable or formula record rejected
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"weighted map"
                          (core/solve-symbolic-formula [:a] {:minimize :a})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"weighted map"
                          (core/solve-symbolic-formula [:a :b] {:minimize (AND :a :b)})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"weighted map"
                          (at-most 1 (AND :a :b))))
    ;; Both :minimize and :maximize rejected
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both"
                          (core/solve-symbolic-formula [:a] {:minimize [:a] :maximize [:a]})))))

(deftest optimal-solutions-enumeration-via-core-test
  (testing "core/solutions enumerates all tied optimal integer solutions"
    ;; Triangle vertex cover: 3 tied optimal solutions of size 2
    (let [sols (vec (core/solutions [[1 2] [2 3] [1 3]] {:minimize [1 2 3]}))]
      (is (= 3 (count sols)))
      (is (= #{#{1 2} #{2 3} #{1 3}} (set (map core/true-integer-variables sols))))
      (is (every? #(= 2 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols)))

    ;; Weighted knapsack tie: {1, 2} (val 6) and {3} (val 6)
    (let [sols (vec (core/solutions [(at-most 4 {1 2, 2 2, 3 4})]
                                    {:maximize {1 3, 2 3, 3 6}}))]
      (is (= 2 (count sols)))
      (is (= #{#{1 2} #{3}} (set (map core/true-integer-variables sols))))
      (is (every? #(= 6 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols)))

    ;; Unique optimum & UNSAT
    (let [sols (vec (core/solutions [(at-most 5 {1 2, 2 3, 3 4, 4 5})]
                                    {:maximize {1 3, 2 4, 3 5, 4 6}}))]
      (is (= 1 (count sols)))
      (is (= #{1 2} (core/true-integer-variables (first sols)))))
    (is (empty? (core/solutions [[1] [-1]] {:minimize [1]}))))

  (testing "core/solutions-symbolic-cnf and core/solutions-symbolic-formula enumerate all optimal solutions"
    ;; Symbolic CNF with vector variables
    (let [sols (vec (core/solutions-symbolic-cnf
                      [[[0 1] [0 2]] [[0 2] [1 2]] [[0 1] [1 2]]]
                      {:minimize [[0 1] [0 2] [1 2]]}))]
      (is (= 3 (count sols)))
      (is (= #{#{[0 1] [0 2]} #{[0 2] [1 2]} #{[0 1] [1 2]}}
             (set (map core/true-symbolic-variables sols))))
      (is (every? #(= 2 (:objective (meta %))) sols)))

    ;; Symbolic formula with compound formulas in objective (projected over user vars, no dupes!)
    (let [sols (vec (core/solutions-symbolic-formula
                      [(at-most 2 [:a :b :c :d])]
                      {:maximize [(AND :a :b) (AND :c :d)]}))]
      (is (= 2 (count sols)))
      (is (= #{#{:a :b} #{:c :d}}
             (set (map core/true-symbolic-variables sols))))
      (is (every? #(= 1 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols)))

    ;; Weighted map objective with tied optima
    (let [sols (vec (core/solutions-symbolic-formula
                      [(at-most 4 {:a 2, :b 2, :c 4})]
                      {:maximize {:a 3, :b 3, :c 6}}))]
      (is (= 2 (count sols)))
      (is (= #{#{:a :b} #{:c}}
             (set (map core/true-symbolic-variables sols))))
      (is (every? #(= 6 (:objective (meta %))) sols)))

    ;; UNSAT returns empty seq
    (is (empty? (core/solutions-symbolic-formula [:a (! :a)] {:minimize [:a]})))))

(deftest audit-regression-core-test
  (testing "#7: Repeated and complementary literals in native integer cardinality constraints"
    ;; [1 1 2] -> 2*x1 + x2 = 1 => x1=false, x2=true (must match symbolic & with objective!)
    (is (= [[-1 2]] (vec (core/solutions [(exactly 1 [1 1 2])]))))
    (is (= [[-1 2]] (vec (core/solutions [(exactly 1 [1 1 2])] {:maximize [2]}))))
    (is (= [[-1 2]] (vec (core/solutions [(exactly 1 [1 1 2])] {:minimize [2]}))))
    (is (= #{[(! :a) :b]} (set (core/solutions-symbolic-cnf [(exactly 1 [:a :a :b])]))))
    ;; Complementary literals: 1 + (-1) + 2 = 1 => x2 = false, x1 free
    (is (= #{[-1 -2] [1 -2]} (set (core/solutions [(exactly 1 [1 -1 2])]))))
    ;; at-most / at-least with duplicates match brute-force
    (is (= #{[-1 -2] [-1 2]} (set (core/solutions [(at-most 1 [1 1 2])]))))
    (is (= #{[1 -2] [1 2]} (set (core/solutions [(at-least 2 [1 1 2])])))))

  (testing "#8: Falsey and invalid items are rejected with position instead of truncating input"
    (doseq [bad [[[1] nil [-1]]
                 [[1] false [-1]]
                 [[1] true [-1]]
                 [[1] [0] [-1]]]]
      (let [ex (try (core/solve bad) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= 1 (:index (ex-data ex))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"index 1"
                          (core/solve-symbolic-cnf [[:a] nil [(! :a)]])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"index 1"
                          (core/solve-symbolic-formula [:a nil (! :a)]))))

  (testing "#9: Set-valued symbolic CNF clauses work while formula mode keeps set variable keys"
    (is (nil? (core/solve-symbolic-cnf [#{:x :y} [(! :x)] [(! :y)]])))
    (is (nil? (core/solve-symbolic-cnf [#{}])))
    (is (= #{#{(! :x) :y} #{:x (! :y)} #{:x :y}}
           (set (map set (core/solutions-symbolic-cnf [#{:x :y}])))))
    ;; Formula mode treats a set as a single symbolic variable key
    (is (= [#{:x :y}] (core/solve-symbolic-formula [#{:x :y}])))
    (is (= [#{:x :y}] (core/solve-symbolic-formula #{:x :y}))))

  (testing "#10: Integer models retain variables from tautologies and objectives"
    (is (= #{[-1 -2] [-1 2] [1 -2] [1 2]}
           (set (core/solutions [(at-most 2 {1 1, 2 1})]))))
    (is (= [-1 2 -3] (core/solve [[1 2]] {:minimize {3 100}})))
    (is (= #{[-1 2 -3] [1 -2 -3] [1 2 -3]}
           (set (core/solutions [[1 2]] {:minimize {3 100}}))))
    (is (= #{[-1 2 3] [1 -2 3] [1 2 3]}
           (set (core/solutions [[1 2]] {:maximize {3 100}}))))
    (is (= 6 (count (core/solutions [[1 2]] {:minimize {3 0}})))))

  (testing "#11: User symbols starting with 'temp' are preserved in models"
    (is (= ['temperature] (core/solve-symbolic-cnf [['temperature]])))
    (is (= ['temperature] (core/solve-symbolic-formula 'temperature)))
    (is (= ['temp1] (core/solve-symbolic-formula ['temp1])))
    (is (false? (core/temporary? 'temperature)))
    (is (false? (core/temporary? (! 'temp1))))
    (is (true? (core/temporary? (pb/->AuxVar 1))))
    (is (true? (core/temporary? (! (pb/->AuxVar 1))))))

  (testing "#12: Trivially true implication retains variables in guarded inequality"
    (is (= 4 (count (core/solutions-symbolic-formula (IMP false (at-least 1 [:x :y]))))))
    (is (= 4 (count (core/solutions-symbolic-formula (OR true (at-most 1 [:x :y])))))))

  (testing "#17: Monotonic wall-clock timeout stops lazy enumeration after pause"
    (let [ta (atom false)
          sols (core/solutions [(vec (range 1 10))] {:timeout 50 :timeout-atom ta})
          m1 (first sols)]
      (is (some? m1))
      (Thread/sleep 90)
      (is (empty? (doall (rest sols))))
      (is (true? @ta))))

  (testing "#18: Consistent option validation in core entry points"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :minimize and :maximize"
                          (core/solve [[1 2]] {:minimize [1] :maximize [2]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :opt-strategy"
                          (core/solve [[1 2]] {:minimize [1] :opt-strategy :bogus})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":timeout-atom"
                          (core/solve [[1 2]] {:timeout 100 :timeout-atom :not-an-atom}))))

  (testing "#33: Symbolic CNF rejects both positive and negated nil literals with clause index"
    (doseq [[idx clauses] [[0 [[(! nil)]]]
                           [0 [[(! nil) :x]]]
                           [1 [[:a] [(! nil) :x]]]
                           [1 [[:a] #{(! nil) :x}]]
                           [1 [[:a] #{nil :x}]]
                           [1 [[:a] [nil :x]]]]]
      (let [ex (try (core/solve-symbolic-cnf clauses) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex) (str "Expected exception for " clauses))
        (is (= idx (:index (ex-data ex))) (str "Expected index " idx " for " clauses))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"index 0"
                          (doall (core/solutions-symbolic-cnf [[(! nil) :x]]))))))

(deftest core-distinct-by-test
  (let [x [:cell 1 2]]
    (doseq [[enumerate model true-vars k score]
            [[core/solutions [[1 3] [-3 7] [9 -9]]
              core/true-integer-variables 1 3]
             [core/solutions-symbolic-cnf [[x :score] [(! :score) :a] [:b (! :b)]]
              core/true-symbolic-variables x :score]
             [core/solutions-symbolic-formula (AND (OR x :score) (IMP :score (XOR :a :b)))
              core/true-symbolic-variables x :score]]]
      (testing "Each group contributes exactly one complete solution with metadata"
        (let [all (set (enumerate model))]
          (is (= all (set (enumerate model {:distinct-by nil}))))
          (doseq [ks [[k] (list k k) #{score} [k score] []]]
            (let [group-key (fn [sol] (let [ts (true-vars sol)] (mapv #(contains? ts %) ks)))
                  groups (set (map group-key all))
                  sols (vec (enumerate model {:distinct-by ks}))]
              (is (= (count groups) (count sols)))
              (is (= groups (set (map group-key sols))))
              (is (every? all sols))
              (is (every? #(:solver (meta %)) sols))))))
      (testing "Group only the global optima, including the first optimum"
        (doseq [[sense opt expected] [[:maximize 3 [false true]] [:minimize 0 [true]]]]
          (let [opts {sense {score 3} :distinct-by [k]}
                sols (vec (enumerate model opts))]
            (is (= expected (sort (map #(contains? (true-vars %) k) sols))))
            (is (every? #(and (= 4 (count %)) (= opt (:objective (meta %)))
                              (:optimal? (meta %))) sols))
            (is (= 1 (count (enumerate model (assoc opts :distinct-by []))))))))
      (testing "Variables appearing only in an objective are valid keys"
        (let [sols (enumerate model {:maximize {42 0} :distinct-by [42]})]
          (is (= [false true] (sort (map #(contains? (true-vars %) 42) sols))))))
      (testing "Unknown variables and invalid option types fail before enumeration"
        (is (= :unknown (try (enumerate model {:distinct-by [:unknown]})
                             (catch clojure.lang.ExceptionInfo e (:key (ex-data e))))))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"distinct-by"
                              (enumerate model {:distinct-by :invalid}))))))

  (testing "Empty and contradictory inputs still validate keys"
    (doseq [[enumerate model k] [[core/solutions [[] [1]] 1]
                                 [core/solutions-symbolic-cnf [[] [:x]] :x]
                                 [core/solutions-symbolic-formula [false :x] :x]]]
      (is (= [[]] (vec (enumerate [] {:distinct-by []}))))
      (is (empty? (enumerate model {:distinct-by [k]})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown variable"
                            (enumerate model {:distinct-by [2]})))))

  (testing "Integer keys are positive IDs, not signed literals or unused gaps"
    (doseq [k [0 -1 2 4]]
      (is (= k (try (core/solutions [[-1 3]] {:distinct-by [k]})
                    (catch clojure.lang.ExceptionInfo e (:key (ex-data e)))))))
    (is (= 2 (count (core/solutions [[-1 3]] {:distinct-by [1]})))))

  (testing "Legacy :block-vars can introduce a free ID unless :distinct-by takes precedence"
    (let [opts {:block-vars [2]}
          legacy (core/solutions [[1 3]] opts)
          grouped (core/solutions [[1 3]] (assoc opts :distinct-by [1]))]
      (is (= [-2 2] (sort (map second legacy))))
      (is (= [-1 1] (sort (map first grouped))))
      (is (every? #(= 2 (count %)) grouped)))))
