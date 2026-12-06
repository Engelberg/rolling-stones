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
                          {:maximize [[3 1] [4 2] [5 3] [6 4]]})]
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
        (is (true? @ta))))))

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
                {:minimize [[10 :a] [3 :b] [7 :c]]})]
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
                {:minimize [[1 :a] [5 :b] [2 :c] [3 :d]]})]
      (is (= #{:a :c :d} (core/true-symbolic-variables sol)))
      (is (= 6 (:objective (meta sol)))))))

(deftest core-does-not-expose-pb-comparison-clones-test
  (testing "core keeps clojure.core comparison names clean (pb/<= etc. live in rolling-stones.pb)"
    (is (nil? (get (ns-publics 'rolling-stones.core) '<=)))
    (is (nil? (get (ns-publics 'rolling-stones.core) '>=)))
    (is (nil? (get (ns-publics 'rolling-stones.core) '=)))))
