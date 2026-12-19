(ns rolling-stones.fd-test
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [rolling-stones.core :as sat :refer [! AND OR NOT IMP IFF XOR IF-ELSE COND
                                                 at-most at-least exactly]]
            [rolling-stones.bv :as bv]
            [rolling-stones.fd :as fd]))

(defrecord CustomFDKey [name])

;; ---------------------------------------------------------------------------
;; Domains, Validation, Solution Map, Helpers
;; ---------------------------------------------------------------------------

(deftest domains-and-solution-shape-test
  (testing "Basic range, sparse domain, negative range, singleton, empty"
    (let [sol (fd/solve [(fd/in :x 1 5) (fd/in :y 1 5) (fd/= (fd/+ :x :y) 7) :flag])]
      (is (= 7 (+ (:x sol) (:y sol))))
      (is (true? (:flag sol)))
      (is (= #{:flag} (fd/true-bools sol)))
      (is (= {:x (:x sol) :y (:y sol)} (fd/int-values sol)))
      (is (map? (meta sol)))
      (is (contains? (meta sol) :sat-vars)))

    ;; Sparse domain
    (let [sols (set (fd/solutions [(fd/in :p #{2 3 5 7 11})
                                   (fd/> :p 3)
                                   (fd/< :p 10)]))]
      (is (= #{{:p 5} {:p 7}} sols)))

    ;; Negative domain
    (let [sols (set (fd/solutions [(fd/in :x -5 -1) (fd/in :y -5 5)
                                   (fd/= (fd/+ :x :y) 0)
                                   (fd/<= :y 3)]))]
      (is (= #{{:x -3 :y 3} {:x -2 :y 2} {:x -1 :y 1}} sols)))

    ;; Intersection of multiple fd/in on same var
    (let [sols (set (fd/solutions [(fd/in :x 1 10)
                                   (fd/in :x 5 15)
                                   (fd/in :x #{3 5 7 9 12})]))]
      (is (= #{{:x 5} {:x 7} {:x 9}} sols)))

    ;; Disjoint domain intersection -> UNSAT
    (is (nil? (fd/solve [(fd/in :x 1 3) (fd/in :x 5 8)])))
    (is (empty? (fd/solutions [(fd/in :x 1 3) (fd/in :x 5 8)])))

    ;; Empty domain -> UNSAT
    (is (nil? (fd/solve [(fd/in :x 5 2)])))
    (is (nil? (fd/solve [(fd/in :x #{})])))

    ;; Singleton domain (0 SAT vars) -> exactly 1 solution
    (is (= [{:x 42}] (vec (fd/solutions [(fd/in :x 42 42)]))))

    ;; Unconstrained 2-value direct var -> 2 solutions
    (is (= #{{:b 0} {:b 1}} (set (fd/solutions [(fd/in :b 0 1)]))))

    ;; Empty constraint collection -> 1 empty map
    (is (= {} (fd/solve [])))
    (is (= [{}] (vec (fd/solutions []))))))

(deftest compile-time-validation-test
  (testing "Rejects key used as both FD var and Boolean var (§8.1)"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"both an FD integer variable and a Boolean variable"
                          (fd/solve [(fd/in :x 1 5) :x])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"both an FD integer variable and a Boolean variable"
                          (fd/solve [(fd/in :x 1 5) (IMP :x (fd/= :x 2))]))))

  (testing "Rejects undeclared FD variable in arithmetic"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Undeclared FD variable"
                          (fd/solve [(fd/in :x 1 5) (fd/= (fd/+ :x :undeclared) 7)])))))

;; ---------------------------------------------------------------------------
;; Arithmetic, Mixed Direct/Binary Encodings, Reified Relations
;; ---------------------------------------------------------------------------

(deftest arithmetic-and-binary-encoding-test
  (testing "Large domains automatically use binary encoding and solve fast"
    (let [sol (fd/solve [(fd/in :x 0 10000)
                         (fd/in :y -5000 5000)
                         (fd/= (fd/+ (fd/* 3 :x) (fd/* 2 :y)) 12345)
                         (fd/= (fd/- :x :y) 1115)])]
      ;; 3x + 2y = 12345, x - y = 1115 => 5x = 14575 => x = 2915, y = 1800
      (is (= {:x 2915 :y 1800} sol))))

  (testing "Mixed direct + binary variables in one linear equation"
    (let [sol (fd/solve [(fd/in :small 1 10)          ; direct
                         (fd/in :big 0 1000)          ; binary
                         (fd/in :forced 1 10 {:encoding :binary})
                         (fd/= (fd/+ :small :big :forced) 515)
                         (fd/= :small 7)
                         (fd/= :forced 8)])]
      (is (= {:small 7 :big 500 :forced 8} sol))))

  (testing "Sparse domain explicitly forced to binary encoding forbids holes"
    (let [sols (set (fd/solutions [(fd/in :x #{2 5 9} {:encoding :binary})]))]
      (is (= #{{:x 2} {:x 5} {:x 9}} sols))))

  (testing "Multi-arity chains, unary minus, scalar-product"
    (let [sols (set (fd/solutions [(fd/in-all [:a :b :c] 1 4)
                                   (fd/< :a :b :c)]))]
      (is (= 4 (count sols)))
      (is (every? (fn [{:keys [a b c]}] (< a b c)) sols)))

    (let [sol (fd/solve [(fd/in :x -10 10)
                         (fd/in :y -10 10)
                         (fd/= (fd/- :x) 4)
                         (fd/= (fd/scalar-product [2 -3] [:x :y]) 1)])]
      ;; x = -4, 2*(-4) - 3*y = 1 => -3y = 9 => y = -3
      (is (= {:x -4 :y -3} sol)))

    ;; 1-arg paired [[coeff expr] ...] form (matching pb/<=)
    (let [sol (fd/solve [(fd/in :x -10 10)
                         (fd/in :y -10 10)
                         (fd/= (fd/- :x) 4)
                         (fd/= (fd/scalar-product [[2 :x] [-3 :y]]) 1)])]
      (is (= {:x -4 :y -3} sol)))))

(deftest boolean-clause-preprocessing-test
  (testing "Only known Boolean keys and their single negations take the shortcut"
    (let [k (->CustomFDKey :flag)]
      (with-bindings {#'fd/*known-bool-vars* #{:a 'b k [:edge 0]}}
        (is (#'fd/simple-boolean-clause? (OR :a (! 'b) (! k) [:edge 0])))
        (is (not (#'fd/simple-boolean-clause? (OR :a (! :unknown)))))
        (is (not (#'fd/simple-boolean-clause? (OR k (AND :a 'b))))))))
  (doseq [[a b] [[[:edge 0] [:edge 1]] [:a 'b] [(->CustomFDKey :a) "b"]]
          :let [same [(OR a (! b)) (OR (! a) b)]]]
    (testing "Boolean keys and their negations are still subject to domain checks"
      (is (= #{{a true b true} {a false b false}} (set (fd/solutions same))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"both an FD integer variable and a Boolean"
                            (fd/solve [(fd/in b 0 1) (OR a (! b))]))))
    (testing "A mixed disjunction keeps a partial operation guarded"
      (let [model (into same [(fd/in :x 0 1) (OR a (fd/= (fd/quot 2 :x) 2))])]
        (is (= #{{a true b true :x 0} {a true b true :x 1} {a false b false :x 1}}
               (set (fd/solutions model))))))
    (testing "Auxiliaries from tables, elements and the objective survive both passes"
      (let [model (into same [a (fd/in :x 0 2) (fd/in :y 0 3)
                              (fd/table-in [(fd/+ :x 1)] [[1] [2]])
                              (fd/element (fd/+ :x 1) [1 3] (fd/+ :y 1) {:base 1})])]
        (is (= #{{a true b true :x 0 :y 0} {a true b true :x 1 :y 2}}
               (set (fd/solutions model))))
        (is (= {a true b true :x 1 :y 2} (fd/solve model {:maximize (fd/* :x :y)})))))))

(deftest reified-relations-and-hybrid-logic-test
  (testing "Hybrid Boolean + cardinality + FD arithmetic example (§3.3)"
    (let [constraints [(fd/in :x 0 10)
                       (fd/in :y 0 10)
                       (IMP :use-fast-mode (fd/<= :x 3))
                       (OR (fd/< (fd/+ :x 2) :y)
                           (fd/< (fd/+ :y 2) :x))
                       (at-least 2 [(fd/= :x 0) (fd/= :y 0) :fallback])
                       (fd/<= (fd/sum [(fd/bool->int :a) (fd/bool->int :b) :x]) 12)]
          sol (fd/solve constraints)]
      (is (some? sol))
      (is (or (not (:use-fast-mode sol)) (<= (:x sol) 3)))
      (is (or (< (+ (:x sol) 2) (:y sol)) (< (+ (:y sol) 2) (:x sol))))
      (is (>= (+ (if (= (:x sol) 0) 1 0)
                 (if (= (:y sol) 0) 1 0)
                 (if (:fallback sol) 1 0))
              2))
      (is (<= (+ (if (:a sol) 1 0) (if (:b sol) 1 0) (:x sol)) 12))))

  (testing "Exhaustive verification of reified relations inside IFF/OR/IMP/NOT"
    ;; Enumerate (x in 1..4, y in 1..4, flag in bool) with (IFF :flag (fd/< (fd/+ :x 1) :y))
    (let [sols (fd/solutions [(fd/in :x 1 4)
                              (fd/in :y 1 4)
                              (IFF :flag (fd/< (fd/+ :x 1) :y))])
          expected (into #{}
                         (for [x (range 1 5) y (range 1 5)]
                           {:x x :y y :flag (< (+ x 1) y)}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))

    ;; Reified fd/member inside IFF
    (let [sols (fd/solutions [(fd/in :x 1 6)
                              (IFF :even (fd/member :x #{2 4 6}))])
          expected (into #{} (for [x (range 1 7)] {:x x :even (even? x)}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))

    ;; bool->int over complex FD relations
    (let [sols (fd/solutions [(fd/in-all [:x :y :z] 1 3)
                              (fd/in :eq2 0 3)
                              (fd/= :eq2 (fd/sum [(fd/bool->int (fd/= :x 2))
                                                  (fd/bool->int (fd/= :y 2))
                                                  (fd/bool->int (fd/= :z 2))]))])
          expected (into #{}
                         (for [x [1 2 3] y [1 2 3] z [1 2 3]]
                           {:x x :y y :z z
                            :eq2 (count (filter #(= % 2) [x y z]))}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))))

;; ---------------------------------------------------------------------------
;; Phase 1 Global Constraints
;; ---------------------------------------------------------------------------

(deftest all-different-test
  (testing "all-different exact count (permutations of 4 = 24)"
    (let [sols (fd/solutions [(fd/in-all [:a :b :c :d] 1 4)
                              (fd/all-different [:a :b :c :d])])]
      (is (= 24 (count sols)))
      (is (= 24 (count (set sols))))
      (is (every? #(= 4 (count (set (vals %)))) sols))))

  (testing "all-different pigeonhole UNSAT and duplicate var UNSAT"
    (is (nil? (fd/solve [(fd/in-all [:a :b :c :d] 1 3)
                         (fd/all-different [:a :b :c :d])])))
    (is (nil? (fd/solve [(fd/in :a 1 5) (fd/all-different [:a :a])]))))

  (testing "all-different with binary large domains"
    (let [sol (fd/solve [(fd/in-all [:a :b :c] 0 500)
                         (fd/all-different [:a :b :c])
                         (fd/= (fd/+ :a :b :c) 600)
                         (fd/>= :a 199)
                         (fd/<= :a 201)
                         (fd/>= :b 199)
                         (fd/<= :b 201)])]
      (is (some? sol))
      (is (= 3 (count (set (vals sol)))))
      (is (= 600 (apply + (vals sol))))))

  (testing "all-different-except-0 exact enumeration"
    (let [sols (fd/solutions [(fd/in-all [:a :b :c] 0 2)
                              (fd/all-different-except-0 [:a :b :c])])
          expected (into #{}
                         (for [a [0 1 2] b [0 1 2] c [0 1 2]
                               :let [nz (remove zero? [a b c])]
                               :when (= (count nz) (count (set nz)))]
                           {:a a :b b :c c}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))))

(deftest count-and-gcc-test
  (testing "fd/count with constant val, FD var val, and reification"
    (let [sols (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                              (fd/in :n 0 3)
                              (fd/count [:a :b :c] 2 :n)])
          expected (into #{}
                         (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                           {:a a :b b :c c :n (count (filter #(= % 2) [a b c]))}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))

    ;; FD variable as target value
    (let [sols (fd/solutions [(fd/in-all [:a :b :c] 1 2)
                              (fd/in :v 1 2)
                              (fd/count [:a :b :c] :v 2)])
          expected (into #{}
                         (for [a [1 2] b [1 2] c [1 2] v [1 2]
                               :when (= 2 (count (filter #(= % v) [a b c])))]
                           {:a a :b b :c c :v v}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "fd/cardinality open and closed"
    ;; 4 vars in 1..4, value 1 appears twice, value 2 appears once
    (let [open-sols (fd/solutions [(fd/in-all [:a :b :c :d] 1 4)
                                   (fd/cardinality [:a :b :c :d] {1 2, 2 1})])
          closed-sols (fd/solutions [(fd/in-all [:a :b :c :d] 1 4)
                                     (fd/cardinality [:a :b :c :d] {1 2, 2 2} {:closed true})])]
      ;; Open: choose 2 positions for 1 (6), 1 of remaining 2 for 2 (2), last pos can be 3 or 4 (2) -> 24
      (is (= 24 (count open-sols)))
      ;; Closed: choose 2 positions for 1, other 2 must be 2 -> C(4,2) = 6
      (is (= 6 (count closed-sols)))
      (is (every? #(every? #{1 2} (vals %)) closed-sols)))))

(deftest element-constraint-test
  (testing "element over constant array (0-based and 1-based)"
    (let [arr [10 20 10 30]
          sols (fd/solutions [(fd/in :i 0 5)
                              (fd/in :v 0 40)
                              (fd/element :i arr :v)])
          expected #{{:i 0 :v 10} {:i 1 :v 20} {:i 2 :v 10} {:i 3 :v 30}}]
      (is (= 4 (count sols)))
      (is (= expected (set sols))))

    ;; 1-based indexing
    (let [arr [10 20 30]
          sols (fd/solutions [(fd/in :i 0 5)
                              (fd/in :v 0 40)
                              (fd/element :i arr :v {:base 1})])
          expected #{{:i 1 :v 10} {:i 2 :v 20} {:i 3 :v 30}}]
      (is (= 3 (count sols)))
      (is (= expected (set sols)))))

  (testing "element over FD-variable array"
    (let [sols (fd/solutions [(fd/in-all [:x0 :x1] 1 2)
                              (fd/in :idx 0 1)
                              (fd/in :v 1 2)
                              (fd/element :idx [:x0 :x1] :v)])
          expected (into #{}
                         (for [x0 [1 2] x1 [1 2] idx [0 1]
                               :let [v (if (zero? idx) x0 x1)]]
                           {:x0 x0 :x1 x1 :idx idx :v v}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))))

(deftest table-constraints-test
  (testing "table-in exact enumeration"
    (let [tuples [[1 2 3] [1 3 2] [2 1 3] [3 3 3]]
          sols (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                              (fd/table-in [:a :b :c] tuples)
                              (fd/!= :b 3)])
          expected #{{:a 1 :b 2 :c 3} {:a 2 :b 1 :c 3}}]
      (is (= 2 (count sols)))
      (is (= expected (set sols)))))

  (testing "Repeated columns intersect their domains after filtering constants"
    (let [model (fn [tuples]
                  [(fd/in :x 1 3) (fd/in :free 0 1)
                   (fd/table-in [:x 0 :x] tuples)])]
      (is (nil? (fd/solve (model [[1 0 2] [3 1 3]]))))
      (is (= #{{:x 2 :free 0} {:x 2 :free 1}}
             (set (fd/solutions (model [[1 0 2] [2 0 2] [3 1 3]])))))))

  (testing "table-notin and negated table-in"
    (let [forbidden [[1 1] [2 2] [1 2]]
          sols (fd/solutions [(fd/in-all [:a :b] 1 2)
                              (fd/table-notin [:a :b] forbidden)])]
      (is (= [{:a 2 :b 1}] (vec sols))))

    ;; Negated table-in acts as table-notin
    (let [sols (fd/solutions [(fd/in-all [:a :b] 1 2)
                              (NOT (fd/table-in [:a :b] [[1 1] [2 2] [1 2]]))])]
      (is (= [{:a 2 :b 1}] (vec sols))))))

;; ---------------------------------------------------------------------------
;; Optimization & Classic Puzzles (§4 Examples)
;; ---------------------------------------------------------------------------

(deftest optimization-test
  (testing "Minimize and maximize linear FD expressions"
    (let [sol-max (fd/solve [(fd/in :x 0 10)
                             (fd/in :y 0 10)
                             (fd/<= (fd/+ :x :y) 10)
                             (fd/<= (fd/+ (fd/* 2 :x) :y) 14)]
                            {:maximize (fd/+ (fd/* 3 :x) (fd/* 2 :y))})]
      ;; Vertices of x+y<=10, 2x+y<=14, x,y>=0:
      ;; (0,10)->20, (4,6)->24, (7,0)->21 => optimal (4,6) with obj=24
      (is (= {:x 4 :y 6} sol-max))
      (is (= 24 (:objective (meta sol-max))))
      (is (true? (:optimal? (meta sol-max)))))

    ;; Hybrid button-press optimization (§4 Example 3 style)
    (let [n 4
          counter-specs [[10 [0 1]]
                         [7  [1 2]]
                         [9  [2 3]]
                         [6  [0 3]]]
          sol (fd/solve
                (concat
                  [(fd/in-all (for [i (range n)] [:press i]) 0 20)
                   (fd/in :total 0 80)
                   (fd/= :total (fd/sum (for [i (range n)] [:press i])))]
                  (for [[target idxs] counter-specs]
                    (fd/= (fd/sum (map #(vector :press %) idxs)) target))
                  [(IMP (fd/> [:press 0] 0) (fd/<= [:press 3] 4))])
                {:minimize :total})]
      ;; Wait: p0+p1=10, p1+p2=7, p2+p3=9, p0+p3=6
      ;; Notice (p0+p1)+(p2+p3) = 19, so total is always 16? Wait: 10+9=19, 7+6=13!
      ;; Oh! Check: (p0+p1)+(p2+p3) = p0+p1+p2+p3 = 19, while (p1+p2)+(p0+p3) = 13 -> UNSAT!
      ;; Let's verify UNSAT returns nil, then test a feasible one!
      (is (nil? sol)))

    ;; Feasible button-press optimization
    (let [n 4
          counter-specs [[10 [0 1 2]]
                         [8  [1 2 3]]
                         [5  [0 3]]]
          sol (fd/solve
                (concat
                  [(fd/in-all (for [i (range n)] [:press i]) 0 20)
                   (fd/in :total 0 80)
                   (fd/= :total (fd/sum (for [i (range n)] [:press i])))]
                  (for [[target idxs] counter-specs]
                    (fd/= (fd/sum (map #(vector :press %) idxs)) target))
                  [(at-most 3 (for [i (range n)] (fd/> [:press i] 0)))])
                {:minimize :total})]
      ;; p0+p1+p2=10, p1+p2+p3=8, p0+p3=5 => p0-p3=2 => p0=3.5? No!
      ;; Wait: (p0+p1+p2)-(p1+p2+p3) = p0-p3 = 2 and p0+p3 = 5 => 2*p0=7 (odd, UNSAT)!
      ;; Use 6 instead of 5: p0+p3=6, p0-p3=2 => p0=4, p3=2, p1+p2=6 => total = 4+6+2 = 12!
      (is (nil? sol)))

    (let [n 4
          counter-specs [[10 [0 1 2]]
                         [8  [1 2 3]]
                         [6  [0 3]]]
          sol (fd/solve
                (concat
                  [(fd/in-all (for [i (range n)] [:press i]) 0 20)
                   (fd/in :total 0 80)
                   (fd/= :total (fd/sum (for [i (range n)] [:press i])))]
                  (for [[target idxs] counter-specs]
                    (fd/= (fd/sum (map #(vector :press %) idxs)) target))
                  [(at-most 3 (for [i (range n)] (fd/> [:press i] 0)))])
                {:minimize :total})]
      (is (some? sol))
      (is (= 12 (:total sol)))
      (is (= 12 (:objective (meta sol))))
      (is (= 4 (get sol [:press 0])))
      (is (= 2 (get sol [:press 3])))
      (is (= 6 (+ (get sol [:press 1]) (get sol [:press 2]))))
      ;; At most 3 nonzero buttons -> one of p1, p2 must be 0
      (is (<= (count (filter #(pos? (get sol [:press %])) (range n))) 3)))))

(deftest send-more-money-test
  (testing "SEND + MORE = MONEY has unique solution"
    (let [letters [:s :e :n :d :m :o :r :y]
          num (fn [digits]
                (fd/scalar-product
                  (reverse (take (count digits) (iterate #(* 10 %) 1)))
                  digits))
          sols (vec (fd/solutions
                      [(fd/in-all letters 0 9)
                       (fd/!= :s 0)
                       (fd/!= :m 0)
                       (fd/all-different letters)
                       (fd/= (fd/+ (num [:s :e :n :d])
                                   (num [:m :o :r :e]))
                             (num [:m :o :n :e :y]))]))]
      (is (= 1 (count sols)))
      (is (= {:s 9 :e 5 :n 6 :d 7 :m 1 :o 0 :r 8 :y 2} (first sols))))))

(deftest sudoku-9x9-test
  (testing "9x9 Sudoku solves accurately"
    (let [grid [[5 3 0 0 7 0 0 0 0]
                [6 0 0 1 9 5 0 0 0]
                [0 9 8 0 0 0 0 6 0]
                [8 0 0 0 6 0 0 0 3]
                [4 0 0 8 0 3 0 0 1]
                [7 0 0 0 2 0 0 0 6]
                [0 6 0 0 0 0 2 8 0]
                [0 0 0 4 1 9 0 0 5]
                [0 0 0 0 8 0 0 7 9]]
          cell (fn [r c] [:c r c])
          sol (fd/solve
                (concat
                  [(fd/in-all (for [r (range 9) c (range 9)] (cell r c)) 1 9)]
                  (for [r (range 9) c (range 9)
                        :let [v (get-in grid [r c])]
                        :when (pos? v)]
                    (fd/= (cell r c) v))
                  (for [r (range 9)] (fd/all-different (for [c (range 9)] (cell r c))))
                  (for [c (range 9)] (fd/all-different (for [r (range 9)] (cell r c))))
                  (for [br (range 0 9 3) bc (range 0 9 3)]
                    (fd/all-different (for [dr (range 3) dc (range 3)]
                                        (cell (+ br dr) (+ bc dc)))))))]
      (is (some? sol))
      ;; Verify givens
      (doseq [r (range 9) c (range 9)
              :let [v (get-in grid [r c])]
              :when (pos? v)]
        (is (= v (get sol (cell r c)))))
      ;; Verify rows, cols, boxes
      (doseq [r (range 9)]
        (is (= (set (range 1 10)) (set (for [c (range 9)] (get sol (cell r c)))))))
      (doseq [c (range 9)]
        (is (= (set (range 1 10)) (set (for [r (range 9)] (get sol (cell r c)))))))
      (doseq [br (range 0 9 3) bc (range 0 9 3)]
        (is (= (set (range 1 10))
               (set (for [dr (range 3) dc (range 3)] (get sol (cell (+ br dr) (+ bc dc)))))))))))

(deftest eight-queens-all-solutions-test
  (testing "8-Queens via affine all-different finds all 92 distinct solutions"
    (let [n 8
          qs (mapv #(vector :q %) (range n))
          sols (vec (fd/solutions
                      [(fd/in-all qs 0 (dec n))
                       (fd/all-different qs)
                       (fd/all-different (map-indexed (fn [i q] (fd/+ q i)) qs))
                       (fd/all-different (map-indexed (fn [i q] (fd/- q i)) qs))]))]
      (is (= 92 (count sols)))
      (is (= 92 (count (set sols)))))))

(deftest magic-square-3x3-test
  (testing "3x3 Magic Square finds all 8 distinct solutions"
    (let [cells (for [r (range 3) c (range 3)] [:m r c])
          sols (vec (fd/solutions
                      (concat
                        [(fd/in-all cells 1 9)
                         (fd/all-different cells)]
                        (for [r (range 3)]
                          (fd/= (fd/sum (for [c (range 3)] [:m r c])) 15))
                        (for [c (range 3)]
                          (fd/= (fd/sum (for [r (range 3)] [:m r c])) 15))
                        [(fd/= (fd/sum (for [i (range 3)] [:m i i])) 15)
                         (fd/= (fd/sum (for [i (range 3)] [:m i (- 2 i)])) 15)])))]
      (is (= 8 (count sols)))
      (is (= 8 (count (set sols)))))))

(deftest guarded-fd-and-advanced-edge-cases-test
  (testing "Zero-Tseitin guarded FD inequality inside IMP"
    ;; :x in 1..4 (order: 3 vars), :y in 1..4 (order: 3 vars), :p bool (1 var) => 7 vars total, 0 aux vars!
    (let [constraints [(fd/in :x 1 4)
                       (fd/in :y 1 4)
                       (IMP :p (fd/<= (fd/+ :x :y) 5))]
          sol (fd/solve constraints)
          sols (vec (fd/solutions constraints))
          expected (into #{}
                         (for [x (range 1 5) y (range 1 5) p [false true]
                               :when (or (not p) (<= (+ x y) 5))]
                           {:x x :y y :p p}))]
      (is (= 7 (:sat-vars (meta sol))))
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "Reified fd/count inside IFF"
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                   (IFF :two-ones (fd/count [:a :b :c] 1 2))]))
          expected (into #{}
                         (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                           {:a a :b b :c c
                            :two-ones (= 2 (count (filter #(= % 1) [a b c])))}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "element with compound expressions in idx, coll, and val"
    (let [sols (vec (fd/solutions [(fd/in :i 0 1)
                                   (fd/in :a 1 2)
                                   (fd/in :b 1 2)
                                   (fd/in :v 0 5)
                                   (fd/element (fd/+ :i 1) [99 :a (fd/+ :b 1)] (fd/+ :v 1))]))
          expected (into #{}
                         (for [i [0 1] a [1 2] b [1 2] v (range 6)
                               :let [arr [99 a (+ b 1)]]
                               :when (= (nth arr (+ i 1)) (+ v 1))]
                           {:i i :a a :b b :v v}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "table-in with compound column expressions and binary-encoded vars"
    (let [sols (vec (fd/solutions [(fd/in :x 1 4)
                                   (fd/in :y 1 4)
                                   (fd/in :z 1 3)
                                   (fd/table-in [(fd/+ :x :y) :z] [[3 1] [7 2]])]))
          expected (into #{}
                         (for [x (range 1 5) y (range 1 5) z [1 2 3]
                               :when (contains? #{[3 1] [7 2]} [(+ x y) z])]
                           {:x x :y y :z z}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))

    ;; table-in & table-notin with binary-encoded variables
    (let [sols (vec (fd/solutions [(fd/in :x 0 200 {:encoding :binary})
                                   (fd/in :y 0 200 {:encoding :binary})
                                   (fd/table-in [:x :y] [[10 150] [100 50] [180 180]])
                                   (fd/table-notin [:x :y] [[100 50]])]))]
      (is (= #{{:x 10 :y 150} {:x 180 :y 180}} (set sols)))))

  (testing "Negative-domain binary optimization returns negative objective"
    (let [sol (fd/solve [(fd/in :x -1000 1000)
                         (fd/in :y -1000 1000)
                         (fd/>= (fd/+ :x :y) -500)
                         (fd/>= :x -300)
                         (fd/>= :y -300)]
                        {:minimize (fd/+ (fd/* 2 :x) :y)})]
      ;; To minimize 2x + y subject to x >= -300, y >= -300, x + y >= -500:
      ;; x = -300, y = -200 => 2(-300) + (-200) = -800
      (is (= {:x -300 :y -200} sol))
      (is (= -800 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol))))))

  (testing "Hard 9x9 Sudoku (Arto Inkala) solves cleanly"
    (let [grid [[8 0 0 0 0 0 0 0 0]
                [0 0 3 6 0 0 0 0 0]
                [0 7 0 0 9 0 2 0 0]
                [0 5 0 0 0 7 0 0 0]
                [0 0 0 0 4 5 7 0 0]
                [0 0 0 1 0 0 0 3 0]
                [0 0 1 0 0 0 0 6 8]
                [0 0 8 5 0 0 0 1 0]
                [0 9 0 0 0 0 4 0 0]]
          cell (fn [r c] [:c r c])
          sol (fd/solve
                (concat
                  [(fd/in-all (for [r (range 9) c (range 9)] (cell r c)) 1 9)]
                  (for [r (range 9) c (range 9)
                        :let [v (get-in grid [r c])]
                        :when (pos? v)]
                    (fd/= (cell r c) v))
                  (for [r (range 9)] (fd/all-different (for [c (range 9)] (cell r c))))
                  (for [c (range 9)] (fd/all-different (for [r (range 9)] (cell r c))))
                  (for [br (range 0 9 3) bc (range 0 9 3)]
                    (fd/all-different (for [dr (range 3) dc (range 3)]
                                        (cell (+ br dr) (+ bc dc)))))))]
      (is (some? sol))
      (doseq [r (range 9)]
        (is (= (set (range 1 10)) (set (for [c (range 9)] (get sol (cell r c)))))))
      (doseq [c (range 9)]
        (is (= (set (range 1 10)) (set (for [r (range 9)] (get sol (cell r c))))))))))

;; ---------------------------------------------------------------------------
;; Phase 2: Order Encoding, min/max/abs, Ordering/Lex, Scheduling & Diffn
;; ---------------------------------------------------------------------------

(deftest order-encoding-and-channeling-test
  (testing "Explicit :order encoding on contiguous and sparse domains"
    ;; Sparse order-encoded variable
    (let [sols (vec (fd/solutions [(fd/in :x #{2 5 9 14} {:encoding :order})
                                   (fd/in :y #{3 6 10 15} {:encoding :order})
                                   (fd/< :x :y)
                                   (fd/<= (fd/+ :x :y) 20)]))
          expected (into #{}
                         (for [x [2 5 9 14] y [3 6 10 15]
                               :when (and (< x y) (<= (+ x y) 20))]
                           {:x x :y y}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "Pure order-encoded inequality model auto-dispatches to :sat with 0 PB constraints"
    (let [sol (fd/solve [(fd/in-all [:a :b :c :d] 1 20)
                         (fd/< :a :b :c :d)
                         (fd/<= (fd/+ :a 5) :c)])]
      (is (some? sol))
      (is (< (:a sol) (:b sol) (:c sol) (:d sol)))
      (is (<= (+ (:a sol) 5) (:c sol)))
      (is (= :sat (:solver (meta sol))))
      (is (= 0 (:pb-constraints (meta sol))))))

  (testing "Automatic direct <-> order channeling when a variable uses both"
    ;; all-different (direct) + < (order) + sparse domain
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] #{1 3 5 7})
                                   (fd/all-different [:a :b :c])
                                   (fd/< :a :b)
                                   (fd/<= (fd/+ :a 2) :c)]))
          expected (into #{}
                         (for [a [1 3 5 7] b [1 3 5 7] c [1 3 5 7]
                               :when (and (= 3 (count (set [a b c])))
                                          (< a b)
                                          (<= (+ a 2) c))]
                           {:a a :b b :c c}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "Direct <-> order channeling on 2-value domains"
    (let [sols (vec (fd/solutions [(fd/in :a 0 1)
                                   (fd/in :b 0 1)
                                   (fd/all-different [:a :b])
                                   (fd/< :a :b)]))]
      (is (= [{:a 0 :b 1}] sols)))))

(deftest min-max-abs-test
  (testing "min-of and max-of exhaustive verification & :sat dispatch"
    (let [sols-min (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                       (fd/in :m 1 3)
                                       (fd/= :m (fd/min-of [:a :b :c]))]))
          exp-min (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                              {:a a :b b :c c :m (min a b c)}))]
      (is (= (count exp-min) (count sols-min)))
      (is (= exp-min (set sols-min)))
      (is (= :sat (:solver (meta (first sols-min))))))

    (let [sols-max (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                       (fd/in :M 1 3)
                                       (fd/= :M (fd/max-of :a :b :c))]))
          exp-max (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                              {:a a :b b :c c :M (max a b c)}))]
      (is (= (count exp-max) (count sols-max)))
      (is (= exp-max (set sols-max)))
      (is (= :sat (:solver (meta (first sols-max)))))))

  (testing "abs exhaustive verification, Manhattan ball, reification, and optimization"
    (let [sols (vec (fd/solutions [(fd/in :x -3 3)
                                   (fd/in :d 0 3)
                                   (fd/= :d (fd/abs :x))]))
          expected (into #{} (for [x (range -3 4)] {:x x :d (Math/abs (int x))}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Manhattan ball |x - 3| + |y - 2| <= 2 has 13 lattice points
    (let [sols (vec (fd/solutions [(fd/in :x 0 6)
                                   (fd/in :y 0 6)
                                   (fd/<= (fd/+ (fd/abs (fd/- :x 3))
                                                (fd/abs (fd/- :y 2)))
                                          2)]))
          expected (into #{} (for [x (range 7) y (range 7)
                                   :when (<= (+ (Math/abs (- x 3)) (Math/abs (- y 2))) 2)]
                               {:x x :y y}))]
      (is (= 13 (count sols)))
      (is (= expected (set sols))))

    ;; Reified abs inside IMP
    (let [sols (vec (fd/solutions [(fd/in :x 1 3)
                                   (fd/in :y 1 3)
                                   (IMP :close (fd/<= (fd/abs (fd/- :x :y)) 1))]))
          expected (into #{} (for [x [1 2 3] y [1 2 3] close [false true]
                                   :when (or (not close) (<= (Math/abs (- x y)) 1))]
                               {:x x :y y :close close}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols))))

    ;; Direct optimization of an abs / max-of objective expression
    (let [sol (fd/solve [(fd/in :x -10 10)
                         (fd/in :y -10 10)
                         (fd/= (fd/+ :x :y) 7)]
                        {:minimize (fd/max-of (fd/abs :x) (fd/abs :y))})]
      ;; x + y = 7 => min max(|x|, |y|) is 4 (at (3,4) or (4,3))
      (is (= 4 (:objective (meta sol))))
      (is (= 4 (max (Math/abs (int (:x sol))) (Math/abs (int (:y sol))))))))

  (testing "Binary-encoded large-domain min-of, max-of, and abs"
    (let [sol (fd/solve [(fd/in :x -500 500)
                         (fd/in :y -500 500)
                         (fd/= :x -320)
                         (fd/= (fd/abs :x) (fd/max-of [:x :y]))])]
      ;; |x| = 320, max(-320, y) = 320 => y = 320
      (is (= {:x -320 :y 320} sol)))))

(deftest ordering-and-lex-test
  (testing "increasing, increasing-strict, decreasing, decreasing-strict"
    ;; 3 vars in 1..4:
    ;; non-decreasing: C(4+3-1, 3) = C(6,3) = 20
    ;; strictly increasing: C(4, 3) = 4
    (is (= 20 (count (fd/solutions [(fd/in-all [:a :b :c] 1 4) (fd/increasing [:a :b :c])]))))
    (is (= 4  (count (fd/solutions [(fd/in-all [:a :b :c] 1 4) (fd/increasing-strict [:a :b :c])]))))
    (is (= 20 (count (fd/solutions [(fd/in-all [:a :b :c] 1 4) (fd/decreasing [:a :b :c])]))))
    (is (= 4  (count (fd/solutions [(fd/in-all [:a :b :c] 1 4) (fd/decreasing-strict [:a :b :c])]))))
    (is (= :sat (:solver (meta (fd/solve [(fd/in-all [:a :b :c] 1 4) (fd/increasing [:a :b :c])]))))))

  (testing "lex<=, lex<, and their negations verified exhaustively"
    (let [xs [:x0 :x1 :x2]
          ys [:y0 :y1 :y2]
          all-pairs (for [x0 [1 2] x1 [1 2] x2 [1 2]
                          y0 [1 2] y1 [1 2] y2 [1 2]]
                      [[x0 x1 x2] [y0 y1 y2]])
          to-map (fn [[x0 x1 x2] [y0 y1 y2]]
                   {:x0 x0 :x1 x1 :x2 x2 :y0 y0 :y1 y1 :y2 y2})
          sols-le (vec (fd/solutions [(fd/in-all (concat xs ys) 1 2)
                                      (fd/lex<= xs ys)]))
          exp-le (into #{} (for [[xv yv] all-pairs :when (<= (compare xv yv) 0)]
                             (to-map xv yv)))
          sols-lt (vec (fd/solutions [(fd/in-all (concat xs ys) 1 2)
                                      (fd/lex< xs ys)]))
          exp-lt (into #{} (for [[xv yv] all-pairs :when (< (compare xv yv) 0)]
                             (to-map xv yv)))
          sols-not-le (vec (fd/solutions [(fd/in-all (concat xs ys) 1 2)
                                          (NOT (fd/lex<= xs ys))]))
          exp-not-le (into #{} (for [[xv yv] all-pairs :when (> (compare xv yv) 0)]
                                 (to-map xv yv)))]
      (is (= (count exp-le) (count sols-le)))
      (is (= exp-le (set sols-le)))
      (is (= :sat (:solver (meta (first sols-le)))))
      (is (= (count exp-lt) (count sols-lt)))
      (is (= exp-lt (set sols-lt)))
      (is (= (count exp-not-le) (count sols-not-le)))
      (is (= exp-not-le (set sols-not-le))))))

(deftest disjunctive-test
  (testing "disjunctive exhaustive verification & :sat dispatch"
    (let [durs [2 3 2]
          sols (vec (fd/solutions [(fd/in :s0 0 5)
                                   (fd/in :s1 0 4)
                                   (fd/in :s2 0 5)
                                   (fd/disjunctive [:s0 :s1 :s2] durs)]))
          non-overlap? (fn [sa da sb db] (or (<= (+ sa da) sb) (<= (+ sb db) sa)))
          expected (into #{}
                         (for [s0 (range 6) s1 (range 5) s2 (range 6)
                               :when (and (non-overlap? s0 2 s1 3)
                                          (non-overlap? s0 2 s2 2)
                                          (non-overlap? s1 3 s2 2))]
                           {:s0 s0 :s1 s1 :s2 s2}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "disjunctive with zero-duration & variable-duration tasks and makespan minimization"
    (let [starts [:s0 :s1 :s2 :s3]
          durs [3 4 0 2]
          sol (fd/solve [(fd/in-all starts 0 15)
                         (fd/in :makespan 0 20)
                         (fd/disjunctive starts durs)
                         (fd/<= (fd/max-of (map fd/+ starts durs)) :makespan)]
                        {:minimize :makespan})]
      ;; Sum of positive durations = 3 + 4 + 2 = 9
      (is (= 9 (:makespan sol)))
      (is (= 9 (:objective (meta sol)))))

    ;; Variable durations (including 0)
    (let [sols (vec (fd/solutions [(fd/in :s0 0 2)
                                   (fd/in :s1 0 2)
                                   (fd/in :d0 0 2)
                                   (fd/disjunctive [:s0 :s1] [:d0 2])]))
          expected (into #{}
                         (for [s0 [0 1 2] s1 [0 1 2] d0 [0 1 2]
                               :when (or (zero? d0) (<= (+ s0 d0) s1) (<= (+ s1 2) s0))]
                           {:s0 s0 :s1 s1 :d0 d0}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "disjunctive on large binary-encoded domains"
    (let [sol (fd/solve [(fd/in-all [:s0 :s1 :s2] 0 1000)
                         (fd/in :ms 0 1500)
                         (fd/disjunctive [:s0 :s1 :s2] [100 200 150])
                         (fd/<= (fd/max-of [(fd/+ :s0 100) (fd/+ :s1 200) (fd/+ :s2 150)]) :ms)]
                        {:minimize :ms})]
      (is (= 450 (:ms sol))))))

(deftest diffn-test
  (testing "diffn exhaustive verification (both 4-arg and rects form) & :sat dispatch"
    (let [sols (vec (fd/solutions [(fd/in :x0 0 2) (fd/in :y0 0 2)
                                   (fd/in :x1 0 2) (fd/in :y1 0 2)
                                   (fd/diffn [:x0 :x1] [:y0 :y1] [2 2] [1 2])]))
          expected (into #{}
                         (for [x0 [0 1 2] y0 [0 1 2] x1 [0 1 2] y1 [0 1 2]
                               :when (or (<= (+ x0 2) x1) (<= (+ x1 2) x0)
                                         (<= (+ y0 1) y1) (<= (+ y1 2) y0))]
                           {:x0 x0 :y0 y0 :x1 x1 :y1 y1}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "2D square packing into 5x6 bounding box using 1-arg rects form"
    (let [sizes [3 3 2 2 1]
          n (count sizes)
          xs (mapv #(vector :x %) (range n))
          ys (mapv #(vector :y %) (range n))
          sol (fd/solve
                (concat
                  (for [i (range n)]
                    (fd/in (xs i) 0 (- 6 (sizes i))))
                  (for [i (range n)]
                    (fd/in (ys i) 0 (- 5 (sizes i))))
                  [(fd/diffn (for [i (range n)] [(xs i) (ys i) (sizes i) (sizes i)]))]))]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      ;; Verify pairwise non-overlap
      (doseq [i (range n) j (range (inc i) n)]
        (let [xi (get sol (xs i)) yi (get sol (ys i)) si (sizes i)
              xj (get sol (xs j)) yj (get sol (ys j)) sj (sizes j)]
          (is (or (<= (+ xi si) xj) (<= (+ xj sj) xi)
                  (<= (+ yi si) yj) (<= (+ yj sj) yi)))))))

  (testing "Impossible packing returns nil"
    ;; Two 3x3 squares cannot fit inside a 5x5 box (3+3 > 5 in both dimensions)
    (is (nil? (fd/solve [(fd/in-all [:x0 :x1 :y0 :y1] 0 2)
                         (fd/diffn [:x0 :x1] [:y0 :y1] [3 3] [3 3])])))))

(deftest cumulative-test
  (testing "cumulative exhaustive verification against time-by-time load check"
    (let [durs [2 2 1]
          ress [2 2 1]
          cap 3
          sols (vec (fd/solutions [(fd/in :s0 0 3)
                                   (fd/in :s1 0 3)
                                   (fd/in :s2 0 4)
                                   (fd/cumulative [:s0 :s1 :s2] durs ress cap)]))
          valid? (fn [s0 s1 s2]
                   (every? (fn [t]
                             (<= (+ (if (<= s0 t (+ s0 1)) 2 0)
                                    (if (<= s1 t (+ s1 1)) 2 0)
                                    (if (= s2 t) 1 0))
                                 cap))
                           (range 0 6)))
          expected (into #{} (for [s0 (range 4) s1 (range 4) s2 (range 5)
                                   :when (valid? s0 s1 s2)]
                               {:s0 s0 :s1 s1 :s2 s2}))]
      (is (= (count expected) (count sols)))
      (is (= expected (set sols)))))

  (testing "RCPSP makespan minimization (§4 Example 4 pattern)"
    ;; 5 tasks: durations [3 2 4 2 3], resources [2 3 2 2 1], capacity 4
    ;; Total work = 6 + 6 + 8 + 4 + 3 = 27 => lower bound ceil(27/4) = 7
    (let [starts [:s0 :s1 :s2 :s3 :s4]
          durs   [3 2 4 2 3]
          ress   [2 3 2 2 1]
          cap    4
          sol (fd/solve [(fd/in-all starts 0 12)
                         (fd/in :makespan 0 15)
                         (fd/cumulative starts durs ress cap)
                         (fd/<= (fd/max-of (map fd/+ starts durs)) :makespan)]
                        {:minimize :makespan})]
      (is (some? sol))
      (is (= 7 (:makespan sol)))
      (is (= 7 (:objective (meta sol))))
      ;; Verify capacity at every time instant
      (doseq [t (range 0 (:makespan sol))]
        (let [load (reduce + (for [i (range 5)
                                   :let [si (get sol (starts i))]
                                   :when (and (<= si t) (< t (+ si (durs i))))]
                               (ress i)))]
          (is (<= load cap))))))

  (testing "cumulative with FD variable capacity & FD variable resources"
    ;; 3 unit-duration tasks forced to run at t=0, resources [2 3 1], minimize capacity -> 6
    (let [sol (fd/solve [(fd/in-all [:s0 :s1 :s2] 0 0)
                         (fd/in :r0 2 4)
                         (fd/in :cap 1 10)
                         (fd/cumulative [:s0 :s1 :s2] [1 1 1] [:r0 3 1] :cap)]
                        {:minimize :cap})]
      (is (= 6 (:cap sol)))
      (is (= 2 (:r0 sol)))))

  (testing "cumulative event-point fallback for huge time horizons (> 1000)"
    ;; 3 tasks of duration 1000, resource 2 each, capacity 3 => no two can overlap => min makespan = 3000
    (let [starts [:s0 :s1 :s2]
          durs [1000 1000 1000]
          ress [2 2 2]
          sol (fd/solve [(fd/in-all starts 0 3000)
                         (fd/in :ms 0 4000)
                         (fd/cumulative starts durs ress 3)
                         (fd/<= (fd/max-of (map fd/+ starts durs)) :ms)]
                        {:minimize :ms})]
      (is (some? sol))
      (is (= 3000 (:ms sol)))
      (is (= 3000 (:objective (meta sol)))))))

;; ---------------------------------------------------------------------------
;; Phase 3: Nonlinear Arithmetic Tests (fd/*, fd/quot, fd/rem, fd/mod, fd/pow)
;; ---------------------------------------------------------------------------

(deftest nonlinear-mul-test
  (testing "Exhaustive small direct multiplication & squaring"
    (let [sols (vec (fd/solutions [(fd/in-all [:x :y] 1 4)
                                   (fd/in :z 1 16)
                                   (fd/= :z (fd/* :x :y))]))
          exp (into #{} (for [x (range 1 5) y (range 1 5)]
                          {:x x :y y :z (* x y)}))]
      (is (= 16 (count sols)))
      (is (= exp (set sols))))

    (let [sols (vec (fd/solutions [(fd/in :x -5 5)
                                   (fd/in :z 0 25)
                                   (fd/= :z (fd/* :x :x))]))
          exp (into #{} (for [x (range -5 6)] {:x x :z (* x x)}))]
      (is (= 11 (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "Mixed small x large operand fast path"
    ;; 735 = 3 * 5 * 7 * 7; with x in 1..10, y in 1..200:
    ;; x=5 -> y=147, x=7 -> y=105 (x=3 -> y=245 > 200)
    (let [sols (vec (fd/solutions [(fd/in :x 1 10)
                                   (fd/in :y 1 200)
                                   (fd/= (fd/* :x :y) 735)]))]
      (is (= #{{:x 5 :y 147} {:x 7 :y 105}} (set sols)))
      (is (= 2 (count sols)))))

  (testing "Large binary shift-and-add factoring (pure SAT auto-dispatch!)"
    ;; 391 = 17 * 23 (both > 16, triggers binary multiplier)
    (let [sol (fd/solve [(fd/in-all [:x :y] 2 50)
                         (fd/= (fd/* :x :y) 391)])]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      (is (= 391 (* (:x sol) (:y sol))))
      (is (= #{17 23} #{(:x sol) (:y sol)})))

    ;; 10403 = 101 * 103
    (let [sol (fd/solve [(fd/in-all [:x :y] 2 200)
                         (fd/= (fd/* :x :y) 10403)
                         (fd/<= :x :y)])]
      (is (= {:x 101 :y 103} sol))))

  (testing "Signed and straddling-zero multiplication"
    ;; Exhaustive small signed
    (let [sols (vec (fd/solutions [(fd/in-all [:x :y] -3 3)
                                   (fd/in :z -9 9)
                                   (fd/= :z (fd/* :x :y))]))
          exp (into #{} (for [x (range -3 4) y (range -3 4)]
                          {:x x :y y :z (* x y)}))]
      (is (= 49 (count sols)))
      (is (= exp (set sols))))

    ;; Larger signed binary multiplier (domain size > 16 on both sides, straddling 0)
    ;; -221 = (-13) * 17 or (-17) * 13
    (let [sols (vec (fd/solutions [(fd/in-all [:x :y] -25 25)
                                   (fd/= (fd/* :x :y) -221)
                                   (fd/< :x 0)]))]
      (is (= #{{:x -13 :y 17} {:x -17 :y 13}} (set sols)))
      (is (= 2 (count sols)))))

  (testing "Multi-factor product, reified product, and nonlinear optimization"
    ;; a * b * c = 30 with 1 <= a <= b <= c <= 30
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 30)
                                   (fd/<= :a :b :c)
                                   (fd/= (fd/* :a :b :c) 30)]))
          exp (into #{} (for [a (range 1 31) b (range a 31) c (range b 31)
                              :when (= (* a b c) 30)]
                          {:a a :b b :c c}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols))))

    ;; Reified nonlinear equality inside IMP
    (let [sols (vec (fd/solutions [(fd/in-all [:x :y] 1 4)
                                   (IFF :eq6 (fd/= (fd/* :x :y) 6))]))
          exp (into #{} (for [x (range 1 5) y (range 1 5)]
                          {:x x :y y :eq6 (= (* x y) 6)}))]
      (is (= 16 (count sols)))
      (is (= exp (set sols))))

    ;; Maximize x * y subject to x + y = 20 => 10 * 10 = 100
    (let [sol (fd/solve [(fd/in-all [:x :y] 0 20)
                         (fd/= (fd/+ :x :y) 20)]
                        {:maximize (fd/* :x :y)})]
      (is (= {:x 10 :y 10} sol))
      (is (= 100 (:objective (meta sol)))))))

(deftest quot-rem-mod-test
  (testing "fd/quot, fd/rem, fd/mod with constant divisors across all 4 sign quadrants"
    (doseq [d [-3 3]]
      (let [sols-q (vec (fd/solutions [(fd/in :x -7 7)
                                       (fd/in :q -7 7)
                                       (fd/= :q (fd/quot :x d))]))
            exp-q (into #{} (for [x (range -7 8)] {:x x :q (quot x d)}))
            sols-r (vec (fd/solutions [(fd/in :x -7 7)
                                       (fd/in :r -7 7)
                                       (fd/= :r (fd/rem :x d))]))
            exp-r (into #{} (for [x (range -7 8)] {:x x :r (rem x d)}))
            sols-m (vec (fd/solutions [(fd/in :x -7 7)
                                       (fd/in :m -7 7)
                                       (fd/= :m (fd/mod :x d))]))
            exp-m (into #{} (for [x (range -7 8)] {:x x :m (mod x d)}))]
        (is (= 15 (count sols-q)))
        (is (= exp-q (set sols-q)))
        (is (= 15 (count sols-r)))
        (is (= exp-r (set sols-r)))
        (is (= 15 (count sols-m)))
        (is (= exp-m (set sols-m))))))

  (testing "fd/quot, fd/rem, fd/mod with variable divisors across all 4 sign quadrants & y != 0"
    (let [xs (range -5 6)
          ys (remove zero? (range -3 4))
          sols-q (vec (fd/solutions [(fd/in :x -5 5)
                                     (fd/in :y -3 3)
                                     (fd/in :q -5 5)
                                     (fd/= :q (fd/quot :x :y))]))
          exp-q (into #{} (for [x xs y ys] {:x x :y y :q (quot x y)}))
          sols-r (vec (fd/solutions [(fd/in :x -5 5)
                                     (fd/in :y -3 3)
                                     (fd/in :r -5 5)
                                     (fd/= :r (fd/rem :x :y))]))
          exp-r (into #{} (for [x xs y ys] {:x x :y y :r (rem x y)}))
          sols-m (vec (fd/solutions [(fd/in :x -5 5)
                                     (fd/in :y -3 3)
                                     (fd/in :m -5 5)
                                     (fd/= :m (fd/mod :x :y))]))
          exp-m (into #{} (for [x xs y ys] {:x x :y y :m (mod x y)}))]
      (is (= (count exp-q) (count sols-q)))
      (is (= exp-q (set sols-q)))
      (is (= (count exp-r) (count sols-r)))
      (is (= exp-r (set sols-r)))
      (is (= (count exp-m) (count sols-m)))
      (is (= exp-m (set sols-m)))))

  (testing "Division by zero is UNSAT"
    (is (nil? (fd/solve [(fd/in :x 1 5) (fd/= (fd/quot :x 0) 1)])))
    (is (nil? (fd/solve [(fd/in :x 1 5) (fd/in :y 0 0) (fd/= (fd/rem :x :y) 0)])))
    (is (nil? (fd/solve [(fd/in :x 1 5) (fd/in :y 0 0) (fd/= (fd/mod :x :y) 0)])))))

(deftest pow-test
  (testing "Constant exponent edge cases (0, 1, 2, 3, negative UNSAT)"
    (is (= {:x 5 :r 1} (fd/solve [(fd/in :x 5 5) (fd/in :r 0 10) (fd/= :r (fd/pow :x 0))])))
    (is (= {:x 5 :r 5} (fd/solve [(fd/in :x 5 5) (fd/in :r 0 10) (fd/= :r (fd/pow :x 1))])))
    (is (nil? (fd/solve [(fd/in :x 2 5) (fd/= (fd/pow :x -1) 1)])))
    ;; Larger domain (> 64) triggers binary exponentiation: 33^3 = 35937
    (let [sol (fd/solve [(fd/in :x 1 100)
                         (fd/= (fd/pow :x 3) 35937)])]
      (is (= {:x 33} sol))))

  (testing "Variable exponent verified exhaustively (both constant base and variable base)"
    (let [sols-cb (vec (fd/solutions [(fd/in :e -2 5)
                                      (fd/in :r 0 40)
                                      (fd/= :r (fd/pow 2 :e))]))
          exp-cb (into #{} (for [e (range 0 6)] {:e e :r (long (Math/pow 2 e))}))]
      (is (= 6 (count sols-cb)))
      (is (= exp-cb (set sols-cb))))

    (let [sols-vb (vec (fd/solutions [(fd/in :b -2 3)
                                      (fd/in :e -1 3)
                                      (fd/in :r -10 30)
                                      (fd/= :r (fd/pow :b :e))]))
          pow-int (fn [b e] (reduce * 1 (repeat e b)))
          exp-vb (into #{} (for [b (range -2 4) e (range 0 4)]
                             {:b b :e e :r (pow-int b e)}))]
      (is (= (count exp-vb) (count sols-vb)))
      (is (= exp-vb (set sols-vb)))))

  (testing "Pythagorean triples a^2 + b^2 = c^2 (1 <= a < b < c <= 20)"
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 20)
                                   (fd/< :a :b :c)
                                   (fd/= (fd/+ (fd/pow :a 2) (fd/pow :b 2))
                                         (fd/pow :c 2))]))
          exp (into #{} (for [a (range 1 21) b (range (inc a) 21) c (range (inc b) 21)
                              :when (= (+ (* a a) (* b b)) (* c c))]
                          {:a a :b b :c c}))]
      (is (= 6 (count sols)))
      (is (= exp (set sols)))))

  (testing "Hardy-Ramanujan taxicab number: smallest a^3 + b^3 = c^3 + d^3 = 1729"
    (let [sol (fd/solve [(fd/in-all [:a :b :c :d] 1 15)
                         (fd/in :n 1 7000)
                         (fd/< :a :c :d :b)
                         (fd/= :n (fd/+ (fd/pow :a 3) (fd/pow :b 3)))
                         (fd/= :n (fd/+ (fd/pow :c 3) (fd/pow :d 3)))]
                        {:minimize :n})]
      (is (some? sol))
      (is (= 1729 (:n sol)))
      (is (= {:a 1 :b 12 :c 9 :d 10 :n 1729} sol)))))

;; ---------------------------------------------------------------------------
;; Phase 4: Graph & Automata Global Constraints Tests
;; ---------------------------------------------------------------------------

(defn- brute-undirected-connected? [nodes edges]
  (let [ns (set nodes)]
    (if (<= (count ns) 1)
      true
      (let [adj (reduce (fn [m [u v]]
                          (-> m (update u (fnil conj #{}) v) (update v (fnil conj #{}) u)))
                        {}
                        edges)
            start (first ns)]
        (loop [q [start] visited #{start}]
          (if (empty? q)
            (= (count visited) (count ns))
            (let [u (first q)
                  nxt (remove visited (get adj u))]
              (recur (into (subvec q 1) nxt) (into visited nxt)))))))))

(defn- brute-strongly-connected? [nodes edges]
  (let [ns (set nodes)]
    (if (<= (count ns) 1)
      true
      (let [fwd (reduce (fn [m [u v]] (update m u (fnil conj #{}) v)) {} edges)
            bwd (reduce (fn [m [u v]] (update m v (fnil conj #{}) u)) {} edges)
            reach-all? (fn [adj]
                         (let [start (first ns)]
                           (loop [q [start] vis #{start}]
                             (if (empty? q)
                               (= (count vis) (count ns))
                               (let [u (first q)
                                     nxt (remove vis (get adj u))]
                                 (recur (into (subvec q 1) nxt) (into vis nxt)))))))]
        (and (reach-all? fwd) (reach-all? bwd))))))

(defn- brute-directed-acyclic? [nodes edges]
  (let [indeg0 (into {} (map (fn [n] [n 0]) nodes))
        indeg (reduce (fn [m [_ v]] (update m v (fnil inc 0))) indeg0 edges)
        out (reduce (fn [m [u v]] (update m u (fnil conj []) v)) {} edges)]
    (loop [q (vec (keep (fn [[n d]] (when (zero? d) n)) indeg))
           ind indeg
           visited 0]
      (if (empty? q)
        (= visited (count nodes))
        (let [u (first q)
              [q2 ind2] (reduce (fn [[qq idm] v]
                                  (let [d (dec (get idm v))]
                                    [(if (zero? d) (conj qq v) qq) (assoc idm v d)]))
                                [(subvec q 1) ind]
                                (get out u))]
          (recur q2 ind2 (inc visited)))))))

(defn- brute-undirected-acyclic? [nodes edges]
  ;; Forest iff no edge connects two already-connected vertices (union-find)
  (let [find-root (fn [p x]
                    (loop [cur x]
                      (let [par (get p cur cur)]
                        (if (= par cur) cur (recur par)))))]
    (loop [es (seq edges) parent {}]
      (if-let [[u v] (first es)]
        (let [ru (find-root parent u)
              rv (find-root parent v)]
          (if (= ru rv)
            false
            (recur (next es) (assoc parent ru rv))))
        true))))

(deftest graph-inits-and-helpers-test
  (testing "Ubergraph-style inits, inspection helpers, and subgraph / subgraph-inits extraction"
    ;; Bidirectional undirected adjacency map deduplicates and exposes chosen edge vars
    (let [t (fd/tree {:a [:b :c], :b [:a :c], :c [:a :b]} {:spanning true})]
      (is (= #{:a :b :c} (fd/node-vars t)))
      (is (= 3 (count (fd/edge-vars t))))
      (is (= {:nodes (fd/node-vars t) :edges (fd/edge-vars t)} (fd/graph-vars t))))

    ;; Set-valued undirected edge vars via :edge-var-fn
    (let [t (fd/tree {:a [:b :c], :b [:a :c], :c [:a :b]}
                     {:spanning true :edge-var-fn (fn [[u v]] #{u v})})]
      (is (= #{#{:a :b} #{:a :c} #{:b :c}} (fd/edge-vars t)))
      (let [sols (vec (fd/solutions [t]))]
        (is (= 3 (count sols)))
        ;; 1-arg subgraph & subgraph-inits work directly on sol
        (doseq [s sols]
          (let [sg (fd/subgraph s)
                inits (fd/subgraph-inits s)]
            (is (= #{:a :b :c} (:nodes sg)))
            (is (= 2 (count (:edges sg))))
            (is (= 2 (count inits)))))))

    ;; Ubergraph-style map edges (with :mirror? true skipped automatically when undirected)
    (let [uber-edges [{:id 1 :src :a :dest :b :weight 4 :mirror? false}
                      {:id 1 :src :b :dest :a :weight 4 :mirror? true}
                      {:id 2 :src :b :dest :c :weight 2 :mirror? false}
                      {:id 2 :src :c :dest :b :weight 2 :mirror? true}
                      {:id 3 :src :a :dest :c :weight 7 :mirror? false}
                      {:id 3 :src :c :dest :a :weight 7 :mirror? true}]
          t (fd/tree uber-edges {:spanning true})
          sol (fd/solve [t] {:minimize (fd/+ (fd/* 4 [:a :b]) (fd/* 2 [:b :c]) (fd/* 7 [:a :c]))})]
      ;; Simple mode (:multigraph false) drops map-edge fields for clean [u v] var keys
      (is (= #{[:a :b] [:b :c] [:a :c]} (fd/edge-vars t)))
      (is (= 6 (:objective (meta sol))))
      ;; subgraph preserves original map-edge objects, while subgraph-inits emits Ubergraph vectors
      (let [sg (fd/subgraph sol)
            inits (fd/subgraph-inits sol)]
        (is (= #{:a :b :c} (:nodes sg)))
        (is (= #{1 2} (set (map :id (:edges sg)))))
        (is (= [[:a :b {:id 1 :weight 4}] [:b :c {:id 2 :weight 2}]] inits))))

    ;; Isolated vector node [0 0] tagged ^:node in subgraph-inits
    (let [g [[^:node [0 0]] [[0 0] [0 1]]]
          sol (fd/solve [(fd/tree [^{:node true} [0 0] [[0 0] [0 1]]])
                         [0 0]
                         (! [0 1])])]
      (is (= {:nodes #{[0 0]} :edges []} (fd/subgraph sol)))
      (let [inits (fd/subgraph-inits sol)]
        (is (= [[0 0]] inits))
        (is (true? (:node (meta (first inits)))))))

    ;; Multiple graph constraints in one solve (edge-disjoint spanning trees) + indirection mapping back
    (let [k4 [[:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:c :d]]
          t1 (fd/tree k4 {:spanning true
                          :node-var-fn #(vector :t1 %)
                          :edge-var-fn (fn [[u v]] [:t1 u v])})
          t2 (fd/tree k4 {:spanning true
                          :node-var-fn #(vector :t2 %)
                          :edge-var-fn (fn [[u v]] [:t2 u v])})
          sol (fd/solve (into [t1 t2]
                              (for [[u v] k4]
                                (at-most 1 [[:t1 u v] [:t2 u v]]))))]
      (is (some? sol))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"2 graph constraints" (fd/subgraph sol)))
      (let [[sg1 sg2] (fd/subgraphs sol)]
        (is (= sg1 (fd/subgraph t1 sol)))
        (is (= sg2 (fd/subgraph t2 sol)))
        (is (= #{:a :b :c :d} (:nodes sg1) (:nodes sg2)))
        (is (= 3 (count (:edges sg1))))
        (is (= 3 (count (:edges sg2))))
        ;; Edges are mapped back to original [:u :v] descriptors and are disjoint!
        (is (empty? (clojure.set/intersection (set (:edges sg1)) (set (:edges sg2))))))))

  (testing "Validation errors on bad graph inputs"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown node in :spanning"
                          (fd/tree [[:a :b]] {:spanning [:a :z]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown path source"
                          (fd/path [[:a :b]] :z :b)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown path destination"
                          (fd/path [[:a :b]] :a :z)))
    (is (nil? (fd/subgraph nil)))
    (is (nil? (fd/subgraph-inits nil)))))

(deftest graph-connected-acyclic-tree-test
  (testing "fd/connected undirected & strongly connected (:directed true) verified exhaustively"
    ;; 4-node diamond with diagonal: 5 undirected edges
    (let [nodes [:a :b :c :d]
          edges [[:a :b] [:b :c] [:c :d] [:d :a] [:a :c]]
          sols (vec (fd/solutions [(fd/connected edges)]))
          exp (into #{}
                    (for [nmask (range 16)
                          emask (range 32)
                          :let [ns (set (keep-indexed (fn [i n] (when (bit-test nmask i) n)) nodes))
                                es (vec (keep-indexed (fn [i e] (when (bit-test emask i) e)) edges))]
                          :when (and (every? (fn [[u v]] (and (contains? ns u) (contains? ns v))) es)
                                     (brute-undirected-connected? ns es))]
                      {:nodes ns :edges es}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set (map fd/subgraph sols))))
      (is (= :sat (:solver (meta (first sols))))))

    ;; 3-node directed graph with 5 arcs -> strongly connected exhaustive check
    (let [nodes [:a :b :c]
          edges [[:a :b] [:b :c] [:c :a] [:b :a] [:c :b]]
          sols (vec (fd/solutions [(fd/connected edges {:directed true})]))
          exp (into #{}
                    (for [nmask (range 8)
                          emask (range 32)
                          :let [ns (set (keep-indexed (fn [i n] (when (bit-test nmask i) n)) nodes))
                                es (vec (keep-indexed (fn [i e] (when (bit-test emask i) e)) edges))]
                          :when (and (every? (fn [[u v]] (and (contains? ns u) (contains? ns v))) es)
                                     (brute-strongly-connected? ns es))]
                      {:nodes ns :edges es}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set (map fd/subgraph sols))))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "fd/acyclic undirected (forest) and directed (DAG) verified exhaustively"
    (let [nodes [:a :b :c :d]
          edges [[:a :b] [:b :c] [:c :d] [:d :a] [:a :c]]
          sols-f (vec (fd/solutions [(fd/acyclic edges {:spanning true})]))
          exp-f (into #{}
                      (for [emask (range 32)
                            :let [es (vec (keep-indexed (fn [i e] (when (bit-test emask i) e)) edges))]
                            :when (brute-undirected-acyclic? nodes es)]
                        es))]
      (is (= (count exp-f) (count sols-f)))
      (is (= exp-f (set (map #(:edges (fd/subgraph %)) sols-f))))
      (is (= :sat (:solver (meta (first sols-f))))))

    ;; Directed acyclic (DAG) on 3-node complete digraph (6 arcs)
    (let [nodes [:a :b :c]
          edges [[:a :b] [:b :a] [:b :c] [:c :b] [:a :c] [:c :a]]
          sols-d (vec (fd/solutions [(fd/acyclic edges {:directed true :spanning true})]))
          exp-d (into #{}
                      (for [emask (range 64)
                            :let [es (vec (keep-indexed (fn [i e] (when (bit-test emask i) e)) edges))]
                            :when (brute-directed-acyclic? nodes es)]
                        es))]
      ;; 3-node labeled DAGs = 25!
      (is (= 25 (count exp-d)))
      (is (= 25 (count sols-d)))
      (is (= exp-d (set (map #(:edges (fd/subgraph %)) sols-d))))
      (is (= :sat (:solver (meta (first sols-d)))))))

  (testing "fd/tree: Cayley's 16 spanning trees of K4, MST, Steiner tree, arborescence, multigraph"
    ;; K4 has 4^(4-2) = 16 spanning trees!
    (let [k4 [[:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:c :d]]
          sols (vec (fd/solutions [(fd/tree k4 {:spanning true})]))]
      (is (= 16 (count sols)))
      (is (= 16 (count (set (map fd/subgraph sols)))))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Steiner tree with weighted adjacency map: connect :a and :d via cheapest route
    ;; Direct [:a :d] costs 10; [:a :b] (2) + [:b :c] (2) + [:c :d] (2) costs 6!
    (let [wg {:a {:b 2, :d 10}, :b {:c 2}, :c {:d 2}}
          t (fd/tree wg {:spanning #{:a :d}})
          sol (fd/solve [t]
                        {:minimize (fd/+ (fd/* 2 [:a :b]) (fd/* 10 [:a :d])
                                         (fd/* 2 [:b :c]) (fd/* 2 [:c :d]))})]
      (is (= 6 (:objective (meta sol))))
      (is (= #{:a :b :c :d} (:nodes (fd/subgraph sol))))
      (is (= [[:a :b 2] [:b :c 2] [:c :d 2]] (fd/subgraph-inits sol))))

    ;; Directed rooted tree (arborescence) spanning 3 nodes:
    ;; Each of 3 roots can have 2-edge chain (2 ways) or star (1 way) = 3 * 3 = 9 spanning arborescences!
    (let [edges [[:a :b] [:b :a] [:b :c] [:c :b] [:a :c] [:c :a]]
          sols (vec (fd/solutions [(fd/tree edges {:directed true :spanning true})]))]
      (is (= 9 (count sols)))
      (is (= 9 (count (set (map fd/subgraph sols)))))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Multigraph MST: parallel roads between :a and :b (cost 8 vs cost 3) + [:b :c] (cost 2)
    (let [mg [[:a :b {:id :slow :w 8}]
              [:a :b {:id :fast :w 3}]
              [:b :c {:id :main :w 2}]]
          t (fd/tree mg {:multigraph true :spanning true})
          sol (fd/solve [t]
                        {:minimize (fd/sum (for [[_ _ {:keys [w]} :as e] (fd/edge-vars t)]
                                             (fd/* w e)))})]
      (is (= 5 (:objective (meta sol))))
      (is (= [[:a :b {:id :fast :w 3}] [:b :c {:id :main :w 2}]]
             (:edges (fd/subgraph sol)))))))

(deftest graph-path-test
  (testing "Undirected path, 2D grid vector nodes, multi-destination, and directed Hamiltonian path"
    ;; 2x2 grid with vector nodes [r c]: two simple paths from [0 0] to [1 1]
    (let [grid [[[0 0] [0 1]] [[0 0] [1 0]] [[0 1] [1 1]] [[1 0] [1 1]]]
          sols (vec (fd/solutions [(fd/path grid [0 0] [1 1])]))]
      (is (= 2 (count sols)))
      (is (= #{#{[0 0] [0 1] [1 1]} #{[0 0] [1 0] [1 1]}}
             (set (map #(:nodes (fd/subgraph %)) sols)))))

    ;; Multi-destination shortest path: :s -> #{:t1 :t2}
    ;; :s -> :a (2) -> :t1 (5) = 7; :s -> :b (3) -> :t2 (1) = 4
    (let [edges [[:s :a 2] [:a :t1 5] [:s :b 3] [:b :t2 1]]
          sol (fd/solve [(fd/path edges :s #{:t1 :t2})]
                        {:minimize (fd/+ (fd/* 2 [:s :a]) (fd/* 5 [:a :t1])
                                         (fd/* 3 [:s :b]) (fd/* 1 [:b :t2]))})]
      (is (= 4 (:objective (meta sol))))
      (is (= #{:s :b :t2} (:nodes (fd/subgraph sol)))))

    ;; src == dest yields unique 0-length path
    (let [sols (vec (fd/solutions [(fd/path [[:a :b] [:b :c]] :a :a)]))]
      (is (= 1 (count sols)))
      (is (= {:nodes #{:a} :edges []} (fd/subgraph (first sols)))))

    ;; Directed Hamiltonian path on 4-node DAG + back-edge
    (let [edges [[:a :b] [:b :c] [:c :d] [:a :c] [:b :d] [:d :a]]
          sols (vec (fd/solutions [(fd/path edges :a :d {:directed true :spanning true})]))]
      (is (= 1 (count sols)))
      (is (= [[:a :b] [:b :c] [:c :d]] (:edges (fd/subgraph (first sols)))))
      (is (= :sat (:solver (meta (first sols))))))))

(deftest graph-hcp-test
  (testing "Undirected HCP: K4 has 3 full cycles; optional cycles; multigraph 2-cycle"
    (let [k4 [[:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:c :d]]
          sols-full (vec (fd/solutions [(fd/hcp k4 {:spanning true})]))]
      ;; Undirected K4 has (4-1)!/2 = 3 distinct Hamiltonian cycles
      (is (= 3 (count sols-full)))
      (is (= 3 (count (set (map fd/subgraph sols-full)))))
      (is (= :sat (:solver (meta (first sols-full))))))

    ;; Optional undirected HCP on K4: 1 empty + 4 singletons + 4 triangles + 3 4-cycles = 12!
    (let [k4 [[:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:c :d]]
          sols-opt (vec (fd/solutions [(fd/hcp k4)]))]
      (is (= 12 (count sols-opt)))
      (is (= 12 (count (set (map fd/subgraph sols-opt))))))

    ;; Multigraph 2-vertex undirected cycle using 2 parallel edges
    (let [mg [[:a :b :e1] [:a :b :e2]]
          sol (fd/solve [(fd/hcp mg {:multigraph true :spanning true})])]
      (is (some? sol))
      (is (= #{:a :b} (:nodes (fd/subgraph sol))))
      (is (= 2 (count (:edges (fd/subgraph sol)))))))

  (testing "Directed HCP: complete digraph K4 has 6 full cycles; TSP optimization"
    (let [nodes [:a :b :c :d]
          edges (vec (for [u nodes v nodes :when (not= u v)] [u v]))
          sols (vec (fd/solutions [(fd/hcp edges {:directed true :spanning true})]))]
      ;; Directed K4 has (4-1)! = 6 Hamiltonian cycles!
      (is (= 6 (count sols)))
      (is (= 6 (count (set (map fd/subgraph sols)))))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Directed 2-cycle allowed when optional (not requiring >= 3 vertices)
    (let [sol (fd/solve [(fd/hcp [[:a :b] [:b :a]] {:directed true :spanning true})])]
      (is (= {:nodes #{:a :b} :edges [[:a :b] [:b :a]]} (fd/subgraph sol))))

    ;; Asymmetric TSP on 4 cities using directed HCP
    (let [costs {[:a :b] 1, [:b :c] 1, [:c :d] 1, [:d :a] 1
                 [:a :c] 10, [:c :b] 10, [:b :d] 10, [:d :b] 10
                 [:b :a] 10, [:a :d] 10, [:d :c] 10, [:c :a] 10}
          sol (fd/solve [(fd/hcp (keys costs) {:directed true :spanning true})]
                        {:minimize (fd/sum (for [[e w] costs] (fd/* w e)))})]
      (is (= 4 (:objective (meta sol))))
      (is (= #{[:a :b] [:b :c] [:c :d] [:d :a]}
             (set (:edges (fd/subgraph sol))))))))

(deftest circuit-and-subcircuit-test
  (testing "fd/circuit (0-based and 1-based) and TSP with fd/element"
    ;; 4 nodes => (4-1)! = 6 Hamiltonian circuits
    (let [sols0 (vec (fd/solutions [(fd/in-all [:s0 :s1 :s2 :s3] 0 3)
                                    (fd/circuit [:s0 :s1 :s2 :s3])]))
          sols1 (vec (fd/solutions [(fd/in-all [:s1 :s2 :s3 :s4] 1 4)
                                    (fd/circuit [:s1 :s2 :s3 :s4] {:base 1})]))]
      (is (= 6 (count sols0)))
      (is (= 6 (count (set sols0))))
      (is (= :sat (:solver (meta (first sols0)))))
      (is (= 6 (count sols1)))
      (is (= 6 (count (set sols1)))))

    ;; TSP on 4 cities via circuit + element
    (let [dist [[0 2 9 10]
                [1 0 6 4]
                [15 7 0 8]
                [6 3 12 0]]
          succs [:s0 :s1 :s2 :s3]
          costs [:c0 :c1 :c2 :c3]
          sol (fd/solve (concat [(fd/in-all succs 0 3)
                                 (fd/in-all costs 0 20)
                                 (fd/circuit succs)]
                                (for [i (range 4)]
                                  (fd/element (succs i) (dist i) (costs i))))
                        {:minimize (fd/sum costs)})]
      ;; Optimal tour: 0 -> 1 (2) -> 3 (4) -> 2? Wait: 0->2(9)->1(7)->3(4)->0(6)=26;
      ;; 0->1(2)->3(4)->2(12)->0(15)=33; 0->1(2)->2(6)->3(8)->0(6)=22;
      ;; 0->2(9)->3(8)->1(3)->0(1)=21!
      (is (= 21 (:objective (meta sol))))
      (is (= {:s0 2 :s1 0 :s2 3 :s3 1} (select-keys sol succs)))))

  (testing "fd/subcircuit exhaustive count on 4 nodes (1 empty + 6 2-cycles + 8 3-cycles + 6 4-cycles = 21)"
    (let [sols (vec (fd/solutions [(fd/in-all [:s0 :s1 :s2 :s3] 0 3)
                                   (fd/subcircuit [:s0 :s1 :s2 :s3])]))]
      (is (= 21 (count sols)))
      (is (= 21 (count (set sols))))
      (is (= :sat (:solver (meta (first sols))))))))

(deftest regular-test
  (testing "DFA: binary strings of length 5 with no consecutive 1s (Fibonacci F7 = 13)"
    (let [dfa {:start :q0
               :accept #{:q0 :q1}
               :transitions {:q0 {0 :q0, 1 :q1}
                             :q1 {0 :q0}}}
          vars [:x0 :x1 :x2 :x3 :x4]
          sols (vec (fd/solutions [(fd/in-all vars 0 1)
                                   (fd/regular vars dfa)]))]
      (is (= 13 (count sols)))
      (is (= 13 (count (set sols))))
      (is (= :sat (:solver (meta (first sols)))))
      (doseq [s sols]
        (let [bits (mapv s vars)]
          (is (not-any? #(= [1 1] %) (partition 2 1 bits)))))))

  (testing "DFA: Nonogram row clue [2 1] on length 6"
    ;; Pattern: 0* 1 1 0+ 1 0*
    (let [dfa {:start :s0
               :accept #{:s4}
               :transitions {:s0 {0 :s0, 1 :s1}
                             :s1 {1 :s2}
                             :s2 {0 :s3}
                             :s3 {0 :s3, 1 :s4}
                             :s4 {0 :s4}}}
          vars [:x0 :x1 :x2 :x3 :x4 :x5]
          sols (vec (fd/solutions [(fd/in-all vars 0 1)
                                   (fd/regular vars dfa)]))
          exp (into #{}
                    (for [b0 [0 1] b1 [0 1] b2 [0 1] b3 [0 1] b4 [0 1] b5 [0 1]
                          :let [v [b0 b1 b2 b3 b4 b5]
                                runs (->> (partition-by identity v)
                                          (filter #(= 1 (first %)))
                                          (map count))]
                          :when (= runs [2 1])]
                      (zipmap vars v)))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))))

  (testing "NFA with nondeterministic set transitions produces exact distinct solutions (zero duplicates!)"
    ;; NFA accepting length-4 binary strings that contain "11" OR end in "1"
    (let [nfa {:start :start
               :accept #{:done :hit2}
               :transitions {:start {0 #{:start}
                                     1 #{:start :hit1 :done}}
                             :hit1  {1 #{:hit2}}
                             :hit2  {0 #{:hit2}, 1 #{:hit2}}}}
          vars [:x0 :x1 :x2 :x3]
          sols (vec (fd/solutions [(fd/in-all vars 0 1)
                                   (fd/regular vars nfa)]))
          exp (into #{}
                    (for [b0 [0 1] b1 [0 1] b2 [0 1] b3 [0 1]
                          :let [v [b0 b1 b2 b3]]
                          :when (or (= b3 1)
                                    (some #(= [1 1] %) (partition 2 1 v)))]
                      (zipmap vars v)))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))))

  (testing "Empty exprs and unsatisfiable DFA edge cases"
    (is (some? (fd/solve [(fd/regular [] {:start :q0 :accept #{:q0} :transitions {}})])))
    (is (nil? (fd/solve [(fd/regular [] {:start :q0 :accept #{:q1} :transitions {}})])))
    (is (nil? (fd/solve [(fd/in-all [:x0 :x1] 0 1)
                         (fd/regular [:x0 :x1] {:start :q0 :accept #{:q2}
                                                :transitions {:q0 {0 :q0}}})])))))

(deftest if-else-cond-test
  (testing "IF-ELSE and COND (cascading, :else, keyword Boolean vars)"
    ;; Exhaustive IF-ELSE
    (let [sols (vec (fd/solutions [(fd/in :x 0 2)
                                   (IF-ELSE :flag (fd/= :x 1) (fd/= :x 2))]))
          exp #{{:flag true :x 1} {:flag false :x 2}}]
      (is (= 2 (count sols)))
      (is (= exp (set sols))))

    ;; Cascading COND with keyword Boolean variables (:a, :b) AND :else fallback
    (let [sols (vec (fd/solutions [(fd/in :x 1 3)
                                   (COND :a (fd/= :x 1)
                                         :b (fd/= :x 2)
                                         :else (fd/= :x 3))]))
          exp (into #{}
                    (for [a [false true] b [false true]]
                      {:a a :b b :x (cond a 1 b 2 :else 3)}))]
      (is (= 4 (count sols)))
      (is (= exp (set sols))))

    ;; COND without :else leaves remaining branch unconstrained
    (let [sols (vec (fd/solutions [(fd/in :x 1 2)
                                   (COND :a (fd/= :x 1))]))]
      (is (= #{{:a true :x 1} {:a false :x 1} {:a false :x 2}} (set sols))))

    ;; Odd number of args throws clear error
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"even number"
                          (COND :a :b :c)))))

(deftest regex-automaton-and-combinators-test
  (testing "string->automaton & direct regex string in fd/regular"
    ;; Nonogram [2 1] on length 6 via regex string (with readable whitespace!)
    (let [row [:c0 :c1 :c2 :c3 :c4 :c5]
          sols (vec (fd/solutions [(fd/in-all row 0 1)
                                   (fd/regular row "0* 1{2} 0+ 1 0*")]))]
      (is (= 6 (count sols)))
      (is (= #{[1 1 0 1 0 0] [1 1 0 0 1 0] [1 1 0 0 0 1]
               [0 1 1 0 1 0] [0 1 1 0 0 1] [0 0 1 1 0 1]}
             (set (map #(mapv % row) sols))))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Multi-digit & negative integer tokens <n>, character classes [0-2], wildcard ., {lo,hi}
    (let [vars [:a :b :c :d]
          sols (vec (fd/solutions [(fd/in-all vars -2 12)
                                   (fd/regular vars "<-1><10>[0-2]{1,2}")]))]
      ;; Length 4 forces [0-2]{2} => 3 * 3 = 9 solutions
      (is (= 9 (count sols)))
      (is (= (into #{} (for [c [0 1 2] d [0 1 2]] {:a -1 :b 10 :c c :d d}))
             (set sols))))

    ;; Wildcard '.' matches any symbol in variable's domain
    (let [vars [:a :b :c]
          sols (vec (fd/solutions [(fd/in-all vars 1 3)
                                   (fd/regular vars ".2.")]))]
      (is (= 9 (count sols)))
      (is (= (into #{} (for [a [1 2 3] c [1 2 3]] {:a a :b 2 :c c}))
             (set sols)))))

  (testing "automaton-cat, automaton-union, automaton-intersect"
    ;; cat: "1+" + "2+" on length 4 => [1 2 2 2], [1 1 2 2], [1 1 1 2]
    (let [vars [:a :b :c :d]
          a (fd/automaton-cat "1+" "2+")
          sols (vec (fd/solutions [(fd/in-all vars 1 2)
                                   (fd/regular vars a)]))]
      (is (= #{[1 2 2 2] [1 1 2 2] [1 1 1 2]}
             (set (map #(mapv % vars) sols)))))

    ;; union: "0+" | "1+" on length 3 => [0 0 0], [1 1 1]
    (let [vars [:a :b :c]
          a (fd/automaton-union "0+" "1+")
          sols (vec (fd/solutions [(fd/in-all vars 0 1)
                                   (fd/regular vars a)]))]
      (is (= #{[0 0 0] [1 1 1]}
             (set (map #(mapv % vars) sols)))))

    ;; intersect: (contains "11") AND (ends with "0") on length 4 binary strings
    (let [vars [:x0 :x1 :x2 :x3]
          a (fd/automaton-intersect ".*11.*" ".*0")
          sols (vec (fd/solutions [(fd/in-all vars 0 1)
                                   (fd/regular vars a)]))
          exp (into #{} (for [x0 [0 1] x1 [0 1] x2 [0 1] x3 [0 1]
                              :let [v [x0 x1 x2 x3]]
                              :when (and (= x3 0)
                                         (some #(= [1 1] %) (partition 2 1 v)))]
                          v))]
      (is (= (count exp) (count sols)))
      (is (= exp (set (map #(mapv % vars) sols)))))))

(deftest nth-expr-test
  (testing "Expression-valued fd/nth (0-based, 1-based, FD coll, and concise TSP)"
    ;; Basic 0-based & 1-based inside arithmetic
    (let [sol (fd/solve [(fd/in :i 0 3)
                         (fd/in :j 1 4)
                         (fd/= (fd/+ (fd/nth [10 20 30 40] :i)
                                     (fd/nth [1 2 3 4] :j {:base 1}))
                               34)])]
      ;; 30 (i=2) + 4 (j=4) = 34
      (is (= {:i 2 :j 4} sol)))

    ;; Concise TSP using fd/nth directly in :minimize (no aux :c0..:c3 vars!)
    (let [dist [[0 2 9 10]
                [1 0 6 4]
                [15 7 0 8]
                [6 3 12 0]]
          succs [:s0 :s1 :s2 :s3]
          sol (fd/solve [(fd/in-all succs 0 3)
                         (fd/circuit succs)]
                        {:minimize (fd/sum (for [i (range 4)]
                                             (fd/nth (dist i) (succs i))))})]
      (is (= 21 (:objective (meta sol))))
      (is (= {:s0 2 :s1 0 :s2 3 :s3 1} sol)))))

(deftest path-symmetric-endpoints-test
  (testing "Predicate start/end functions and empty predicate match -> UNSAT"
    ;; 3x3 grid: path from any cell on top row (r=0) to any cell on bottom row (r=2),
    ;; minimizing number of edges => length 2 vertical column (3 possibilities)
    (let [grid (vec (concat (for [r (range 3) c (range 2)] [[r c] [r (inc c)]])
                            (for [r (range 2) c (range 3)] [[r c] [(inc r) c]])))
          p (fd/path grid (fn [[r _]] (= r 0)) (fn [[r _]] (= r 2)))
          sol (fd/solve [p] {:minimize (fd/sum (fd/edge-vars p))})]
      (is (= 2 (:objective (meta sol))))
      (is (= 3 (count (:nodes (fd/subgraph sol))))))

    ;; Predicate matching 0 nodes => UNSAT
    (is (nil? (fd/solve [(fd/path [[:a :b] [:b :c]] :a (fn [_] false))]))))

  (testing "Dynamic {node bool-expr} eligibility: joint facility location + routing"
    ;; Road network: :factory --(2)-- :a --(3)-- :b, :factory --(4)-- :c
    ;; Warehouse build costs: :a costs 10, :b costs 1, :c costs 2
    ;; Must build at least 1 warehouse and route from :factory to a built warehouse!
    ;; Totals: :a -> 2+10=12, :b -> 5+1=6, :c -> 4+2=6; with :b cost 2 => :c wins at 6 vs 7!
    (let [roads [[:factory :a 2] [:a :b 3] [:factory :c 4]]
          wh-costs {:a 10 :b 2 :c 2}
          elig {:a [:wh :a], :b [:wh :b], :c [:wh :c]}
          sol (fd/solve [(fd/path roads :factory elig)]
                        {:minimize (fd/+ (fd/* 2 [:factory :a])
                                         (fd/* 3 [:a :b])
                                         (fd/* 4 [:factory :c])
                                         (fd/* 10 [:wh :a])
                                         (fd/* 2 [:wh :b])
                                         (fd/* 2 [:wh :c]))})]
      ;; :factory -> :c (4) + build :c (2) = 6 (beats :a=12 and :b=7)
      (is (= 6 (:objective (meta sol))))
      (is (true? (get sol [:wh :c])))
      (is (= #{:factory :c} (:nodes (fd/subgraph sol))))))

  (testing "Chained directed relay paths meeting at a solver-chosen handoff node"
    ;; Graph 1 (directed): :s -> :m1 -> :m2, :s -> :m3
    ;; Graph 2 (directed): :m2 -> :t, :m3 -> :dead
    ;; Only :m2 can bridge both paths!
    (let [g1 [[:s :m1] [:m1 :m2] [:s :m3]]
          g2 [[:m2 :t] [:m3 :dead]]
          handoff {:m1 [:h :m1] :m2 [:h :m2] :m3 [:h :m3]}
          p1 (fd/path g1 :s handoff {:directed true
                                     :node-var-fn #(vector :p1 %)
                                     :edge-var-fn (fn [[u v]] [:p1 u v])})
          p2 (fd/path g2 (select-keys handoff [:m2 :m3]) :t
                      {:directed true
                       :node-var-fn #(vector :p2 %)
                       :edge-var-fn (fn [[u v]] [:p2 u v])})
          sol (fd/solve [(exactly 1 (vals handoff)) p1 p2])]
      (is (some? sol))
      (is (true? (get sol [:h :m2])))
      (is (= [[:s :m1] [:m1 :m2]] (:edges (fd/subgraph p1 sol))))
      (is (= [[:m2 :t]] (:edges (fd/subgraph p2 sol)))))))

(deftest cse-and-additional-globals-test
  (testing "Stage 1 CSE shares aux vars for commutative products and quot/rem pairs"
    ;; Repeating (fd/* :x :y) and (fd/* :y :x) should not increase SAT variable count
    (let [s1 (fd/solve [(fd/in-all [:x :y] 2 50)
                        (fd/= (fd/* :x :y) 391)])
          s2 (fd/solve [(fd/in-all [:x :y] 2 50)
                        (fd/= (fd/* :x :y) 391)
                        (fd/<= (fd/* :y :x) 400)])]
      (is (= 391 (* (:x s1) (:y s1))))
      (is (= 391 (* (:x s2) (:y s2))))
      (is (= (:vars (meta s1)) (:vars (meta s2)))))

    ;; Sharing quot and rem of the same (:x, :y) reuses the single division decomposition
    (let [s1 (fd/solve [(fd/in :x 10 30) (fd/in :y 3 7)
                        (fd/= (fd/quot :x :y) 4)])
          s2 (fd/solve [(fd/in :x 10 30) (fd/in :y 3 7)
                        (fd/= (fd/quot :x :y) 4)
                        (fd/= (fd/rem :x :y) 2)])]
      (is (= 4 (quot (:x s2) (:y s2))))
      (is (= 2 (rem (:x s2) (:y s2))))
      (is (= (:vars (meta s1)) (:vars (meta s2))))))

  (testing "fd/nvalue (small union encoding, large binary fallback, and chromatic minimization)"
    ;; Exhaustive on 3 vars in 1..3
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                   (fd/in :n 1 3)
                                   (fd/nvalue [:a :b :c] :n)]))
          exp (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                          {:a a :b b :c c :n (count (set [a b c]))}))]
      (is (= 27 (count sols)))
      (is (= exp (set sols))))

    ;; Large domain (> 256) triggers O(k^2) first-occurrence fallback
    (let [sol (fd/solve [(fd/in-all [:x :y :z] 0 1000)
                         (fd/= :x 500)
                         (fd/= :y 500)
                         (fd/> :z 600)
                         (fd/nvalue [:x :y :z] 2)])]
      (is (= 500 (:x sol) (:y sol)))
      (is (> (:z sol) 600)))

    ;; Minimize colors on K3 + leaf (chromatic number = 3)
    (let [sol (fd/solve [(fd/in-all [:c0 :c1 :c2 :c3] 1 4)
                         (fd/in :k 1 4)
                         (fd/!= :c0 :c1) (fd/!= :c1 :c2) (fd/!= :c0 :c2)
                         (fd/!= :c2 :c3)
                         (fd/nvalue [:c0 :c1 :c2 :c3] :k)]
                        {:minimize :k})]
      (is (= 3 (:k sol)))))

  (testing "fd/assignment (0-based and 1-based inverse permutations, pure :sat)"
    (let [xs [:x0 :x1 :x2 :x3]
          ys [:y0 :y1 :y2 :y3]
          sols (vec (fd/solutions [(fd/in-all (concat xs ys) 0 3)
                                   (fd/assignment xs ys)]))]
      ;; 4! = 24 inverse permutation pairs
      (is (= 24 (count sols)))
      (is (= 24 (count (set sols))))
      (is (= :sat (:solver (meta (first sols)))))
      (doseq [s sols]
        (let [xv (mapv s xs)
              yv (mapv s ys)]
          (dotimes [i 4]
            (is (= i (nth yv (nth xv i))))))))

    ;; 1-based assignment on 3 elements: 3! = 6
    (let [xs [:x1 :x2 :x3]
          ys [:y1 :y2 :y3]
          sols (vec (fd/solutions [(fd/in-all (concat xs ys) 1 3)
                                   (fd/assignment xs ys {:base 1})]))]
      (is (= 6 (count sols)))
      (doseq [s sols]
        (let [xv (mapv s xs)
              yv (mapv s ys)]
          (dotimes [i 3]
            (is (= (inc i) (nth yv (dec (nth xv i))))))))))

  (testing "fd/value-precede & fd/value-precede-chain (symmetry breaking, pure :sat)"
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 0 2)
                                   (fd/value-precede 1 2 [:a :b :c])]))
          exp (into #{}
                    (for [a [0 1 2] b [0 1 2] c [0 1 2]
                          :let [v [a b c]
                                i1 (.indexOf v 1)
                                i2 (.indexOf v 2)]
                          :when (or (= i2 -1) (and (not= i1 -1) (< i1 i2)))]
                      {:a a :b b :c c}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Canonical set partitions of 4 elements into <= 3 unlabeled groups:
    ;; S(4,1) + S(4,2) + S(4,3) = 1 + 7 + 6 = 14!
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c :d] 0 2)
                                   (fd/value-precede-chain [0 1 2] [:a :b :c :d])]))]
      (is (= 14 (count sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "fd/sliding-sum (including reification)"
    (let [vars [:d0 :d1 :d2 :d3 :d4]
          sols (vec (fd/solutions [(fd/in-all vars 0 1)
                                   (fd/sliding-sum 1 2 3 vars)]))
          exp (into #{}
                    (for [d0 [0 1] d1 [0 1] d2 [0 1] d3 [0 1] d4 [0 1]
                          :let [v [d0 d1 d2 d3 d4]]
                          :when (every? #(<= 1 (reduce + %) 2) (partition 3 1 v))]
                      (zipmap vars v)))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))))

  (testing "fd/argmax and fd/argmin (exhaustive with first-index tie-breaking, 0- and 1-based)"
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                   (fd/in :hi 0 2)
                                   (fd/in :lo 1 3)
                                   (fd/= :hi (fd/argmax [:a :b :c]))
                                   (fd/= :lo (fd/argmin [:a :b :c] {:base 1}))]))
          first-idx (fn [v target] (first (keep-indexed (fn [i x] (when (= x target) i)) v)))
          exp (into #{}
                    (for [a [1 2 3] b [1 2 3] c [1 2 3]
                          :let [v [a b c]]]
                      {:a a :b b :c c
                       :hi (first-idx v (apply max v))
                       :lo (inc (first-idx v (apply min v)))}))]
      (is (= 27 (count sols)))
      (is (= exp (set sols))))))

(deftest binary-pure-cnf-comparisons-test
  (testing "Binary-encoded unary, 2-var, and guarded comparisons emit 0 PB constraints (:sat)"
    ;; Exhaustive check on shifted binary ranges [10..15] and [12..17]
    (doseq [[op f] [[fd/< <] [fd/<= <=] [fd/> >] [fd/>= >=] [fd/= =] [fd/!= not=]]]
      (let [sols (vec (fd/solutions [(fd/in :x 10 15 {:encoding :binary})
                                     (fd/in :y 12 17 {:encoding :binary})
                                     (op (fd/+ :x 1) :y)]))
            exp (into #{}
                      (for [x (range 10 16) y (range 12 18)
                            :when (f (+ x 1) y)]
                        {:x x :y y}))]
        (is (= (count exp) (count sols)))
        (is (= exp (set sols)))
        (is (= :sat (:solver (meta (first sols)))))))

    ;; Unary binary inequalities + guarded binary inequality (IMP :p (fd/< :x :y))
    (let [sols (vec (fd/solutions [(fd/in :x 5 10 {:encoding :binary})
                                   (fd/in :y 5 10 {:encoding :binary})
                                   (fd/>= :x 7)
                                   (fd/< :y 9)
                                   (IMP :p (fd/< :x :y))]))
          exp (into #{}
                    (for [x (range 7 11) y (range 5 9) p [false true]
                          :when (or (not p) (< x y))]
                      {:x x :y y :p p}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "Eager HCP on n=140 (> order-threshold) uses pure CNF binary comparators (:sat, 0 PB)"
    (let [n 140
          ;; 140-cycle plus chords
          edges (concat (for [i (range n)] [i (mod (inc i) n)])
                        (for [i (range 0 n 7)] [i (mod (+ i 3) n)]))
          c (fd/hcp edges {:spanning true})
          sol (fd/solve [c] {:graph-encoding :eager})
          sg (fd/subgraph sol)]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      (is (= 0 (:pb-constraints (meta sol))))
      (is (= n (count (:nodes sg))))
      (is (= n (count (:edges sg)))))))

(deftest lazy-graph-cegar-test
  (testing "Lazy CEGAR matches eager solution sets exactly across hcp, connected, and path"
    ;; 6-node graph with two triangles connected by two edges (allows 2-subtour relaxation!)
    (let [undir-g [[:a :b] [:b :c] [:c :a]
                   [:d :e] [:e :f] [:f :d]
                   [:a :d] [:b :e] [:c :f]]
          dir-g   [[:a :b] [:b :c] [:c :a]
                   [:d :f] [:f :e] [:e :d]
                   [:a :d] [:d :a] [:b :e] [:e :b] [:c :f] [:f :c]]]
      ;; Undirected spanning & non-spanning HCP
      (doseq [opts [{:spanning true} nil]]
        (let [c (fd/hcp undir-g opts)
              eager-sols (set (fd/solutions [c] {:graph-encoding :eager}))
              lazy-sols  (set (fd/solutions [c] {:graph-encoding :lazy}))]
          (is (= eager-sols lazy-sols))
          (is (pos? (count lazy-sols)))))

      ;; Directed spanning & non-spanning HCP
      (doseq [opts [{:directed true :spanning true} {:directed true}]]
        (let [c (fd/hcp dir-g opts)
              eager-sols (set (fd/solutions [c] {:graph-encoding :eager}))
              lazy-sols  (set (fd/solutions [c] {:graph-encoding :lazy}))]
          (is (= eager-sols lazy-sols))
          (is (pos? (count lazy-sols)))))

      ;; Undirected & directed path (spanning)
      (let [c1 (fd/path undir-g :a :f {:spanning true})
            c2 (fd/path dir-g :a :f {:directed true :spanning true})]
        (is (= (set (fd/solutions [c1] {:graph-encoding :eager}))
               (set (fd/solutions [c1] {:graph-encoding :lazy}))))
        (is (= (set (fd/solutions [c2] {:graph-encoding :eager}))
               (set (fd/solutions [c2] {:graph-encoding :lazy})))))

      ;; Undirected & directed connected (on 4-node graph for fast exhaustive check)
      (let [g4 [[:a :b] [:b :c] [:c :d] [:d :a] [:a :c]]
            dg4 [[:a :b] [:b :c] [:c :d] [:d :a] [:b :a] [:d :c]]
            c1 (fd/connected g4 {:spanning #{:a :d}})
            c2 (fd/connected dg4 {:directed true :spanning #{:a :c}})]
        (is (= (set (fd/solutions [c1] {:graph-encoding :eager}))
               (set (fd/solutions [c1] {:graph-encoding :lazy}))))
        (is (= (set (fd/solutions [c2] {:graph-encoding :eager}))
               (set (fd/solutions [c2] {:graph-encoding :lazy})))))))

  (testing "Lazy HCP detects UNSAT on disconnected spanning graph"
    (let [disconn [[:a :b] [:b :c] [:c :a]
                   [:d :e] [:e :f] [:f :d]]
          c (fd/hcp disconn {:spanning true})]
      (is (nil? (fd/solve [c] {:graph-encoding :lazy})))))

  (testing "Lazy HCP optimization rejects cheaper subtours to find optimal single cycle"
    ;; Two cheap triangles (cost 1 each => total 6) connected by expensive bridges (cost 10)
    (let [weighted [[:a :b 1] [:b :c 1] [:c :a 1]
                    [:d :e 1] [:e :f 1] [:f :d 1]
                    [:a :d 10] [:b :e 10]]
          edges (mapv (fn [[u v _]] [u v]) weighted)
          c (fd/hcp edges {:spanning true})
          obj (fd/sum (for [[u v w] weighted]
                        (fd/* w (fd/bool->int [u v]))))
          eager-sol (fd/solve [c] {:minimize obj :graph-encoding :eager})
          lazy-sol  (fd/solve [c] {:minimize obj :graph-encoding :lazy})]
      ;; Optimal single cycle uses 4 cheap edges + 2 bridge edges = 24
      (is (= 24 (:objective (meta eager-sol))))
      (is (= 24 (:objective (meta lazy-sol))))
      (is (= 6 (count (:edges (fd/subgraph lazy-sol)))))))

  (testing "Auto lazy mode solves 14x14 (196-node) grid HCP in pure SAT"
    (let [R 14 C 14
          edges (concat (for [r (range R) c (range (dec C))] [[r c] [r (inc c)]])
                        (for [r (range (dec R)) c (range C)] [[r c] [(inc r) c]]))
          c (fd/hcp edges {:spanning true})
          sol (fd/solve [c])
          sg (fd/subgraph sol)]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      (is (= (* R C) (count (:nodes sg))))
      (is (= (* R C) (count (:edges sg)))))))

(deftest lazy-circuit-tree-acyclic-test
  (testing "Lazy CEGAR matches eager solution sets for circuit, subcircuit, tree, and acyclic"
    ;; 4-node circuit & subcircuit (direct-encoded)
    (let [cs [(fd/in-all [:s0 :s1 :s2 :s3] 0 3) (fd/circuit [:s0 :s1 :s2 :s3])]]
      (is (= (set (fd/solutions cs {:graph-encoding :eager}))
             (set (fd/solutions cs {:graph-encoding :lazy}))))
      (is (= 6 (count (fd/solutions cs {:graph-encoding :lazy})))))

    (let [cs [(fd/in-all [:s0 :s1 :s2 :s3] 0 3) (fd/subcircuit [:s0 :s1 :s2 :s3])]]
      (is (= (set (fd/solutions cs {:graph-encoding :eager}))
             (set (fd/solutions cs {:graph-encoding :lazy}))))
      (is (= 21 (count (fd/solutions cs {:graph-encoding :lazy})))))

    ;; 4-node circuit & subcircuit with forced :binary encoding (exercises primary-literal cycle cuts)
    (let [cs [(fd/in-all [:s0 :s1 :s2 :s3] 0 3 {:encoding :binary}) (fd/circuit [:s0 :s1 :s2 :s3])]]
      (is (= 6 (count (fd/solutions cs {:graph-encoding :lazy})))))
    (let [cs [(fd/in-all [:s0 :s1 :s2 :s3] 0 3 {:encoding :binary}) (fd/subcircuit [:s0 :s1 :s2 :s3])]]
      (is (= 21 (count (fd/solutions cs {:graph-encoding :lazy})))))

    ;; Undirected tree (spanning & non-spanning) and directed arborescence
    (let [g4 [[:a :b] [:b :c] [:c :d] [:d :a] [:a :c]]
          dg4 [[:a :b] [:b :c] [:c :d] [:d :a] [:a :c] [:b :d]]]
      (doseq [c [(fd/tree g4 {:spanning true})
                 (fd/tree g4)
                 (fd/tree dg4 {:directed true :spanning true})
                 (fd/acyclic g4)
                 (fd/acyclic dg4 {:directed true})]]
        (is (= (set (fd/solutions [c] {:graph-encoding :eager}))
               (set (fd/solutions [c] {:graph-encoding :lazy}))))))

    ;; Large 150-node sparse circuit & 200-node spanning tree (auto-lazy, pure SAT!)
    (let [n 150
          succs (mapv #(keyword (str "s" %)) (range n))
          decls (for [i (range n)]
                  (fd/in (succs i) #{(mod (inc i) n) (mod (+ i 2) n)}))
          sol (fd/solve (conj (vec decls) (fd/circuit succs)))]
      (is (some? sol))
      (is (= :sat (:solver (meta sol)))))

    (let [n 200
          edges (concat (for [i (range (dec n))] [i (inc i)])
                        (for [i (range 0 (- n 3) 3)] [i (+ i 3)]))
          sol (fd/solve [(fd/tree edges {:spanning true})])
          sg (fd/subgraph sol)]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      (is (= n (count (:nodes sg))))
      (is (= (dec n) (count (:edges sg)))))))

(deftest binary-addition-and-abs-test
  (testing "Pure-CNF 2-var and 3-var binary addition (x+y=z, x+y<=z, binary abs) emit 0 PB"
    (let [sols (vec (fd/solutions [(fd/in :x 2 5 {:encoding :binary})
                                   (fd/in :y 3 6 {:encoding :binary})
                                   (fd/in :z 6 10 {:encoding :binary})
                                   (fd/= (fd/+ :x :y) :z)]))
          exp (into #{}
                    (for [x (range 2 6) y (range 3 7) z (range 6 11)
                          :when (= (+ x y) z)]
                      {:x x :y y :z z}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; fd/abs on signed binary var [-5..5] stays pure :sat (0 PB!)
    (let [sols (vec (fd/solutions [(fd/in :x -5 5 {:encoding :binary})
                                   (fd/in :a 0 5 {:encoding :binary})
                                   (fd/= :a (fd/abs :x))]))
          exp (into #{} (for [x (range -5 6)] {:x x :a (Math/abs (long x))}))]
      (is (= 11 (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Variable-duration disjunctive on binary vars stays pure :sat!
    (let [sol (fd/solve [(fd/in-all [:s1 :s2 :s3] 0 200 {:encoding :binary})
                         (fd/in-all [:d1 :d2 :d3] 50 70 {:encoding :binary})
                         (fd/disjunctive [:s1 :s2 :s3] [:d1 :d2 :d3])])]
      (is (some? sol))
      (is (= :sat (:solver (meta sol)))))))

(deftest bool-sum-pure-cnf-and-binary-opt-test
  (testing "fd/count and fd/nvalue with variable cnt compile to pure :sat (totalizer & adder tree)"
    ;; Small order-encoded cnt (totalizer)
    (let [xs [:x0 :x1 :x2 :x3]
          sols (vec (fd/solutions [(fd/in-all xs 0 2)
                                   (fd/in :c 0 4)
                                   (fd/count xs 1 :c)]))
          exp (into #{}
                    (for [a [0 1 2] b [0 1 2] c [0 1 2] d [0 1 2]]
                      {:x0 a :x1 b :x2 c :x3 d :c (count (filter #(= 1 %) [a b c d]))}))]
      (is (= 81 (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Binary-encoded cnt (balanced binary adder tree)
    (let [xs [:x0 :x1 :x2 :x3]
          sols (vec (fd/solutions [(fd/in-all xs 0 2)
                                   (fd/in :c 0 4 {:encoding :binary})
                                   (fd/count xs 1 :c)]))]
      (is (= 81 (count sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; fd/nvalue with variable cnt stays pure :sat
    (let [xs [:a :b :c]
          sols (vec (fd/solutions [(fd/in-all xs 1 3)
                                   (fd/in :nv 1 3)
                                   (fd/nvalue xs :nv)]))]
      (is (= 27 (count sols)))
      (is (= :sat (:solver (meta (first sols)))))))

  (testing "Pure-SAT binary-search optimization on :order and :binary single-var objectives"
    ;; Order-encoded min & max in pure MiniSat (0 PB!)
    (let [cs [(fd/in :x 0 50) (fd/in :y 0 50) (fd/>= :x 13) (fd/<= :x 37)]
          s-min (fd/solve cs {:minimize :x})
          s-max (fd/solve cs {:maximize :x})]
      (is (= 13 (:x s-min) (:objective (meta s-min))))
      (is (= 37 (:x s-max) (:objective (meta s-max))))
      (is (= :sat (:solver (meta s-min))))
      (is (= :sat (:solver (meta s-max)))))

    ;; Large binary-encoded :count maximization via adder tree + pure-SAT binary search!
    (let [n 200
          bs (mapv #(keyword (str "b" %)) (range n))
          ;; Forbid adjacent trues -> max count on path of 200 nodes is 100
          no-adj (for [i (range (dec n))] (sat/OR (sat/! (bs i)) (sat/! (bs (inc i)))))
          sol (fd/solve (into [(fd/in :cnt 0 n {:encoding :binary})
                               (fd/= (fd/sum (mapv fd/bool->int bs)) :cnt)]
                              no-adj)
                        {:maximize :cnt})]
      (is (= 100 (:cnt sol) (:objective (meta sol))))
      (is (= :sat (:solver (meta sol))))
      (is (= 0 (:pb-constraints (meta sol))))))

  (testing "PB binary-search optimization matches linear PB optimization"
    (let [cs [(fd/in-all [:x :y :z] 0 100)
              (fd/<= (fd/+ (fd/* 3 :x) (fd/* 5 :y) (fd/* 7 :z)) 250)]
          obj (fd/+ (fd/* 4 :x) (fd/* 7 :y) (fd/* 11 :z))
          s-lin (fd/solve cs {:maximize obj :opt-strategy :linear})
          s-bin (fd/solve cs {:maximize obj :opt-strategy :binary})]
      (is (= (:objective (meta s-lin)) (:objective (meta s-bin))))
      (is (true? (:optimal? (meta s-bin)))))))

(deftest diffn-cell-occupancy-test
  (testing "Redundant 2D cell-occupancy preserves exact solution set and solves tight tiling fast"
    ;; Exhaustive 3x3 check: three 1x2 / 2x1 / 1x1 rects inside 3x3
    (let [sols (vec (fd/solutions [(fd/in :x0 0 1) (fd/in :y0 0 2)
                                   (fd/in :x1 0 2) (fd/in :y1 0 1)
                                   (fd/in :x2 0 2) (fd/in :y2 0 2)
                                   (fd/diffn [:x0 :x1 :x2] [:y0 :y1 :y2] [2 1 1] [1 2 1])]))
          overlap? (fn [[x1 y1 w1 h1] [x2 y2 w2 h2]]
                     (not (or (<= (+ x1 w1) x2) (<= (+ x2 w2) x1)
                              (<= (+ y1 h1) y2) (<= (+ y2 h2) y1))))
          exp (into #{}
                    (for [x0 [0 1] y0 [0 1 2]
                          x1 [0 1 2] y1 [0 1]
                          x2 [0 1 2] y2 [0 1 2]
                          :let [r0 [x0 y0 2 1] r1 [x1 y1 1 2] r2 [x2 y2 1 1]]
                          :when (and (not (overlap? r0 r1))
                                     (not (overlap? r0 r2))
                                     (not (overlap? r1 r2)))]
                      {:x0 x0 :y0 y0 :x1 x1 :y1 y1 :x2 x2 :y2 y2}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Tight 6x6 exact tiling with 9 rectangles (sum of areas = 36)
    (let [rects [[3 3] [3 2] [3 1] [2 2] [2 2] [2 1] [2 1] [1 2] [1 2]]
          n (count rects)
          xs (mapv #(keyword (str "x" %)) (range n))
          ys (mapv #(keyword (str "y" %)) (range n))
          decls (mapcat (fn [i [w h]]
                          [(fd/in (xs i) 0 (- 6 w))
                           (fd/in (ys i) 0 (- 6 h))])
                        (range n) rects)
          sol (fd/solve (conj (vec decls)
                              (fd/diffn xs ys (mapv first rects) (mapv second rects))))]
      (is (some? sol))
      (is (= :sat (:solver (meta sol)))))))

(deftest weighted-map-scalar-product-and-core-constraints-test
  (testing "fd/scalar-product accepts {expr weight} maps alongside pair-vector and 2-arg forms"
    (let [cs-map [(fd/in-all [:x :y :z] 0 3)
                  (fd/= (fd/scalar-product {:x 3, :y 5, :z -2}) 7)]
          cs-vec [(fd/in-all [:x :y :z] 0 3)
                  (fd/= (fd/scalar-product [[3 :x] [5 :y] [-2 :z]]) 7)]
          cs-2ar [(fd/in-all [:x :y :z] 0 3)
                  (fd/= (fd/scalar-product [3 5 -2] [:x :y :z]) 7)]
          sols-map (set (fd/solutions cs-map))]
      (is (pos? (count sols-map)))
      (is (= sols-map (set (fd/solutions cs-vec))))
      (is (= sols-map (set (fd/solutions cs-2ar)))))

    ;; Map-valued FD variables, nested expressions, and objective
    (let [v1 {:r 0 :c 1}
          v2 {:r 0 :c 2}
          sol (fd/solve [(fd/in v1 1 4)
                         (fd/in v2 1 4)
                         (fd/<= (fd/scalar-product {v1 2, (fd/+ v2 1) 3}) 14)]
                        {:maximize (fd/scalar-product {v1 5, v2 4})})]
      (is (some? sol))
      (is (<= (+ (* 2 (sol v1)) (* 3 (inc (sol v2)))) 14))
      (is (= 24 (:objective (meta sol))))))

  (testing "Weighted core/at-most, at-least, exactly work inside fd/solve (with FD subformulas & auto-coercion)"
    (let [sols (set (fd/solutions [(fd/in :x 1 3)
                                   (fd/in :y 1 3)
                                   (at-most 5 {(fd/= :x 1) 3, (fd/> :y 1) 4})
                                   (at-least 3 {(fd/= :x 1) 3, (fd/> :y 1) 4})]))
          exp (into #{}
                    (for [x [1 2 3] y [1 2 3]
                          :let [s (+ (if (= x 1) 3 0) (if (> y 1) 4 0))]
                          :when (and (<= s 5) (>= s 3))]
                      {:x x :y y}))]
      (is (= exp sols)))

    ;; Weighted core constraint auto-coercing to 0/1 in FD arithmetic + discovering bool vars
    (let [sols (set (fd/solutions [(fd/in :ok 0 1)
                                   (fd/= :ok (at-least 4 {:a 3, :b 2}))]))
          exp (into #{}
                    (for [a [false true] b [false true]
                          :let [ok (if (>= (+ (if a 3 0) (if b 2 0)) 4) 1 0)]]
                      {:a a :b b :ok ok}))]
      (is (= exp sols))))

  (testing "fd/scalar-product flipped-order and MapEntry guards throw informative errors"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer weight"
                          (fd/scalar-product {3 :x})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer coefficient"
                          (fd/scalar-product [[:x 3] [:y 5]])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"MapEntry"
                          (fd/scalar-product (filter (comp pos? val) {:x 3, :y 0}))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-integer"
                          (fd/scalar-product [:x :y] [3 5])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a map"
                          (fd/scalar-product {:x 3} [:y])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a map"
                          (fd/scalar-product [3] {:y 1})))))

(deftest fd-optimal-solutions-enumeration-test
  (testing "Pure-SAT :order single-var optimization enumerates all tied optimal solutions in :sat"
    (let [sols (vec (fd/solutions [(fd/in :x 1 5)
                                   (fd/in :y 1 4)
                                   (fd/>= :x 2)]
                                  {:minimize :x}))]
      (is (= 4 (count sols)))
      (is (= #{{:x 2 :y 1} {:x 2 :y 2} {:x 2 :y 3} {:x 2 :y 4}} (set sols)))
      (is (every? #(= 2 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols))
      (is (every? #(= :sat (:solver (meta %))) sols)))

    (let [sols (vec (fd/solutions [(fd/in :x 1 5)
                                   (fd/in :y 1 3)
                                   (fd/<= :x 4)]
                                  {:maximize :x}))]
      (is (= 3 (count sols)))
      (is (= #{{:x 4 :y 1} {:x 4 :y 2} {:x 4 :y 3}} (set sols)))
      (is (every? #(= 4 (:objective (meta %))) sols))
      (is (every? #(= :sat (:solver (meta %))) sols))))

  (testing "Pure-SAT :binary single-var optimization enumerates all tied optimal solutions in :sat"
    (let [sols (vec (fd/solutions [(fd/in :x 10 20 {:encoding :binary})
                                   (fd/in :y 1 3)
                                   (fd/>= :x 13)]
                                  {:minimize :x}))]
      (is (= 3 (count sols)))
      (is (= #{{:x 13 :y 1} {:x 13 :y 2} {:x 13 :y 3}} (set sols)))
      (is (every? #(= 13 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols))
      (is (every? #(= :sat (:solver (meta %))) sols))))

  (testing "Multi-variable PB optimization in fd/solutions enumerates all tied optimal solutions"
    (let [sols (vec (fd/solutions [(fd/in-all [:x :y] 1 4)
                                   (fd/<= (fd/+ :x :y) 5)]
                                  {:maximize (fd/+ :x :y)}))]
      (is (= 4 (count sols)))
      (is (= #{{:x 1 :y 4} {:x 2 :y 3} {:x 3 :y 2} {:x 4 :y 1}} (set sols)))
      (is (every? #(= 5 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols)))

    ;; UNSAT returns empty seq
    (is (empty? (fd/solutions [(fd/in :x 1 3) (fd/> :x 5)] {:minimize :x}))))

  (testing "Lazy CEGAR graph optimization enumerates all tied optimal single-cycle HCP tours"
    ;; Two triangles joined by 3 identical bridge edges of cost 10 -> 3 distinct optimal tours of cost 24!
    (let [weighted [[:a :b 1] [:b :c 1] [:c :a 1]
                    [:d :e 1] [:e :f 1] [:f :d 1]
                    [:a :d 10] [:b :e 10] [:c :f 10]]
          edges (mapv (fn [[u v _]] [u v]) weighted)
          c (fd/hcp edges {:spanning true})
          obj (fd/scalar-product (into {} (map (fn [[u v w]] [[u v] w]) weighted)))
          eager-sols (vec (fd/solutions [c] {:minimize obj :graph-encoding :eager}))
          lazy-sols  (vec (fd/solutions [c] {:minimize obj :graph-encoding :lazy}))]
      (is (= 3 (count eager-sols)))
      (is (= (set eager-sols) (set lazy-sols)))
      (is (every? #(= 24 (:objective (meta %))) lazy-sols))
      (is (every? #(= 6 (count (:edges (fd/subgraph %)))) lazy-sols)))))

(deftest fd-bool-declarations-and-bare-expr-guards-test
  (testing "fd/bool and fd/bool-all declare Boolean variables usable directly in arithmetic & logic"
    (let [expected #{{:x true :y true :z false}
                     {:x true :y false :z true}
                     {:x false :y true :z true}}]
      (is (= expected
             (set (fd/solutions [(fd/bool :x) (fd/bool :y) (fd/bool :z)
                                 (fd/= (fd/+ :x :y :z) 2)]))))
      (is (= expected
             (set (fd/solutions [(fd/bool-all [:x :y :z])
                                 (fd/= (fd/+ :x :y :z) 2)])))))

    ;; Unconstrained declared booleans still appear in solutions and enumerate properly
    (is (= #{{:a false :b false} {:a false :b true}
             {:a true :b false}  {:a true :b true}}
           (set (fd/solutions [(fd/bool-all [:a :b])]))))

    ;; Mixing fd/bool-all with fd/in, scalar-product, and optimization
    (let [sol (fd/solve [(fd/bool-all [:a :b :c])
                         (fd/in :k 0 10)
                         (fd/= :k (fd/scalar-product {:a 3, :b 5, :c 2}))
                         (fd/<= :k 7)]
                        {:maximize :k})]
      (is (= {:a false :b true :c true :k 7} sol))
      (is (= 7 (:objective (meta sol))))))

  (testing "Collision between fd/bool and fd/in throws clear error"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"both an FD integer variable and a Boolean"
                          (fd/solve [(fd/in :x 0 1) (fd/bool :x)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"both an FD integer variable and a Boolean"
                          (fd/solve [(fd/in :x 0 1) (fd/bool-all [:x :y])]))))

  (testing "Bare FD arithmetic expressions & nested declarations in Boolean positions throw clear errors"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bool->int is an arithmetic expression"
                          (fd/solutions [(fd/bool->int :x) (fd/= :x 1)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bool->int is an arithmetic expression"
                          (fd/solve [(OR (fd/bool->int :x) :y)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"arithmetic expression cannot be used directly"
                          (fd/solve [(fd/in :x 1 5) (fd/+ :x 1)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"arithmetic expression cannot be used directly"
                          (fd/solve [(fd/in :x 1 5) (fd/min-of :x 3)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"arithmetic expression cannot be used directly"
                          (fd/solve [(fd/in :x 1 5) (IMP :p (fd/+ :x 1))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"arithmetic expression cannot be used directly"
                          (fd/solve [(fd/in :x 1 5) (IMP :p (fd/min-of :x 3))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must appear at the top level"
                          (fd/solve [(OR (fd/bool :x) :y)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must appear at the top level"
                          (fd/solve [(OR (fd/in :x 1 3) :y)])))))

(deftest fd-stats-test
  (testing "fd/stats matches solve metadata and reports variable, encoding, and constraint counts"
    (let [cs [(fd/in-all [:a :b :c] 1 4)
              (fd/bool :flag)
              (fd/all-different [:a :b :c])
              (IMP :flag (fd/< :a :b))]
          st (fd/stats cs)
          sol (fd/solve cs)
          m (meta sol)]
      (is (false? (:unsat? st)))
      (is (= (:solver m) (:solver st) :sat))
      (is (= (:sat-vars m) (:sat-vars st)))
      (is (= (:clauses m) (:clauses st)))
      (is (= (:card-constraints m) (:card-constraints st)))
      (is (= (:pb-constraints m) (:pb-constraints st) 0))
      (is (= (:total-constraints st)
             (+ (:clauses st) (:card-constraints st) (:pb-constraints st))))
      (is (= 3 (:fd-vars st)))
      (is (= 0 (:aux-fd-vars st)))
      (is (= 1 (:bool-vars st)))
      (is (map? (:encodings st)))
      (is (pos? (:clause-literals st)))
      (is (number? (:compile-ms st))))

    ;; Aux FD vars from hoisting + PB optimization stats
    (let [cs [(fd/in-all [:x :y] 1 10)
              (fd/<= (fd/+ (fd/abs (fd/- :x :y)) :x) 12)]
          st-sat-opt (fd/stats cs {:minimize :x})
          st-pb-opt  (fd/stats cs {:maximize (fd/+ :x :y)})]
      (is (= 2 (:fd-vars st-sat-opt)))
      (is (pos? (:aux-fd-vars st-sat-opt)))
      (is (= :pb (:solver st-pb-opt)))
      (is (contains? #{:pb-linear :pb-binary} (:opt-mode st-pb-opt)))
      (is (pos? (:objective-terms st-pb-opt))))

    ;; Pure-SAT single-var optimization mode (:sat-order and :sat-binary)
    (let [st-ord (fd/stats [(fd/in :x 1 10) (fd/>= :x 3)] {:minimize :x})
          st-bin (fd/stats [(fd/in :x 1 100 {:encoding :binary}) (fd/>= :x 3)] {:minimize :x})]
      (is (= :sat (:solver st-ord)))
      (is (= :sat-order (:opt-mode st-ord)))
      (is (= :sat (:solver st-bin)))
      (is (= :sat-binary (:opt-mode st-bin))))

    ;; Lazy graph CEGAR reporting
    (let [g [[:a :b] [:b :c] [:c :a]]
          st (fd/stats [(fd/hcp g {:spanning true})] {:graph-encoding :lazy})]
      (is (= 1 (:lazy-graphs st))))

    ;; Compile-time UNSAT reporting
    (let [st (fd/stats [(fd/in :x 1 3) (fd/> :x 5)])]
      (is (true? (:unsat? st)))
      (is (= :unsat (:solver st)))
      (is (= 0 (:sat-vars st)))
      (is (= 0 (:total-constraints st)))))

  (testing ":timeout-on-conflicts works in fd/solve and rejects coexistence with :timeout"
    (let [ta (atom false)
          ;; Pairwise != on 9 variables in 1..8 forces Sat4j search conflicts
          pigs (mapv #(keyword (str "p" %)) (range 9))
          neqs (for [i (range 9) j (range (inc i) 9)] (fd/!= (pigs i) (pigs j)))]
      (is (nil? (fd/solve (into [(fd/in-all pigs 1 8)] neqs)
                          {:timeout-on-conflicts 1 :timeout-atom ta})))
      (is (true? @ta)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :timeout and :timeout-on-conflicts"
                          (fd/solve [(fd/in :x 1 3)] {:timeout 1000 :timeout-on-conflicts 50})))))

(deftest audit-regression-fd-test
  (testing "#1: Narrowed bounds and interior gaps on abs, min-of, and max-of"
    (let [s (fd/solve [(fd/in :x -3 3) (fd/<= (fd/abs :x) 1)] {:maximize :x})]
      (is (= {:x 1} s))
      (is (= 1 (:objective (meta s))))
      (is (true? (:optimal? (meta s)))))
    (doseq [enc [:order :direct :binary]]
      (is (= (into #{} (for [x (range -3 4) :when (<= (Math/abs x) 1)] {:x x}))
             (set (fd/solutions [(fd/in :x -3 3 {:encoding enc}) (fd/<= (fd/abs :x) 1)]))))
      (is (= (into #{} (for [x (range -3 4) :when (and (<= (Math/abs x) 2) (not= (Math/abs x) 1))] {:x x}))
             (set (fd/solutions [(fd/in :x -3 3 {:encoding enc})
                                 (fd/<= (fd/abs :x) 2)
                                 (fd/!= (fd/abs :x) 1)]))))
      (is (= (into #{} (for [x (range 3) y (range 3) :when (<= (max x y) 1)] {:x x :y y}))
             (set (fd/solutions [(fd/in-all [:x :y] 0 2 {:encoding enc})
                                 (fd/<= (fd/max-of :x :y) 1)]))))
      (is (= (into #{} (for [x (range 3) y (range 3) :when (>= (min x y) 1)] {:x x :y y}))
             (set (fd/solutions [(fd/in-all [:x :y] 0 2 {:encoding enc})
                                 (fd/>= (fd/min-of :x :y) 1)]))))
      (is (= (into #{} (for [x (range 4) y (range 4) :let [m (max x y)] :when (and (<= m 2) (not= m 1))] {:x x :y y}))
             (set (fd/solutions [(fd/in-all [:x :y] 0 3 {:encoding enc})
                                 (fd/<= (fd/max-of :x :y) 2)
                                 (fd/!= (fd/max-of :x :y) 1)]))))
      (is (= (into #{} (for [x (range 4) y (range 4) :let [m (min x y)] :when (and (>= m 1) (not= m 2))] {:x x :y y}))
             (set (fd/solutions [(fd/in-all [:x :y] 0 3 {:encoding enc})
                                 (fd/>= (fd/min-of :x :y) 1)
                                 (fd/!= (fd/min-of :x :y) 2)]))))))

  (testing "#2: Bool-sum vs FD variable polarity across all 5 relations, signs, and encodings"
    (let [s (fd/solve [(fd/in :x 0 1) :p :q (fd/<= (AND :p :q) :x)] {:minimize :x})]
      (is (= {:x 1 :p true :q true} s))
      (is (= 1 (:objective (meta s)))))
    (doseq [enc [:direct :order :binary]
            [fd-op clj-op] [[fd/= =] [fd/< <] [fd/<= <=] [fd/> >] [fd/>= >=]]
            [form eval-f] [[(AND :p :q) #(and %1 %2)]
                           [(OR :p :q)  #(or %1 %2)]]]
      ;; form <op> x
      (is (= (into #{} (for [x (range 3) p [false true] q [false true]
                             :when (clj-op (if (eval-f p q) 1 0) x)]
                         {:x x :p p :q q}))
             (set (fd/solutions [(fd/in :x 0 2 {:encoding enc}) (fd/bool-all [:p :q])
                                 (fd-op form :x)]))))
      ;; x <op> form
      (is (= (into #{} (for [x (range 3) p [false true] q [false true]
                             :when (clj-op x (if (eval-f p q) 1 0))]
                         {:x x :p p :q q}))
             (set (fd/solutions [(fd/in :x 0 2 {:encoding enc}) (fd/bool-all [:p :q])
                                 (fd-op :x form)]))))
      ;; (1 - form) <op> x
      (is (= (into #{} (for [x (range 3) p [false true] q [false true]
                             :when (clj-op (- 1 (if (eval-f p q) 1 0)) x)]
                         {:x x :p p :q q}))
             (set (fd/solutions [(fd/in :x 0 2 {:encoding enc}) (fd/bool-all [:p :q])
                                 (fd-op (fd/- 1 form) :x)]))))))

  (testing "#3: cumulative compound Boolean resource demands (fixed, variable, and event-point horizons)"
    (is (nil? (fd/solve [:a :b (fd/cumulative [0] [1] [(AND :a :b)] 0)])))
    (is (= (into #{} (for [s [0 1] a [false true] b [false true] :when (not (and a b))]
                       {:s s :a a :b b}))
           (set (fd/solutions [(fd/in :s 0 1) (fd/bool-all [:a :b])
                               (fd/cumulative [:s] [1] [(AND :a :b)] 0)]))))
    ;; Negative Boolean term in resource demand: 2 - (AND :a :b) <= 1 requires a & b both true
    (is (= #{{:s 0 :a true :b true} {:s 1 :a true :b true}}
           (set (fd/solutions [(fd/in :s 0 1) (fd/bool-all [:a :b])
                               (fd/cumulative [:s] [1] [(fd/- 2 (AND :a :b))] 1)]))))
    ;; Event-point horizon (> 1000)
    (is (nil? (fd/solve [:a :b (fd/in :s 0 0)
                         (fd/cumulative [:s 2000] [1 1] [(AND :a :b) 0] 0)]))))

  (testing "#4: Direct equality and disequality preserve nonzero offsets in both operand orders"
    (is (= #{{:x 0 :y 1}}
           (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/= (fd/scalar-product [-1 1] [:x :y]) 1)]))))
    (is (= #{{:x 0 :y 1}}
           (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/= (fd/- :y :x) 1)]))))
    (is (= #{{:x 1 :y 0}}
           (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/= (fd/scalar-product [1 -1] [:x :y]) 1)]))))
    (is (= #{{:x 0 :y 0} {:x 1 :y 0} {:x 1 :y 1}}
           (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/!= (fd/scalar-product [-1 1] [:x :y]) 1)]))))
    (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 1}}
           (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/!= (fd/scalar-product [1 -1] [:x :y]) 1)])))))

  (testing "#5: Binary and order optimization over negative bounds terminates accurately"
    (doseq [strat [:auto :binary :linear]]
      (let [s1 (fd/solve [(fd/in :x -2 -1 {:encoding :binary}) (OR (fd/= :x -1))]
                         {:minimize :x :opt-strategy strat})
            s2 (fd/solve [(fd/in :x -2 -1 {:encoding :binary}) (OR (fd/= :x -2))]
                         {:maximize :x :opt-strategy strat})
            ta (atom false)
            s3 (fd/solve [(fd/in :x -200 -1) (OR (fd/= :x -199))]
                         {:minimize :x :opt-strategy strat :timeout 500 :timeout-atom ta})
            s4 (fd/solve [(fd/in :x -200 -1) (OR (fd/= :x -2))]
                         {:maximize :x :opt-strategy strat :timeout 500 :timeout-atom ta})]
        (is (= {:x -1} s1))
        (is (= -1 (:objective (meta s1))))
        (is (= {:x -2} s2))
        (is (= -2 (:objective (meta s2))))
        (is (= {:x -199} s3))
        (is (= -199 (:objective (meta s3))))
        (is (= {:x -2} s4))
        (is (= -2 (:objective (meta s4))))
        (is (false? @ta)))))

  (testing "#6: Duplicate expressions in all-different and all-different-except-0"
    (is (= [{:x 0}]
           (vec (fd/solutions [(fd/in :x 0 1)
                               (fd/all-different-except-0 [:x (fd/+ :x 0)])]))))
    (is (= [{:x 0 :y 0}]
           (vec (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/all-different-except-0 [:x :x (fd/* 2 :y) (fd/* 2 :y)])]))))
    (is (= [{:x 0 :y 0}]
           (vec (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/all-different-except-0 [(fd/* 2 :y) (fd/+ :y :y) :x (fd/+ :x 0)])]))))
    (is (nil? (fd/solve [(fd/in :x 0 1) (fd/all-different [:x (fd/+ :x 0)])])))
    (is (nil? (fd/solve [(fd/in :x 0 1) (fd/all-different-except-0 [1 1 :x])])))
    (is (= #{{:x 0 :y 0} {:x 0 :y 1} {:x 1 :y 0}}
           (set (fd/solutions [(fd/in-all [:x :y] 0 1)
                               (fd/all-different-except-0 [0 0 :x :y])])))))

  (testing "#8, #11, #12: FD nil rejection, temp-prefixed symbols, and guarded bool vars"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"index 1"
                          (fd/solve [:a nil (! :a)])))
    (is (nil? (fd/solve [:a false (! :a)])))
    (is (= {'temperature true} (fd/solve ['temperature])))
    (is (= 8 (count (fd/solutions [(fd/in :x 0 1) (IMP false (fd/<= (OR :a :b) :x))])))))

  (testing "#13: Empty rank domains in eager hcp and circuit match lazy semantics"
    (let [g [[:a :b] [:b :a] [:b :c] [:c :b]]
          c-opt (fd/hcp g {:directed true :spanning [:a]})
          c-req (fd/hcp g {:directed true :spanning [:a :c]})
          eager-sols (set (map fd/subgraph (fd/solutions [c-opt] {:graph-encoding :eager})))
          lazy-sols  (set (map fd/subgraph (fd/solutions [c-opt] {:graph-encoding :lazy})))]
      (is (= eager-sols lazy-sols))
      (is (= #{{:nodes #{:a} :edges []}
               {:nodes #{:a :b} :edges [[:a :b] [:b :a]]}}
             eager-sols))
      (is (nil? (fd/solve [c-req] {:graph-encoding :eager})))
      (is (nil? (fd/solve [c-req] {:graph-encoding :lazy}))))
    (is (nil? (fd/solve [(fd/in :b 0 2) (fd/circuit [1 :b 1])] {:graph-encoding :eager})))
    (is (nil? (fd/solve [(fd/in :b 0 2) (fd/circuit [1 :b 1])] {:graph-encoding :lazy}))))

  (testing "#14: Directed multigraph acyclicity allows same-direction parallel edges and forbids 2-cycles"
    (doseq [genc [:eager :lazy]]
      (let [g-par (fd/acyclic [[:a :b 1] [:a :b 2]] {:directed true :multigraph true})
            g-opp (fd/acyclic [[:a :b 1] [:b :a 2]] {:directed true :multigraph true})
            g-und (fd/acyclic [[:a :b 1] [:a :b 2]] {:directed false :multigraph true})]
        (is (some? (fd/solve (into [g-par] (fd/edge-vars g-par)) {:graph-encoding genc})))
        (is (nil?  (fd/solve (into [g-opp] (fd/edge-vars g-opp)) {:graph-encoding genc})))
        (is (nil?  (fd/solve (into [g-und] (fd/edge-vars g-und)) {:graph-encoding genc}))))))

  (testing "#15: Implications and Boolean connectives guard partial operations"
    (is (= #{{:x 0} {:x 1}}
           (set (fd/solutions [(fd/in :x 0 1)
                               (IMP (fd/!= :x 0) (fd/= (fd/quot 1 :x) 1))]))))
    (is (= #{{:x 0} {:x 1}}
           (set (fd/solutions [(fd/in :x 0 1)
                               (IMP (fd/= :x 0) (fd/= (fd/nth [5] :x) 5))]))))
    (is (= #{{:e -1} {:e 2}}
           (set (fd/solutions [(fd/in :e -1 2)
                               (IMP (fd/>= :e 0) (fd/= (fd/pow 2 :e) 4))]))))
    (is (= #{{:x 0} {:x 1} {:x 5}}
           (set (fd/solutions [(fd/in :x 0 5)
                               (IMP (fd/!= :x 0) (fd/= (fd/mod 5 :x) 0))]))))
    (is (= #{{:x 0}}
           (set (fd/solutions [(fd/in :x 0 1)
                               (NOT (fd/= (fd/quot 1 :x) 1))]))))
    (is (= #{{:x 0 :p false} {:x 1 :p false} {:x 1 :p true}}
           (set (fd/solutions [(fd/in :x 0 1) (fd/bool :p)
                               (IMP (fd/!= :x 0) (fd/= (fd/quot 1 :x) 1))
                               (IMP :p (fd/= (fd/quot 1 :x) 1))]))))
    ;; Top-level unguarded partial operations remain globally enforced
    (is (= #{{:x 1}}
           (set (fd/solutions [(fd/in :x 0 1) (fd/= (fd/quot 1 :x) 1)]))))
    (is (= #{{:x 0}}
           (set (fd/solutions [(fd/in :x 0 1) (fd/= (fd/nth [5] :x) 5)])))))

  (testing "#16: Sparse domains avoid per-hole clause explosion"
    (let [st1 (fd/stats [(fd/in :x (mapv #(* 100 %) (range 65)))])
          st2 (fd/stats [(fd/in :x (mapv #(* 1000000000 %) (range 65)))])
          st3 (fd/stats [(fd/in :x (mapv #(* 1000000000 %) (range 65)) {:encoding :binary})])]
      (is (= {:direct 1} (:encodings st1)))
      (is (< (:clauses st1) 100))
      (is (= {:direct 1} (:encodings st2)))
      (is (= {:direct+binary 1} (:encodings st3)))
      (is (< (:clauses st3) 5000))
      (is (= {:x 64000000000}
             (fd/solve [(fd/in :x (mapv #(* 1000000000 %) (range 65)) {:encoding :binary})]
                       {:maximize :x})))))

  (testing "#18 & #20: FD option validation and reserved variable keys"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :encoding"
                          (fd/in :x 0 1 {:encoding :wrong})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown fd/in option"
                          (fd/in :x 0 1 {:bogus true})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Conflicting :encoding"
                          (fd/solve [(fd/in :x 0 1 {:encoding :direct})
                                     (fd/in :x 0 1 {:encoding :binary})])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :minimize and :maximize"
                          (fd/solve [(fd/in :x 0 1)] {:minimize :x :maximize :x})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :opt-strategy"
                          (fd/solve [(fd/in :x 0 1)] {:minimize :x :opt-strategy :wrong})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :graph-encoding"
                          (fd/solve [(fd/in :x 0 1)] {:graph-encoding :wrong})))
    (doseq [bad [1 0 -3 true false nil (fd/+ :x 1)]]
      (is (thrown? clojure.lang.ExceptionInfo (fd/in bad 0 1)))
      (is (thrown? clojure.lang.ExceptionInfo (fd/bool bad)))))

  (testing "#21: Domains at and adjacent to Long/MIN_VALUE and Long/MAX_VALUE"
    (doseq [enc [:direct :order :binary]]
      (is (= #{{:x (dec Long/MAX_VALUE)} {:x Long/MAX_VALUE}}
             (set (fd/solutions [(fd/in :x (dec Long/MAX_VALUE) Long/MAX_VALUE {:encoding enc})]))))
      (is (= #{{:x Long/MIN_VALUE} {:x (inc Long/MIN_VALUE)}}
             (set (fd/solutions [(fd/in :x Long/MIN_VALUE (inc Long/MIN_VALUE) {:encoding enc})]))))
      (is (= #{{:x Long/MIN_VALUE} {:x Long/MAX_VALUE}}
             (set (fd/solutions [(fd/in :x #{Long/MIN_VALUE Long/MAX_VALUE} {:encoding enc})])))))
    (is (= {:x Long/MAX_VALUE} (fd/solve [(fd/in :x Long/MIN_VALUE Long/MAX_VALUE)] {:maximize :x})))
    (is (= {:x Long/MIN_VALUE} (fd/solve [(fd/in :x Long/MIN_VALUE Long/MAX_VALUE)] {:minimize :x})))
    (is (nil? (fd/solve [(fd/in :x Long/MAX_VALUE Long/MAX_VALUE) (fd/!= :x Long/MAX_VALUE)])))
    (is (nil? (fd/solve [(fd/in :x Long/MIN_VALUE Long/MIN_VALUE) (fd/!= :x Long/MIN_VALUE)]))))

  (testing "#17: Pure-SAT FD optimization respects :allow-suboptimal? on timeout"
    (let [pigeons 9
          holes 8
          at-least-one (for [p (range pigeons)]
                         (apply OR :esc (for [h (range holes)] [:p p h])))
          at-most-one (for [h (range holes)
                            p1 (range pigeons)
                            p2 (range (inc p1) pigeons)]
                        (OR :esc (! [:p p1 h]) (! [:p p2 h])))]
      (doseq [enc [:binary :order]]
        (let [prob (concat [(fd/in :z 0 1 {:encoding enc})
                            (IFF :esc (fd/= :z 1))]
                           at-least-one
                           at-most-one)
              ta1 (atom false)
              r1 (fd/solve prob {:minimize :z :strategy :positive :timeout-on-conflicts 20 :timeout-atom ta1})
              ta2 (atom false)
              r2 (fd/solve prob {:minimize :z :strategy :positive :timeout-on-conflicts 20
                                 :allow-suboptimal? true :timeout-atom ta2})]
          (is (nil? r1) (str "Expected nil without :allow-suboptimal? for " enc))
          (is (true? @ta1))
          (is (= 1 (:z r2)) (str "Expected incumbent with :allow-suboptimal? for " enc))
          (is (= 1 (:objective (meta r2))))
          (is (false? (:optimal? (meta r2))))
          (is (true? @ta2))))))

  (testing "#25: string->automaton ignores whitespace outside <...> and {...}"
    (let [sols1 (set (fd/solutions [(fd/in-all [:a :b :c] 0 1)
                                    (fd/regular [:a :b :c] "0 1 *")]))
          sols2 (set (fd/solutions [(fd/in-all [:a :b :c] 0 1)
                                    (fd/regular [:a :b :c] "01*")]))
          sols3 (set (fd/solutions [(fd/in-all [:a :b] 0 2)
                                    (fd/regular [:a :b] "[0 1] [ 1 - 2 ]")]))
          sols4 (set (fd/solutions [(fd/in-all [:a :b] 0 2)
                                    (fd/regular [:a :b] "[01][1-2]")]))]
      (is (= sols2 sols1))
      (is (= sols4 sols3))))

  (testing "#29: Skipped guarded PB inequalities reject misplaced declarations/constraints and keep exact keys"
    (let [sols (vec (fd/solutions [(fd/in :x 0 1)
                                   (IMP false (at-least 1 [(fd/= :x 1)]))]))]
      (is (= 2 (count sols)))
      (is (= #{{:x 0} {:x 1}} (set sols))))
    (doseq [bad [(fd/in :z 1 2)
                 (fd/bool :z)
                 (fd/all-different [:x])
                 (fd/table-in [:x] [[0]])
                 (fd/+ :x 1)
                 (bv/= :x 1)]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fd/solve [(fd/in :x 0 1) (IMP false (at-least 1 [bad]))]))
          (str "Expected rejection of misplaced node inside skipped guard: " bad))))

  (testing "#30: rem and mod by +/-1 at Long/MIN_VALUE preserve optimum and operand definedness"
    (let [lo Long/MIN_VALUE]
      (doseq [op [fd/rem fd/mod]
              d [-1 1]]
        (let [m (fd/solve [(fd/in :x lo (inc lo)) (fd/= (op :x d) 0)] {:minimize :x})]
          (is (= {:x lo} m))
          (is (= lo (:objective (meta m))))
          (is (true? (:optimal? (meta m)))))
        (is (= {:x lo} (fd/solve [(fd/in :x lo lo) (fd/= (op :x d) 0)]))))
      ;; Operand definedness preserved even when rem/mod by -1 folds to 0
      (is (= #{{:z 1}}
             (set (fd/solutions [(fd/in :z 0 1) (fd/= (fd/rem (fd/quot 1 :z) -1) 0)]))))
      (is (= #{{:z 1}}
             (set (fd/solutions [(fd/in :z 0 1) (fd/= (fd/mod (fd/quot 1 :z) -1) 0)]))))
      ;; Variable divisor hitting Long/MIN_VALUE / -1 reports clear range error instead of silent drop
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer range"
                            (fd/solve [(fd/in :x lo (inc lo)) (fd/in :y -2 -1) (fd/= (fd/rem :x :y) 0)])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer range"
                            (fd/solve [(fd/in :x lo (inc lo)) (fd/in :y -2 -1) (fd/= (fd/mod :x :y) 0)])))))

  (testing "#31: Implicit Boolean conversion matches explicit fd/bool->int for partial expressions"
    (let [r-quot (fd/= (fd/quot 1 :x) 1)
          r-nth  (fd/= (fd/nth [5] :x) 5)
          xs     [(fd/in :x 0 1)]]
      (doseq [r [r-quot r-nth]]
        ;; Objectives: minimize & maximize agree between implicit r and explicit (fd/bool->int r)
        (doseq [sense [:minimize :maximize]]
          (let [m1 (fd/solve xs {sense r})
                m2 (fd/solve xs {sense (fd/bool->int r)})]
            (is (= m2 m1))
            (is (= (select-keys (meta m2) [:objective :optimal?])
                   (select-keys (meta m1) [:objective :optimal?])))))
        ;; Equality constraints with 0 and 1 agree
        (doseq [target [0 1]]
          (is (= (set (fd/solutions (conj xs (fd/= (fd/bool->int r) target))))
                 (set (fd/solutions (conj xs (fd/= r target))))))
          (is (= (set (fd/solutions (conj xs (fd/= (fd/bool->int (AND false r)) target))))
                 (set (fd/solutions (conj xs (fd/= (AND false r) target))))))))
      ;; Specific values verified
      (is (= #{{:x 0}} (set (fd/solutions [(fd/in :x 0 1) (fd/= r-quot 0)]))))
      (is (= #{{:x 0} {:x 1}} (set (fd/solutions [(fd/in :x 0 1) (fd/= (AND false r-quot) 0)]))))
      ;; Raw arithmetic objective still requires valid operands
      (let [m (fd/solve [(fd/in :x 0 1)] {:minimize (fd/quot 1 :x)})]
        (is (= {:x 1} m))
        (is (= 1 (:objective (meta m)))))))

  (testing "#32: Reified 64-bit comparisons, extreme horizons, and regex class at Long/MAX_VALUE"
    (is (= {:x 0}
           (fd/solve [(fd/in :x Long/MIN_VALUE Long/MAX_VALUE)
                      (OR (fd/>= :x 0))]
                     {:minimize :x})))
    (is (nil? (fd/solve [(fd/in :x 0 1 {:encoding :binary})
                         (OR (fd/< :x Long/MIN_VALUE))])))
    (is (= #{{:x 0} {:x 1}}
           (set (fd/solutions [(fd/in :x 0 1 {:encoding :binary})
                               (OR (fd/>= :x Long/MIN_VALUE))]))))
    (is (nil? (fd/solve [(fd/in :x 0 1 {:encoding :binary})
                         (OR (fd/> :x Long/MAX_VALUE))])))
    (is (= #{{:x 0} {:x 1}}
           (set (fd/solutions [(fd/in :x 0 1 {:encoding :binary})
                               (OR (fd/<= :x Long/MAX_VALUE))]))))
    (is (some? (fd/solve [(fd/cumulative [Long/MIN_VALUE 0] [1 1] [1 1] 1)])))
    (is (some? (fd/solve [(fd/disjunctive [Long/MIN_VALUE 0] [1 1])])))
    (is (some? (fd/solve [(fd/diffn [Long/MIN_VALUE 0 10] [0 0 0] [1 1 1] [1 1 1])])))
    (let [dfa (fd/string->automaton "[<9223372036854775806>-<9223372036854775807>]")
          sols (set (fd/solutions [(fd/in :x (- Long/MAX_VALUE 2) Long/MAX_VALUE)
                                   (fd/regular [:x] dfa)]))]
      (is (= #{{:x (dec Long/MAX_VALUE)} {:x Long/MAX_VALUE}} sols))))

  (testing "#34: Boolean false in objectives and encoding options handled consistently"
    (doseq [sense [:minimize :maximize]]
      (let [m-f  (fd/solve [(fd/in :x 0 1)] {sense false})
            m-bf (fd/solve [(fd/in :x 0 1)] {sense (fd/bool->int false)})
            m-t  (fd/solve [(fd/in :x 0 1)] {sense true})]
        (is (some? m-f))
        (is (= 0 (:objective (meta m-f))))
        (is (true? (:optimal? (meta m-f))))
        (is (= (:objective (meta m-bf)) (:objective (meta m-f))))
        (is (= 1 (:objective (meta m-t))))
        (is (true? (:optimal? (meta m-t))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :encoding"
                          (fd/in :x 0 1 {:encoding false})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :graph-encoding"
                          (fd/solve [(fd/in :x 0 1)] {:graph-encoding false}))))

  (testing "#35: Cross-namespace library records rejected as FD keys; ordinary user records allowed"
    (is (thrown? clojure.lang.ExceptionInfo (fd/in (bv/= :x 1) 1 2)))
    (is (thrown? clojure.lang.ExceptionInfo (fd/bool (bv/= :x 1))))
    (let [k (->CustomFDKey :a)]
      (is (= {k 2} (fd/solve [(fd/in k 1 2)] {:maximize k})))))

  (testing "#37: Graph decision keys validate against booleans, nil, and library records"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid graph node decision variable"
                          (fd/connected [[true :b]] {:spanning true})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid graph node decision variable"
                          (fd/connected [[false :b]] {:spanning true})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid graph node decision variable"
                          (fd/connected [[nil :b]] {:spanning true})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid graph edge decision variable"
                          (fd/connected [[:a :b]] {:spanning true :edge-var-fn (constantly true)})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid graph edge decision variable"
                          (fd/connected [[:a :b]] {:edge-var-fn (constantly (fd/= :x 1))})))
    ;; Wrapping boolean/nil labels with :node-var-fn preserves original labels and valid subgraphs
    (doseq [genc [:eager :lazy]
            lbl [true false nil]]
      (let [c (fd/connected [[lbl :b]] {:spanning true :node-var-fn #(vector :node %)})
            sols (mapv fd/subgraph (fd/solutions [c] {:graph-encoding genc}))]
        (is (= [{:nodes #{lbl :b} :edges [[lbl :b]]}] sols)))))

  (testing "#38: Sparse divisors use actual nonzero candidates instead of hallucinating +/-1"
    (let [n 4000000000
          s1 (set (fd/solutions [(fd/in :x n n) (fd/in :y [(- n) n]) (fd/= (fd/rem :x :y) 0)]))]
      (is (= #{{:x n :y (- n)} {:x n :y n}} s1)))
    (let [lo Long/MIN_VALUE]
      ;; Compare combined sparse domain [-3 3] against union of singletons for rem, quot, and mod
      (doseq [[op ref-fn] [[fd/rem rem] [fd/quot quot] [fd/mod mod]]]
        (let [expected (into #{}
                             (mapcat (fn [yv]
                                       (let [target (ref-fn lo yv)]
                                         (map #(assoc % :r target)
                                              (fd/solutions [(fd/in :x lo lo) (fd/in :y yv yv)
                                                             (fd/= (op :x :y) target)]))))
                                     [-3 3]))
              actual (into #{}
                           (mapcat (fn [target]
                                     (map #(assoc % :r target)
                                          (fd/solutions [(fd/in :x lo lo) (fd/in :y [-3 3])
                                                         (fd/= (op :x :y) target)])))
                                   (distinct (map :r expected))))]
          (is (= expected actual) (str "Mismatch for sparse divisor with " op))))))

  (testing "#39: Skipped guarded PB inequalities validate FD predicate operands without emitting clauses"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :x 0 1) (IMP false (at-least 1 [(fd/= :typo :x)]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :x 0 1) (IMP false (at-least 1 [(fd/member :typo [0 1])]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :x 0 1) (IMP false (at-least 1 [(fd/count [:x :typo] 1 1)]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :x 0 1)
                                     (IMP false (at-least 1 [(fd/= (fd/+ 1 (fd/= :typo 0)) 1)]))])))
    ;; Valid skipped guard with declared bool retains bool var and emits 0 extra PB constraints
    (let [sols (set (fd/solutions [(fd/in :x 0 1) (fd/bool :flag)
                                   (IMP false (at-least 1 [(fd/= (fd/+ :x :flag) 1)]))]))]
      (is (= #{{:x 0 :flag false} {:x 0 :flag true}
               {:x 1 :flag false} {:x 1 :flag true}}
             sols))))

  (testing "#40: Extreme custom :base works cleanly on representable indices or throws ex-info"
    (let [hi Long/MAX_VALUE]
      (is (= {:i hi}
             (fd/solve [(fd/in :i hi hi) (fd/= (fd/nth [5 7] :i {:base hi}) 5)])))
      (is (nil? (fd/solve [(fd/in :i hi hi) (fd/= (fd/nth [5 7] :i {:base hi}) 7)])))
      (is (= {:i hi}
             (fd/solve [(fd/in :i hi hi) (fd/element :i [5 7] 5 {:base hi})])))
      (is (nil? (fd/solve [(fd/in :i hi hi) (fd/element :i [5 7] 7 {:base hi})])))
      ;; Indexing globals that require full index range throw clean ExceptionInfo
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer range"
                            (fd/solve [(fd/in-all [:a :b] 0 1) (fd/= (fd/argmax [:a :b] {:base hi}) hi)])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer range"
                            (fd/solve [(fd/in-all [:a :b] hi hi) (fd/circuit [:a :b] {:base hi})])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer range"
                            (fd/solve [(fd/in-all [:a :b :c :d] hi hi)
                                       (fd/assignment [:a :b] [:c :d] {:base hi})])))
      ;; Invalid non-long :base rejected with ExceptionInfo
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer"
                            (fd/nth [5 7] :i {:base (inc' hi)})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer"
                            (fd/element :i [5 7] 5 {:base false}))))))

(deftest division-product-bounds-test
  (testing "#41: Incompatible quotient and divisor extrema must not overflow the product"
    (let [large 100000000000000
          x 100000]
      (doseq [[op target] [[fd/quot 0] [fd/rem x] [fd/mod x]]
              n [16 17]]
        (let [ys (conj (vec (range 1 n)) large)
              solve-for (fn [ds]
                          (fd/solutions [(fd/in :x x x) (fd/in :y ds)
                                         (fd/= (op :x :y) target)]))]
          (is (= #{{:x x :y large}}
                 (set (mapcat #(solve-for [%]) ys))
                 (set (solve-for ys))))))))
  (testing "A zero divisor remains possible only when the quotient is guarded"
    (let [ys (conj (vec (range 17)) -100000000000000)
          items [(fd/in :y ys)]
          zero-q (fd/= (fd/quot 100000 :y) 0)]
      (is (= #{{:y -100000000000000}} (set (fd/solutions (conj items zero-q)))))
      (is (= #{{:y 0} {:y -100000000000000}}
             (set (fd/solutions (conj items (IMP (fd/!= :y 0) zero-q))))))))
  (testing "Contiguous divisors can also have incompatible extrema"
    (is (= #{{:y 1} {:y 7}}
           (set (fd/solutions [(fd/in :y 1 17) (fd/= (fd/rem Long/MAX_VALUE :y) 0)])))))
  (testing "A large range uses the division bounds before membership narrows the divisor"
    (doseq [[op reference] [[fd/quot quot] [fd/rem rem] [fd/mod mod]]
            x [100000 -100000]]
      (let [ys [-7 0 7]
            target (reference x 7)
            expected (set (for [y ys :when (or (zero? y) (= target (reference x y)))]
                            {:y y}))]
        (is (= expected
               (set (fd/solutions [(fd/in :y -100000000000000 100000000000000)
                                   (fd/member :y ys)
                                   (IMP (fd/!= :y 0) (fd/= (op x :y) target))])))))))
  (testing "Independent multiplication still checks its full range"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"64-bit signed integer range"
                          (fd/solve [(fd/in :x 1 100000) (fd/in :y 1 100000000000000)
                                     (fd/= (fd/* :x :y) 0)])))))

(deftest lazy-circuit-min-base-test
  (testing "#42: Successor offsets are representable even when the base cannot be negated"
    (let [lo Long/MIN_VALUE
          pair [(fd/in-all [:a :b] lo (inc lo)) (fd/circuit [:a :b] {:base lo})]]
      (is (= {:a (inc lo) :b lo} (fd/solve pair {:graph-encoding :lazy})))
      (doseq [[op expected] [[fd/circuit 6] [fd/subcircuit 21]]
              enc [:direct :order :binary]]
        (let [items [(fd/in :a lo (+ lo 3) {:encoding enc})
                     (fd/in-all [:b :c :d] lo (+ lo 3) {:encoding :order})
                     (op [:a :b :c :d] {:base lo})]
              eager (set (fd/solutions items {:graph-encoding :eager}))
              lazy-sols (vec (take (inc expected) (fd/solutions items {:graph-encoding :lazy})))]
          (is (= expected (count eager) (count lazy-sols)))
          (is (= eager (set lazy-sols))))))))

(deftest isolated-node-inits-test
  (testing "#43: Export isolated nil and false labels without dropping or duplicating nodes"
    (let [opts {:spanning true :node-var-fn #(vector :node %)}]
      (doseq [label [nil false]]
        (let [c (fd/connected [label] opts)
              sol (fd/solve [c])]
          (is (= [label] (fd/subgraph-inits sol) (fd/subgraph-inits c sol)))
          (is (= (fd/subgraph sol)
                 (fd/subgraph (fd/solve [(fd/connected (fd/subgraph-inits sol) opts)]))))))
      (let [c (fd/connected [[nil :b]] opts)
            sol (fd/solve [c])]
        (is (= [[nil :b]] (fd/subgraph-inits sol) (fd/subgraph-inits c sol)))))))

(deftest singleton-argmin-argmax-test
  (doseq [arg [fd/argmin fd/argmax]]
    (testing "A singleton has a known index, but its operand must still be defined"
      (let [domain (fd/in :x 0 1)]
        (doseq [expr [(fd/quot 1 :x)
                      (fd/nth [5] (fd/- 1 :x))
                      (fd/+ 1 (fd/rem 2 :x))]]
          (let [at-base (fd/= (arg [expr] {:base 1}) 1)]
            (is (= #{{:x 1}} (set (fd/solutions [domain at-base]))))
            (is (= #{{:x 0}} (set (fd/solutions [domain (NOT at-base)]))))
            (is (= #{{:x 0} {:x 1}}
                   (set (fd/solutions [domain (IMP (fd/!= :x 0) at-base)]))))))
        (let [sols (vec (fd/solutions [domain] {:minimize (arg [(fd/quot 1 :x)])}))]
          (is (= [{:x 1}] sols))
          (is (= 0 (:objective (meta (first sols))))))))
    (testing "Boolean variables in a folded operand remain visible"
      (is (= #{{:flag true} {:flag false}}
             (set (fd/solutions [(fd/= (arg [(fd/bool->int :flag)]) 0)])))))
    (testing "A total singleton product needs no multiplier"
      (let [vars [(fd/in-all [:x :y] 0 255)]
            model (conj vars (fd/= (arg [(fd/* :x :y)]) 0))
            size #(select-keys (fd/stats %) [:sat-vars :aux-fd-vars :total-constraints])]
        (is (= (size vars) (size model)))))))

(deftest acyclic-auto-threshold-test
  (testing "fd/acyclic :auto selects :eager for n <= 128 and :lazy for n > 128, with explicit overrides"
    (let [small-edges (for [i (range 19)] [i (inc i)])
          c-small (fd/acyclic small-edges)
          R 12 C 15 ;; 180 nodes > 128
          grid-edges (concat (for [r (range R) c (range (dec C))] [[r c] [r (inc c)]])
                             (for [r (range (dec R)) c (range C)] [[r c] [(inc r) c]]))
          c-grid (fd/acyclic grid-edges)
          st-small-auto (fd/stats [c-small])
          st-grid-auto (fd/stats [c-grid])
          st-grid-eager (fd/stats [c-grid] {:graph-encoding :eager})]
      (is (nil? (:lazy-graphs st-small-auto)))
      (is (= 1 (:lazy-graphs st-grid-auto)))
      (is (= :sat (:solver st-grid-auto)))
      (is (nil? (:lazy-graphs st-grid-eager))))))

(deftest singleton-const-folding-test
  (testing "Inequalities and arithmetic against singleton-domain (:const) FD vars stay pure :sat with 0 PB"
    (let [model [(fd/in-all [:x :y :z] 1 5)
                 (fd/= :y 4)
                 (fd/< :x :y)
                 (fd/< :z :x)]
          st (fd/stats model)
          sols (set (fd/solutions model))]
      (is (= :sat (:solver st)))
      (is (zero? (:pb-constraints st)))
      (is (= #{{:x 2 :y 4 :z 1}
               {:x 3 :y 4 :z 1}
               {:x 3 :y 4 :z 2}}
             sols))))
  (testing "Constraint order does not matter when a variable is tightened to a singleton"
    (let [model [(fd/in-all [:x :y] 1 5)
                 (fd/< :x :y)
                 (fd/= :y 3)]
          st (fd/stats model)
          sols (set (fd/solutions model))]
      (is (= :sat (:solver st)))
      (is (zero? (:pb-constraints st)))
      (is (= #{{:x 1 :y 3} {:x 2 :y 3}} sols))))
  (testing "Multiplying by a singleton-domain FD var stays linear (0 aux FD vars)"
    (let [model [(fd/in :a 3 3)
                 (fd/in :x 1 4)
                 (fd/= (fd/* :a :x) 9)]
          st (fd/stats model)]
      (is (zero? (:aux-fd-vars st)))
      (is (= [{:a 3 :x 3}] (vec (fd/solutions model)))))))

(deftest abs-const-relation-rewrite-test
  (testing "|x - y| <op> k and k <op> |x - y| rewrite cleanly with 0 aux FD vars across all operators and k signs"
    (let [ops [[fd/= =] [fd/!= not=] [fd/< <] [fd/<= <=] [fd/> >] [fd/>= >=]]]
      (doseq [[fd-op clj-op] ops
              k [-1 0 1 2]]
        (let [m-fwd [(fd/in-all [:x :y] 1 4)
                     (fd-op (fd/abs (fd/- :x :y)) k)]
              m-rev [(fd/in-all [:x :y] 1 4)
                     (fd-op k (fd/abs (fd/- :x :y)))]
              expected-fwd (set (for [x (range 1 5) y (range 1 5)
                                      :when (clj-op (Math/abs (- x y)) k)]
                                  {:x x :y y}))
              expected-rev (set (for [x (range 1 5) y (range 1 5)
                                      :when (clj-op k (Math/abs (- x y)))]
                                  {:x x :y y}))]
          (is (= 0 (:aux-fd-vars (fd/stats m-fwd))) (str "fwd aux-fd-vars for k=" k))
          (is (= 0 (:aux-fd-vars (fd/stats m-rev))) (str "rev aux-fd-vars for k=" k))
          (is (= expected-fwd (set (fd/solutions m-fwd))))
          (is (= expected-rev (set (fd/solutions m-rev))))))))
  (testing "Non-consecutive (fd/!= (fd/abs (fd/- :x :y)) 1) compiles to pure :sat with 0 PB constraints"
    (let [model [(fd/in-all [:x :y] 1 9)
                 (fd/!= (fd/abs (fd/- :x :y)) 1)]
          st (fd/stats model)]
      (is (= :sat (:solver st)))
      (is (zero? (:aux-fd-vars st)))
      (is (zero? (:pb-constraints st)))))
  (testing "Reified/negated |x - y| <op> k preserves exact semantics including partial quot definedness"
    (let [m-neg [(fd/in-all [:x :y] 1 4)
                 (NOT (fd/!= (fd/abs (fd/- :x :y)) 1))]
          expected (set (for [x (range 1 5) y (range 1 5)
                              :when (= 1 (Math/abs (- x y)))]
                          {:x x :y y}))]
      (is (= 0 (:aux-fd-vars (fd/stats m-neg))))
      (is (= expected (set (fd/solutions m-neg)))))
    ;; Partial quot inside negated |quot| != -1: x=0 must make (quot 2 x) undefined -> atomic rel false -> NOT true!
    (let [domain (fd/in :x 0 2)
          rel    (fd/!= (fd/abs (fd/quot 2 :x)) -1)]
      (is (= #{{:x 1} {:x 2}} (set (fd/solutions [domain rel]))))
      (is (= #{{:x 0}} (set (fd/solutions [domain (NOT rel)])))))))

(deftest two-direct-vars-reify-test
  (testing "Reified = and != on two direct-encoded vars emit 0 PB constraints across :pos, :neg, and :both polarities"
    ;; :pos polarity (OR of != and OR of shifted =)
    (let [m-or-ne [(fd/in-all [:x :y] 0 1)
                   (fd/bool :b)
                   (OR :b (fd/!= :x :y))]
          st (fd/stats m-or-ne)]
      (is (= :sat (:solver st)))
      (is (zero? (:pb-constraints st)))
      (is (= (set (for [x [0 1] y [0 1] b [true false]
                        :when (or b (not= x y))]
                    {:x x :y y :b b}))
             (set (fd/solutions m-or-ne)))))
    ;; :both polarity (IFF with shifted equality and shifted disequality)
    (doseq [[fd-op clj-op] [[fd/= =] [fd/!= not=]]
            shift [-2 -1 0 1 2]]
      (let [m [(fd/in :x 1 4)
               (fd/in :y 1 4)
               (fd/bool :flag)
               (IFF :flag (fd-op (fd/+ :x shift) :y))]
            st (fd/stats m)
            expected (set (for [x (range 1 5) y (range 1 5)]
                            {:x x :y y :flag (clj-op (+ x shift) y)}))]
        (is (= :sat (:solver st)))
        (is (zero? (:pb-constraints st)))
        (is (= expected (set (fd/solutions m))))))
    ;; Disjoint shifted domains (always false for =, always true for !=)
    (let [m-disj [(fd/in :x 1 3)
                  (fd/in :y 10 12)
                  (fd/bool :eq)
                  (fd/bool :ne)
                  (IFF :eq (fd/= :x :y))
                  (IFF :ne (fd/!= :x :y))]
          st (fd/stats m-disj)]
      (is (= :sat (:solver st)))
      (is (zero? (:pb-constraints st)))
      (is (= (set (for [x (range 1 4) y (range 10 13)]
                    {:x x :y y :eq false :ne true}))
             (set (fd/solutions m-disj)))))))

(deftest non-spanning-hcp-path-pure-sat-test
  (testing "Non-spanning undirected fd/hcp and fd/path stay pure :sat (0 PB constraints) for low- and high-degree graphs"
    ;; Low-degree 3x3 grid (degree <= 4)
    (let [grid-edges (concat (for [r (range 3) c (range 2)] [[r c] [r (inc c)]])
                             (for [r (range 2) c (range 3)] [[r c] [(inc r) c]]))
          c-hcp  (fd/hcp grid-edges)
          c-path (fd/path grid-edges [0 0] [2 2])
          st-hcp  (fd/stats [c-hcp (at-least 1 (fd/edge-vars c-hcp))])
          st-path (fd/stats [c-path])]
      (is (= :sat (:solver st-hcp)))
      (is (zero? (:pb-constraints st-hcp)))
      (is (= :sat (:solver st-path)))
      (is (zero? (:pb-constraints st-path)))
      ;; Sanity check exact cycle count on 3x3 grid: 13 simple cycles
      (is (= 13 (count (fd/solutions [c-hcp (at-least 1 (fd/edge-vars c-hcp))]))))
      ;; Sanity check exact simple path count from (0,0) to (2,2) on 3x3 grid: 12 paths
      (is (= 12 (count (fd/solutions [c-path])))))
    ;; High-degree K_7 (degree 6 > 5) exercises the cardinality-guard branch
    (let [k7-edges (for [i (range 7) j (range (inc i) 7)] [i j])
          c-k7     (fd/hcp k7-edges)
          st-k7    (fd/stats [c-k7 (at-least 1 (fd/edge-vars c-k7))])]
      (is (= :sat (:solver st-k7)))
      (is (zero? (:pb-constraints st-k7)))
      (is (some? (fd/solve [c-k7 (at-least 5 (fd/node-vars c-k7))]))))))

(deftest unit-order-2var-and-3var-pure-sat-test
  (testing "2-variable same-sign order inequalities & equalities stay pure :sat (0 PB) on contiguous and sparse domains"
    (doseq [[dom-x dom-y] [[[1 4] [1 4]]
                           [[0 3 6] [1 4 8]]]]
      (let [xs (if (= 2 (count dom-x)) (range (first dom-x) (inc (second dom-x))) dom-x)
            ys (if (= 2 (count dom-y)) (range (first dom-y) (inc (second dom-y))) dom-y)
            decl-x (if (= 2 (count dom-x)) (fd/in :x (first dom-x) (second dom-x)) (fd/in :x dom-x))
            decl-y (if (= 2 (count dom-y)) (fd/in :y (first dom-y) (second dom-y)) (fd/in :y dom-y))]
        (doseq [[fd-op clj-op bound] [[fd/<= <= 5] [fd/< < 5] [fd/>= >= 5] [fd/> > 5] [fd/= = 5]]]
          (let [dx (if (= fd-op fd/=)
                     (if (= 2 (count dom-x)) (fd/in :x (first dom-x) (second dom-x) {:encoding :order}) (fd/in :x dom-x {:encoding :order}))
                     decl-x)
                dy (if (= fd-op fd/=)
                     (if (= 2 (count dom-y)) (fd/in :y (first dom-y) (second dom-y) {:encoding :order}) (fd/in :y dom-y {:encoding :order}))
                     decl-y)
                m [dx dy (fd-op (fd/+ :x :y) bound)]
                st (fd/stats m)
                expected (set (for [x xs y ys :when (clj-op (+ x y) bound)]
                                {:x x :y y}))]
            (is (= :sat (:solver st)))
            (is (zero? (:pb-constraints st)))
            (is (= expected (set (fd/solutions m))))))
        ;; Reified (IFF, :both polarity) for all 4 inequalities
        (doseq [[fd-op clj-op bound] [[fd/<= <= 5] [fd/< < 5] [fd/>= >= 5] [fd/> > 5]]]
          (let [m [decl-x decl-y (fd/bool :f) (IFF :f (fd-op (fd/+ :x :y) bound))]
                st (fd/stats m)
                expected (set (for [x xs y ys]
                                {:x x :y y :f (clj-op (+ x y) bound)}))]
            (is (= :sat (:solver st)))
            (is (zero? (:pb-constraints st)))
            (is (= expected (set (fd/solutions m)))))))))

  (testing "3-variable small-domain order inequalities (x + d <= y, x + y + z <= k, IFF, guarded IMP) stay pure :sat"
    ;; Exhaustive check on contiguous and sparse domains across top-level, IFF, and guarded IMP
    (doseq [[dom-x dom-d dom-y] [[[0 3] [1 3] [0 4]]
                                 [[0 2 5] [1 4] [1 3 6]]]]
      (let [xs (if (= 2 (count dom-x)) (range (first dom-x) (inc (second dom-x))) dom-x)
            ds (if (= 2 (count dom-d)) (range (first dom-d) (inc (second dom-d))) dom-d)
            ys (if (= 2 (count dom-y)) (range (first dom-y) (inc (second dom-y))) dom-y)
            decl-x (if (= 2 (count dom-x)) (fd/in :x (first dom-x) (second dom-x)) (fd/in :x dom-x))
            decl-d (if (= 2 (count dom-d)) (fd/in :d (first dom-d) (second dom-d)) (fd/in :d dom-d))
            decl-y (if (= 2 (count dom-y)) (fd/in :y (first dom-y) (second dom-y)) (fd/in :y dom-y))]
        ;; Top-level x + d <op> y
        (doseq [[fd-op clj-op] [[fd/<= <=] [fd/< <] [fd/>= >=] [fd/> >]]]
          (let [m [decl-x decl-d decl-y (fd-op (fd/+ :x :d) :y)]
                st (fd/stats m)
                expected (set (for [x xs d ds y ys :when (clj-op (+ x d) y)]
                                {:x x :d d :y y}))]
            (is (= :sat (:solver st)))
            (is (zero? (:pb-constraints st)))
            (is (= expected (set (fd/solutions m))))))
        ;; Reified IFF (both polarities) on x + d <= y and x + d + y <= 6
        (let [m-diff [decl-x decl-d decl-y (fd/bool :f) (IFF :f (fd/<= (fd/+ :x :d) :y))]
              st-diff (fd/stats m-diff)
              exp-diff (set (for [x xs d ds y ys]
                              {:x x :d d :y y :f (<= (+ x d) y)}))
              m-sum [decl-x decl-d decl-y (fd/bool :f) (IFF :f (fd/<= (fd/+ :x :d :y) 6))]
              st-sum (fd/stats m-sum)
              exp-sum (set (for [x xs d ds y ys]
                             {:x x :d d :y y :f (<= (+ x d y) 6)}))]
          (is (= :sat (:solver st-diff)))
          (is (zero? (:pb-constraints st-diff)))
          (is (= exp-diff (set (fd/solutions m-diff))))
          (is (= :sat (:solver st-sum)))
          (is (zero? (:pb-constraints st-sum)))
          (is (= exp-sum (set (fd/solutions m-sum)))))
        ;; Zero-Tseitin guarded IMP with both positive and negated 3-var inequality
        (let [m-imp [decl-x decl-d decl-y (fd/bool :p) (IMP :p (fd/<= (fd/+ :x :d) :y))]
              st-imp (fd/stats m-imp)
              expected-vars (+ (dec (count xs)) (dec (count ds)) (dec (count ys)) 1)
              exp-imp (set (for [x xs d ds y ys p [false true]
                                 :when (or (not p) (<= (+ x d) y))]
                             {:x x :d d :y y :p p}))
              m-neg [decl-x decl-d decl-y (fd/bool :p) (IMP :p (NOT (fd/<= (fd/+ :x :d) :y)))]
              st-neg (fd/stats m-neg)
              exp-neg (set (for [x xs d ds y ys p [false true]
                                 :when (or (not p) (not (<= (+ x d) y)))]
                             {:x x :d d :y y :p p}))]
          (is (= :sat (:solver st-imp)))
          (is (zero? (:pb-constraints st-imp)))
          (is (= expected-vars (:sat-vars st-imp)))
          (is (= exp-imp (set (fd/solutions m-imp))))
          (is (= :sat (:solver st-neg)))
          (is (zero? (:pb-constraints st-neg)))
          (is (= expected-vars (:sat-vars st-neg)))
          (is (= exp-neg (set (fd/solutions m-neg))))))))

  (testing "Variable-size fd/diffn and variable-duration fd/disjunctive compile to pure :sat (0 PB)"
    (let [m-diffn [(fd/in-all [:x1 :x2 :y1 :y2] 0 3)
                   (fd/in-all [:w1 :w2 :h1 :h2] 1 2)
                   (fd/<= (fd/+ :x1 :w1) 4)
                   (fd/<= (fd/+ :x2 :w2) 4)
                   (fd/<= (fd/+ :y1 :h1) 4)
                   (fd/<= (fd/+ :y2 :h2) 4)
                   (fd/diffn [[:x1 :y1 :w1 :h1]
                              [:x2 :y2 :w2 :h2]])]
          st-diffn (fd/stats m-diffn)
          sol-diffn (fd/solve m-diffn)
          m-disj [(fd/in-all [:s1 :s2 :s3] 0 5)
                  (fd/in-all [:d1 :d2 :d3] 1 2)
                  (fd/<= (fd/+ :s1 :d1) 6)
                  (fd/<= (fd/+ :s2 :d2) 6)
                  (fd/<= (fd/+ :s3 :d3) 6)
                  (fd/disjunctive [:s1 :s2 :s3] [:d1 :d2 :d3])]
          st-disj (fd/stats m-disj)
          sol-disj (fd/solve m-disj)]
      (is (= :sat (:solver st-diffn)))
      (is (zero? (:pb-constraints st-diffn)))
      (is (some? sol-diffn))
      (is (= :sat (:solver st-disj)))
      (is (zero? (:pb-constraints st-disj)))
      (is (some? sol-disj)))))

(deftest fd-distinct-by-test
  (testing "Each group contributes one complete solution across all FD encodings"
    (doseq [encoding [:direct :order :binary]]
      (let [cell [:cell 0 1]
            model [(fd/in cell [-3 2 7] {:encoding encoding})
                   (fd/in :helper 1 2) (fd/bool :flag)
                   (IMP :flag (fd/> cell 0))]
            all (set (fd/solutions model))]
        (is (= all (set (fd/solutions model {:distinct-by nil}))))
        (doseq [ks [[cell] [cell cell] #{:flag} [cell :flag] []]]
          (let [group-key #(select-keys % ks)
                groups (set (map group-key all))
                sols (vec (fd/solutions model {:distinct-by ks}))]
            (is (= (count groups) (count sols)))
            (is (= groups (set (map group-key sols))))
            (is (every? all sols))
            (is (every? #(:solver (meta %)) sols)))))))
  (testing "The maximum is global, and ties are blocked from the first model onward"
    (let [model [(fd/in :x 0 2) (fd/in :score 0 2 {:encoding :order})
                 (fd/bool :helper) (fd/<= :score (fd/+ :x 1))]]
      (doseq [strategy [:auto :linear :binary]]
        (let [sols (vec (fd/solutions model {:maximize :score :opt-strategy strategy
                                             :distinct-by [:x]}))]
          (is (= [1 2] (sort (map :x sols))))
          (is (every? #(and (boolean? (:helper %)) (= 2 (:score %) (:objective (meta %)))
                            (:optimal? (meta %))) sols))))
      (is (= [2] (map :score (fd/solutions model {:maximize :score :distinct-by []}))))))
  (testing "Fixed keys and contradictions"
    (is (= 1 (count (fd/solutions [(fd/in :x 3 3) (fd/bool :b)] {:distinct-by [:x]}))))
    (is (empty? (fd/solutions [(fd/in :x 1 0)] {:distinct-by [:x]})))
    (is (empty? (fd/solutions [false] {:distinct-by []})))
    (doseq [model [[(fd/bool :known)] [(fd/in :known 1 0)]]]
      (is (= :missing (try (fd/solutions model {:distinct-by [:missing]})
                           (catch clojure.lang.ExceptionInfo e (:key (ex-data e)))))))
    (doseq [invalid [:x false {:x true}]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"distinct-by"
                            (fd/solutions [(fd/bool :x)] {:distinct-by invalid})))))
  (testing "Graph metadata and all decision keys survive grouping"
    (let [g (fd/tree [[:a :b] [:b :c] [:a :c]] {:spanning true})]
      (doseq [mode [:eager :lazy]]
        (let [sols (vec (fd/solutions [g] {:distinct-by [[:a :b]] :graph-encoding mode}))]
          (is (= #{true false} (set (map #(get % [:a :b]) sols))))
          (is (= 2 (count sols)))
          (doseq [sol sols]
            (is (= 2 (count (:edges (fd/subgraph sol)))))
            (is (= (fd/subgraph g sol) (fd/subgraph sol))))))))
  (testing "One incremental solver decodes two representatives despite 20 free helpers"
    (let [starts (atom 0) decoded (atom 0)
          decode @#'fd/decode-solution-map
          model [(fd/bool :pick) (fd/bool-all (map #(vector :helper %) (range 20)))]
          opts {:distinct-by [:pick]
                :solver-fn #(do (swap! starts inc) (org.sat4j.minisat.SolverFactory/newDefault))}]
      (with-redefs-fn {#'fd/decode-solution-map
                       (fn [compiled m] (swap! decoded inc) (decode compiled m))}
        (fn []
          (let [sols (fd/solutions model opts)]
            (is (zero? @decoded))
            (is (= #{true false} (set (map :pick sols))))
            (is (= [21 21] (map count sols)))
            (is (= 2 @decoded))
            (is (= 1 @starts))))))))

(deftest fd-if-else-test
  (let [n (fd/in :n 0 2)
        q (fd/quot 12 :n)
        zero (fd/= :n 0)
        cost (fd/if-else zero 0 q)
        costs (fn [expr]
                (set (fd/solutions [n (fd/in :cost 0 12) (fd/= :cost expr)])))]
    (testing "Only the selected branch must be defined"
      (is (= #{{:n 0 :cost 0} {:n 1 :cost 12} {:n 2 :cost 6}}
             (costs cost) (costs (fd/if-else (NOT zero) q 0))))
      (is (= #{{:n 1 :cost 5} {:n 2 :cost 5}}
             (costs (fd/if-else zero q 5))))
      (is (= #{{:n 0} {:n 2}} (set (fd/solutions [n (fd/all-different [cost 12])]))))
      (is (= #{{:n 0} {:n 1} {:n 2}}
             (set (fd/solutions [n (fd/= (fd/+ cost 1) (fd/if-else zero 1 (fd/+ q 1)))])))))
    (testing "A false atomic test includes the case where its quotient is undefined"
      (is (= #{{:n 0 :cost 3} {:n 1 :cost 3} {:n 2 :cost 4}}
             (costs (fd/if-else (fd/= q 6) 4 3))
             (costs (fd/if-else (exactly 1 [(fd/= q 6) false]) 4 3)))))
    (testing "Two distant constants need only a two-value domain"
      (is (= #{{:pick true :x Long/MIN_VALUE} {:pick false :x Long/MAX_VALUE}}
             (set (fd/solutions [(fd/in :x [Long/MIN_VALUE Long/MAX_VALUE])
                                 (fd/= :x (fd/if-else :pick Long/MIN_VALUE Long/MAX_VALUE))])))))
    (testing "Undefined selected branches make reified relations false"
      (let [expr (fd/if-else :pick q 6)
            rel (fd/= expr 6)
            yes #{{:n 0 :pick false} {:n 1 :pick false} {:n 2 :pick false}
                  {:n 2 :pick true}}
            no #{{:n 0 :pick true} {:n 1 :pick true}}]
        (is (= yes (set (fd/solutions [n rel]))))
        (is (= no (set (fd/solutions [n (NOT rel)]))))
        (is (= (set (concat (map #(assoc % :guard true) yes)
                            (map #(assoc % :guard false) (concat yes no))))
               (set (fd/solutions [n (IMP :guard rel)]))))
        (is (= #{{:n 0 :pick true}}
               (set (fd/solutions [n (NOT (fd/= (fd/argmin [expr]) 0))]))))))
    (testing "Sharing a partial expression preserves each use's guard"
      (let [rel (fd/= (fd/if-else :pick q 0) 0)
            other (NOT (fd/= q 6))]
        (doseq [model [[n rel other] [n other rel]]]
          (is (= #{{:n 0 :pick false} {:n 1 :pick false}} (set (fd/solutions model)))))))
    (testing "An inactive lookup, power or division does not restrict the model"
      (doseq [bad [(fd/nth [:n] 1) (fd/pow :n -1) (fd/quot :n 0)]]
        (is (= #{{:n 0 :pick false} {:n 1 :pick false} {:n 2 :pick false}}
               (set (fd/solutions [n (fd/= (fd/if-else :pick bad :n) :n)]))))))
    (testing "Nested objectives with a shared test agree with exhaustive evaluation"
      (let [test (AND :on (fd/> :n 0))
            objective (fd/+ (fd/if-else test q (fd/if-else :on 3 -1))
                            (fd/if-else test :n 2))
            by-score (group-by (fn [{:keys [n on]}]
                                 (if (and on (pos? n)) (+ (quot 12 n) n) (+ (if on 3 -1) 2)))
                               (for [n (range 3) on [true false]] {:n n :on on}))]
        (doseq [[sense best] [[:minimize min] [:maximize max]]]
          (let [opt (apply best (keys by-score))
                sols (vec (fd/solutions [n] {sense objective}))]
            (is (= (set (get by-score opt)) (set sols)))
            (is (every? #(= opt (:objective (meta %))) sols)))))
      (is (= #{{:n 1} {:n 2}}
             (set (fd/solutions [n] {:minimize (fd/if-else zero q 4)}))))
      (is (= #{{:pick true} {:pick false}}
             (set (fd/solutions [] {:maximize (fd/if-else :pick 5 5)}))))
      (is (= [0 2] (sort (map :n (fd/solutions [n (fd/bool :extra)]
                                               {:maximize (fd/if-else (fd/member :n [0 2]) 1 0)
                                                :distinct-by [:n]}))))))
    (testing "Constant tests fold after validation"
      (is (= (costs :n) (costs (fd/if-else true :n (fd/quot 12 0)))
             (costs (fd/if-else false (fd/nth [] :n) :n))))
      (is (zero? (:aux-fd-vars (fd/stats [n (fd/= (fd/if-else true :n q) 1)]))))
      (doseq [bad [:missing (fd/= :missing 1) (fd/* :n :missing)]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                              (fd/solve [n (fd/= (fd/if-else true :n bad) 1)]))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                            (fd/solve [n (fd/= (fd/argmin [(fd/if-else true :missing 1)]) 0)])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-reifiable"
                            (fd/solve [n (fd/= (fd/if-else false (fd/lex< [:n] [1]) 2) 2)])))
      (doseq [test [nil (fd/+ :n 1) (fd/in :x 1 2) (fd/all-different [:n 2])]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fd/if-else"
                              (fd/solve [n (fd/= (fd/if-else test 0 1) 1)]))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Boolean constraint"
                            (fd/solve [n (NOT (fd/if-else true 1 2))]))))))

(deftest nvalue-and-count-expression-test
  (testing "Predicates and diagnostic-form distinguish expression vs constraint arities"
    (is (fd/fd-expr? (fd/nvalue [:a :b])))
    (is (not (fd/fd-constraint? (fd/nvalue [:a :b]))))
    (is (fd/fd-constraint? (fd/nvalue [:a :b] :k)))
    (is (not (fd/fd-expr? (fd/nvalue [:a :b] :k))))
    (is (fd/fd-expr? (fd/count [:a :b] 1)))
    (is (not (fd/fd-constraint? (fd/count [:a :b] 1))))
    (is (fd/fd-constraint? (fd/count [:a :b] 1 :c)))
    (is (not (fd/fd-expr? (fd/count [:a :b] 1 :c))))
    (is (= '(fd/nvalue [:a :b]) (rolling-stones.sat/diagnostic-form (fd/nvalue [:a :b]))))
    (is (= '(fd/count [:a :b] 1) (rolling-stones.sat/diagnostic-form (fd/count [:a :b] 1)))))

  (testing "(fd/nvalue exprs) equality, inequalities, pure :sat, and direct optimization"
    ;; Exhaustive equality matches relational form and stays pure :sat
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                   (fd/in :n 1 3)
                                   (fd/= (fd/nvalue [:a :b :c]) :n)]))
          exp (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                          {:a a :b b :c c :n (count (set [a b c]))}))]
      (is (= 27 (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Inequalities (native cardinality on indicator Booleans)
    (let [le2 (set (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                  (fd/<= (fd/nvalue [:a :b :c]) 2)]))
          exp-le2 (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]
                                  :when (<= (count (set [a b c])) 2)]
                              {:a a :b b :c c}))]
      (is (= exp-le2 le2)))

    ;; Direct :minimize without introducing a :k variable (K3 + leaf => chromatic number = 3)
    (let [sol (fd/solve [(fd/in-all [:c0 :c1 :c2 :c3] 1 4)
                         (fd/!= :c0 :c1) (fd/!= :c1 :c2) (fd/!= :c0 :c2)
                         (fd/!= :c2 :c3)]
                        {:minimize (fd/nvalue [:c0 :c1 :c2 :c3])})]
      (is (= 3 (count (set (vals sol)))))
      (is (= 3 (:objective (meta sol))))
      (is (true? (:optimal? (meta sol)))))

    ;; Direct :maximize on 3 vars in 1..4
    (let [sol (fd/solve [(fd/in-all [:a :b :c] 1 4)]
                        {:maximize (fd/nvalue [:a :b :c])})]
      (is (= 3 (count (set (vals sol)))))
      (is (= 3 (:objective (meta sol)))))

    ;; Large domain (> 256) triggers O(k^2) first-occurrence encoding in expression form
    (let [sol (fd/solve [(fd/in-all [:x :y :z] 0 1000)
                         (fd/= :x 500)
                         (fd/= :y 500)
                         (fd/> :z 600)
                         (fd/= (fd/nvalue [:x :y :z]) 2)])]
      (is (= 500 (:x sol) (:y sol)))
      (is (> (:z sol) 600))))

  (testing "(fd/nvalue exprs) arithmetic composition, reification, guarded partial exprs, edge cases"
    ;; Arithmetic composition + CSE
    (let [sols (set (fd/solutions [(fd/in-all [:a :b :c :d] 1 2)
                                   (fd/= (fd/+ (fd/nvalue [:a :b]) (fd/nvalue [:c :d])) 3)]))
          exp (into #{} (for [a [1 2] b [1 2] c [1 2] d [1 2]
                              :when (= 3 (+ (count (set [a b])) (count (set [c d]))))]
                          {:a a :b b :c c :d d}))]
      (is (= exp sols)))

    ;; Reified inside IFF
    (let [sols (set (fd/solutions [(fd/in-all [:a :b :c] 1 2)
                                   (IFF :all-same (fd/= (fd/nvalue [:a :b :c]) 1))]))
          exp (into #{} (for [a [1 2] b [1 2] c [1 2]]
                          {:a a :b b :c c :all-same (= 1 (count (set [a b c])))}))]
      (is (= exp sols)))

    ;; Guarded partial expression preserves definedness under IMP
    (let [sols (set (fd/solutions [(fd/in :x 6 6)
                                   (fd/in :y 0 2)
                                   (fd/in :z 3 3)
                                   (IMP :flag (fd/= (fd/nvalue [(fd/quot :x :y) :z]) 2))]))
          exp (into #{} (for [y [0 1 2] flag [false true]
                              :when (or (not flag)
                                        (and (not= y 0) (= 2 (count (set [(quot 6 y) 3])))))]
                          {:x 6 :y y :z 3 :flag flag}))]
      (is (= exp sols)))

    ;; Empty, singleton, constant vectors, and constant objective
    (is (= {:n 0} (fd/solve [(fd/in :n 0 3) (fd/= (fd/nvalue []) :n)])))
    (is (= {:a 2 :n 1} (fd/solve [(fd/in :a 2 2) (fd/in :n 0 3) (fd/= (fd/nvalue [:a]) :n)])))
    (is (= {:n 2} (fd/solve [(fd/in :n 0 3) (fd/= (fd/nvalue [2 2 5]) :n)])))
    (let [sol (fd/solve [(fd/in :a 1 2)] {:minimize (fd/nvalue [:a])})]
      (is (= 1 (:objective (meta sol)))))

    ;; Bare expression in Boolean position & undeclared vars rejected
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Boolean constraint"
                          (fd/solve [(fd/in-all [:a :b] 1 3) (fd/nvalue [:a :b])])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Boolean constraint"
                          (fd/solve [(fd/in-all [:a :b] 1 3) (AND (fd/nvalue [:a :b]) true)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :a 1 3) (fd/= (fd/nvalue [:typo]) 1)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :a 1 3) (fd/= (fd/nvalue [:a :typo]) 1)]))))

  (testing "(fd/count exprs val) equality, inequalities, pure :sat, optimization, reification"
    ;; Exhaustive equality matches relational form and stays pure :sat
    (let [sols (vec (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                   (fd/in :n 0 3)
                                   (fd/= (fd/count [:a :b :c] 2) :n)]))
          exp (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                          {:a a :b b :c c :n (count (filter #(= 2 %) [a b c]))}))]
      (is (= 27 (count sols)))
      (is (= exp (set sols)))
      (is (= :sat (:solver (meta (first sols))))))

    ;; Variable val + inequality
    (let [sols (set (fd/solutions [(fd/in-all [:a :b :c] 1 2)
                                   (fd/in :v 1 2)
                                   (fd/>= (fd/count [:a :b :c] :v) 2)]))
          exp (into #{} (for [a [1 2] b [1 2] c [1 2] v [1 2]
                              :when (>= (count (filter #(= v %) [a b c])) 2)]
                          {:a a :b b :c c :v v}))]
      (is (= exp sols)))

    ;; Direct :minimize and :maximize on fd/count
    (let [sol-min (fd/solve [(fd/in-all [:a :b :c :d] 1 3)
                             (fd/>= (fd/+ :a :b :c :d) 5)
                             (fd/<= (fd/+ :a :b :c :d) 6)]
                            {:minimize (fd/count [:a :b :c :d] 1)})
          sol-max (fd/solve [(fd/in-all [:a :b :c] 1 3)
                             (fd/<= (fd/+ :a :b :c) 7)
                             (fd/>= (fd/+ :a :b :c) 5)]
                            {:maximize (fd/count [:a :b :c] 1)})]
      ;; Sum in 5..6 with 4 vars in 1..3: can avoid 1 completely? Min without 1 is 2+2+2+2=8 > 6!
      ;; With one 1: 1+2+2+2=7 > 6! With two 1s: 1+1+2+2=6! So min count of 1 is 2.
      (is (= 2 (:objective (meta sol-min))))
      (is (= 2 (count (filter #(= 1 %) (vals sol-min)))))
      ;; Sum in 5..7 with 3 vars in 1..3: with two 1s, 1+1+3=5! With three 1s, 3 < 5. So max count of 1 is 2.
      (is (= 2 (:objective (meta sol-max))))
      (is (= 2 (count (filter #(= 1 %) (vals sol-max))))))

    ;; Arithmetic composition + reification inside IFF
    (let [sols (set (fd/solutions [(fd/in-all [:a :b :c] 1 3)
                                   (IFF :mostly-low
                                        (fd/>= (fd/+ (fd/count [:a :b :c] 1)
                                                     (fd/count [:a :b :c] 2))
                                               2))]))
          exp (into #{} (for [a [1 2 3] b [1 2 3] c [1 2 3]]
                          {:a a :b b :c c
                           :mostly-low (>= (+ (count (filter #(= 1 %) [a b c]))
                                              (count (filter #(= 2 %) [a b c])))
                                           2)}))]
      (is (= exp sols)))

    ;; Guarded partial expression under IMP
    (let [sols (set (fd/solutions [(fd/in :x 6 6)
                                   (fd/in :y 0 3)
                                   (fd/in :z 2 2)
                                   (IMP :flag (fd/= (fd/count [(fd/quot :x :y) :z] 2) 2))]))
          exp (into #{} (for [y [0 1 2 3] flag [false true]
                              :when (or (not flag)
                                        (and (not= y 0) (= 2 (count (filter #(= 2 %) [(quot 6 y) 2])))))]
                          {:x 6 :y y :z 2 :flag flag}))]
      (is (= exp sols)))

    ;; Empty exprs, constant objective, error cases
    (is (= {:n 0} (fd/solve [(fd/in :n 0 3) (fd/= (fd/count [] 1) :n)])))
    (let [sol (fd/solve [(fd/in :a 1 2)] {:minimize (fd/count [] 1)})]
      (is (= 0 (:objective (meta sol)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :a 1 2) (fd/= (fd/count [] :typo) 0)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared FD variable"
                          (fd/solve [(fd/in :x 0 1)
                                     (IMP false (at-least 1 [(fd/= (fd/count [:x :typo] 1) 1)]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Boolean constraint"
                          (fd/solve [(fd/in-all [:a :b] 1 3) (fd/count [:a :b] 1)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Boolean constraint"
                          (fd/solve [(fd/in-all [:a :b] 1 3) (NOT (fd/count [:a :b] 1))])))))
