(ns rolling-stones.bv-test
  (:require [clojure.test :refer :all]
            [rolling-stones.core :refer [! NOT AND OR XOR IMP IFF at-most at-least exactly]]
            [rolling-stones.bv :as bv]
            [rolling-stones.fd :as fd]))

(defrecord CustomBVKey [name])

(deftest bv-bitwise-ops-test
  (testing "bv/and, bv/or, bv/xor, bv/not verified exhaustively on 3-bit vectors"
    (let [sols-and (vec (bv/solutions [(bv/in-all [:a :b :c] 3)
                                       (bv/= :c (bv/and :a :b))]))
          exp-and (into #{} (for [a (range 8) b (range 8)]
                              {:a a :b b :c (bit-and a b)}))
          sols-or (vec (bv/solutions [(bv/in-all [:a :b :c] 3)
                                      (bv/= :c (bv/or :a :b))]))
          exp-or (into #{} (for [a (range 8) b (range 8)]
                             {:a a :b b :c (bit-or a b)}))
          sols-xor (vec (bv/solutions [(bv/in-all [:a :b :c] 3)
                                       (bv/= :c (bv/xor :a :b))]))
          exp-xor (into #{} (for [a (range 8) b (range 8)]
                              {:a a :b b :c (bit-xor a b)}))
          sols-not (vec (bv/solutions [(bv/in-all [:a :b] 3)
                                       (bv/= :b (bv/not :a))]))
          exp-not (into #{} (for [a (range 8)]
                              {:a a :b (bit-xor a 7)}))]
      (is (= 64 (count sols-and)))
      (is (= exp-and (set sols-and)))
      (is (= :sat (:solver (meta (first sols-and)))))
      (is (= 64 (count sols-or)))
      (is (= exp-or (set sols-or)))
      (is (= 64 (count sols-xor)))
      (is (= exp-xor (set sols-xor)))
      (is (= 8 (count sols-not)))
      (is (= exp-not (set sols-not))))))

(deftest bv-arithmetic-test
  (testing "bv/+, bv/- (sub & neg), bv/* modular arithmetic verified exhaustively on 3-bit vectors"
    (let [sols-add (vec (bv/solutions [(bv/in-all [:a :b :c] 3)
                                       (bv/= :c (bv/+ :a :b))]))
          exp-add (into #{} (for [a (range 8) b (range 8)]
                              {:a a :b b :c (mod (+ a b) 8)}))
          sols-sub (vec (bv/solutions [(bv/in-all [:a :b :c] 3)
                                       (bv/= :c (bv/- :a :b))]))
          exp-sub (into #{} (for [a (range 8) b (range 8)]
                              {:a a :b b :c (mod (- a b) 8)}))
          sols-neg (vec (bv/solutions [(bv/in-all [:a :b] 3)
                                       (bv/= :b (bv/- :a))]))
          exp-neg (into #{} (for [a (range 8)]
                              {:a a :b (mod (- a) 8)}))
          sols-mul (vec (bv/solutions [(bv/in-all [:a :b :c] 3)
                                       (bv/= :c (bv/* :a :b))]))
          exp-mul (into #{} (for [a (range 8) b (range 8)]
                              {:a a :b b :c (mod (* a b) 8)}))]
      (is (= 64 (count sols-add)))
      (is (= exp-add (set sols-add)))
      (is (= :sat (:solver (meta (first sols-add)))))
      (is (= 64 (count sols-sub)))
      (is (= exp-sub (set sols-sub)))
      (is (= 8 (count sols-neg)))
      (is (= exp-neg (set sols-neg)))
      (is (= 64 (count sols-mul)))
      (is (= exp-mul (set sols-mul)))))

  (testing "16-bit modular multiplicative inverse solved in pure SAT"
    ;; Find x in 0..65535 such that (x * 1337) mod 65536 = 1
    (let [sol (bv/solve [(bv/in :x 16)
                         (bv/= (bv/* :x 1337) 1)])]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      (is (= 1 (mod (* (:x sol) 1337) 65536))))))

(deftest bv-shift-rotate-slice-concat-test
  (testing "shl, shr, shift, rol, ror verified exhaustively on 4-bit vectors"
    (let [sols-shl (vec (bv/solutions [(bv/in-all [:a :b] 4)
                                       (bv/= :b (bv/shl :a 2))]))
          exp-shl (into #{} (for [a (range 16)]
                              {:a a :b (bit-and 15 (bit-shift-left a 2))}))
          sols-shr (vec (bv/solutions [(bv/in-all [:a :b] 4)
                                       (bv/= :b (bv/shr :a 1))]))
          exp-shr (into #{} (for [a (range 16)]
                              {:a a :b (unsigned-bit-shift-right a 1)}))
          sols-rol (vec (bv/solutions [(bv/in-all [:a :b] 4)
                                       (bv/= :b (bv/rol :a 1))]))
          exp-rol (into #{} (for [a (range 16)]
                              {:a a :b (bit-or (bit-and 15 (bit-shift-left a 1))
                                               (unsigned-bit-shift-right a 3))}))
          sols-ror (vec (bv/solutions [(bv/in-all [:a :b] 4)
                                       (bv/= :b (bv/ror :a 1))]))
          exp-ror (into #{} (for [a (range 16)]
                              {:a a :b (bit-or (unsigned-bit-shift-right a 1)
                                               (bit-and 15 (bit-shift-left a 3)))}))]
      (is (= 16 (count sols-shl)))
      (is (= exp-shl (set sols-shl)))
      (is (= 16 (count sols-shr)))
      (is (= exp-shr (set sols-shr)))
      (is (= 16 (count sols-rol)))
      (is (= exp-rol (set sols-rol)))
      (is (= 16 (count sols-ror)))
      (is (= exp-ror (set sols-ror)))))

  (testing "bv/concat, bv/slice, bv/const, and bv/bit"
    (let [sol (bv/solve [(bv/in :hi 4)
                         (bv/in :lo 4)
                         (bv/in :full 8)
                         (bv/= :full (bv/concat :hi :lo))
                         (bv/= (bv/slice :full 2 6) (bv/const 2r1011 4))
                         (bv/bit :full 0)
                         (NOT (bv/bit :full 1))
                         (bv/bit :full 7)
                         (NOT (bv/bit :full 6))])]
      ;; bits 7..0 = 1 0 1 0 1 1 0 1 = 0xAD = 173, hi = 0xA = 10, lo = 0xD = 13
      (is (= {:full 0xAD :hi 0xA :lo 0xD} sol)))))

(deftest bv-comparisons-and-reification-test
  (testing "<, <=, >, >=, != verified exhaustively on 3-bit vectors"
    (let [pairs (for [a (range 8) b (range 8)] [a b])]
      (doseq [[ctor pred] [[bv/< <]
                           [bv/<= <=]
                           [bv/> >]
                           [bv/>= >=]
                           [bv/!= not=]]]
        (let [sols (vec (bv/solutions [(bv/in-all [:a :b] 3)
                                       (ctor :a :b)]))
              exp (into #{} (for [[a b] pairs :when (pred a b)] {:a a :b b}))]
          (is (= (count exp) (count sols)))
          (is (= exp (set sols)))))))

  (testing "Reified BV relations inside Boolean connectives & cardinality"
    (let [sols (vec (bv/solutions [(bv/in :a 3)
                                   (bv/in :b 3)
                                   (IFF :lt (bv/< :a :b))
                                   (IMP :lt (bv/= (bv/+ :a :b) 7))
                                   (at-most 1 [:lt (bv/= :a 0)])]))
          exp (into #{} (for [a (range 8) b (range 8) lt [false true]
                              :when (and (= lt (< a b))
                                         (or (not lt) (= (mod (+ a b) 8) 7))
                                         (<= (+ (if lt 1 0) (if (= a 0) 1 0)) 1))]
                          {:a a :b b :lt lt}))]
      (is (= (count exp) (count sols)))
      (is (= exp (set sols))))))

(deftest bv-optimization-and-crypto-inversion-test
  (testing "Optimization (:minimize and :maximize) including expressions with constant bits"
    ;; Maximize (x XOR 5) subject to x <= 6 on 4-bit vector:
    ;; x=2 => 2 XOR 5 = 7; x=3 => 6; x=6 => 3; max is 7 at x=2!
    (let [sol (bv/solve [(bv/in :x 4)
                         (bv/<= :x 6)]
                        {:maximize (bv/xor :x 5)})]
      (is (= 2 (:x sol)))
      (is (= 7 (:objective (meta sol)))))

    ;; Minimize (x OR 5) subject to x >= 2 on 4-bit vector:
    ;; x=4 => 4 OR 5 = 5, x=5 => 5 OR 5 = 5; minimum is 5 (tests constant-true bit offset!)
    (let [sol (bv/solve [(bv/in :x 4)
                         (bv/>= :x 2)]
                        {:minimize (bv/or :x 5)})]
      (is (= 5 (bit-or (:x sol) 5)))
      (is (= 5 (:objective (meta sol))))))

  (testing "Inverting a multi-step 8-bit ARX + modular multiply round"
    (let [forward (fn [x]
                    (let [t1 (bit-and 0xFF (+ (bit-xor x 0x5A) 0x37))
                          t2 (bit-or (bit-and 0xFF (bit-shift-left t1 3))
                                     (unsigned-bit-shift-right t1 5))
                          t3 (bit-xor t2 (unsigned-bit-shift-right t2 2))]
                      (bit-and 0xFF (* t3 13))))
          secret 0xC3
          target (forward secret)
          t1 (bv/+ (bv/xor :x 0x5A) 0x37)
          t2 (bv/rol t1 3)
          t3 (bv/xor t2 (bv/shr t2 2))
          out (bv/* t3 13)
          sol (bv/solve [(bv/in :x 8)
                         (bv/= out target)])]
      (is (some? sol))
      (is (= :sat (:solver (meta sol))))
      (is (= target (forward (:x sol))))
      ;; All steps are bijective on 8 bits (13 is odd, x -> x XOR (x >> 2) is bijective!), so unique!
      (is (= secret (:x sol))))))

(deftest bv-validation-test
  (testing "Collision between BV and Boolean variable throws clear exception"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"both a bitvector and a Boolean"
                          (bv/solve [(bv/in :x 4)
                                     (OR :x (bv/= :x 1))]))))

  (testing "Width mismatch throws clear exception"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"width mismatch"
                          (bv/solve [(bv/in :x 4)
                                     (bv/in :y 8)
                                     (bv/= :x :y)]))))

  (testing "Bare BV expression or nested declaration in Boolean position throws clear exception"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"cannot be used directly as a Boolean constraint"
                          (bv/solve [(bv/in :x 4) (bv/+ :x 1)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"cannot be used directly as a Boolean constraint"
                          (bv/solve [(bv/in :x 4) (OR :p (bv/and :x 3))])))))

(deftest bv-optimal-solutions-test
  (testing "bv/solutions enumerates all tied optimal bitvector solutions"
    ;; 4-bit x, y with x + y = 5 (no wrap), maximize (x XOR y):
    ;; pairs (0,5)->5, (1,4)->5, (2,3)->1, (3,2)->1, (4,1)->5, (5,0)->5 -> 4 tied optima with xor=5!
    (let [sols (vec (bv/solutions [(bv/in-all [:x :y] 4)
                                   (bv/<= :x 5)
                                   (bv/<= :y 5)
                                   (bv/= (bv/+ :x :y) 5)]
                                  {:maximize (bv/xor :x :y)}))]
      (is (= 4 (count sols)))
      (is (= #{{:x 0 :y 5} {:x 1 :y 4} {:x 4 :y 1} {:x 5 :y 0}} (set sols)))
      (is (every? #(= 5 (:objective (meta %))) sols))
      (is (every? #(true? (:optimal? (meta %))) sols)))))

(deftest bv-stats-test
  (testing "bv/stats reports bitvector and SAT expansion statistics matching bv/solve"
    (let [cs [(bv/in-all [:x :y] 4)
              (bv/= (bv/+ :x :y) 5)]
          st (bv/stats cs)
          m (meta (bv/solve cs))]
      (is (false? (:unsat? st)))
      (is (= :sat (:solver st) (:solver m)))
      (is (= 2 (:bv-vars st)))
      (is (= 8 (:bv-bits st)))
      (is (= 0 (:bool-vars st)))
      (is (= (:sat-vars m) (:sat-vars st)))
      (is (= (:clauses m) (:clauses st)))
      (is (pos? (:clause-literals st)))
      (is (number? (:compile-ms st))))))

(deftest audit-regression-bv-test
  (testing "#19: Conflicting bitvector widths and invalid widths are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Conflicting bitvector width"
                          (bv/solve [(bv/in :x 4) (bv/in :x 8)] {:maximize :x})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Conflicting bitvector width"
                          (bv/solve [(bv/in :x 8) (bv/in :x 4)] {:maximize :x})))
    ;; Identical repeated width declaration is idempotent
    (is (= {:x 15} (bv/solve [(bv/in :x 4) (bv/in :x 4)] {:maximize :x})))
    ;; Invalid widths rejected consistently across in, in-all, const
    (doseq [bad [0 -1 1.5 "4" (inc Integer/MAX_VALUE)]]
      (is (thrown? clojure.lang.ExceptionInfo (bv/in :x bad)))
      (is (thrown? clojure.lang.ExceptionInfo (bv/in-all [:x :y] bad)))
      (is (thrown? clojure.lang.ExceptionInfo (bv/const 1 bad)))))

  (testing "#20: Reserved bitvector variable keys are rejected"
    (doseq [bad [1 0 -5 true false nil (bv/const 1 4)]]
      (is (thrown? clojure.lang.ExceptionInfo (bv/in bad 4)))
      (is (thrown? clojure.lang.ExceptionInfo (bv/in-all [bad] 4)))))

  (testing "#8 & #18: BV rejects nil items, conflicting objectives, and unknown options"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"index 1"
                          (bv/solve [(bv/in :x 4) nil (bv/= :x 1)])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot specify both :minimize and :maximize"
                          (bv/solve [(bv/in :x 4)] {:minimize :x :maximize :x})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :opt-strategy"
                          (bv/solve [(bv/in :x 4)] {:minimize :x :opt-strategy :wrong})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown :strategy"
                          (bv/solve [(bv/in :x 4)] {:strategy :wrong}))))

  (testing "#29: Skipped guarded PB inequality does not turn BV predicates into free Boolean keys"
    (doseq [pred [(bv/= :x 1) (bv/!= :x 1) (bv/< :x 1) (bv/<= :x 1) (bv/> :x 0) (bv/>= :x 0) (bv/bit :x 0)]]
      (let [sols (vec (bv/solutions [(bv/in :x 1)
                                     (IMP false (at-least 1 [pred]))]))]
        (is (= 2 (count sols)) (str "Expected 2 solutions for " pred))
        (is (= #{{:x 0} {:x 1}} (set sols)) (str "Unexpected keys/models for " pred))))
    ;; User bool alongside BV predicate in skipped guard is still retained
    (let [sols (vec (bv/solutions [(bv/in :x 1)
                                   (IMP false (at-least 1 [(bv/= :x 1) :flag]))]))]
      (is (= 4 (count sols)))
      (is (= #{{:x 0 :flag false} {:x 0 :flag true}
               {:x 1 :flag false} {:x 1 :flag true}}
             (set sols))))
    ;; Nested declaration or arithmetic expression inside skipped guard is rejected
    (is (thrown? clojure.lang.ExceptionInfo
                 (bv/solve [(bv/in :x 1) (IMP false (at-least 1 [(bv/in :z 2)]))])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (bv/solve [(bv/in :x 1) (IMP false (at-least 1 [(bv/+ :x 1)]))])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (bv/solve [(bv/in :x 1) (IMP false (at-least 1 [(fd/= :x 1)]))])))
    ;; :minimize false is rejected cleanly as an invalid BV expression
    (is (thrown? clojure.lang.ExceptionInfo
                 (bv/solve [(bv/in :x 1)] {:minimize false}))))

  (testing "#35: Cross-namespace library records rejected as BV keys; ordinary user records allowed"
    (is (thrown? clojure.lang.ExceptionInfo (bv/in (fd/= :x 1) 2)))
    (is (thrown? clojure.lang.ExceptionInfo (bv/in (fd/+ :x 1) 2)))
    (let [k (->CustomBVKey :a)]
      (is (= {k 3} (bv/solve [(bv/in k 2)] {:maximize k})))))

  (testing "#39: Skipped guarded PB inequality validates BV predicate operands without emitting clauses"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bv/bit index out of bounds"
                          (bv/solve [(bv/in :x 1) (IMP false (at-least 1 [(bv/bit :x 30)]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Undeclared bitvector variable"
                          (bv/solve [(bv/in :x 1) (IMP false (at-least 1 [(bv/= :typo 1)]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Bitvector width mismatch"
                          (bv/solve [(bv/in :x 4) (bv/in :y 8)
                                     (IMP false (at-least 1 [(bv/= :x :y)]))])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bv/slice out of bounds"
                          (bv/solve [(bv/in :x 4)
                                     (IMP false (at-least 1 [(bv/= (bv/slice :x 0 8) 0)]))])))
    ;; Valid skipped guard still emits zero clauses
    (let [st (bv/stats [(bv/in :x 4) (IMP false (at-least 1 [(bv/= :x 1)]))])]
      (is (= 0 (:clauses st)))
      (is (= 0 (:pb-constraints st))))))

(deftest bv-distinct-by-test
  (let [word [:word 1]
        model [(bv/in-all [word :helper] 2) (OR :flag (! :flag))]
        all (set (bv/solutions model))]
    (is (= 32 (count all)))
    (is (= all (set (bv/solutions model {:distinct-by nil}))))
    (doseq [ks [[word] (list word word) #{:flag} [word :flag] []]]
      (let [group-key #(select-keys % ks)
            groups (set (map group-key all))
            sols (vec (bv/solutions model {:distinct-by ks}))]
        (is (= (count groups) (count sols)))
        (is (= groups (set (map group-key sols))))
        (is (every? all sols))
        (is (every? #(:solver (meta %)) sols))))
    (testing "Only globally optimal representatives when the objective is a helper"
      (let [sols (vec (bv/solutions model {:maximize :helper :distinct-by [word]}))]
        (is (= (range 4) (sort (map #(get % word) sols))))
        (is (every? #(and (= 3 (:helper %) (:objective (meta %)))
                          (:optimal? (meta %)) (boolean? (:flag %))) sols))))
    (is (empty? (bv/solutions (conj model false) {:distinct-by []})))
    (is (= :unknown (try (bv/solutions model {:distinct-by [:unknown]})
                         (catch clojure.lang.ExceptionInfo e (:key (ex-data e))))))))

(deftest bv-dag-memoization-and-equiv-cache-test
  (testing "Distinct BV* record classes with identical fields never collide in expression cache"
    ;; BVAdd/BVXor/BVAnd/BVOr share [:exprs]; BVNot/BVNeg share [:expr]; BVShift/BVRotate share [:expr :shift]
    (let [sol (bv/solve [(bv/in-all [:x :y :s1 :s2 :s3 :s4 :n1 :n2 :r1 :r2] 8)
                         (bv/= :x 0x5A)
                         (bv/= :y 0x3C)
                         (bv/= :s1 (bv/+ :x :y))
                         (bv/= :s2 (bv/xor :x :y))
                         (bv/= :s3 (bv/and :x :y))
                         (bv/= :s4 (bv/or :x :y))
                         (bv/= :n1 (bv/not :x))
                         (bv/= :n2 (bv/- :x))
                         (bv/= :r1 (bv/shl :x 3))
                         (bv/= :r2 (bv/rol :x 3))])]
      (is (= {:x 0x5A :y 0x3C
              :s1 (bit-and (+ 0x5A 0x3C) 0xFF)
              :s2 (bit-xor 0x5A 0x3C)
              :s3 (bit-and 0x5A 0x3C)
              :s4 (bit-or 0x5A 0x3C)
              :n1 (bit-and (bit-not 0x5A) 0xFF)
              :n2 (bit-and (- 0x5A) 0xFF)
              :r1 (bit-and (bit-shift-left 0x5A 3) 0xFF)
              :r2 (bit-and (bit-or (bit-shift-left 0x5A 3) (unsigned-bit-shift-right 0x5A 5)) 0xFF)}
             sol))))

  (testing "Separately constructed structurally equal subexpressions deduplicate identically to let-sharing"
    (let [make-sub #(bv/+ (bv/* % 13) 7)
          st-shared (let [e (make-sub :x)]
                      (bv/stats [(bv/in-all [:x :y] 8)
                                 (bv/= e :y)
                                 (bv/< e 200)]))
          st-fresh  (bv/stats [(bv/in-all [:x :y] 8)
                               (bv/= (make-sub :x) :y)
                               (bv/< (make-sub :x) 200)])]
      (is (= (:sat-vars st-shared) (:sat-vars st-fresh)))
      (is (= (:clauses st-shared) (:clauses st-fresh)))))

  (testing "Same constant-only compound expr reused across different widths does not collide in L1 IdentityHashMap"
    (let [c (bv/+ 1 2)
          sol (bv/solve [(bv/in :x 4) (bv/in :y 8)
                         (bv/= :x c) (bv/= :y c)])]
      (is (= {:x 3 :y 3} sol))))

  (testing "Deep 60-round shared-local DAG compiles in linear time (no exponential hasheq or AST blowup)"
    (let [step-clj (fn [s]
                     (let [s1 (bit-and (bit-xor s (bit-shift-left s 3)) 0xFF)]
                       (bit-and (bit-xor s1 (unsigned-bit-shift-right s1 5)) 0xFF)))
          step-bv  (fn [s]
                     (let [s1 (bv/xor s (bv/shl s 3))]
                       (bv/xor s1 (bv/shr s1 5))))
          e60      (nth (iterate step-bv :x) 60)
          expected (nth (iterate step-clj 0xA5) 60)
          t0       (System/nanoTime)
          sol      (bv/solve [(bv/in :x 8) (bv/= :x 0xA5) (bv/in :out 8) (bv/= :out e60)])
          ms       (/ (- (System/nanoTime) t0) 1e6)]
      (is (= {:x 0xA5 :out expected} sol))
      (is (< ms 2000.0)))))
