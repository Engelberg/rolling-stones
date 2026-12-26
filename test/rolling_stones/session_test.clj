(ns rolling-stones.session-test
  (:require [clojure.test :refer [deftest is testing]]
            [rolling-stones.core :as sat :refer [! AND OR IFF]]
            [rolling-stones.bv :as bv]
            [rolling-stones.fd :as fd]
            [rolling-stones.pb :as pb]
            [rolling-stones.sat :as forms]
            [rolling-stones.session :as session])
  (:import [clojure.lang ExceptionInfo]
           [org.sat4j.minisat SolverFactory]
           [org.sat4j.specs ISolver]))

(def report {:return :solution-report})
(def explain {:return :unsat-core})
(def explain-all {:return :unsat-core-all-constraints})

(deftest open-session-dispatch-test
  (testing "The solve function determines whether a vector is a clause or a variable"
    (let [model [[:x :y]]]
      (with-open [cnf (sat/open-session sat/solve-symbolic-cnf model)
                  formula (sat/open-session sat/solve-symbolic-formula model)
                  pb-formula (sat/open-session pb/solve-symbolic-pb model {:formula-mode? true})]
        (is (nil? (sat/query-session cnf [(! :x) (! :y)])))
        (is (some? (sat/query-session cnf [(! :x)])))
        (doseq [s [formula pb-formula]]
          (is (= [[:x :y]] (sat/query-session s [])))
          (is (nil? (sat/query-session s [(! [:x :y])])))))))
  (testing "Opening a session compiles without searching or consuming the model twice"
    (let [calls (atom 0)
          model (map #(do (swap! calls inc) [%]) [1 2])
          solve-fn (fn [items opts] (sat/solve items (assoc opts :strategy :negative)))]
      (with-open [s (with-redefs [pb/search! (fn [& _] (throw (AssertionError.)))]
                      (sat/open-session solve-fn model))]
        (is (= 2 @calls))
        (is (= [1 2] (sat/query-session s [])))
        (is (= 2 @calls)))))
  (testing "The selected solver validates its own options"
    (is (thrown-with-msg? ExceptionInfo #"graph-encoding"
                          (sat/open-session fd/solve [] {:graph-encoding :invalid})))
    (is (thrown-with-msg? ExceptionInfo #"first argument" (sat/open-session [[1]] {})))
    (is (thrown-with-msg? ExceptionInfo #"third argument" (sat/open-session sat/solve [[1]] 1)))
    (doseq [f [(constantly nil) sat/solutions sat/backbone]]
      (is (thrown-with-msg? ExceptionInfo #"single-solution" (sat/open-session f [[1]]))))
    (with-open [s (sat/open-session #'sat/solve [[1]] nil)]
      (is (thrown? ExceptionInfo (sat/open-session sat/solve s)))
      (is (= [1] (sat/query-session s []))))))

(deftest reusable-session-test
  (let [model [(fd/in-all [:a :b] 1 2) (fd/!= :a :b)]
        calls (atom 0)
        compile-model @#'fd/compile-fd-problem
        solvers (atom [])
        factory #(let [solver (SolverFactory/newDefault)]
                   (swap! solvers conj solver) solver)]
    (with-redefs-fn {#'fd/compile-fd-problem
                     (fn [items opts] (swap! calls inc) (compile-model items opts))}
      (fn []
        (with-open [s (sat/open-session fd/solve model {:solver-fn factory :unrelated 42})]
          (let [st (fd/stats s)
                queries [[[(fd/= :a 1) (fd/= :b 1)] :unsat]
                         [[(fd/= :b 1)] :sat]
                         [[] :sat]]]
            (is (= :custom (:solver st)))
            (is (= 2 (:fd-vars st)))
            (doseq [[as status] (concat queries (reverse queries))]
              (let [r (sat/query-session s as report)]
                (is (= status (:status r)))
                (is (= (if (= :sat status) #{1 2} #{}) (set (vals (:solution r)))))
                (is (nil? (:objective r)))
                (when (:solution r) (is (= (:stats r) (meta (:solution r)))))))
            (is (= {:a 2 :b 1} (sat/query-session s [(fd/= :b 1)])))
            (is (= {:a 1 :b 2} (sat/query-session s [(fd/!= 1 :b)])))
            (is (identical? st (fd/stats s)))
            (is (= 1 @calls (count @solvers)))))))
    (is (zero? (.nConstraints ^ISolver (first @solvers))))
    (is (= {:a 2 :b 1} (fd/solve (conj model (fd/= :b 1)))))
    (is (= :unsat (:status (fd/solve (conj model (fd/= :a 7)) report))))))

(deftest session-does-not-retain-model-test
  ;; Inspect the stored data directly so the test does not rely on GC timing.
  (doseq [rule [(fd/= :x 1) #rs/track (fd/= :x 1) (sat/label :clue (fd/= :x 1))]
          opts [{} {:return :solution} report]]
    (let [model [(fd/in :x 1 3) rule]]
      (with-open [s (sat/open-session fd/solve model (assoc opts :unrelated model))]
        (is (not (#'session/use-session s
                   (fn [ctx]
                     (some #(or (identical? % model) (identical? % rule))
                           (tree-seq coll? seq ctx))))))
        (is (= {:labels [] :assumptions [(fd/= :x 2)] :completed-shrinking? true}
               (:core (sat/query-session s [(fd/= :x 2) (fd/<= :x 3)] explain))))
        (is (nil? (#'session/use-session s :core-input)))
        (is (thrown-with-msg? ExceptionInfo #"open-session" (sat/query-session s [] explain-all)))
        (let [result (sat/query-session s [])]
          (is (= {:x 1} (if (= opts report) (:solution result) result))))))))

(defn- live-solver [s]
  (#'session/use-session s (fn [ctx] (:solver @(:search ctx)))))

(deftest session-core-defaults-test
  (doseq [opening [explain explain-all]]
    (let [calls (atom 0)
          model (concat [(fd/in-all [:a :b] 1 3)
                         (fd/all-different [:a :b])
                         (sat/label :left (fd/= :a 1))]
                        (for [k [:b]] (do (swap! calls inc) #rs/track (fd/<= k 2))))
          move (fd/= :b 1)
          assumptions [(fd/<= :a 2) move move]
          tracked {:assumptions [move] :labels [:left] :completed-shrinking? true}
          all (assoc tracked :constraints [{:index 1 :constraint (fd/all-different [:a :b])}])]
      (with-open [s (sat/open-session fd/solve model opening)]
        (let [original (live-solver s)
              query #(sat/query-session s assumptions %)]
          (is (= 1 @calls))
          (is (= (if (= opening explain) tracked all) (:core (sat/query-session s assumptions))))
          (is (= all (:core (query explain-all))))
          (is (= tracked (:core (query explain))))
          (is (nil? (query {:return :solution})))
          (is (not (contains? (query report) :core)))
          (is (= (if (= opening explain) tracked all) (:core (query {}))))
          (is (= {:a 1 :b 2} (:solution (sat/query-session s []))))
          (is (= {:a 1 :b 2} (sat/query-session s [] {:return :solution})))
          (is (= {:a 1 :b 2} (sat/backbone-session s [])))
          (is (identical? original (live-solver s)))
          (is (= 1 @calls))))))
  (testing "An inconsistent base needs no assumptions"
    (with-open [s (sat/open-session sat/solve [[1] [-1] [2]])]
      (is (= {:labels [] :assumptions [] :completed-shrinking? true}
             (:core (sat/query-session s [2] explain))))))
  (testing "Opposite assumptions can explain a contradiction without any model items"
    (with-open [s (sat/open-session sat/solve [[1 2] [3 4]] explain-all)]
      (is (= {:labels [] :assumptions [1 -1] :completed-shrinking? true}
             (:core (sat/query-session s [1 3 -1]))))
      (is (= :sat (:status (sat/query-session s [-1])))))))

(deftest session-core-recompilation-test
  (testing "Each temporary solver translates surviving assumptions using its own encoding"
    (doseq [enc [:direct :order :binary]]
      (let [model [(fd/in :x 0 31 {:encoding enc})
                   (sat/label :upper (fd/<= :x 13)) (sat/label :exclude (fd/!= :x 9))
                   (sat/label :lower (fd/> :x 2))]
            move (fd/= :x 17)]
        (with-open [s (sat/open-session fd/solve model explain)]
          (is (= {:labels [:upper] :assumptions [move] :completed-shrinking? true}
                 (:core (sat/query-session s [move (fd/!= :x 5)]))))
          (is (= {:x 8} (:solution (sat/query-session s [(fd/= :x 8)]))))))))
  (testing "A lazy graph constraint can be removed without affecting the live session"
    (let [edges [[:a :b] [:b :c] [:c :a]]
          model [(sat/label :forest (fd/acyclic edges)) (sat/label :extra :z)]]
      (with-open [s (sat/open-session fd/solve model (assoc explain :graph-encoding :lazy))]
        (is (= {:labels [:forest] :assumptions edges :completed-shrinking? true}
               (:core (sat/query-session s edges))))
        (is (= :sat (:status (sat/query-session s (rest edges)))))
        (is (nil? (sat/query-session s edges {:return :solution}))))))
  (testing "A singleton factory cannot overwrite or reset the active solver"
    (let [solver (SolverFactory/newDefault)]
      (with-open [s (sat/open-session sat/solve [(sat/label :unit [1])]
                                      (assoc explain :solver-fn (constantly solver)))]
        (is (thrown-with-msg? ExceptionInfo #"separate solver" (sat/query-session s [-1])))
        (is (= [1] (:solution (sat/query-session s []))))
        (is (nil? (sat/query-session s [-1] {:return :solution})))))))

(deftest session-core-timeout-test
  (doseq [phase [:initial :assumptions :model]]
    (with-open [s (sat/open-session sat/solve [(sat/label :rule [1 2]) [3 -3]] explain)]
      (let [original (live-solver s)
            budgets (atom #{})
            search! pb/search!
            ta (atom false)
            r (with-redefs [pb/search!
                            (fn [search lits cuts budget timeout-atom]
                              (swap! budgets conj budget)
                              (if (case phase
                                    :initial true
                                    :assumptions (empty? lits)
                                    :model (not (identical? original (:solver search))))
                                (do (reset! timeout-atom true) {:status :timeout})
                                (search! search lits cuts budget timeout-atom)))]
                (sat/query-session s [3 -1 -2] {:timeout-on-conflicts 100 :timeout-atom ta}))]
        (is @ta)
        (is (= 1 (count @budgets)))
        (if (= phase :initial)
          (do (is (= :timeout (:status r)))
              (is (not (contains? r :core))))
          (do (is (= :unsat (:status r)))
              (is (= {:labels [:rule] :assumptions [-1 -2] :completed-shrinking? false}
                     (:core r)))))
        (is (identical? original (live-solver s)))
        (is (= :sat (:status (sat/query-session s [1]))))))))

(deftest unary-assumptions-test
  (doseq [enc [:direct :order :binary]
          dom [[-4 0 2 8] [-1 1] [1] [Long/MIN_VALUE 1 Long/MAX_VALUE]]]
    (let [model [(fd/in :x dom {:encoding enc}) (fd/bool [0 1])]]
      (with-open [s (sat/open-session fd/solve model)]
        (doseq [[op pred] [[fd/= =] [fd/!= not=] [fd/< <] [fd/> >] [fd/<= <=] [fd/>= >=]]
                k [-4 -1 0 1 2 7 10 Long/MIN_VALUE Long/MAX_VALUE]
                rev? [false true]]
          (let [form (if rev? (op k :x) (op :x k))
                valid (set (filter #(if rev? (pred k %) (pred % k)) dom))
                as [form (if rev? [0 1] (! [0 1])) form]
                sol (sat/query-session s as)]
            (is (if (seq valid)
                  (and (contains? valid (:x sol)) (= rev? (get sol [0 1])))
                  (nil? sol))
                (str enc " " dom " " form)))))))
  (testing "Compare queries on a mixed model with independent fresh solves"
    (doseq [enc [:direct :binary :order]]
      (let [model [(fd/in :x -5 20 {:encoding enc}) (fd/in :y 1 20)
                   (fd/= (fd/+ :x :y) 13) (IFF :flag (fd/<= :x 1))]
            qs [[(fd/= :y 1)] [(fd/< 3 :y) (fd/!= :x 6)] [:flag (fd/> :x 1)]
                [(! :flag) (fd/<= :x 2)] [(fd/< :x 7) (fd/>= :x 7)] []]]
        (with-open [s (sat/open-session fd/solve model)]
          (doseq [as (concat qs (reverse qs))]
            (let [all (set (fd/solutions (into model as)))
                  sol (sat/query-session s as)]
              (is (if (empty? all) (nil? sol) (contains? all sol))))))))))

(deftest pb-session-test
  (let [model [(pb/>= [[4 :a] [3 :b] [2 :c]] 5)]]
    (with-open [s (sat/open-session fd/solve model)]
      (is (= :pb (:solver (fd/stats s))))
      (doseq [as [[(! :a)] [(! :b) (! :c)] [(! :a) (! :c)] [:a :b] []]]
        (let [possible (set (fd/solutions (into model as)))
              result (sat/query-session s as report)]
          (if (seq possible)
            (is (contains? possible (:solution result)))
            (do (is (= :unsat (:status result)))
                (is (not (contains? result :core))))))))))

(deftest reusable-assumption-definitions-test
  (doseq [enc [:direct :order :binary]]
    (let [^ISolver solver (SolverFactory/newDefault)
          size #(vector (.nextFreeVarId solver false) (.nConstraints solver))]
      (with-open [s (sat/open-session fd/solve [(fd/in :x -3 10 {:encoding enc})]
                                      {:solver-fn (constantly solver)})]
        (let [start (size)]
          (is (= 5 (:x (sat/query-session s [(fd/= :x 5)]))))
          (is (= start (size)))
          (doseq [a [(fd/!= :x 5) (fd/<= :x 6)]]
            (is (some? (sat/query-session s [a])))
            (let [after (size)]
              (dotimes [_ 5] (sat/query-session s [a]))
              (is (= after (size))))))
        (is (= 5 (:x (sat/query-session s [(fd/= :x 5)]))))))))

(deftest query-session-contract-test
  (let [model [(fd/in-all [:a :b] 1 2) (fd/!= :a :b)]]
    (is (thrown? ExceptionInfo (sat/query-session model [])))
    (with-open [s (sat/open-session fd/solve model)]
      (is (thrown? clojure.lang.ArityException (apply sat/query-session [s])))
      (is (thrown? ExceptionInfo (sat/query-session s [] 10)))
      (doseq [as [nil [] [(fd/= :a 1)]]]
        (is (thrown-with-msg? ExceptionInfo #"second argument"
                              (sat/query-session s [(fd/= :b 1)] {:assumptions as}))))
      (is (thrown? ExceptionInfo (sat/query-session s [] {:timeout 1 :timeout-on-conflicts 1})))
      (is (thrown? ExceptionInfo (sat/query-session s [] {:return :results})))
      (is (thrown? ExceptionInfo (sat/query-session s [] {:backbone? true})))
      (is (= {:a 1 :b 2} (sat/query-session s #{(fd/= :a 1)} {:unrelated true})))
      (is (= {:a 2 :b 1} (sat/query-session s [(fd/= :b 1)])))
      (is (= #{:a :b} (:varying (sat/backbone-session s [] report)))))))

(deftest validation-and-lifecycle-test
  (let [model [(fd/in-all [:x :y] 1 3) (fd/bool [0 1]) (fd/bool :b)]]
    (doseq [bad [{:timeout 1} {:timeout-on-conflicts 2} {:timeout-atom (atom false)}
                 {:assumptions []} {:minimize :x} {:maximize :x} {:distinct-by []}]]
      (is (thrown? ExceptionInfo (sat/open-session fd/solve model bad))))
    (doseq [bad [{:minimize :x} {:maximize :x} {:distinct-by []} {:strategy :negative}
                 {:graph-encoding :lazy} {:solver-fn #(SolverFactory/newDefault)}]]
      (with-open [s (sat/open-session fd/solve model)]
        (is (thrown? ExceptionInfo (sat/query-session s [] bad)))))
    (let [s (sat/open-session fd/solve model)]
      (doseq [bad [nil (fd/+ 1 :x) (fd/= :x :y) (fd/= :unknown 1) (fd/= :b 1)
                   (fd/> (fd/+ :x 1) 2) :x :unknown (! :x) (OR :b :b)]]
        (is (thrown? ExceptionInfo (sat/query-session s [(fd/= :x 8) bad]))))
      (is (true? (get (sat/query-session s [[0 1]]) [0 1])))
      (doseq [as [nil [0 1] :b {:b true} false]]
        (is (thrown? ExceptionInfo (sat/query-session s as))))
      (is (thrown? ExceptionInfo (fd/solutions s)))
      (is (thrown? ExceptionInfo (fd/solutions model {:assumptions [:b]})))
      (is (thrown? ExceptionInfo (fd/solve model {:minimize :x :assumptions [:b]})))
      (is (some? (sat/query-session s [])))
      (.close s)
      (.close s)
      (is (thrown? ExceptionInfo (sat/query-session s [] report)))
      (is (thrown? ExceptionInfo (fd/stats s)))))
  (testing "Already contradictory models retain type information"
    (doseq [model [[(fd/in :x 2 1) (fd/bool :b)]
                   [(fd/in :x 1 2) (fd/= :x 5) (fd/bool :b)]]]
      (with-open [s (sat/open-session fd/solve model {:solver-fn #(throw (AssertionError.))})]
        (is (:unsat? (fd/stats s)))
        (is (= :unsat (:status (sat/query-session s [(fd/= :x 1) :b] report))))
        (is (thrown? ExceptionInfo (sat/query-session s [:missing])))
        (is (thrown? ExceptionInfo (sat/query-session s [:x]))))))
  (testing "Concurrent calls fail promptly. An exception cannot strand the session."
    (with-open [s (sat/open-session fd/solve [(fd/bool :b)])]
      (let [started (promise) release (promise)
            work (future (sat/query-session s (lazy-seq (deliver started true) @release (list :b))))]
        (try
          (is (= true (deref started 5000 nil)))
          (is (thrown? ExceptionInfo (sat/query-session s [])))
          (is (thrown? ExceptionInfo (.close s)))
          (finally (deliver release true)))
        (is (= {:b true} (deref work 5000 nil))))
      (with-redefs [pb/search! (fn [& _] (throw (ex-info "test" {})))]
        (is (thrown? ExceptionInfo (sat/query-session s []))))
      (is (= {:b false} (sat/query-session s [(! :b)]))))))

(defn- gated-pigeons [holes]
  (let [pigeons (range (inc holes))]
    (concat (for [p pigeons] (apply OR :escape (for [h (range holes)] [p h])))
            (for [h (range holes) p pigeons q (range p)]
              (OR :escape (! [p h]) (! [q h]))))))

(deftest portfolio-search-test
  (let [model [[1 2] (pb/>= [[2 1] [3 2]] 2)]
        opts {:solver-fn #(org.sat4j.pb.SolverFactory/newBoth)}]
    (is (= :sat (:status (pb/solve-pb model (merge opts report)))))
    (is (seq (pb/solve-pb model (assoc opts :timeout-on-conflicts 100))))
    (is (= [] (pb/backbone-pb model opts)))
    (with-open [s (sat/open-session pb/solve-pb model opts)]
      (doseq [lit [1 -1 -2 1]]
        (let [r (sat/query-session s [lit] (assoc report :timeout-on-conflicts 100))]
          (is (= :sat (:status r)))
          (is (contains? (set (:solution r)) lit))
          (is (every? #(<= 0 %) (vals (select-keys (:stats r) [:starts :decisions :propagations :conflicts]))))))
      (is (= {:labels [] :assumptions [-1 -2] :completed-shrinking? true}
             (:core (sat/query-session s [-1 -2] explain)))))
    (testing "The first probe can time out before a portfolio member wins"
      (let [hard (cons (! :escape) (gated-pigeons 6))]
        (with-open [s (sat/open-session sat/solve-symbolic-formula hard opts)]
          (let [r (sat/query-session s [] (assoc report :timeout-on-conflicts 1))]
            (is (= :timeout (:status r)))
            (is (pos? (get-in r [:stats :conflicts]))))
          (is (= :unsat (:status (sat/query-session s [] report))))))))
  (is (= {:conflicts 0 :starts 2}
         (#'pb/counter-deltas {:conflicts 4 :starts 2} {:conflicts 1 :starts 4}))))

(deftest optional-session-arguments-test
  (with-open [s (sat/open-session sat/solve [[1] [2 3]] report)]
    (is (= :sat (:status (sat/query-session s [2] nil))))
    (is (= [1] (sat/backbone-session s [] nil)))
    (is (= [1] (sat/backbone-session s [] {:return :solution})))
    (doseq [query [sat/query-session sat/backbone-session]]
      (is (thrown? ExceptionInfo (query s [] 1)))))
  (testing "A shared options map may contain options for a different operation"
    (let [opts {:vars [1] :sample 2}]
      (is (= [1] (sat/solve [[1]] opts)))
      (with-open [s (sat/open-session sat/solve [[1]] {:vars [1] :graph-encoding :unused})]
        (is (= [1] (sat/query-session s [] opts)))))))

(deftest independent-query-budgets-test
  (doseq [factory [#(SolverFactory/newDefault) #(org.sat4j.pb.SolverFactory/newDefault)]
          next-limit [{:timeout 5000} {:timeout-on-conflicts 100000} {}]]
    (let [^ISolver solver (factory)
          before #(long (get (.getStat solver) "conflicts"))
          ta (atom false)]
      (with-open [s (sat/open-session fd/solve (gated-pigeons 5) {:solver-fn (constantly solver)})]
        ;; A successful call with an unused timer used to poison the next search.
        (is (= :sat (:status (sat/query-session s [:escape] (assoc report :timeout-on-conflicts 1)))))
        (let [n (before)
              r (sat/query-session s [(! :escape)] (merge next-limit report))]
          (is (= :unsat (:status r)))
          (is (pos? (get-in r [:stats :conflicts])))
          (is (= (- (before) n) (get-in r [:stats :conflicts]))))
        (let [r (sat/query-session s [:escape] (assoc report :timeout-on-conflicts 1 :timeout-atom ta))]
          (is (= :sat (:status r)))
          (is (false? @ta))
          (is (zero? (get-in r [:stats :conflicts])))))))
  (with-open [s (sat/open-session fd/solve (gated-pigeons 6))]
    (let [ta (atom false)]
      (is (= :timeout (:status (sat/query-session s [(! :escape)] (assoc report :timeout-on-conflicts 1 :timeout-atom ta)))))
      (is @ta)
      (is (:escape (sat/query-session s [:escape])))
      (is (= :unsat (:status (sat/query-session s [(! :escape)] (assoc report :timeout 5000))))))))

(deftest verified-core-test
  (testing "Label removal undoes preprocessing, including non-reifiable constraints"
    (let [model [(fd/in-all [:a :b] 1 2)
                 (sat/label :row (fd/all-different [:a :b]))
                 (sat/label :left (fd/= :a 1))
                 (sat/label :right (fd/= :b 1))
                 (sat/label :extra (fd/<= :a 2))]]
      (is (nil? (fd/solve model)))
      (is (= {:labels [:row :left :right] :assumptions [] :completed-shrinking? true}
             (:core (fd/solve model explain)))))
    (is (= {:labels [] :assumptions [] :completed-shrinking? true}
           (:core (fd/solve [false (sat/label :clue :x)] explain)))))
  (testing "Contradictory assumptions skip search and leave the session usable"
    (with-open [s (sat/open-session fd/solve [(OR :x :y) (fd/bool :z)])]
      (with-redefs [pb/search! (fn [& _] (throw (AssertionError.)))]
        (is (nil? (sat/query-session s [(! :x) :x])))
        (is (= :unsat (:status (sat/query-session s [(! :x) :x :x :z] report)))))
      (is (some? (sat/query-session s [])))))
  (testing "A timeout during shrinking keeps the last proven core"
    (let [ta (atom false)
          model (concat (gated-pigeons 6)
                        [(sat/label :allow :escape) (sat/label :forbid (! :escape))])
          r (fd/solve model (assoc explain :timeout-on-conflicts 1 :timeout-atom ta))]
      (is @ta)
      (is (= :unsat (:status r)))
      (is (false? (get-in r [:core :completed-shrinking?])))
      (is (.contains (with-out-str (sat/print-core r)) "Shrinking timed out"))
      (is (= [:allow :forbid] (get-in r [:core :labels])))))
  (testing "Multi-literal assumptions still work in reports"
    (doseq [enc [:binary :order]]
      (with-open [s (sat/open-session fd/solve [(fd/in :x 0 31 {:encoding enc}) (fd/bool :z)])]
        (let [r (sat/query-session s [(fd/= :x 5) :z (fd/!= :x 5)] report)]
          (is (= :unsat (:status r)))
          (is (not (contains? r :core)))))))
  (is (thrown? ExceptionInfo (sat/label nil :x)))
  (is (thrown? ExceptionInfo (sat/label :a (fd/bool :x))))
  (is (thrown? ExceptionInfo (fd/solve [(sat/label :a :x) (sat/label :a :y)])))
  (is (thrown? ExceptionInfo (fd/solve [(OR (sat/label :a :x) :b)])))
  (is (thrown? ExceptionInfo (fd/solve [(AND (sat/label :a :x) :b)]))))

(deftest incremental-core-shrinking-test
  (let [base [(fd/in-all [:a :b :c] 1 3) (fd/all-different [:a :b :c])]
        clues [(fd/= :a 1) (fd/= :b 1) (fd/= :c 3)]
        compile-model @#'fd/compile-fd-problem
        search! pb/search!
        close! pb/close-search!]
    (doseq [[model opts expected-compiles expected-core]
            [[(into base (rest clues)) explain-all 1 nil]
             [(into base (map-indexed sat/label clues)) explain 2 [0 1]]
             ;; Only the all-different removal needs its own compilation.
             [(into base clues) explain-all 3 [1 2 3]]
             [[(first base) (fd/<= :a :b) (fd/> :a :b) (fd/!= :b :c)] explain-all 2 [1 2]]]]
      (let [compiles (atom 0)
            probes (atom [])
            closed (atom #{})
            r (with-redefs-fn
                {#'fd/compile-fd-problem
                 (fn [items options] (swap! compiles inc) (compile-model items options))
                 #'pb/search!
                 (fn [s lits & args]
                   (when (seq lits) (swap! probes conj (:solver s)))
                   (apply search! s lits args))
                 #'pb/close-search!
                 (fn [s] (swap! closed conj (:solver s)) (close! s))}
                #(fd/solve model opts))]
        (is (= expected-compiles @compiles))
        (if expected-core
          (do
            (is (= :unsat (:status r)))
            (is (get-in r [:core :completed-shrinking?]))
            (is (= expected-core (if (= explain opts)
                                   (get-in r [:core :labels])
                                   (mapv :index (get-in r [:core :constraints])))))
            (is (= 3 (count @probes)))
            (is (= 1 (count (distinct @probes))))
            (is (contains? @closed (first @probes))))
          (do (is (= :sat (:status r)))
              (is (empty? @probes))))))))

(deftest core-batch-test
  (let [model (into (mapv #(vector % (inc %)) (range 3 35)) [[1 2] [-1] [-2]])
        search! pb/search!
        calls (atom 0)
        r (with-redefs [pb/search! (fn [s lits & args]
                                    (swap! calls inc)
                                    (apply search! s lits args))]
            (sat/solve model explain-all))]
    (is (get-in r [:core :completed-shrinking?]))
    (is (= [32 33 34] (mapv :index (get-in r [:core :constraints]))))
    (is (< 0 @calls (count model))))
  (testing "A timeout during a batch preserves every unproven deletion and closes the solver"
    (let [model [[3] [4] [5] [1 2] [-1] [-2]]
          search! pb/search!
          close! pb/close-search!
          closed (atom #{})
          timed-out (atom nil)
          r (with-redefs [pb/search! (fn [s lits & args]
                                       (if (= 3 (count lits))
                                         (do (reset! timed-out (:solver s)) {:status :timeout})
                                         (apply search! s lits args)))
                          pb/close-search! (fn [s] (swap! closed conj (:solver s)) (close! s))]
              (sat/solve model explain-all))]
      (is (= :unsat (:status r)))
      (is (false? (get-in r [:core :completed-shrinking?])))
      (is (= [1 2 3 4 5] (mapv :index (get-in r [:core :constraints]))))
      (is (contains? @closed @timed-out)))))

(deftest core-switches-test
  (testing "Several literals or bounds can implement one removable constraint"
    (doseq [[solve model expected]
            (concat
              (for [enc [:direct :order :binary]]
                [fd/solve [(fd/in :x 0 31 {:encoding enc})
                           (fd/= :x 5) (fd/!= :x 5) (fd/< 0 :x)] [1 2]])
              (for [unit [[-1] [2]]]
                [pb/solve-pb [(pb/= {1 -2 -2 3} 1) unit [8]] [0 1]])
              [[fd/solve [(fd/in :x 0 1) (fd/= (fd/quot 1 :x) 1) (fd/= :x 0) :extra] [1 2]]
               [bv/solve [(bv/in :v 4) (bv/bit :v 2) (bv/<= :v 3) (bv/!= :v 2)] [1 2]]
               [sat/solve-symbolic-formula [[:p 1] (! [:p 1]) (IFF :x :y)] [0 1]]
               [sat/solve-symbolic-cnf [[:x :y] [(! :x)] [(! :y)] [:z]] [0 1 2]]
               [sat/solve [[3 -11] [-3] [11] [12 13]] [0 1 2]]])]
      (let [core (:core (solve model explain-all))]
        (is (:completed-shrinking? core))
        (is (= expected (mapv :index (:constraints core)))))))
  (testing "A SAT-only solver can still shrink native cardinalities"
    (let [model [(sat/exactly 1 [1 2]) [-1] [-2] [3]]
          r (sat/solve model (assoc explain-all :solver-fn #(SolverFactory/newDefault)))]
      (is (= [0 1 2] (mapv :index (get-in r [:core :constraints]))))))
  (testing "Dropping a group preserves its embedded declaration for assumption probes"
    (let [model [(AND (fd/in :x 1 2) (fd/> :x 0)) (fd/= :x 2) (fd/= :x 1)]]
      (is (= [1 2] (mapv :index (get-in (fd/solve model explain-all) [:core :constraints]))))))
  (testing "Lazy graph cuts apply to the temporary solver"
    (let [edges [[:a :b] [:b :c] [:c :a]]
          model (into [(fd/acyclic edges) :extra] edges)
          r (fd/solve model (assoc explain-all :graph-encoding :lazy))]
      (is (= [0 2 3 4] (mapv :index (get-in r [:core :constraints])))))))

(deftest tracked-source-test
  (let [model #rs/model
              [(fd/in-all [:a :b :c] 1 3)
               (fd/all-different [:a :b :c])
               (fd/= :a 1)
               (fd/= :b 1)
               (fd/= :c 3)]
        r (fd/solve model explain)
        {:keys [constraints labels assumptions completed-shrinking?]} (:core r)
        printed (with-out-str (is (nil? (sat/print-core r))))]
    (is (= :unsat (:status r)))
    (is (nil? (:solution r)))
    (is (true? completed-shrinking?))
    (is (= [] labels assumptions))
    (is (= [1 2 3] (mapv :index constraints)))
    (is (= '[(fd/all-different [:a :b :c]) (fd/= :a 1) (fd/= :b 1)]
           (mapv :form constraints)))
    (is (apply < (map :line constraints)))
    (is (every? #(pos-int? (:column %)) constraints))
    (is (every? #(.endsWith ^String (:file %) "session_test.clj") constraints))
    (is (.contains printed "session_test.clj:"))
    (is (.contains printed "(fd/= :a 1)"))
    (is (not (.contains printed "(fd/= :c 3)")))
    (let [background [(first model)]
          replay (mapv :constraint constraints)]
      (is (nil? (fd/solve (into background replay))))
      (doseq [x replay]
        (is (some? (fd/solve (into background (remove #{x} replay)))))))
    (is (not (contains? (fd/solve model report) :core))))
  (testing "Selective tracking leaves unlabeled rules in the background"
    (let [model [(fd/in-all [:a :b] 1 3)
                 (fd/all-different [:a :b])
                 #rs/track (fd/= :a 1)
                 #rs/track (fd/= :b 1)]
          core (:core (fd/solve model explain))]
      (is (= [2 3] (mapv :index (:constraints core))))))
  (testing "Generated constraints keep their values even when they share a form and line"
    (let [calls (atom 0)
          model (into [(fd/in :x 1 3)]
                      (for [n [1 2]]
                        #rs/track (fd/= :x (do (swap! calls inc) n))))
          r (fd/solve model explain)
          [a b] (get-in r [:core :constraints])
          printed (with-out-str (sat/print-core r))]
      (is (= 2 @calls))
      (is (= (select-keys a [:file :line :column :form])
             (select-keys b [:file :line :column :form])))
      (is (= [1 2] (mapv :index [a b])))
      (is (= [(fd/= :x 1) (fd/= :x 2)] (mapv :constraint [a b])))
      (is (.contains printed "=> (fd/= :x 1)"))
      (is (.contains printed "=> (fd/= :x 2)"))))
  (testing "Repeated uses of one tracked object remain separate candidates"
    (let [x #rs/track :a
          r (sat/solve-symbolic-formula [x x #rs/track (! :a)] explain)]
      (is (= [1 2] (mapv :index (get-in r [:core :constraints]))))))
  (is (thrown-with-msg? RuntimeException #"literal model vector"
                        (read-string "#rs/model (make-model)")))
  (is (thrown? ExceptionInfo (fd/solve [(OR #rs/track :a :b)])))
  (is (thrown? ExceptionInfo (fd/solve #rs/model [(sat/label :a :x) (sat/label :a :y)]))))

(deftest tracked-solvers-test
  (doseq [[solve model expected]
          [[sat/solve #rs/model [[1] [-1] [3 4]] [0 1]]
           [pb/solve-pb
            #rs/model [(pb/>= {1 4 2 3 3 2} 5) [-1] [-2] [5]] [0 1 2]]
           [sat/solve-symbolic-cnf
            #rs/model [[:x] [(! :x)] [:y :z]] [0 1]]
           [pb/solve-symbolic-pb
            #rs/model [(pb/>= {:x 4 :y 3 :z 2} 5) [(! :x)] [(! :y)]] [0 1 2]]
           [sat/solve-symbolic-formula
            #rs/model [:x (! :x) (OR :y :z)] [0 1]]
           [fd/solve
            #rs/model [(fd/in :x 1 3) (fd/= :x 1) (fd/= :x 2)] [1 2]]
           [bv/solve
            #rs/model [(bv/in :x 3) (bv/= :x 1) (bv/> :x 2)] [1 2]]]]
    (let [r (solve model explain)]
      (is (nil? (solve model)))
      (is (= :unsat (:status r)))
      (is (= expected (mapv :index (get-in r [:core :constraints]))))
      (with-open [s (sat/open-session solve model explain)]
        (is (= (:core r) (:core (sat/query-session s []))))
        (is (= (:core r) (:core (sat/query-session s [] explain-all))))
        (is (= :unsat (:status (sat/query-session s [] report)))))))
  (testing "Tracking has no effect on satisfiable models, enumeration or backbone"
    (let [model #rs/model [(fd/in-all [:x :y] 1 2) (fd/= :x 1)]]
      (is (= :sat (:status (fd/solve model explain))))
      (is (= #{{:x 1 :y 1} {:x 1 :y 2}} (set (fd/solutions model))))
      (is (= {:x 1} (fd/backbone model)))
      (is (= {:x 1 :y 2} (fd/solve model {:maximize :y})))))
  (testing "A standalone core can mix labels with tracked constraints"
    (let [model #rs/model [(fd/in-all [:x :y] 1 2)
                           (sat/label 2 (fd/= :x 1))
                           (fd/!= :x :y)
                           (fd/= :y 1)]
          r (fd/solve model explain)
          core (:core r)
          printed (with-out-str (sat/print-core r))]
      (is (= [2] (:labels core)))
      (is (= [2 3] (mapv :index (:constraints core))))
      (is (= '[(fd/!= :x :y) (fd/= :y 1)] (mapv :form (:constraints core))))
      (is (.contains printed "Label 2"))
      (is (.contains printed "(fd/= :y 1)")))))

(deftest all-constraints-solvers-test
  (doseq [[solve model expected]
          [[sat/solve [[1] [-1] [3 4]] [0 1]]
           [pb/solve-pb
            [(pb/>= {1 4 2 3 3 2} 5) [-1] [-2] [5]] [0 1 2]]
           [sat/solve-symbolic-cnf
            [[:x] [(! :x)] [:y :z]] [0 1]]
           [pb/solve-symbolic-pb
            [(pb/>= {:x 4 :y 3 :z 2} 5) [(! :x)] [(! :y)]] [0 1 2]]
           [sat/solve-symbolic-formula
            [(OR :x :y) (! :x) (! :y) :z] [0 1 2]]
           [fd/solve
            [(fd/in :x 1 3) (fd/bool :flag) (fd/= :x 1) (fd/= :x 2) :flag] [2 3]]
           [bv/solve
            [(bv/in :x 3) (bv/= :x 1) (bv/> :x 2)] [1 2]]]]
    (testing (str solve)
      (let [r (solve model explain-all)
            core (:core r)]
        (is (= :unsat (:status r)))
        (is (= {:labels [] :assumptions [] :completed-shrinking? true
                :constraints (mapv (fn [i] {:index i :constraint (model i)}) expected)}
               core))
        (with-open [s (sat/open-session solve model explain-all)]
          (is (= core (:core (sat/query-session s []))))
          (is (= {:labels [] :assumptions [] :completed-shrinking? true}
                 (:core (sat/query-session s [] explain))))
          (is (= :unsat (:status (sat/query-session s [] report))))))))
  (testing "Equal occurrences have independent indices"
    (let [r (sat/solve [[1] [1] [-1]] explain-all)]
      (is (= [1 2] (mapv :index (get-in r [:core :constraints]))))))
  (testing "A single formula stays a single candidate"
    (let [formula (AND :x (! :x))]
      (is (= [{:index 0 :constraint formula}]
             (get-in (sat/solve-symbolic-formula formula explain-all) [:core :constraints])))))
  (testing "An empty declared domain alone can explain the contradiction"
    (let [r (fd/solve [(fd/in :x 1 2) (fd/in :x 3 4) :unrelated] explain-all)]
      (is (= :unsat (:status r)))
      (is (= {:labels [] :assumptions [] :completed-shrinking? true} (:core r)))))
  (testing "Removing a grouped constraint leaves its embedded FD declarations"
    (let [model [(AND (fd/in :x 1 2) (fd/= :x 1)) (fd/= :x 2)]]
      (is (= [0 1] (mapv :index (get-in (fd/solve model explain-all) [:core :constraints])))))))

(deftest tracked-declaration-groups-test
  (doseq [model [#rs/model [(AND (fd/in :x 1 2) (fd/= :x 1)) (fd/= :x 2)]
                 [#rs/track (AND (fd/in :x 1 2) (fd/= :x 1)) #rs/track (fd/= :x 2)]]
          mode [explain explain-all]]
    (let [r (fd/solve model mode)]
      (is (= :unsat (:status r)))
      (is (get-in r [:core :completed-shrinking?]))
      (is (= [0 1] (mapv :index (get-in r [:core :constraints]))))
      (is (not (re-find #"#rolling_stones" (with-out-str (sat/print-core r)))))))
  (testing "Removing a redundant tracked group retains its declarations for other rules and assumptions"
    (let [model #rs/model [(AND (fd/in :x 1 3) (fd/bool :b) (fd/<= :x 3))
                           (fd/= :x (fd/bool->int :b))]]
      (with-open [s (sat/open-session fd/solve model explain)]
        (let [core (:core (sat/query-session s [(fd/= :x 2)]))]
          (is (= [(fd/= :x 2)] (:assumptions core)))
          (is (= [1] (mapv :index (:constraints core)))))
        (is (= {:x 1 :b true} (:solution (sat/query-session s [])))))))
  (is (thrown-with-msg? ExceptionInfo #"Cannot label declarations"
                        (fd/solve [(sat/label :bad (AND (fd/in :x 1 3) (fd/= :x 1)))]))))

(deftest compound-core-diagnostics-test
  (is (= '(fd/connected [[:a :b] :c])
         (forms/diagnostic-form (fd/connected [[:a :b] :c]))))
  (is (= '(bv/= (bv/slice (bv/xor :x (bv/not :y)) 0 1) 2)
         (forms/diagnostic-form (bv/= (bv/slice (bv/xor :x (bv/not :y)) 0 1) 2))))
  (let [sum (fd/+ [:x 0] (fd/* :y 2))]
    (is (= '(fd/all-different [(fd/+ [:x 0] (fd/* :y 2)) (fd/abs (fd/- :y))])
           (forms/diagnostic-form (fd/all-different [sum (fd/abs (fd/- :y))]))))
    (is (= '(fd/table-in [(fd/+ [:x 0] (fd/* :y 2))] [[3]])
           (forms/diagnostic-form (fd/table-in [sum] [[3]]))))
    (is (= '(fd/member (fd/if-else (fd/< :x 3) :y :z) #{1 3})
           (forms/diagnostic-form (fd/member (fd/if-else (fd/< :x 3) :y :z) [1 3])))))
  (doseq [[solve model expected]
          [[fd/solve [(fd/in-all [:x :y] 1 2) (fd/= (fd/+ :x :y) 6)] "(fd/= (fd/+ :x :y) 6)"]
           [bv/solve [(bv/in :x 4) (bv/= :x 0) (bv/bit (bv/+ :x (bv/const 1 4)) 1)]
            "(bv/bit (bv/+ :x (bv/const 1 4)) 1)"]]]
    (let [printed (with-out-str (sat/print-core (solve model explain-all)))]
      (is (.contains printed expected))
      (is (not (.contains printed "#rolling_stones"))))))

(deftest all-constraints-model-test
  (testing "Concatenated inputs are realized once, with explicit and automatic diagnostics"
    (let [calls (atom 0)
          model (concat [(fd/in-all [:x :y :z] 1 3)
                         (sat/label :row (fd/all-different [:x :y :z]))
                         #rs/track (fd/= :x 1)]
                        (for [v [:y]] (do (swap! calls inc) (fd/= v 2)))
                        [(fd/!= :z 3)])
          ordinary (:core (fd/solve model explain))
          r (fd/solve model explain-all)
          {:keys [constraints labels completed-shrinking?]} (:core r)
          printed (with-out-str (sat/print-core r))]
      (is (= [2] (mapv :index (:constraints ordinary))))
      (is (= :unsat (:status r)))
      (is completed-shrinking?)
      (is (= [:row] labels))
      (is (= [2 3 4] (mapv :index constraints)))
      (is (= '(fd/= :x 1) (:form (first constraints))))
      (is (pos-int? (:line (first constraints))))
      (is (= {:index 3 :constraint (fd/= :y 2)} (second constraints)))
      (is (.contains printed "model[3]"))
      (is (.contains printed "(fd/= :y 2)"))
      (is (not (.contains printed "nil")))
      (is (= 1 @calls))))
  (testing "Satisfiable reports and unsupported operations"
    (let [m [(fd/in :x 1 2) (fd/= :x 2)]
          r (fd/solve m explain-all)]
      (is (= :sat (:status r)))
      (is (= {:x 2} (:solution r)))
      (is (not (contains? r :core)))
      (is (thrown? ExceptionInfo (fd/solve m (assoc explain-all :maximize :x))))
      (is (thrown? ExceptionInfo (fd/backbone m explain-all)))
      (is (thrown? ExceptionInfo (fd/solutions m explain-all)))
      (with-open [s (sat/open-session fd/solve m)]
        (is (thrown? ExceptionInfo (sat/backbone-session s [] explain-all)))
        (is (not (contains? (sat/query-session s [] report) :core)))))))

(deftest print-core-test
  (testing "Automatic entries print evaluated formulas without inventing source forms"
    (let [model [(OR :x :y) (sat/at-most 0 [:x :y])]
          printed (with-out-str (sat/print-core (sat/solve-symbolic-formula model explain-all)))]
      (is (.contains printed "(sat/OR :x :y)"))
      (is (.contains printed "(sat/at-most 0 [:x :y])"))
      (is (not (.contains printed "=>")))))
  (testing "A timeout while shrinking keeps the tracked forms and their original positions"
    (doseq [[model opts] [[#rs/model [[1] [] [2]] explain]
                          [[[1] [] [2]] explain-all]]]
      (let [ta (atom false)
            r (with-redefs [pb/search! (fn [& _] (reset! ta true) {:status :timeout})]
                (sat/solve model (assoc opts :timeout-atom ta)))]
        (is @ta)
        (is (= :unsat (:status r)))
        (is (false? (get-in r [:core :completed-shrinking?])))
        ;; The empty clause alone proves infeasibility without search. Shrinking
        ;; removes [1] before the solver has to search without the empty clause.
        (is (= [1 2] (mapv :index (get-in r [:core :constraints]))))
        (is (.contains (with-out-str (sat/print-core r)) "Shrinking timed out")))))
  (is (.contains (with-out-str (sat/print-core (sat/solve [[1] [-1]] explain)))
                 "background constraints alone"))
  (is (.contains (with-out-str (sat/print-core (sat/solve [[1]] explain)))
                 "satisfiable"))
  (is (.contains (with-out-str (sat/print-core (sat/solve [[1] [-1]] report)))
                 ":return :unsat-core"))
  (is (.contains (with-out-str (sat/print-core {:status :timeout})) "timed out")))

(deftest replay-cores-test
  (let [background [(fd/in-all [:a :b] 1 3) (fd/bool :flag)]
        clues [[:different (fd/all-different [:a :b])]
               [:left (fd/= :a 1)] [:extra (fd/<= :b 2)] [false :flag]]
        b1 (fd/= :b 1)]
    (doseq [extra [[b1] [(! :flag) b1] [b1 (! :flag)] [(fd/> :b 2)] [(fd/= :b 4)]]]
      (let [entries (into clues (map-indexed vector extra))
            model (into background (map #(apply sat/label %) entries))
            {:keys [status core]} (fd/solve model explain)
            replay (mapv (into {} entries) (:labels core))]
        (is (= :unsat status))
        (is (:completed-shrinking? core))
        (is (nil? (fd/solve (into background replay))))
        (doseq [x replay]
          (is (some? (fd/solve (into background (remove #{x} replay))))))
        (when (= extra [b1])
          (is (= [:different :left 0] (:labels core))))))))

(deftest unsuccessful-optimization-stats-test
  (let [unsat [[1 2] [-1 2] [1 -2] [-1 -2]]
        r (sat/solve unsat (assoc report :minimize {1 1}))]
    (is (= :unsat (:status r)))
    (is (pos? (get-in r [:stats :conflicts])))
    (is (= 4 (get-in r [:stats :clauses])))
    (is (not (contains? (:stats r) :unsat?))))
  (doseq [model [[[1] [-1]] [[]]]]
    (let [r (sat/solve model (assoc report :minimize {1 1}))]
      (is (= :unsat (:status r)))
      (is (= [0 0 0 0] (mapv (:stats r) [:starts :decisions :propagations :conflicts]))))))

(deftest explicit-results-test
  (is (= {:status :sat :solution {} :objective nil}
         (dissoc (fd/solve [] {:return :solution-report}) :stats)))
  (is (= :unsat (:status (fd/solve [false] {:return :solution-report :timeout-atom (atom true)}))))
  (let [r (fd/solve (cons (! :escape) (gated-pigeons 6))
                    (assoc explain :timeout-on-conflicts 1))]
    (is (= :timeout (:status r)))
    (is (nil? (:solution r)))
    (is (pos? (get-in r [:stats :conflicts])))
    (is (not (contains? r :core))))
  (is (= {:status :optimal :solution {:x 0} :objective 0}
         (dissoc (fd/solve [(fd/in :x 0 3)] {:return :solution-report :minimize :x}) :stats)))
  (let [prob (concat [(fd/in :z 0 1 {:encoding :order}) (IFF :escape (fd/= :z 1))]
                     (gated-pigeons 8))]
    (doseq [allow? [false true]]
      (let [ta (atom false)
            r (fd/solve prob {:return :solution-report :minimize :z :strategy :positive :timeout-on-conflicts 20
                                     :allow-suboptimal? allow? :timeout-atom ta})]
        (is @ta)
        (is (pos? (get-in r [:stats :conflicts])))
        (is (= (if allow? :feasible :timeout) (:status r)))
        (is (= (when allow? 1) (:objective r) (:z (:solution r))))))))

(deftest permanent-lazy-cuts-test
  (let [edges [[:a :b] [:b :c] [:c :a] [:d :e] [:e :f] [:f :d]
               [:a :d] [:b :e] [:c :f]]
        triangle (take 3 edges)]
    (doseq [[graph invalid] [[(fd/connected edges) (concat [:a :d] (map ! (drop 6 edges)))]
                             [(fd/acyclic edges) triangle]
                             [(fd/tree edges) (cons :d triangle)]
                             [(fd/hcp edges) (take 6 edges)]
                             [(fd/path edges :a :c {:spanning true})
                              [[:a :b] [:b :c] [:d :e] [:e :f] [:f :d]]]]]
      (with-open [s (sat/open-session fd/solve [graph] {:graph-encoding :lazy})]
        (is (nil? (sat/query-session s invalid)))
        (doseq [as [[] [[:a :b]] [(! [:a :b])] []]]
          (let [sol (sat/query-session s as)
                reference (fd/solve (into [graph] as) {:graph-encoding :eager})]
            (is (= (boolean reference) (boolean sol)))
            (when sol
              (is (= (fd/subgraph graph sol) (fd/subgraph sol)))
              (is (every? (fn [a] (if (rolling-stones.core/not? a)
                                    (false? (get sol (:literal a))) (true? (get sol a)))) as)))))))))

(deftest lazy-circuit-retries-test
  (let [xs [:s0 :s1 :s2 :s3]
        cycles (mapv fd/= xs [1 0 3 2])
        tour (mapv fd/= xs [1 2 3 0])]
    (doseq [circuit [fd/circuit fd/subcircuit] enc [:direct :binary]]
      (with-open [s (sat/open-session fd/solve [(fd/in-all xs 0 3 {:encoding enc}) (circuit xs)]
                                      {:graph-encoding :lazy})]
        (let [bad (sat/query-session s cycles report)]
          (is (= :unsat (:status bad)))
          (is (pos? (get-in bad [:stats :lazy-cut-rounds] 0))))
        (is (= (zipmap xs [1 2 3 0]) (sat/query-session s tour)))
        (let [again (sat/query-session s cycles report)]
          (is (= :unsat (:status again)))
          (is (zero? (get-in again [:stats :lazy-cut-rounds] 0))))
        (is (some? (sat/query-session s [])))))))

(defn- int-map [xs]
  (into {} (map (fn [n] [(Math/abs (int n)) (pos? n)])) xs))

(defn- symbolic-map [xs]
  (into {} (map #(if (sat/not? %) [(:literal %) false] [% true])) xs))

(defn- exhaustive-backbone [solutions]
  (let [values (first solutions)
        fixed (into {} (filter (fn [[k v]] (every? #(= v (get % k)) solutions))) values)]
    {:fixed fixed :varying (set (remove (set (keys fixed)) (keys values)))
     :complete? true :unknown #{}}))

(defn- analysis [r]
  (select-keys r [:fixed :varying :unknown :complete?]))

(deftest common-solving-api-test
  (let [cnf [(sat/label :yes [:a]) [(! :b)] [:c [:d 1]]]
        formula [(sat/label :yes :a) (! :b) (OR :c [:d 1])]
        raw [(sat/label :yes [2]) [-5] [8 11]]]
    (doseq [[solve solutions backbone model as-map forced free extra]
            [[sat/solve sat/solutions sat/backbone raw int-map 2 8 -2]
             [pb/solve-pb pb/solutions-pb pb/backbone-pb raw int-map 2 8 -2]
             [sat/solve-symbolic-cnf sat/solutions-symbolic-cnf
              sat/backbone-symbolic-cnf cnf symbolic-map :a [:d 1] (! :a)]
             [pb/solve-symbolic-pb pb/solutions-symbolic-pb
              pb/backbone-symbolic-pb cnf symbolic-map :a [:d 1] (! :a)]
             [sat/solve-symbolic-formula sat/solutions-symbolic-formula
              sat/backbone-symbolic-formula formula symbolic-map :a [:d 1] (! :a)]
             [fd/solve fd/solutions fd/backbone formula identity :a [:d 1] (! :a)]
             [bv/solve bv/solutions bv/backbone formula identity :a [:d 1] (! :a)]]]
      (let [all (set (map as-map (solutions model)))
            expected (exhaustive-backbone all)
            result (backbone model)
            calls (atom 0)]
        (is (= 3 (count all)))
        (is (contains? all (as-map (solve model))))
        (is (= (:fixed expected) (as-map result)))
        (is (if (= as-map identity) (map? result) (vector? result)))
        (is (some? (:solver (meta result))))
        (is (= result (backbone model {:sample 3})))
        (is (= result (backbone model {:return :solution})))
        (is (= result (backbone model {:return :backbone})))
        (let [r (backbone model report)
              plain (solve model report)]
          (is (= (set (keys plain)) (set (keys (dissoc r :fixed :varying :unknown :complete?)))))
          (is (contains? all (as-map (:solution r))))
          (is (= expected (update (analysis r) :fixed as-map))))
        (is (thrown? ExceptionInfo (sat/open-session solve model {:return :results})))
        (with-open [s (sat/open-session solve model report)]
          (is (= :sat (:status (sat/query-session s []))))
          (is (contains? all (as-map (sat/query-session s [] {:return :solution}))))
          (is (= result (sat/backbone-session s []))))
        (with-open [s (sat/open-session solve model {:solver-fn #(do (swap! calls inc) (SolverFactory/newDefault))})]
          (is (sat/session? s))
          (is (= :custom (:solver (sat/stats s))))
          (is (contains? all (as-map (sat/query-session s []))))
          (is (true? (get (as-map (sat/query-session s [free])) free)))
          (let [r (sat/backbone-session s [] report)]
            (is (= :sat (:status r)))
            (is (= result (:fixed r)))
            (is (contains? r :objective))
            (is (nil? (:objective r)))
            (is (= expected (update (analysis r) :fixed as-map)))
            (is (contains? all (as-map (:solution r))))
            (is (= (:stats r) (meta (:solution r)) (meta (:fixed r)))))
          (is (= {forced true free true}
                 (as-map (sat/backbone-session s [free] {:vars [forced free free] :sample 2}))))
          (is (= (empty result) (sat/backbone-session s [] {:vars []})))
          (is (nil? (sat/backbone-session s [extra] {:vars []})))
          (is (= {:status :unsat :solution nil :objective nil}
                 (dissoc (sat/backbone-session s [extra] report) :stats)))
          (is (= 1 @calls))
          (is (= {:labels [] :assumptions [extra] :completed-shrinking? true}
                 (:core (sat/query-session s [extra free] explain))))
          (is (thrown-with-msg? ExceptionInfo #"open-session" (sat/query-session s [extra free] explain-all)))
          (let [r (sat/query-session s [extra free] report)]
            (is (= :unsat (:status r)))
            (is (nil? (:solution r)))
            (is (not (contains? r :core))))
          (is (= 1 @calls))
          (is (= result (sat/backbone-session s [])))
          (is (thrown? ExceptionInfo (solutions s)))
          (is (thrown? ExceptionInfo (sat/query-session s [:missing])))
          (is (thrown? ExceptionInfo (sat/backbone-session s [] {:vars [:missing]})))
          (is (thrown? ExceptionInfo (sat/backbone-session s [] explain)))
          (is (thrown? ExceptionInfo (sat/backbone-session s [] {:return :backbone-report})))
          (is (thrown? ExceptionInfo (sat/backbone-session s [] {:strategy :random})))
          (is (thrown? ExceptionInfo (sat/query-session s [] {:minimize []})))
          (is (thrown-with-msg? ExceptionInfo #"query-session" (solve s)))
          (is (thrown-with-msg? ExceptionInfo #"query-session" (solve s report))))
        (doseq [as [nil [] [extra]]]
          (is (thrown-with-msg? ExceptionInfo #"query-session" (solve model {:assumptions as}))))
        (is (thrown? ExceptionInfo (solve model {:return :results})))
        (is (thrown? ExceptionInfo (solve model (assoc report :backbone? true))))
        (is (thrown? ExceptionInfo (solve model {:unsat-core? true})))
        (is (thrown? ExceptionInfo (solve model (assoc report :backbone-vars []))))
        (is (thrown? ExceptionInfo (solutions model report)))
        (is (thrown? ExceptionInfo (solutions model explain)))
        (is (thrown? ExceptionInfo (backbone model explain)))
        (is (thrown? ExceptionInfo (solve model (assoc report :unsat-core? true))))
        (let [r (solve model explain)]
          (is (= :sat (:status r)))
          (is (contains? all (as-map (:solution r))))
          (is (not (contains? r :core))))
        (is (thrown? ExceptionInfo (backbone model {:return :backbone-report})))
        (is (thrown? ExceptionInfo (backbone model {:assumptions [free]})))))))

(defn- phase-of [{:keys [solver]}]
  (.getPhaseSelectionStrategy (.getOrder ^org.sat4j.minisat.core.ICDCL solver)))

(deftest backbone-strategy-test
  (let [model [[1] [-2] [3 4]]
        phases (atom [])
        real-search pb/search!
        random? #(instance? org.sat4j.minisat.orders.RandomLiteralSelectionStrategy %)]
    (with-redefs [pb/search! (fn [search & args]
                               (swap! phases conj (phase-of search))
                               (apply real-search search args))]
      (is (= [1 -2] (sat/backbone model {:vars [1 2]})))
      (is (= 2 (count @phases)))
      (is (every? random? @phases))
      (reset! phases [])
      (is (= [1 -2] (:fixed (sat/backbone model (assoc report :strategy :positive)))))
      (is (every? #(instance? org.sat4j.minisat.orders.PositiveLiteralSelectionStrategy %) @phases))
      (doseq [opts [{} {:strategy :negative} {:solver-fn #(SolverFactory/newDefault)}]]
        (with-open [s (sat/open-session sat/solve model opts)]
          (reset! phases [])
          (is (some? (sat/query-session s [])))
          (is (= [1 -2] (sat/backbone-session s [] {:vars [1 2]})))
          (is (some? (sat/query-session s [])))
          (let [[before initial probe after] @phases]
            (is (= 4 (count @phases)))
            (is (identical? before after))
            (is (identical? initial probe))
            (if (empty? opts)
              (do (is (not (random? before)))
                  (is (random? initial)))
              (is (identical? before initial)))))))
    (testing "An interrupted backbone query restores the previous strategy"
      (with-open [s (sat/open-session sat/solve model)]
        (let [original (atom nil)]
          (with-redefs [pb/search! (fn [search & args]
                                     (let [phase (phase-of search)]
                                       (if (random? phase)
                                         {:status :timeout}
                                         (do (swap! original #(or % phase))
                                             (is (identical? @original phase))
                                             (apply real-search search args)))))]
            (is (some? (sat/query-session s [])))
            (is (= {:status :timeout :solution nil :objective nil}
                   (dissoc (sat/backbone-session s [] report) :stats)))
            (is (some? (sat/query-session s [])))))))))

(deftest backbone-sampling-test
  (is (= [1 -2 4] (sat/backbone [[1] [-2] [4] [3 5]])))
  (is (= [:a (! :b)] (sat/backbone-symbolic-formula [:a (! :b) (OR :c :d)])))
  (is (= [] (sat/backbone [[1 2]] {:sample 10})))
  (doseq [n [-1 0.5 "1" nil]]
    (is (thrown? ExceptionInfo (sat/backbone [[1]] {:sample n}))))
  (doseq [solver [(SolverFactory/newDefault)
                  (org.sat4j.pb.SolverFactory/newDefault)
                  (rolling_stones.solver.NeonSolver.)]]
    (with-open [s (sat/open-session sat/solve [[1] [2 3]] {:strategy :positive :solver-fn (constantly solver)})]
      (let [order (.getOrder ^org.sat4j.minisat.core.ICDCL solver)
            original (.getPhaseSelectionStrategy order)
            phases (atom [])
            real-search pb/search!]
        (with-redefs [pb/search! (fn [& args]
                                   (swap! phases conj (.getPhaseSelectionStrategy order))
                                   (apply real-search args))]
          (is (= [1 -2 3] (sat/backbone-session s [-2] {:sample 3})))
          (is (= 5 (count @phases)))
          (is (every? #(instance? org.sat4j.minisat.orders.RandomLiteralSelectionStrategy %)
                      (take 3 (rest @phases))))
          (is (identical? original (first @phases)))
          (is (identical? original (last @phases))))
        (is (identical? original (.getPhaseSelectionStrategy order)))
        (is (= [1] (sat/backbone-session s [] {:sample 0})))))))

(deftest backbone-values-test
  (testing "A restricted backbone leaves the complete solution in the report"
    (let [model [[1] [-2] [3 5] [4]]
          r (sat/backbone model (assoc report :vars [2 3 5]))]
      (is (contains? (set (sat/solutions model)) (:solution r)))
      (is (= {:fixed [-2] :varying #{3 5} :unknown #{} :complete? true} (analysis r)))))
  (let [model [(fd/in-all [:a :b] 1 2)
               (fd/in :c 1 3)
               (fd/all-different [:a :b :c])
               (IFF :small? (fd/< :c 3))]
        base {:fixed {:c 3 :small? false} :varying #{:a :b} :unknown #{} :complete? true}]
    (with-open [s (sat/open-session fd/solve model)]
      (is (= base (analysis (sat/backbone-session s [] report))))
      (let [r (sat/backbone-session s [(fd/= :a 1)] report)]
        (is (= (:solution r) (:fixed r))))
      (is (= base (analysis (sat/backbone-session s [] report))))))
  (doseq [enc [:binary :direct :order]]
    (let [model [(fd/in [:y 0] [-1 2 6] {:encoding enc})
                 (fd/in :free [-5 0 1] {:encoding enc})
                 (fd/in :fixed 2 2) (fd/bool :bool) (fd/!= [:y 0] :free)]]
      (with-open [s (sat/open-session fd/solve model)]
        (doseq [as [[] [(fd/!= :free 0)] [(fd/= [:y 0] 2) (! :bool)] [(fd/> :free -3)] []]]
          (is (= (exhaustive-backbone (fd/solutions (into model as)))
                 (analysis (sat/backbone-session s as report))))))))
  (testing "A single counterexample settles keys outside the current batch too"
    (let [ks (mapv #(vector :x %) (range 130))
          r (sat/backbone-symbolic-formula (mapv #(IFF (first ks) %) (rest ks)) report)]
      (is (= (set ks) (:varying r)))
      (is (= 2 (get-in r [:stats :starts])))))
  (testing "Multiple batches include singleton domains and free variables"
    (let [model [(fd/in-all (mapv #(vector :x %) (range 130)) 0 0) (fd/bool :b)]
          b (fd/backbone model report)]
      (is (= 130 (count (:fixed b))))
      (is (= #{:b} (:varying b)))))
  (doseq [backbone [sat/backbone sat/backbone-symbolic-cnf sat/backbone-symbolic-formula
                    fd/backbone bv/backbone]]
    (let [r (backbone [] report)]
      (is (= :sat (:status r)))
      (is (= (if (map? (:solution r)) {} []) (:fixed r) (backbone [])))))
  (let [r (sat/backbone [[1] [-1]] report)]
    (is (= :unsat (:status r)))
    (is (nil? (sat/backbone [[1] [-1]])))
    (is (not (contains? r :fixed))))
  (is (thrown? ExceptionInfo (sat/backbone [[1 3]] {:vars [2]})))
  (is (thrown? ExceptionInfo (sat/backbone [[1 3]] {:vars [-1]})))
  (is (thrown? ExceptionInfo (fd/backbone [(fd/in :x 1 2)] {:vars :x})))
  (is (thrown? ExceptionInfo (fd/backbone [(fd/in :x 1 2)] {:maximize :x})))
  (is (thrown? ExceptionInfo (sat/label :x (bv/in :v 4)))))

(deftest invalid-bit-index-test
  (with-open [s (sat/open-session bv/solve [(bv/in :x 4)])]
    (doseq [idx [-1 4 nil 0.5 :bad] wrap [identity !]]
      (let [a (wrap (bv/->BVBit :x idx))]
        (is (= {:option :assumptions :assumption a}
               (try (sat/query-session s [a])
                    (catch ExceptionInfo e (ex-data e)))))))
    (is (= 8 (:x (sat/query-session s [(bv/bit :x 3) (bv/= :x 8)]))))))

(deftest bitvector-assumptions-test
  (let [model [(bv/in-all [:x :y] 3) (bv/bit :y 1) (IFF :flag (bv/< :x 4))]
        all (set (bv/solutions model))]
    (with-open [s (sat/open-session bv/solve model)]
      (is (= 6 (:bv-bits (bv/stats s))))
      (is (= (sat/stats s) (bv/stats s)))
      (is (= #{:x :y :flag} (:varying (sat/backbone-session s [] report))))
      (doseq [op [bv/= bv/!= bv/< bv/<= bv/> bv/>=]
              val [-1 0 2 7 9 (bv/const 4 3)]
              reverse? [true false]]
        (let [as [(if reverse? (op val :x) (op :x val))
                  (if reverse? (bv/bit :y 2) (! (bv/bit :y 0)))]
              expected (set (bv/solutions (into model as)))
              r (sat/backbone-session s as report)]
          (if (empty? expected)
            (is (= :unsat (:status r)))
            (do
              (is (contains? expected (:solution r)))
              (is (= (exhaustive-backbone expected) (analysis r)))))))
      (doseq [bad [(bv/= :x :y) (bv/= :x (bv/const 4 4)) (bv/bit :x 3)
                   (bv/bit :z 0) (bv/< (bv/+ :x 1) 3)]]
        (is (thrown? ExceptionInfo (sat/query-session s [bad]))))
      (is (contains? all (sat/query-session s [])))))
  (let [v (bigint (.shiftLeft java.math.BigInteger/ONE 75))
        r (with-open [s (sat/open-session bv/solve [(bv/in :wide 80)])]
            (sat/backbone-session s [(bv/= :wide v)] report))]
    (is (= {:wide v} (:fixed r)))))

(deftest report-optimization-test
  (doseq [[solve model obj] [[sat/solve [[1 2]] [1 2]]
                             [sat/solve-symbolic-cnf [[:x :y]] [:x :y]]
                             [sat/solve-symbolic-formula [(OR :x :y)] [:x :y]]
                             [fd/solve [(fd/in :x 1 3)] :x]
                             [bv/solve [(bv/in :x 2) (bv/> :x 0)] :x]]]
    (let [r (solve model (assoc report :minimize obj))]
      (is (= :optimal (:status r)))
      (is (= 1 (:objective r) (:objective (meta (:solution r)))))
      (is (= (:stats r) (meta (:solution r)))))
    (is (thrown? ExceptionInfo (solve model (assoc explain :minimize obj))))))

(deftest interrupted-backbone-test
  (testing "A timeout during sampling restores the session strategy and yields no default result"
    (let [solver (SolverFactory/newDefault)
          real-search pb/search!]
      (with-open [s (sat/open-session sat/solve [[1] [2 3]] {:strategy :negative :solver-fn (constantly solver)})]
        (let [order (.getOrder ^org.sat4j.minisat.core.ICDCL solver)
              previous (.getPhaseSelectionStrategy order)]
          (with-redefs [pb/search! (fn [& args]
                                     (if (identical? previous (.getPhaseSelectionStrategy order))
                                       (apply real-search args)
                                       {:status :timeout}))]
            (is (nil? (sat/backbone-session s [-2] {:sample 1})))
            (is (identical? previous (.getPhaseSelectionStrategy order))))
          (is (= [1] (sat/backbone-session s [])))))))
  (let [escape-only (assoc report :vars [:escape] :timeout-on-conflicts 1)]
    (with-open [s (sat/open-session sat/solve-symbolic-formula (gated-pigeons 6) {:strategy :positive})]
      (let [ta (atom false)
            r (sat/backbone-session s [] (assoc escape-only :timeout-atom ta))]
        (is @ta)
        (is (= :sat (:status r)))
        (is (true? (get (symbolic-map (:solution r)) :escape)))
        (is (= {:fixed [] :varying #{} :unknown #{:escape} :complete? false} (analysis r)))
        (is (not (contains? r :core))))
      (let [r (sat/backbone-session s [(! :escape)] escape-only)]
        (is (= :timeout (:status r)))
        (is (not (contains? r :fixed)))
        (is (not (contains? r :core))))
      (let [r (sat/backbone-session s [] (dissoc escape-only :timeout-on-conflicts))]
        (is (= [:escape] (:fixed r)))
        (is (true? (:complete? r))))))
  (testing "Keep completed batches when a subsequent probe times out"
    (let [ks (mapv #(vector :cell %) (range 65))
          model (mapv #(vector %) ks)
          ta (atom false)
          calls (atom 0)
          real-search pb/search!]
      (with-open [s (sat/open-session sat/solve-symbolic-cnf model)]
        (with-redefs [pb/search! (fn [& args]
                                   (if (= 3 (swap! calls inc))
                                     (do (reset! ta true) {:status :timeout})
                                     (apply real-search args)))]
          (let [r (sat/backbone-session s [] (assoc report :vars ks :timeout-atom ta))]
            (is (= (set (take 64 ks)) (set (:fixed r))))
            (is (= #{(last ks)} (:unknown r)))
            (is (false? (:complete? r)))))
        (is (= 65 (count (sat/backbone-session s []))))))))

(deftest backbone-lazy-graph-test
  (let [xs [:s0 :s1 :s2 :s3]
        model [(fd/in-all xs 0 3 {:encoding :binary}) (fd/circuit xs)]]
    (with-open [s (sat/open-session fd/solve model {:graph-encoding :lazy})]
      (doseq [as [[] [(fd/= :s0 1)] [(fd/= :s0 2) (fd/= :s2 3)] []]]
        (let [all (set (fd/solutions (into model as) {:graph-encoding :eager}))
              r (sat/backbone-session s as report)]
          (is (contains? all (:solution r)))
          (is (= (exhaustive-backbone all) (analysis r))))))))
