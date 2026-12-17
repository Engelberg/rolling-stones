(ns rolling-stones.puzzle-benchmarks
  "Independent instances inspired by Plethora of Puzzles. Each builder returns
   a realized model and a rule checker. SAT checkers take the set of true keys.
   FD checkers take the decoded solution map."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat]
            [rolling-stones.fd :as fd]))

(defn- transpose [grid]
  (apply mapv vector grid))

;; Dominosa. Use a SAT variable for every possible placement, with ordinary
;; integer clauses of different lengths for the two exact-cover requirements.
(def ^:private pips
  [[8 3 4 10 11 0 6 6 12 11 4 3 8 9]
   [1 11 5 6 3 11 2 6 4 6 1 12 9 2]
   [8 8 5 10 0 3 2 7 12 12 10 5 7 4]
   [11 4 5 6 8 3 7 0 1 7 12 11 5 4]
   [9 1 8 2 11 2 9 0 5 8 6 11 6 7]
   [3 6 0 9 4 3 0 5 6 1 8 10 9 10]
   [10 0 1 1 8 6 6 12 1 0 12 5 1 3]
   [7 10 8 2 1 0 9 11 9 3 4 11 2 1]
   [5 3 11 4 10 6 4 8 9 12 0 10 12 2]
   [1 5 2 5 8 12 9 4 2 0 9 10 2 2]
   [1 3 7 10 8 7 12 9 7 7 9 5 10 12]
   [0 12 11 10 11 5 8 1 7 5 4 4 2 2]
   [9 3 0 7 3 7 6 4 0 3 12 7 10 11]])

(defn- one-of [ids]
  (cons (vec ids) (for [a ids b ids :when (< a b)] [(- a) (- b)])))

(defn dominosa []
  (let [rows (count pips)
        cols (count (first pips))
        cells (vec (for [r (range rows) c (range cols)] [r c]))
        edges (vec (for [[r c :as p] cells
                         q [[r (inc c)] [(inc r) c]]
                         :when (get-in pips q)]
                     [p q]))
        ids (range 1 (inc (count edges)))
        edge #(edges (dec %))
        pair (fn [id] (sort (map #(get-in pips %) (edge id))))
        pairs (for [a (range rows) b (range a rows)] [a b])
        by-pair (group-by pair ids)
        by-cell (reduce (fn [m id]
                          (reduce #(update %1 %2 (fnil conj []) id) m (edge id)))
                        {} ids)
        groups (concat (map by-cell cells) (map by-pair pairs))]
    {:model (into [] (mapcat one-of) groups)
     :verify (fn [chosen]
               (and (= (frequencies cells) (frequencies (mapcat edge chosen)))
                    (= (frequencies pairs) (frequencies (map pair chosen)))))}))

;; Lights Out. Each press toggles a cross. The symbolic input is a tree of
;; XORs and negations. Check by replaying the presses on the original board.
(defn lights-out []
  (let [board ["0100001100" "1011000111" "0111101001"
               "0011110001" "0001010100" "0011000110"]
        cells (vec (for [r (range (count board)) c (range (count (board r)))] [r c]))
        lit (into #{} (filter #(= \1 (get-in board %))) cells)
        cross (fn [[r c :as p]]
                (filterv #(get-in board %)
                         [p [(dec r) c] [(inc r) c] [r (dec c)] [r (inc c)]]))
        toggle (fn [on p] (if (on p) (disj on p) (conj on p)))]
    {:model (mapv (fn [p]
                    (let [parity (reduce sat/XOR (cross p))]
                      (if (lit p) parity (sat/! parity))))
                  cells)
     :verify (fn [presses]
               (empty? (reduce toggle lit (mapcat cross presses))))}))

;; A monochrome Nonogram. Compile the run lengths into regular languages.
;; The verifier reads runs directly from the decoded rows and columns.
(defn nonogram []
  (let [rows [[1] [3] [5] [2 2] [1 1 1] [2 2] [7] [9] [3 3] [4 4]
              [2 7 2] [1 1 1 1] [2 2] [3] [1]]
        cols [[] [3] [3] [3] [8] [2 3 3] [2 2 1 2] [3 1 2 1 2]
              [2 2 1 2] [2 3 3] [8] [3] [3] [3] []]
        grid (mapv (fn [r] (mapv #(vector r %) (range (count cols)))) (range (count rows)))
        lines (into grid (transpose grid))
        clues (into rows cols)
        pattern (fn [runs]
                  (if (empty? runs)
                    "0*"
                    (str "0*" (str/join "0+" (map #(apply str (repeat % "1")) runs)) "0*")))]
    {:model (into [(fd/in-all (vec (mapcat identity grid)) 0 1)]
                  (mapv #(fd/regular %1 (pattern %2)) lines clues))
     :verify (fn [sol]
               (every? (fn [[line clue]]
                         (let [bits (mapv sol line)]
                           (and (every? #{0 1} bits)
                                (= clue (->> (partition-by identity bits)
                                             (filter #(= 1 (first %))) (map count))))))
                       (map vector lines clues)))}))

;; Mastermind. Guess scores count exact positions and misplaced pegs. Repeated
;; colors require multiplicities, and each peg can contribute at most once.
(defn mastermind []
  (let [clues [[[1 0 0 3 4 1 3 2] 3 4]
               [[3 4 0 3 1 4 5 1] 3 4]
               [[0 4 1 4 4 3 2 1] 1 4]
               [[5 3 1 2 1 3 2 1] 1 4]
               [[0 4 2 5 4 3 1 3] 0 6]
               [[1 4 4 3 5 5 3 0] 3 3]
               [[1 3 2 2 3 5 1 3] 0 5]
               [[2 5 3 2 1 5 1 2] 0 4]
               [[5 3 5 0 5 2 1 0] 1 4]
               [[0 4 4 4 4 5 5 5] 1 2]]
        code (mapv #(vector :peg %) (range 8))
        counts (mapv #(vector :count %) (range 6))
        valid-score? (fn [answer [guess exact misplaced]]
                       (let [misses (remove (fn [[a b]] (= a b)) (map vector answer guess))
                             available (frequencies (map first misses))]
                         (and (= exact (- (count code) (count misses)))
                              (= misplaced
                                 (reduce + (for [[c n] (frequencies (map second misses))]
                                             (min n (get available c 0))))))))
        score (fn [[guess exact misplaced]]
                [(fd/= (fd/sum (mapv fd/= code guess)) exact)
                 (fd/= (fd/sum (mapv (fn [[c n]] (fd/min-of (counts c) n))
                                     (frequencies guess)))
                       (+ exact misplaced))])]
    {:model (into [(fd/in-all code 0 5) (fd/in-all counts 0 8)
                   (fd/cardinality code (zipmap (range 6) counts) {:closed true})]
                  (mapcat score) clues)
     :verify (fn [sol]
               (let [answer (mapv sol code)]
                 (and (every? #{0 1 2 3 4 5} answer)
                      (every? #(valid-score? answer %) clues))))}))

;; Binairo. Boolean cells participate both in clauses that forbid triples
;; and in arithmetic constraints that balance and distinguish whole lines.
(defn binairo []
  (let [board ["0.10..0..0.." "..0.10.101.." ".0....10.001" ".010..0....."
               "0101...0.110" ".011........" "...0.0..1..1" "...1....0..."
               "1.1...1....." ".1.0.1.....1" ".0.........0" "....0..01.0."]
        n (count board)
        grid (mapv (fn [r] (mapv #(keyword (str "b" r "-" %)) (range n))) (range n))
        cells (vec (mapcat identity grid))
        clues (into {} (for [[k v] (map vector cells (mapcat seq board)) :when (not= v \.)]
                         [k (= v \1)]))
        cols (transpose grid)
        lines (into grid cols)
        different (for [axis [grid cols] i (range n) j (range i)]
                    (apply sat/OR (mapv fd/!= (axis i) (axis j))))
        triples (for [line lines [a b c] (partition 3 1 line)]
                  [(sat/OR a b c) (sat/OR (sat/! a) (sat/! b) (sat/! c))])
        valid? (fn [line]
                 (and (every? boolean? line)
                      (= (quot n 2) (count (filter true? line)))
                      (every? #(< (count %) 3) (partition-by identity line))))]
    {:model (vec (concat [(fd/bool-all cells)]
                         (map #(fd/= (fd/sum %) (quot n 2)) lines)
                         (mapcat identity triples)
                         different
                         (for [k cells :when (contains? clues k)] (if (clues k) k (sat/! k)))))
     :verify (fn [sol]
               (let [rows (mapv #(mapv sol %) grid)
                     cols (transpose rows)]
                 (and (= clues (select-keys sol (keys clues)))
                      (apply distinct? rows) (apply distinct? cols)
                      (every? valid? (concat rows cols)))))}))
