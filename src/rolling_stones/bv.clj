(ns rolling-stones.bv
  (:refer-clojure :exclude [= != < <= > >= + - * and or not concat])
  (:require [better-cond.core :as b]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]
            [rolling-stones.session :as session]))

;; ---------------------------------------------------------------------------
;; Low-level Tseitin bit-circuit primitives (operating on a pb compile ctx)
;; Shared by rolling-stones.bv and rolling-stones.fd (nonlinear multiplication)
;; ---------------------------------------------------------------------------

(defn lit-not
  "Experimental. Negate a symbolic literal or boolean constant."
  [l]
  (cond
    (true? l) false
    (false? l) true
    :else (sat/negate l)))

(defn- lit-order?
  "Canonical deterministic ordering between two symbolic literals for commutative gate CSE."
  [a b]
  (let [ha (int (hash a))
        hb (int (hash b))]
    (if (not= ha hb)
      (clojure.core/< ha hb)
      (clojure.core/<= (compare (str a) (str b)) 0))))

(defn- lit-pair-key [op a b]
  (if (lit-order? a b) [op a b] [op b a]))

(defn- lit-triple-key [op a b c]
  (let [[a b] (if (lit-order? a b) [a b] [b a])
        [b c] (if (lit-order? b c) [b c] [c b])
        [a b] (if (lit-order? a b) [a b] [b a])]
    [op a b c]))

(defn- gc-get [^java.util.HashMap gc ek]
  (when ek (.get gc ek)))

(defn- gc-put! [^java.util.HashMap gc ek v]
  (when ek (.put gc ek v))
  v)

(defn bit-and!
  "Experimental. Emit full Tseitin CNF for (a AND b) and return resulting literal/boolean."
  [ctx a b]
  (cond
    (clojure.core/or (false? a) (false? b)) false
    (true? a) b
    (true? b) a
    (clojure.core/= a b) a
    (clojure.core/= a (lit-not b)) false
    :else
    (let [^java.util.HashMap gc (:gate-cache ctx)
          ek (when gc (pb/equiv-key (lit-pair-key :and a b)))]
      (if-let [cached (gc-get gc ek)]
        cached
        (let [r (pb/fresh-aux! ctx)]
          (pb/emit-clause! ctx [(sat/! r) a])
          (pb/emit-clause! ctx [(sat/! r) b])
          (pb/emit-clause! ctx [r (lit-not a) (lit-not b)])
          (pb/emit-gate! ctx 1 r a b)
          (gc-put! gc ek r))))))

(defn bit-or!
  "Experimental. Emit full Tseitin CNF for (a OR b) and return resulting literal/boolean."
  [ctx a b]
  (cond
    (clojure.core/or (true? a) (true? b)) true
    (false? a) b
    (false? b) a
    (clojure.core/= a b) a
    (clojure.core/= a (lit-not b)) true
    :else
    ;; De Morgan normalization shares structural cache with bit-and! with identical clause count
    (lit-not (bit-and! ctx (lit-not a) (lit-not b)))))

(defn bit-xor!
  "Experimental. Emit full Tseitin CNF for (a XOR b) and return resulting literal/boolean."
  [ctx a b]
  (cond
    (false? a) b
    (false? b) a
    (true? a) (lit-not b)
    (true? b) (lit-not a)
    (clojure.core/= a b) false
    (clojure.core/= a (lit-not b)) true
    :else
    (let [na? (sat/not? a)
          nb? (sat/not? b)
          ba (if na? (:literal a) a)
          bb (if nb? (:literal b) b)
          flip? (not= na? nb?)
          ^java.util.HashMap gc (:gate-cache ctx)
          ek (when gc (pb/equiv-key (lit-pair-key :xor ba bb)))
          r (clojure.core/or (gc-get gc ek)
                (let [r (pb/fresh-aux! ctx)
                      nba (lit-not ba)
                      nbb (lit-not bb)]
                  (pb/emit-clause! ctx [(sat/! r) nba nbb])
                  (pb/emit-clause! ctx [(sat/! r) ba bb])
                  (pb/emit-clause! ctx [r nba bb])
                  (pb/emit-clause! ctx [r ba nbb])
                  (pb/emit-gate! ctx 2 r ba bb)
                  (gc-put! gc ek r)))]
      (if flip? (lit-not r) r))))

(defn half-add!
  "Experimental. Return [sum carry] for bits a and b."
  [ctx a b]
  [(bit-xor! ctx a b) (bit-and! ctx a b)])

(defn full-add!
  "Experimental. Return [sum cout] for bits a, b and cin.
   Uses direct 3-input XOR + majority clauses with zero intermediate aux vars."
  [ctx a b cin]
  (cond
    (false? cin) (half-add! ctx a b)
    (false? a)   (half-add! ctx b cin)
    (false? b)   (half-add! ctx a cin)
    (true? cin)  [(lit-not (bit-xor! ctx a b)) (bit-or! ctx a b)]
    (true? a)    [(lit-not (bit-xor! ctx b cin)) (bit-or! ctx b cin)]
    (true? b)    [(lit-not (bit-xor! ctx a cin)) (bit-or! ctx a cin)]
    (clojure.core/= a b)            [cin a]
    (clojure.core/= a (lit-not b))  [(lit-not cin) cin]
    (clojure.core/= a cin)          [b a]
    (clojure.core/= a (lit-not cin)) [(lit-not b) b]
    (clojure.core/= b cin)          [a b]
    (clojure.core/= b (lit-not cin)) [(lit-not a) a]
    :else
    (let [^java.util.HashMap gc (:gate-cache ctx)
          ek (when gc (pb/equiv-key (lit-triple-key :fa a b cin)))]
      (if-let [cached (gc-get gc ek)]
        cached
        (let [s (pb/fresh-aux! ctx)
              cout (pb/fresh-aux! ctx)
              na (lit-not a) nb (lit-not b) nc (lit-not cin)
              ns (sat/! s) nco (sat/! cout)]
          ;; s <=> a XOR b XOR cin (8 clauses)
          (pb/emit-clause! ctx [ns a b cin])
          (pb/emit-clause! ctx [ns a nb nc])
          (pb/emit-clause! ctx [ns na b nc])
          (pb/emit-clause! ctx [ns na nb cin])
          (pb/emit-clause! ctx [s a b nc])
          (pb/emit-clause! ctx [s a nb cin])
          (pb/emit-clause! ctx [s na b cin])
          (pb/emit-clause! ctx [s na nb nc])
          ;; cout <=> MAJ(a, b, cin) (6 ternary clauses)
          (pb/emit-clause! ctx [nco a b])
          (pb/emit-clause! ctx [nco a cin])
          (pb/emit-clause! ctx [nco b cin])
          (pb/emit-clause! ctx [cout na nb])
          (pb/emit-clause! ctx [cout na nc])
          (pb/emit-clause! ctx [cout nb nc])
          (pb/emit-gate! ctx 3 s a b cin)
          (pb/emit-gate! ctx 4 cout a b cin)
          (gc-put! gc ek [s cout]))))))

(defn add-unsigned-bits!
  "Experimental. Ripple-carry unsigned adder for LSB-first bit vectors xs and ys.
   If max-width is provided, truncates output to max-width bits (modular addition);
   otherwise includes the final carry bit if non-false."
  ([ctx xs ys] (add-unsigned-bits! ctx xs ys nil))
  ([ctx xs ys max-width]
   (let [nx (count xs)
         ny (count ys)
         n (if max-width (int max-width) (max nx ny))]
     (loop [i 0
            cin false
            acc (transient [])]
       (if (clojure.core/< i n)
         (let [a (if (clojure.core/< i nx) (nth xs i) false)
               b (if (clojure.core/< i ny) (nth ys i) false)
               [s cout] (full-add! ctx a b cin)]
           (recur (inc i) cout (conj! acc s)))
         (let [res (if (clojure.core/and (nil? max-width) (clojure.core/not (false? cin)))
                     (conj! acc cin)
                     acc)]
           (persistent! res)))))))

(defn mul-unsigned-bits!
  "Experimental. Shift-and-add unsigned multiplier for LSB-first bit vectors a-bits and b-bits.
   Uses a balanced binary tree of ripple-carry adders.
   If max-width is provided, truncates to max-width bits (modular multiplication);
   otherwise returns exact product bitvector (up to |a| + |b| bits)."
  ([ctx a-bits b-bits] (mul-unsigned-bits! ctx a-bits b-bits nil))
  ([ctx a-bits b-bits max-width]
   (let [na (count a-bits)
         nb (count b-bits)
         limit (if max-width (int max-width) (clojure.core/+ na nb))
         partials
         (into []
               (for [j (range (min nb limit))
                     :let [bj (nth b-bits j)]
                     :when (clojure.core/not (false? bj))
                     :let [row-len (min (clojure.core/+ j na) limit)
                           row (into (vec (repeat j false))
                                     (for [i (range (clojure.core/- row-len j))]
                                       (bit-and! ctx (nth a-bits i) bj)))]
                     :when (some #(clojure.core/not (false? %)) row)]
                 row))]
     (cond
       (empty? partials)
       (if max-width (vec (repeat max-width false)) [false])

       :else
       ;; Balanced binary tree reduction
       (loop [rows partials]
         (if (clojure.core/= (count rows) 1)
           (let [r (first rows)]
             (if max-width
               (if (clojure.core/< (count r) max-width)
                 (into r (repeat (clojure.core/- max-width (count r)) false))
                 (subvec r 0 max-width))
               r))
           (let [next-rows
                 (loop [i 0 acc (transient [])]
                   (cond
                     (clojure.core/>= i (count rows)) (persistent! acc)
                     (clojure.core/= i (dec (count rows))) (persistent! (conj! acc (nth rows i)))
                     :else (recur (clojure.core/+ i 2)
                                  (conj! acc (add-unsigned-bits! ctx
                                                                 (nth rows i)
                                                                 (nth rows (inc i))
                                                                 max-width)))))]
             (recur next-rows))))))))

(defn ult-bits!
  "Experimental. Emit unsigned less-than (xs < ys) for equal-width LSB-first bit vectors.
   Returns a symbolic literal / boolean representing (xs < ys)."
  [ctx xs ys]
  ;; Borrow chain from LSB to MSB:
  ;; borrow_0 = false
  ;; borrow_{i+1} = MAJ(!x_i, y_i, borrow_i)
  (let [n (max (count xs) (count ys))]
    (loop [i 0
           borrow false]
      (if (clojure.core/< i n)
        (let [xi (if (clojure.core/< i (count xs)) (nth xs i) false)
              yi (if (clojure.core/< i (count ys)) (nth ys i) false)
              nxi (lit-not xi)
              next-b (cond
                       (false? borrow) (bit-and! ctx nxi yi)
                       (true? borrow)  (bit-or! ctx nxi yi)
                       (false? nxi)    (bit-and! ctx yi borrow)
                       (true? nxi)     (bit-or! ctx yi borrow)
                       (false? yi)     (bit-and! ctx nxi borrow)
                       (true? yi)      (bit-or! ctx nxi borrow)
                       (clojure.core/= nxi yi)              nxi
                       (clojure.core/= nxi (lit-not yi))    borrow
                       (clojure.core/= nxi borrow)          nxi
                       (clojure.core/= nxi (lit-not borrow)) yi
                       (clojure.core/= yi borrow)           yi
                       (clojure.core/= yi (lit-not borrow)) nxi
                       :else
                       (let [^java.util.HashMap gc (:gate-cache ctx)
                             ek (when gc (pb/equiv-key (lit-triple-key :maj nxi yi borrow)))]
                         (if-let [cached (gc-get gc ek)]
                           cached
                           (let [b (pb/fresh-aux! ctx)
                                 nb (sat/! b)
                                 nbi (lit-not borrow)]
                             ;; b <=> MAJ(nxi, yi, borrow)
                             (pb/emit-clause! ctx [nb nxi yi])
                             (pb/emit-clause! ctx [nb nxi borrow])
                             (pb/emit-clause! ctx [nb yi borrow])
                             (pb/emit-clause! ctx [b xi (lit-not yi)])
                             (pb/emit-clause! ctx [b xi nbi])
                             (pb/emit-clause! ctx [b (lit-not yi) nbi])
                             (pb/emit-gate! ctx 4 b nxi yi borrow)
                             (gc-put! gc ek b)))))]
          (recur (inc i) next-b))
        borrow))))

(defn eq-bits!
  "Experimental. Emit (xs = ys) as a Boolean formula (or directly post it when posting)."
  [xs ys]
  (let [n (max (count xs) (count ys))]
    (apply sat/AND
           (for [i (range n)
                 :let [xi (if (clojure.core/< i (count xs)) (nth xs i) false)
                       yi (if (clojure.core/< i (count ys)) (nth ys i) false)]]
             (sat/IFF xi yi)))))

;; ---------------------------------------------------------------------------
;; Public Bitvector AST & Constructors
;; ---------------------------------------------------------------------------

(defrecord BVDecl [vars width]
  sat/IDeclaration (-declaration? [_] true))
(defrecord BVConst [val width])
(defrecord BVAnd [exprs])
(defrecord BVOr [exprs])
(defrecord BVXor [exprs])
(defrecord BVNot [expr])
(defrecord BVAdd [exprs])
(defrecord BVSub [lhs rhs])
(defrecord BVNeg [expr])
(defrecord BVMul [lhs rhs])
(defrecord BVShift [expr shift]) ; shift > 0 => shl, shift < 0 => shr
(defrecord BVRotate [expr shift]) ; shift > 0 => rol, shift < 0 => ror
(defrecord BVConcat [hi lo])
(defrecord BVSlice [expr lo hi])

;; Reifiable relations & bit extraction
(defrecord BVEq [lhs rhs])
(defrecord BVNe [lhs rhs])
(defrecord BVUlt [lhs rhs])
(defrecord BVUle [lhs rhs])
(defrecord BVUgt [lhs rhs])
(defrecord BVUge [lhs rhs])
(defrecord BVBit [expr idx])

(doseq [[relation op] [[BVEq 'bv/=] [BVNe 'bv/!=] [BVUlt 'bv/<]
                       [BVUle 'bv/<=] [BVUgt 'bv/>] [BVUge 'bv/>=]
                       [BVSub 'bv/-] [BVMul 'bv/*]]]
  (defmethod sat/diagnostic-form relation [{:keys [lhs rhs]}]
    (list op (sat/diagnostic-form lhs) (sat/diagnostic-form rhs))))

(doseq [[node op] [[BVAnd 'bv/and] [BVOr 'bv/or] [BVXor 'bv/xor] [BVAdd 'bv/+]]]
  (defmethod sat/diagnostic-form node [{:keys [exprs]}]
    (cons op (mapv sat/diagnostic-form exprs))))

(doseq [[node op] [[BVNot 'bv/not] [BVNeg 'bv/-]]]
  (defmethod sat/diagnostic-form node [{:keys [expr]}]
    (list op (sat/diagnostic-form expr))))

(defmethod sat/diagnostic-form BVConst [{:keys [val width]}]
  (list 'bv/const val width))

(defmethod sat/diagnostic-form BVShift [{:keys [expr shift]}]
  (list 'bv/shift (sat/diagnostic-form expr) shift))

(defmethod sat/diagnostic-form BVRotate [{:keys [expr shift]}]
  (list 'bv/rol (sat/diagnostic-form expr) shift))

(defmethod sat/diagnostic-form BVConcat [{:keys [hi lo]}]
  (list 'bv/concat (sat/diagnostic-form hi) (sat/diagnostic-form lo)))

(defmethod sat/diagnostic-form BVSlice [{:keys [expr lo hi]}]
  (list 'bv/slice (sat/diagnostic-form expr) lo hi))

(defmethod sat/diagnostic-form BVBit [{:keys [expr idx]}]
  (list 'bv/bit (sat/diagnostic-form expr) idx))

;; Internal SAT literal marker for bitvector variables
(defrecord BVBitLit [var bit])

(extend-protocol sat/ILibraryNode
  BVDecl   (-library-node? [_] true)
  BVConst  (-library-node? [_] true)
  BVAnd    (-library-node? [_] true)
  BVOr     (-library-node? [_] true)
  BVXor    (-library-node? [_] true)
  BVNot    (-library-node? [_] true)
  BVAdd    (-library-node? [_] true)
  BVSub    (-library-node? [_] true)
  BVNeg    (-library-node? [_] true)
  BVMul    (-library-node? [_] true)
  BVShift  (-library-node? [_] true)
  BVRotate (-library-node? [_] true)
  BVConcat (-library-node? [_] true)
  BVSlice  (-library-node? [_] true)
  BVEq     (-library-node? [_] true)
  BVNe     (-library-node? [_] true)
  BVUlt    (-library-node? [_] true)
  BVUle    (-library-node? [_] true)
  BVUgt    (-library-node? [_] true)
  BVUge    (-library-node? [_] true)
  BVBit    (-library-node? [_] true)
  BVBitLit (-library-node? [_] true))

(extend-protocol sat/IInternalLit
  BVBitLit (-internal-lit? [_] true))

(defn- reject-bv-expr-in-bool-pos! [x]
  (throw (ex-info (str "Bitvector expression or declaration cannot be used directly as a Boolean constraint: "
                       (pr-str x)
                       " (did you forget a comparison like bv/=, bv/<, ...?)")
                  {:expr x})))

(extend-protocol pb/IBooleanFormula
  BVBitLit
  (post-formula [this ctx polarity]
    (pb/emit-clause! ctx [(if (clojure.core/= polarity :pos) this (sat/negate this))]))
  (reify-formula [this _ctx _polarity] this)

  BVDecl
  (post-formula [this _ctx _polarity] (reject-bv-expr-in-bool-pos! this))
  (reify-formula [this _ctx _polarity] (reject-bv-expr-in-bool-pos! this)))

(doseq [cls [BVConst BVAnd BVOr BVXor BVNot BVAdd BVSub BVNeg
             BVMul BVShift BVRotate BVConcat BVSlice]]
  (extend cls
    pb/IBooleanFormula
    {:post-formula  (fn [this _ctx _polarity] (reject-bv-expr-in-bool-pos! this))
     :reify-formula (fn [this _ctx _polarity] (reject-bv-expr-in-bool-pos! this))}))

(defn decl?
  "Returns true if x is a bitvector declaration (created with `bv/in` or `bv/in-all`)."
  [x]
  (instance? BVDecl x))

(defn expr?
  "Returns true if x is a bitvector expression record."
  [x]
  (clojure.core/or (instance? BVConst x)
                   (instance? BVAnd x)
                   (instance? BVOr x)
                   (instance? BVXor x)
                   (instance? BVNot x)
                   (instance? BVAdd x)
                   (instance? BVSub x)
                   (instance? BVNeg x)
                   (instance? BVMul x)
                   (instance? BVShift x)
                   (instance? BVRotate x)
                   (instance? BVConcat x)
                   (instance? BVSlice x)))

(defn- validate-width! [width context-map]
  (when-not (clojure.core/and (integer? width)
                              (clojure.core/pos? width)
                              (clojure.core/<= width Integer/MAX_VALUE))
    (throw (ex-info (str "Bitvector width must be a positive 32-bit integer, got " (pr-str width))
                    (assoc context-map :width width))))
  (int width))

(defn- reserved-bv-var-key? [k]
  (clojure.core/or (nil? k)
                   (boolean? k)
                   (number? k)
                   (sat/library-node? k)))

(defn- validate-bv-var-key! [k]
  (when (reserved-bv-var-key? k)
    (throw (ex-info (str "Invalid bitvector variable key " (pr-str k)
                         ": numbers, booleans, nil, and formula/expression/constraint records cannot be used "
                         "as bitvector variable keys (use a keyword or tagged vector such as [:x 1])")
                    {:var k})))
  k)

(defn in
  "Declare a bitvector variable of `width` bits (unsigned 0 .. 2^width - 1)."
  [var-key width]
  (validate-bv-var-key! var-key)
  (->BVDecl [var-key] (validate-width! width {:var var-key})))

(defn in-all
  "Bulk-declare bitvector variables of `width` bits."
  [var-keys width]
  (let [vs (vec var-keys)]
    (doseq [v vs] (validate-bv-var-key! v))
    (->BVDecl vs (validate-width! width {:vars vs}))))

(defn const
  "Construct a constant bitvector of `width` bits with unsigned value `val`."
  [val width]
  (when-not (integer? val)
    (throw (ex-info (str "bv/const value must be an integer, got " (pr-str val))
                    {:val val :width width})))
  (->BVConst (pb/->num val) (validate-width! width {:val val})))

(defn and
  "Bitwise AND of one or more bitvector expressions."
  [& exprs]
  (->BVAnd (vec exprs)))

(defn or
  "Bitwise OR of one or more bitvector expressions."
  [& exprs]
  (->BVOr (vec exprs)))

(defn xor
  "Bitwise XOR of one or more bitvector expressions."
  [& exprs]
  (->BVXor (vec exprs)))

(defn not
  "Bitwise NOT (one's complement) of a bitvector expression."
  [expr]
  (->BVNot expr))

(defn +
  "Modular addition (mod 2^width) of one or more bitvector expressions."
  ([x] x)
  ([x & more] (->BVAdd (vec (cons x more)))))

(defn -
  "Two's complement negation (1-arg) or modular subtraction (2+-arg, mod 2^width)."
  ([x] (->BVNeg x))
  ([a b] (->BVSub a b))
  ([a b & more] (->BVSub a (apply + b more))))

(defn *
  "Modular multiplication (mod 2^width) of bitvector expressions."
  ([x] x)
  ([a b] (->BVMul a b))
  ([a b & more] (reduce ->BVMul (->BVMul a b) more)))

(defn- validate-shift-amount! [n fn-name]
  (when-not (integer? n)
    (throw (ex-info (str fn-name " expects an integer shift/rotate distance, got " (pr-str n))
                    {:distance n :fn fn-name})))
  n)

(defn shl
  "Logical shift left by `n` bits (zero-fill, truncated to width)."
  [expr n]
  (->BVShift expr (validate-shift-amount! n "bv/shl")))

(defn shr
  "Logical shift right by `n` bits (zero-fill)."
  [expr n]
  (->BVShift expr (clojure.core/-' (validate-shift-amount! n "bv/shr"))))

(defn shift
  "Logical shift by `n` bits: positive shifts left, negative shifts right."
  [expr n]
  (->BVShift expr (validate-shift-amount! n "bv/shift")))

(defn rol
  "Rotate left by `n` bits within the bitvector's width."
  [expr n]
  (->BVRotate expr (validate-shift-amount! n "bv/rol")))

(defn ror
  "Rotate right by `n` bits within the bitvector's width."
  [expr n]
  (->BVRotate expr (clojure.core/-' (validate-shift-amount! n "bv/ror"))))

(defn concat
  "Concatenate high-order bitvector `hi` and low-order bitvector `lo`."
  [hi lo]
  (->BVConcat hi lo))

(defn slice
  "Extract bit slice [lo, hi) (0 = LSB) of width (- hi lo)."
  [expr lo hi]
  (when-not (clojure.core/and (integer? lo) (integer? hi)
                              (clojure.core/<= 0 lo)
                              (clojure.core/< lo hi)
                              (clojure.core/<= hi Integer/MAX_VALUE))
    (throw (ex-info "Invalid bv/slice bounds [lo, hi)" {:lo lo :hi hi})))
  (->BVSlice expr (int lo) (int hi)))

(defn =
  "Bitvector equality constraint (reifiable)."
  [a b]
  (->BVEq a b))

(defn !=
  "Bitvector disequality constraint (reifiable)."
  [a b]
  (->BVNe a b))

(defn <
  "Unsigned bitvector less-than constraint (reifiable)."
  [a b]
  (->BVUlt a b))

(defn <=
  "Unsigned bitvector less-than-or-equal constraint (reifiable)."
  [a b]
  (->BVUle a b))

(defn >
  "Unsigned bitvector greater-than constraint (reifiable)."
  [a b]
  (->BVUgt a b))

(defn >=
  "Unsigned bitvector greater-than-or-equal constraint (reifiable)."
  [a b]
  (->BVUge a b))

(defn bit
  "Boolean formula representing bit `idx` (0 = LSB) of bitvector `expr`."
  [expr idx]
  (when-not (clojure.core/and (integer? idx)
                              (clojure.core/<= 0 idx)
                              (clojure.core/<= idx Integer/MAX_VALUE))
    (throw (ex-info (str "Invalid bv/bit index: " (pr-str idx)) {:idx idx})))
  (->BVBit expr (int idx)))

;; ---------------------------------------------------------------------------
;; Bitvector Compilation & Lowering
;; ---------------------------------------------------------------------------

(defn- bv-ctx [ctx]
  (let [ext (:ext ctx)]
    (if (clojure.core/and (map? ext) (contains? ext :widths))
      ext
      (throw (ex-info "Bitvector constraints must be solved with rolling-stones.bv/solve or rolling-stones.bv/solutions" {})))))

(defn int->bits
  "Experimental. Convert integer `val` to an LSB-first vector of `width` booleans."
  [val width]
  (let [^java.math.BigInteger bi (pb/->bigint val)]
    (mapv (fn [j] (.testBit bi (int j))) (range (int width)))))

(defn- infer-width
  "Infer bitvector width of expr given declared widths map, or nil if pure integer."
  [expr widths]
  (cond
    (integer? expr) nil
    (instance? BVConst expr) (:width expr)
    (contains? widths expr) (get widths expr)
    (clojure.core/or (instance? BVAnd expr) (instance? BVOr expr)
                     (instance? BVXor expr) (instance? BVAdd expr))
    (some #(infer-width % widths) (:exprs expr))
    (clojure.core/or (instance? BVNot expr) (instance? BVNeg expr)
                     (instance? BVShift expr) (instance? BVRotate expr))
    (infer-width (:expr expr) widths)
    (clojure.core/or (instance? BVSub expr) (instance? BVMul expr))
    (clojure.core/or (infer-width (:lhs expr) widths) (infer-width (:rhs expr) widths))
    (instance? BVConcat expr)
    (let [wh (infer-width (:hi expr) widths)
          wl (infer-width (:lo expr) widths)]
      (when (clojure.core/and wh wl) (clojure.core/+ (int wh) (int wl))))
    (instance? BVSlice expr)
    (clojure.core/- (int (:hi expr)) (int (:lo expr)))
    :else
    (throw (ex-info (str "Undeclared bitvector variable: " (pr-str expr)
                         " (declare with bv/in or bv/in-all)")
                    {:expr expr}))))

(defn- count-ast-nodes
  "Walk at most `rem` AST nodes to check whether `expr` is small enough for structural L2 hashing.
   Deep shared-local DAGs (> 64 tree paths) skip L2 structural hashing and rely on O(1)
   IdentityHashMap L1 + bit-level :gate-cache, avoiding exponential recursive hasheq traversal."
  ^long [expr ^long rem]
  (if (clojure.core/<= rem 0)
    0
    (let [r (dec rem)]
      (cond
        (clojure.core/or (instance? BVAnd expr) (instance? BVOr expr)
                         (instance? BVXor expr) (instance? BVAdd expr))
        (reduce (fn [^long acc e]
                  (let [n (count-ast-nodes e acc)]
                    (if (clojure.core/<= n 0) (reduced 0) n)))
                r
                (:exprs expr))

        (clojure.core/or (instance? BVNot expr) (instance? BVNeg expr)
                         (instance? BVShift expr) (instance? BVRotate expr)
                         (instance? BVSlice expr))
        (count-ast-nodes (:expr expr) r)

        (clojure.core/or (instance? BVSub expr) (instance? BVMul expr))
        (let [r1 (count-ast-nodes (:lhs expr) r)]
          (if (clojure.core/<= r1 0) 0 (count-ast-nodes (:rhs expr) r1)))

        (instance? BVConcat expr)
        (let [r1 (count-ast-nodes (:hi expr) r)]
          (if (clojure.core/<= r1 0) 0 (count-ast-nodes (:lo expr) r1)))

        :else r))))

(defn- lower-bv-expr
  "Lower a bitvector expression into an LSB-first vector of `width` symbolic literals/booleans.
   Memoizes compound expressions per compile context using an O(1) IdentityHashMap L1 cache
   backed by a structural EquivKey HashMap L2 cache."
  [ctx expr target-width]
  (let [{:keys [widths ^java.util.IdentityHashMap expr-id-cache ^java.util.HashMap expr-cache]} (bv-ctx ctx)
        w (clojure.core/or target-width (infer-width expr widths))]
    (when-not w
      (throw (ex-info "Cannot infer bitvector width for expression" {:expr expr})))
    (let [w (int w)]
      (cond
        (integer? expr)
        (int->bits expr w)

        (instance? BVConst expr)
        (do
          (when (not= (:width expr) w)
            (throw (ex-info "Bitvector width mismatch" {:expected w :actual (:width expr)})))
          (int->bits (:val expr) w))

        (contains? widths expr)
        (let [vw (int (get widths expr))]
          (when (not= vw w)
            (throw (ex-info "Bitvector width mismatch" {:var expr :expected w :actual vw})))
          (mapv #(->BVBitLit expr %) (range w)))

        :else
        (let [l1 (when expr-id-cache
                   (when-let [v (.get expr-id-cache expr)]
                     (when (clojure.core/= (count v) w) v)))]
          (if l1
            l1
            (let [ek (when (clojure.core/and expr-cache
                                             (clojure.core/pos? (count-ast-nodes expr 64)))
                       (pb/equiv-key [expr w]))
                  l2 (when ek (.get expr-cache ek))]
              (if l2
                (do
                  (when expr-id-cache (.put expr-id-cache expr l2))
                  l2)
                (let [res
                  (cond
                    (instance? BVNot expr)
                    (mapv lit-not (lower-bv-expr ctx (:expr expr) w))

                    (instance? BVAnd expr)
                    (reduce (fn [acc e]
                              (let [eb (lower-bv-expr ctx e w)]
                                (mapv #(bit-and! ctx %1 %2) acc eb)))
                            (lower-bv-expr ctx (first (:exprs expr)) w)
                            (rest (:exprs expr)))

                    (instance? BVOr expr)
                    (reduce (fn [acc e]
                              (let [eb (lower-bv-expr ctx e w)]
                                (mapv #(bit-or! ctx %1 %2) acc eb)))
                            (lower-bv-expr ctx (first (:exprs expr)) w)
                            (rest (:exprs expr)))

                    (instance? BVXor expr)
                    (reduce (fn [acc e]
                              (let [eb (lower-bv-expr ctx e w)]
                                (mapv #(bit-xor! ctx %1 %2) acc eb)))
                            (lower-bv-expr ctx (first (:exprs expr)) w)
                            (rest (:exprs expr)))

                    (instance? BVAdd expr)
                    (reduce (fn [acc e]
                              (add-unsigned-bits! ctx acc (lower-bv-expr ctx e w) w))
                            (lower-bv-expr ctx (first (:exprs expr)) w)
                            (rest (:exprs expr)))

                    (instance? BVNeg expr)
                    ;; Two's complement: (~x + 1) mod 2^w
                    (let [inv (mapv lit-not (lower-bv-expr ctx (:expr expr) w))]
                      (add-unsigned-bits! ctx inv (int->bits 1 w) w))

                    (instance? BVSub expr)
                    ;; (a + (~b) + 1) mod 2^w
                    (let [ab (lower-bv-expr ctx (:lhs expr) w)
                          bb (mapv lit-not (lower-bv-expr ctx (:rhs expr) w))]
                      (loop [i 0 cin true acc (transient [])]
                        (if (clojure.core/< i w)
                          (let [[s cout] (full-add! ctx (nth ab i) (nth bb i) cin)]
                            (recur (inc i) cout (conj! acc s)))
                          (persistent! acc))))

                    (instance? BVMul expr)
                    (mul-unsigned-bits! ctx
                                        (lower-bv-expr ctx (:lhs expr) w)
                                        (lower-bv-expr ctx (:rhs expr) w)
                                        w)

                    (instance? BVShift expr)
                    (let [bs (lower-bv-expr ctx (:expr expr) w)
                          s (:shift expr)]
                      (cond
                        (zero? s) bs
                        (pos? s)
                        (if (clojure.core/>= s w)
                          (vec (repeat w false))
                          (let [k (int s)]
                            (into (vec (repeat k false)) (subvec bs 0 (clojure.core/- w k)))))
                        :else
                        (if (clojure.core/<= s (clojure.core/- (long w)))
                          (vec (repeat w false))
                          (let [r (int (clojure.core/-' s))]
                            (into (subvec bs r w) (repeat r false))))))

                    (instance? BVRotate expr)
                    (let [bs (lower-bv-expr ctx (:expr expr) w)
                          s (int (mod (:shift expr) w))]
                      (if (zero? s)
                        bs
                        (into (subvec bs (clojure.core/- w s) w) (subvec bs 0 (clojure.core/- w s)))))

                    (instance? BVConcat expr)
                    (let [lo-w (infer-width (:lo expr) widths)
                          hi-w (infer-width (:hi expr) widths)]
                      (when-not (clojure.core/and lo-w hi-w (clojure.core/= (clojure.core/+ (int lo-w) (int hi-w)) w))
                        (throw (ex-info "bv/concat requires explicit/declared widths summing to target width"
                                        {:hi-w hi-w :lo-w lo-w :expected w})))
                      (into (lower-bv-expr ctx (:lo expr) lo-w)
                            (lower-bv-expr ctx (:hi expr) hi-w)))

                    (instance? BVSlice expr)
                    (let [src-w (infer-width (:expr expr) widths)
                          lo (int (:lo expr))
                          hi (int (:hi expr))]
                      (when-not (clojure.core/and src-w (clojure.core/<= hi (int src-w))
                                                  (clojure.core/= (clojure.core/- hi lo) w))
                        (throw (ex-info "bv/slice out of bounds or width mismatch"
                                        {:src-w src-w :lo lo :hi hi :expected w})))
                      (subvec (lower-bv-expr ctx (:expr expr) src-w) lo hi))

                    :else
                    (throw (ex-info (str "Unsupported bitvector expression: " (pr-str expr)) {:expr expr})))]
                  (when expr-id-cache (.put expr-id-cache expr res))
                  (when ek (.put expr-cache ek res))
                  res)))))))))

(defn- lower-pair [ctx lhs rhs]
  (let [{:keys [widths]} (bv-ctx ctx)
        w (clojure.core/or (infer-width lhs widths) (infer-width rhs widths))]
    (when-not w
      (throw (ex-info "Cannot infer bitvector width for comparison" {:lhs lhs :rhs rhs})))
    [(lower-bv-expr ctx lhs w) (lower-bv-expr ctx rhs w)]))

(extend-protocol pb/IBooleanFormula
  BVEq
  (post-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/post-formula (eq-bits! a b) ctx polarity)))
  (reify-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/reify-formula (eq-bits! a b) ctx polarity)))

  BVNe
  (post-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/post-formula (eq-bits! a b) ctx (pb/flip-polarity polarity))))
  (reify-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/reify-formula (sat/NOT (eq-bits! a b)) ctx polarity)))

  BVUlt
  (post-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/post-formula (ult-bits! ctx a b) ctx polarity)))
  (reify-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/reify-formula (ult-bits! ctx a b) ctx polarity)))

  BVUle
  (post-formula [this ctx polarity]
    ;; a <= b  <=>  NOT (b < a)
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/post-formula (ult-bits! ctx b a) ctx (pb/flip-polarity polarity))))
  (reify-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/reify-formula (sat/NOT (ult-bits! ctx b a)) ctx polarity)))

  BVUgt
  (post-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/post-formula (ult-bits! ctx b a) ctx polarity)))
  (reify-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/reify-formula (ult-bits! ctx b a) ctx polarity)))

  BVUge
  (post-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/post-formula (ult-bits! ctx a b) ctx (pb/flip-polarity polarity))))
  (reify-formula [this ctx polarity]
    (let [[a b] (lower-pair ctx (:lhs this) (:rhs this))]
      (pb/reify-formula (sat/NOT (ult-bits! ctx a b)) ctx polarity)))

  BVBit
  (post-formula [this ctx polarity]
    (let [{:keys [widths]} (bv-ctx ctx)
          w (infer-width (:expr this) widths)
          idx (int (:idx this))
          bs (lower-bv-expr ctx (:expr this) w)]
      (when (clojure.core/or (neg? idx) (clojure.core/>= idx (count bs)))
        (throw (ex-info "bv/bit index out of bounds" {:idx idx :width (count bs)})))
      (pb/post-formula (nth bs idx) ctx polarity)))
  (reify-formula [this ctx polarity]
    (let [{:keys [widths]} (bv-ctx ctx)
          w (infer-width (:expr this) widths)
          idx (int (:idx this))
          bs (lower-bv-expr ctx (:expr this) w)]
      (when (clojure.core/or (neg? idx) (clojure.core/>= idx (count bs)))
        (throw (ex-info "bv/bit index out of bounds" {:idx idx :width (count bs)})))
      (pb/reify-formula (nth bs idx) ctx polarity))))

(defn- validate-bv-expr!
  "Structurally validate bitvector expression widths, declarations, and slice bounds
   without emitting any clauses."
  [widths expr target-width]
  (let [w (clojure.core/or target-width (infer-width expr widths))]
    (when-not w
      (throw (ex-info "Cannot infer bitvector width for expression" {:expr expr})))
    (let [w (int w)]
      (cond
        (integer? expr) w

        (instance? BVConst expr)
        (do
          (when (not= (:width expr) w)
            (throw (ex-info "Bitvector width mismatch" {:expected w :actual (:width expr)})))
          w)

        (contains? widths expr)
        (let [vw (int (get widths expr))]
          (when (not= vw w)
            (throw (ex-info "Bitvector width mismatch" {:var expr :expected w :actual vw})))
          w)

        (clojure.core/or (instance? BVNot expr) (instance? BVNeg expr)
                         (instance? BVShift expr) (instance? BVRotate expr))
        (validate-bv-expr! widths (:expr expr) w)

        (clojure.core/or (instance? BVAnd expr) (instance? BVOr expr)
                         (instance? BVXor expr) (instance? BVAdd expr))
        (do (doseq [e (:exprs expr)]
              (validate-bv-expr! widths e w))
            w)

        (clojure.core/or (instance? BVSub expr) (instance? BVMul expr))
        (do (validate-bv-expr! widths (:lhs expr) w)
            (validate-bv-expr! widths (:rhs expr) w)
            w)

        (instance? BVConcat expr)
        (let [lo-w (infer-width (:lo expr) widths)
              hi-w (infer-width (:hi expr) widths)]
          (when-not (clojure.core/and lo-w hi-w (clojure.core/= (clojure.core/+ (int lo-w) (int hi-w)) w))
            (throw (ex-info "bv/concat requires explicit/declared widths summing to target width"
                            {:hi-w hi-w :lo-w lo-w :expected w})))
          (validate-bv-expr! widths (:lo expr) lo-w)
          (validate-bv-expr! widths (:hi expr) hi-w)
          w)

        (instance? BVSlice expr)
        (let [src-w (infer-width (:expr expr) widths)
              lo (int (:lo expr))
              hi (int (:hi expr))]
          (when-not (clojure.core/and src-w (clojure.core/<= hi (int src-w))
                                      (clojure.core/= (clojure.core/- hi lo) w))
            (throw (ex-info "bv/slice out of bounds or width mismatch"
                            {:src-w src-w :lo lo :hi hi :expected w})))
          (validate-bv-expr! widths (:expr expr) src-w)
          w)

        :else
        (throw (ex-info (str "Unsupported bitvector expression: " (pr-str expr)) {:expr expr}))))))

(defn- check-bv-collector-ctx! [node ctx]
  (let [ext (:ext ctx)]
    (when-not (clojure.core/and (map? ext) (contains? ext :widths))
      (throw (ex-info "Bitvector predicates can only be solved with rolling-stones.bv/solve or rolling-stones.bv/solutions"
                      {:predicate node})))
    (:widths ext)))

(defn- validate-bv-pair-collector! [node ctx]
  (let [widths (check-bv-collector-ctx! node ctx)
        lhs (:lhs node)
        rhs (:rhs node)
        w (clojure.core/or (infer-width lhs widths) (infer-width rhs widths))]
    (when-not w
      (throw (ex-info "Cannot infer bitvector width for comparison" {:lhs lhs :rhs rhs})))
    (validate-bv-expr! widths lhs w)
    (validate-bv-expr! widths rhs w)
    nil))

(defn- validate-bv-bit-collector! [node ctx]
  (let [widths (check-bv-collector-ctx! node ctx)
        w (validate-bv-expr! widths (:expr node) nil)
        idx (int (:idx node))]
    (when (clojure.core/or (neg? idx) (clojure.core/>= idx (int w)))
      (throw (ex-info "bv/bit index out of bounds" {:idx idx :width (int w)})))
    nil))

(extend-protocol pb/IUserBoolCollector
  BVBitLit (record-formula-user-bools! [_ _ctx] nil)
  BVEq     (record-formula-user-bools! [this ctx] (validate-bv-pair-collector! this ctx))
  BVNe     (record-formula-user-bools! [this ctx] (validate-bv-pair-collector! this ctx))
  BVUlt    (record-formula-user-bools! [this ctx] (validate-bv-pair-collector! this ctx))
  BVUle    (record-formula-user-bools! [this ctx] (validate-bv-pair-collector! this ctx))
  BVUgt    (record-formula-user-bools! [this ctx] (validate-bv-pair-collector! this ctx))
  BVUge    (record-formula-user-bools! [this ctx] (validate-bv-pair-collector! this ctx))
  BVBit    (record-formula-user-bools! [this ctx] (validate-bv-bit-collector! this ctx)))

;; ---------------------------------------------------------------------------
;; Solving, Enumeration & Decoding for rolling-stones.bv
;; ---------------------------------------------------------------------------

(defn- compile-bv-problem [raw-items opts]
  (let [labels (volatile! #{})
        items (mapv (fn [idx x]
                      (let [item (sat/unlabel labels x)]
                        (when (nil? item)
                          (throw (ex-info (str "Invalid nil item at index " idx)
                                          {:index idx :item nil})))
                        item))
                    (range) (if (sequential? raw-items) raw-items [raw-items]))
        widths (reduce (fn [m x]
                         (if (decl? x)
                           (let [w (validate-width! (:width x) {:decl x})]
                             (reduce (fn [acc v]
                                       (validate-bv-var-key! v)
                                       (if-let [prev (get acc v)]
                                         (if (clojure.core/= prev w)
                                           acc
                                           (throw (ex-info (str "Conflicting bitvector width declarations for "
                                                                (pr-str v) ": " prev " vs " w)
                                                           {:var v :widths [prev w]})))
                                         (assoc acc v w)))
                                     m
                                     (:vars x)))
                           m))
                       {}
                       items)
        constraints (filterv (complement decl?) items)
        ctx (pb/make-int-compile-ctx {:widths widths
                                      :expr-id-cache (java.util.IdentityHashMap.)
                                      :expr-cache (java.util.HashMap.)})
        _ (doseq [v (::session/background-bools opts)] (pb/record-user-bool! ctx v))
        _ (doseq [c constraints]
            (pb/post-formula c ctx :pos))
        obj-sense (cond (some? (:minimize opts)) :min
                        (some? (:maximize opts)) :max
                        :else nil)
        obj-expr (cond (some? (:minimize opts)) (:minimize opts)
                       (some? (:maximize opts)) (:maximize opts)
                       :else nil)
        obj-spec (when obj-sense
                   (let [bs (lower-bv-expr ctx obj-expr nil)
                         [terms offset]
                         (reduce-kv (fn [[ts off] j l]
                                      (cond
                                        (false? l) [ts off]
                                        (true? l)  [ts (+' off (pb/pow2 j))]
                                        :else      [(conj ts [(pb/pow2 j) l]) off]))
                                    [[] 0]
                                    bs)]
                     {:sense obj-sense :terms terms :offset offset}))
        all-bv-bits (for [[v w] widths, j (range (int w))] (->BVBitLit v j))
        mapped (pb/finalize-int-ir ctx obj-spec all-bv-bits)
        _ (when-let [cols (seq (filter #(contains? widths %) (:user-bools mapped)))]
            (let [col (first cols)]
              (throw (ex-info (str "Variable key cannot be used as both a bitvector and a Boolean variable: "
                                   (pr-str col))
                              {:var col}))))]
    (assoc mapped
           :unsat? (:unsat? (:ir mapped))
           :widths widths)))

(defn- decode-bv-solution [compiled raw-model]
  (let [{:keys [widths user-bools sym->int]} compiled
        true-vars (into #{} (filter pos?) raw-model)
        m1 (reduce (fn [m [v w]]
                     (let [val (reduce (fn [acc j]
                                         (if (contains? true-vars (int (get sym->int (->BVBitLit v j))))
                                           (+' acc (pb/pow2 j))
                                           acc))
                                       0
                                       (range (int w)))]
                       (assoc! m v (pb/->num val))))
                   (transient {})
                   widths)
        m2 (reduce (fn [m b]
                     (assoc! m b (contains? true-vars (int (get sym->int b)))))
                   m1
                   user-bools)]
    (persistent! m2)))

(defn- compiled-stats [compiled opts compile-ms]
  (let [{:keys [ir vars widths user-bools int-obj]} compiled]
    (assoc (pb/ir-stats ir (assoc opts :objective int-obj))
           :bv-vars (count widths)
           :bv-bits (long (reduce clojure.core/+ 0 (vals widths)))
           :bool-vars (count user-bools)
           :aux-sat-vars (count (filter pb/aux-var? vars))
           :compile-ms compile-ms)))

(defn stats
  "Return cached compilation statistics for a session, or compile a model
   without invoking Sat4j to obtain its statistics."
  ([constraints] (stats constraints nil))
  ([constraints opts]
   (if (session/session? constraints)
     (do
       (when (seq opts)
         (throw (ex-info "Session statistics use the original compilation options" {:opts opts})))
       (session/stats constraints))
     (let [t0 (System/nanoTime)
           opts (pb/validate-solver-opts! opts)
           compiled (compile-bv-problem constraints opts)]
       (compiled-stats compiled opts (/ (double (clojure.core/- (System/nanoTime) t0)) 1e6))))))

(def ^:private comparison-ops
  {BVEq := BVNe :!= BVUlt :< BVUle :<= BVUgt :> BVUge :>=})

(defn- unary-comparison [{:keys [widths]} a op]
  (let [{:keys [lhs rhs]} a
        [k op c] (if (contains? widths lhs)
                   [lhs op rhs]
                   [rhs (case op :< :> :<= :>= :> :< :>= :<= op) lhs])
        w (get widths k)]
    (when-not (clojure.core/and w (clojure.core/or (integer? c) (instance? BVConst c)))
      (throw (ex-info "Expected a declared bitvector compared with a constant"
                      {:option :assumptions :assumption a})))
    (when (clojure.core/and (instance? BVConst c) (not= w (:width c)))
      (throw (ex-info "Bitvector width mismatch" {:expected w :actual (:width c)})))
    ;; Like an ordinary BV comparison, truncate the constant to the variable width.
    [k op (mod (if (integer? c) c (:val c)) (pb/pow2 w))]))

(defn- validate-assumption! [{:keys [widths] :as compiled} a]
  (let [lit (if (sat/not? a) (:literal a) a)]
    (cond
      (contains? comparison-ops (class a)) (unary-comparison compiled a (comparison-ops (class a)))
      (instance? BVBit lit)
      (when-not (clojure.core/and (integer? (:idx lit))
                                  (clojure.core/<= 0 (:idx lit))
                                  (clojure.core/< (:idx lit) (get widths (:expr lit) 0)))
        (throw (ex-info "Expected an in-range bit of a declared bitvector"
                        {:option :assumptions :assumption a})))
      :else (session/validate-bool! compiled a))))

(defn- bit-ids [{:keys [widths sym->int]} k]
  (mapv #(sym->int (->BVBitLit k %)) (range (get widths k))))

(defn- match-bits [compiled k v]
  (let [bits (bit-ids compiled k)]
    (mapv (fn [id b] (if b id (clojure.core/- id))) bits (int->bits v (count bits)))))

(defn- assumption-lits [compiled search a]
  (if-let [op (comparison-ops (class a))]
    (let [[k op v] (unary-comparison compiled a op)]
      (case op
        := (match-bits compiled k v)
        :!= [(clojure.core/- (pb/conjunction! search (match-bits compiled k v)))]
        (let [threshold (if (#{:<= :>} op) (inc' v) v)
              lit (pb/unsigned-lt! search (bit-ids compiled k) threshold)]
          [(cond (#{:< :<=} op) lit
                 (boolean? lit) (clojure.core/not lit)
                 :else (clojure.core/- lit))])))
    (let [b (if (sat/not? a) (:literal a) a)]
      (if (instance? BVBit b)
        (let [id ((:sym->int compiled) (->BVBitLit (:expr b) (:idx b)))]
          [(if (sat/not? a) (clojure.core/- id) id)])
        (session/bool-lits compiled search a)))))

(defn- bv-core-switch [{:keys [widths] :as compiled} _]
  (fn [form]
    (let [lit (if (sat/not? form) (:literal form) form)
          constant? #(clojure.core/or (integer? %) (instance? BVConst %))]
      (cond
        (clojure.core/and (instance? BVBit lit) (contains? widths (:expr lit)))
        {:assume form}

        (clojure.core/and (contains? comparison-ops (class form))
                          (clojure.core/or
                            (clojure.core/and (contains? widths (:lhs form)) (constant? (:rhs form)))
                            (clojure.core/and (contains? widths (:rhs form)) (constant? (:lhs form)))))
        {:assume form}

        :else (session/formula-switch compiled form)))))

(def ^:private bv-adapter
  {:items (fn [model _] (if (sequential? model) model [model]))
   :core-switch bv-core-switch
   :compile #'compile-bv-problem
   :stats compiled-stats
   :variables (comp keys :widths)
   :validate validate-assumption!
   :translate assumption-lits
   :decode decode-bv-solution
   :match match-bits})

(defn backbone
  "Return a map of whole bitvectors and Booleans fixed across solutions, or
   nil if infeasible or interrupted. Use :vars to select keys, :sample n for
   additional random solutions before exact checks, and :return :solution-report
   for a full :solution and the forced values in :fixed. Branching defaults to
   :random unless you supply :strategy or :solver-fn. Accepts the usual timeouts."
  ([constraints] (backbone constraints nil))
  ([constraints opts] (pb/backbone-model bv-adapter constraints (pb/validate-solver-opts! opts))))

(defn solve
  "Solve bitvector and Boolean constraints.
   Use :return :solution-report for status, solution, objective and statistics.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Also accepts :timeout, :timeout-on-conflicts, :timeout-atom, :minimize,
   :maximize, :allow-suboptimal?, :opt-strategy, :solver-fn, :strategy.
   Defaults to a map {var-key unsigned-int-or-bool ...} with metadata or nil."
  ([constraints] (solve constraints nil))
  ([constraints opts] (pb/solve-model bv-adapter constraints (pb/validate-solver-opts! opts))))

(defn solutions
  "Return lazy sequence of distinct solutions (maps with stats metadata) for
   bitvector and Boolean constraints.
   With :minimize or :maximize, enumerate only globally optimal solutions.
   :distinct-by accepts a sequence or set of variable keys. Return one complete
   solution per combination of their values. [] yields at most one solution."
  ([constraints] (solutions constraints nil))
  ([constraints opts]
   (session/validate-enumeration! constraints opts)
   (b/cond
     :let [opts (pb/validate-solver-opts! opts)
           {:keys [ir widths user-bools sym->int int-obj] :as compiled}
           (compile-bv-problem constraints opts)
           block-keys (pb/solution-keys (:distinct-by opts) (keys widths) user-bools)]
     (:unsat? compiled) ()
     :let [primary-syms (mapcat (fn [v]
                                 (if-let [w (get widths v)]
                                   (map #(->BVBitLit v %) (range (int w)))
                                   [v]))
                               block-keys)
           block-ids (into [] (keep sym->int) primary-syms)]
     (map (fn [res]
            (with-meta (decode-bv-solution compiled (:model res))
                       (:stats res)))
          (pb/solutions-ir ir (assoc opts
                                     :objective int-obj
                                     :block-vars block-ids))))))
