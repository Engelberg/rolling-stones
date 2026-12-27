(ns rolling-stones.fd
  (:refer-clojure :exclude [= != < <= > >= + - * quot rem mod count abs nth])
  (:require [better-cond.core :as b]
            [rolling-stones.sat :as sat]
            [rolling-stones.pb :as pb]
            [rolling-stones.session :as session]
            [rolling-stones.bv :as bv])
  (:import [java.util ArrayList Arrays HashMap HashSet IdentityHashMap]
           [java.util.concurrent ConcurrentHashMap]
           [rolling_stones.sat Not Or And Imp Iff Xor Constraint PBConstraint]
           [rolling_stones.solver IntClauseStore]))

;; ---------------------------------------------------------------------------
;; Domain representation & operations
;; ---------------------------------------------------------------------------

(defn- validate-long-value! [v context]
  (when-not (and (integer? v)
                 (clojure.core/>= v Long/MIN_VALUE)
                 (clojure.core/<= v Long/MAX_VALUE))
    (throw (ex-info (str context " expects 64-bit signed integers, got " (pr-str v))
                    {:value v :context context})))
  (long v))

(defn- dom-from-range [^long lo ^long hi]
  (if (clojure.core/> lo hi)
    :empty
    {:kind :range :lo lo :hi hi}))

(defn- dom-from-coll [vals]
  (b/cond
    :let [s (into (sorted-set) (map #(validate-long-value! % "FD domain")) vals)]
    (empty? s) :empty
    :let [lo (long (first s))
          hi (long (last s))]
    (clojure.core/= (clojure.core/count s) (inc' (-' hi lo)))
    {:kind :range :lo lo :hi hi}
    {:kind :set :vals s}))

(defn- dom-empty? [d]
  (clojure.core/= d :empty))

(defn- dom-min ^long [d]
  (if (clojure.core/= (:kind d) :range)
    (long (:lo d))
    (long (first (:vals d)))))

(defn- dom-max ^long [d]
  (if (clojure.core/= (:kind d) :range)
    (long (:hi d))
    (long (last (:vals d)))))

(defn- dom-size [d]
  (cond
    (dom-empty? d) 0
    (clojure.core/= (:kind d) :range) (inc' (-' (long (:hi d)) (long (:lo d))))
    :else (long (clojure.core/count (:vals d)))))

(defn- dom-contains? [d v]
  (cond
    (dom-empty? d) false
    (clojure.core/= (:kind d) :range) (and (clojure.core/<= (long (:lo d)) v)
                                           (clojure.core/<= v (long (:hi d))))
    :else (and (clojure.core/>= v Long/MIN_VALUE)
               (clojure.core/<= v Long/MAX_VALUE)
               (contains? (:vals d) (long v)))))

(defn- dom-values [d]
  (cond
    (dom-empty? d) ()
    (clojure.core/= (:kind d) :range)
    (let [lo (long (:lo d))
          hi (long (:hi d))]
      (if (clojure.core/= hi Long/MAX_VALUE)
        (concat (range lo Long/MAX_VALUE) [Long/MAX_VALUE])
        (range lo (inc hi))))
    :else (seq (:vals d))))

(defn- dom-intersect [d1 d2]
  (cond
    (or (dom-empty? d1) (dom-empty? d2)) :empty
    (and (clojure.core/= (:kind d1) :range)
         (clojure.core/= (:kind d2) :range))
    (dom-from-range (max (long (:lo d1)) (long (:lo d2)))
                    (min (long (:hi d1)) (long (:hi d2))))
    (clojure.core/= (:kind d1) :range)
    (let [lo (long (:lo d1)) hi (long (:hi d1))]
      (dom-from-coll (filter #(and (clojure.core/<= lo (long %))
                                   (clojure.core/<= (long %) hi))
                             (:vals d2))))
    (clojure.core/= (:kind d2) :range)
    (dom-intersect d2 d1)
    :else
    (dom-from-coll (filter (:vals d2) (:vals d1)))))

(defn- dom-tighten-le [d hi']
  (cond
    (dom-empty? d) :empty
    (clojure.core/>= hi' (dom-max d)) d
    (clojure.core/< hi' (dom-min d)) :empty
    :else
    (let [hi-l (long hi')]
      (if (clojure.core/= (:kind d) :range)
        (dom-from-range (long (:lo d)) (min (long (:hi d)) hi-l))
        (dom-from-coll (filter #(clojure.core/<= (long %) hi-l) (:vals d)))))))

(defn- dom-tighten-ge [d lo']
  (cond
    (dom-empty? d) :empty
    (clojure.core/<= lo' (dom-min d)) d
    (clojure.core/> lo' (dom-max d)) :empty
    :else
    (let [lo-l (long lo')]
      (if (clojure.core/= (:kind d) :range)
        (dom-from-range (max (long (:lo d)) lo-l) (long (:hi d)))
        (dom-from-coll (filter #(clojure.core/>= (long %) lo-l) (:vals d)))))))

(defn- dom-remove-if-compact
  "Remove v from domain d if it stays compact (endpoint removal or size <= 256).
   Returns [new-dom removed?]."
  [d v]
  (if (not (dom-contains? d v))
    [d true]
    (let [vl (long v)]
      (cond
        (clojure.core/= (:kind d) :set) [(dom-from-coll (disj (:vals d) vl)) true]
        ;; :range
        (clojure.core/= (long (:lo d)) (long (:hi d))) [:empty true]
        (clojure.core/= vl (long (:lo d))) [(dom-from-range (inc (long (:lo d))) (long (:hi d))) true]
        (clojure.core/= vl (long (:hi d))) [(dom-from-range (long (:lo d)) (dec (long (:hi d)))) true]
        (clojure.core/<= (dom-size d) 256)
        [(dom-from-coll (remove #(clojure.core/= (long %) vl) (dom-values d))) true]
        :else [d false]))))

;; ---------------------------------------------------------------------------
;; Public Data Constructors (Domains, Expressions, Relations, Globals)
;; ---------------------------------------------------------------------------

(defrecord DomainDecl [vars domain opts]
  sat/IDeclaration (-declaration? [_] true))
(defn domain-decl? [x] (instance? DomainDecl x))

(defrecord BoolDecl [vars]
  sat/IDeclaration (-declaration? [_] true))
(defn bool-decl? [x] (instance? BoolDecl x))

(def ^:private valid-fd-encodings #{:direct :order :binary})

(defn- validate-fd-decl-opts! [opts]
  (when (some? opts)
    (when-not (map? opts)
      (throw (ex-info (str "fd/in options must be a map or nil, got " (pr-str opts))
                      {:opts opts})))
    (doseq [[k _] opts]
      (when (not= k :encoding)
        (throw (ex-info (str "Unknown fd/in option " (pr-str k) "; supported options: #{:encoding}")
                        {:option k :value (get opts k) :supported #{:encoding}}))))
    (when (some? (:encoding opts))
      (let [enc (:encoding opts)]
        (when-not (contains? valid-fd-encodings enc)
          (throw (ex-info (str "Unknown :encoding " (pr-str enc)
                               "; expected one of :direct, :order, or :binary")
                          {:option :encoding :value enc :supported valid-fd-encodings}))))))
  opts)

(defn- reserved-fd-var-key? [k]
  (or (nil? k)
      (boolean? k)
      (number? k)
      (sat/library-node? k)))

(defn- validate-fd-var-key! [k]
  (when (reserved-fd-var-key? k)
    (throw (ex-info (str "Invalid FD variable key " (pr-str k)
                         ": numbers, booleans, nil, and formula/expression/constraint records cannot be used "
                         "as FD variable keys (use a keyword or tagged vector such as [:x 1])")
                    {:var k})))
  k)

(defn bool
  "Declare a Boolean variable in an FD model.
   Once declared, the variable may be used directly in Boolean formulas
   (AND, OR, IMP, at-most, ...) and FD arithmetic (auto-coercing to 0/1)
   without wrapping it in `fd/bool->int`."
  [var-key]
  (validate-fd-var-key! var-key)
  (->BoolDecl [var-key]))

(defn bool-all
  "Bulk-declare Boolean variables in an FD model (mirrors `fd/in-all`)."
  [var-keys]
  (let [vs (vec var-keys)]
    (doseq [v vs] (validate-fd-var-key! v))
    (->BoolDecl vs)))

(defn in
  "Declare a finite-domain integer variable.
   Arities:
     (fd/in var-key vals)            ; sparse discrete domain (set or seq of ints)
     (fd/in var-key vals opts)       ; sparse domain with options {:encoding :direct|:order|:binary}
     (fd/in var-key lo hi)           ; contiguous inclusive integer range [lo, hi]
     (fd/in var-key lo hi opts)      ; contiguous range with options"
  ([var-key vals]
   (validate-fd-var-key! var-key)
   (->DomainDecl [var-key] (dom-from-coll vals) nil))
  ([var-key a b]
   (validate-fd-var-key! var-key)
   (if (and (integer? a) (integer? b))
     (->DomainDecl [var-key]
                   (dom-from-range (validate-long-value! a "fd/in")
                                   (validate-long-value! b "fd/in"))
                   nil)
     (->DomainDecl [var-key] (dom-from-coll a) (validate-fd-decl-opts! b))))
  ([var-key lo hi opts]
   (validate-fd-var-key! var-key)
   (->DomainDecl [var-key]
                 (dom-from-range (validate-long-value! lo "fd/in")
                                 (validate-long-value! hi "fd/in"))
                 (validate-fd-decl-opts! opts))))

(defn in-all
  "Bulk-declare finite-domain integer variables sharing the same domain.
   Arities mirror `fd/in`."
  ([var-keys vals]
   (let [vs (vec var-keys)]
     (doseq [v vs] (validate-fd-var-key! v))
     (->DomainDecl vs (dom-from-coll vals) nil)))
  ([var-keys a b]
   (let [vs (vec var-keys)]
     (doseq [v vs] (validate-fd-var-key! v))
     (if (and (integer? a) (integer? b))
       (->DomainDecl vs
                     (dom-from-range (validate-long-value! a "fd/in-all")
                                     (validate-long-value! b "fd/in-all"))
                     nil)
       (->DomainDecl vs (dom-from-coll a) (validate-fd-decl-opts! b)))))
  ([var-keys lo hi opts]
   (let [vs (vec var-keys)]
     (doseq [v vs] (validate-fd-var-key! v))
     (->DomainDecl vs
                   (dom-from-range (validate-long-value! lo "fd/in-all")
                                   (validate-long-value! hi "fd/in-all"))
                   (validate-fd-decl-opts! opts)))))

;; Arithmetic expression AST records
(defrecord FDAdd [exprs])
(defrecord FDNeg [expr])
(defrecord FDSub [lhs rhs-exprs])
(defrecord FDMul [exprs])
(defrecord FDQuot [lhs rhs])
(defrecord FDRem [lhs rhs])
(defrecord FDMod [lhs rhs])
(defrecord FDPow [base exp])
(defrecord FDScalarProd [coeffs exprs])
(defrecord FDBoolToInt [expr])
(defrecord FDIfElse [test then-expr else-expr])
(defrecord FDMin [exprs])
(defrecord FDMax [exprs])
(defrecord FDAbs [expr])
(defrecord FDNth [coll idx base])
(defrecord FDArgMax [exprs base])
(defrecord FDArgMin [exprs base])
(defrecord FDCountExpr [exprs val])
(defrecord FDNValueExpr [exprs])

(defn fd-expr?
  "Returns true if x is an FD arithmetic expression record."
  [x]
  (or (instance? FDAdd x)
      (instance? FDNeg x)
      (instance? FDSub x)
      (instance? FDMul x)
      (instance? FDQuot x)
      (instance? FDRem x)
      (instance? FDMod x)
      (instance? FDPow x)
      (instance? FDScalarProd x)
      (instance? FDBoolToInt x)
      (instance? FDIfElse x)
      (instance? FDMin x)
      (instance? FDMax x)
      (instance? FDAbs x)
      (instance? FDNth x)
      (instance? FDArgMax x)
      (instance? FDArgMin x)
      (instance? FDCountExpr x)
      (instance? FDNValueExpr x)))

(defn +
  "Sum of zero or more FD expressions / integers."
  ([] 0)
  ([x] x)
  ([x & more] (->FDAdd (vec (cons x more)))))

(defn -
  "Unary negation or subtraction of FD expressions / integers."
  ([x] (->FDNeg x))
  ([x & more] (->FDSub x (vec more))))

(defn *
  "Product of FD expressions / integers (supports both linear scaling and nonlinear variable products)."
  ([] 1)
  ([x] x)
  ([x & more] (->FDMul (vec (cons x more)))))

(defn quot
  "Integer quotient of `a` divided by `b`, truncated toward zero (matches `clojure.core/quot`).
   Requires `b != 0`."
  [a b]
  (->FDQuot a b))

(defn rem
  "Integer remainder of `a` divided by `b`, with same sign as `a` or zero (matches `clojure.core/rem`).
   Requires `b != 0`."
  [a b]
  (->FDRem a b))

(defn mod
  "Floored integer modulus of `a` divided by `b`, with same sign as `b` or zero (matches `clojure.core/mod`).
   Requires `b != 0`."
  [a b]
  (->FDMod a b))

(defn pow
  "Integer exponentiation `base ^ exp` for non-negative integer exponent `exp >= 0`."
  [base exp]
  (->FDPow base exp))

(defn sum
  "Sum of a collection of FD expressions / integers."
  [exprs]
  (let [v (vec exprs)]
    (case (clojure.core/count v)
      0 0
      1 (first v)
      (->FDAdd v))))

(defn scalar-product
  "Weighted sum sum(c_i * expr_i) for constant integer coeffs and FD expressions.
   Arities:
     (fd/scalar-product {e1 c1, e2 c2, ...})    ; weighted map {expr integer-weight}
     (fd/scalar-product [[c1 e1] [c2 e2] ...])  ; paired [integer-coeff expr] terms
     (fd/scalar-product coeffs exprs)           ; parallel sequences of integer coeffs and exprs"
  ([weighted-exprs]
   (when (record? weighted-exprs)
     (throw (ex-info (str "1-arg scalar-product expects a map {expr weight} or a sequence of [coeff expr] pairs, "
                          "got " (pr-str weighted-exprs))
                     {:input weighted-exprs})))
   (if (map? weighted-exprs)
     (let [[cs es]
           (reduce-kv
             (fn [[c-acc e-acc] expr weight]
               (when-not (integer? weight)
                 (throw (ex-info (str "scalar-product weighted map expects {expr integer-weight} entries, "
                                      "got non-integer weight " (pr-str weight) " for key " (pr-str expr))
                                 {:expr expr :weight weight :map weighted-exprs})))
               [(conj! c-acc weight) (conj! e-acc expr)])
             [(transient []) (transient [])]
             weighted-exprs)]
       (->FDScalarProd (persistent! cs) (persistent! es)))
     (let [pairs (vec weighted-exprs)]
       (doseq [p pairs]
         (when (instance? java.util.Map$Entry p)
           (throw (ex-info (str "1-arg scalar-product received a MapEntry (e.g. from filtering/seqing a map); "
                                "pass a map {expr weight} or convert entries to [weight expr] pairs")
                           {:term p})))
         (when-not (and (sequential? p) (clojure.core/= (clojure.core/count p) 2))
           (throw (ex-info "1-arg scalar-product expects a map {expr weight} or a sequence of [coeff expr] pairs"
                           {:term p})))
         (when-not (integer? (first p))
           (throw (ex-info (str "1-arg scalar-product pairs expect [integer-coeff expr], "
                                "got non-integer coefficient " (pr-str (first p))
                                " (did you flip [coeff expr] order?)")
                           {:term p :coeff (first p) :expr (second p)}))))
       (->FDScalarProd (mapv first pairs) (mapv second pairs)))))
  ([coeffs exprs]
   (when (map? coeffs)
     (throw (ex-info "2-arg scalar-product expects a sequence of integer coefficients as its first argument, not a map"
                     {:coeffs coeffs})))
   (when (map? exprs)
     (throw (ex-info "2-arg scalar-product expects a sequence of expressions as its second argument, not a map"
                     {:exprs exprs})))
   (let [cs (vec coeffs)
         es (vec exprs)]
     (when (not= (clojure.core/count cs) (clojure.core/count es))
       (throw (ex-info "scalar-product requires equal-length coeffs and exprs"
                       {:coeffs-count (clojure.core/count cs)
                        :exprs-count (clojure.core/count es)})))
     (doseq [c cs]
       (when-not (integer? c)
         (throw (ex-info (str "2-arg scalar-product expects integer coefficients as its first argument, "
                              "got non-integer " (pr-str c)
                              " (did you flip coeffs and exprs?)")
                         {:coeff c :coeffs cs}))))
     (->FDScalarProd cs es))))

(defn bool->int
  "Coerce a Boolean symbolic variable or Boolean formula into a 0/1 integer expression."
  [expr]
  (->FDBoolToInt expr))

(defn if-else
  "An integer expression that takes then-expr when test holds and else-expr otherwise.
   The test may be a Boolean variable, constant or reifiable formula. Only the
   selected branch must be defined. Clojure evaluates both branch arguments
   when building the model."
  [test then-expr else-expr]
  (->FDIfElse test then-expr else-expr))

(defn min-of
  "Minimum of a non-empty collection of FD expressions (or 2+ expression arguments).
   Produces an FD expression usable inside relations, arithmetic, and objectives."
  ([exprs]
   (let [v (vec exprs)]
     (when (empty? v)
       (throw (ex-info "min-of requires at least one expression" {})))
     (if (clojure.core/= (clojure.core/count v) 1)
       (first v)
       (->FDMin v))))
  ([a b & more]
   (->FDMin (vec (list* a b more)))))

(defn max-of
  "Maximum of a non-empty collection of FD expressions (or 2+ expression arguments).
   Produces an FD expression usable inside relations, arithmetic, and objectives."
  ([exprs]
   (let [v (vec exprs)]
     (when (empty? v)
       (throw (ex-info "max-of requires at least one expression" {})))
     (if (clojure.core/= (clojure.core/count v) 1)
       (first v)
       (->FDMax v))))
  ([a b & more]
   (->FDMax (vec (list* a b more)))))

(defn abs
  "Absolute value |expr| of an FD expression.
   Produces an FD expression usable inside relations, arithmetic, and objectives."
  [expr]
  (if (integer? expr)
    (let [n (pb/->num expr)]
      (if (neg? n) (-' n) n))
    (->FDAbs expr)))

(defn- validate-index-base!
  "Validate optional {:base b} indexing option as a 64-bit signed integer."
  [opts context]
  (let [b (if (some? (:base opts)) (:base opts) 0)]
    (when-not (and (integer? b)
                   (clojure.core/<= Long/MIN_VALUE b Long/MAX_VALUE))
      (throw (ex-info (str ":base in " context " must be a 64-bit signed integer, got " (pr-str b))
                      {:option :base :value b :context context})))
    (long b)))

(defn nth
  "Expression-valued element lookup: evaluates to `coll[idx]`.
   Usable directly inside relations, arithmetic, and optimization objectives.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
   `coll` may contain integer constants and/or FD variables/expressions."
  ([coll idx] (nth coll idx nil))
  ([coll idx opts]
   (->FDNth (vec coll) idx (validate-index-base! opts "fd/nth"))))

(defn argmax
  "Expression-valued index of the first maximum element in `exprs`.
   A singleton returns the base index when its operand is defined.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing)."
  ([exprs] (argmax exprs nil))
  ([exprs opts]
   (let [v (vec exprs)
         base (validate-index-base! opts "fd/argmax")]
     (when (empty? v)
       (throw (ex-info "argmax requires a non-empty collection of expressions" {})))
     (->FDArgMax v base))))

(defn argmin
  "Expression-valued index of the first minimum element in `exprs`.
   A singleton returns the base index when its operand is defined.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing)."
  ([exprs] (argmin exprs nil))
  ([exprs opts]
   (let [v (vec exprs)
         base (validate-index-base! opts "fd/argmin")]
     (when (empty? v)
       (throw (ex-info "argmin requires a non-empty collection of expressions" {})))
     (->FDArgMin v base))))

;; Relations (first-class IBooleanFormula records)
(defrecord FDRel [op lhs rhs])
(defrecord FDMember [expr vals])

(defmethod sat/diagnostic-form FDRel [{:keys [op lhs rhs]}]
  (list (symbol "fd" (name op)) (sat/diagnostic-form lhs) (sat/diagnostic-form rhs)))

(defn- expression-forms [exprs]
  (mapv sat/diagnostic-form exprs))

(doseq [[node op] [[FDAdd 'fd/+] [FDMul 'fd/*] [FDMin 'fd/min-of] [FDMax 'fd/max-of]]]
  (defmethod sat/diagnostic-form node [{:keys [exprs]}]
    (cons op (expression-forms exprs))))

(doseq [[node op] [[FDNeg 'fd/-] [FDAbs 'fd/abs] [FDBoolToInt 'fd/bool->int]]]
  (defmethod sat/diagnostic-form node [{:keys [expr]}]
    (list op (sat/diagnostic-form expr))))

(doseq [[node op] [[FDQuot 'fd/quot] [FDRem 'fd/rem] [FDMod 'fd/mod]]]
  (defmethod sat/diagnostic-form node [{:keys [lhs rhs]}]
    (list op (sat/diagnostic-form lhs) (sat/diagnostic-form rhs))))

(defmethod sat/diagnostic-form FDSub [{:keys [lhs rhs-exprs]}]
  (list* 'fd/- (sat/diagnostic-form lhs) (expression-forms rhs-exprs)))

(defmethod sat/diagnostic-form FDPow [{:keys [base exp]}]
  (list 'fd/pow (sat/diagnostic-form base) (sat/diagnostic-form exp)))

(defmethod sat/diagnostic-form FDScalarProd [{:keys [coeffs exprs]}]
  (list 'fd/scalar-product coeffs (expression-forms exprs)))

(defmethod sat/diagnostic-form FDIfElse [{:keys [test then-expr else-expr]}]
  (list 'fd/if-else (sat/diagnostic-form test)
        (sat/diagnostic-form then-expr) (sat/diagnostic-form else-expr)))

(defmethod sat/diagnostic-form FDMember [{:keys [expr vals]}]
  (list 'fd/member (sat/diagnostic-form expr) vals))

(defn- indexed-form [op base & args]
  (cons op (cond-> (vec args) (not (zero? base)) (conj {:base base}))))

(defmethod sat/diagnostic-form FDNth [{:keys [coll idx base]}]
  (indexed-form 'fd/nth base (expression-forms coll) (sat/diagnostic-form idx)))

(doseq [[node op] [[FDArgMax 'fd/argmax] [FDArgMin 'fd/argmin]]]
  (defmethod sat/diagnostic-form node [{:keys [exprs base]}]
    (indexed-form op base (expression-forms exprs))))

(defmethod sat/diagnostic-form DomainDecl [{:keys [vars domain opts]}]
  (let [single? (clojure.core/= 1 (clojure.core/count vars))
        args (if (clojure.core/= :range (:kind domain))
               [(:lo domain) (:hi domain)]
               [(vec (:vals domain))])]
    (list* (if single? 'fd/in 'fd/in-all) (if single? (first vars) vars)
           (cond-> args opts (conj opts)))))

(defmethod sat/diagnostic-form BoolDecl [{:keys [vars]}]
  (if (clojure.core/= 1 (clojure.core/count vars))
    (list 'fd/bool (first vars))
    (list 'fd/bool-all vars)))

(defn- chain-rel [op a b more]
  (if (empty? more)
    (->FDRel op a b)
    (apply sat/AND (map (fn [[x y]] (->FDRel op x y))
                        (partition 2 1 (list* a b more))))))

(defn =
  "Finite-domain equality constraint (reifiable)."
  ([a b] (->FDRel := a b))
  ([a b & more] (chain-rel := a b more)))

(defn !=
  "Finite-domain disequality constraint (reifiable)."
  [a b]
  (->FDRel :!= a b))

(defn <
  "Finite-domain strict less-than constraint (reifiable)."
  ([a b] (->FDRel :< a b))
  ([a b & more] (chain-rel :< a b more)))

(defn <=
  "Finite-domain less-than-or-equal constraint (reifiable)."
  ([a b] (->FDRel :<= a b))
  ([a b & more] (chain-rel :<= a b more)))

(defn >
  "Finite-domain strict greater-than constraint (reifiable)."
  ([a b] (->FDRel :> a b))
  ([a b & more] (chain-rel :> a b more)))

(defn >=
  "Finite-domain greater-than-or-equal constraint (reifiable)."
  ([a b] (->FDRel :>= a b))
  ([a b & more] (chain-rel :>= a b more)))

(defn member
  "Membership constraint: expr takes a value in vals (reifiable)."
  [expr vals]
  (->FDMember expr (into (sorted-set) (map #(validate-long-value! % "fd/member")) vals)))

;; Phase 1 Global Constraints
(defrecord FDAllDifferent [exprs except-zero?])
(defrecord FDCount [exprs val cnt])
(defrecord FDGCC [exprs val-counts closed?])
(defrecord FDElement [idx coll val base])
(defrecord FDTable [exprs tuples positive?])

(defmethod sat/diagnostic-form FDAllDifferent [{:keys [exprs except-zero?]}]
  (list (if except-zero? 'fd/all-different-except-0 'fd/all-different) (expression-forms exprs)))

(defmethod sat/diagnostic-form FDCountExpr [{:keys [exprs val]}]
  (list 'fd/count (expression-forms exprs) (sat/diagnostic-form val)))

(defmethod sat/diagnostic-form FDNValueExpr [{:keys [exprs]}]
  (list 'fd/nvalue (expression-forms exprs)))

(defmethod sat/diagnostic-form FDCount [{:keys [exprs val cnt]}]
  (list 'fd/count (expression-forms exprs) (sat/diagnostic-form val) (sat/diagnostic-form cnt)))

(defmethod sat/diagnostic-form FDGCC [{:keys [exprs val-counts closed?]}]
  (list 'fd/cardinality (expression-forms exprs) (mapv expression-forms val-counts) {:closed closed?}))

(defmethod sat/diagnostic-form FDElement [{:keys [idx coll val base]}]
  (indexed-form 'fd/element base (sat/diagnostic-form idx) (expression-forms coll) (sat/diagnostic-form val)))

(defmethod sat/diagnostic-form FDTable [{:keys [exprs tuples positive?]}]
  (list (if positive? 'fd/table-in 'fd/table-notin) (expression-forms exprs) tuples))

(defn all-different
  "Global constraint: all FD variables/expressions in exprs take pairwise distinct values."
  [exprs]
  (->FDAllDifferent (vec exprs) false))

(defn all-different-except-0
  "Global constraint: all non-zero values among exprs are pairwise distinct (0 may repeat)."
  [exprs]
  (->FDAllDifferent (vec exprs) true))

(defn count
  "Count occurrences of `val` in `exprs`.
   - 2-arg `(fd/count exprs val)`: FD expression equal to the number of elements in `exprs`
     equal to `val` (usable in arithmetic, inequalities, objectives, and reified formulas).
   - 3-arg `(fd/count exprs val cnt)`: global constraint asserting that the count equals `cnt`.
   `val` and `cnt` may be integer constants or FD variables/expressions."
  ([exprs val]
   (->FDCountExpr (vec exprs) val))
  ([exprs val cnt]
   (->FDCount (vec exprs) val cnt)))

(defn cardinality
  "Cardinality constraint (GCC).
   val-counts is a map {val count-expr ...} or sequence of [val count-expr] pairs.
   Optional opts map supports {:closed true} to forbid values outside val-counts."
  ([exprs val-counts]
   (cardinality exprs val-counts nil))
  ([exprs val-counts opts]
   (let [pairs (if (map? val-counts) (vec val-counts) (mapv vec val-counts))]
     (->FDGCC (vec exprs) pairs (boolean (:closed opts))))))

(defn element
  "Element constraint: coll[idx] = val.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing).
   coll may contain integer constants and/or FD variables/expressions."
  ([idx coll val]
   (element idx coll val nil))
  ([idx coll val opts]
   (->FDElement idx (vec coll) val (validate-index-base! opts "fd/element"))))

(defn- validate-table-tuples! [tuples expected-arity fn-name err-msg]
  (mapv (fn [tup]
          (when (not= (clojure.core/count tup) expected-arity)
            (throw (ex-info err-msg
                            {:expected expected-arity
                             :actual (clojure.core/count tup)
                             :tuple tup})))
          (mapv (fn [v]
                  (when-not (and (integer? v)
                                 (clojure.core/>= v Long/MIN_VALUE)
                                 (clojure.core/<= v Long/MAX_VALUE))
                    (throw (ex-info (str fn-name " expects 64-bit signed integer tuple entries, got "
                                         (pr-str v) " in tuple " (pr-str tup))
                                    {:value v :tuple tup :context fn-name})))
                  (long v))
                tup))
        tuples))

(defn table-in
  "Extensional positive table constraint: the tuple of values assigned to exprs
   must be one of tuples (collection of integer vectors)."
  [exprs tuples]
  (let [ev (vec exprs)]
    (->FDTable ev (validate-table-tuples! tuples (clojure.core/count ev)
                                          "fd/table-in" "table-in tuple arity mismatch")
               true)))

(defn table-notin
  "Extensional negative table constraint: the tuple of values assigned to exprs
   must NOT be any of tuples (collection of integer vectors)."
  [exprs tuples]
  (let [ev (vec exprs)]
    (->FDTable ev (validate-table-tuples! tuples (clojure.core/count ev)
                                          "fd/table-notin" "table-notin tuple arity mismatch")
               false)))

;; Phase 2 & 3 Global Constraints & Desugared Non-Linear Constraints
(defrecord FDMinConstr [target exprs])
(defrecord FDMaxConstr [target exprs])
(defrecord FDAbsConstr [target expr])
(defrecord FDMulConstr [target lhs rhs])
(defrecord FDLex [xs ys strict?])
(defrecord FDDisjunctive [starts durations])
(defrecord FDDiffn [xs ys dxs dys])
(defrecord FDCumulative [starts durations resources capacity])

(defn increasing
  "Ordering constraint: e_0 <= e_1 <= ... <= e_{n-1} (reifiable)."
  [exprs]
  (let [v (vec exprs)]
    (if (clojure.core/< (clojure.core/count v) 2)
      true
      (apply <= v))))

(defn increasing-strict
  "Strict ordering constraint: e_0 < e_1 < ... < e_{n-1} (reifiable)."
  [exprs]
  (let [v (vec exprs)]
    (if (clojure.core/< (clojure.core/count v) 2)
      true
      (apply < v))))

(defn decreasing
  "Ordering constraint: e_0 >= e_1 >= ... >= e_{n-1} (reifiable)."
  [exprs]
  (let [v (vec exprs)]
    (if (clojure.core/< (clojure.core/count v) 2)
      true
      (apply >= v))))

(defn decreasing-strict
  "Strict ordering constraint: e_0 > e_1 > ... > e_{n-1} (reifiable)."
  [exprs]
  (let [v (vec exprs)]
    (if (clojure.core/< (clojure.core/count v) 2)
      true
      (apply > v))))

(defn lex<=
  "Lexicographic constraint: vector xs is lexicographically <= vector ys (negatable)."
  [xs ys]
  (let [xv (vec xs) yv (vec ys)]
    (when (not= (clojure.core/count xv) (clojure.core/count yv))
      (throw (ex-info "lex<= requires equal-length sequences"
                      {:xs-count (clojure.core/count xv) :ys-count (clojure.core/count yv)})))
    (->FDLex xv yv false)))

(defn lex<
  "Strict lexicographic constraint: vector xs is lexicographically < vector ys (negatable)."
  [xs ys]
  (let [xv (vec xs) yv (vec ys)]
    (when (not= (clojure.core/count xv) (clojure.core/count yv))
      (throw (ex-info "lex< requires equal-length sequences"
                      {:xs-count (clojure.core/count xv) :ys-count (clojure.core/count yv)})))
    (->FDLex xv yv true)))

(defn disjunctive
  "1D non-overlapping scheduling constraint: tasks with start times `starts` and
   `durations` do not overlap on a unary resource (zero-duration tasks do not overlap)."
  [starts durations]
  (let [sv (vec starts) dv (vec durations)]
    (when (not= (clojure.core/count sv) (clojure.core/count dv))
      (throw (ex-info "disjunctive requires equal-length starts and durations"
                      {:starts-count (clojure.core/count sv) :durations-count (clojure.core/count dv)})))
    (->FDDisjunctive sv dv)))

(defn diffn
  "2D non-overlapping rectangles constraint.
   Arities:
     (fd/diffn xs ys dxs dys)  ; parallel sequences of origins and sizes
     (fd/diffn rects)          ; sequence of [x y dx dy] tuples"
  ([rects]
   (let [rs (vec rects)]
     (->FDDiffn (mapv #(clojure.core/nth % 0) rs)
                (mapv #(clojure.core/nth % 1) rs)
                (mapv #(clojure.core/nth % 2) rs)
                (mapv #(clojure.core/nth % 3) rs))))
  ([xs ys dxs dys]
   (let [xv (vec xs) yv (vec ys) dxv (vec dxs) dyv (vec dys)
         n (clojure.core/count xv)]
     (when-not (clojure.core/= n (clojure.core/count yv) (clojure.core/count dxv) (clojure.core/count dyv))
       (throw (ex-info "diffn requires equal-length xs, ys, dxs, dys"
                       {:counts [n (clojure.core/count yv) (clojure.core/count dxv) (clojure.core/count dyv)]})))
     (->FDDiffn xv yv dxv dyv))))

(defn cumulative
  "Cumulative resource scheduling constraint: at every time instant t, the sum of
   non-negative `resources` of tasks running at time t (starts[i] <= t < starts[i] + durations[i],
   with non-negative `durations`) does not exceed non-negative `capacity`."
  [starts durations resources capacity]
  (let [sv (vec starts) dv (vec durations) rv (vec resources)
        n (clojure.core/count sv)]
    (when-not (clojure.core/= n (clojure.core/count dv) (clojure.core/count rv))
      (throw (ex-info "cumulative requires equal-length starts, durations, resources"
                      {:counts [n (clojure.core/count dv) (clojure.core/count rv)]})))
    (dotimes [i n]
      (let [d (clojure.core/nth dv i)
            r (clojure.core/nth rv i)]
        (when (and (integer? d) (neg? d))
          (throw (ex-info (str "fd/cumulative requires non-negative durations, got " (pr-str d))
                          {:index i :duration d})))
        (when (and (integer? r) (neg? r))
          (throw (ex-info (str "fd/cumulative requires non-negative resources, got " (pr-str r))
                          {:index i :resource r})))))
    (when (and (integer? capacity) (neg? capacity))
      (throw (ex-info (str "fd/cumulative requires non-negative capacity, got " (pr-str capacity))
                      {:capacity capacity})))
    (->FDCumulative sv dv rv capacity)))

;; ---------------------------------------------------------------------------
;; Phase 4: Graph & Automata Global Constraints
;; ---------------------------------------------------------------------------

(defrecord FDGraphConstraint [kind nodes edges directed? multigraph? required-nodes
                              sources dests])
(defrecord FDCircuit [succs base subcircuit?])
(defrecord FDRegular [exprs start accept transitions])
(defrecord FDNValue [exprs cnt])
(defrecord FDAssignment [xs ys base])
(defrecord FDValuePrecede [s t exprs])

(defmethod sat/diagnostic-form FDLex [{:keys [xs ys strict?]}]
  (list (if strict? 'fd/lex< 'fd/lex<=) (expression-forms xs) (expression-forms ys)))

(defmethod sat/diagnostic-form FDDisjunctive [{:keys [starts durations]}]
  (list 'fd/disjunctive (expression-forms starts) (expression-forms durations)))

(defmethod sat/diagnostic-form FDDiffn [{:keys [xs ys dxs dys]}]
  (cons 'fd/diffn (mapv expression-forms [xs ys dxs dys])))

(defmethod sat/diagnostic-form FDCumulative [{:keys [starts durations resources capacity]}]
  (list 'fd/cumulative (expression-forms starts) (expression-forms durations)
        (expression-forms resources) (sat/diagnostic-form capacity)))

(defmethod sat/diagnostic-form FDCircuit [{:keys [succs base subcircuit?]}]
  (indexed-form (if subcircuit? 'fd/subcircuit 'fd/circuit) base (expression-forms succs)))

(defmethod sat/diagnostic-form FDRegular [{:keys [exprs] :as node}]
  (list 'fd/regular (expression-forms exprs) (select-keys node [:start :accept :transitions])))

(defmethod sat/diagnostic-form FDNValue [{:keys [exprs cnt]}]
  (list 'fd/nvalue (expression-forms exprs) (sat/diagnostic-form cnt)))

(defmethod sat/diagnostic-form FDAssignment [{:keys [xs ys base]}]
  (indexed-form 'fd/assignment base (expression-forms xs) (expression-forms ys)))

(defmethod sat/diagnostic-form FDValuePrecede [{:keys [s t exprs]}]
  (list 'fd/value-precede s t (expression-forms exprs)))

(defn- map-edge-init? [x]
  (and (map? x)
       (not (:node (meta x)))
       (contains? x :src)
       (contains? x :dest)))

(defn- adj-map-init? [x]
  (and (map? x)
       (not (:node (meta x)))
       (not (map-edge-init? x))))

(defn- vec-edge-init? [x]
  (and (vector? x)
       (not (:node (meta x)))
       (or (:edge (meta x))
           (clojure.core/= (clojure.core/count x) 2)
           (clojure.core/= (clojure.core/count x) 3))))

(defn- default-multigraph-edge-var [desc]
  (if (clojure.core/= (clojure.core/count desc) 3)
    (let [extra (clojure.core/nth desc 2)]
      (if (map-edge-init? extra)
        extra
        desc))
    desc))

(defn- validate-graph-var-key! [role var-key label]
  (when (or (nil? var-key) (boolean? var-key) (sat/library-node? var-key))
    (let [opt-name (if (clojure.core/= role :node) ":node-var-fn" ":edge-var-fn")
          example  (if (clojure.core/= role :node) "#(vector :node %)" "#(vector :edge %)")]
      (throw (ex-info (str "Invalid graph " (name role) " decision variable " (pr-str var-key)
                           " (for " (name role) " " (pr-str label) "): "
                           "nil, booleans, and formula/expression/constraint records cannot be used as "
                           "graph decision variables; pass " opt-name " (e.g. " example
                           ") to wrap labels as safe keys")
                      {:role role :var var-key :label label}))))
  var-key)

(defn- parse-graph-inits
  "Parse Ubergraph-style graph inits into normalized {:nodes [...] :edges [...] :required-nodes #{...}}.
   Supports adjacency maps (unweighted/weighted/attributed), vectors/lists/sets of edge/node inits
   ([u v], [u v extra], {:src u :dest v ...}, nested adj maps, plain nodes, ^:node / ^:edge metadata)."
  [g opts]
  (let [opts (or opts {})
        directed? (boolean (:directed opts))
        multigraph? (boolean (:multigraph opts))
        node-var-fn (or (:node-var-fn opts) identity)
        edge-var-fn (or (:edge-var-fn opts)
                        (if multigraph?
                          default-multigraph-edge-var
                          (fn [[u v]] [u v])))
        raw-inits (cond
                    (adj-map-init? g) [g]
                    (or (sequential? g) (set? g)) g
                    :else (throw (ex-info "Graph must be an adjacency map or collection of graph inits"
                                          {:graph g})))
        nodes-acc (volatile! (transient []))
        seen-nodes (volatile! (transient #{}))
        add-node! (fn [n]
                    (when-not (contains? @seen-nodes n)
                      (vswap! seen-nodes conj! n)
                      (vswap! nodes-acc conj! n)))
        raw-edges (volatile! (transient []))
        add-edge! (fn [u v extra desc init-form]
                    (add-node! u)
                    (add-node! v)
                    (vswap! raw-edges conj!
                            {:src u :dest v :extra extra :desc desc :init init-form}))]
    ;; 1. Walk all inits
    (doseq [item raw-inits]
      (cond
        (adj-map-init? item)
        (doseq [[src nbrs] item]
          (add-node! src)
          (cond
            (map? nbrs)
            (doseq [[dest extra] nbrs]
              (add-edge! src dest extra [src dest extra] [src dest extra]))

            (or (sequential? nbrs) (set? nbrs))
            (doseq [dest nbrs]
              (add-edge! src dest nil [src dest] [src dest]))

            :else
            (throw (ex-info "Adjacency map values must be maps or collections of neighbors"
                            {:src src :neighbors nbrs}))))

        (map-edge-init? item)
        (let [u (:src item)
              v (:dest item)]
          (add-node! u)
          (add-node! v)
          (when-not (and (not directed?) (:mirror? item))
            (add-edge! u v item [u v item] item)))

        (vec-edge-init? item)
        (let [u (clojure.core/nth item 0)
              v (clojure.core/nth item 1)
              extra (when (clojure.core/= (clojure.core/count item) 3) (clojure.core/nth item 2))
              desc (if (clojure.core/= (clojure.core/count item) 3) [u v extra] [u v])]
          (add-edge! u v extra desc desc))

        :else
        (add-node! item)))

    ;; 2. Map node vars and check uniqueness & validity
    (let [node-ids (persistent! @nodes-acc)
          node-set (set node-ids)
          nodes-vec (mapv (fn [n] {:node n :var (validate-graph-var-key! :node (node-var-fn n) n)}) node-ids)
          node-var-set (into #{} (map :var) nodes-vec)]
      (when (not= (clojure.core/count node-var-set) (clojure.core/count nodes-vec))
        (throw (ex-info "Duplicate node decision variables produced by :node-var-fn"
                        {:nodes nodes-vec})))

      ;; 3. Map edge vars, deduplicate, and check collisions & validity
      (let [ep-key (fn [u v]
                     (if directed?
                       [u v]
                       (if (clojure.core/= u v) #{u} #{u v})))
            [edges-vec _ _]
            (reduce
              (fn [[acc seen-ep evar->ep] e]
                (let [u (:src e)
                      v (:dest e)
                      ek (ep-key u v)
                      ev (validate-graph-var-key! :edge (edge-var-fn (:desc e)) (:desc e))]
                  (when (contains? node-var-set ev)
                    (throw (ex-info (str "Edge decision variable collides with a node decision variable: "
                                         (pr-str ev))
                                    {:var ev :edge (:desc e)})))
                  (let [prev-ek (get evar->ep ev)]
                    (when (and (some? prev-ek) (not= prev-ek ek))
                      (throw (ex-info (str "Edge decision variable reused for distinct endpoint pairs: "
                                           (pr-str ev))
                                      {:var ev :endpoints-1 prev-ek :endpoints-2 ek}))))
                  (let [dedup-k (if multigraph? [ek ev] ek)]
                    (if (contains? seen-ep dedup-k)
                      [acc seen-ep evar->ep]
                      [(conj acc (assoc e :var ev :ep-key ek))
                       (conj seen-ep dedup-k)
                       (assoc evar->ep ev ek)]))))
              [[] #{} {}]
              (persistent! @raw-edges))
            spanning (:spanning opts)
            req-nodes (cond
                        (or (nil? spanning) (false? spanning)) #{}
                        (true? spanning) node-set
                        (or (set? spanning) (sequential? spanning))
                        (let [rs (set spanning)]
                          (doseq [r rs]
                            (when-not (contains? node-set r)
                              (throw (ex-info (str "Unknown node in :spanning collection: " (pr-str r))
                                              {:node r}))))
                          rs)
                        :else
                        (throw (ex-info ":spanning must be false, true, or a collection of nodes"
                                        {:spanning spanning})))]
        {:nodes nodes-vec
         :node-set node-set
         :edges edges-vec
         :directed? directed?
         :multigraph? multigraph?
         :required-nodes req-nodes}))))

(defn connected
  "Subgraph connectivity constraint over graph `g` (Ubergraph-style inits).
   Options:
     :directed    false (default: undirected connected) | true (strongly connected)
     :multigraph  false (default) | true (allow parallel edges)
     :spanning    false (default) | true (all nodes) | coll of required nodes
     :node-var-fn 1-arg fn of node (default identity)
     :edge-var-fn 1-arg fn of normalized edge descriptor [u v] or [u v extra]"
  ([g] (connected g nil))
  ([g opts]
   (let [{:keys [nodes edges directed? multigraph? required-nodes]} (parse-graph-inits g opts)]
     (->FDGraphConstraint :connected nodes edges directed? multigraph? required-nodes nil nil))))

(defn acyclic
  "Subgraph acyclicity constraint over graph `g` (Ubergraph-style inits).
   Default `:directed false` enforces an undirected forest; `:directed true` enforces a DAG.
   Accepts same options map as `fd/connected`."
  ([g] (acyclic g nil))
  ([g opts]
   (let [{:keys [nodes edges directed? multigraph? required-nodes]} (parse-graph-inits g opts)]
     (->FDGraphConstraint :acyclic nodes edges directed? multigraph? required-nodes nil nil))))

(defn tree
  "Subgraph tree constraint over graph `g` (Ubergraph-style inits).
   Default `:directed false` enforces an undirected tree; `:directed true` enforces a
   directed rooted tree (arborescence).
   Accepts same options map as `fd/connected` (e.g. `{:spanning true}` for spanning tree,
   or `{:spanning #{:t1 :t2 :t3}}` for Steiner tree)."
  ([g] (tree g nil))
  ([g opts]
   (let [{:keys [nodes edges directed? multigraph? required-nodes]} (parse-graph-inits g opts)]
     (->FDGraphConstraint :tree nodes edges directed? multigraph? required-nodes nil nil))))

(defn- parse-path-endpoints
  "Parse a `source` or `dest` argument for `fd/path` into a vector of {:node n :cond expr}.
   Accepts:
     - a single node in `g`
     - a collection/set of candidate nodes in `g`
     - a predicate `(fn [node] bool)` over nodes in `g`
     - a map `{node bool-expr, ...}` specifying dynamic eligibility conditions per candidate node."
  [spec node-ids node-set role]
  (cond
    (contains? node-set spec)
    [{:node spec :cond true}]

    (fn? spec)
    (mapv (fn [n] {:node n :cond true}) (filterv spec node-ids))

    (map? spec)
    (do
      (doseq [n (keys spec)]
        (when-not (contains? node-set n)
          (throw (ex-info (str "Unknown path " role " node: " (pr-str n)) {role n}))))
      (mapv (fn [[n expr]] {:node n :cond expr}) spec))

    (or (set? spec) (sequential? spec))
    (let [ns (if (set? spec) (vec spec) (vec (distinct spec)))]
      (doseq [n ns]
        (when-not (contains? node-set n)
          (throw (ex-info (str "Unknown path " role " node: " (pr-str n)) {role n}))))
      (mapv (fn [n] {:node n :cond true}) ns))

    :else
    (throw (ex-info (str "Unknown path " role " node: " (pr-str spec)) {role spec}))))

(defn path
  "Simple path constraint over graph `g` (Ubergraph-style inits) from `source` to `dest`.
   Both `source` and `dest` may be:
     - a single node in `g`
     - a collection/set of candidate nodes in `g`
     - a predicate `(fn [node] bool)` matching candidate nodes in `g`
     - a map `{node bool-expr}` mapping candidate nodes to Boolean eligibility vars/formulas
   Default `:directed false` enforces an undirected path; `:directed true` enforces a directed path.
   Accepts same options map as `fd/connected` (e.g. `{:spanning true}` for Hamiltonian path)."
  ([g source dest] (path g source dest nil))
  ([g source dest opts]
   (let [{:keys [nodes node-set edges directed? multigraph? required-nodes]} (parse-graph-inits g opts)
         node-ids (mapv :node nodes)
         sources (parse-path-endpoints source node-ids node-set "source")
         dests (parse-path-endpoints dest node-ids node-set "destination")
         req' (cond-> required-nodes
                (and (clojure.core/= (clojure.core/count sources) 1)
                     (true? (:cond (first sources))))
                (conj (:node (first sources)))
                (and (clojure.core/= (clojure.core/count dests) 1)
                     (true? (:cond (first dests))))
                (conj (:node (first dests))))]
     (->FDGraphConstraint :path nodes edges directed? multigraph?
                          req' sources dests))))

(defn hcp
  "Hamiltonian / single-cycle constraint over graph `g` (Ubergraph-style inits).
   Default `:directed false` enforces an undirected single cycle; `:directed true` enforces
   a directed single cycle. Empty and singleton subgraphs are allowed unless constrained
   (e.g. `{:spanning true}` for a full Hamiltonian cycle, or `(at-least 2 (fd/node-vars c))`).
   Accepts same options map as `fd/connected`."
  ([g] (hcp g nil))
  ([g opts]
   (let [{:keys [nodes edges directed? multigraph? required-nodes]} (parse-graph-inits g opts)]
     (->FDGraphConstraint :hcp nodes edges directed? multigraph? required-nodes nil nil))))

(defn node-vars
  "Return the set of Boolean decision variable keys for all nodes in a graph constraint."
  [^FDGraphConstraint c]
  (into #{} (map :var) (:nodes c)))

(defn edge-vars
  "Return the set of Boolean decision variable keys for all edges in a graph constraint."
  [^FDGraphConstraint c]
  (into #{} (map :var) (:edges c)))

(defn graph-vars
  "Return {:nodes #{...} :edges #{...}} of all Boolean decision variable keys in a graph constraint."
  [^FDGraphConstraint c]
  {:nodes (node-vars c)
   :edges (edge-vars c)})

(defmethod sat/diagnostic-form FDGraphConstraint
  [{:keys [kind nodes edges directed? multigraph? required-nodes sources dests]}]
  ;; Only the evaluated node and edge keys survive graph construction.
  (let [incident (into #{} (mapcat (juxt :src :dest)) edges)
        isolated (remove #(contains? incident %) (map :node nodes))
        graph (into (mapv :init edges) isolated)
        endpoint (fn [entries]
                   (into {} (map (fn [{:keys [node cond]}] [node (sat/diagnostic-form cond)])) entries))
        edge-key (if multigraph? default-multigraph-edge-var #(subvec % 0 2))
        opts (cond-> {}
               directed? (assoc :directed true)
               multigraph? (assoc :multigraph true)
               (seq required-nodes) (assoc :spanning required-nodes)
               (some #(not= (:node %) (:var %)) nodes)
               (assoc :node-var-fn (into {} (map (juxt :node :var)) nodes))
               (some #(not= (edge-key (:desc %)) (:var %)) edges)
               (assoc :edge-var-fn (into {} (map (juxt :desc :var)) edges)))]
    (cons (symbol "fd" (name kind))
          (cond-> [graph]
            (clojure.core/= kind :path) (conj (endpoint sources) (endpoint dests))
            (seq opts) (conj opts)))))

(defn circuit
  "Hamiltonian circuit constraint over FD integer successor variables `succs`.
   `succs[i]` is the index of the successor visited after node `i`.
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing)."
  ([succs] (circuit succs nil))
  ([succs opts]
   (->FDCircuit (vec succs) (validate-index-base! opts "fd/circuit") false)))

(defn subcircuit
  "Single subcircuit constraint over FD integer successor variables `succs`.
   Omitted nodes point to themselves (`succs[i] = base + i`); included nodes form at most
   one single directed cycle. Uses 0-based indexing by default (pass {:base 1} for 1-based)."
  ([succs] (subcircuit succs nil))
  ([succs opts]
   (->FDCircuit (vec succs) (validate-index-base! opts "fd/subcircuit") true)))

;; ---------------------------------------------------------------------------
;; Pure-Clojure Regex-to-Automaton Compiler & Combinators (for fd/regular)
;; ---------------------------------------------------------------------------

(defn- parse-regex-int-token [^String s ^long pos ^long len]
  ;; Parse <int> starting at '<'
  (let [close (.indexOf s (int \>) (int (inc pos)))]
    (when (neg? close)
      (throw (ex-info "Unclosed '<...>' integer token in regex" {:pattern s :pos pos})))
    (let [tok (.substring s (int (inc pos)) (int close))
          n (try (Long/parseLong tok)
                 (catch NumberFormatException _
                   (throw (ex-info (str "Invalid integer token <" tok "> in regex")
                                   {:pattern s :token tok}))))]
      [n (inc close)])))

(defn- parse-regex-class [^String s ^long start-pos ^long len]
  ;; Parse [...] starting after '['; whitespace outside <...> is ignored.
  (let [skip-ws (fn [^long p]
                  (loop [i p]
                    (if (and (clojure.core/< i len)
                             (Character/isWhitespace (.charAt s (int i))))
                      (recur (inc i))
                      i)))
        read-bound
        (fn [^long p0]
          (let [p (skip-ws p0)]
            (when (clojure.core/>= p len)
              (throw (ex-info "Unclosed '[' character class in regex" {:pattern s})))
            (let [ch (.charAt s (int p))]
              (cond
                (clojure.core/= ch \<) (parse-regex-int-token s p len)
                (and (clojure.core/>= (int ch) (int \0))
                     (clojure.core/<= (int ch) (int \9)))
                [(long (clojure.core/- (int ch) (int \0))) (inc p)]
                :else
                (throw (ex-info (str "Unexpected character '" ch "' in regex character class")
                                {:pattern s :pos p}))))))]
    (loop [p (skip-ws start-pos)
           syms #{}]
      (when (clojure.core/>= p len)
        (throw (ex-info "Unclosed '[' character class in regex" {:pattern s})))
      (let [ch (.charAt s (int p))]
        (if (clojure.core/= ch \])
          (do
            (when (empty? syms)
              (throw (ex-info "Empty character class '[]' in regex" {:pattern s :pos p})))
            [[:class syms] (inc p)])
          (let [[v1 p1] (read-bound p)
                p1' (skip-ws p1)]
            (if (and (clojure.core/< p1' len) (clojure.core/= (.charAt s (int p1')) \-))
              (let [[v2 p2] (read-bound (inc p1'))]
                (when (clojure.core/> (long v1) (long v2))
                  (throw (ex-info "Invalid descending range in regex character class"
                                  {:pattern s :lo v1 :hi v2})))
                (let [hi-v (long v2)
                      syms' (loop [acc syms, v (long v1)]
                              (let [acc' (conj acc v)]
                                (if (clojure.core/< v hi-v)
                                  (recur acc' (clojure.core/inc v))
                                  acc')))]
                  (recur (skip-ws (long p2)) syms')))
              (recur p1' (conj syms (long v1))))))))))

(defn- parse-regex-brace [^String s ^long start-pos ^long len]
  ;; Parse {n}, {n,}, {n,m} starting after '{'
  (let [close (.indexOf s (int \}) (int start-pos))]
    (when (neg? close)
      (throw (ex-info "Unclosed '{...}' quantifier in regex" {:pattern s :pos start-pos})))
    (let [body (.substring s (int start-pos) (int close))
          comma (.indexOf body (int \,))]
      (if (neg? comma)
        (let [n (try (Long/parseLong body)
                     (catch NumberFormatException _
                       (throw (ex-info (str "Invalid quantifier {" body "} in regex") {:pattern s}))))]
          (when (neg? n)
            (throw (ex-info "Negative repetition count in regex" {:pattern s :n n})))
          [[n n] (inc close)])
        (let [lo-str (.substring body 0 (int comma))
              hi-str (.substring body (int (inc comma)))
              lo (try (Long/parseLong lo-str)
                      (catch NumberFormatException _
                        (throw (ex-info (str "Invalid quantifier {" body "} in regex") {:pattern s}))))
              hi (if (empty? hi-str)
                   nil
                   (try (Long/parseLong hi-str)
                        (catch NumberFormatException _
                          (throw (ex-info (str "Invalid quantifier {" body "} in regex") {:pattern s})))))]
          (when (or (neg? lo) (and (some? hi) (clojure.core/< (long hi) lo)))
            (throw (ex-info (str "Invalid quantifier bounds {" body "} in regex") {:pattern s})))
          [[lo hi] (inc close)])))))

(defn- parse-regex-ast [^String s]
  (let [len (long (.length s))
        skip-ws (fn [^long p]
                  (loop [i p]
                    (if (and (clojure.core/< i len)
                             (Character/isWhitespace (.charAt s (int i))))
                      (recur (inc i))
                      i)))]
    (letfn [(parse-alt [^long p0]
              (loop [[branch p1] (parse-cat p0)
                     branches [branch]]
                (let [p1 (skip-ws p1)]
                  (if (and (clojure.core/< p1 len) (clojure.core/= (.charAt s (int p1)) \|))
                    (let [[b2 p2] (parse-cat (inc p1))]
                      (recur [b2 p2] (conj branches b2)))
                    [(if (clojure.core/= (clojure.core/count branches) 1)
                       (first branches)
                       [:alt branches])
                     p1]))))

            (parse-cat [^long p0]
              (loop [p (skip-ws p0)
                     items []]
                (if (or (clojure.core/>= p len)
                        (let [ch (.charAt s (int p))]
                          (or (clojure.core/= ch \|) (clojure.core/= ch \)))))
                  [(case (clojure.core/count items)
                     0 [:empty]
                     1 (first items)
                     [:cat items])
                   p]
                  (let [[atom-ast p1] (parse-atom p)
                        [q-ast p2] (parse-quantifiers atom-ast p1)]
                    (recur (skip-ws p2) (conj items q-ast))))))

            (parse-atom [^long p]
              (let [ch (.charAt s (int p))]
                (cond
                  (clojure.core/= ch \()
                  (let [[inner p1] (parse-alt (inc p))]
                    (when (or (clojure.core/>= p1 len) (not= (.charAt s (int p1)) \)))
                      (throw (ex-info "Unclosed '(' group in regex" {:pattern s :pos p})))
                    [inner (inc p1)])

                  (clojure.core/= ch \[)
                  (parse-regex-class s (inc p) len)

                  (clojure.core/= ch \<)
                  (let [[n p1] (parse-regex-int-token s p len)]
                    [[:lit n] p1])

                  (clojure.core/= ch \.)
                  [[:any] (inc p)]

                  (and (clojure.core/>= (int ch) (int \0))
                       (clojure.core/<= (int ch) (int \9)))
                  [[:lit (long (clojure.core/- (int ch) (int \0)))] (inc p)]

                  :else
                  (throw (ex-info (str "Unexpected character '" ch "' in regex at position " p)
                                  {:pattern s :pos p})))))

            (parse-quantifiers [ast ^long p0]
              (loop [cur ast
                     p (skip-ws p0)]
                (if (clojure.core/>= p len)
                  [cur p]
                  (let [ch (.charAt s (int p))]
                    (cond
                      (clojure.core/= ch \*) (recur [:star cur] (skip-ws (inc p)))
                      (clojure.core/= ch \+) (recur [:plus cur] (skip-ws (inc p)))
                      (clojure.core/= ch \?) (recur [:opt cur] (skip-ws (inc p)))
                      (clojure.core/= ch \{)
                      (let [[[lo hi] p1] (parse-regex-brace s (inc p) len)]
                        (recur [:repeat cur lo hi] (skip-ws (long p1))))
                      :else [cur p])))))]
      (let [[ast p-end] (parse-alt 0)
            p-end (skip-ws p-end)]
        (when (clojure.core/< p-end len)
          (throw (ex-info (str "Unexpected trailing character '" (.charAt s (int p-end)) "' in regex")
                          {:pattern s :pos p-end})))
        ast))))

(defn- elim-eps-and-compact
  "Convert an epsilon-NFA {:start s :accept #{...} :trans {s {sym-or-:eps #{...}}}}
   into a clean, compact, epsilon-free automaton map {:start 0 :accept #{...} :transitions {...}}."
  [{:keys [start accept trans]}]
  (let [eps-closure
        (fn [s0]
          (loop [stack [s0]
                 seen #{s0}]
            (if (empty? stack)
              seen
              (let [u (peek stack)
                    st' (pop stack)
                    nxt (remove seen (get-in trans [u :eps]))]
                (recur (into st' nxt) (into seen nxt))))))
        ;; BFS reachable states after epsilon elimination
        [order raw-trans raw-acc]
        (loop [q (conj clojure.lang.PersistentQueue/EMPTY start)
               seen #{start}
               ord [start]
               tmap {}
               acc-set #{}]
          (if (empty? q)
            [ord tmap acc-set]
            (let [s (peek q)
                  q' (pop q)
                  cl (eps-closure s)
                  is-acc? (boolean (some accept cl))
                  acc' (if is-acc? (conj acc-set s) acc-set)
                  sym-map (reduce (fn [m p]
                                    (reduce (fn [m2 [sym targets]]
                                              (if (clojure.core/= sym :eps)
                                                m2
                                                (update m2 sym (fnil into #{}) targets)))
                                            m
                                            (get trans p)))
                                  {}
                                  cl)
                  new-targets (into [] (comp (mapcat val) (distinct) (remove seen)) sym-map)]
              (recur (into q' new-targets)
                     (into seen new-targets)
                     (into ord new-targets)
                     (if (seq sym-map) (assoc tmap s sym-map) tmap)
                     acc'))))
        id-map (into {} (map-indexed (fn [i s] [s i]) order))
        compact-trans (reduce (fn [m [s sm]]
                                (let [si (id-map s)
                                      sm' (reduce (fn [m2 [sym ts]]
                                                    (let [tids (into #{} (map id-map) ts)]
                                                      (assoc m2 sym (if (clojure.core/= (clojure.core/count tids) 1)
                                                                      (first tids)
                                                                      tids))))
                                                  {}
                                                  sm)]
                                  (assoc m si sm')))
                              {}
                              raw-trans)]
    {:start (id-map start)
     :accept (into #{} (map id-map) raw-acc)
     :transitions compact-trans}))

(def ^:private ^ConcurrentHashMap automaton-cache (ConcurrentHashMap.))
(def ^:private ^:const automaton-cache-limit 4096)

(defn string->automaton
  "Compile a regular expression string over integer symbols into an automaton map
   `{:start ..., :accept #{...}, :transitions {...}}` for use with `fd/regular`.
   Supported syntax:
     - Single digits `0`-`9` match integer values 0..9
     - `<n>` matches multi-digit or negative integers (e.g. `<12>`, `<-1>`)
     - `[...]` character classes & ranges (e.g. `[0-2]`, `[135]`, `[<-1>-<1>]`)
     - `.` wildcard matching any integer in the variable's domain (`:any`)
     - `(...)` grouping, `|` alternation, `*`, `+`, `?`, `{n}`, `{n,}`, `{n,m}` quantifiers
     - Whitespace outside `<...>` and `{...}` is ignored."
  [^String pattern]
  (if-let [cached (when (string? pattern) (.get automaton-cache pattern))]
    cached
    (let [ast (parse-regex-ast pattern)
          ctr (volatile! 0)
          fresh (fn [] (vswap! ctr inc))
          trans (volatile! {})
          add-edge! (fn [u sym v]
                      (vswap! trans update-in [u sym] (fnil conj #{}) v))]
      (letfn [(compile-node [node]
                (case (first node)
                  :empty
                  (let [s (fresh)] [s s])

                  :lit
                  (let [s (fresh) e (fresh)]
                    (add-edge! s (second node) e)
                    [s e])

                  :any
                  (let [s (fresh) e (fresh)]
                    (add-edge! s :any e)
                    [s e])

                  :class
                  (let [s (fresh) e (fresh)]
                    (doseq [sym (second node)]
                      (add-edge! s sym e))
                    [s e])

                  :cat
                  (let [parts (mapv compile-node (second node))]
                    (dotimes [i (dec (clojure.core/count parts))]
                      (add-edge! (second (clojure.core/nth parts i))
                                 :eps
                                 (first (clojure.core/nth parts (inc i)))))
                    [(first (first parts)) (second (peek parts))])

                  :alt
                  (let [s (fresh) e (fresh)]
                    (doseq [b (second node)]
                      (let [[bs be] (compile-node b)]
                        (add-edge! s :eps bs)
                        (add-edge! be :eps e)))
                    [s e])

                  :star
                  (let [s (fresh) e (fresh)
                        [is ie] (compile-node (second node))]
                    (add-edge! s :eps is)
                    (add-edge! s :eps e)
                    (add-edge! ie :eps is)
                    (add-edge! ie :eps e)
                    [s e])

                  :plus
                  (let [s (fresh) e (fresh)
                        [is ie] (compile-node (second node))]
                    (add-edge! s :eps is)
                    (add-edge! ie :eps is)
                    (add-edge! ie :eps e)
                    [s e])

                  :opt
                  (let [s (fresh) e (fresh)
                        [is ie] (compile-node (second node))]
                    (add-edge! s :eps is)
                    (add-edge! s :eps e)
                    (add-edge! ie :eps e)
                    [s e])

                  :repeat
                  (let [[_ inner lo hi] node
                        lo (long lo)
                        req-nodes (vec (repeat lo inner))
                        tail-nodes (cond
                                     (nil? hi) [[:star inner]]
                                     (clojure.core/> (long hi) lo)
                                     (vec (repeat (clojure.core/- (long hi) lo) [:opt inner]))
                                     :else [])
                        all (into req-nodes tail-nodes)]
                    (if (empty? all)
                      (compile-node [:empty])
                      (compile-node [:cat all])))))]
        (let [[s e] (compile-node ast)
              res (elim-eps-and-compact {:start s :accept #{e} :trans @trans})]
          (when (string? pattern)
            (when (clojure.core/>= (.size automaton-cache) automaton-cache-limit)
              (.clear automaton-cache))
            (.putIfAbsent automaton-cache pattern res))
          res)))))

(defn- validate-automaton-sym! [st sym target]
  (if (clojure.core/= sym :any)
    :any
    (do
      (when-not (and (integer? sym)
                     (clojure.core/>= sym Long/MIN_VALUE)
                     (clojure.core/<= sym Long/MAX_VALUE))
        (throw (ex-info (str "fd/regular automaton transition symbol must be a 64-bit signed integer or :any, got "
                             (pr-str sym) " in transition " (pr-str {st {sym target}}))
                        {:state st :symbol sym :target target :transition {st {sym target}}})))
      (long sym))))

(defn- normalize-automaton [a]
  (let [m (if (string? a) (string->automaton a) a)]
    (when-not (and (map? m)
                   (contains? m :start)
                   (contains? m :accept)
                   (map? (:transitions m)))
      (throw (ex-info "Automaton must be a regex string or map {:start ..., :accept ..., :transitions {...}}"
                      {:automaton a})))
    (let [norm-trans (reduce-kv
                       (fn [acc st sym-map]
                         (when-not (map? sym-map)
                           (throw (ex-info (str "Automaton transitions for state " (pr-str st) " must be a map")
                                           {:state st :transitions sym-map})))
                         (assoc acc st
                                (reduce-kv (fn [sm sym target]
                                             (assoc sm (validate-automaton-sym! st sym target) target))
                                           {}
                                           sym-map)))
                       {}
                       (:transitions m))]
      {:start (:start m)
       :accept (if (set? (:accept m)) (:accept m) (set (:accept m)))
       :transitions norm-trans})))

(defn automaton-cat
  "Concatenate one or more automata (regex strings or automaton maps) sequentially."
  [& automata]
  (when (empty? automata)
    (throw (ex-info "automaton-cat requires at least one automaton" {})))
  (let [as (mapv normalize-automaton automata)
        trans (volatile! {})
        add-edge! (fn [u sym v]
                    (vswap! trans update-in [u sym] (fnil conj #{}) v))]
    (dotimes [k (clojure.core/count as)]
      (let [{:keys [transitions]} (clojure.core/nth as k)]
        (doseq [[st sm] transitions
                [sym target] sm]
          (let [ts (if (set? target) target #{target})]
            (doseq [t ts]
              (add-edge! [k st] sym [k t]))))))
    (dotimes [k (dec (clojure.core/count as))]
      (let [acc-k (:accept (clojure.core/nth as k))
            start-next (:start (clojure.core/nth as (inc k)))]
        (doseq [a acc-k]
          (add-edge! [k a] :eps [(inc k) start-next]))))
    (elim-eps-and-compact
      {:start [0 (:start (first as))]
       :accept (into #{} (map (fn [a] [(dec (clojure.core/count as)) a])) (:accept (peek as)))
       :trans @trans})))

(defn automaton-union
  "Return an automaton accepting the union (alternation) of one or more automata."
  [& automata]
  (when (empty? automata)
    (throw (ex-info "automaton-union requires at least one automaton" {})))
  (let [as (mapv normalize-automaton automata)
        trans (volatile! {})
        add-edge! (fn [u sym v]
                    (vswap! trans update-in [u sym] (fnil conj #{}) v))
        acc (volatile! #{})]
    (dotimes [k (clojure.core/count as)]
      (let [{:keys [start accept transitions]} (clojure.core/nth as k)]
        (add-edge! :union-start :eps [k start])
        (doseq [a accept] (vswap! acc conj [k a]))
        (doseq [[st sm] transitions
                [sym target] sm]
          (let [ts (if (set? target) target #{target})]
            (doseq [t ts]
              (add-edge! [k st] sym [k t]))))))
    (elim-eps-and-compact {:start :union-start :accept @acc :trans @trans})))

(defn automaton-intersect
  "Return an automaton accepting the intersection of two or more automata."
  ([a] (normalize-automaton a))
  ([a b]
   (let [{sa :start acc-a :accept ta :transitions} (normalize-automaton a)
         {sb :start acc-b :accept tb :transitions} (normalize-automaton b)
         missing (Object.)
         step-set (fn [tmap st sym]
                    (let [sm (get tmap st)
                          t1 (if sm (get sm sym missing) missing)
                          t2 (if (and sm (not= sym :any)) (get sm :any missing) missing)
                          to-set (fn [x]
                                   (cond
                                     (identical? x missing) #{}
                                     (set? x) x
                                     :else #{x}))]
                      (into (to-set t1) (to-set t2))))
         start-pair [sa sb]
         [order raw-trans raw-acc]
         (loop [q (conj clojure.lang.PersistentQueue/EMPTY start-pair)
                seen #{start-pair}
                ord [start-pair]
                tmap {}
                aset #{}]
           (if (empty? q)
             [ord tmap aset]
             (let [[pa pb :as pair] (peek q)
                   q' (pop q)
                   aset' (if (and (contains? acc-a pa) (contains? acc-b pb))
                           (conj aset pair)
                           aset)
                   sma (get ta pa)
                   smb (get tb pb)
                   explicit-syms (disj (into (set (keys sma)) (keys smb)) :any)
                   sym-map (reduce (fn [m sym]
                                     (let [na (step-set ta pa sym)
                                           nb (step-set tb pb sym)]
                                       (if (and (seq na) (seq nb))
                                         (assoc m sym (set (for [x na y nb] [x y])))
                                         m)))
                                   {}
                                   explicit-syms)
                   sym-map (let [any-a (step-set ta pa :any)
                                 any-b (step-set tb pb :any)]
                             (if (and (seq any-a) (seq any-b))
                               (assoc sym-map :any (set (for [x any-a y any-b] [x y])))
                               sym-map))
                   new-pairs (into [] (comp (mapcat val) (distinct) (remove seen)) sym-map)]
               (recur (into q' new-pairs)
                      (into seen new-pairs)
                      (into ord new-pairs)
                      (if (seq sym-map) (assoc tmap pair sym-map) tmap)
                      aset'))))
         id-map (into {} (map-indexed (fn [i p] [p i]) order))
         compact-trans (reduce (fn [m [p sm]]
                                 (assoc m (id-map p)
                                        (reduce (fn [m2 [sym ps]]
                                                  (let [pids (into #{} (map id-map) ps)]
                                                    (assoc m2 sym (if (clojure.core/= (clojure.core/count pids) 1)
                                                                    (first pids)
                                                                    pids))))
                                                {}
                                                sm)))
                               {}
                               raw-trans)]
     {:start (id-map start-pair)
      :accept (into #{} (map id-map) raw-acc)
      :transitions compact-trans}))
  ([a b & more]
   (reduce automaton-intersect (automaton-intersect a b) more)))

(defn regular
  "Finite automaton (DFA/NFA) membership constraint on sequence `exprs` of FD expressions.
   `automaton` may be either:
     - a regex string (compiled via `fd/string->automaton`, e.g. \"0*1{2}0+10*\"), OR
     - a map:
       {:start       initial-state
        :accept      #{accepting-states...}   ; set or coll of accepting states
        :transitions {state {int-sym-or-:any next-state-or-set-of-next-states ...}}}"
  [exprs automaton]
  (let [{:keys [start accept transitions]} (normalize-automaton automaton)]
    (->FDRegular (vec exprs) start accept transitions)))

(defn nvalue
  "Number of distinct integer values taken by `exprs`.
   - 1-arg `(fd/nvalue exprs)`: FD expression equal to the number of distinct values in `exprs`
     (usable in arithmetic, inequalities, objectives, and reified formulas).
   - 2-arg `(fd/nvalue exprs cnt)`: global constraint asserting that the number of distinct
     values equals `cnt`.
   `cnt` may be an integer constant or FD variable/expression."
  ([exprs]
   (->FDNValueExpr (vec exprs)))
  ([exprs cnt]
   (->FDNValue (vec exprs) cnt)))

(defn assignment
  "Inverse permutation / channeling constraint: `xs[i] = j <=> ys[j] = i` (for 0-based indices).
   Uses 0-based indexing by default (pass {:base 1} for 1-based indexing)."
  ([xs ys] (assignment xs ys nil))
  ([xs ys opts]
   (let [xv (vec xs) yv (vec ys)]
     (when (not= (clojure.core/count xv) (clojure.core/count yv))
       (throw (ex-info "assignment requires equal-length sequences"
                       {:xs-count (clojure.core/count xv) :ys-count (clojure.core/count yv)})))
     (->FDAssignment xv yv (validate-index-base! opts "fd/assignment")))))

(defn value-precede
  "Value symmetry-breaking constraint: if integer `t` appears in `exprs`, then integer `s`
   must appear at a strictly smaller index than the first occurrence of `t`."
  [s t exprs]
  (let [sv (validate-long-value! s "fd/value-precede")
        tv (validate-long-value! t "fd/value-precede")
        ev (vec exprs)]
    (cond
      (clojure.core/= sv tv) true
      (empty? ev) true
      (clojure.core/= (clojure.core/count ev) 1) (->FDRel :!= (first ev) tv)
      :else (->FDValuePrecede sv tv ev))))

(defn value-precede-chain
  "Value symmetry-breaking chain: the first occurrences of values in `vals` appearing in `exprs`
   must follow the order of `vals` (eliminates k! value symmetries)."
  [vals exprs]
  (let [vs (mapv #(validate-long-value! % "fd/value-precede-chain") vals)
        ev (vec exprs)]
    (if (clojure.core/< (clojure.core/count vs) 2)
      true
      (apply sat/AND (for [[s t] (partition 2 1 vs)]
                       (value-precede s t ev))))))

(defn sliding-sum
  "Sliding window sum constraint: every contiguous subsequence of length `window-len`
   in `exprs` sums to at least `lo` and at most `hi` (reifiable)."
  [lo hi window-len exprs]
  (when-not (and (integer? window-len) (pos? (long window-len)))
    (throw (ex-info "sliding-sum window-len must be a positive integer" {:window-len window-len})))
  (let [w (long window-len)
        ev (vec exprs)]
    (if (clojure.core/< (clojure.core/count ev) w)
      true
      (apply sat/AND
             (for [win (partition w 1 ev)
                   :let [s (sum win)]]
               (sat/AND (->FDRel :<= lo s)
                        (->FDRel :<= s hi)))))))

(defn fd-constraint?
  "Returns true if x is an FD relation, global constraint or labeled constraint."
  [x]
  (or (instance? FDRel x)
      (sat/labeled? x)
      (instance? FDMember x)
      (instance? FDAllDifferent x)
      (instance? FDCount x)
      (instance? FDGCC x)
      (instance? FDElement x)
      (instance? FDTable x)
      (instance? FDMinConstr x)
      (instance? FDMaxConstr x)
      (instance? FDAbsConstr x)
      (instance? FDMulConstr x)
      (instance? FDLex x)
      (instance? FDDisjunctive x)
      (instance? FDDiffn x)
      (instance? FDCumulative x)
      (instance? FDGraphConstraint x)
      (instance? FDCircuit x)
      (instance? FDRegular x)
      (instance? FDNValue x)
      (instance? FDAssignment x)
      (instance? FDValuePrecede x)))

;; Internal SAT literal markers & auxiliary FD variables (collision-free)
(defrecord DirectLit [var val])
(defrecord OrderLit [var val])
(defrecord BitLit [var bit])
(defrecord AuxFDVar [id])

(extend-protocol sat/ILibraryNode
  DomainDecl        (-library-node? [_] true)
  BoolDecl          (-library-node? [_] true)
  FDAdd             (-library-node? [_] true)
  FDNeg             (-library-node? [_] true)
  FDSub             (-library-node? [_] true)
  FDMul             (-library-node? [_] true)
  FDQuot            (-library-node? [_] true)
  FDRem             (-library-node? [_] true)
  FDMod             (-library-node? [_] true)
  FDPow             (-library-node? [_] true)
  FDScalarProd      (-library-node? [_] true)
  FDBoolToInt       (-library-node? [_] true)
  FDIfElse          (-library-node? [_] true)
  FDMin             (-library-node? [_] true)
  FDMax             (-library-node? [_] true)
  FDAbs             (-library-node? [_] true)
  FDNth             (-library-node? [_] true)
  FDArgMax          (-library-node? [_] true)
  FDArgMin          (-library-node? [_] true)
  FDCountExpr       (-library-node? [_] true)
  FDNValueExpr      (-library-node? [_] true)
  FDRel             (-library-node? [_] true)
  FDMember          (-library-node? [_] true)
  FDAllDifferent    (-library-node? [_] true)
  FDCount           (-library-node? [_] true)
  FDGCC             (-library-node? [_] true)
  FDElement         (-library-node? [_] true)
  FDTable           (-library-node? [_] true)
  FDMinConstr       (-library-node? [_] true)
  FDMaxConstr       (-library-node? [_] true)
  FDAbsConstr       (-library-node? [_] true)
  FDMulConstr       (-library-node? [_] true)
  FDLex             (-library-node? [_] true)
  FDDisjunctive     (-library-node? [_] true)
  FDDiffn           (-library-node? [_] true)
  FDCumulative      (-library-node? [_] true)
  FDGraphConstraint (-library-node? [_] true)
  FDCircuit         (-library-node? [_] true)
  FDRegular         (-library-node? [_] true)
  FDNValue          (-library-node? [_] true)
  FDAssignment      (-library-node? [_] true)
  FDValuePrecede    (-library-node? [_] true)
  DirectLit         (-library-node? [_] true)
  OrderLit          (-library-node? [_] true)
  BitLit            (-library-node? [_] true)
  AuxFDVar          (-library-node? [_] true))

(extend-protocol sat/IInternalLit
  DirectLit (-internal-lit? [_] true)
  OrderLit  (-internal-lit? [_] true)
  BitLit    (-internal-lit? [_] true))

(defn- reject-fd-expr-in-bool-pos! [expr]
  (if (instance? FDBoolToInt expr)
    (throw (ex-info (str "fd/bool->int is an arithmetic expression, not a constraint "
                         "(use it inside fd/+, fd/=, etc., or use fd/bool / fd/bool-all to declare Boolean variables)")
                    {:expr expr}))
    (throw (ex-info (str "FD arithmetic expression cannot be used directly as a Boolean constraint: "
                         (pr-str expr)
                         " (did you forget a comparison like fd/=, fd/<=, ...?)")
                    {:expr expr}))))

(defn- reject-decl-in-bool-pos! [decl]
  (throw (ex-info (str "FD variable declaration (fd/in / fd/bool) must appear at the top level, "
                       "not nested inside a Boolean formula: " (pr-str decl))
                  {:decl decl})))

(extend-protocol pb/IBooleanFormula
  DirectLit
  (post-formula [this ctx polarity]
    (pb/emit-clause! ctx [(if (clojure.core/= polarity :pos) this (sat/negate this))]))
  (reify-formula [this _ctx _polarity] this)

  OrderLit
  (post-formula [this ctx polarity]
    (pb/emit-clause! ctx [(if (clojure.core/= polarity :pos) this (sat/negate this))]))
  (reify-formula [this _ctx _polarity] this)

  BitLit
  (post-formula [this ctx polarity]
    (pb/emit-clause! ctx [(if (clojure.core/= polarity :pos) this (sat/negate this))]))
  (reify-formula [this _ctx _polarity] this)

  DomainDecl
  (post-formula [this _ctx _polarity] (reject-decl-in-bool-pos! this))
  (reify-formula [this _ctx _polarity] (reject-decl-in-bool-pos! this))

  BoolDecl
  (post-formula [this _ctx _polarity] (reject-decl-in-bool-pos! this))
  (reify-formula [this _ctx _polarity] (reject-decl-in-bool-pos! this))

  AuxFDVar
  (post-formula [this _ctx _polarity] (reject-fd-expr-in-bool-pos! this))
  (reify-formula [this _ctx _polarity] (reject-fd-expr-in-bool-pos! this)))

(doseq [cls [FDAdd FDNeg FDSub FDMul FDQuot FDRem FDMod FDPow
             FDScalarProd FDBoolToInt FDIfElse FDMin FDMax FDAbs FDNth FDArgMax FDArgMin
             FDCountExpr FDNValueExpr]]
  (extend cls
    pb/IBooleanFormula
    {:post-formula  (fn [this _ctx _polarity] (reject-fd-expr-in-bool-pos! this))
     :reify-formula (fn [this _ctx _polarity] (reject-fd-expr-in-bool-pos! this))}))

;; ---------------------------------------------------------------------------
;; Linear Expression Flattening & Validation
;; ---------------------------------------------------------------------------

(defn- reifiable-formula? [x]
  (or (boolean? x)
      (sat/formula? x)
      (sat/constraint? x)
      (pb/pb-constraint? x)
      (instance? FDRel x)
      (instance? FDMember x)
      (instance? FDCount x)))

(defn- boolean-formula-like? [x]
  (or (reifiable-formula? x) (instance? FDLex x)))

(defn- scale-linear [lin factor]
  (if (zero? factor)
    {:var-coeffs {} :bool-terms [] :offset 0}
    {:var-coeffs (into {} (for [[v c] (:var-coeffs lin)]
                            [v (*' c factor)]))
     :bool-terms (mapv (fn [[c e]] [(*' c factor) e]) (:bool-terms lin))
     :offset (*' (:offset lin) factor)}))

(defn- add-linears [lin1 lin2]
  {:var-coeffs (reduce (fn [m [v c]]
                         (let [nxt (+' (get m v 0) c)]
                           (if (zero? nxt) (dissoc m v) (assoc m v nxt))))
                       (:var-coeffs lin1)
                       (:var-coeffs lin2))
   :bool-terms (into (:bool-terms lin1) (:bool-terms lin2))
   :offset (+' (:offset lin1) (:offset lin2))})

(def ^:private ^:dynamic *known-bool-vars* #{})

(defn- flatten-linear-expr
  "Flatten an FD arithmetic expression into canonical linear form:
   {:var-coeffs {var-key coeff}, :bool-terms [[coeff bool-expr]], :offset n}."
  [expr domains]
  (cond
    (integer? expr)
    {:var-coeffs {} :bool-terms [] :offset (pb/->num expr)}

    (instance? FDAdd expr)
    (reduce (fn [acc e] (add-linears acc (flatten-linear-expr e domains)))
            {:var-coeffs {} :bool-terms [] :offset 0}
            (:exprs expr))

    (instance? FDNeg expr)
    (scale-linear (flatten-linear-expr (:expr expr) domains) -1)

    (instance? FDSub expr)
    (let [lhs (flatten-linear-expr (:lhs expr) domains)
          rhs-sum (reduce (fn [acc e] (add-linears acc (flatten-linear-expr e domains)))
                          {:var-coeffs {} :bool-terms [] :offset 0}
                          (:rhs-exprs expr))]
      (add-linears lhs (scale-linear rhs-sum -1)))

    (instance? FDMul expr)
    (let [parts (mapv #(flatten-linear-expr % domains) (:exprs expr))
          const? (fn [l] (and (empty? (:var-coeffs l)) (empty? (:bool-terms l))))
          consts (filter const? parts)
          non-consts (remove const? parts)]
      (cond
        (empty? non-consts)
        {:var-coeffs {}
         :bool-terms []
         :offset (reduce (fn [a l] (*' a (:offset l))) 1 consts)}

        (clojure.core/= (clojure.core/count non-consts) 1)
        (let [factor (reduce (fn [a l] (*' a (:offset l))) 1 consts)]
          (scale-linear (first non-consts) factor))

        :else
        (throw (ex-info "Nonlinear multiplication of multiple FD variables is not yet supported in Phase 1"
                        {:expr expr}))))

    (instance? FDScalarProd expr)
    (reduce (fn [acc [c e]]
              (add-linears acc (scale-linear (flatten-linear-expr e domains) (pb/->num c))))
            {:var-coeffs {} :bool-terms [] :offset 0}
            (map vector (:coeffs expr) (:exprs expr)))

    (instance? FDBoolToInt expr)
    (let [inner (:expr expr)]
      (cond
        (true? inner)  {:var-coeffs {} :bool-terms [] :offset 1}
        (false? inner) {:var-coeffs {} :bool-terms [] :offset 0}
        :else {:var-coeffs {} :bool-terms [[1 inner]] :offset 0}))

    (boolean-formula-like? expr)
    (flatten-linear-expr (->FDBoolToInt expr) domains)

    (contains? domains expr)
    (let [d (:dom (get domains expr))]
      (if (and (some? d) (not (dom-empty? d)) (clojure.core/= (dom-min d) (dom-max d)))
        {:var-coeffs {} :bool-terms [] :offset (dom-min d)}
        {:var-coeffs {expr 1} :bool-terms [] :offset 0}))

    (contains? *known-bool-vars* expr)
    {:var-coeffs {} :bool-terms [[1 expr]] :offset 0}

    :else
    (throw (ex-info (str "Undeclared FD variable in arithmetic expression: " (pr-str expr)
                         " (integer variables are declared with fd/in, Boolean variables are declared with fd/bool or wrapped with fd/bool->int)")
                    {:expr expr}))))

(defn- linear-bounds
  "Compute tight [lo hi] long bounds for a flattened linear expression given domains."
  [lin domains]
  (let [[lo hi]
        (reduce
          (fn [[lo hi] [v c]]
            (let [d (:dom (get domains v))
                  vmin (dom-min d)
                  vmax (dom-max d)]
              (if (pos? c)
                [(+' lo (*' c vmin)) (+' hi (*' c vmax))]
                [(+' lo (*' c vmax)) (+' hi (*' c vmin))])))
          [(:offset lin) (:offset lin)]
          (:var-coeffs lin))
        [lo hi]
        (reduce
          (fn [[lo hi] [c _]]
            (if (pos? c)
              [lo (+' hi c)]
              [(+' lo c) hi]))
          [lo hi]
          (:bool-terms lin))]
    [(pb/->num lo) (pb/->num hi)]))

;; ---------------------------------------------------------------------------
;; Stage 1: Collect Domains, Validate Disjointness, Preprocess Unary Bounds
;; ---------------------------------------------------------------------------

(defn- flatten-top-level
  "Flatten top-level conjunctions (AND, De Morgan NOT-OR, NOT-IMP) for domain extraction & preprocessing."
  [items]
  (letfn [(step [x]
            (cond
              (nil? x)
              (throw (ex-info "Invalid nil constraint in FD model" {:item nil}))
              (sat/labeled? x)
              (throw (ex-info "A label must wrap a top-level constraint" {:item x}))
              (sat/and? x) (mapcat step (:literals x))
              (and (sat/not? x) (sat/or? (:literal x)))
              (mapcat #(step (sat/NOT %)) (:literals (:literal x)))
              (and (sat/not? x) (sat/imp? (:literal x)))
              (concat (step (:literal1 (:literal x)))
                      (step (sat/NOT (:literal2 (:literal x)))))
              (and (sat/not? x) (sat/not? (:literal x)))
              (step (:literal (:literal x)))
              :else [x]))]
    (loop [xs (seq items) idx 0 labels (volatile! #{}) flat (transient [])]
      (if-let [xs (seq xs)]
        (let [x (first xs)]
          (when (nil? x)
            (throw (ex-info (str "Invalid nil item in FD model at index " idx)
                            {:index idx :item nil})))
          (if (sat/labeled? x)
            (let [label (:label x)
                  parts (step (sat/unlabel labels x))]
              ;; Reader tracking preserves the original top-level group.
              ;; Explicit labels still cannot name declarations.
              (when (and (some? label) (some #(or (domain-decl? %) (bool-decl? %)) parts))
                (throw (ex-info "Cannot label declarations" {:label label})))
              (recur (next xs) (inc idx) labels (reduce conj! flat parts)))
            (recur (next xs) (inc idx) labels (reduce conj! flat (step x)))))
        (persistent! flat)))))

(defn- flip-rel-op [op]
  (case op
    :=  :!=
    :!= :=
    :<  :>=
    :<= :>
    :>  :<=
    :>= :<))

(defn- contains-partial-expr? [x]
  (cond
    (or (instance? FDQuot x) (instance? FDRem x) (instance? FDMod x)
        (instance? FDPow x) (instance? FDNth x))
    true

    (instance? FDAdd x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDNeg x) (contains-partial-expr? (:expr x))
    (instance? FDSub x) (or (contains-partial-expr? (:lhs x))
                            (boolean (some contains-partial-expr? (:rhs-exprs x))))
    (instance? FDMul x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDScalarProd x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDBoolToInt x) (contains-partial-expr? (:expr x))
    (instance? FDIfElse x) (or (contains-partial-expr? (:then-expr x))
                               (contains-partial-expr? (:else-expr x)))
    (instance? FDMin x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDMax x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDAbs x) (contains-partial-expr? (:expr x))
    (instance? FDArgMax x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDArgMin x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDCountExpr x) (or (boolean (some contains-partial-expr? (:exprs x)))
                                  (contains-partial-expr? (:val x)))
    (instance? FDNValueExpr x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDRel x) (or (contains-partial-expr? (:lhs x))
                            (contains-partial-expr? (:rhs x)))
    (instance? FDMember x) (contains-partial-expr? (:expr x))
    (instance? FDCount x) (or (boolean (some contains-partial-expr? (:exprs x)))
                              (contains-partial-expr? (:val x))
                              (contains-partial-expr? (:cnt x)))
    (instance? FDTable x) (boolean (some contains-partial-expr? (:exprs x)))
    (instance? FDLex x) (or (boolean (some contains-partial-expr? (:xs x)))
                            (boolean (some contains-partial-expr? (:ys x))))
    :else false))

(defn- normalize-top-level-neg
  "Push top-level NOT into total FDRel, FDTable, or FDLex."
  [x]
  (if (sat/not? x)
    (let [inner (:literal x)]
      (cond
        (and (instance? FDRel inner) (not (contains-partial-expr? inner)))
        (->FDRel (flip-rel-op (:op inner)) (:lhs inner) (:rhs inner))
        (and (instance? FDTable inner) (not (contains-partial-expr? inner)))
        (assoc inner :positive? (not (:positive? inner)))
        (and (instance? FDLex inner) (not (contains-partial-expr? inner)))
        (->FDLex (:ys inner) (:xs inner) (not (:strict? inner)))
        :else x))
    x))

(defn- collect-custom-formula-bools!
  "Discover real user Boolean variables inside a custom IBooleanFormula without registering
   the formula object itself as a variable, even when it wraps FD relations."
  [f acc]
  (let [dry-ctx (pb/make-compile-ctx {:fd-collect-only? true})]
    (pb/record-formula-user-bools! f dry-ctx)
    (reduce conj! acc (persistent! @(:user-bools dry-ctx)))))

;; When folding an expression, reuse the variable walk to check arithmetic
;; leaves in discarded operands without lowering any of their operations.
(def ^:private ^:dynamic *validation-domains* nil)
(declare collect-bool-vars-in-expr collect-bool-vars-in-fd-arg)

(defn- collect-bool-vars-seq! [xs acc]
  (if (vector? xs)
    (let [n (clojure.core/count xs)]
      (loop [i 0 a acc]
        (if (clojure.core/< i n)
          (let [el (clojure.core/nth xs i)
                k (if (instance? Not el) (.-literal ^Not el) el)]
            (if-not (instance? clojure.lang.IRecord k)
              (recur (unchecked-inc i)
                     (cond
                       (or (nil? k) (boolean? k)) a
                       (pb/custom-boolean-formula? k) (collect-custom-formula-bools! k a)
                       :else (conj! a k)))
              (recur (unchecked-inc i) (collect-bool-vars-in-expr k a))))
          a)))
    (reduce #(collect-bool-vars-in-expr %2 %1) acc xs)))

(defn- collect-bool-vars-in-expr
  "Walk a formula/constraint/expr and collect all keys used as Boolean variables into transient set `acc`."
  [x acc]
  (if-not (instance? clojure.lang.IRecord x)
    (cond
      (or (nil? x) (boolean? x)) acc
      (pb/custom-boolean-formula? x) (collect-custom-formula-bools! x acc)
      :else (conj! acc x))
    (cond
      (instance? Not x) (collect-bool-vars-in-expr (.-literal ^Not x) acc)
      (instance? Or x)  (collect-bool-vars-seq! (.-literals ^Or x) acc)
      (instance? Constraint x) (collect-bool-vars-seq! (.-literals ^Constraint x) acc)
      (instance? Imp x) (collect-bool-vars-in-expr (.-literal2 ^Imp x)
                                                   (collect-bool-vars-in-expr (.-literal1 ^Imp x) acc))
      (instance? FDRel x) (collect-bool-vars-in-fd-arg (.-rhs ^FDRel x)
                                                       (collect-bool-vars-in-fd-arg (.-lhs ^FDRel x) acc))
      (instance? And x) (collect-bool-vars-seq! (.-literals ^And x) acc)
      (instance? Iff x) (collect-bool-vars-in-expr (.-literal2 ^Iff x)
                                                   (collect-bool-vars-in-expr (.-literal1 ^Iff x) acc))
      (instance? Xor x) (collect-bool-vars-in-expr (.-literal2 ^Xor x)
                                                   (collect-bool-vars-in-expr (.-literal1 ^Xor x) acc))
      (instance? PBConstraint x) (reduce #(collect-bool-vars-in-expr (second %2) %1) acc (.-terms ^PBConstraint x))

      (or (domain-decl? x) (bool-decl? x)
          (instance? DirectLit x) (instance? OrderLit x) (instance? BitLit x)
          (pb/aux-var? x) (instance? AuxFDVar x))
      acc

      ;; Only Boolean positions introduce implicit Boolean variables.
      (instance? FDBoolToInt x) (collect-bool-vars-in-expr (:expr x) acc)
      (instance? FDIfElse x)
      (let [test (:test x)]
        (when (or (nil? test) (and (sat/library-node? test) (not (reifiable-formula? test))))
          (throw (ex-info "fd/if-else requires a Boolean variable, constant or reifiable test"
                          {:test test})))
        (let [acc (collect-bool-vars-in-expr test acc)
              acc (collect-bool-vars-in-fd-arg (:then-expr x) acc)]
          (collect-bool-vars-in-fd-arg (:else-expr x) acc)))
      (instance? FDAdd x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDNeg x) (collect-bool-vars-in-fd-arg (:expr x) acc)
      (instance? FDSub x) (reduce #(collect-bool-vars-in-fd-arg %2 %1)
                                  (collect-bool-vars-in-fd-arg (:lhs x) acc)
                                  (:rhs-exprs x))
      (instance? FDMul x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDQuot x) (-> acc
                               (as-> a (collect-bool-vars-in-fd-arg (:lhs x) a))
                               (as-> a (collect-bool-vars-in-fd-arg (:rhs x) a)))
      (instance? FDRem x) (-> acc
                              (as-> a (collect-bool-vars-in-fd-arg (:lhs x) a))
                              (as-> a (collect-bool-vars-in-fd-arg (:rhs x) a)))
      (instance? FDMod x) (-> acc
                              (as-> a (collect-bool-vars-in-fd-arg (:lhs x) a))
                              (as-> a (collect-bool-vars-in-fd-arg (:rhs x) a)))
      (instance? FDPow x) (-> acc
                              (as-> a (collect-bool-vars-in-fd-arg (:base x) a))
                              (as-> a (collect-bool-vars-in-fd-arg (:exp x) a)))
      (instance? FDScalarProd x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDMin x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDMax x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDAbs x) (collect-bool-vars-in-fd-arg (:expr x) acc)
      (instance? FDNth x) (-> (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:coll x))
                              (as-> a (collect-bool-vars-in-fd-arg (:idx x) a)))
      (instance? FDArgMax x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDArgMin x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDCountExpr x) (-> (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
                                    (as-> a (collect-bool-vars-in-fd-arg (:val x) a)))
      (instance? FDNValueExpr x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))

      (instance? FDMember x) (collect-bool-vars-in-fd-arg (:expr x) acc)
      (instance? FDAllDifferent x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDCount x) (-> (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
                                (as-> a (collect-bool-vars-in-fd-arg (:val x) a))
                                (as-> a (collect-bool-vars-in-fd-arg (:cnt x) a)))
      (instance? FDGCC x) (reduce (fn [a [v c]]
                                    (-> a
                                        (as-> a2 (collect-bool-vars-in-fd-arg v a2))
                                        (as-> a2 (collect-bool-vars-in-fd-arg c a2))))
                                  (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
                                  (:val-counts x))
      (instance? FDElement x) (-> (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:coll x))
                                  (as-> a (collect-bool-vars-in-fd-arg (:idx x) a))
                                  (as-> a (collect-bool-vars-in-fd-arg (:val x) a)))
      (instance? FDTable x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDMinConstr x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDMaxConstr x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDAbsConstr x) (collect-bool-vars-in-fd-arg (:expr x) acc)
      (instance? FDMulConstr x) (-> acc
                                    (as-> a (collect-bool-vars-in-fd-arg (:lhs x) a))
                                    (as-> a (collect-bool-vars-in-fd-arg (:rhs x) a)))
      (instance? FDLex x) (reduce #(collect-bool-vars-in-fd-arg %2 %1)
                                  (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:xs x))
                                  (:ys x))
      (instance? FDDisjunctive x) (reduce #(collect-bool-vars-in-fd-arg %2 %1)
                                          (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:starts x))
                                          (:durations x))
      (instance? FDDiffn x) (reduce #(collect-bool-vars-in-fd-arg %2 %1)
                                    acc
                                    (concat (:xs x) (:ys x) (:dxs x) (:dys x)))
      (instance? FDCumulative x) (-> (reduce #(collect-bool-vars-in-fd-arg %2 %1)
                                             acc
                                             (concat (:starts x) (:durations x) (:resources x)))
                                     (as-> a (collect-bool-vars-in-fd-arg (:capacity x) a)))
      (instance? FDGraphConstraint x)
      (let [a1 (reduce (fn [a {:keys [var]}] (conj! a var)) acc (:nodes x))
            a2 (reduce (fn [a {:keys [var]}] (conj! a var)) a1 (:edges x))
            a3 (reduce (fn [a {:keys [cond]}] (collect-bool-vars-in-expr cond a)) a2 (:sources x))]
        (reduce (fn [a {:keys [cond]}] (collect-bool-vars-in-expr cond a)) a3 (:dests x)))
      (instance? FDCircuit x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:succs x))
      (instance? FDRegular x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
      (instance? FDNValue x) (-> (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))
                                 (as-> a (collect-bool-vars-in-fd-arg (:cnt x) a)))
      (instance? FDAssignment x) (reduce #(collect-bool-vars-in-fd-arg %2 %1)
                                         (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:xs x))
                                         (:ys x))
      (instance? FDValuePrecede x) (reduce #(collect-bool-vars-in-fd-arg %2 %1) acc (:exprs x))

      (sat/library-node? x)
      (throw (ex-info (str "Unsupported or misplaced constraint, expression, or declaration in FD model: "
                           (pr-str x))
                      {:item x}))

      ;; Custom defrecord implementing IBooleanFormula (discover user bools without registering record)
      (pb/custom-boolean-formula? x) (collect-custom-formula-bools! x acc)

      ;; Plain user defrecord used as a symbolic Boolean variable
      :else (conj! acc x))))

(defn- collect-bool-vars-in-fd-arg
  "Inside an FD arithmetic/relation argument, plain keys are FD vars, NOT Boolean vars,
   unless they are wrapped in FDBoolToInt or nested inside a Boolean formula."
  [x acc]
  (if-not (instance? clojure.lang.IRecord x)
    (cond
      (pb/custom-boolean-formula? x) (collect-custom-formula-bools! x acc)
      (and *validation-domains* (not (integer? x)) (not (boolean? x)))
      (do (flatten-linear-expr x *validation-domains*) acc)
      :else acc)
    (cond
      (or (fd-expr? x) (reifiable-formula? x))
      (collect-bool-vars-in-expr x acc)

      (fd-constraint? x)
      (if *validation-domains*
        (throw (ex-info "Cannot use a non-reifiable constraint as an arithmetic operand"
                        {:expr x}))
        (collect-bool-vars-in-expr x acc))

      (and (not (sat/library-node? x)) (pb/custom-boolean-formula? x))
      (collect-custom-formula-bools! x acc)

      *validation-domains* (do (flatten-linear-expr x *validation-domains*) acc)
      :else acc)))

(defn- validate-folded-operand! [x domains]
  (binding [*validation-domains* domains]
    (persistent! (collect-bool-vars-in-fd-arg x (transient #{})))))

(defn- exact-quot
  "Exact truncated integer quotient a / b without 64-bit Long/MIN_VALUE / -1 overflow."
  [a b]
  (if (and (clojure.core/= a Long/MIN_VALUE) (clojure.core/= b -1))
    (-' a)
    (clojure.core/quot a b)))

(defn- floor-div
  "Exact floor(a / b) for positive b."
  [a b]
  (let [q (exact-quot a b)
        r (clojure.core/rem a b)]
    (if (neg? r) (dec' q) q)))

(defn- floor-div-any
  "Exact floor(a / b) for any non-zero integer b."
  [a b]
  (let [q (exact-quot a b)
        r (clojure.core/rem a b)]
    (if (and (not (zero? r)) (not= (neg? a) (neg? b)))
      (dec' q)
      q)))

(defn- ceil-div
  "Exact ceil(a / b) for positive b."
  [a b]
  (let [q (exact-quot a b)
        r (clojure.core/rem a b)]
    (if (pos? r) (inc' q) q)))

(defn- preprocess-unary-rel
  "Attempt to absorb a top-level unary linear relation c*v + off <op> 0 into domains.
   Returns {:status :absorbed :domains d} | {:status :unsat} | {:status :keep :domains d}."
  [rel domains]
  (b/cond
    :let [lin (flatten-linear-expr (->FDSub (:lhs rel) [(:rhs rel)]) domains)
          vc (:var-coeffs lin)
          bt (:bool-terms lin)
          off (:offset lin)
          op (:op rel)]
    ;; Pure constant relation
    (and (empty? vc) (empty? bt))
    (let [holds? (case op
                   :=  (zero? off)
                   :!= (not (zero? off))
                   :<  (neg? off)
                   :<= (clojure.core/<= off 0)
                   :>  (pos? off)
                   :>= (clojure.core/>= off 0))]
      (if holds? {:status :absorbed :domains domains} {:status :unsat}))

    ;; Must be single FD variable with no bool terms
    (not (and (clojure.core/= (clojure.core/count vc) 1) (empty? bt)))
    {:status :keep :domains domains}

    ;; Normalize c * v + off <op> 0  <=>  c * v <op> -off with c > 0
    :let [[v c] (first vc)
          [c rhs op] (if (pos? c)
                       [c (-' off) op]
                       [(-' c) off (case op
                                     := :=, :!= :!=, :< :>, :<= :>=, :> :<, :>= :<=)])
          dom (:dom (get domains v))]
    (case op
      :=
      (b/cond
        (not (zero? (clojure.core/rem rhs c))) {:status :unsat}
        :let [val (clojure.core/quot rhs c)]
        (or (clojure.core/< val Long/MIN_VALUE) (clojure.core/> val Long/MAX_VALUE)) {:status :unsat}
        :let [vl (long val)
              nd (dom-intersect dom (dom-from-range vl vl))]
        (dom-empty? nd) {:status :unsat}
        {:status :absorbed :domains (assoc-in domains [v :dom] nd)})

      :!=
      (b/cond
        (not (zero? (clojure.core/rem rhs c))) {:status :absorbed :domains domains}
        :let [val (clojure.core/quot rhs c)
              [nd removed?] (dom-remove-if-compact dom val)]
        (dom-empty? nd) {:status :unsat}
        removed? {:status :absorbed :domains (assoc-in domains [v :dom] nd)}
        {:status :keep :domains domains})

      (:<= :<)
      (b/cond
        :let [hi (floor-div (if (clojure.core/= op :<) (dec' rhs) rhs) c)
              nd (dom-tighten-le dom hi)]
        (dom-empty? nd) {:status :unsat}
        {:status :absorbed :domains (assoc-in domains [v :dom] nd)})

      (:>= :>)
      (b/cond
        :let [lo (ceil-div (if (clojure.core/= op :>) (inc' rhs) rhs) c)
              nd (dom-tighten-ge dom lo)]
        (dom-empty? nd) {:status :unsat}
        {:status :absorbed :domains (assoc-in domains [v :dom] nd)}))))

(defn- preprocess-element
  "Tighten idx and val domains for a top-level FDElement constraint.
   Returns {:status :unsat} or {:status :ok :domains doms'}."
  [c doms]
  (b/cond
    :let [m (clojure.core/count (:coll c))
          base (long (:base c))]
    (zero? m) {:status :unsat}
    :let [idx (:idx c)
          val (:val c)
          hi-idx (+' base (dec m))
          idx-range (dom-from-range base (long (min hi-idx Long/MAX_VALUE)))
          doms1 (if (contains? doms idx)
                  (assoc-in doms [idx :dom] (dom-intersect (:dom (get doms idx)) idx-range))
                  doms)]
    (and (integer? idx) (not (dom-contains? idx-range idx))) {:status :unsat}
    (and (contains? doms1 idx) (dom-empty? (:dom (get doms1 idx)))) {:status :unsat}
    ;; If coll is all integer constants, tighten both idx and val domains!
    (not (and (every? integer? (:coll c)) (contains? doms1 idx))) {:status :ok :domains doms1}
    :let [idx-dom (:dom (get doms1 idx))]
    (clojure.core/> (dom-size idx-dom) 4096) {:status :ok :domains doms1}
    :let [val-allowed? (fn [^long v]
                         (cond
                           (integer? val) (clojure.core/= v (long val))
                           (contains? doms1 val) (dom-contains? (:dom (get doms1 val)) v)
                           :else true))
          valid-idxs (filterv (fn [^long i]
                                (val-allowed? (long (clojure.core/nth (:coll c) (int (-' i base))))))
                              (dom-values idx-dom))]
    (empty? valid-idxs) {:status :unsat}
    :let [doms2 (assoc-in doms1 [idx :dom] (dom-from-coll valid-idxs))
          doms3 (if (contains? doms2 val)
                  (let [vals-from-coll (map (fn [^long i]
                                              (long (clojure.core/nth (:coll c) (int (-' i base)))))
                                            valid-idxs)]
                    (assoc-in doms2 [val :dom]
                              (dom-intersect (:dom (get doms2 val))
                                             (dom-from-coll vals-from-coll))))
                  doms2)]
    (and (contains? doms3 val) (dom-empty? (:dom (get doms3 val)))) {:status :unsat}
    {:status :ok :domains doms3}))

(defn- bitmap->dom
  "Build an FD domain map directly from a dense boolean bitmap over [0..len) with
   known count `cnt`, min index `mn`, max index `mx`, and offset `base`."
  [^booleans bm base cnt mn mx]
  (let [base (long base)
        cnt (int cnt)
        mn (int mn)
        mx (int mx)]
    (if (clojure.core/== cnt (clojure.core/inc (clojure.core/- mx mn)))
      {:kind :range :lo (clojure.core/+ base mn) :hi (clojure.core/+ base mx)}
      (loop [idx mn ss (sorted-set)]
        (if (clojure.core/<= idx mx)
          (recur (unchecked-inc-int idx)
                 (if (aget bm idx) (conj ss (clojure.core/+ base idx)) ss))
          {:kind :set :vals ss})))))

(defn- preprocess-table-in
  "Validate arity, filter feasible tuples, and project column domains for top-level table-in.
   Returns {:status :unsat} or {:status :ok :domains doms' :constraint c'}."
  [c doms]
  (let [exprs (:exprs c)
        k (int (clojure.core/count exprs))
        raw-tuples (:tuples c)
        tuples (if (vector? raw-tuples) raw-tuples (vec raw-tuples))
        nt (int (clojure.core/count tuples))
        ^booleans col-int? (boolean-array k)
        ^longs col-const (long-array k)
        ^objects col-dom (object-array k)
        ^booleans col-range? (boolean-array k)
        ^longs col-lo (long-array k)
        ^longs col-hi (long-array k)]
    (loop [j (int 0)]
      (when (clojure.core/< j k)
        (let [e (clojure.core/nth exprs j)]
          (if (integer? e)
            (do (aset col-int? j true)
                (aset col-const j (long e)))
            (let [d (:dom (get doms e))]
              (aset col-dom j d)
              (when (and d (clojure.core/= (:kind d) :range))
                (aset col-range? j true)
                (aset col-lo j (long (:lo d)))
                (aset col-hi j (long (:hi d)))))))
        (recur (unchecked-inc-int j))))
    ;; Single-pass arity validation + feasibility filtering (zero-alloc when all tuples survive)
    (let [valid-tuples
          (loop [i (int 0)
                 kept nil]
            (if (clojure.core/< i nt)
              (let [t (clojure.core/nth tuples i)]
                (when (not= (clojure.core/count t) k)
                  (throw (ex-info "table-in tuple arity mismatch"
                                  {:expected k :actual (clojure.core/count t) :tuple t})))
                (let [ok? (loop [j (int 0)]
                            (if (clojure.core/< j k)
                              (let [tv (long (clojure.core/nth t j))
                                    pass? (if (aget col-int? j)
                                            (clojure.core/== (aget col-const j) tv)
                                            (if (aget col-range? j)
                                              (and (clojure.core/<= (aget col-lo j) tv)
                                                   (clojure.core/<= tv (aget col-hi j)))
                                              (dom-contains? (aget col-dom j) tv)))]
                                (if pass?
                                  (recur (unchecked-inc-int j))
                                  false))
                              true))]
                  (if ok?
                    (recur (unchecked-inc-int i) (if kept (conj! kept t) nil))
                    (let [tr (or kept
                                 (loop [p (int 0) acc (transient [])]
                                   (if (clojure.core/< p i)
                                     (recur (unchecked-inc-int p) (conj! acc (clojure.core/nth tuples p)))
                                     acc)))]
                      (recur (unchecked-inc-int i) tr)))))
              (if kept (persistent! kept) tuples)))
          nv (int (clojure.core/count valid-tuples))]
      (if (zero? nv)
        {:status :unsat}
        ;; Project columns; skip domain rebuild when every current domain value is supported
        (let [doms'
              (loop [j (int 0) dm doms]
                (if (clojure.core/< j k)
                  (let [e (clojure.core/nth exprs j)]
                    (if-let [entry (get dm e)]
                      (let [cur-dom (:dom entry)]
                        (cond
                          (dom-empty? cur-dom) nil

                          (and (clojure.core/= (:kind cur-dom) :range)
                               (let [span (inc' (-' (long (:hi cur-dom)) (long (:lo cur-dom))))]
                                 (and (clojure.core/> span 0) (clojure.core/<= span 256))))
                          (let [lo (long (:lo cur-dom))
                                hi (long (:hi cur-dom))
                                span (clojure.core/inc (clojure.core/- hi lo))
                                ^booleans seen (boolean-array (int span))
                                dm' (loop [i 0 cnt 0 mn span mx -1]
                                      (if (clojure.core/< i nv)
                                        (let [tv (long (clojure.core/nth (clojure.core/nth valid-tuples i) j))]
                                          (if (and (clojure.core/<= lo tv) (clojure.core/<= tv hi))
                                            (let [idx (clojure.core/- tv lo)]
                                              (if (aget seen (int idx))
                                                (recur (unchecked-inc i) cnt mn mx)
                                                (do (aset seen (int idx) true)
                                                    (recur (unchecked-inc i)
                                                           (unchecked-inc cnt)
                                                           (if (clojure.core/< idx mn) idx mn)
                                                           (if (clojure.core/> idx mx) idx mx)))))
                                            (recur (unchecked-inc i) cnt mn mx)))
                                        (cond
                                          (zero? cnt) nil
                                          (clojure.core/== cnt span) dm
                                          :else
                                          (assoc dm e (assoc entry :dom (bitmap->dom seen lo cnt mn mx))))))]
                            (when dm'
                              (recur (unchecked-inc-int j) dm')))

                          :else
                          (let [^HashSet hs (HashSet.)]
                            (loop [i (int 0)]
                              (when (clojure.core/< i nv)
                                (let [tv (long (clojure.core/nth (clojure.core/nth valid-tuples i) j))]
                                  (when (dom-contains? cur-dom tv)
                                    (.add hs (Long/valueOf tv))))
                                (recur (unchecked-inc-int i))))
                            (cond
                              (.isEmpty hs) nil
                              (clojure.core/= (.size hs) (dom-size cur-dom)) (recur (unchecked-inc-int j) dm)
                              :else
                              (recur (unchecked-inc-int j)
                                     (assoc dm e (assoc entry :dom (dom-from-coll hs))))))))
                      (recur (unchecked-inc-int j) dm)))
                  dm))]
          (if (nil? doms')
            {:status :unsat}
            {:status :ok
             :domains doms'
             :constraint (if (identical? valid-tuples raw-tuples)
                           c
                           (assoc c :tuples valid-tuples))}))))))

(defn- exact-pow
  "Compute exact integer a^k for k >= 0 using auto-promoting Clojure arithmetic."
  [a k]
  (loop [base (pb/->num a)
         exp (long k)
         acc (num 1)]
    (cond
      (zero? exp) acc
      (odd? exp) (recur (*' base base) (clojure.core/quot exp 2) (*' acc base))
      :else (recur (*' base base) (clojure.core/quot exp 2) acc))))

(defn- check-long-bounds [lo hi context]
  (when (or (clojure.core/< lo Long/MIN_VALUE)
            (clojure.core/> hi Long/MAX_VALUE))
    (throw (ex-info (str "FD intermediate domain bounds exceed 64-bit signed integer range in " context)
                    {:lo lo :hi hi})))
  [(long lo) (long hi)])

(defn- const-linear-val
  "If flattened linear expr is a pure constant, return its integer value; else nil."
  [lin]
  (when (and (empty? (:var-coeffs lin)) (empty? (:bool-terms lin)))
    (:offset lin)))

(def ^:private ^:dynamic *cse-cache* nil)

(defn- cse-get [k]
  (when *cse-cache* (get @*cse-cache* k)))

(defn- cse-put! [k v]
  (when *cse-cache* (vswap! *cse-cache* assoc k v))
  v)

(defn- ensure-fd-var
  "Ensure linear expression `e` is a plain FD var in `dm` (introducing an aux FD var if needed).
   Returns [var-key dm' extra-cs]."
  [e dm fresh-aux-fd]
  (if (contains? dm e)
    [e dm []]
    (let [lin (flatten-linear-expr e dm)
          ck [:lin lin]]
      (if-let [cached (cse-get ck)]
        [cached dm []]
        (let [[lo hi] (linear-bounds lin dm)
              [lo hi] (check-long-bounds lo hi "FD auxiliary expression")
              [av dm2] (fresh-aux-fd (dom-from-range lo hi) dm)]
          [(cse-put! ck av) dm2 [(->FDRel := av e)]])))))

(defn- hoist-mul
  "Hoist binary product (a * b) into an auxiliary FD variable + FDMulConstr.
   Returns [result-expr dm' extra-cs]."
  [a b dm fresh-aux-fd]
  (let [a-lin (flatten-linear-expr a dm)
        b-lin (flatten-linear-expr b dm)
        ac (const-linear-val a-lin)
        bc (const-linear-val b-lin)]
    (cond
      (and ac bc) [(*' ac bc) dm []]
      ac (cond
           (zero? ac) [0 dm []]
           (clojure.core/= ac 1) [b dm []]
           :else [(->FDMul [ac b]) dm []])
      bc (cond
           (zero? bc) [0 dm []]
           (clojure.core/= bc 1) [a dm []]
           :else [(->FDMul [bc a]) dm []])
      :else
      (let [[va dm1 cs1] (ensure-fd-var a dm fresh-aux-fd)
            [vb dm2 cs2] (if (clojure.core/= a b)
                           [va dm1 []]
                           (ensure-fd-var b dm1 fresh-aux-fd))
            ck (if (clojure.core/= va vb) [:sq va] [:mul #{va vb}])]
        (if-let [cached (cse-get ck)]
          [cached dm2 (into cs1 cs2)]
          (let [da (:dom (get dm2 va))
                db (:dom (get dm2 vb))
                prod-dom
                (cond
                  (and (clojure.core/= va vb) (clojure.core/<= (dom-size da) 64))
                  (let [sqs (mapv (fn [x] (*' x x)) (dom-values da))]
                    (check-long-bounds (apply min sqs) (apply max sqs) "fd/*")
                    (dom-from-coll sqs))

                  (and (clojure.core/<= (dom-size da) 16) (clojure.core/<= (dom-size db) 16))
                  (let [ps (for [x (dom-values da) y (dom-values db)] (*' x y))]
                    (check-long-bounds (apply min ps) (apply max ps) "fd/*")
                    (dom-from-coll ps))

                  :else
                  (let [a-lo (dom-min da) a-hi (dom-max da)
                        b-lo (dom-min db) b-hi (dom-max db)
                        corners [(*' a-lo b-lo) (*' a-lo b-hi) (*' a-hi b-lo) (*' a-hi b-hi)]
                        [plo phi] (check-long-bounds (apply min corners) (apply max corners) "fd/*")]
                    (dom-from-range plo phi)))
                [av dm3] (fresh-aux-fd prod-dom dm2)]
            [(cse-put! ck av) dm3 (conj (into cs1 cs2) (->FDMulConstr av va vb))]))))))

(defn- nonzero-divisor-cands [y-lo y-hi]
  (cond
    (clojure.core/> y-lo 0) [y-lo y-hi]
    (clojure.core/< y-hi 0) [y-lo y-hi]
    (and (zero? y-lo) (zero? y-hi)) []
    (zero? y-lo) [1 y-hi]
    (zero? y-hi) [y-lo -1]
    :else [y-lo -1 1 y-hi]))

(def ^:private direct-threshold 64)

(defn- divisor-domain-info
  "Analyze divisor linear expression `y-lin` given `dm`, using exact discrete values when
   `y-lin` is an affine function of one variable with a sparse or small domain.
   Returns {:y-lo :y-hi :y-cands :may-be-zero? :straddles-zero? :discrete-nonzeros}."
  [y-lin dm]
  (let [vc (:var-coeffs y-lin)
        bt (:bool-terms y-lin)
        off (:offset y-lin)
        single-dom (when (and (clojure.core/= (clojure.core/count vc) 1) (empty? bt))
                     (let [[[v c]] (seq vc)
                           d (:dom (get dm v))]
                       (when (or (clojure.core/= (:kind d) :set)
                                 (clojure.core/<= (dom-size d) direct-threshold))
                         [c d])))]
    (if single-dom
      (let [[c d] single-dom
            actual-vals (mapv #(+' (*' c %) off) (dom-values d))
            may-be-zero? (boolean (some zero? actual-vals))
            nonzeros (filterv #(not (zero? %)) actual-vals)
            negs (sort (filter neg? nonzeros))
            poss (sort (filter pos? nonzeros))
            y-cands (vec (distinct (keep identity [(first negs) (last negs)
                                                   (first poss) (last poss)])))
            y-lo (apply min actual-vals)
            y-hi (apply max actual-vals)]
        {:y-lo y-lo
         :y-hi y-hi
         :y-cands y-cands
         :may-be-zero? may-be-zero?
         :straddles-zero? (boolean (and (seq negs) (seq poss)))
         :discrete-nonzeros nonzeros})
      (let [[y-lo y-hi] (linear-bounds y-lin dm)
            y-cands (nonzero-divisor-cands y-lo y-hi)
            may-be-zero? (and (clojure.core/<= y-lo 0) (clojure.core/<= 0 y-hi))]
        {:y-lo y-lo
         :y-hi y-hi
         :y-cands y-cands
         :may-be-zero? may-be-zero?
         :straddles-zero? (and (clojure.core/< y-lo 0) (clojure.core/< 0 y-hi))
         :discrete-nonzeros nil}))))

(defn- division-equation
  "Post q*y + r = x without assuming q and y can independently reach their extrema."
  [x y q r {:keys [y-lo y-hi discrete-nonzeros may-be-zero?]}
   [prod-lo prod-hi] guarded? dm fresh-aux-fd]
  (let [q-dom (:dom (get dm q))
        wide? (some (fn [v] (not (clojure.core/<= Long/MIN_VALUE v Long/MAX_VALUE)))
                    (for [a [(dom-min q-dom) (dom-max q-dom)] b [y-lo y-hi]] (*' a b)))
        equation (fn [prod] (->FDRel := (+ prod r) x))]
    (cond
      (clojure.core/= y-lo y-hi)
      [dm [(equation (->FDMul [y-lo q]))]]

      ;; Keep the usual small-domain fast path. For a wide product, splitting
      ;; on the actual discrete values avoids allocating a product variable.
      (and discrete-nonzeros
           (or wide? (clojure.core/<= (clojure.core/count discrete-nonzeros) 16)))
      [dm (mapv (fn [v] (sat/IMP (->FDRel := y v) (equation (->FDMul [v q]))))
                discrete-nonzeros)]

      :else
      (let [[prod dm' cs]
            (if wide?
              ;; Include zero because truncation gives q=0 when |x| < |y|,
              ;; and because guarded division can leave the multiplier active at y=0.
              (let [[lo hi] (check-long-bounds (min 0 prod-lo) (max 0 prod-hi) "fd/*")
                    [vy dm1 extra] (ensure-fd-var y dm fresh-aux-fd)
                    [p dm2] (fresh-aux-fd (dom-from-range lo hi) dm1)]
                [p dm2 (conj extra (->FDMulConstr p q vy))])
              (hoist-mul q y dm fresh-aux-fd))
            eq (equation prod)]
        [dm' (conj cs (if (and guarded? may-be-zero?)
                        (sat/IMP (->FDRel :!= y 0) eq)
                        eq))]))))

(defn- hoist-quot-rem
  "Hoist truncating (quot x' y') or (rem x' y') into auxiliary FD vars + defining constraints.
   Matches clojure.core/quot and clojure.core/rem across all sign quadrants; forbids y' = 0
   via returned definedness conditions (guarded when inside a Boolean formula).
   Shares the same (q, r) decomposition via CSE when both quot and rem of (x', y') are used.
   Returns [result-expr dm' extra-cs defs]."
  [x' y' want-rem? dm fresh-aux-fd guarded?]
  (let [x-lin (flatten-linear-expr x' dm)
        y-lin (flatten-linear-expr y' dm)
        xc (const-linear-val x-lin)
        yc (const-linear-val y-lin)
        ck [(if want-rem? :rem :quot) x-lin y-lin]]
    (cond
      (and yc (zero? yc))
      [0 dm [] [false]]

      (and want-rem? yc (or (clojure.core/= yc 1) (clojure.core/= yc -1)))
      [0 dm [] []]

      (and (not want-rem?) (clojure.core/= yc 1))
      [x' dm [] []]

      (and (not want-rem?) (clojure.core/= yc -1))
      [(->FDNeg x') dm [] []]

      (and xc yc)
      [(if want-rem? (clojure.core/rem xc yc) (exact-quot xc yc)) dm [] []]

      (some? (cse-get ck))
      (let [[cached defs] (cse-get ck)]
        [cached dm [] defs])

      :else
      (let [[x-lo x-hi] (linear-bounds x-lin dm)
            {:keys [y-lo y-hi y-cands may-be-zero? straddles-zero?] :as divisor}
            (divisor-domain-info y-lin dm)]
        (if (empty? y-cands)
          [0 dm [] [false]]
          (let [defs (if may-be-zero? [(->FDRel :!= y' 0)] [])
                q-vals (for [xv [x-lo x-hi] yv y-cands] (exact-quot xv yv))
                [q-lo q-hi] (check-long-bounds (apply min q-vals) (apply max q-vals)
                                               (if want-rem? "fd/rem" "fd/quot"))
                max-abs-y (apply max (map #(if (neg? %) (-' %) %) y-cands))
                r-max-mag (dec' max-abs-y)
                [r-lo r-hi] (cond
                              (clojure.core/>= x-lo 0) [0 (min x-hi r-max-mag)]
                              (clojure.core/<= x-hi 0) [(max x-lo (-' r-max-mag)) 0]
                              :else [(max x-lo (-' r-max-mag)) (min x-hi r-max-mag)])
                [r-lo r-hi] (check-long-bounds r-lo r-hi "fd/rem")
                [q dm1] (fresh-aux-fd (dom-from-range q-lo q-hi) dm)
                [r dm2] (fresh-aux-fd (dom-from-range r-lo r-hi) dm1)
                _ (do (cse-put! [:quot x-lin y-lin] [q defs])
                      (cse-put! [:rem x-lin y-lin] [r defs]))
                ;; Truncation puts q*y between x and zero.
                [dm3 base-cs] (division-equation x' y' q r divisor [x-lo x-hi]
                                                 guarded? dm2 fresh-aux-fd)
                mixed-sign? (or may-be-zero? straddles-zero?)
                cs (cond-> base-cs
                     ;; Remainder sign matches x when x straddles 0
                     (and (clojure.core/< x-lo 0) (clojure.core/< 0 x-hi) guarded? may-be-zero?)
                     (-> (conj (sat/IMP (sat/AND (->FDRel :!= y' 0) (->FDRel :>= x' 0)) (->FDRel :>= r 0)))
                         (conj (sat/IMP (sat/AND (->FDRel :!= y' 0) (->FDRel :<= x' 0)) (->FDRel :<= r 0))))
                     (and (clojure.core/< x-lo 0) (clojure.core/< 0 x-hi) (not (and guarded? may-be-zero?)))
                     (-> (conj (sat/IMP (->FDRel :>= x' 0) (->FDRel :>= r 0)))
                         (conj (sat/IMP (->FDRel :<= x' 0) (->FDRel :<= r 0))))
                     ;; Magnitude |r| < |y|
                     (clojure.core/> y-lo 0)
                     (cond->
                       (clojure.core/> x-hi 0) (conj (->FDRel :< r y'))
                       (clojure.core/< x-lo 0) (conj (->FDRel :> r (->FDNeg y'))))
                     (clojure.core/< y-hi 0)
                     (cond->
                       (clojure.core/> x-hi 0) (conj (->FDRel :< r (->FDNeg y')))
                       (clojure.core/< x-lo 0) (conj (->FDRel :> r y')))
                     mixed-sign?
                     (-> (conj (sat/IMP (->FDRel :> y' 0)
                                        (sat/AND (->FDRel :< r y')
                                                 (->FDRel :> r (->FDNeg y')))))
                         (conj (sat/IMP (->FDRel :< y' 0)
                                        (sat/AND (->FDRel :< r (->FDNeg y'))
                                                 (->FDRel :> r y'))))))]
            [(if want-rem? r q) dm3 cs defs]))))))

(defn- hoist-mod
  "Hoist floored (mod x' y') into auxiliary FD vars + defining constraints.
   Matches clojure.core/mod across all sign quadrants; forbids y' = 0
   via returned definedness conditions (guarded when inside a Boolean formula).
   Returns [result-expr dm' extra-cs defs]."
  [x' y' dm fresh-aux-fd guarded?]
  (let [x-lin (flatten-linear-expr x' dm)
        y-lin (flatten-linear-expr y' dm)
        xc (const-linear-val x-lin)
        yc (const-linear-val y-lin)
        ck [:mod x-lin y-lin]]
    (cond
      (and yc (zero? yc))
      [0 dm [] [false]]

      (and yc (or (clojure.core/= yc 1) (clojure.core/= yc -1)))
      [0 dm [] []]

      (and xc yc)
      [(clojure.core/mod xc yc) dm [] []]

      (some? (cse-get ck))
      (let [[cached defs] (cse-get ck)]
        [cached dm [] defs])

      :else
      (let [[x-lo x-hi] (linear-bounds x-lin dm)
            {:keys [y-lo y-hi y-cands may-be-zero? straddles-zero?] :as divisor}
            (divisor-domain-info y-lin dm)]
        (if (empty? y-cands)
          [0 dm [] [false]]
          (let [defs (if may-be-zero? [(->FDRel :!= y' 0)] [])
                q-vals (for [xv [x-lo x-hi] yv y-cands] (floor-div-any xv yv))
                [q-lo q-hi] (check-long-bounds (apply min q-vals) (apply max q-vals) "fd/mod")
                [m-lo m-hi] (cond
                              (clojure.core/> y-lo 0) [0 (dec' y-hi)]
                              (clojure.core/< y-hi 0) [(inc' y-lo) 0]
                              :else [(min 0 (inc' y-lo)) (max 0 (dec' y-hi))])
                [m-lo m-hi] (check-long-bounds m-lo m-hi "fd/mod")
                [q dm1] (fresh-aux-fd (dom-from-range q-lo q-hi) dm)
                [m dm2] (fresh-aux-fd (dom-from-range m-lo m-hi) dm1)
                _ (cse-put! ck [m defs])
                ;; Floor division can round away from zero, so bound q*y by x-m.
                [dm3 base-cs] (division-equation x' y' q m divisor
                                                 [(-' x-lo m-hi) (-' x-hi m-lo)]
                                                 guarded? dm2 fresh-aux-fd)
                mixed-sign? (or may-be-zero? straddles-zero?)
                cs (cond-> base-cs
                     (clojure.core/> y-lo 0)
                     (conj (->FDRel :< m y'))
                     (clojure.core/< y-hi 0)
                     (conj (->FDRel :> m y'))
                     mixed-sign?
                     (-> (conj (sat/IMP (->FDRel :> y' 0)
                                        (sat/AND (->FDRel :>= m 0) (->FDRel :< m y'))))
                         (conj (sat/IMP (->FDRel :< y' 0)
                                        (sat/AND (->FDRel :<= m 0) (->FDRel :> m y'))))))]
            [m dm3 cs defs]))))))

(defn- hoist-pow-const
  "Hoist b' ^ k for constant integer k into aux FD vars + constraints.
   Returns [result-expr dm' extra-cs defs]."
  [b' k dm fresh-aux-fd]
  (let [k (long k)
        b-lin (flatten-linear-expr b' dm)
        bc (const-linear-val b-lin)]
    (cond
      (neg? k) [0 dm [] [false]]
      (zero? k) [1 dm [] []]
      (clojure.core/= k 1) [b' dm [] []]
      bc [(exact-pow bc k) dm [] []]
      (clojure.core/= k 2) (let [[res dm1 cs1] (hoist-mul b' b' dm fresh-aux-fd)]
                             [res dm1 cs1 []])
      :else
      (let [[vb dm1 cs1] (ensure-fd-var b' dm fresh-aux-fd)
            db (:dom (get dm1 vb))]
        (if (clojure.core/<= (dom-size db) 64)
          ;; Small domain: exact sparse GAC table [[v v^k] ...]
          (let [pairs (mapv (fn [v] [v (exact-pow v k)]) (dom-values db))
                pvals (mapv second pairs)
                _ (check-long-bounds (apply min pvals) (apply max pvals) "fd/pow")
                [av dm2] (fresh-aux-fd (dom-from-coll pvals) dm1)]
            [av dm2 (conj cs1 (->FDTable [vb av] pairs true)) []])
          ;; Larger domain: binary exponentiation via hoist-mul
          (let [half (clojure.core/quot k 2)
                [h dm2 cs2 _] (hoist-pow-const vb half dm1 fresh-aux-fd)
                [sq dm3 cs3] (hoist-mul h h dm2 fresh-aux-fd)]
            (if (even? k)
              [sq dm3 (into (into cs1 cs2) cs3) []]
              (let [[res dm4 cs4] (hoist-mul sq vb dm3 fresh-aux-fd)]
                [res dm4 (into (into (into cs1 cs2) cs3) cs4) []]))))))))

(defn- hoist-pow
  "Hoist (pow b' e') into aux FD vars + constraints; enforces e' >= 0 via definedness conditions.
   Returns [result-expr dm' extra-cs defs]."
  [b' e' dm fresh-aux-fd guarded?]
  (let [e-lin (flatten-linear-expr e' dm)
        ec (const-linear-val e-lin)]
    (if ec
      (hoist-pow-const b' ec dm fresh-aux-fd)
      (let [[ve dm1 cs1] (ensure-fd-var e' dm fresh-aux-fd)
            de (:dom (get dm1 ve))
            may-be-neg? (neg? (dom-min de))
            exp-vals (filterv #(clojure.core/>= (long %) 0) (dom-values de))]
        (if (empty? exp-vals)
          [0 dm1 cs1 [false]]
          (let [defs (if may-be-neg? [(->FDRel :>= ve 0)] [])
                allow-table? (not (and guarded? may-be-neg?))
                b-lin (flatten-linear-expr b' dm1)
                bc (const-linear-val b-lin)]
            (cond
              ;; Constant base, variable exponent
              (and allow-table? bc (clojure.core/<= (clojure.core/count exp-vals) 64))
              (let [pairs (mapv (fn [k] [k (exact-pow bc k)]) exp-vals)
                    pvals (mapv second pairs)
                    _ (check-long-bounds (apply min pvals) (apply max pvals) "fd/pow")
                    [av dm2] (fresh-aux-fd (dom-from-coll pvals) dm1)]
                [av dm2 (conj cs1 (->FDTable [ve av] pairs true)) defs])

              :else
              (let [[vb dm2 cs2] (ensure-fd-var b' dm1 fresh-aux-fd)
                    db (:dom (get dm2 vb))
                    b-sz (dom-size db)
                    e-sz (clojure.core/count exp-vals)]
                (if (and allow-table?
                         (clojure.core/<= b-sz 64)
                         (clojure.core/<= e-sz 64)
                         (clojure.core/<= (clojure.core/* b-sz e-sz) 256))
                  ;; Small 2D table: exact sparse GAC across (base, exp, result)
                  (let [tuples (vec (for [bv (dom-values db)
                                          kv exp-vals]
                                      [bv kv (exact-pow bv kv)]))
                        pvals (mapv #(clojure.core/nth % 2) tuples)
                        _ (check-long-bounds (apply min pvals) (apply max pvals) "fd/pow")
                        [av dm3] (fresh-aux-fd (dom-from-coll pvals) dm2)]
                    [av dm3 (conj (into cs1 cs2) (->FDTable [vb ve av] tuples true)) defs])
                  ;; General case: dispatch per valid exponent k (naturally guarded on ve = k!)
                  (let [b-lo (dom-min db) b-hi (dom-max db)
                        [all-lo all-hi]
                        (reduce (fn [[alo ahi] k]
                                  (let [[lk hk] (cond
                                                  (zero? k) [1 1]
                                                  (clojure.core/= k 1) [b-lo b-hi]
                                                  (even? k)
                                                  (let [p1 (exact-pow b-lo k)
                                                        p2 (exact-pow b-hi k)]
                                                    [(if (and (clojure.core/<= b-lo 0) (clojure.core/<= 0 b-hi))
                                                       0
                                                       (min p1 p2))
                                                     (max p1 p2)])
                                                  :else
                                                  [(exact-pow b-lo k) (exact-pow b-hi k)])]
                                    [(min alo lk) (max ahi hk)]))
                                [Long/MAX_VALUE Long/MIN_VALUE]
                                exp-vals)
                        [t-lo t-hi] (check-long-bounds all-lo all-hi "fd/pow")
                        [av dm3] (fresh-aux-fd (dom-from-range t-lo t-hi) dm2)
                        [dm4 cs-cases]
                        (reduce (fn [[acc-dm acc-cs] k]
                                  (let [[pk dm' pcs _] (hoist-pow-const vb k acc-dm fresh-aux-fd)]
                                    [dm' (conj (into acc-cs pcs)
                                               (sat/IMP (->FDRel := ve k)
                                                        (->FDRel := av pk)))]))
                                [dm3 (into cs1 cs2)]
                                exp-vals)]
                    [av dm4 cs-cases defs]))))))))))

(defn- swap-rel-op [op]
  (case op
    := :=, :!= :!=, :< :>, :<= :>=, :> :<, :>= :<=))

(defn- rewrite-abs-const-rel
  "Algebraically rewrite `|e| <op> k` (for linear `e` and constant integer `k`) into
   equivalent linear relations without introducing an `FDAbsConstr` auxiliary variable.
   Returns `[rewritten-form extra-top-level-rels]`."
  [e op k guarded?]
  (let [k (pb/->num k)
        emit-and (fn [r1 r2]
                   (if guarded?
                     [(sat/AND r1 r2) []]
                     [r1 [r2]]))]
    (cond
      (neg? k)
      [(contains? #{:!= :> :>=} op) []]

      (zero? k)
      [(case op
         (:= :<=) (->FDRel := e 0)
         (:!= :>) (->FDRel :!= e 0)
         :<       false
         :>=      true)
       []]

      :else
      (case op
        :=  [(sat/OR (->FDRel := e k) (->FDRel := e (-' k))) []]
        :!= (emit-and (->FDRel :!= e k) (->FDRel :!= e (-' k)))
        :<  (emit-and (->FDRel :> e (-' k)) (->FDRel :< e k))
        :<= (emit-and (->FDRel :>= e (-' k)) (->FDRel :<= e k))
        :>  [(sat/OR (->FDRel :< e (-' k)) (->FDRel :> e k)) []]
        :>= [(sat/OR (->FDRel :<= e (-' k)) (->FDRel :>= e k)) []]))))

(defn- hoist-if-else
  "Lower both arms in guarded mode. Only the selected arm contributes definedness
   conditions to the enclosing relation or objective."
  [{:keys [test then-expr else-expr] :as node} dm fresh-aux-fd fresh-aux-bool
   desugar-form desugar-arith]
  (let [ck [:if-else node]]
    (if-let [[result defs] (cse-get ck)]
      [result dm [] defs]
      (let [test-key [:if-test test]
            cached-test (cse-get test-key)
            [selector dm1 test-cs]
            (cond
              (contains? *known-bool-vars* test) [test dm []]
              cached-test [cached-test dm []]
              :else
              (let [[form dm' cs _] (desugar-form test dm true)
                    lit (fresh-aux-bool)]
                [(cse-put! test-key lit) dm' (conj cs (sat/IFF lit form))]))
            [a dm2 a-cs a-defs] (desugar-arith then-expr dm1 true)
            [b dm3 b-cs b-defs] (desugar-arith else-expr dm2 true)
            [a-lo a-hi] (linear-bounds (flatten-linear-expr a dm3) dm3)
            [b-lo b-hi] (linear-bounds (flatten-linear-expr b dm3) dm3)
            [lo hi] (check-long-bounds (min a-lo b-lo) (max a-hi b-hi) "fd/if-else")
            domain (if (and (clojure.core/= a-lo a-hi) (clojure.core/= b-lo b-hi))
                     (dom-from-coll [lo hi])
                     (dom-from-range lo hi))
            [result dm4] (fresh-aux-fd domain dm3)
            other (sat/NOT selector)
            cs (conj (into (into test-cs a-cs) b-cs)
                     (sat/IMP selector (->FDRel := result a))
                     (sat/IMP other (->FDRel := result b)))
            defs (into (mapv #(sat/IMP selector %) a-defs)
                       (map #(sat/IMP other %) b-defs))]
        (cse-put! ck [result defs])
        [result dm4 cs defs]))))

(defn- build-nvalue-sum
  "Build an FD linear sum of 0/1 indicator Booleans representing the number of distinct
   values taken by `raw-exprs` (where each element is already desugared to a linear expr).
   Uses value-based indicators for small union domains (<= 256) and O(k^2) first-occurrence
   indicators for huge/binary domains.
   Returns [sum-expr dm' extra-constraints]."
  [raw-exprs dm fresh-aux-fd fresh-aux-bool]
  (let [k (clojure.core/count raw-exprs)]
    (cond
      (zero? k) [0 dm []]
      (clojure.core/= k 1)
      (do (validate-folded-operand! (first raw-exprs) dm)
          [1 dm []])
      :else
      (let [[exprs dm1 cs1]
            (reduce (fn [[es d acc] e]
                      (if (or (integer? e) (contains? d e))
                        [(conj es e) d acc]
                        (let [lin (flatten-linear-expr e d)
                              cval (const-linear-val lin)]
                          (if (some? cval)
                            [(conj es cval) d acc]
                            (let [[av d' ecs] (ensure-fd-var e d fresh-aux-fd)]
                              [(conj es av) d' (into acc ecs)])))))
                    [[] dm []]
                    raw-exprs)
            all-small? (every? (fn [e]
                                 (or (integer? e)
                                     (clojure.core/<= (dom-size (:dom (get dm1 e))) 128)))
                               exprs)
            union-vals (when all-small?
                         (reduce (fn [s e]
                                   (if (integer? e)
                                     (conj s (long e))
                                     (into s (dom-values (:dom (get dm1 e))))))
                                 #{}
                                 exprs))
            use-value-enc? (and union-vals
                                (clojure.core/<= (clojure.core/count union-vals) 256)
                                (clojure.core/<= (clojure.core/count union-vals)
                                                 (max 32 (clojure.core/* k (dec k)))))]
        (if use-value-enc?
          (let [[used-vars cs2]
                (reduce (fn [[uvs acc] v]
                          (let [v (long v)
                                supporters (filterv (fn [e]
                                                      (if (integer? e)
                                                        (clojure.core/= (long e) v)
                                                        (dom-contains? (:dom (get dm1 e)) v)))
                                                    exprs)]
                            (cond
                              (empty? supporters) [uvs acc]
                              (some integer? supporters) [(conj uvs true) acc]
                              :else
                              (let [u (fresh-aux-bool)]
                                [(conj uvs u)
                                 (conj acc (sat/IFF u (apply sat/OR (map #(->FDRel := % v) supporters))))]))))
                        [[] cs1]
                        (sort union-vals))]
            [(cond
               (empty? used-vars) 0
               (every? true? used-vars) (clojure.core/count used-vars)
               :else (->FDAdd (mapv ->FDBoolToInt used-vars)))
             dm1
             cs2])
          ;; Large-domain O(k^2) first-occurrence encoding
          (let [[first-vars cs2]
                (reduce (fn [[fvs acc] i]
                          (if (zero? i)
                            [(conj fvs true) acc]
                            (let [ei (clojure.core/nth exprs i)
                                  f (fresh-aux-bool)]
                              [(conj fvs f)
                               (conj acc (sat/IFF f (apply sat/AND (for [j (range i)]
                                                                     (->FDRel :!= ei (clojure.core/nth exprs j))))))])))
                        [[] cs1]
                        (range k))]
            [(->FDAdd (mapv ->FDBoolToInt first-vars)) dm1 cs2]))))))

(defn- desugar-expr-node
  "Recursively hoist FDMin, FDMax, FDAbs, nonlinear FDMul, FDQuot, FDRem, FDMod, FDPow,
   FDIfElse, FDNth, and FDArgMax/FDArgMin expressions into auxiliary FD variables with tight domains
   and auxiliary defining constraints.
   Under `guarded?` (inside Boolean connectives/reification), partial-operation definedness
   conditions (nonzero divisor, non-negative exponent, in-bounds index) are attached to the
   enclosing atomic FD relation (relational semantics) rather than hoisted globally.
   Under `arith?` (arithmetic expression positions such as relation operands, arithmetic
   operators, and optimization objectives), any Boolean formula is implicitly wrapped in
   `FDBoolToInt` before desugaring so implicit and explicit 0/1 conversions obey the exact
   same guarded definedness semantics.
   Returns [rewritten-node updated-domains extra-constraints defs]."
  ([node doms fresh-aux-fd fresh-aux-bool]
   (desugar-expr-node node doms fresh-aux-fd fresh-aux-bool false))
  ([root-node root-doms fresh-aux-fd fresh-aux-bool root-arith?]
   (letfn [(desugar-arith [x dm g?] (go x dm g? true))
           (desugar-form  [x dm g?] (go x dm g? false))
           (attach-defs [rel-node dm cs defs guarded?]
             (cond
               (empty? defs) [rel-node dm cs []]
               guarded? [(apply sat/AND (conj defs rel-node)) dm cs []]
               :else [rel-node dm (into cs defs) []]))
           (desugar-arith-seq [xs dm g?]
             (reduce (fn [[acc-xs acc-dm acc-cs acc-defs] x]
                       (let [[x' dm' cs' ds'] (go x acc-dm g? true)]
                         [(conj acc-xs x') dm'
                          (if (empty? cs') acc-cs (into acc-cs cs'))
                          (if (empty? ds') acc-defs (into acc-defs ds'))]))
                     [[] dm [] []]
                     xs))
           (desugar-form-seq [xs dm g?]
             (reduce (fn [[acc-xs acc-dm acc-cs acc-defs] x]
                       (let [[x' dm' cs' ds'] (go x acc-dm g? false)]
                         [(conj acc-xs x') dm'
                          (if (empty? cs') acc-cs (into acc-cs cs'))
                          (if (empty? ds') acc-defs (into acc-defs ds'))]))
                     [[] dm [] []]
                     xs))
           (go [node doms guarded? arith?]
             (cond
               ;; Ultra-fast leaf path: integers, FD vars in doms, bools, nil, internal lits
               (or (integer? node)
                   (contains? doms node)
                   (boolean? node)
                   (nil? node)
                   (domain-decl? node)
                   (instance? DirectLit node)
                   (instance? OrderLit node)
                   (instance? BitLit node)
                   (pb/aux-var? node)
                   (instance? AuxFDVar node))
               [node doms [] []]

               (and arith? (boolean-formula-like? node))
               (go (->FDBoolToInt node) doms guarded? false)

               ;; Ultra-fast path for simple leaf FDRel: (var <op> int), (int <op> var), (var <op> var)
               (instance? FDRel node)
               (let [lhs (:lhs node)
                     rhs (:rhs node)
                     op  (:op node)]
                 (cond
                   (and (or (integer? lhs) (contains? doms lhs))
                        (or (integer? rhs) (contains? doms rhs)))
                   [node doms [] []]

                   (and (instance? FDAbs lhs) (not (instance? FDAbs rhs)))
                   (let [[r' dm1 cs1 ds1] (go rhs doms guarded? true)
                         k (const-linear-val (flatten-linear-expr r' dm1))]
                     (if (some? k)
                       (let [[e' dm2 cs2 ds2] (go (:expr lhs) dm1 guarded? true)
                             [form extra] (rewrite-abs-const-rel e' op k guarded?)]
                         (attach-defs form dm2 (into (into cs1 cs2) extra) (into ds1 ds2) guarded?))
                       (let [[l' dm2 cs2 ds2] (go lhs dm1 guarded? true)]
                         (attach-defs (->FDRel op l' r') dm2 (into cs1 cs2) (into ds1 ds2) guarded?))))

                   (and (instance? FDAbs rhs) (not (instance? FDAbs lhs)))
                   (let [[l' dm1 cs1 ds1] (go lhs doms guarded? true)
                         k (const-linear-val (flatten-linear-expr l' dm1))]
                     (if (some? k)
                       (let [[e' dm2 cs2 ds2] (go (:expr rhs) dm1 guarded? true)
                             [form extra] (rewrite-abs-const-rel e' (swap-rel-op op) k guarded?)]
                         (attach-defs form dm2 (into (into cs1 cs2) extra) (into ds1 ds2) guarded?))
                       (let [[r' dm2 cs2 ds2] (go rhs dm1 guarded? true)]
                         (attach-defs (->FDRel op l' r') dm2 (into cs1 cs2) (into ds1 ds2) guarded?))))

                   :else
                   (let [[l' dm1 cs1 ds1] (go lhs doms guarded? true)
                         [r' dm2 cs2 ds2] (go rhs dm1 guarded? true)]
                     (if (and (identical? l' lhs) (identical? r' rhs)
                              (empty? cs1) (empty? cs2) (empty? ds1) (empty? ds2))
                       [node dm2 [] []]
                       (attach-defs (->FDRel op l' r') dm2 (into cs1 cs2) (into ds1 ds2) guarded?)))))

               ;; Fast path for common Boolean connectives (avoids scanning 15 nonlinear record types first!)
               (sat/not? node)
               (if (not guarded?)
                 (let [[inner neg?] (loop [x (:literal node) odd? true]
                                      (if (sat/not? x)
                                        (recur (:literal x) (not odd?))
                                        [x odd?]))]
                   (cond
                     (instance? FDTable inner)
                     (if (not neg?)
                       (go inner doms false false)
                       (let [exprs (:exprs inner)
                             k (clojure.core/count exprs)
                             pos? (:positive? inner)
                             err-msg (if pos? "table-in tuple arity mismatch" "table-notin tuple arity mismatch")
                             tuples (distinct (:tuples inner))
                             _ (doseq [t tuples]
                                 (when (not= (clojure.core/count t) k)
                                   (throw (ex-info err-msg {:expected k :actual (clojure.core/count t) :tuple t}))))
                             [es' dm1 cs1 ds1] (desugar-arith-seq exprs doms true)]
                         (if (empty? ds1)
                           [(assoc inner :exprs es' :positive? (not pos?)) dm1 cs1 []]
                           (let [g (fresh-aux-bool)
                                 def-iff (sat/IFF g (apply sat/AND ds1))]
                             (if pos?
                               ;; Direct negation of table-in with partial operands: g => table-notin(es', tuples)
                               (if (empty? tuples)
                                 [true dm1 cs1 []]
                                 (let [ng (sat/NOT g)
                                       clauses (mapv (fn [t]
                                                       (apply sat/OR ng
                                                              (map-indexed (fn [j tv]
                                                                             (->FDRel :!= (clojure.core/nth es' j) tv))
                                                                           t)))
                                                     tuples)]
                                   [(apply sat/AND clauses) dm1 (conj cs1 def-iff) []]))
                               ;; Direct negation of table-notin with partial operands: g => table-in(es', tuples)
                               (cond
                                 (empty? tuples)
                                 [(sat/NOT g) dm1 (conj cs1 def-iff) []]

                                 (clojure.core/= (clojure.core/count tuples) 1)
                                 (let [t (first tuples)
                                       eqs (mapv (fn [j]
                                                   (sat/IMP g (->FDRel := (clojure.core/nth es' j)
                                                                       (clojure.core/nth t j))))
                                                 (range k))]
                                   [(apply sat/AND eqs) dm1 (conj cs1 def-iff) []])

                                 :else
                                 (let [s-vars (mapv (fn [_] (fresh-aux-bool)) tuples)
                                       at-least-one (apply sat/OR (sat/NOT g) s-vars)
                                       tup-cs (reduce
                                                (fn [acc [s t]]
                                                  (let [acc (conj acc (sat/IMP s g))]
                                                    (loop [j 0 a acc]
                                                      (if (clojure.core/< j k)
                                                        (recur (unchecked-inc j)
                                                               (conj a (sat/IMP s (->FDRel := (clojure.core/nth es' j)
                                                                                           (clojure.core/nth t j)))))
                                                        a))))
                                                [at-least-one]
                                                (map vector s-vars tuples))]
                                   [(apply sat/AND tup-cs) dm1 (conj cs1 def-iff) []])))))))

                     (instance? FDLex inner)
                     (if (not neg?)
                       (go inner doms false false)
                       (let [[xs' dm1 cs1 ds1] (desugar-arith-seq (:xs inner) doms true)
                             [ys' dm2 cs2 ds2] (desugar-arith-seq (:ys inner) dm1 true)
                             cs (into cs1 cs2)
                             ds (into ds1 ds2)
                             xs-neg ys'
                             ys-neg xs'
                             strict-neg? (not (:strict? inner))]
                         (if (empty? ds)
                           [(->FDLex xs-neg ys-neg strict-neg?) dm2 cs []]
                           (let [g (fresh-aux-bool)
                                 def-iff (sat/IFF g (apply sat/AND ds))
                                 n (clojure.core/count xs-neg)]
                             (cond
                               (zero? n)
                               [(if strict-neg? (sat/NOT g) true) dm2 (conj cs def-iff) []]

                               (clojure.core/= n 1)
                               [(sat/IMP g (->FDRel (if strict-neg? :< :<=) (first xs-neg) (first ys-neg)))
                                dm2 (conj cs def-iff) []]

                               :else
                               (let [bs (into [g] (repeatedly (dec n) fresh-aux-bool))
                                     chain-cs
                                     (loop [i 0 acc (transient [])]
                                       (let [bi (clojure.core/nth bs i)
                                             xi (clojure.core/nth xs-neg i)
                                             yi (clojure.core/nth ys-neg i)]
                                         (if (clojure.core/= i (dec n))
                                           (persistent!
                                             (conj! acc (sat/IMP bi (->FDRel (if strict-neg? :< :<=) xi yi))))
                                           (let [b-next (clojure.core/nth bs (inc i))]
                                             (recur (unchecked-inc i)
                                                    (-> acc
                                                        (conj! (sat/IMP bi (->FDRel :<= xi yi)))
                                                        (conj! (sat/OR (sat/NOT bi) (->FDRel :< xi yi) b-next))))))))]
                                 [(apply sat/AND chain-cs) dm2 (conj cs def-iff) []]))))))

                     :else
                     (let [lit (:literal node)
                           [e' dm1 cs1 ds1] (go lit doms true false)]
                       [(if (identical? e' lit) node (sat/NOT e')) dm1 cs1 ds1])))
                 (let [lit (:literal node)
                       [e' dm1 cs1 ds1] (go lit doms true false)]
                   [(if (identical? e' lit) node (sat/NOT e')) dm1 cs1 ds1]))

               (sat/or? node)
               (let [[ls' dm1 cs1 ds1] (desugar-form-seq (:literals node) doms true)]
                 [(sat/->Or ls') dm1 cs1 ds1])

               (sat/and? node)
               (let [[ls' dm1 cs1 ds1] (desugar-form-seq (:literals node) doms guarded?)]
                 [(sat/->And ls') dm1 cs1 ds1])

               (sat/imp? node)
               (let [l1 (:literal1 node)
                     l2 (:literal2 node)
                     [a' dm1 cs1 ds1] (go l1 doms true false)
                     [b' dm2 cs2 ds2] (go l2 dm1 true false)]
                 [(if (and (identical? a' l1) (identical? b' l2)) node (sat/IMP a' b'))
                  dm2
                  (if (empty? cs2) cs1 (into cs1 cs2))
                  (if (empty? ds2) ds1 (into ds1 ds2))])

               (sat/iff? node)
               (let [l1 (:literal1 node)
                     l2 (:literal2 node)
                     [a' dm1 cs1 ds1] (go l1 doms true false)
                     [b' dm2 cs2 ds2] (go l2 dm1 true false)]
                 [(if (and (identical? a' l1) (identical? b' l2)) node (sat/IFF a' b'))
                  dm2
                  (if (empty? cs2) cs1 (into cs1 cs2))
                  (if (empty? ds2) ds1 (into ds1 ds2))])

               (sat/xor? node)
               (let [l1 (:literal1 node)
                     l2 (:literal2 node)
                     [a' dm1 cs1 ds1] (go l1 doms true false)
                     [b' dm2 cs2 ds2] (go l2 dm1 true false)]
                 [(if (and (identical? a' l1) (identical? b' l2)) node (sat/XOR a' b'))
                  dm2
                  (if (empty? cs2) cs1 (into cs1 cs2))
                  (if (empty? ds2) ds1 (into ds1 ds2))])

               ;; Non-linear expression nodes to hoist (with Stage 1 CSE memoization)
               (instance? FDIfElse node)
               (let [{:keys [test then-expr else-expr]} node]
                 (when-not arith? (reject-fd-expr-in-bool-pos! node))
                 (if (boolean? test)
                   (let [[chosen unused] (if test [then-expr else-expr] [else-expr then-expr])]
                     (validate-folded-operand! unused doms)
                     (desugar-arith chosen doms guarded?))
                   (hoist-if-else node doms fresh-aux-fd fresh-aux-bool
                                  desugar-form desugar-arith)))

               (instance? FDMin node)
               (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)]
                 (if (clojure.core/= (clojure.core/count es') 1)
             [(first es') dm1 cs1 ds1]
             (let [ck [:min (set (map #(flatten-linear-expr % dm1) es'))]]
               (if-let [cached (cse-get ck)]
                 [cached dm1 cs1 ds1]
                 (let [bounds (mapv #(linear-bounds (flatten-linear-expr % dm1) dm1) es')
                       [lo hi] (check-long-bounds (apply min (map first bounds))
                                                  (apply min (map second bounds))
                                                  "fd/min-of")
                       [av dm2] (fresh-aux-fd (dom-from-range lo hi) dm1)]
                   [(cse-put! ck av) dm2 (conj cs1 (->FDMinConstr av es')) ds1])))))

         (instance? FDMax node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)]
           (if (clojure.core/= (clojure.core/count es') 1)
             [(first es') dm1 cs1 ds1]
             (let [ck [:max (set (map #(flatten-linear-expr % dm1) es'))]]
               (if-let [cached (cse-get ck)]
                 [cached dm1 cs1 ds1]
                 (let [bounds (mapv #(linear-bounds (flatten-linear-expr % dm1) dm1) es')
                       [lo hi] (check-long-bounds (apply max (map first bounds))
                                                  (apply max (map second bounds))
                                                  "fd/max-of")
                       [av dm2] (fresh-aux-fd (dom-from-range lo hi) dm1)]
                   [(cse-put! ck av) dm2 (conj cs1 (->FDMaxConstr av es')) ds1])))))

         (instance? FDAbs node)
         (let [[e' dm1 cs1 ds1] (desugar-arith (:expr node) doms guarded?)
               lin (flatten-linear-expr e' dm1)
               [lo hi] (linear-bounds lin dm1)]
           (cond
             (clojure.core/>= lo 0) [e' dm1 cs1 ds1]
             (clojure.core/<= hi 0) [(->FDNeg e') dm1 cs1 ds1]
             :else
             (let [ck [:abs lin]]
               (if-let [cached (cse-get ck)]
                 [cached dm1 cs1 ds1]
                 (let [[_ hi-abs] (check-long-bounds 0 (max (-' lo) hi) "fd/abs")
                       abs-hint (when (and (contains? dm1 e')
                                           (clojure.core/= (:encoding-hint (get dm1 e')) :binary))
                                  :binary)
                       [av dm2] (fresh-aux-fd (dom-from-range 0 hi-abs) dm1 abs-hint)]
                   [(cse-put! ck av) dm2 (conj cs1 (->FDAbsConstr av e')) ds1])))))

         (instance? FDMul node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)
               [c-prod non-consts]
               (reduce (fn [[cp ncs] e]
                         (if-let [cv (const-linear-val (flatten-linear-expr e dm1))]
                           [(*' cp cv) ncs]
                           [cp (conj ncs e)]))
                       [1 []]
                       es')]
           (cond
             (zero? c-prod) [0 dm1 cs1 ds1]
             (empty? non-consts) [c-prod dm1 cs1 ds1]
             (clojure.core/= (clojure.core/count non-consts) 1)
             [(if (clojure.core/= c-prod 1) (first non-consts) (->FDMul [c-prod (first non-consts)]))
              dm1 cs1 ds1]
             :else
             (let [[acc-e dm2 cs2]
                   (reduce (fn [[cur dm cs] nxt]
                             (let [[res dm' mcs] (hoist-mul cur nxt dm fresh-aux-fd)]
                               [res dm' (into cs mcs)]))
                           [(first non-consts) dm1 cs1]
                           (rest non-consts))]
               [(if (clojure.core/= c-prod 1) acc-e (->FDMul [c-prod acc-e]))
                dm2 cs2 ds1])))

         (instance? FDQuot node)
         (let [[l' dm1 cs1 ds1] (desugar-arith (:lhs node) doms guarded?)
               [r' dm2 cs2 ds2] (desugar-arith (:rhs node) dm1 guarded?)
               [res dm3 cs3 ds3] (hoist-quot-rem l' r' false dm2 fresh-aux-fd guarded?)]
           [res dm3 (into (into cs1 cs2) cs3) (into (into ds1 ds2) ds3)])

         (instance? FDRem node)
         (let [[l' dm1 cs1 ds1] (desugar-arith (:lhs node) doms guarded?)
               [r' dm2 cs2 ds2] (desugar-arith (:rhs node) dm1 guarded?)
               [res dm3 cs3 ds3] (hoist-quot-rem l' r' true dm2 fresh-aux-fd guarded?)]
           [res dm3 (into (into cs1 cs2) cs3) (into (into ds1 ds2) ds3)])

         (instance? FDMod node)
         (let [[l' dm1 cs1 ds1] (desugar-arith (:lhs node) doms guarded?)
               [r' dm2 cs2 ds2] (desugar-arith (:rhs node) dm1 guarded?)
               [res dm3 cs3 ds3] (hoist-mod l' r' dm2 fresh-aux-fd guarded?)]
           [res dm3 (into (into cs1 cs2) cs3) (into (into ds1 ds2) ds3)])

         (instance? FDPow node)
         (let [[b' dm1 cs1 ds1] (desugar-arith (:base node) doms guarded?)
               [e' dm2 cs2 ds2] (desugar-arith (:exp node) dm1 guarded?)
               ck [:pow (flatten-linear-expr b' dm2) (flatten-linear-expr e' dm2)]]
           (if-let [cached (cse-get ck)]
             (let [[res pds] cached]
               [res dm2 (into cs1 cs2) (into (into ds1 ds2) pds)])
             (let [[res dm3 cs3 ds3] (hoist-pow b' e' dm2 fresh-aux-fd guarded?)]
               (cse-put! ck [res ds3])
               [res dm3 (into (into cs1 cs2) cs3) (into (into ds1 ds2) ds3)])))

         (instance? FDNth node)
         (let [[coll' dm1 cs1 ds1] (desugar-arith-seq (:coll node) doms guarded?)
               [idx' dm2 cs2 ds2] (desugar-arith (:idx node) dm1 guarded?)
               base (long (:base node))
               m (clojure.core/count coll')
               pre-cs (into cs1 cs2)
               pre-ds (into ds1 ds2)]
           (if (zero? m)
             [0 dm2 pre-cs (conj pre-ds false)]
             (let [idx-lin (flatten-linear-expr idx' dm2)
                   [idx-lo idx-hi] (linear-bounds idx-lin dm2)
                   hi-idx (+' base (dec m))
                   in-bounds? (and (clojure.core/>= idx-lo base) (clojure.core/<= idx-hi hi-idx))
                   nth-defs (if in-bounds?
                              []
                              [(->FDRel :>= idx' base) (->FDRel :<= idx' hi-idx)])
                   ck [:nth (mapv #(flatten-linear-expr % dm2) coll') idx-lin base]]
               (if-let [cached (cse-get ck)]
                 (let [[av cdefs] cached]
                   [av dm2 pre-cs (into pre-ds cdefs)])
                 (let [val-dom (if (every? integer? coll')
                                 (dom-from-coll coll')
                                 (let [bs (mapv #(linear-bounds (flatten-linear-expr % dm2) dm2) coll')
                                       [vlo vhi] (check-long-bounds (apply min (map first bs))
                                                                    (apply max (map second bs))
                                                                    "fd/nth")]
                                   (dom-from-range vlo vhi)))
                       [av dm3] (fresh-aux-fd val-dom dm2)]
                   (cse-put! ck [av nth-defs])
                   (if (and guarded? (not in-bounds?))
                     (let [lookup-cs (into pre-cs
                                           (for [i (range m)
                                                 :let [iv (+' base i)]
                                                 :when (and (clojure.core/<= idx-lo iv) (clojure.core/<= iv idx-hi))]
                                             (sat/IMP (->FDRel := idx' iv)
                                                      (->FDRel := (clojure.core/nth coll' i) av))))]
                       [av dm3 lookup-cs (into pre-ds nth-defs)])
                     [av dm3 (conj pre-cs (->FDElement idx' coll' av base)) pre-ds]))))))

         (or (instance? FDArgMax node) (instance? FDArgMin node))
         (let [is-max? (instance? FDArgMax node)
               es (:exprs node)
               base (long (:base node))
               m (clojure.core/count es)]
           (if (clojure.core/= m 1)
             ;; Variable collection has already seen the operand. Only partial
             ;; expressions need constraints to establish when the index is defined.
             (let [expr (first es)]
               (if (contains-partial-expr? expr)
                 (let [[_ dm1 cs1 ds1] (desugar-arith expr doms guarded?)]
                   [base dm1 cs1 ds1])
                 (do (validate-folded-operand! expr doms)
                     [base doms [] []])))
             (let [[es' dm1 cs1 ds1] (desugar-arith-seq es doms guarded?)
                   ck [(if is-max? :argmax :argmin)
                       (mapv #(flatten-linear-expr % dm1) es')
                       base]]
               (if-let [cached (cse-get ck)]
                 [cached dm1 cs1 ds1]
                 (let [hi-idx (+' base (dec m))
                       _ (when (clojure.core/> hi-idx Long/MAX_VALUE)
                           (throw (ex-info (str (if is-max? "fd/argmax" "fd/argmin")
                                                " index range exceeds 64-bit signed integer range")
                                           {:base base :length m})))
                       [ext-v dm2 cs2 ds2] (desugar-arith (if is-max? (->FDMax es') (->FDMin es'))
                                                          dm1 guarded?)
                       [idx-v dm3] (fresh-aux-fd (dom-from-range base (long hi-idx)) dm2)
                       tie-cs (mapv (fn [j]
                                      (sat/IMP (->FDRel :> idx-v (+' base j))
                                               (->FDRel (if is-max? :< :>) (clojure.core/nth es' j) ext-v)))
                                    (range m))
                       all-cs (into (conj (into cs1 cs2) (->FDElement idx-v es' ext-v base))
                                    tie-cs)]
                   [(cse-put! ck idx-v) dm3 all-cs (into ds1 ds2)])))))

         (instance? FDCountExpr node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)
               [v' dm2 cs2 ds2] (desugar-arith (:val node) dm1 guarded?)
               pre-cs (into cs1 cs2)
               pre-ds (into ds1 ds2)]
           (if (empty? es')
             (do
               (when-not (contains-partial-expr? (:val node))
                 (validate-folded-operand! v' dm2))
               [0 dm2 pre-cs pre-ds])
             [(->FDAdd (mapv (fn [e] (->FDBoolToInt (->FDRel := e v'))) es'))
              dm2 pre-cs pre-ds]))

         (instance? FDNValueExpr node)
         (let [es (:exprs node)
               m (clojure.core/count es)]
           (cond
             (zero? m) [0 doms [] []]

             (clojure.core/= m 1)
             (let [expr (first es)]
               (if (contains-partial-expr? expr)
                 (let [[_ dm1 cs1 ds1] (desugar-arith expr doms guarded?)]
                   [1 dm1 cs1 ds1])
                 (do (validate-folded-operand! expr doms)
                     [1 doms [] []])))

             :else
             (let [[es' dm1 cs1 ds1] (desugar-arith-seq es doms guarded?)
                   ck [:nvalue (mapv #(flatten-linear-expr % dm1) es')]]
               (if-let [cached (cse-get ck)]
                 [cached dm1 cs1 ds1]
                 (let [[sum-expr dm2 ncs] (build-nvalue-sum es' dm1 fresh-aux-fd fresh-aux-bool)]
                   [(cse-put! ck sum-expr) dm2 (into cs1 ncs) ds1])))))

         ;; Linear arithmetic expressions
         (instance? FDAdd node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)]
           [(->FDAdd es') dm1 cs1 ds1])

         (instance? FDNeg node)
         (let [[e' dm1 cs1 ds1] (desugar-arith (:expr node) doms guarded?)]
           [(->FDNeg e') dm1 cs1 ds1])

         (instance? FDSub node)
         (let [[l' dm1 cs1 ds1] (desugar-arith (:lhs node) doms guarded?)
               [rs' dm2 cs2 ds2] (desugar-arith-seq (:rhs-exprs node) dm1 guarded?)]
           [(->FDSub l' rs') dm2 (into cs1 cs2) (into ds1 ds2)])

         (instance? FDScalarProd node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)]
           [(->FDScalarProd (:coeffs node) es') dm1 cs1 ds1])

         (instance? FDBoolToInt node)
         (let [[e' dm1 cs1 ds1] (desugar-form (:expr node) doms true)]
           [(->FDBoolToInt e') dm1 cs1 ds1])

         (pb/pb-constraint? node)
         (let [[terms' dm1 cs1 ds1]
               (reduce (fn [[ts dm cs ds] [c e]]
                         (let [[e' dm' cs' ds'] (desugar-form e dm true)]
                           [(conj ts [c e']) dm' (into cs cs') (into ds ds')]))
                       [[] doms [] []]
                       (:terms node))]
           [(assoc node :terms terms') dm1 cs1 ds1])

         (sat/constraint? node)
         (let [[ls' dm1 cs1 ds1] (desugar-form-seq (:literals node) doms true)]
           [(assoc node :literals ls') dm1 cs1 ds1])

         (instance? FDMember node)
         (let [[e' dm1 cs1 ds1] (desugar-arith (:expr node) doms guarded?)]
           (attach-defs (assoc node :expr e') dm1 cs1 ds1 guarded?))

         (instance? FDCount node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)
               [v' dm2 cs2 ds2] (desugar-arith (:val node) dm1 guarded?)
               [c' dm3 cs3 ds3] (desugar-arith (:cnt node) dm2 guarded?)]
           (attach-defs (->FDCount es' v' c') dm3 (into (into cs1 cs2) cs3) (into (into ds1 ds2) ds3) guarded?))

         ;; Non-reifiable FD globals (always top-level unguarded; operands are arithmetic)
         (instance? FDAllDifferent node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms false)]
           [(assoc node :exprs es') dm1 (into cs1 ds1) []])

         (instance? FDGCC node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms false)
               [vcs' dm2 cs2 ds2]
               (reduce (fn [[ps dm cs ds] [v c]]
                         (let [[v' dm' cs' ds'] (desugar-arith v dm false)
                               [c' dm'' cs'' ds''] (desugar-arith c dm' false)]
                           [(conj ps [v' c']) dm'' (into (into cs cs') cs'') (into (into ds ds') ds'')]))
                       [[] dm1 [] []]
                       (:val-counts node))]
           [(->FDGCC es' vcs' (:closed? node)) dm2 (into (into cs1 cs2) (into ds1 ds2)) []])

         (instance? FDElement node)
         (let [[idx' dm1 cs1 ds1] (desugar-arith (:idx node) doms false)
               [coll' dm2 cs2 ds2] (desugar-arith-seq (:coll node) dm1 false)
               [val' dm3 cs3 ds3] (desugar-arith (:val node) dm2 false)]
           [(->FDElement idx' coll' val' (:base node)) dm3 (into (into (into cs1 cs2) cs3) (into (into ds1 ds2) ds3)) []])

         (instance? FDTable node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms guarded?)]
           (attach-defs (assoc node :exprs es') dm1 cs1 ds1 guarded?))

         (instance? FDLex node)
         (let [[xs' dm1 cs1 ds1] (desugar-arith-seq (:xs node) doms guarded?)
               [ys' dm2 cs2 ds2] (desugar-arith-seq (:ys node) dm1 guarded?)]
           (attach-defs (->FDLex xs' ys' (:strict? node)) dm2 (into cs1 cs2) (into ds1 ds2) guarded?))

         (instance? FDDisjunctive node)
         (let [[ss' dm1 cs1 ds1] (desugar-arith-seq (:starts node) doms false)
               [ds' dm2 cs2 ds2] (desugar-arith-seq (:durations node) dm1 false)]
           [(->FDDisjunctive ss' ds') dm2 (into (into cs1 cs2) (into ds1 ds2)) []])

         (instance? FDDiffn node)
         (let [[xs' dm1 cs1 d1] (desugar-arith-seq (:xs node) doms false)
               [ys' dm2 cs2 d2] (desugar-arith-seq (:ys node) dm1 false)
               [dxs' dm3 cs3 d3] (desugar-arith-seq (:dxs node) dm2 false)
               [dys' dm4 cs4 d4] (desugar-arith-seq (:dys node) dm3 false)]
           [(->FDDiffn xs' ys' dxs' dys') dm4
            (into (into (into (into cs1 cs2) cs3) cs4)
                  (into (into (into d1 d2) d3) d4))
            []])

         (instance? FDCumulative node)
         (let [[ss' dm1 cs1 d1] (desugar-arith-seq (:starts node) doms false)
               [ds' dm2 cs2 d2] (desugar-arith-seq (:durations node) dm1 false)
               [rs' dm3 cs3 d3] (desugar-arith-seq (:resources node) dm2 false)
               [cap' dm4 cs4 d4] (desugar-arith (:capacity node) dm3 false)]
           [(->FDCumulative ss' ds' rs' cap') dm4
            (into (into (into (into cs1 cs2) cs3) cs4)
                  (into (into (into d1 d2) d3) d4))
            []])

         (instance? FDCircuit node)
         (let [[ss' dm1 cs1 ds1] (desugar-arith-seq (:succs node) doms false)]
           [(assoc node :succs ss') dm1 (into cs1 ds1) []])

         (instance? FDRegular node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms false)]
           [(assoc node :exprs es') dm1 (into cs1 ds1) []])

         (instance? FDNValue node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms false)
               [c' dm2 cs2 ds2] (desugar-arith (:cnt node) dm1 false)]
           [(->FDNValue es' c') dm2 (into (into cs1 cs2) (into ds1 ds2)) []])

         (instance? FDAssignment node)
         (let [[xs' dm1 cs1 ds1] (desugar-arith-seq (:xs node) doms false)
               [ys' dm2 cs2 ds2] (desugar-arith-seq (:ys node) dm1 false)]
           [(->FDAssignment xs' ys' (:base node)) dm2 (into (into cs1 cs2) (into ds1 ds2)) []])

         (instance? FDValuePrecede node)
         (let [[es' dm1 cs1 ds1] (desugar-arith-seq (:exprs node) doms false)]
           [(assoc node :exprs es') dm1 (into cs1 ds1) []])

         (instance? FDGraphConstraint node)
         (if (and (empty? (:sources node)) (empty? (:dests node)))
           [node doms [] []]
           (let [[srcs' dm1 cs1 ds1]
                 (reduce (fn [[acc dm cs ds] {:keys [cond] :as entry}]
                           (let [[c' dm' ecs eds] (desugar-form cond dm true)]
                             [(conj acc (assoc entry :cond c')) dm' (into cs ecs) (into ds eds)]))
                         [[] doms [] []]
                         (:sources node))
                 [dsts' dm2 cs2 ds2]
                 (reduce (fn [[acc dm cs ds] {:keys [cond] :as entry}]
                           (let [[c' dm' ecs eds] (desugar-form cond dm true)]
                             [(conj acc (assoc entry :cond c')) dm' (into cs ecs) (into ds eds)]))
                         [[] dm1 cs1 ds1]
                         (:dests node))]
             [(assoc node :sources srcs' :dests dsts') dm2 (into cs2 ds2) []]))

         :else [node doms [] []]))]
     (go root-node root-doms false root-arith?))))

(defn- preprocess-pass
  "Run unary relation, member, element, and positive table domain-tightening pass."
  [constraints domains]
  (loop [xs (seq constraints)
         doms domains
         kept (transient [])]
    (b/cond
      (empty? xs) {:unsat? false :domains doms :constraints (persistent! kept)}
      :let [c (first xs)]

      (instance? FDRel c)
      (let [res (preprocess-unary-rel c doms)]
        (case (:status res)
          :unsat {:unsat? true}
          :absorbed (recur (next xs) (:domains res) kept)
          :keep (recur (next xs) (:domains res) (conj! kept c))))

      (and (instance? FDMember c) (contains? doms (:expr c)))
      (let [v (:expr c)
            nd (dom-intersect (:dom (get doms v)) (dom-from-coll (:vals c)))]
        (if (dom-empty? nd)
          {:unsat? true}
          (recur (next xs) (assoc-in doms [v :dom] nd) kept)))

      (instance? FDElement c)
      (let [res (preprocess-element c doms)]
        (if (clojure.core/= (:status res) :unsat)
          {:unsat? true}
          (recur (next xs) (:domains res) (conj! kept c))))

      (and (instance? FDTable c) (:positive? c))
      (let [res (preprocess-table-in c doms)]
        (if (clojure.core/= (:status res) :unsat)
          {:unsat? true}
          (recur (next xs) (:domains res) (conj! kept (:constraint res)))))

      (recur (next xs) doms (conj! kept c)))))

;; ---------------------------------------------------------------------------
;; Phase 4 Stage-1 Expanders: Graph Constraints, Circuit/Subcircuit, Regular
;; ---------------------------------------------------------------------------

(defn- bfs-unit-distances
  "BFS shortest unweighted distances from `start` over adjacency map {node [nbrs...]}."
  [start adj]
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY start)
         dist {start 0}]
    (if (empty? q)
      dist
      (let [u (peek q)
            q' (pop q)
            d (inc (long (get dist u)))
            [q2 dist2]
            (reduce (fn [[qq dd] v]
                      (if (contains? dd v)
                        [qq dd]
                        [(conj qq v) (assoc dd v d)]))
                    [q' dist]
                    (get adj u))]
        (recur q2 dist2)))))

(defn- emit-sum-eq-bool
  "Pure SAT + native at-most-1 encoding of sum(lits) = b (for Boolean literal/const b)."
  [lits b]
  (let [k (clojure.core/count lits)]
    (cond
      (zero? k)
      (cond (true? b) [false] (false? b) [] :else [(sat/NOT b)])

      (clojure.core/= k 1)
      [(sat/IFF (first lits) b)]

      (true? b)
      [(sat/exactly 1 lits)]

      (false? b)
      (mapv sat/NOT lits)

      :else
      (into [(sat/at-most 1 lits)
             (sat/IMP b (apply sat/OR lits))]
            (map #(sat/IMP % b) lits)))))

(defn- emit-imp-at-least-2
  "Pure-SAT (0 PB) encoding of `b => (at-least 2 lits)` for Boolean literal `b`."
  [b lits fresh-aux-bool]
  (let [lits (vec lits)
        k (clojure.core/count lits)
        nb (sat/NOT b)]
    (cond
      (clojure.core/< k 2)
      [nb]

      (clojure.core/<= k 5)
      ;; For small degree (e.g. all 2D grid vertices), dropping any 1 lit leaves >= 1 true
      (mapv (fn [i]
              (apply sat/OR nb (concat (subvec lits 0 i) (subvec lits (inc i)))))
            (range k))

      :else
      ;; For higher degree, duplicate `b` into one aux var so the cardinality constraint stays unweighted (all coeff 1)
      (let [b2 (fresh-aux-bool)]
        [(sat/IFF b2 b)
         (sat/at-least 2 (into [nb (sat/NOT b2)] lits))]))))

(defn- emit-iff-at-least-2
  "Pure-SAT (0 PB) encoding of `nt <=> (at-least 2 lits)` for n >= 2."
  [nt lits fresh-aux-bool]
  (let [lits (vec lits)
        n (clojure.core/count lits)
        ;; Forward: nt => (at-least 2 lits)
        fwd (emit-imp-at-least-2 nt lits fresh-aux-bool)
        ;; Reverse: (at-least 2 lits) => nt, via linear prefix-OR chain p_i = (l_0 | ... | l_i)
        rev (loop [i 1
                   prev-p (clojure.core/nth lits 0)
                   acc (transient [])]
              (if (clojure.core/>= i n)
                (persistent! acc)
                (let [li (clojure.core/nth lits i)
                      acc1 (conj! acc (sat/OR (sat/NOT prev-p) (sat/NOT li) nt))]
                  (if (clojure.core/< (inc i) n)
                    (let [pi (fresh-aux-bool)]
                      (recur (inc i)
                             pi
                             (-> acc1
                                 (conj! (sat/IMP prev-p pi))
                                 (conj! (sat/IMP li pi)))))
                    (persistent! acc1)))))]
    (into fwd rev)))

(defn- emit-sum-eq-2bool
  "Pure-SAT (0 PB) encoding of sum(lits) = 2 * b (for Boolean literal/const b)."
  [lits b fresh-aux-bool]
  (let [k (clojure.core/count lits)]
    (cond
      (clojure.core/< k 2)
      (into (cond (true? b) [false] (false? b) [] :else [(sat/NOT b)])
            (map sat/NOT lits))

      (clojure.core/= k 2)
      [(sat/IFF (clojure.core/nth lits 0) b)
       (sat/IFF (clojure.core/nth lits 1) b)]

      (true? b)
      [(sat/exactly 2 lits)]

      (false? b)
      (mapv sat/NOT lits)

      :else
      (into (into [(sat/at-most 2 lits)]
                  (emit-imp-at-least-2 b lits fresh-aux-bool))
            (map #(sat/IMP % b) lits)))))

(defn- build-root-selector
  "Build deterministic lowest-index root selector over `node-lits` (or fix a known-true index).
   Returns {:fixed idx-or-nil :roots [...] :nonempty lit-or-bool :cs [...]}."
  [node-lits fixed-idx fresh-aux-bool]
  (let [n (clojure.core/count node-lits)]
    (cond
      (zero? n)
      {:fixed nil :roots [] :nonempty false :cs []}

      (some? fixed-idx)
      {:fixed fixed-idx
       :roots (mapv #(clojure.core/= % fixed-idx) (range n))
       :nonempty true
       :cs []}

      :else
      (let [b0 (clojure.core/nth node-lits 0)]
        (loop [i 1
               roots [b0]
               seens [b0]
               cs []]
          (if (clojure.core/< i n)
            (let [bi (clojure.core/nth node-lits i)
                  sp (peek seens)
                  ri (fresh-aux-bool)
                  si (fresh-aux-bool)]
              (recur (inc i)
                     (conj roots ri)
                     (conj seens si)
                     (-> cs
                         (conj (sat/IFF ri (sat/AND bi (sat/NOT sp))))
                         (conj (sat/IFF si (sat/OR sp bi))))))
            {:fixed nil :roots roots :nonempty (peek seens) :cs cs}))))))

(def ^:private order-threshold 128)
(def ^:private lazy-graph-threshold 128)

(defn- expand-undirected-connectivity
  "Emit undirected connectivity constraints on `n` vertices using aux ranks.
   `simple-edges` is a seq of [u-idx v-idx edge-lit].
   Optional `opts` supports:
     :max-rank     upper bound on rank (default (dec n); e.g. (quot n 2) for undirected cycles)
     :bfs-tighten? when true and root is fixed, tighten lower bounds via BFS & prune unreachable/too-far vertices.
   Returns [dm' cs]."
  ([n node-lits simple-edges root-info dm fresh-aux-fd fresh-aux-bool]
   (expand-undirected-connectivity n node-lits simple-edges root-info dm fresh-aux-fd fresh-aux-bool nil))
  ([n node-lits simple-edges root-info dm fresh-aux-fd fresh-aux-bool opts]
   (if (clojure.core/<= n 1)
     [dm []]
     (let [fixed (:fixed root-info)
           roots (:roots root-info)
           max-rank (long (or (:max-rank opts) (dec n)))
           use-binary? (clojure.core/> (inc max-rank) order-threshold)
           hint (when use-binary? :binary)
           adj (reduce (fn [m [u v el]]
                         (-> m
                             (update u (fnil conj []) [v el])
                             (update v (fnil conj []) [u el])))
                       {}
                       simple-edges)
           bfs-d (when (and (:bfs-tighten? opts) (some? fixed))
                   (let [undir-adj (reduce-kv (fn [m u nbrs] (assoc m u (mapv first nbrs))) {} adj)]
                     (bfs-unit-distances fixed undir-adj)))
           [ranks dm1 cs-prune]
           (reduce (fn [[rs d acc] i]
                     (cond
                       (clojure.core/= i fixed)
                       [(conj rs 0) d acc]

                       (some? bfs-d)
                       (let [dist (get bfs-d i)]
                         (if (or (nil? dist) (clojure.core/> (long dist) max-rank))
                           (let [bi (clojure.core/nth node-lits i)]
                             [(conj rs nil) d (conj acc (if (true? bi) false (sat/NOT bi)))])
                           (let [[av d'] (fresh-aux-fd (dom-from-range (long dist) max-rank) d hint)]
                             [(conj rs av) d' acc])))

                       :else
                       (let [[av d'] (fresh-aux-fd (dom-from-range 0 max-rank) d hint)]
                         [(conj rs av) d' acc])))
                   [[] dm []]
                   (range n))
           cs (reduce
                (fn [acc i]
                  (let [ri (clojure.core/nth ranks i)]
                    (if (or (clojure.core/= i fixed) (nil? ri))
                      acc
                      (let [bi (clojure.core/nth node-lits i)
                            acc1 (if (nil? fixed)
                                   (conj acc (sat/IMP (clojure.core/nth roots i) (->FDRel := ri 0)))
                                   acc)
                            [sups acc2]
                            (reduce (fn [[ss a] [j eij]]
                                      (let [rj (clojure.core/nth ranks j)]
                                        (if (nil? rj)
                                          [ss a]
                                          (let [s (fresh-aux-bool)]
                                            [(conj ss s)
                                             (conj a (sat/IMP s (sat/AND eij (->FDRel :< rj ri))))]))))
                                    [[] acc1]
                                    (get adj i))
                            need (if (some? fixed) bi (sat/AND bi (sat/NOT (clojure.core/nth roots i))))]
                        (conj acc2 (sat/IMP need (if (empty? sups) false (apply sat/OR sups))))))))
                cs-prune
                (range n))]
       [dm1 cs]))))

(defn- expand-directed-strong-connectivity
  "Emit directed strong connectivity constraints via forward + backward reachability from root.
   `simple-edges` is a seq of [u-idx v-idx edge-lit]. Returns [dm' cs]."
  [n node-lits simple-edges root-info dm fresh-aux-fd fresh-aux-bool]
  (if (clojure.core/<= n 1)
    [dm []]
    (let [fixed (:fixed root-info)
          roots (:roots root-info)
          [fwd-ranks dm1]
          (reduce (fn [[rs d] i]
                    (if (clojure.core/= i fixed)
                      [(conj rs 0) d]
                      (let [[av d'] (fresh-aux-fd (dom-from-range 0 (dec n)) d)]
                        [(conj rs av) d'])))
                  [[] dm]
                  (range n))
          [bwd-ranks dm2]
          (reduce (fn [[rs d] i]
                    (if (clojure.core/= i fixed)
                      [(conj rs 0) d]
                      (let [[av d'] (fresh-aux-fd (dom-from-range 0 (dec n)) d)]
                        [(conj rs av) d'])))
                  [[] dm1]
                  (range n))
          in-adj (reduce (fn [m [u v el]] (update m v (fnil conj []) [u el])) {} simple-edges)
          out-adj (reduce (fn [m [u v el]] (update m u (fnil conj []) [v el])) {} simple-edges)
          cs (reduce
               (fn [acc i]
                 (if (clojure.core/= i fixed)
                   acc
                   (let [fi (clojure.core/nth fwd-ranks i)
                         bi-rank (clojure.core/nth bwd-ranks i)
                         bi (clojure.core/nth node-lits i)
                         acc1 (if (nil? fixed)
                                (-> acc
                                    (conj (sat/IMP (clojure.core/nth roots i) (->FDRel := fi 0)))
                                    (conj (sat/IMP (clojure.core/nth roots i) (->FDRel := bi-rank 0))))
                                acc)
                         [nonroot acc2]
                         (if (some? fixed)
                           [bi acc1]
                           (let [nr (fresh-aux-bool)]
                             [nr (conj acc1 (sat/IFF nr (sat/AND bi (sat/NOT (clojure.core/nth roots i)))))]))
                         [fsups acc3]
                         (reduce (fn [[ss a] [j eji]]
                                   (let [s (fresh-aux-bool)]
                                     [(conj ss s)
                                      (conj a (sat/IMP s (sat/AND eji (->FDRel :< (clojure.core/nth fwd-ranks j) fi))))]))
                                 [[] acc2]
                                 (get in-adj i))
                         [bsups acc4]
                         (reduce (fn [[ss a] [j eij]]
                                   (let [s (fresh-aux-bool)]
                                     [(conj ss s)
                                      (conj a (sat/IMP s (sat/AND eij (->FDRel :< (clojure.core/nth bwd-ranks j) bi-rank))))]))
                                 [[] acc3]
                                 (get out-adj i))]
                     (-> acc4
                         (conj (sat/IMP nonroot (if (empty? fsups) false (apply sat/OR fsups))))
                         (conj (sat/IMP nonroot (if (empty? bsups) false (apply sat/OR bsups))))))))
               []
               (range n))]
      [dm2 cs])))

(defn- use-lazy-graph? [graph-encoding n]
  (case (or graph-encoding :auto)
    :lazy  true
    :eager false
    :auto  (clojure.core/> (long n) lazy-graph-threshold)
    (throw (ex-info (str "Unknown :graph-encoding " (pr-str graph-encoding)
                         "; expected :auto, :eager, or :lazy")
                    {:graph-encoding graph-encoding}))))

(defn- expand-graph-constraint
  "Expand an FDGraphConstraint into auxiliary FD vars + SAT/PB/cardinality constraints,
   plus an optional lazy connectivity/subtour cut specification for large graphs.
   Returns [dm' extra-constraints lazy-spec]."
  [^FDGraphConstraint c dm fresh-aux-fd fresh-aux-bool graph-encoding]
  (let [kind (:kind c)
        nodes (:nodes c)
        edges (:edges c)
        directed? (:directed? c)
        req-nodes (:required-nodes c)
        n (clojure.core/count nodes)
        node->idx (into {} (map-indexed (fn [i {:keys [node]}] [node i]) nodes))
        nvars (mapv :var nodes)
        req-idxs (into #{} (map node->idx) req-nodes)
        ;; 1. Required nodes + endpoint incidence + self-loop handling
        forbid-self-loops? (not (clojure.core/= kind :connected))
        cs-base
        (let [c1 (mapv #(clojure.core/nth nvars %) req-idxs)]
          (reduce
            (fn [acc {:keys [src dest var]}]
              (let [ui (node->idx src)
                    vi (node->idx dest)]
                (if (and forbid-self-loops? (clojure.core/= ui vi))
                  (conj acc (sat/NOT var))
                  (-> acc
                      (conj (sat/IMP var (clojure.core/nth nvars ui)))
                      (conj (sat/IMP var (clojure.core/nth nvars vi)))))))
            c1
            edges))
        ;; Non-self-loop raw edges: [{:u ui :v vi :var ev :ep-key ek}]
        raw-edges (into []
                        (keep (fn [{:keys [src dest var ep-key]}]
                                (let [ui (node->idx src)
                                      vi (node->idx dest)]
                                  (when (not= ui vi)
                                    {:u ui :v vi :var var :ep-key ep-key}))))
                        edges)
        ;; Group parallel edges by canonical endpoint key
        groups (vals (group-by :ep-key raw-edges))
        ;; Two parallel undirected edges form a 2-cycle, and trees/paths forbid parallel edges,
        ;; whereas same-direction parallel edges in a directed DAG do not form a directed cycle.
        forbid-parallel-2cycle? (or (and (not directed?) (clojure.core/= kind :acyclic))
                                    (contains? #{:tree :path} kind))
        [simple-edges cs-collapsed]
        (reduce
          (fn [[ses acc] grp]
            (let [e0 (first grp)
                  u (:u e0)
                  v (:v e0)]
              (if (clojure.core/= (clojure.core/count grp) 1)
                [(conj ses [u v (:var e0)]) acc]
                (let [pvars (mapv :var grp)
                      ce (fresh-aux-bool)
                      acc1 (conj acc (sat/IFF ce (apply sat/OR pvars)))
                      acc2 (if forbid-parallel-2cycle?
                             (conj acc1 (sat/at-most 1 pvars))
                             acc1)]
                  [(conj ses [u v ce]) acc2]))))
          [[] cs-base]
          groups)]
    (case kind
      :connected
      (cond
        (clojure.core/<= n 1)
        [dm cs-collapsed nil]

        (use-lazy-graph? graph-encoding n)
        [dm cs-collapsed {:kind (if directed? :connected-dir :connected-undir)
                          :n n
                          :node-lits nvars
                          :simple-edges simple-edges
                          :multigraph? (:multigraph? c)}]

        :else
        (let [fixed (first req-idxs)
              root-info (build-root-selector nvars fixed fresh-aux-bool)
              [dm1 cs-conn] (if directed?
                              (expand-directed-strong-connectivity n nvars simple-edges root-info dm fresh-aux-fd fresh-aux-bool)
                              (expand-undirected-connectivity n nvars simple-edges root-info dm fresh-aux-fd fresh-aux-bool))]
          [dm1 (into (into cs-collapsed (:cs root-info)) cs-conn) nil]))

      :acyclic
      (cond
        (clojure.core/<= n 1)
        [dm cs-collapsed nil]

        (use-lazy-graph? graph-encoding n)
        [dm cs-collapsed {:kind (if directed? :acyclic-dir :acyclic-undir)
                          :n n
                          :node-lits nvars
                          :simple-edges simple-edges
                          :multigraph? (:multigraph? c)}]

        :else
        (let [use-bin? (clojure.core/> n order-threshold)
              rhint (when use-bin? :binary)
              [ranks dm1]
              (reduce (fn [[rs d] _]
                        (let [[av d'] (fresh-aux-fd (dom-from-range 0 (dec n)) d rhint)]
                          [(conj rs av) d']))
                      [[] dm]
                      (range n))]
          (if directed?
            ;; DAG: e_uv => Rank[u] < Rank[v]
            [dm1 (reduce (fn [acc [u v el]]
                           (conj acc (sat/IMP el (->FDRel :< (clojure.core/nth ranks u) (clojure.core/nth ranks v)))))
                         cs-collapsed
                         simple-edges)
             nil]
            ;; Undirected forest: every selected edge orients toward strictly lower rank;
            ;; each vertex has at most 1 lower-rank neighbor.
            (let [[lower-at cs1]
                  (reduce
                    (fn [[lm acc] [u v el]]
                      (let [pu (fresh-aux-bool)
                            pv (fresh-aux-bool)
                            ru (clojure.core/nth ranks u)
                            rv (clojure.core/nth ranks v)]
                        [(-> lm
                             (update u (fnil conj []) pu)
                             (update v (fnil conj []) pv))
                         (-> acc
                             (conj (sat/IMP el (sat/OR pu pv)))
                             (conj (sat/IMP pu (sat/AND el (->FDRel :< rv ru))))
                             (conj (sat/IMP pv (sat/AND el (->FDRel :< ru rv)))))]))
                    [{} cs-collapsed]
                    simple-edges)
                  cs2 (reduce (fn [acc [_ ps]]
                                (if (clojure.core/>= (clojure.core/count ps) 2)
                                  (conj acc (sat/at-most 1 ps))
                                  acc))
                              cs1
                              lower-at)]
              [dm1 cs2 nil]))))

      :tree
      (if (zero? n)
        [dm cs-collapsed nil]
        (if (not directed?)
          ;; Undirected tree: connected + |E| + nonempty = |V|
          (let [lazy-tree? (and (clojure.core/> n 1) (use-lazy-graph? graph-encoding n))
                raw-evars (mapv :var raw-edges)
                [dm1 cs-conn nonempty cs-ne lazy-spec]
                (if lazy-tree?
                  (let [ne (cond
                             (seq req-idxs) true
                             (clojure.core/= n 1) (clojure.core/nth nvars 0)
                             :else (fresh-aux-bool))
                        cne (if (or (seq req-idxs) (clojure.core/= n 1))
                              []
                              [(sat/IFF ne (apply sat/OR nvars))])]
                    [dm [] ne cne {:kind :tree-undir
                                   :n n
                                   :node-lits nvars
                                   :simple-edges simple-edges
                                   :multigraph? (:multigraph? c)}])
                  (let [fixed (first req-idxs)
                        root-info (build-root-selector nvars fixed fresh-aux-bool)
                        [d' cc] (expand-undirected-connectivity n nvars simple-edges root-info dm fresh-aux-fd fresh-aux-bool)]
                    [d' (into (:cs root-info) cc) (:nonempty root-info) [] nil]))
                cs-card
                (cond
                  ;; Spanning tree: all n nodes mandatory -> |E| = n - 1 (pure cardinality!)
                  (clojure.core/= (clojure.core/count req-idxs) n)
                  (if (clojure.core/= n 1)
                    (mapv sat/NOT raw-evars)
                    [(sat/exactly (dec n) raw-evars)])

                  :else
                  (let [e-terms (mapv (fn [ev] [1 ev]) raw-evars)
                        ne-terms (cond
                                   (true? nonempty) []
                                   (false? nonempty) []
                                   :else [[1 nonempty]])
                        v-terms (mapv (fn [nv] [-1 nv]) nvars)
                        rhs (if (true? nonempty) -1 0)]
                    [(pb/= (into (into e-terms ne-terms) v-terms) rhs)]))]
            [dm1 (into (into (into cs-collapsed cs-ne) cs-conn) cs-card) lazy-spec])
          ;; Directed rooted tree (arborescence): unique root of in-deg 0, every other
          ;; selected vertex has in-deg 1, plus DAG ranks Rank[u] < Rank[v] (or lazy cycle-breaking)
          (let [nonempty (cond
                           (seq req-idxs) true
                           (clojure.core/= n 1) (clojure.core/nth nvars 0)
                           :else (let [ne (fresh-aux-bool)] ne))
                cs1 (if (or (seq req-idxs) (clojure.core/= n 1))
                      cs-collapsed
                      (conj cs-collapsed (sat/IFF nonempty (apply sat/OR nvars))))
                arb-roots (vec (repeatedly n fresh-aux-bool))
                cs2 (into (into cs1 (map-indexed (fn [i ar] (sat/IMP ar (clojure.core/nth nvars i))) arb-roots))
                          (emit-sum-eq-bool arb-roots nonempty))
                in-raw (reduce (fn [m {:keys [v var]}] (update m v (fnil conj []) var)) {} raw-edges)
                cs3 (reduce
                      (fn [acc i]
                        (let [need-in (fresh-aux-bool)]
                          (into (conj acc (sat/IFF need-in (sat/AND (clojure.core/nth nvars i) (sat/NOT (clojure.core/nth arb-roots i)))))
                                (emit-sum-eq-bool (get in-raw i []) need-in))))
                      cs2
                      (range n))]
            (if (and (clojure.core/> n 1) (use-lazy-graph? graph-encoding n))
              [dm cs3 {:kind :tree-dir
                       :n n
                       :node-lits nvars
                       :simple-edges simple-edges
                       :multigraph? (:multigraph? c)}]
              (let [use-bin? (clojure.core/> n order-threshold)
                    rhint (when use-bin? :binary)
                    [ranks dm1]
                    (if (clojure.core/<= n 1)
                      [[] dm]
                      (reduce (fn [[rs d] _]
                                (let [[av d'] (fresh-aux-fd (dom-from-range 0 (dec n)) d rhint)]
                                  [(conj rs av) d']))
                              [[] dm]
                              (range n)))
                    cs4 (if (clojure.core/<= n 1)
                          cs3
                          (reduce (fn [acc [u v el]]
                                    (conj acc (sat/IMP el (->FDRel :< (clojure.core/nth ranks u) (clojure.core/nth ranks v)))))
                                  cs3
                                  simple-edges))]
                [dm1 cs4 nil])))))

      :path
      (let [sources (:sources c)
            dests (:dests c)]
        (if (or (empty? sources) (empty? dests))
          [dm [false] nil]
          (let [build-endpoint-selector
                (fn [entries cs-in]
                  (if (and (clojure.core/= (clojure.core/count entries) 1)
                           (true? (:cond (first entries))))
                    (let [idx (node->idx (:node (first entries)))]
                      [{idx true} idx (conj cs-in (clojure.core/nth nvars idx))])
                    (let [fmap (into {} (map (fn [{:keys [node]}]
                                               [(node->idx node) (fresh-aux-bool)])
                                             entries))
                          c1 (conj cs-in (sat/exactly 1 (vals fmap)))
                          c2 (reduce (fn [acc {:keys [node cond]}]
                                       (let [idx (node->idx node)
                                             fl (get fmap idx)
                                             a1 (conj acc (sat/IMP fl (clojure.core/nth nvars idx)))]
                                         (if (true? cond)
                                           a1
                                           (conj a1 (sat/IMP fl cond)))))
                                     c1
                                     entries)]
                      [fmap nil c2])))
                [src-flag-map fixed-src cs-src] (build-endpoint-selector sources cs-collapsed)
                [dest-flag-map _fixed-dest cs-ends] (build-endpoint-selector dests cs-src)
                lazy-path? (and (clojure.core/> n 1) (use-lazy-graph? graph-encoding n))]
            (if (not directed?)
              ;; Undirected simple path: connected from chosen source + exact endpoint/internal degrees
              (let [[dm1 cs-conn lazy-spec]
                    (if lazy-path?
                      [dm [] {:kind :path-undir
                              :n n
                              :node-lits nvars
                              :simple-edges simple-edges
                              :multigraph? (:multigraph? c)}]
                      (let [root-info (if (some? fixed-src)
                                        (build-root-selector nvars fixed-src fresh-aux-bool)
                                        {:fixed nil
                                         :roots (mapv #(get src-flag-map % false) (range n))
                                         :nonempty true
                                         :cs []})
                            [d' cc] (expand-undirected-connectivity n nvars simple-edges root-info dm fresh-aux-fd fresh-aux-bool)]
                        [d' cc nil]))
                    inc-raw (reduce (fn [m {:keys [u v var]}]
                                      (-> m
                                          (update u (fnil conj []) var)
                                          (update v (fnil conj []) var)))
                                    {}
                                    raw-edges)
                    cs-deg
                    (reduce
                      (fn [acc i]
                        (let [inc-es (get inc-raw i [])
                              is-src (get src-flag-map i false)
                              is-dest (get dest-flag-map i false)
                              bi (clojure.core/nth nvars i)]
                          (cond
                            (and (true? is-src) (true? is-dest))
                            (into acc (map sat/NOT inc-es))

                            (or (and (true? is-src) (false? is-dest))
                                (and (false? is-src) (true? is-dest)))
                            (into acc (emit-sum-eq-bool inc-es true))

                            (and (false? is-src) (false? is-dest))
                            (into acc (emit-sum-eq-2bool inc-es bi fresh-aux-bool))

                            (true? is-src)
                            (into acc (emit-sum-eq-bool inc-es (sat/NOT is-dest)))

                            (true? is-dest)
                            (into acc (emit-sum-eq-bool inc-es (sat/NOT is-src)))

                            (false? is-src)
                            (let [internal (fresh-aux-bool)]
                              (-> acc
                                  (conj (sat/IFF internal (sat/AND bi (sat/NOT is-dest))))
                                  (conj (sat/IMP is-dest (if (empty? inc-es) false (sat/exactly 1 inc-es))))
                                  (conj (sat/IMP internal (if (clojure.core/< (clojure.core/count inc-es) 2)
                                                            false
                                                            (sat/exactly 2 inc-es))))))

                            (false? is-dest)
                            (let [internal (fresh-aux-bool)]
                              (-> acc
                                  (conj (sat/IFF internal (sat/AND bi (sat/NOT is-src))))
                                  (conj (sat/IMP is-src (if (empty? inc-es) false (sat/exactly 1 inc-es))))
                                  (conj (sat/IMP internal (if (clojure.core/< (clojure.core/count inc-es) 2)
                                                            false
                                                            (sat/exactly 2 inc-es))))))

                            :else
                            ;; Both is-src and is-dest are dynamic variables
                            (let [both (fresh-aux-bool)
                                  one (fresh-aux-bool)
                                  internal (fresh-aux-bool)]
                              (-> acc
                                  (conj (sat/IFF both (sat/AND is-src is-dest)))
                                  (conj (sat/IFF one (sat/XOR is-src is-dest)))
                                  (conj (sat/IFF internal (sat/AND bi (sat/NOT is-src) (sat/NOT is-dest))))
                                  (into (map #(sat/IMP both (sat/NOT %)) inc-es))
                                  (conj (sat/IMP one (if (empty? inc-es) false (sat/exactly 1 inc-es))))
                                  (conj (sat/IMP internal (if (clojure.core/< (clojure.core/count inc-es) 2)
                                                            false
                                                            (sat/exactly 2 inc-es)))))))))
                      (into cs-ends cs-conn)
                      (range n))]
                [dm1 cs-deg lazy-spec])
              ;; Directed simple path: in-deg = (bi /\ !is-src), out-deg = (bi /\ !is-dest) + DAG ranks (or lazy cuts)
              (let [in-raw (reduce (fn [m {:keys [v var]}] (update m v (fnil conj []) var)) {} raw-edges)
                    out-raw (reduce (fn [m {:keys [u var]}] (update m u (fnil conj []) var)) {} raw-edges)
                    cs-deg
                    (reduce
                      (fn [acc i]
                        (let [in-es (get in-raw i [])
                              out-es (get out-raw i [])
                              is-src (get src-flag-map i false)
                              is-dest (get dest-flag-map i false)
                              bi (clojure.core/nth nvars i)
                              a1 (cond
                                   (true? is-src) (into acc (map sat/NOT in-es))
                                   (false? is-src) (into acc (emit-sum-eq-bool in-es bi))
                                   :else
                                   (let [need-in (fresh-aux-bool)]
                                     (into (conj acc (sat/IFF need-in (sat/AND bi (sat/NOT is-src))))
                                           (emit-sum-eq-bool in-es need-in))))]
                          (cond
                            (true? is-dest) (into a1 (map sat/NOT out-es))
                            (false? is-dest) (into a1 (emit-sum-eq-bool out-es bi))
                            :else
                            (let [need-out (fresh-aux-bool)]
                              (into (conj a1 (sat/IFF need-out (sat/AND bi (sat/NOT is-dest))))
                                    (emit-sum-eq-bool out-es need-out))))))
                      cs-ends
                      (range n))]
                (if lazy-path?
                  [dm cs-deg {:kind :path-dir
                              :n n
                              :node-lits nvars
                              :simple-edges simple-edges
                              :multigraph? (:multigraph? c)}]
                  (let [use-bin? (clojure.core/> n order-threshold)
                        rhint (when use-bin? :binary)
                        [ranks dm1]
                        (if (clojure.core/<= n 1)
                          [[] dm]
                          (reduce (fn [[rs d] i]
                                    (if (clojure.core/= i fixed-src)
                                      [(conj rs 0) d]
                                      (let [[av d'] (fresh-aux-fd (dom-from-range (if (some? fixed-src) 1 0) (dec n)) d rhint)]
                                        [(conj rs av) d'])))
                                  [[] dm]
                                  (range n)))
                        cs-dag (if (clojure.core/<= n 1)
                                 cs-deg
                                 (reduce (fn [acc [u v el]]
                                           (conj acc (sat/IMP el (->FDRel :< (clojure.core/nth ranks u) (clojure.core/nth ranks v)))))
                                         cs-deg
                                         simple-edges))]
                    [dm1 cs-dag nil])))))))

      :hcp
      (if (zero? n)
        [dm cs-collapsed nil]
        (let [;; Nontrivial indicator: true if >= 2 required nodes, else (at-least 2 nvars)
              [nontrivial cs-nt]
              (cond
                (clojure.core/>= (clojure.core/count req-idxs) 2) [true cs-collapsed]
                (clojure.core/< n 2) [false cs-collapsed]
                :else (let [nt (fresh-aux-bool)]
                        [nt (into cs-collapsed (emit-iff-at-least-2 nt nvars fresh-aux-bool))]))]
          (if (not directed?)
            ;; Undirected HCP: peel degree < 2 vertices, deg = 2*in-cycle, + connectivity (or lazy cuts)
            (let [active-set
                  (loop [act (set (range n))]
                    (let [deg (reduce (fn [m {:keys [u v]}]
                                        (if (and (contains? act u) (contains? act v))
                                          (-> m (update u (fnil inc 0)) (update v (fnil inc 0)))
                                          m))
                                      {}
                                      raw-edges)
                          act' (into #{} (filter #(clojure.core/>= (long (get deg % 0)) 2)) act)]
                      (if (clojure.core/= (clojure.core/count act') (clojure.core/count act))
                        act
                        (recur act'))))
                  ;; Peeled vertices & edges
                  cs1 (reduce (fn [acc i]
                                (if (contains? active-set i)
                                  acc
                                  (conj acc (sat/IMP (clojure.core/nth nvars i) (sat/NOT nontrivial)))))
                              cs-nt
                              (range n))
                  cs2 (reduce (fn [acc {:keys [u v var]}]
                                (if (and (contains? active-set u) (contains? active-set v))
                                  acc
                                  (conj acc (sat/NOT var))))
                              cs1
                              raw-edges)]
              (if (empty? active-set)
                [dm (if (true? nontrivial) (conj cs2 false) (conj cs2 (sat/NOT nontrivial))) nil]
                (let [act-vec (vec (sort active-set))
                      k (clojure.core/count act-vec)
                      orig->a (into {} (map-indexed (fn [ai oi] [oi ai]) act-vec))
                      [in-cyc cs3]
                      (reduce (fn [[ic acc] oi]
                                (let [bi (if (contains? req-idxs oi) true (clojure.core/nth nvars oi))]
                                  (if (true? nontrivial)
                                    [(conj ic bi) acc]
                                    (let [x (fresh-aux-bool)]
                                      [(conj ic x) (conj acc (sat/IFF x (sat/AND bi nontrivial)))]))))
                              [[] cs2]
                              act-vec)
                      act-inc (reduce (fn [m {:keys [u v var]}]
                                        (if (and (contains? active-set u) (contains? active-set v))
                                          (-> m
                                              (update (orig->a u) (fnil conj []) var)
                                              (update (orig->a v) (fnil conj []) var))
                                          m))
                                      {}
                                      raw-edges)
                      cs4 (reduce (fn [acc ai]
                                    (into acc (emit-sum-eq-2bool (get act-inc ai []) (clojure.core/nth in-cyc ai) fresh-aux-bool)))
                                  cs3
                                  (range k))
                      act-simple (into []
                                       (keep (fn [[u v el]]
                                               (when (and (contains? active-set u) (contains? active-set v))
                                                 [(orig->a u) (orig->a v) el])))
                                       simple-edges)]
                  (if (and (clojure.core/> k 1) (use-lazy-graph? graph-encoding k))
                    [dm cs4 {:kind :hcp-undir
                             :n k
                             :node-lits in-cyc
                             :simple-edges act-simple
                             :multigraph? (:multigraph? c)}]
                    (let [fixed-req (first (filter #(contains? req-idxs (clojure.core/nth act-vec %)) (range k)))
                          root-info (build-root-selector in-cyc fixed-req fresh-aux-bool)
                          [dm1 cs-conn] (expand-undirected-connectivity k in-cyc act-simple root-info dm fresh-aux-fd fresh-aux-bool
                                                                        {:max-rank (clojure.core/quot k 2) :bfs-tighten? true})]
                      [dm1 (into (into cs4 (:cs root-info)) cs-conn) nil])))))
            ;; Directed HCP (Picat eahc_sat style): peel vertices with in-deg 0 or out-deg 0,
            ;; in-deg = out-deg = in-cycle, + BFS-tightened distance subtour elimination (or lazy cuts)
            (let [active-set
                  (loop [act (set (range n))]
                    (let [[in-d out-d]
                          (reduce (fn [[ind outd] {:keys [u v]}]
                                    (if (and (contains? act u) (contains? act v))
                                      [(update ind v (fnil inc 0)) (update outd u (fnil inc 0))]
                                      [ind outd]))
                                  [{} {}]
                                  raw-edges)
                          act' (into #{} (filter #(and (pos? (long (get in-d % 0)))
                                                       (pos? (long (get out-d % 0)))))
                                     act)]
                      (if (clojure.core/= (clojure.core/count act') (clojure.core/count act))
                        act
                        (recur act'))))
                  cs1 (reduce (fn [acc i]
                                (if (contains? active-set i)
                                  acc
                                  (conj acc (sat/IMP (clojure.core/nth nvars i) (sat/NOT nontrivial)))))
                              cs-nt
                              (range n))
                  cs2 (reduce (fn [acc {:keys [u v var]}]
                                (if (and (contains? active-set u) (contains? active-set v))
                                  acc
                                  (conj acc (sat/NOT var))))
                              cs1
                              raw-edges)]
              (if (empty? active-set)
                [dm (if (true? nontrivial) (conj cs2 false) (conj cs2 (sat/NOT nontrivial))) nil]
                (let [act-vec (vec (sort active-set))
                      k (clojure.core/count act-vec)
                      orig->a (into {} (map-indexed (fn [ai oi] [oi ai]) act-vec))
                      [in-cyc cs3]
                      (reduce (fn [[ic acc] oi]
                                (let [bi (if (contains? req-idxs oi) true (clojure.core/nth nvars oi))]
                                  (if (true? nontrivial)
                                    [(conj ic bi) acc]
                                    (let [x (fresh-aux-bool)]
                                      [(conj ic x) (conj acc (sat/IFF x (sat/AND bi nontrivial)))]))))
                              [[] cs2]
                              act-vec)
                      act-out (reduce (fn [m {:keys [u v var]}]
                                        (if (and (contains? active-set u) (contains? active-set v))
                                          (update m (orig->a u) (fnil conj []) var)
                                          m))
                                      {}
                                      raw-edges)
                      act-in (reduce (fn [m {:keys [u v var]}]
                                       (if (and (contains? active-set u) (contains? active-set v))
                                         (update m (orig->a v) (fnil conj []) var)
                                         m))
                                     {}
                                     raw-edges)
                      cs4 (reduce (fn [acc ai]
                                    (-> acc
                                        (into (emit-sum-eq-bool (get act-out ai []) (clojure.core/nth in-cyc ai)))
                                        (into (emit-sum-eq-bool (get act-in ai []) (clojure.core/nth in-cyc ai)))))
                                  cs3
                                  (range k))
                      act-simple (into []
                                       (keep (fn [[u v el]]
                                               (when (and (contains? active-set u) (contains? active-set v))
                                                 [(orig->a u) (orig->a v) el])))
                                       simple-edges)
                      ;; No 2-cycles when >= 3 vertices are required
                      cs5 (if (clojure.core/>= (clojure.core/count req-idxs) 3)
                            (let [emap (into {} (map (fn [[u v el]] [[u v] el]) act-simple))]
                              (reduce (fn [acc [u v el]]
                                        (if (and (clojure.core/< u v) (contains? emap [v u]))
                                          (conj acc (sat/OR (sat/NOT el) (sat/NOT (get emap [v u]))))
                                          acc))
                                      cs4
                                      act-simple))
                            cs4)]
                  (if (and (clojure.core/> k 1) (use-lazy-graph? graph-encoding k))
                    [dm cs5 {:kind :hcp-dir
                             :n k
                             :node-lits in-cyc
                             :simple-edges act-simple
                             :multigraph? (:multigraph? c)}]
                    (let [;; Pick minimum-degree active required vertex as fixed root if available
                          req-act (filterv #(contains? req-idxs (clojure.core/nth act-vec %)) (range k))
                          fixed-r (when (seq req-act)
                                    (apply min-key #(clojure.core/+ (clojure.core/count (get act-out % []))
                                                                    (clojure.core/count (get act-in % [])))
                                           req-act))]
                      (if (some? fixed-r)
                        ;; Fixed-root BFS-tightened distance encoding
                        (let [fwd-adj (reduce (fn [m [u v _]] (update m u (fnil conj []) v)) {} act-simple)
                              bwd-adj (reduce (fn [m [u v _]] (update m v (fnil conj []) u)) {} act-simple)
                              fwd-d (bfs-unit-distances fixed-r fwd-adj)
                              bwd-d (bfs-unit-distances fixed-r bwd-adj)
                              reach? (fn [ai]
                                       (or (clojure.core/= ai fixed-r)
                                           (and (contains? fwd-d ai)
                                                (contains? bwd-d ai)
                                                (clojure.core/<= (long (get fwd-d ai))
                                                                 (clojure.core/- k (long (get bwd-d ai)))))))
                              use-bin? (clojure.core/> k order-threshold)
                              dist-hint (when use-bin? :binary)
                              [dists dm1 cs6]
                              (reduce (fn [[ds d acc] ai]
                                        (cond
                                          (clojure.core/= ai fixed-r)
                                          [(assoc ds ai 0) d acc]

                                          (reach? ai)
                                          (let [lo (long (get fwd-d ai))
                                                hi (clojure.core/- k (long (get bwd-d ai)))
                                                [av d'] (fresh-aux-fd (dom-from-range lo hi) d dist-hint)]
                                            [(assoc ds ai av) d' acc])

                                          :else
                                          (let [oi (clojure.core/nth act-vec ai)]
                                            [ds d (conj acc (if (contains? req-idxs oi)
                                                              false
                                                              (sat/NOT (clojure.core/nth nvars oi))))])))
                                      [{} dm cs5]
                                      (range k))
                              cs7 (reduce (fn [acc [u v el]]
                                            (if (and (not= v fixed-r) (reach? u) (reach? v))
                                              (let [du (get dists u)
                                                    dv (get dists v)]
                                                (if use-bin?
                                                  (conj acc (sat/IMP el (->FDRel := (+ du 1) dv)))
                                                  (-> acc
                                                      (conj (sat/IMP el (->FDRel :<= (+ du 1) dv)))
                                                      (conj (sat/IMP el (->FDRel :<= dv (+ du 1)))))))
                                              acc))
                                          cs6
                                          act-simple)]
                          [dm1 cs7 nil])
                        ;; Dynamic-root distance encoding
                        (let [root-info (build-root-selector in-cyc nil fresh-aux-bool)
                              roots (:roots root-info)
                              use-bin? (clojure.core/> k order-threshold)
                              dist-hint (when use-bin? :binary)
                              [dists dm1]
                              (reduce (fn [[ds d] _]
                                        (let [[av d'] (fresh-aux-fd (dom-from-range 0 (dec k)) d dist-hint)]
                                          [(conj ds av) d']))
                                      [[] dm]
                                      (range k))
                              cs6 (reduce (fn [acc ai]
                                            (conj acc (sat/IMP (clojure.core/nth roots ai) (->FDRel :<= (clojure.core/nth dists ai) 0))))
                                          (into cs5 (:cs root-info))
                                          (range k))
                              cs7 (reduce (fn [acc [u v el]]
                                            (let [du (clojure.core/nth dists u)
                                                  dv (clojure.core/nth dists v)
                                                  rv (clojure.core/nth roots v)]
                                              (if use-bin?
                                                (conj acc (sat/OR (sat/NOT el) rv (->FDRel := (+ du 1) dv)))
                                                (-> acc
                                                    (conj (sat/OR (sat/NOT el) rv (->FDRel :<= (+ du 1) dv)))
                                                    (conj (sat/OR (sat/NOT el) rv (->FDRel :<= dv (+ du 1))))))))
                                          cs6
                                          act-simple)]
                          [dm1 cs7 nil])))))))))))))

(defn- expand-circuit
  "Expand FDCircuit (circuit or subcircuit) into all-different + rank constraints (or lazy subtour cuts).
   Returns [dm' extra-constraints lazy-spec]."
  [^FDCircuit c dm fresh-aux-fd fresh-aux-bool graph-encoding]
  (let [raw-succs (:succs c)
        base (long (:base c))
        sub? (:subcircuit? c)
        n (clojure.core/count raw-succs)]
    (cond
      (zero? n) [dm [] nil]
      (clojure.core/= n 1) [dm [(->FDRel := (first raw-succs) base)] nil]
      :else
      ;; Ensure every successor is a constant or plain FD var
      (let [[succs dm1 cs1]
            (reduce (fn [[ss d acc] e]
                      (if (or (integer? e) (contains? d e))
                        [(conj ss e) d acc]
                        (let [[av d' ecs] (ensure-fd-var e d fresh-aux-fd)]
                          [(conj ss av) d' (into acc ecs)])))
                    [[] dm []]
                    raw-succs)
            lo base
            hi-big (+' base (dec n))
            _ (when (clojure.core/> hi-big Long/MAX_VALUE)
                (throw (ex-info (str (if sub? "fd/subcircuit" "fd/circuit")
                                     " index range exceeds 64-bit signed integer range")
                                {:base base :length n})))
            hi (long hi-big)
            feasible? (fn [i j]
                        (let [si (clojure.core/nth succs i)
                              target (clojure.core/+ base j)]
                          (if (integer? si)
                            (clojure.core/= (long si) target)
                            (dom-contains? (:dom (get dm1 si)) target))))
            ;; Bounds + all-different (+ no self-loops for full circuit)
            cs2 (reduce (fn [acc i]
                          (let [si (clojure.core/nth succs i)
                                a1 (-> acc
                                       (conj (->FDRel :>= si lo))
                                       (conj (->FDRel :<= si hi)))]
                            (if sub?
                              a1
                              (conj a1 (->FDRel :!= si (clojure.core/+ base i))))))
                        (conj cs1 (->FDAllDifferent succs false))
                        (range n))]
        (if (use-lazy-graph? graph-encoding n)
          [dm1 cs2 {:kind (if sub? :subcircuit :circuit)
                    :n n
                    :base base
                    :succs succs}]
          (if (not sub?)
            ;; Full circuit: fix root = 0, BFS forward/backward bounds tightening on Rank[1..n-1]
            (let [fwd-adj (reduce (fn [m i]
                                    (assoc m i (filterv #(and (not= % i) (feasible? i %)) (range n))))
                                  {}
                                  (range n))
                  bwd-adj (reduce (fn [m [u vs]]
                                    (reduce (fn [m2 v] (update m2 v (fnil conj []) u)) m vs))
                                  {}
                                  fwd-adj)
                  fwd-d (bfs-unit-distances 0 fwd-adj)
                  bwd-d (bfs-unit-distances 0 bwd-adj)]
              (if (not (every? (fn [i]
                                 (or (zero? i)
                                     (and (contains? fwd-d i)
                                          (contains? bwd-d i)
                                          (clojure.core/<= (long (get fwd-d i))
                                                           (clojure.core/- n (long (get bwd-d i)))))))
                               (range n)))
                [dm1 [false] nil]
                (let [use-bin? (clojure.core/> n order-threshold)
                      rank-hint (when use-bin? :binary)
                      [ranks dm2]
                      (reduce (fn [[rs d] i]
                                (if (zero? i)
                                  [(conj rs 0) d]
                                  (let [rlo (long (get fwd-d i))
                                        rhi (clojure.core/- n (long (get bwd-d i)))
                                        [av d'] (fresh-aux-fd (dom-from-range rlo rhi) d rank-hint)]
                                    [(conj rs av) d'])))
                              [[] dm1]
                              (range n))
                      cs3 (reduce (fn [acc i]
                                    (let [si (clojure.core/nth succs i)
                                          ri (clojure.core/nth ranks i)]
                                      (reduce (fn [a j]
                                                (if (and (pos? j) (not= i j) (feasible? i j))
                                                  (let [eq-ij (->FDRel := si (clojure.core/+ base j))
                                                        rj (clojure.core/nth ranks j)]
                                                    (if use-bin?
                                                      (conj a (sat/IMP eq-ij (->FDRel := (+ ri 1) rj)))
                                                      (-> a
                                                          (conj (sat/IMP eq-ij (->FDRel :<= (+ ri 1) rj)))
                                                          (conj (sat/IMP eq-ij (->FDRel :<= rj (+ ri 1)))))))
                                                  a))
                                              acc
                                              (range n))))
                                  cs2
                                  (range n))]
                  [dm2 cs3 nil])))
            ;; Subcircuit: InCycle[i] <=> (s_i != base + i), dynamic lowest-index root, Rank[i] in 0..n-1
            (let [[in-cyc cs3]
                  (reduce (fn [[ic acc] i]
                            (let [b (fresh-aux-bool)]
                              [(conj ic b)
                               (conj acc (sat/IFF b (->FDRel :!= (clojure.core/nth succs i) (clojure.core/+ base i))))]))
                          [[] cs2]
                          (range n))
                  root-info (build-root-selector in-cyc nil fresh-aux-bool)
                  roots (:roots root-info)
                  use-bin? (clojure.core/> n order-threshold)
                  rank-hint (when use-bin? :binary)
                  [ranks dm2]
                  (reduce (fn [[rs d] _]
                            (let [[av d'] (fresh-aux-fd (dom-from-range 0 (dec n)) d rank-hint)]
                              [(conj rs av) d']))
                          [[] dm1]
                          (range n))
                  cs4 (reduce (fn [acc i]
                                (conj acc (sat/IMP (clojure.core/nth roots i) (->FDRel :<= (clojure.core/nth ranks i) 0))))
                              (into cs3 (:cs root-info))
                              (range n))
                  cs5 (reduce (fn [acc i]
                                (let [si (clojure.core/nth succs i)
                                      ri (clojure.core/nth ranks i)]
                                  (reduce (fn [a j]
                                            (if (and (not= i j) (feasible? i j))
                                              (let [neq-ij (->FDRel :!= si (clojure.core/+ base j))
                                                    rj (clojure.core/nth ranks j)
                                                    root-j (clojure.core/nth roots j)]
                                                (if use-bin?
                                                  (conj a (sat/OR neq-ij root-j (->FDRel := (+ ri 1) rj)))
                                                  (-> a
                                                      (conj (sat/OR neq-ij root-j (->FDRel :<= (+ ri 1) rj)))
                                                      (conj (sat/OR neq-ij root-j (->FDRel :<= rj (+ ri 1)))))))
                                              a))
                                          acc
                                          (range n))))
                              cs4
                              (range n))]
              [dm2 cs5 nil])))))))

(defn- expand-regular-fast
  "Fast path for FDRegular with no :any wildcards and plain FD vars / integer constants.
   Uses dense 0..Q-1 primitive arrays and bitmaps for forward/backward reachability
   and directly constructs contiguous state domains without sorted-set overhead."
  [^FDRegular c dm fresh-aux-fd]
  (let [exprs (:exprs c)
        start-st (:start c)
        accept-set (:accept c)
        transitions (:transitions c)
        ;; Map states to compact 0..Q-1 integer IDs
        state->id (let [m0 (transient {})
                        intern-st (fn [m s]
                                    (if (some? (get m s))
                                      m
                                      (assoc! m s (clojure.core/count m))))
                        m1 (intern-st m0 start-st)
                        m2 (reduce intern-st m1 accept-set)
                        m3 (reduce (fn [m [st sym-map]]
                                     (let [m' (intern-st m st)]
                                       (reduce (fn [m'' [_ target]]
                                                 (if (set? target)
                                                   (reduce intern-st m'' target)
                                                   (intern-st m'' target)))
                                               m'
                                               sym-map)))
                                   m2
                                   transitions)]
                    (persistent! m3))
        q (int (clojure.core/count state->id))
        start-id (int (get state->id start-st))
        ^booleans accept-arr (boolean-array q)
        _ (doseq [a accept-set] (aset accept-arr (int (get state->id a)) true))
        ^objects edges-arr (object-array q)
        _ (doseq [[st sym-map] transitions]
            (let [sid (int (get state->id st))
                  by-sym (reduce (fn [sm [sym target]]
                                   (let [lsym (long (validate-automaton-sym! st sym target))]
                                     (if (set? target)
                                       (reduce (fn [m t]
                                                 (update m lsym (fnil conj #{}) (int (get state->id t))))
                                               sm
                                               target)
                                       (update sm lsym (fnil conj #{}) (int (get state->id target))))))
                                 {}
                                 sym-map)
                  triples (persistent!
                            (reduce (fn [out [sym tids]]
                                      (reduce #(conj! %1 [sid sym %2]) out tids))
                                    (transient [])
                                    by-sym))]
              (aset edges-arr sid triples)))
        n (int (clojure.core/count exprs))
        ^objects layers (object-array n)
        ;; Forward reachability using dense int/boolean arrays
        ^ints cur-list0 (int-array q)
        _ (aset cur-list0 0 start-id)
        [ok-fwd? end-list end-cnt]
        (loop [t 0
               ^ints cur-list cur-list0
               cur-cnt 1]
          (if (clojure.core/< t n)
            (let [e (clojure.core/nth exprs (int t))
                  is-int? (integer? e)
                  e-long (if is-int? (long e) 0)
                  dom (when-not is-int? (:dom (get dm e)))
                  is-range? (and (not is-int?) dom (clojure.core/= (:kind dom) :range))
                  dlo (if is-range? (long (:lo dom)) 0)
                  dhi (if is-range? (long (:hi dom)) 0)
                  ^booleans nxt-bm (boolean-array q)
                  ^ints nxt-list (int-array q)
                  arcs (transient [])
                  nxt-cnt
                  (long
                    (loop [ci 0 nc 0]
                      (if (clojure.core/< ci cur-cnt)
                        (let [sid (aget cur-list (int ci))
                              trs (aget edges-arr sid)]
                          (if (nil? trs)
                            (recur (unchecked-inc ci) nc)
                            (let [ntrs (long (clojure.core/count trs))
                                  nc' (long
                                        (loop [ti 0 nc2 nc]
                                          (if (clojure.core/< ti ntrs)
                                            (let [tr (clojure.core/nth trs (int ti))
                                                  sym (long (clojure.core/nth tr 1))]
                                              (if (if is-int?
                                                    (clojure.core/== e-long sym)
                                                    (if is-range?
                                                      (and (clojure.core/<= dlo sym)
                                                           (clojure.core/<= sym dhi))
                                                      (dom-contains? dom sym)))
                                                (let [tid (int (clojure.core/nth tr 2))]
                                                  (conj! arcs tr)
                                                  (if (aget nxt-bm tid)
                                                    (recur (unchecked-inc ti) nc2)
                                                    (do (aset nxt-bm tid true)
                                                        (aset nxt-list (int nc2) tid)
                                                        (recur (unchecked-inc ti) (unchecked-inc nc2)))))
                                                (recur (unchecked-inc ti) nc2)))
                                            nc2)))]
                              (recur (unchecked-inc ci) nc'))))
                        nc)))
                  arcs-v (persistent! arcs)]
              (if (zero? (clojure.core/count arcs-v))
                [false nil 0]
                (do (aset layers (int t) arcs-v)
                    (recur (unchecked-inc t) nxt-list nxt-cnt))))
            [true cur-list cur-cnt]))]
    (if-not ok-fwd?
      [dm [false]]
      (let [^booleans end-bm (boolean-array q)
            ^ints end-arr end-list
            [ev-cnt ev-mn ev-mx]
            (loop [ci 0 cnt 0 mn (long q) mx -1]
              (if (clojure.core/< ci (long end-cnt))
                (let [sid (long (aget end-arr (int ci)))]
                  (if (and (aget accept-arr (int sid)) (not (aget end-bm (int sid))))
                    (do (aset end-bm (int sid) true)
                        (recur (unchecked-inc ci)
                               (unchecked-inc cnt)
                               (if (clojure.core/< sid mn) sid mn)
                               (if (clojure.core/> sid mx) sid mx)))
                    (recur (unchecked-inc ci) cnt mn mx)))
                [cnt mn mx]))]
        (if (zero? (long ev-cnt))
          [dm [false]]
          ;; Backward pruning building exact domains & pruned layer tuples directly
          (let [^objects layer-doms (object-array (inc n))
                ^objects layer-tuples (object-array n)
                _ (aset layer-doms n (bitmap->dom end-bm 0 ev-cnt ev-mn ev-mx))
                ok-bwd?
                (loop [t (dec (long n))
                       ^booleans live-bm end-bm]
                  (if (neg? t)
                    true
                    (let [layer (aget layers (int t))
                          nl (long (clojure.core/count layer))
                          ^booleans prev-bm (boolean-array q)
                          tuples (transient [])
                          [pcnt pmn pmx]
                          (loop [i 0 cnt 0 mn (long q) mx -1]
                            (if (clojure.core/< i nl)
                              (let [tr (clojure.core/nth layer (int i))
                                    tid (int (clojure.core/nth tr 2))]
                                (if (aget live-bm tid)
                                  (let [sid (long (clojure.core/nth tr 0))]
                                    (conj! tuples tr)
                                    (if (aget prev-bm (int sid))
                                      (recur (unchecked-inc i) cnt mn mx)
                                      (do (aset prev-bm (int sid) true)
                                          (recur (unchecked-inc i)
                                                 (unchecked-inc cnt)
                                                 (if (clojure.core/< sid mn) sid mn)
                                                 (if (clojure.core/> sid mx) sid mx)))))
                                  (recur (unchecked-inc i) cnt mn mx)))
                              [cnt mn mx]))
                          tv (persistent! tuples)]
                      (if (zero? (clojure.core/count tv))
                        false
                        (do (aset layer-tuples (int t) tv)
                            (aset layer-doms (int t) (bitmap->dom prev-bm 0 pcnt pmn pmx))
                            (recur (unchecked-dec t) prev-bm))))))]
            (if-not ok-bwd?
              [dm [false]]
              (let [^objects st-vars (object-array (inc n))
                    dm2 (loop [t (int 0) d dm]
                          (if (clojure.core/<= t n)
                            (let [[av d'] (fresh-aux-fd (aget layer-doms t) d)]
                              (aset st-vars t av)
                              (recur (unchecked-inc-int t) d'))
                            d))
                    cs2 (loop [t (int 0) acc (transient [])]
                          (if (clojure.core/< t n)
                            (recur (unchecked-inc-int t)
                                   (conj! acc (->FDTable [(aget st-vars t)
                                                          (clojure.core/nth exprs t)
                                                          (aget st-vars (unchecked-inc-int t))]
                                                         (aget layer-tuples t)
                                                         true)))
                            (persistent! acc)))]
                [dm2 cs2]))))))))

(defn- expand-regular
  "Expand FDRegular (DFA/NFA) via forward + backward reachability pruning into layered FDTables.
   Returns [dm' extra-constraints]."
  [^FDRegular c dm fresh-aux-fd]
  (let [raw-exprs (:exprs c)
        start-st (:start c)
        accept-set (:accept c)
        transitions (:transitions c)
        n (clojure.core/count raw-exprs)]
    (cond
      (zero? n)
      [dm (if (contains? accept-set start-st) [] [false])]

      (and (every? #(or (integer? %) (contains? dm %)) raw-exprs)
           (every? (fn [[_ sym-map]] (not (contains? sym-map :any))) transitions))
      (expand-regular-fast c dm fresh-aux-fd)

      :else
      ;; 1. Map arbitrary state values to compact integer IDs 0..Q-1
      (let [all-states (let [s0 (into #{start-st} accept-set)]
                         (reduce (fn [acc [st sym-map]]
                                   (let [a1 (conj acc st)]
                                     (reduce (fn [a2 [_ target]]
                                               (if (set? target)
                                                 (into a2 target)
                                                 (conj a2 target)))
                                             a1
                                             sym-map)))
                                 s0
                                 transitions))
            state->id (into {} (map-indexed (fn [i st] [st i]) all-states))
            start-id (state->id start-st)
            accept-ids (into #{} (map state->id) accept-set)
            fwd-trans (reduce (fn [m [st sym-map]]
                                (let [sid (state->id st)]
                                  (assoc m sid
                                         (reduce (fn [sm [sym target]]
                                                   (let [tids (if (set? target)
                                                                (into #{} (map state->id) target)
                                                                #{(state->id target)})
                                                         k (validate-automaton-sym! st sym target)]
                                                     (assoc sm k tids)))
                                                 {}
                                                 sym-map))))
                              {}
                              transitions)
            ;; 2. Ensure each expr is a plain FD var or integer constant
            [exprs dm1 cs1]
            (reduce (fn [[es d acc] e]
                      (if (or (integer? e) (contains? d e))
                        [(conj es e) d acc]
                        (let [[av d' ecs] (ensure-fd-var e d fresh-aux-fd)]
                          [(conj es av) d' (into acc ecs)])))
                    [[] dm []]
                    raw-exprs)
            sym-allowed? (fn [e sym]
                           (if (integer? e)
                             (clojure.core/= (long e) (long sym))
                             (dom-contains? (:dom (get dm1 e)) (long sym))))
            allowed-syms (fn [e]
                           (if (integer? e)
                             [(long e)]
                             (dom-values (:dom (get dm1 e)))))
            ;; 3. Forward reachability pass (t = 0 .. n)
            fwd-layers
            (loop [t 0
                   layers [#{start-id}]]
              (if (clojure.core/< t n)
                (let [cur (peek layers)
                      et (clojure.core/nth exprs t)
                      has-any-sym? (boolean (seq (allowed-syms et)))
                      nxt (reduce (fn [acc sid]
                                    (reduce (fn [a2 [sym tids]]
                                              (if (or (and (clojure.core/= sym :any) has-any-sym?)
                                                      (and (not= sym :any) (sym-allowed? et sym)))
                                                (into a2 tids)
                                                a2))
                                            acc
                                            (get fwd-trans sid)))
                                  #{}
                                  cur)]
                  (recur (inc t) (conj layers nxt)))
                layers))
            end-valid (into #{} (filter accept-ids) (peek fwd-layers))]
        (if (empty? end-valid)
          [dm1 [false]]
          ;; 4. Backward reachability pass (t = n-1 down to 0) collecting pruned [s sym ns] triples
          (let [[valid-layers layer-tuples unsat?]
                (loop [t (dec n)
                       next-valid end-valid
                       v-layers (assoc (vec (repeat (inc n) #{})) n end-valid)
                       l-tuples (vec (repeat n []))]
                  (if (neg? t)
                    [v-layers l-tuples false]
                    (let [et (clojure.core/nth exprs t)
                          et-syms (allowed-syms et)
                          cur-fwd (clojure.core/nth fwd-layers t)
                          tuples (vec (distinct
                                        (for [sid cur-fwd
                                              [sym tids] (get fwd-trans sid)
                                              real-sym (if (clojure.core/= sym :any)
                                                         et-syms
                                                         (when (sym-allowed? et sym) [sym]))
                                              tid tids
                                              :when (contains? next-valid tid)]
                                          [sid real-sym tid])))]
                      (if (empty? tuples)
                        [v-layers l-tuples true]
                        (let [cur-valid (into #{} (map first) tuples)]
                          (recur (dec t)
                                 cur-valid
                                 (assoc v-layers t cur-valid)
                                 (assoc l-tuples t tuples)))))))]
            (if unsat?
              [dm1 [false]]
              ;; 5. Allocate pruned auxiliary state vars St[0..n] and emit layered FDTables
              (let [[st-vars dm2]
                    (reduce (fn [[vs d] t]
                              (let [[av d'] (fresh-aux-fd (dom-from-coll (clojure.core/nth valid-layers t)) d)]
                                [(conj vs av) d']))
                            [[] dm1]
                            (range (inc n)))
                    cs2 (reduce (fn [acc t]
                                  (conj acc (->FDTable [(clojure.core/nth st-vars t) (clojure.core/nth exprs t) (clojure.core/nth st-vars (inc t))]
                                                       (clojure.core/nth layer-tuples t)
                                                       true)))
                                cs1
                                (range n))]
                [dm2 cs2]))))))))

(defn- expand-nvalue
  "Expand FDNValue (number of distinct values in exprs = cnt).
   Uses value-based indicators for small union domains (<= 256) and O(k^2) first-occurrence
   indicators for huge/binary domains. Returns [dm' extra-constraints]."
  [^FDNValue c dm fresh-aux-fd fresh-aux-bool]
  (let [[sum-expr dm1 cs] (build-nvalue-sum (:exprs c) dm fresh-aux-fd fresh-aux-bool)]
    [dm1 (conj cs (->FDRel := sum-expr (:cnt c)))]))

(defn- expand-assignment
  "Expand FDAssignment (xs[i] = base+j <=> ys[j] = base+i). Returns [dm' extra-constraints]."
  [^FDAssignment c dm fresh-aux-fd]
  (let [raw-xs (:xs c)
        raw-ys (:ys c)
        base (long (:base c))
        n (clojure.core/count raw-xs)]
    (if (zero? n)
      [dm []]
      (let [ensure-seq (fn [es d]
                         (reduce (fn [[acc dm' ecs] e]
                                   (if (or (integer? e) (contains? dm' e))
                                     [(conj acc e) dm' ecs]
                                     (let [[av dm'' cs] (ensure-fd-var e dm' fresh-aux-fd)]
                                       [(conj acc av) dm'' (into ecs cs)])))
                                 [[] d []]
                                 es))
            [xs dm1 cs1] (ensure-seq raw-xs dm)
            [ys dm2 cs2] (ensure-seq raw-ys dm1)
            hi-big (+' base (dec n))
            _ (when (clojure.core/> hi-big Long/MAX_VALUE)
                (throw (ex-info "fd/assignment index range exceeds 64-bit signed integer range"
                                {:base base :length n})))
            hi (long hi-big)
            cs3 (-> (into cs1 cs2)
                    (into (mapcat (fn [e] [(->FDRel :>= e base) (->FDRel :<= e hi)]) xs))
                    (into (mapcat (fn [e] [(->FDRel :>= e base) (->FDRel :<= e hi)]) ys))
                    (conj (->FDAllDifferent xs false))
                    (conj (->FDAllDifferent ys false)))
            cs4 (reduce (fn [acc i]
                          (let [xi (clojure.core/nth xs i)
                                vi (clojure.core/+ base i)]
                            (reduce (fn [a j]
                                      (conj a (sat/IFF (->FDRel := xi (clojure.core/+ base j))
                                                       (->FDRel := (clojure.core/nth ys j) vi))))
                                    acc
                                    (range n))))
                        cs3
                        (range n))]
        [dm2 cs4]))))

(defn- expand-value-precede
  "Expand FDValuePrecede (s precedes first occurrence of t in exprs) in O(n) pure SAT clauses.
   Returns [dm' extra-constraints]."
  [^FDValuePrecede c dm fresh-aux-bool]
  (let [s (long (:s c))
        t (long (:t c))
        exprs (:exprs c)
        n (clojure.core/count exprs)]
    (cond
      (or (clojure.core/= s t) (zero? n)) [dm []]
      (clojure.core/= n 1) [dm [(->FDRel :!= (first exprs) t)]]
      :else
      (let [e0 (first exprs)
            b1 (fresh-aux-bool)
            cs0 [(->FDRel :!= e0 t)
                 (sat/IFF b1 (->FDRel := e0 s))]]
        (loop [i 1
               prev-b b1
               cs cs0]
          (if (clojure.core/< i n)
            (let [ei (clojure.core/nth exprs i)
                  cs1 (conj cs (sat/IMP (sat/NOT prev-b) (->FDRel :!= ei t)))]
              (if (clojure.core/< i (dec n))
                (let [next-b (fresh-aux-bool)]
                  (recur (inc i)
                         next-b
                         (conj cs1 (sat/IFF next-b (sat/OR prev-b (->FDRel := ei s))))))
                [dm cs1]))
            [dm cs]))))))

(defn- simple-bool-lit?
  "True if `lit` in Boolean position (arith? = false) is guaranteed unchanged by desugar-expr-node."
  [lit known-bools]
  (let [k (if (instance? Not lit) (.-literal ^Not lit) lit)]
    (if-not (instance? clojure.lang.IRecord k)
      true
      (contains? known-bools k))))

(defn- simple-boolean-clause? [c]
  ;; Called after Boolean key collection and the FD collision check. A single
  ;; negation of a known key cannot introduce auxiliary variables or guards.
  (and (instance? Or c)
       (every? (fn [lit]
                 (let [k (if (instance? Not lit) (.-literal ^Not lit) lit)]
                   (contains? *known-bool-vars* k)))
               (.-literals ^Or c))))

(defn- simple-fd-leaf? [x doms]
  (or (integer? x) (contains? doms x)))

(defn- simple-fd-rel? [c doms]
  (and (instance? FDRel c)
       (simple-fd-leaf? (.-lhs ^FDRel c) doms)
       (simple-fd-leaf? (.-rhs ^FDRel c) doms)))

(defn- simple-bool-or-rel? [x doms known-bools]
  (let [k (if (instance? Not x) (.-literal ^Not x) x)]
    (cond
      (not (instance? clojure.lang.IRecord k)) true
      (instance? FDRel k) (and (simple-fd-leaf? (.-lhs ^FDRel k) doms)
                               (simple-fd-leaf? (.-rhs ^FDRel k) doms))
      :else (contains? known-bools k))))

(defn- fast-passthrough-constraint
  "If top-level constraint `c` requires zero desugaring (produces no aux vars, extra constraints,
   or definedness guards), return the normalized constraint directly; else return ::desugar."
  [c doms known-bools]
  (if-not (instance? clojure.lang.IRecord c)
    c
    (cond
      (instance? Or c)
      (let [ls (.-literals ^Or c)]
        (if (vector? ls)
          (let [n (clojure.core/count ls)]
            (loop [i 0]
              (if (clojure.core/< i n)
                (if (simple-bool-or-rel? (clojure.core/nth ls i) doms known-bools)
                  (recur (unchecked-inc i))
                  ::desugar)
                c)))
          (if (every? #(simple-bool-or-rel? % doms known-bools) ls)
            (sat/->Or (vec ls))
            ::desugar)))

      (instance? Imp c)
      (if (and (simple-bool-or-rel? (.-literal1 ^Imp c) doms known-bools)
               (simple-bool-or-rel? (.-literal2 ^Imp c) doms known-bools))
        c
        ::desugar)

      (instance? Constraint c)
      (let [ls (.-literals ^Constraint c)]
        (if (vector? ls)
          (let [n (clojure.core/count ls)]
            (loop [i 0]
              (if (clojure.core/< i n)
                (if (simple-bool-lit? (clojure.core/nth ls i) known-bools)
                  (recur (unchecked-inc i))
                  ::desugar)
                c)))
          (if (every? #(simple-bool-lit? % known-bools) ls)
            (assoc c :literals (vec ls))
            ::desugar)))

      (instance? FDRel c)
      (if (and (simple-fd-leaf? (.-lhs ^FDRel c) doms)
               (simple-fd-leaf? (.-rhs ^FDRel c) doms))
        c
        ::desugar)

      (instance? Not c)
      (if (simple-bool-lit? (.-literal ^Not c) known-bools) c ::desugar)

      (instance? Iff c)
      (if (and (simple-bool-or-rel? (.-literal1 ^Iff c) doms known-bools)
               (simple-bool-or-rel? (.-literal2 ^Iff c) doms known-bools))
        c
        ::desugar)

      (instance? Xor c)
      (if (and (simple-bool-or-rel? (.-literal1 ^Xor c) doms known-bools)
               (simple-bool-or-rel? (.-literal2 ^Xor c) doms known-bools))
        c
        ::desugar)

      (instance? And c)
      (let [ls (.-literals ^And c)]
        (if (vector? ls)
          (let [n (clojure.core/count ls)]
            (loop [i 0]
              (if (clojure.core/< i n)
                (if (simple-bool-or-rel? (clojure.core/nth ls i) doms known-bools)
                  (recur (unchecked-inc i))
                  ::desugar)
                c)))
          (if (every? #(simple-bool-or-rel? % doms known-bools) ls)
            (sat/->And (vec ls))
            ::desugar)))

      (or (instance? FDTable c) (instance? FDRegular c) (instance? FDAllDifferent c))
      (let [es (:exprs c)]
        (if (vector? es)
          (let [n (clojure.core/count es)]
            (loop [i 0]
              (if (clojure.core/< i n)
                (if (simple-fd-leaf? (clojure.core/nth es i) doms)
                  (recur (unchecked-inc i))
                  ::desugar)
                c)))
          (if (every? #(simple-fd-leaf? % doms) es)
            (assoc c :exprs (vec es))
            ::desugar)))

      (instance? PBConstraint c)
      (let [ts (.-terms ^PBConstraint c)]
        (if (vector? ts)
          (let [n (clojure.core/count ts)]
            (loop [i 0]
              (if (clojure.core/< i n)
                (if (simple-bool-lit? (second (clojure.core/nth ts i)) known-bools)
                  (recur (unchecked-inc i))
                  ::desugar)
                c)))
          ::desugar))

      (contains? known-bools c) c

      :else ::desugar)))

(defn- append-constraints! [cs more]
  (if (seq more) (reduce conj! cs more) cs))

(defn- desugar-constraints [constraints domains obj-expr fresh-aux-fd fresh-aux-bool]
  (let [n (clojure.core/count constraints)
        known-bools *known-bool-vars*]
    (loop [i 0 dm domains cs (transient [])]
      (if (clojure.core/< i n)
        (let [c (clojure.core/nth constraints i)
              fast (fast-passthrough-constraint c dm known-bools)]
          (if (not (identical? fast ::desugar))
            (recur (unchecked-inc i) dm (conj! cs fast))
            (let [[c' dm' extra defs] (desugar-expr-node c dm fresh-aux-fd fresh-aux-bool)]
              (recur (unchecked-inc i) dm' (-> (conj! cs c')
                                               (append-constraints! extra)
                                               (append-constraints! defs))))))
        (if (some? obj-expr)
          (let [[obj' dm' extra defs] (desugar-expr-node obj-expr dm fresh-aux-fd fresh-aux-bool true)]
            [obj' dm' (-> cs (append-constraints! extra) (append-constraints! defs) persistent!)])
          [nil dm (persistent! cs)])))))

(defn- preprocess-stage1
  "Collect domains, validate bool/FD key disjointness, desugar non-linear expressions
   (min-of/max-of/abs/mul/quot/rem/mod/pow), expand Phase 4 graph/circuit/regular globals,
   and tighten unary domains."
  [raw-items obj-expr opts]
  (b/cond
    :let [flat (mapv normalize-top-level-neg (flatten-top-level raw-items))
          ;; 1. Collect domains
          init-domains
          (reduce
            (fn [acc item]
              (if (domain-decl? item)
                (do
                  (validate-fd-decl-opts! (:opts item))
                  (reduce (fn [m v]
                            (validate-fd-var-key! v)
                            (let [new-dom (:domain item)
                                  hint (:encoding (:opts item))]
                              (if-let [prev (get m v)]
                                (let [prev-hint (:encoding-hint prev)]
                                  (when (and hint prev-hint (not= hint prev-hint))
                                    (throw (ex-info (str "Conflicting :encoding hints for " (pr-str v)
                                                         ": " prev-hint " vs " hint)
                                                    {:var v :encodings [prev-hint hint]})))
                                  (let [inter (dom-intersect (:dom prev) new-dom)]
                                    (assoc m v {:dom inter
                                                :encoding-hint (or hint prev-hint)
                                                :user? true})))
                                (assoc m v {:dom new-dom
                                            :encoding-hint hint
                                            :user? true}))))
                          acc
                          (:vars item)))
                acc))
            {}
            flat)
          declared-bool-vars
          (reduce
            (fn [acc item]
              (if (bool-decl? item)
                (do
                  (doseq [v (:vars item)] (validate-fd-var-key! v))
                  (into acc (:vars item)))
                acc))
            ;; A removed labeled constraint may have introduced implicit Boolean
            ;; keys that are still referenced by assumptions or arithmetic.
            (or (::session/background-bools opts) #{})
            flat)
          constraints (filterv (fn [item] (and (not (domain-decl? item))
                                               (not (bool-decl? item))))
                               flat)
          _ (doseq [c constraints]
              (when (fd-expr? c)
                (reject-fd-expr-in-bool-pos! c)))]
    ;; Sessions, :distinct-by, and fd/stats still preserve declared variable keys on early UNSAT.
    :let [empty-domain? (some (fn [[_ {:keys [dom]}]] (dom-empty? dom)) init-domains)
          keep-keys? (or (::session/open opts) (some? (:distinct-by opts)) (::stats-mode? opts))]
    (and empty-domain? (not keep-keys?)) {:unsat? true}

    ;; 2. Validate Boolean vs FD variable key disjointness (§8.1)
    :let [bool-vars (persistent!
                      (reduce #(collect-bool-vars-in-expr %2 %1)
                              (let [acc0 (transient (if (instance? clojure.lang.IEditableCollection declared-bool-vars)
                                                      declared-bool-vars
                                                      (set declared-bool-vars)))]
                                (if (some? obj-expr)
                                  (collect-bool-vars-in-fd-arg obj-expr acc0)
                                  acc0))
                              constraints))
          unsat-result (cond-> {:unsat? true}
                         keep-keys?
                         (assoc :user-fd-vars (keys init-domains) :user-bools bool-vars))
          collisions (seq (filter #(contains? init-domains %) bool-vars))]
    empty-domain? unsat-result

    collisions
    (let [collision (first collisions)]
      (throw (ex-info (str "Variable key cannot be used as both an FD integer variable and a Boolean variable: "
                           (pr-str collision))
                      {:var collision})))

    ;; 3a. Hoist nonlinear and conditional expressions with common subexpression elimination.
    (binding [*known-bool-vars* bool-vars
              *cse-cache* (volatile! {})]
      (b/cond
        :let [aux-fd-ctr (volatile! 0)
              aux-bool-ctr (volatile! 0)
              fresh-aux-fd (fn
                             ([dom domains]
                              (let [v (->AuxFDVar (vswap! aux-fd-ctr inc))]
                                [v (assoc domains v {:dom dom :encoding-hint nil :user? false})]))
                             ([dom domains hint]
                              (let [v (->AuxFDVar (vswap! aux-fd-ctr inc))]
                                [v (assoc domains v {:dom dom :encoding-hint hint :user? false})])))
              fresh-aux-bool (fn []
                               (pb/->AuxVar [:fd-g (vswap! aux-bool-ctr inc)]))
              [obj-expr' doms-nl cs-nl]
              (desugar-constraints constraints init-domains obj-expr fresh-aux-fd fresh-aux-bool)

              ;; 3b. Desugar compound expressions inside table-in / element idx into auxiliary FD vars
              [domains0 constraints0]
              (reduce
                (fn [[doms cs] c]
                  (cond
                    (and (instance? FDTable c) (:positive? c))
                    (let [[doms' new-exprs extra-cs]
                          (reduce
                            (fn [[dm es ecs] e]
                              (if (or (integer? e) (contains? dm e))
                                [dm (conj es e) ecs]
                                (let [lin (flatten-linear-expr e dm)
                                      [lo hi] (linear-bounds lin dm)
                                      [lo hi] (check-long-bounds lo hi "fd/table-in")
                                      [av dm2] (fresh-aux-fd (dom-from-range lo hi) dm)]
                                  [dm2 (conj es av) (conj ecs (->FDRel := av e))])))
                            [doms [] []]
                            (:exprs c))]
                      [doms' (append-constraints! (conj! cs (assoc c :exprs new-exprs)) extra-cs)])

                    (instance? FDElement c)
                    (let [idx (:idx c)
                          [doms' idx' extra1]
                          (if (or (integer? idx) (contains? doms idx))
                            [doms idx []]
                            (let [lin (flatten-linear-expr idx doms)
                                  [lo hi] (linear-bounds lin doms)
                                  [lo hi] (check-long-bounds lo hi "fd/element")
                                  [av dm2] (fresh-aux-fd (dom-from-range lo hi) doms)]
                              [dm2 av [(->FDRel := av idx)]]))
                          val (:val c)
                          [doms'' val' extra2]
                          (if (or (integer? val) (contains? doms' val))
                            [doms' val extra1]
                            (let [lin (flatten-linear-expr val doms')
                                  [lo hi] (linear-bounds lin doms')
                                  [lo hi] (check-long-bounds lo hi "fd/element")
                                  [av dm2] (fresh-aux-fd (dom-from-range lo hi) doms')]
                              [dm2 av (conj extra1 (->FDRel := av val))]))]
                      [doms'' (append-constraints! (conj! cs (assoc c :idx idx' :val val')) extra2)])

                    :else [doms (conj! cs c)]))
                [doms-nl (transient [])]
                cs-nl)

              ;; 4a. First unary bound & domain preprocessing pass (tightens domains before Phase 4!)
              pass1 (preprocess-pass (persistent! constraints0) domains0)]
        (or (:unsat? pass1)
            (some (fn [[_ {:keys [dom]}]] (dom-empty? dom)) (:domains pass1)))
        unsat-result

        ;; 4b. Expand Phase 4 & high-level globals (graph, circuit, regular, nvalue, assignment, value-precede)
        :let [has-p4? (some #(or (instance? FDGraphConstraint %)
                                 (instance? FDCircuit %)
                                 (instance? FDRegular %)
                                 (instance? FDNValue %)
                                 (instance? FDAssignment %)
                                 (instance? FDValuePrecede %))
                            (:constraints pass1))]
        (not has-p4?)
        {:unsat? false
         :domains (:domains pass1)
         :constraints (:constraints pass1)
         :obj-expr obj-expr'
         :graphs []
         :lazy-graphs []
         :graph-bool-vars #{}
         :declared-bool-vars declared-bool-vars
         :bool-vars bool-vars}

        :let [graph-encoding (:graph-encoding opts)
              [doms-p4 cs-p4 graphs lazy-graphs graph-bvars]
              (reduce
                (fn [[dm cs gs lgs gbs] c]
                  (cond
                    (instance? FDGraphConstraint c)
                    (let [[dm' extra lazy-spec] (expand-graph-constraint c dm fresh-aux-fd fresh-aux-bool graph-encoding)
                          gbs' (-> gbs
                                   (into (map :var) (:nodes c))
                                   (into (map :var) (:edges c)))]
                      [dm' (into cs extra) (conj gs c) (if lazy-spec (conj lgs lazy-spec) lgs) gbs'])

                    (instance? FDCircuit c)
                    (let [[dm' extra lazy-spec] (expand-circuit c dm fresh-aux-fd fresh-aux-bool graph-encoding)]
                      [dm' (into cs extra) gs (if lazy-spec (conj lgs lazy-spec) lgs) gbs])

                    (instance? FDRegular c)
                    (let [[dm' extra] (expand-regular c dm fresh-aux-fd)]
                      [dm' (into cs extra) gs lgs gbs])

                    (instance? FDNValue c)
                    (let [[dm' extra] (expand-nvalue c dm fresh-aux-fd fresh-aux-bool)]
                      [dm' (into cs extra) gs lgs gbs])

                    (instance? FDAssignment c)
                    (let [[dm' extra] (expand-assignment c dm fresh-aux-fd)]
                      [dm' (into cs extra) gs lgs gbs])

                    (instance? FDValuePrecede c)
                    (let [[dm' extra] (expand-value-precede c dm fresh-aux-bool)]
                      [dm' (into cs extra) gs lgs gbs])

                    :else [dm (conj cs c) gs lgs gbs]))
                [(:domains pass1) [] [] [] #{}]
                (:constraints pass1))
              ;; 4c. Second preprocessing pass (tightens newly emitted circuit/regular tables & bounds)
              pass2 (if (some (fn [[_ {:keys [dom]}]] (dom-empty? dom)) doms-p4)
                      {:unsat? true}
                      (preprocess-pass cs-p4 doms-p4))]
        (or (:unsat? pass2)
            (some (fn [[_ {:keys [dom]}]] (dom-empty? dom)) (:domains pass2)))
        unsat-result
        {:unsat? false
         :domains (:domains pass2)
         :constraints (:constraints pass2)
         :obj-expr obj-expr'
         :graphs graphs
         :lazy-graphs lazy-graphs
         :graph-bool-vars graph-bvars
         :declared-bool-vars declared-bool-vars
         :bool-vars bool-vars}))))

;; ---------------------------------------------------------------------------
;; Stage 2: Encoding Planner, Order/Direct/Binary Helpers, & Domain Axioms
;; ---------------------------------------------------------------------------

(defn- lit-not [l]
  (cond
    (true? l) false
    (false? l) true
    :else (sat/negate l)))

(defn- collect-fd-vars-in-expr [expr domains acc]
  (cond
    (contains? domains expr) (conj acc expr)
    (instance? FDAdd expr) (reduce #(collect-fd-vars-in-expr %2 domains %1) acc (:exprs expr))
    (instance? FDNeg expr) (collect-fd-vars-in-expr (:expr expr) domains acc)
    (instance? FDSub expr) (reduce #(collect-fd-vars-in-expr %2 domains %1)
                                   (collect-fd-vars-in-expr (:lhs expr) domains acc)
                                   (:rhs-exprs expr))
    (instance? FDMul expr) (reduce #(collect-fd-vars-in-expr %2 domains %1) acc (:exprs expr))
    (instance? FDScalarProd expr) (reduce #(collect-fd-vars-in-expr %2 domains %1) acc (:exprs expr))
    :else acc))

(defn- analyze-var-usage
  "Inspect constraints (and optional objective expression) to determine which FD variables
   benefit from :direct and/or :order."
  ([constraints domains] (analyze-var-usage constraints domains nil))
  ([constraints domains obj-expr]
   (letfn [(mark-one [m v tag]
             (let [cur (get m v)]
               (if (and cur (contains? cur tag))
                 m
                 (assoc m v (if cur (conj cur tag) #{tag})))))
           (mark [m vs tag]
             (reduce (fn [acc v] (mark-one acc v tag)) m vs))
           (mark-expr [m expr tag]
             (cond
               (integer? expr) m
               (contains? domains expr) (mark-one m expr tag)
               (instance? FDAdd expr) (reduce #(mark-expr %1 %2 tag) m (:exprs expr))
               (instance? FDNeg expr) (mark-expr m (:expr expr) tag)
               (instance? FDSub expr) (reduce #(mark-expr %1 %2 tag)
                                              (mark-expr m (:lhs expr) tag)
                                              (:rhs-exprs expr))
               (instance? FDMul expr) (reduce #(mark-expr %1 %2 tag) m (:exprs expr))
               (instance? FDScalarProd expr) (reduce #(mark-expr %1 %2 tag) m (:exprs expr))
               (instance? FDBoolToInt expr) (walk m (:expr expr))
               (boolean-formula-like? expr) (walk m expr)
               :else m))
           (walk-obj-bools [m expr]
             (cond
               (or (nil? expr) (integer? expr) (contains? domains expr)) m
               (instance? FDAdd expr) (reduce walk-obj-bools m (:exprs expr))
               (instance? FDNeg expr) (walk-obj-bools m (:expr expr))
               (instance? FDSub expr) (reduce walk-obj-bools
                                              (walk-obj-bools m (:lhs expr))
                                              (:rhs-exprs expr))
               (instance? FDMul expr) (reduce walk-obj-bools m (:exprs expr))
               (instance? FDScalarProd expr) (reduce walk-obj-bools m (:exprs expr))
               (instance? FDBoolToInt expr) (walk m (:expr expr))
               (boolean-formula-like? expr) (walk m expr)
               :else m))
           (mark-exprs [m es tag]
             (reduce #(mark-expr %1 %2 tag) m es))
           (walk [m x]
             (cond
               (or (nil? x) (boolean? x) (integer? x)) m
               (instance? FDRel x)
               (let [op (:op x)
                     tag (if (or (clojure.core/= op :=) (clojure.core/= op :!=)) :direct :order)]
                 (-> m (mark-expr (:lhs x) tag) (mark-expr (:rhs x) tag)))
               (sat/not? x) (walk m (:literal x))
               (sat/and? x) (reduce walk m (:literals x))
               (sat/or? x)  (reduce walk m (:literals x))
               (sat/imp? x) (-> m (walk (:literal1 x)) (walk (:literal2 x)))
               (sat/iff? x) (-> m (walk (:literal1 x)) (walk (:literal2 x)))
               (sat/xor? x) (-> m (walk (:literal1 x)) (walk (:literal2 x)))
               (pb/pb-constraint? x) (reduce (fn [acc [_ e]] (walk acc e)) m (:terms x))
               (sat/constraint? x) (reduce walk m (:literals x))
               (instance? FDBoolToInt x) (walk m (:expr x))

               (instance? FDMember x) (mark-exprs m [(:expr x)] :direct)
               (instance? FDAllDifferent x) (mark-exprs m (:exprs x) :direct)
               (instance? FDCount x) (mark-exprs m (:exprs x) :direct)
               (instance? FDGCC x) (mark-exprs m (:exprs x) :direct)
               (instance? FDElement x) (mark-exprs m (concat [(:idx x) (:val x)] (:coll x)) :direct)
               (instance? FDTable x) (if (:positive? x) (mark-exprs m (:exprs x) :direct) m)

               (instance? FDMinConstr x) (mark-exprs m (cons (:target x) (:exprs x)) :order)
               (instance? FDMaxConstr x) (mark-exprs m (cons (:target x) (:exprs x)) :order)
               (instance? FDAbsConstr x) (mark-exprs m [(:target x) (:expr x)] :order)
               (instance? FDMulConstr x)
               (let [t (:target x)
                     l (:lhs x)
                     r (:rhs x)
                     ld (when (contains? domains l) (:dom (get domains l)))
                     rd (when (contains? domains r) (:dom (get domains r)))
                     lsz (if ld (dom-size ld) Long/MAX_VALUE)
                     rsz (if rd (dom-size rd) Long/MAX_VALUE)]
                 (cond
                   (and (clojure.core/= l r) (clojure.core/<= lsz direct-threshold))
                   (mark m [l t] :direct)

                   (or (clojure.core/<= lsz 16) (clojure.core/<= rsz 16))
                   (mark m [(if (clojure.core/<= lsz rsz) l r)] :direct)

                   :else
                   (mark m [l r t] :binary-pref)))
               (instance? FDLex x) (mark-exprs m (concat (:xs x) (:ys x)) :order)
               (instance? FDDisjunctive x) (mark-exprs m (concat (:starts x) (:durations x)) :order)
               (instance? FDDiffn x) (mark-exprs m (concat (:xs x) (:ys x) (:dxs x) (:dys x)) :order)
               (instance? FDCumulative x) (mark-exprs m (concat (:starts x) (:durations x)) :order)
               :else m))]
     (let [m0 (reduce walk {} constraints)]
       (if (some? obj-expr)
         (walk-obj-bools m0 obj-expr)
         m0)))))

(defn- plan-var-encoding [v {:keys [dom encoding-hint]} usage-tags]
  (b/cond
    :let [sz (dom-size dom)
          wants-direct? (contains? usage-tags :direct)
          wants-order? (contains? usage-tags :order)
          wants-binary? (contains? usage-tags :binary-pref)]
    (clojure.core/= sz 1)
    {:var v :dom dom :primary :const :encodings #{:const}}

    :let [lo (dom-min dom)
          hi (dom-max dom)
          span (-' hi lo)
          holes (if (clojure.core/= (:kind dom) :set) (-' (inc' span) sz) 0)
          ;; Avoid emitting O(span) hole-exclusion clauses on sparse discrete domains
          sparse-set? (and (clojure.core/= (:kind dom) :set)
                           (clojure.core/> holes (min sz 256)))]

    (clojure.core/= encoding-hint :binary)
    (let [nbits (max 1 (pb/bit-length span))]
      (if sparse-set?
        (let [vals (vec (dom-values dom))]
          {:var v :dom dom :primary :binary :encodings #{:binary :direct}
           :lo lo :hi hi :span span :nbits nbits
           :vals vals :val-set (set vals)})
        {:var v :dom dom :primary :binary :encodings #{:binary}
         :lo lo :hi hi :span span :nbits nbits}))

    (clojure.core/= encoding-hint :order)
    (let [vals (vec (dom-values dom))
          encs (cond-> #{:order}
                 (and wants-direct? (clojure.core/<= sz direct-threshold)) (conj :direct))]
      {:var v :dom dom :primary :order :encodings encs
       :vals vals :val-set (set vals)})

    (clojure.core/= encoding-hint :direct)
    (let [vals (vec (dom-values dom))
          encs (cond-> #{:direct}
                 (and wants-order? (clojure.core/<= sz order-threshold)) (conj :order))]
      {:var v :dom dom :primary :direct :encodings encs
       :vals vals :val-set (set vals)})

    ;; Automatic selection
    (and wants-binary? (not wants-direct?))
    (let [nbits (max 1 (pb/bit-length span))]
      (if sparse-set?
        (let [vals (vec (dom-values dom))]
          {:var v :dom dom :primary :binary :encodings #{:binary :direct}
           :lo lo :hi hi :span span :nbits nbits
           :vals vals :val-set (set vals)})
        {:var v :dom dom :primary :binary :encodings #{:binary}
         :lo lo :hi hi :span span :nbits nbits}))

    (and wants-order? (not wants-direct?) (or sparse-set? (clojure.core/<= sz order-threshold)))
    (let [vals (vec (dom-values dom))]
      {:var v :dom dom :primary :order :encodings #{:order}
       :vals vals :val-set (set vals)})

    (and wants-order? wants-direct? (clojure.core/<= sz direct-threshold))
    (let [vals (vec (dom-values dom))]
      {:var v :dom dom :primary :direct :encodings #{:direct :order}
       :vals vals :val-set (set vals)})

    (or sparse-set? (clojure.core/<= sz direct-threshold))
    (let [vals (vec (dom-values dom))]
      {:var v :dom dom :primary :direct :encodings #{:direct}
       :vals vals :val-set (set vals)})

    :let [nbits (max 1 (pb/bit-length span))]
    {:var v :dom dom :primary :binary :encodings #{:binary}
     :lo lo :hi hi :span span :nbits nbits}))

(defn- direct-eq-lit [plan val]
  (b/cond
    (or (clojure.core/< val Long/MIN_VALUE)
        (clojure.core/> val Long/MAX_VALUE))
    false
    :let [vl (long val)]
    (not (contains? (:val-set plan) vl)) false
    :let [vals (:vals plan)]
    (clojure.core/= (clojure.core/count vals) 2)
    (let [b (->DirectLit (:var plan) (second vals))]
      (if (clojure.core/= vl (long (second vals))) b (sat/! b)))
    (->DirectLit (:var plan) vl)))

(defn- order-le-lit
  "Return symbolic literal (or boolean true/false) representing [var <= val] on an order-encoded var."
  [plan val]
  (let [vals (:vals plan)
        lo (long (first vals))
        hi (long (peek vals))
        dom (:dom plan)]
    (cond
      (clojure.core/< val lo) false
      (clojure.core/>= val hi) true
      (clojure.core/= (:kind dom) :range) (->OrderLit (:var plan) (long val))
      :else
      ;; Largest domain value <= val via rsubseq on sorted-set
      (let [v-le (first (rsubseq (:vals dom) clojure.core/<= (long val)))]
        (->OrderLit (:var plan) (long v-le))))))

(defn- order-lt-lit [plan val]
  (order-le-lit plan (dec' val)))

(defn- order-ge-lit [plan val]
  (lit-not (order-le-lit plan (dec' val))))

(defn- order-gt-lit [plan val]
  (lit-not (order-le-lit plan val)))

(defn- binary-bit-lits
  "Return vector of symbolic literals representing (var = val) on a binary-encoded var."
  [plan val]
  (let [^java.math.BigInteger offset-bi (pb/->bigint (-' val (long (:lo plan))))
        v (:var plan)
        nbits (long (:nbits plan))]
    (mapv (fn [j]
            (let [b (->BitLit v j)]
              (if (.testBit offset-bi (int j)) b (sat/! b))))
          (range nbits))))

(defn- primary-sat-vars [plan]
  (case (:primary plan)
    :const []
    :direct (let [vals (:vals plan)]
              (if (clojure.core/= (clojure.core/count vals) 2)
                [(->DirectLit (:var plan) (second vals))]
                (mapv #(->DirectLit (:var plan) %) vals)))
    :order (let [vals (:vals plan)]
             (mapv #(->OrderLit (:var plan) %) (pop vals)))
    :binary (mapv #(->BitLit (:var plan) %) (range (:nbits plan)))))

;; ---------------------------------------------------------------------------
;; Pre-allocated contiguous primitive int IDs per FD plan (zero-allocation emit)
;; ---------------------------------------------------------------------------

(deftype PlanIds [^int direct-base
                  ^int direct-count
                  ^boolean direct-range?
                  ^long direct-lo
                  ^long direct-hi
                  ^long direct-v1
                  ^HashMap direct-map
                  ^int order-base
                  ^int order-count
                  ^boolean order-range?
                  ^long order-lo
                  ^long order-hi
                  ^longs order-vals
                  ^int bit-base
                  ^int nbits])

(defn- int-lit-not ^long [^long l]
  (cond
    (clojure.core/== l 0) 2147483647
    (clojure.core/== l 2147483647) 0
    :else (clojure.core/- l)))

(defn- emit-int-1! [^IntClauseStore st ^long a]
  (cond
    (clojure.core/== a 2147483647) nil
    (clojure.core/== a 0) (.markUnsat st)
    :else (.addUnit st (int a))))

(defn- emit-int-2! [^IntClauseStore st ^long a ^long b]
  (cond
    (or (clojure.core/== a 2147483647) (clojure.core/== b 2147483647)) nil
    (clojure.core/== a 0) (emit-int-1! st b)
    (clojure.core/== b 0) (.addUnit st (int a))
    :else (.addBinary st (int a) (int b))))

(defn- emit-int-3! [^IntClauseStore st ^long g ^long a ^long b]
  (cond
    (or (clojure.core/== g 2147483647) (clojure.core/== a 2147483647) (clojure.core/== b 2147483647)) nil
    (clojure.core/== g 0) (emit-int-2! st a b)
    (clojure.core/== a 0) (emit-int-2! st g b)
    (clojure.core/== b 0) (emit-int-2! st g a)
    :else (.addTernary st (int g) (int a) (int b))))

(defn- emit-int-4! [^IntClauseStore st g0 g1 a b]
  (let [g0 (long g0) g1 (long g1) a (long a) b (long b)]
    (cond
      (or (clojure.core/== g0 2147483647) (clojure.core/== g1 2147483647)
          (clojure.core/== a 2147483647) (clojure.core/== b 2147483647)) nil
      (clojure.core/== g0 0) (emit-int-3! st g1 a b)
      (clojure.core/== g1 0) (emit-int-3! st g0 a b)
      (clojure.core/== a 0) (emit-int-3! st g0 g1 b)
      (clojure.core/== b 0) (emit-int-3! st g0 g1 a)
      :else (.addQuad st (int g0) (int g1) (int a) (int b)))))

(defn- emit-int-guarded-2! [^IntClauseStore st ^ints g-arr glen a b]
  (let [glen (long glen) a (long a) b (long b)]
    (case (int glen)
      0 (emit-int-2! st a b)
      1 (emit-int-3! st (long (aget g-arr 0)) a b)
      2 (emit-int-4! st (long (aget g-arr 0)) (long (aget g-arr 1)) a b)
      (when-not (or (clojure.core/== a 2147483647) (clojure.core/== b 2147483647))
        (let [^ints buf (int-array (clojure.core/+ (int glen) 2))]
          (System/arraycopy g-arr 0 buf 0 (int glen))
          (let [n (int glen)
                n (if (clojure.core/== a 0) n (do (aset buf n (int a)) (unchecked-inc-int n)))
                n (if (clojure.core/== b 0) n (do (aset buf n (int b)) (unchecked-inc-int n)))]
            (.addClause st buf n)))))))

(defn- guards->int-array
  "Intern symbolic guard-lits to an int[] (returns ::tautology if any guard is true)."
  [ctx guard-lits]
  (let [n (clojure.core/count guard-lits)]
    (if (zero? n)
      (int-array 0)
      (let [^ints arr (int-array n)]
        (loop [i 0, out 0]
          (if (clojure.core/< i n)
            (let [gl (clojure.core/nth guard-lits i)]
              (cond
                (true? gl) ::tautology
                (false? gl) (recur (unchecked-inc i) out)
                :else (do (aset arr out (int (pb/intern-lit! ctx gl)))
                          (recur (unchecked-inc i) (unchecked-inc out)))))
            (if (clojure.core/== out n)
              arr
              (Arrays/copyOf arr out))))))))

(defn- pid-direct-eq ^long [^PlanIds pid val]
  (if (or (clojure.core/< val Long/MIN_VALUE)
          (clojure.core/> val Long/MAX_VALUE))
    0
    (let [vl (long val)
          k (.-direct-count pid)]
      (cond
        (clojure.core/== k 2)
        (cond
          (clojure.core/== vl (.-direct-v1 pid)) (long (.-direct-base pid))
          (clojure.core/== vl (.-direct-lo pid)) (clojure.core/- (long (.-direct-base pid)))
          :else 0)

        (.-direct-range? pid)
        (if (and (clojure.core/>= vl (.-direct-lo pid))
                 (clojure.core/<= vl (.-direct-hi pid)))
          (clojure.core/+ (long (.-direct-base pid)) (clojure.core/- vl (.-direct-lo pid)))
          0)

        :else
        (let [id (.get ^HashMap (.-direct-map pid) vl)]
          (if (some? id) (.longValue ^Integer id) 0))))))

(defn- pid-order-le ^long [^PlanIds pid val]
  (cond
    (clojure.core/< val (.-order-lo pid)) 0
    (clojure.core/>= val (.-order-hi pid)) 2147483647
    (.-order-range? pid)
    (clojure.core/+ (long (.-order-base pid)) (clojure.core/- (long val) (.-order-lo pid)))
    :else
    (let [^longs vs (.-order-vals pid)
          idx (Arrays/binarySearch vs (long val))
          pos (if (clojure.core/>= idx 0) idx (clojure.core/- (clojure.core/- idx) 2))]
      (clojure.core/+ (long (.-order-base pid)) pos))))

(defn- pid-order-lt ^long [^PlanIds pid val]
  (pid-order-le pid (dec' val)))

(defn- pid-order-ge ^long [^PlanIds pid val]
  (int-lit-not (pid-order-le pid (dec' val))))

(defn- pid-order-gt ^long [^PlanIds pid val]
  (int-lit-not (pid-order-le pid val)))

(defn- init-plan-ids! [ctx plans ^IdentityHashMap pids]
  (doseq [[_ plan] plans]
    (let [v (:var plan)
          dom (:dom plan)
          encs (:encodings plan)
          has-d? (contains? encs :direct)
          has-o? (contains? encs :order)
          has-b? (contains? encs :binary)
          vals (:vals plan)
          k (if vals (clojure.core/count vals) 0)
          is-range? (clojure.core/= (:kind dom) :range)
          [d-base d-lo d-hi d-v1 d-map]
          (if has-d?
            (if (clojure.core/== k 2)
              (let [v0 (long (clojure.core/nth vals 0))
                    v1 (long (clojure.core/nth vals 1))
                    id (int (pb/intern-var! ctx (->DirectLit v v1)))]
                [id v0 v1 v1 nil])
              (let [lo (long (clojure.core/nth vals 0))
                    hi (long (clojure.core/nth vals (dec k)))
                    first-id (int (pb/intern-var! ctx (->DirectLit v lo)))
                    ^HashMap dm (when-not is-range? (HashMap. (int k)))]
                (when dm (.put dm lo (Integer/valueOf first-id)))
                (loop [i 1]
                  (when (clojure.core/< i k)
                    (let [vi (long (clojure.core/nth vals i))
                          id (int (pb/intern-var! ctx (->DirectLit v vi)))]
                      (when dm (.put dm vi (Integer/valueOf id))))
                    (recur (unchecked-inc i))))
                [first-id lo hi 0 dm]))
            [0 0 0 0 nil])
          [o-base o-lo o-hi o-vals]
          (if has-o?
            (let [lo (long (clojure.core/nth vals 0))
                  hi (long (clojure.core/nth vals (dec k)))
                  first-id (int (pb/intern-var! ctx (->OrderLit v lo)))
                  ^longs va (when-not is-range? (long-array k))]
              (when va (aset va 0 lo))
              (loop [i 1]
                (when (clojure.core/< i (dec k))
                  (let [vi (long (clojure.core/nth vals i))]
                    (pb/intern-var! ctx (->OrderLit v vi))
                    (when va (aset va i vi)))
                  (recur (unchecked-inc i))))
              (when va (aset va (dec k) hi))
              [first-id lo hi va])
            [0 0 0 nil])
          [b-base nb]
          (if has-b?
            (let [nbits (int (:nbits plan))
                  first-id (int (pb/intern-var! ctx (->BitLit v 0)))]
              (loop [j 1]
                (when (clojure.core/< j nbits)
                  (pb/intern-var! ctx (->BitLit v j))
                  (recur (unchecked-inc j))))
              [first-id nbits])
            [0 0])]
      (.put pids plan
            (PlanIds. (int d-base) (int (if has-d? k 0)) (boolean is-range?)
                      (long d-lo) (long d-hi) (long d-v1) d-map
                      (int o-base) (int (if has-o? (dec k) 0)) (boolean is-range?)
                      (long o-lo) (long o-hi) o-vals
                      (int b-base) (int nb)))))
  pids)

(defn- emit-domain-axioms! [ctx plan]
  (let [^IntClauseStore store (:store ctx)
        ^IdentityHashMap pids (:plan-ids (:ext ctx))
        ^PlanIds pid (when (and store pids) (.get pids plan))
        v (:var plan)
        dom (:dom plan)
        encs (:encodings plan)]
    (if pid
      (do
        ;; Fast primitive-int domain axioms straight into IntClauseStore!
        (when (contains? encs :direct)
          (let [k (.-direct-count pid)
                db (.-direct-base pid)]
            (when (clojure.core/>= k 3)
              (let [lits (loop [i 0 acc (transient [])]
                           (if (clojure.core/< i k)
                             (recur (unchecked-inc i) (conj! acc (int (clojure.core/+ db i))))
                             (persistent! acc)))]
                (pb/emit-int-card! ctx (sat/exactly 1 lits))))))
        (when (contains? encs :order)
          (let [ob (.-order-base pid)
                oc (.-order-count pid)]
            (loop [i 0]
              (when (clojure.core/< i (dec oc))
                (.addBinary store (int (clojure.core/- (clojure.core/+ ob i))) (int (clojure.core/+ ob i 1)))
                (recur (unchecked-inc i))))))
        (when (and (contains? encs :direct) (contains? encs :order))
          (let [k (.-direct-count pid)
                db (.-direct-base pid)
                ob (.-order-base pid)]
            (if (clojure.core/== k 2)
              (do
                (.addBinary store db ob)
                (.addBinary store (int (clojure.core/- db)) (int (clojure.core/- ob))))
              (dotimes [i k]
                (let [eq-i (int (clojure.core/+ db i))]
                  (cond
                    (zero? i)
                    (do (.addBinary store (int (clojure.core/- eq-i)) ob)
                        (.addBinary store eq-i (int (clojure.core/- ob))))
                    (clojure.core/== i (dec k))
                    (let [lp (int (clojure.core/+ ob (dec i)))]
                      (.addBinary store (int (clojure.core/- eq-i)) (int (clojure.core/- lp)))
                      (.addBinary store eq-i lp))
                    :else
                    (let [li (int (clojure.core/+ ob i))
                          lp (int (clojure.core/+ ob (dec i)))]
                      (.addBinary store (int (clojure.core/- eq-i)) li)
                      (.addBinary store (int (clojure.core/- eq-i)) (int (clojure.core/- lp)))
                      (.addTernary store eq-i (int (clojure.core/- li)) lp))))))))
        (when (contains? encs :binary)
          (let [span (:span plan)
                nb (.-nbits pid)
                bb (.-bit-base pid)
                max-repr (dec' (pb/pow2 nb))]
            (when (clojure.core/< span max-repr)
              (let [span-bits (bv/int->bits span nb)
                    ^ints buf (int-array nb)]
                (loop [j (dec nb)
                       hlen 0]
                  (when (clojure.core/>= j 0)
                    (let [neg-bj (int (clojure.core/- (clojure.core/+ bb j)))]
                      (if (clojure.core/nth span-bits j)
                        (do (aset buf hlen neg-bj)
                            (recur (dec j) (unchecked-inc hlen)))
                        (do (aset buf hlen neg-bj)
                            (.addClause store buf (unchecked-inc hlen))
                            (recur (dec j) hlen))))))))
            (when (and (clojure.core/= (:kind dom) :set)
                       (not (contains? encs :direct)))
              (let [vs (vec (seq (:vals dom)))
                    k (clojure.core/count vs)
                    lo (long (:lo plan))
                    ^ints buf (int-array nb)]
                (dotimes [i (dec k)]
                  (loop [h (inc' (long (clojure.core/nth vs i)))
                         end (long (clojure.core/nth vs (inc i)))]
                    (when (clojure.core/< h end)
                      (let [^java.math.BigInteger bi (pb/->bigint (-' h lo))]
                        (dotimes [j nb]
                          (let [bj (int (clojure.core/+ bb j))]
                            (aset buf j (if (.testBit bi j) (int (clojure.core/- bj)) bj))))
                        (.addClause store buf nb))
                      (recur (inc' h) end))))))))
        (when (and (contains? encs :direct) (contains? encs :binary))
          (let [nb (.-nbits pid)
                bb (.-bit-base pid)
                lo (long (:lo plan))]
            (doseq [val (:vals plan)]
              (let [ndl (int (clojure.core/- (pid-direct-eq pid (long val))))
                    ^java.math.BigInteger bi (pb/->bigint (-' (long val) lo))]
                (dotimes [j nb]
                  (let [bj (int (clojure.core/+ bb j))]
                    (.addBinary store ndl (if (.testBit bi j) bj (int (clojure.core/- bj)))))))))))
      ;; Fallback symbolic path
      (do
        (when (contains? encs :direct)
          (let [vals (:vals plan)]
            (when (clojure.core/>= (clojure.core/count vals) 3)
              (pb/emit-card! ctx (sat/exactly 1 (mapv #(->DirectLit v %) vals))))))
        (when (contains? encs :order)
          (let [vals (:vals plan)
                k (clojure.core/count vals)]
            (dotimes [i (clojure.core/- k 2)]
              (pb/emit-clause! ctx [(sat/! (->OrderLit v (clojure.core/nth vals i)))
                                    (->OrderLit v (clojure.core/nth vals (inc i)))]))))
        (when (and (contains? encs :direct) (contains? encs :order))
          (let [vals (:vals plan)
                k (clojure.core/count vals)]
            (if (clojure.core/= k 2)
              (let [b (->DirectLit v (clojure.core/nth vals 1))
                    o (->OrderLit v (clojure.core/nth vals 0))]
                (pb/emit-clause! ctx [b o])
                (pb/emit-clause! ctx [(sat/! b) (sat/! o)]))
              (dotimes [i k]
                (let [eq-i (direct-eq-lit plan (long (clojure.core/nth vals i)))]
                  (cond
                    (zero? i)
                    (let [le-0 (->OrderLit v (clojure.core/nth vals 0))]
                      (pb/emit-clause! ctx [(sat/! eq-i) le-0])
                      (pb/emit-clause! ctx [eq-i (sat/! le-0)]))

                    (clojure.core/= i (dec k))
                    (let [le-prev (->OrderLit v (clojure.core/nth vals (dec i)))]
                      (pb/emit-clause! ctx [(sat/! eq-i) (sat/! le-prev)])
                      (pb/emit-clause! ctx [eq-i le-prev]))

                    :else
                    (let [le-i (->OrderLit v (clojure.core/nth vals i))
                          le-prev (->OrderLit v (clojure.core/nth vals (dec i)))]
                      (pb/emit-clause! ctx [(sat/! eq-i) le-i])
                      (pb/emit-clause! ctx [(sat/! eq-i) (sat/! le-prev)])
                      (pb/emit-clause! ctx [eq-i (sat/! le-i) le-prev]))))))))
        (when (contains? encs :binary)
          (let [span (:span plan)
                nbits (long (:nbits plan))
                max-repr (dec' (pb/pow2 nbits))]
            (when (clojure.core/< span max-repr)
              (let [span-bits (bv/int->bits span nbits)]
                (loop [j (dec nbits)
                       high-ones []]
                  (when (clojure.core/>= j 0)
                    (if (clojure.core/nth span-bits j)
                      (recur (dec j) (conj high-ones (sat/! (->BitLit v j))))
                      (do
                        (pb/emit-clause! ctx (conj high-ones (sat/! (->BitLit v j))))
                        (recur (dec j) high-ones)))))))
            (when (and (clojure.core/= (:kind dom) :set)
                       (not (contains? encs :direct)))
              (let [vs (vec (seq (:vals dom)))
                    k (clojure.core/count vs)]
                (dotimes [i (dec k)]
                  (loop [h (inc' (long (clojure.core/nth vs i)))
                         end (long (clojure.core/nth vs (inc i)))]
                    (when (clojure.core/< h end)
                      (pb/emit-clause! ctx (mapv sat/negate (binary-bit-lits plan h)))
                      (recur (inc' h) end))))))))
        (when (and (contains? encs :direct) (contains? encs :binary))
          (doseq [val (:vals plan)]
            (let [dl (direct-eq-lit plan val)
                  blits (binary-bit-lits plan val)]
              (doseq [bl blits]
                (pb/emit-clause! ctx [(sat/negate dl) bl])))))))))

(defn- var->linear-terms
  "Return {:terms [[coeff sym-lit] ...] :offset n} for FD var plan."
  [plan]
  (case (:primary plan)
    :const
    {:terms [] :offset (dom-min (:dom plan))}

    :direct
    (let [vals (:vals plan)
          lb (long (first vals))]
      {:terms (into []
                    (for [val (rest vals)]
                      [(-' (long val) lb)
                       (direct-eq-lit plan (long val))]))
       :offset lb})

    :order
    ;; v = v_0 + sum_{i=0}^{k-2} (v_{i+1} - v_i) * (! [v <= v_i])  (all weights 1 for contiguous range!)
    (let [vals (:vals plan)
          v (:var plan)
          k (clojure.core/count vals)
          lb (long (first vals))]
      {:terms (mapv (fn [i]
                      [(-' (long (clojure.core/nth vals (inc i))) (long (clojure.core/nth vals i)))
                       (sat/! (->OrderLit v (clojure.core/nth vals i)))])
                    (range (dec k)))
       :offset lb})

    :binary
    (let [lb (long (:lo plan))
          v (:var plan)
          nbits (long (:nbits plan))]
      {:terms (mapv (fn [j] [(pb/pow2 j) (->BitLit v j)])
                    (range nbits))
       :offset lb})))

(defn- var-eq-lit
  "Return a symbolic literal (or boolean) for (var = val) under polarity."
  [ctx plan ^long val polarity]
  (cond
    (not (dom-contains? (:dom plan) val)) false
    (clojure.core/= (:primary plan) :const) (clojure.core/= val (dom-min (:dom plan)))
    (contains? (:encodings plan) :direct) (direct-eq-lit plan val)
    (contains? (:encodings plan) :order)
    (let [le-v (order-le-lit plan val)
          gt-prev (order-ge-lit plan val)]
      (pb/reify-formula (sat/AND le-v gt-prev) ctx polarity))
    :else (pb/reify-formula (apply sat/AND (binary-bit-lits plan val)) ctx polarity)))

;; ---------------------------------------------------------------------------
;; Stage 3: Lowering Relations & Globals via pb/IBooleanFormula
;; ---------------------------------------------------------------------------

(defn- fd-collect-only? [ctx]
  (let [ext (:ext ctx)]
    (and (map? ext) (true? (:fd-collect-only? ext)))))

(defn- fd-ctx [ctx]
  (let [ext (:ext ctx)]
    (if (and (map? ext) (contains? ext :plans))
      ext
      (throw (ex-info "FD constraints must be solved with rolling-stones.fd/solve or rolling-stones.fd/solutions" {})))))

(defn- linear->pb-terms
  "Lower a flattened linear expression into {:terms [[coeff sym-lit] ...] :offset n}
   by expanding FD vars via their encodings and reifying bool-terms under appropriate polarity."
  [ctx lin op polarity]
  (let [{:keys [plans]} (fd-ctx ctx)
        ;; 1. Expand FD variables
        [var-terms off1]
        (reduce
          (fn [[ts off] [v coeff]]
            (let [{vts :terms voff :offset} (var->linear-terms (get plans v))]
              [(into ts (map (fn [[w l]] [(*' coeff w) l]) vts))
               (+' off (*' coeff voff))]))
          [[] (:offset lin)]
          (:var-coeffs lin))
        ;; 2. Reify bool-terms with polarity
        [all-terms total-off]
        (reduce
          (fn [[ts off] [coeff bexpr]]
            (let [child-pol (cond
                              (or (clojure.core/= op :=) (clojure.core/= op :!=)) :both
                              (clojure.core/= polarity :both) :both
                              :else
                              (let [ge-like? (or (clojure.core/= op :>=) (clojure.core/= op :>))
                                    same-sign? (if ge-like? (pos? coeff) (neg? coeff))]
                                (if same-sign? polarity (pb/flip-polarity polarity))))
                  l (pb/reify-formula bexpr ctx child-pol)]
              (cond
                (true? l)  [ts (+' off coeff)]
                (false? l) [ts off]
                :else [(conj ts [coeff l]) off])))
          [var-terms off1]
          (:bool-terms lin))]
    {:terms all-terms :offset total-off}))

(defn- rel-eval-const [x op]
  (case op
    :=  (zero? x)
    :!= (not (zero? x))
    :<  (neg? x)
    :<= (clojure.core/<= x 0)
    :>  (pos? x)
    :>= (clojure.core/>= x 0)))

(defn- direct-unary-formula
  "Build a zero-PB Boolean formula for (c * v + off <op> 0) on a direct-encoded var v."
  [plan c off op]
  (b/cond
    :let [vals (:vals plan)
          matching (filterv (fn [^long val]
                              (rel-eval-const (+' (*' c val) off) op))
                            vals)
          n-all (clojure.core/count vals)
          n-match (clojure.core/count matching)]
    (zero? n-match) false
    (clojure.core/= n-match n-all) true
    (clojure.core/= n-match 1) (direct-eq-lit plan (first matching))
    (clojure.core/<= n-match (clojure.core/- n-all n-match))
    (apply sat/OR (map #(direct-eq-lit plan %) matching))
    :let [mset (set matching)
          comp-vals (remove mset vals)]
    (clojure.core/= n-match (dec n-all)) (sat/negate (direct-eq-lit plan (first comp-vals)))
    (sat/NOT (apply sat/OR (map #(direct-eq-lit plan %) comp-vals)))))

(defn- order-unary-formula
  "Build a zero-PB Boolean formula for (c * v + off <op> 0) on an order-encoded var v."
  [plan c off op]
  (b/cond
    :let [[c rhs op] (if (pos? c)
                       [c (-' off) op]
                       [(-' c) off (case op
                                     := :=, :!= :!=, :< :>, :<= :>=, :> :<, :>= :<=)])]
    (clojure.core/= op :<=) (order-le-lit plan (floor-div rhs c))
    (clojure.core/= op :<)  (order-le-lit plan (floor-div (dec' rhs) c))
    (clojure.core/= op :>=) (order-ge-lit plan (ceil-div rhs c))
    (clojure.core/= op :>)  (order-ge-lit plan (ceil-div (inc' rhs) c))
    ;; := or :!=
    (not (zero? (clojure.core/rem rhs c))) (clojure.core/= op :!=)
    :let [target (exact-quot rhs c)]
    (not (dom-contains? (:dom plan) target)) (clojure.core/= op :!=)
    :let [eq-f (sat/AND (order-le-lit plan target) (order-ge-lit plan target))]
    (clojure.core/= op :=) eq-f
    (sat/NOT eq-f)))

(defn- binary-unary-eq-formula
  "Build exact bit-conjunction formula for (c * v + off = 0) or (!= 0) on a binary-encoded var v."
  [plan c off op]
  (b/cond
    :let [neg-off (-' off)]
    (not (zero? (clojure.core/rem neg-off c))) (clojure.core/= op :!=)
    :let [target (exact-quot neg-off c)]
    (not (dom-contains? (:dom plan) target)) (clojure.core/= op :!=)
    :let [conj-f (apply sat/AND (binary-bit-lits plan target))]
    (clojure.core/= op :=) conj-f
    (sat/NOT conj-f)))

(defn- rel->pb-constraint
  "Convert linear terms + offset <op> 0 into a PBConstraint (or NOT PBConstraint for :!=)."
  [terms offset op]
  (let [rhs (-' offset)]
    (case op
      :=  (pb/= terms rhs)
      :!= (sat/NOT (pb/= terms rhs))
      :<= (pb/<= terms rhs)
      :<  (pb/<= terms (dec' rhs))
      :>= (pb/>= terms rhs)
      :>  (pb/>= terms (inc' rhs)))))

(defn- try-two-direct-vars-post!
  "Fast path for top-level (x - y + off = 0) or (x - y + off != 0) on two direct-encoded vars.
   Emits GAC binary clauses directly with zero aux vars. Returns true if handled."
  [ctx lin op]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)
          vc (:var-coeffs lin)]
    (not (and (or (clojure.core/= op :=) (clojure.core/= op :!=))
              (empty? (:bool-terms lin))
              (clojure.core/= (clojure.core/count vc) 2)))
    nil
    :let [[[v1 c1] [v2 c2]] (seq vc)
          p1 (get plans v1)
          p2 (get plans v2)]
    (not (and (contains? (:encodings p1) :direct)
              (contains? (:encodings p2) :direct)
              (or (and (clojure.core/= c1 1) (clojure.core/= c2 -1))
                  (and (clojure.core/= c1 -1) (clojure.core/= c2 1)))))
    nil
    ;; Normalize to: x - y + off <op> 0  <=>  y <op> x + off
    ;; Swapping p1/p2 when c1 = -1 already yields (+v2 - v1 + off), so offset stays unchanged.
    :let [[px py] (if (clojure.core/= c1 1) [p1 p2] [p2 p1])
          shift (:offset lin)
          ^IntClauseStore store (:store ctx)
          ^IdentityHashMap pids (:plan-ids (:ext ctx))
          ^PlanIds pidx (when (and store pids) (.get pids px))
          ^PlanIds pidy (when (and store pids) (.get pids py))]
    :do (if (and pidx pidy)
          (if (clojure.core/= op :=)
            (do
              (doseq [vx (:vals px)]
                (let [vy (pb/->num (+' (long vx) shift))
                      lx (pid-direct-eq pidx (long vx))
                      ly (pid-direct-eq pidy vy)]
                  (if (clojure.core/== ly 0)
                    (.addUnit store (int (clojure.core/- lx)))
                    (do (.addBinary store (int (clojure.core/- lx)) (int ly))
                        (.addBinary store (int (clojure.core/- ly)) (int lx))))))
              (doseq [vy (:vals py)]
                (let [vx (pb/->num (-' (long vy) shift))]
                  (when (clojure.core/== (pid-direct-eq pidx vx) 0)
                    (.addUnit store (int (clojure.core/- (pid-direct-eq pidy (long vy)))))))))
            (doseq [vx (:vals px)]
              (let [vy (pb/->num (+' (long vx) shift))
                    ly (pid-direct-eq pidy vy)]
                (when-not (clojure.core/== ly 0)
                  (.addBinary store
                              (int (clojure.core/- (pid-direct-eq pidx (long vx))))
                              (int (clojure.core/- ly)))))))
          (if (clojure.core/= op :=)
            (do
              (doseq [vx (:vals px)]
                (let [vy (pb/->num (+' (long vx) shift))
                      lx (direct-eq-lit px (long vx))]
                  (if (dom-contains? (:dom py) vy)
                    (let [ly (direct-eq-lit py vy)]
                      (pb/emit-clause! ctx [(sat/negate lx) ly])
                      (pb/emit-clause! ctx [(sat/negate ly) lx]))
                    (pb/emit-clause! ctx [(sat/negate lx)]))))
              (doseq [vy (:vals py)]
                (let [vx (pb/->num (-' (long vy) shift))]
                  (when-not (dom-contains? (:dom px) vx)
                    (pb/emit-clause! ctx [(sat/negate (direct-eq-lit py (long vy)))])))))
            ;; op is :!=
            (doseq [vx (:vals px)]
              (let [vy (pb/->num (+' (long vx) shift))]
                (when (dom-contains? (:dom py) vy)
                  (pb/emit-clause! ctx [(sat/negate (direct-eq-lit px (long vx)))
                                        (sat/negate (direct-eq-lit py vy))]))))))
    true))

(defn- try-two-direct-vars-reify!
  "Fast path for reifying (x - y + off = 0) or (x - y + off != 0) on two direct-encoded vars
   under polarity (:pos, :neg, :both). Uses pure ternary clauses (0 PB constraints).
   Returns a literal/boolean or nil if not applicable."
  [ctx lin op polarity]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)
          vc (:var-coeffs lin)]
    (not (and (or (clojure.core/= op :=) (clojure.core/= op :!=))
              (empty? (:bool-terms lin))
              (clojure.core/= (clojure.core/count vc) 2)))
    nil
    :let [[[v1 c1] [v2 c2]] (seq vc)
          p1 (get plans v1)
          p2 (get plans v2)]
    (not (and (contains? (:encodings p1) :direct)
              (contains? (:encodings p2) :direct)
              (or (and (clojure.core/= c1 1) (clojure.core/= c2 -1))
                  (and (clojure.core/= c1 -1) (clojure.core/= c2 1)))))
    nil
    ;; Normalize to equality (y = x + shift), then negate result (and flip polarity) for :!=
    :let [[px py] (if (clojure.core/= c1 1) [p1 p2] [p2 p1])
          shift (:offset lin)
          eq? (clojure.core/= op :=)
          eq-pol (if eq?
                   polarity
                   (case polarity :pos :neg, :neg :pos, :both :both))
          matched (into []
                        (keep (fn [vx]
                                (let [vxl (long vx)
                                      vy (pb/->num (+' vxl shift))]
                                  (when (dom-contains? (:dom py) vy)
                                    [vxl vy]))))
                        (:vals px))]
    ;; Disjoint shifted domains => equality is identically false, disequality identically true
    (empty? matched)
    (if eq? false true)

    :let [eq-lit (pb/fresh-aux! ctx)]
    ;; Forward: eq-lit => (y = x + shift)
    :do (when (or (clojure.core/= eq-pol :pos) (clojure.core/= eq-pol :both))
          (let [neq (sat/! eq-lit)]
            (doseq [vx (:vals px)]
              (let [vxl (long vx)
                    vy (pb/->num (+' vxl shift))
                    lx (direct-eq-lit px vxl)]
                (if (dom-contains? (:dom py) vy)
                  (let [ly (direct-eq-lit py vy)]
                    (pb/emit-clause! ctx [neq (sat/negate lx) ly])
                    (pb/emit-clause! ctx [neq (sat/negate ly) lx]))
                  (pb/emit-clause! ctx [neq (sat/negate lx)]))))
            (doseq [vy (:vals py)]
              (let [vyl (long vy)
                    vx (pb/->num (-' vyl shift))]
                (when-not (dom-contains? (:dom px) vx)
                  (pb/emit-clause! ctx [neq (sat/negate (direct-eq-lit py vyl))]))))))
    ;; Reverse: (y = x + shift) => eq-lit  <=>  (!eq-lit) => (y != x + shift)
    :do (when (or (clojure.core/= eq-pol :neg) (clojure.core/= eq-pol :both))
          (doseq [[vxl vy] matched]
            (pb/emit-clause! ctx [eq-lit
                                  (sat/negate (direct-eq-lit px vxl))
                                  (sat/negate (direct-eq-lit py vy))])))
    (if eq? eq-lit (sat/! eq-lit))))

(defn- emit-guarded-order-le!
  "Assert (OR guard-lits (x + shift <= y)) using bounds-consistent order clauses.
   Iterates over the smaller of dom(x) and dom(y)."
  [ctx guard-lits px py shift]
  (let [^IntClauseStore store (:store ctx)
        ^IdentityHashMap pids (:plan-ids (:ext ctx))
        ^PlanIds pidx (when (and store pids) (.get pids px))
        ^PlanIds pidy (when (and store pids) (.get pids py))]
    (if (and pidx pidy)
      (let [g-arr (guards->int-array ctx guard-lits)]
        (when-not (identical? g-arr ::tautology)
          (let [^ints g-arr g-arr
                glen (long (alength g-arr))
                nx (clojure.core/inc (.-order-count pidx))
                ny (clojure.core/inc (.-order-count pidy))]
            (if (clojure.core/<= ny nx)
              (let [y-range? (.-order-range? pidy)
                    y-lo (.-order-lo pidy)
                    y-base (long (.-order-base pidy))
                    ^longs y-vals (.-order-vals pidy)
                    last-i (dec ny)]
                (dotimes [i ny]
                  (let [vy (if y-range? (clojure.core/+ y-lo i) (aget y-vals i))
                        not-le-y (if (clojure.core/== i last-i) 0 (clojure.core/- (clojure.core/+ y-base i)))
                        le-x (pid-order-le pidx (-' vy shift))]
                    (emit-int-guarded-2! store g-arr glen not-le-y le-x))))
              (let [x-range? (.-order-range? pidx)
                    x-lo (.-order-lo pidx)
                    x-base (long (.-order-base pidx))
                    ^longs x-vals (.-order-vals pidx)]
                (dotimes [i nx]
                  (let [vx (if x-range? (clojure.core/+ x-lo i) (aget x-vals i))
                        lt-x (if (zero? i) 0 (clojure.core/+ x-base (dec i)))
                        ge-y (pid-order-ge pidy (+' vx shift))]
                    (emit-int-guarded-2! store g-arr glen lt-x ge-y))))))))
      (if (clojure.core/<= (clojure.core/count (:vals py)) (clojure.core/count (:vals px)))
        (doseq [vy (:vals py)]
          (let [vy (long vy)
                le-y (order-le-lit py vy)
                le-x (order-le-lit px (-' vy shift))]
            (pb/emit-clause! ctx (into guard-lits [(lit-not le-y) le-x]))))
        (doseq [vx (:vals px)]
          (let [vx (long vx)
                lt-x (order-lt-lit px vx)
                ge-y (order-ge-lit py (+' vx shift))]
            (pb/emit-clause! ctx (into guard-lits [lt-x ge-y]))))))))

(defn- emit-guarded-order-sum-le!
  "Assert (OR guard-lits (x + y <= bound)) using bounds-consistent order clauses:
   for every vy in dom(y): (OR guard-lits [y < vy] [x <= bound - vy])."
  [ctx guard-lits px py bound]
  (let [[pa pb] (if (clojure.core/<= (clojure.core/count (:vals py)) (clojure.core/count (:vals px)))
                  [px py]
                  [py px])
        ^IntClauseStore store (:store ctx)
        ^IdentityHashMap pids (:plan-ids (:ext ctx))
        ^PlanIds pida (when (and store pids) (.get pids pa))
        ^PlanIds pidb (when (and store pids) (.get pids pb))]
    (if (and pida pidb)
      (let [g-arr (guards->int-array ctx guard-lits)]
        (when-not (identical? g-arr ::tautology)
          (let [^ints g-arr g-arr
                glen (long (alength g-arr))
                nb (clojure.core/inc (.-order-count pidb))
                b-range? (.-order-range? pidb)
                b-lo (.-order-lo pidb)
                b-base (long (.-order-base pidb))
                ^longs b-vals (.-order-vals pidb)]
            (dotimes [i nb]
              (let [vb (if b-range? (clojure.core/+ b-lo i) (aget b-vals i))
                    lt-b (if (zero? i) 0 (clojure.core/+ b-base (dec i)))
                    le-a (pid-order-le pida (-' bound vb))]
                (emit-int-guarded-2! store g-arr glen lt-b le-a))))))
      (doseq [vb (:vals pb)]
        (let [vb (long vb)
              lt-b (order-lt-lit pb vb)
              le-a (order-le-lit pa (-' bound vb))]
          (pb/emit-clause! ctx (into guard-lits [lt-b le-a])))))))

(defn- emit-guarded-order-sum-ge!
  "Assert (OR guard-lits (x + y >= bound)) using bounds-consistent order clauses:
   for every vy in dom(y): (OR guard-lits [y > vy] [x >= bound - vy])."
  [ctx guard-lits px py bound]
  (let [[pa pb] (if (clojure.core/<= (clojure.core/count (:vals py)) (clojure.core/count (:vals px)))
                  [px py]
                  [py px])
        ^IntClauseStore store (:store ctx)
        ^IdentityHashMap pids (:plan-ids (:ext ctx))
        ^PlanIds pida (when (and store pids) (.get pids pa))
        ^PlanIds pidb (when (and store pids) (.get pids pb))]
    (if (and pida pidb)
      (let [g-arr (guards->int-array ctx guard-lits)]
        (when-not (identical? g-arr ::tautology)
          (let [^ints g-arr g-arr
                glen (long (alength g-arr))
                nb (clojure.core/inc (.-order-count pidb))
                b-range? (.-order-range? pidb)
                b-lo (.-order-lo pidb)
                b-base (long (.-order-base pidb))
                ^longs b-vals (.-order-vals pidb)
                last-i (dec nb)]
            (dotimes [i nb]
              (let [vb (if b-range? (clojure.core/+ b-lo i) (aget b-vals i))
                    gt-b (if (clojure.core/== i last-i) 0 (clojure.core/- (clojure.core/+ b-base i)))
                    ge-a (pid-order-ge pida (-' bound vb))]
                (emit-int-guarded-2! store g-arr glen gt-b ge-a))))))
      (doseq [vb (:vals pb)]
        (let [vb (long vb)
              gt-b (order-gt-lit pb vb)
              ge-a (order-ge-lit pa (-' bound vb))]
          (pb/emit-clause! ctx (into guard-lits [gt-b ge-a])))))))

(defn- emit-guarded-order-2var-le!
  "Assert (OR guard-lits (c1*v1 + c2*v2 + k <= 0)) where c1, c2 in {+1, -1}."
  [ctx guard-lits p1 c1 p2 c2 k]
  (cond
    (and (clojure.core/= c1 1) (clojure.core/= c2 -1))
    (emit-guarded-order-le! ctx guard-lits p1 p2 k)

    (and (clojure.core/= c1 -1) (clojure.core/= c2 1))
    (emit-guarded-order-le! ctx guard-lits p2 p1 k)

    (and (clojure.core/= c1 1) (clojure.core/= c2 1))
    (emit-guarded-order-sum-le! ctx guard-lits p1 p2 (-' k))

    :else
    (emit-guarded-order-sum-ge! ctx guard-lits p1 p2 k)))

(defn- term-min-max
  "Return [min-val max-val] of (c * var) where c in {+1, -1}."
  [plan c]
  (let [lo (dom-min (:dom plan))
        hi (dom-max (:dom plan))]
    (if (pos? c) [lo hi] [(-' hi) (-' lo)])))

(defn- normalize-unit-order-terms
  "If lin (with op in #{:< :<= :> :>= :=}) has exactly `arity` order-encoded variables
   with unit coefficients (+1 / -1) and no bool-terms, return:
     {:terms [[plan coeff] ...] :k offset :norm-op (:<= or :=)}
   representing sum_i(coeff_i * v_i) + k <norm-op> 0. Otherwise nil."
  [plans lin op arity]
  (b/cond
    (not (and (contains? #{:< :<= :> :>= :=} op)
              (empty? (:bool-terms lin))
              (clojure.core/= (clojure.core/count (:var-coeffs lin)) arity)))
    nil
    :let [raw (mapv (fn [[v c]] [(get plans v) c]) (:var-coeffs lin))]
    (not (every? (fn [[p c]]
                   (and p
                        (contains? (:encodings p) :order)
                        (or (clojure.core/= c 1) (clojure.core/= c -1))))
                 raw))
    nil
    :let [off (:offset lin)]
    (case op
      :<= {:terms raw :k off :norm-op :<=}
      :<  {:terms raw :k (inc' off) :norm-op :<=}
      :>= {:terms (mapv (fn [[p c]] [p (clojure.core/- c)]) raw) :k (-' off) :norm-op :<=}
      :>  {:terms (mapv (fn [[p c]] [p (clojure.core/- c)]) raw) :k (inc' (-' off)) :norm-op :<=}
      :=  {:terms raw :k off :norm-op :=})))

(defn- try-two-order-vars-post!
  "Fast path for top-level unit 2-variable linear constraints on order-encoded vars
   (x - y <= k, x + y <= k, x + y >= k, and =). Emits pure binary clauses with
   bounds consistency (0 PB constraints). Returns true if handled."
  [ctx lin op]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)]
    :when-let [{:keys [terms k norm-op]} (normalize-unit-order-terms plans lin op 2)]
    :let [[[p1 c1] [p2 c2]] terms]
    :do (if (clojure.core/= norm-op :=)
          (do
            (emit-guarded-order-2var-le! ctx [] p1 c1 p2 c2 k)
            (emit-guarded-order-2var-le! ctx [] p1 (clojure.core/- c1) p2 (clojure.core/- c2) (-' k)))
          (emit-guarded-order-2var-le! ctx [] p1 c1 p2 c2 k))
    true))

(defn- try-two-order-vars-reify!
  "Fast path for reifying unit 2-variable linear inequalities on order-encoded vars
   (x - y <= k, x + y <= k, x + y >= k) under polarity. Uses pure ternary clauses
   (0 PB constraints). Returns literal or nil if not applicable."
  [ctx lin op polarity]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)]
    :when-let [{:keys [terms k norm-op]} (normalize-unit-order-terms plans lin op 2)]
    (not (clojure.core/= norm-op :<=)) nil
    :let [[[p1 c1] [p2 c2]] terms
          [lo1 hi1] (term-min-max p1 c1)
          [lo2 hi2] (term-min-max p2 c2)
          min-lhs (+' lo1 lo2 k)
          max-lhs (+' hi1 hi2 k)]
    (clojure.core/<= max-lhs 0) true
    (clojure.core/> min-lhs 0) false
    :let [r (pb/fresh-aux! ctx)]
    ;; Forward: r => (c1*v1 + c2*v2 + k <= 0)
    :do (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
          (emit-guarded-order-2var-le! ctx [(sat/! r)] p1 c1 p2 c2 k))
    ;; Reverse: (!r) => (-c1*v1 - c2*v2 + (1 - k) <= 0)
    :do (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
          (emit-guarded-order-2var-le! ctx [r] p1 (clojure.core/- c1) p2 (clojure.core/- c2) (-' 1 k)))
    r))

(def ^:private order-3var-split-limit 16)
(def ^:private order-3var-clause-limit 160)

(defn- emit-guarded-order-3var-le!
  "Assert (OR guard-lits (c0*v0 + c1*v1 + c2*v2 + k <= 0)) by monotone order-splitting
   on the smallest-domain variable p0 and delegating to emit-guarded-order-2var-le!."
  [ctx guard-lits p0 c0 p1 c1 p2 c2 k]
  (let [[lo1 hi1] (term-min-max p1 c1)
        [lo2 hi2] (term-min-max p2 c2)
        min12 (+' lo1 lo2)
        max12 (+' hi1 hi2)]
    (doseq [v0 (:vals p0)]
      (let [v0 (long v0)
            g-lit (if (pos? c0) (order-lt-lit p0 v0) (order-gt-lit p0 v0))
            k' (if (pos? c0) (+' k v0) (-' k v0))]
        (when-not (or (true? g-lit) (clojure.core/<= (+' max12 k') 0))
          (let [guards (if (false? g-lit) guard-lits (conj guard-lits g-lit))]
            (if (clojure.core/> (+' min12 k') 0)
              (pb/emit-clause! ctx guards)
              (emit-guarded-order-2var-le! ctx guards p1 c1 p2 c2 k'))))))))

(defn- extract-small-three-order-terms
  "Return {:terms [[p0 c0] [p1 c1] [p2 c2]] :k k :norm-op norm-op} sorted by domain
   size ascending if within the 3-variable pure-SAT clause budget, else nil."
  [plans lin op]
  (b/cond
    :when-let [{:keys [terms k norm-op]} (normalize-unit-order-terms plans lin op 3)]
    :let [sorted (vec (sort-by (fn [[p _]] (clojure.core/count (:vals p))) terms))
          sz0 (clojure.core/count (:vals (first (clojure.core/nth sorted 0))))
          sz1 (clojure.core/count (:vals (first (clojure.core/nth sorted 1))))
          mult (if (clojure.core/= norm-op :=) 2 1)]
    (and (clojure.core/<= sz0 order-3var-split-limit)
         (clojure.core/<= (*' mult sz0 sz1) order-3var-clause-limit))
    {:terms sorted :k k :norm-op norm-op}))

(defn- try-three-order-vars-post!
  "Fast path for top-level unit 3-variable linear constraints on small-domain order-encoded
   vars (e.g., x + w <= y in variable-size diffn/disjunctive). Pure CNF, 0 PB constraints."
  [ctx lin op]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)]
    :when-let [{:keys [terms k norm-op]} (extract-small-three-order-terms plans lin op)]
    :let [[[p0 c0] [p1 c1] [p2 c2]] terms]
    :do (if (clojure.core/= norm-op :=)
          (do
            (emit-guarded-order-3var-le! ctx [] p0 c0 p1 c1 p2 c2 k)
            (emit-guarded-order-3var-le! ctx [] p0 (clojure.core/- c0) p1 (clojure.core/- c1) p2 (clojure.core/- c2) (-' k)))
          (emit-guarded-order-3var-le! ctx [] p0 c0 p1 c1 p2 c2 k))
    true))

(defn- try-three-order-vars-reify!
  "Fast path for reifying unit 3-variable linear inequalities on small-domain order-encoded
   vars (e.g., x_i + dx_i <= x_j inside diffn/disjunctive). Pure CNF, 0 PB constraints."
  [ctx lin op polarity]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)]
    :when-let [{:keys [terms k norm-op]} (extract-small-three-order-terms plans lin op)]
    (not (clojure.core/= norm-op :<=)) nil
    :let [[[p0 c0] [p1 c1] [p2 c2]] terms
          [lo0 hi0] (term-min-max p0 c0)
          [lo1 hi1] (term-min-max p1 c1)
          [lo2 hi2] (term-min-max p2 c2)
          min-lhs (+' lo0 lo1 lo2 k)
          max-lhs (+' hi0 hi1 hi2 k)]
    (clojure.core/<= max-lhs 0) true
    (clojure.core/> min-lhs 0) false
    :let [r (pb/fresh-aux! ctx)]
    ;; Forward: r => (c0*v0 + c1*v1 + c2*v2 + k <= 0)
    :do (when (or (clojure.core/= polarity :pos) (clojure.core/= polarity :both))
          (emit-guarded-order-3var-le! ctx [(sat/! r)] p0 c0 p1 c1 p2 c2 k))
    ;; Reverse: (!r) => (-c0*v0 - c1*v1 - c2*v2 + (1 - k) <= 0)
    :do (when (or (clojure.core/= polarity :neg) (clojure.core/= polarity :both))
          (emit-guarded-order-3var-le! ctx [r] p0 (clojure.core/- c0) p1 (clojure.core/- c1) p2 (clojure.core/- c2) (-' 1 k)))
    r))

(defn- binary-var-bits
  "Return LSB-first vector of BitLit symbolic literals for a binary-encoded FD variable plan."
  [plan]
  (let [v (:var plan)
        nbits (long (:nbits plan))]
    (mapv (fn [j] (->BitLit v j)) (range nbits))))

(defn- binary-unary-ineq-lit!
  "Build a pure-CNF literal/boolean for (c * v + off <op> 0) on a binary-encoded var v
   where op is one of :<, :<=, :>, :>=. Zero PB constraints."
  [ctx plan c off op]
  (let [[c rhs op] (if (pos? c)
                     [c (-' off) op]
                     [(-' c) off (case op
                                   :< :>, :<= :>=, :> :<, :>= :<=)])
        lo (long (:lo plan))
        hi (long (:hi plan))
        nbits (long (:nbits plan))]
    (case op
      (:<= :<)
      (let [target (if (clojure.core/= op :<=)
                     (floor-div rhs c)
                     (floor-div (dec' rhs) c))]
        (cond
          (clojure.core/< target lo) false
          (clojure.core/>= target hi) true
          :else
          ;; u_v <= (target - lo)  <=>  u_v < (target - lo + 1)
          (let [bound (inc' (-' target lo))]
            (bv/ult-bits! ctx (binary-var-bits plan) (bv/int->bits bound nbits)))))

      (:>= :>)
      (let [target (if (clojure.core/= op :>=)
                     (ceil-div rhs c)
                     (ceil-div (inc' rhs) c))]
        (cond
          (clojure.core/<= target lo) true
          (clojure.core/> target hi) false
          :else
          ;; u_v >= (target - lo)  <=>  !(u_v < (target - lo))
          (let [bound (-' target lo)]
            (bv/lit-not (bv/ult-bits! ctx (binary-var-bits plan) (bv/int->bits bound nbits)))))))))

(defn- extract-small-binary-linear
  "If lin represents a unit-coefficient (+/-1) linear relation over 2 or 3 binary-encoded
   variables (e.g. x - y + c, x + y + c, x + y - z + c) with no bool terms,
   return {:pos [plans...] :neg [plans...] :off off :op op}. Otherwise nil."
  [plans lin op]
  (b/cond
    (not (and (empty? (:bool-terms lin))
              (clojure.core/<= 2 (clojure.core/count (:var-coeffs lin)) 3)))
    nil
    :let [vcs (seq (:var-coeffs lin))]
    (not (every? (fn [[v c]]
                   (and (or (clojure.core/= c 1) (clojure.core/= c -1))
                        (clojure.core/= (:primary (get plans v)) :binary)))
                 vcs))
    nil
    :let [pos-ps (into [] (keep (fn [[v c]] (when (clojure.core/= c 1) (get plans v)))) vcs)
          neg-ps (into [] (keep (fn [[v c]] (when (clojure.core/= c -1) (get plans v)))) vcs)]
    {:pos pos-ps :neg neg-ps :off (:offset lin) :op op}))

(defn- sum-bitvectors!
  "Sum zero or more LSB-first unsigned bit vectors via ripple-carry adders."
  [ctx bvs]
  (case (clojure.core/count bvs)
    0 [false]
    1 (first bvs)
    (reduce (fn [acc bv] (bv/add-unsigned-bits! ctx acc bv))
            (first bvs)
            (rest bvs))))

(defn- binary-linear-bits!
  "Prepare [lhs-bits rhs-bits] for comparing sum(pos) + off <op> sum(neg) on binary plans.
   Returns :true / :false for trivial bound outcomes, or [lhs-bits rhs-bits]."
  [ctx {:keys [pos neg off op]}]
  (let [min-lhs (reduce +' off (map #(long (:lo %)) pos))
        max-lhs (reduce +' off (map #(long (:hi %)) pos))
        min-rhs (reduce +' 0 (map #(long (:lo %)) neg))
        max-rhs (reduce +' 0 (map #(long (:hi %)) neg))]
    (cond
      (and (clojure.core/= op :<)  (clojure.core/< max-lhs min-rhs)) :true
      (and (clojure.core/= op :<)  (clojure.core/>= min-lhs max-rhs)) :false
      (and (clojure.core/= op :<=) (clojure.core/<= max-lhs min-rhs)) :true
      (and (clojure.core/= op :<=) (clojure.core/> min-lhs max-rhs)) :false
      (and (clojure.core/= op :>)  (clojure.core/> min-lhs max-rhs)) :true
      (and (clojure.core/= op :>)  (clojure.core/<= max-lhs min-rhs)) :false
      (and (clojure.core/= op :>=) (clojure.core/>= min-lhs max-rhs)) :true
      (and (clojure.core/= op :>=) (clojure.core/< max-lhs min-rhs)) :false
      (and (clojure.core/= op :=)  (or (clojure.core/< max-lhs min-rhs) (clojure.core/> min-lhs max-rhs))) :false
      (and (clojure.core/= op :!=) (or (clojure.core/< max-lhs min-rhs) (clojure.core/> min-lhs max-rhs))) :true
      :else
      (let [delta (-' min-lhs min-rhs)
            lhs-bvs (cond-> (mapv binary-var-bits pos)
                      (pos? delta) (conj (bv/int->bits delta (max 1 (pb/bit-length delta)))))
            rhs-bvs (cond-> (mapv binary-var-bits neg)
                      (neg? delta) (conj (bv/int->bits (-' delta) (max 1 (pb/bit-length (-' delta))))))]
        [(sum-bitvectors! ctx lhs-bvs) (sum-bitvectors! ctx rhs-bvs)]))))

(defn- try-two-binary-vars-post!
  "Pure-CNF bit-vector fast path for top-level unit-coefficient relations over 2-3 binary-encoded vars
   (x - y + c, x + y + c, x + y - z + c). Zero PB constraints. Returns true if handled."
  [ctx lin op]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)]
    :when-let [spec (extract-small-binary-linear plans lin op)]
    :let [res (binary-linear-bits! ctx spec)]
    (clojure.core/= res :true) true
    (clojure.core/= res :false) (do (pb/ctx-unsat! ctx) true)
    :let [[lhs-bits rhs-bits] res]
    :do (case op
          :=  (pb/post-formula (bv/eq-bits! lhs-bits rhs-bits) ctx :pos)
          :!= (pb/post-formula (bv/eq-bits! lhs-bits rhs-bits) ctx :neg)
          :<  (pb/post-formula (bv/ult-bits! ctx lhs-bits rhs-bits) ctx :pos)
          :<= (pb/post-formula (bv/lit-not (bv/ult-bits! ctx rhs-bits lhs-bits)) ctx :pos)
          :>  (pb/post-formula (bv/ult-bits! ctx rhs-bits lhs-bits) ctx :pos)
          :>= (pb/post-formula (bv/lit-not (bv/ult-bits! ctx lhs-bits rhs-bits)) ctx :pos))
    true))

(defn- try-two-binary-vars-reify!
  "Pure-CNF bit-vector fast path for reifying unit-coefficient relations over 2-3 binary-encoded vars.
   Zero PB constraints. Returns literal/boolean or nil if not applicable."
  [ctx lin op polarity]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)]
    :when-let [spec (extract-small-binary-linear plans lin op)]
    :let [res (binary-linear-bits! ctx spec)]
    (clojure.core/= res :true) true
    (clojure.core/= res :false) false
    :let [[lhs-bits rhs-bits] res]
    (case op
      :=  (pb/reify-formula (bv/eq-bits! lhs-bits rhs-bits) ctx polarity)
      :!= (bv/lit-not (pb/reify-formula (bv/eq-bits! lhs-bits rhs-bits) ctx (pb/flip-polarity polarity)))
      :<  (bv/ult-bits! ctx lhs-bits rhs-bits)
      :<= (bv/lit-not (bv/ult-bits! ctx rhs-bits lhs-bits))
      :>  (bv/ult-bits! ctx rhs-bits lhs-bits)
      :>= (bv/lit-not (bv/ult-bits! ctx lhs-bits rhs-bits)))))

(defn- balanced-bool-sum-bits!
  "Sum a collection of Boolean symbolic literals into an exact LSB-first unsigned bit vector
   via a balanced binary adder tree (O(m) adders, 0 PB constraints)."
  [ctx lits]
  (let [bits (into [] (remove false?) lits)]
    (cond
      (empty? bits) [false]
      (clojure.core/= (clojure.core/count bits) 1) [(first bits)]
      :else
      (loop [vecs (mapv vector bits)]
        (if (clojure.core/= (clojure.core/count vecs) 1)
          (first vecs)
          (let [next-vecs
                (loop [i 0 acc (transient [])]
                  (cond
                    (clojure.core/>= i (clojure.core/count vecs)) (persistent! acc)
                    (clojure.core/= i (dec (clojure.core/count vecs))) (persistent! (conj! acc (clojure.core/nth vecs i)))
                    :else (recur (clojure.core/+ i 2)
                                 (conj! acc (bv/add-unsigned-bits! ctx
                                                                   (clojure.core/nth vecs i)
                                                                   (clojure.core/nth vecs (inc i)))))))]
            (recur next-vecs)))))))

(defn- totalizer-merge!
  "Merge two unary-sorted bit vectors xs, ys (xs[k] <=> count >= k+1) up to cap `ub`.
   Polarity :up emits upward clauses (for <=), :down emits downward clauses (for >=), :both emits both."
  [ctx xs ys ub dir]
  (let [ub (long ub)
        nx (clojure.core/count xs)
        ny (clojure.core/count ys)
        nz (min ub (clojure.core/+ nx ny))]
    (if (zero? nz)
      []
      (let [zs (vec (repeatedly nz #(pb/fresh-aux! ctx)))]
        (when (or (clojure.core/= dir :up) (clojure.core/= dir :both))
          (dotimes [a (inc nx)]
            (dotimes [b (inc ny)]
              (let [s (clojure.core/+ a b)]
                (when (and (pos? s) (clojure.core/<= s nz))
                  (let [cl (cond-> [(clojure.core/nth zs (dec s))]
                             (pos? a) (conj (lit-not (clojure.core/nth xs (dec a))))
                             (pos? b) (conj (lit-not (clojure.core/nth ys (dec b)))))]
                    (pb/emit-clause! ctx cl)))))))
        (when (or (clojure.core/= dir :down) (clojure.core/= dir :both))
          (dotimes [a (inc nx)]
            (dotimes [b (inc ny)]
              (let [s (clojure.core/+ a b)]
                (when (clojure.core/< s nz)
                  (let [cl (cond-> [(lit-not (clojure.core/nth zs s))]
                             (clojure.core/< a nx) (conj (clojure.core/nth xs a))
                             (clojure.core/< b ny) (conj (clojure.core/nth ys b)))]
                    (pb/emit-clause! ctx cl)))))))
        zs))))

(defn- build-totalizer!
  "Build a balanced totalizer tree over Boolean literals `lits`, capped at `ub`.
   Returns vector `zs` where zs[k] <=> (sum(lits) >= k+1)."
  [ctx lits ^long ub dir]
  (let [clean (into [] (remove false?) lits)]
    (cond
      (or (empty? clean) (clojure.core/<= ub 0)) []
      (clojure.core/= (clojure.core/count clean) 1) [(first clean)]
      :else
      (loop [nodes (mapv vector clean)]
        (if (clojure.core/= (clojure.core/count nodes) 1)
          (first nodes)
          (let [next-nodes
                (loop [i 0 acc (transient [])]
                  (cond
                    (clojure.core/>= i (clojure.core/count nodes)) (persistent! acc)
                    (clojure.core/= i (dec (clojure.core/count nodes))) (persistent! (conj! acc (clojure.core/nth nodes i)))
                    :else (recur (clojure.core/+ i 2)
                                 (conj! acc (totalizer-merge! ctx
                                                              (clojure.core/nth nodes i)
                                                              (clojure.core/nth nodes (inc i))
                                                              ub
                                                              dir)))))]
            (recur next-nodes)))))))

(defn- try-bool-sum-vs-var-post!
  "Pure-CNF fast path for top-level (sum(unit-bools) + off <op> v) where v is a single FD var
   (e.g. fd/count, fd/gcc, fd/nvalue). Uses a balanced binary adder tree for :binary v
   and a GAC totalizer for :order/:direct v. Zero PB constraints. Returns true if handled."
  [ctx lin op]
  (b/cond
    :let [vc (:var-coeffs lin)
          bt (:bool-terms lin)]
    (not (and (clojure.core/= (clojure.core/count vc) 1)
              (seq bt)
              (contains? #{:= :< :<= :> :>=} op)))
    false
    :let [[[v c]] (seq vc)]
    (not (or (clojure.core/= c 1) (clojure.core/= c -1)))
    false
    (not (every? (fn [[w _]] (or (clojure.core/= w 1) (clojure.core/= w -1))) bt))
    false
    :let [{:keys [plans]} (fd-ctx ctx)
          plan (get plans v)]
    (clojure.core/= (:primary plan) :const)
    false
    ;; Normalize to: sum(b_i) + shift <norm-op> v
    ;; Original: sum(w_i * b_i) + c * v + off <op> 0
    ;; If c = -1: sum(w_i * b_i) + off <op> v
    ;; If c = +1: sum(-w_i * b_i) - off <flip(op)> v
    :let [[norm-bt norm-off norm-op]
          (if (clojure.core/= c -1)
            [bt (:offset lin) op]
            [(mapv (fn [[w be]] [(-' w) be]) bt) (-' (:offset lin)) (case op := :=, :< :>, :<= :>=, :> :<, :>= :<=)])
          ;; Reify bool terms with appropriate polarity; normalize -b to (!b) - 1
          ;; For sum(w_i * b_i) + off <= v: positive b_i must not undercount (b_i => l, i.e. :neg);
          ;; negative -b_i must not over-subtract (l => b_i, i.e. :pos). Reverse for >= / >.
          reify-pol (fn [w]
                      (case norm-op
                        := :both
                        (:<= :<) (if (pos? w) :neg :pos)
                        (:>= :>) (if (pos? w) :pos :neg)))
          [blits shift]
          (reduce (fn [[ls sh] [w be]]
                    (let [l (pb/reify-formula be ctx (reify-pol w))]
                      (if (pos? w)
                        (cond
                          (true? l)  [ls (inc' sh)]
                          (false? l) [ls sh]
                          :else      [(conj ls l) sh])
                        ;; -l = (!l) - 1
                        (cond
                          (true? l)  [ls (dec' sh)]
                          (false? l) [ls sh]
                          :else      [(conj ls (sat/negate l)) (dec' sh)]))))
                  [[] norm-off]
                  norm-bt)
          m (clojure.core/count blits)]
    (zero? m)
    (do
      ;; All booleans resolved to constants -> post (shift <norm-op> v)
      (pb/post-formula (->FDRel norm-op shift v) ctx :pos)
      true)

    ;; Path 1: :binary v -> balanced binary adder tree (O(m) CNF, 0 PB!)
    (clojure.core/= (:primary plan) :binary)
    (let [lo (long (:lo plan))
          hi (long (:hi plan))
          min-lhs shift
          max-lhs (+' shift m)]
      (cond
        (and (clojure.core/= norm-op :<)  (clojure.core/< max-lhs lo)) true
        (and (clojure.core/= norm-op :<)  (clojure.core/>= min-lhs hi)) (do (pb/ctx-unsat! ctx) true)
        (and (clojure.core/= norm-op :<=) (clojure.core/<= max-lhs lo)) true
        (and (clojure.core/= norm-op :<=) (clojure.core/> min-lhs hi)) (do (pb/ctx-unsat! ctx) true)
        (and (clojure.core/= norm-op :>)  (clojure.core/> min-lhs hi)) true
        (and (clojure.core/= norm-op :>)  (clojure.core/<= max-lhs lo)) (do (pb/ctx-unsat! ctx) true)
        (and (clojure.core/= norm-op :>=) (clojure.core/>= min-lhs hi)) true
        (and (clojure.core/= norm-op :>=) (clojure.core/< max-lhs lo)) (do (pb/ctx-unsat! ctx) true)
        (and (clojure.core/= norm-op :=)  (or (clojure.core/< max-lhs lo) (clojure.core/> min-lhs hi))) (do (pb/ctx-unsat! ctx) true)
        :else
        (let [sum-bits (balanced-bool-sum-bits! ctx blits)
              v-bits (binary-var-bits plan)
              delta (-' shift lo)
              lhs-bits (if (pos? delta)
                         (bv/add-unsigned-bits! ctx sum-bits (bv/int->bits delta (max 1 (pb/bit-length delta))))
                         sum-bits)
              rhs-bits (if (neg? delta)
                         (let [pd (-' delta)]
                           (bv/add-unsigned-bits! ctx v-bits (bv/int->bits pd (max 1 (pb/bit-length pd)))))
                         v-bits)]
          (case norm-op
            :=  (pb/post-formula (bv/eq-bits! lhs-bits rhs-bits) ctx :pos)
            :<  (pb/post-formula (bv/ult-bits! ctx lhs-bits rhs-bits) ctx :pos)
            :<= (pb/post-formula (bv/lit-not (bv/ult-bits! ctx rhs-bits lhs-bits)) ctx :pos)
            :>  (pb/post-formula (bv/ult-bits! ctx rhs-bits lhs-bits) ctx :pos)
            :>= (pb/post-formula (bv/lit-not (bv/ult-bits! ctx lhs-bits rhs-bits)) ctx :pos))
          true)))

    ;; Path 2: :order or :direct v -> bounded GAC totalizer when compact (0 PB!)
    :let [hi (dom-max (:dom plan))
          ub (long (min m (max 0 (inc' (-' hi shift)))))]
    (clojure.core/> (clojure.core/* m (max 1 ub)) 4096)
    false

    :let [dir (case norm-op := :both, (:<= :<) :up, (:>= :>) :down)
          zs (build-totalizer! ctx blits ub dir)
          nz (clojure.core/count zs)
          ;; sum_ge(t) <=> (sum(blits) >= t)
          sum-ge (fn [t]
                   (cond
                     (clojure.core/<= t 0) true
                     (clojure.core/> t m) false
                     (clojure.core/<= t nz) (clojure.core/nth zs (dec (long t)))
                     :else (throw (ex-info "Totalizer bound exceeded" {:t t :nz nz :m m}))))]
    (contains? (:encodings plan) :order)
    (do
      (doseq [val (:vals plan)]
        (let [val (long val)
              t (-' val shift)]
          ;; sum <= val - shift (or <)
          (when (or (clojure.core/= norm-op :=) (clojure.core/= norm-op :<=) (clojure.core/= norm-op :<))
            (let [le-v (order-le-lit plan val)
                  forbid-t (if (clojure.core/= norm-op :<) t (inc' t))]
              (when (clojure.core/<= forbid-t m)
                (pb/emit-clause! ctx [(lit-not le-v) (lit-not (sum-ge forbid-t))]))))
          ;; sum >= val - shift (or >)
          (when (or (clojure.core/= norm-op :=) (clojure.core/= norm-op :>=) (clojure.core/= norm-op :>))
            (let [ge-v (order-ge-lit plan val)
                  need-t (if (clojure.core/= norm-op :>) (inc' t) t)]
              (when (pos? need-t)
                (pb/emit-clause! ctx [(lit-not ge-v) (sum-ge need-t)]))))))
      true)

    (contains? (:encodings plan) :direct)
    (do
      (doseq [val (:vals plan)]
        (let [val (long val)
              dl (direct-eq-lit plan val)
              t (-' val shift)]
          (when (or (clojure.core/= norm-op :=) (clojure.core/= norm-op :<=) (clojure.core/= norm-op :<))
            (let [forbid-t (if (clojure.core/= norm-op :<) t (inc' t))]
              (when (clojure.core/<= forbid-t m)
                (pb/emit-clause! ctx [(lit-not dl) (lit-not (sum-ge forbid-t))]))))
          (when (or (clojure.core/= norm-op :=) (clojure.core/= norm-op :>=) (clojure.core/= norm-op :>))
            (let [need-t (if (clojure.core/= norm-op :>) (inc' t) t)]
              (when (pos? need-t)
                (pb/emit-clause! ctx [(lit-not dl) (sum-ge need-t)]))))))
      true)

    :else false))

(defn- post-fd-rel! [rel ctx polarity]
  (b/cond
    :let [{:keys [domains plans]} (fd-ctx ctx)
          op (if (clojure.core/= polarity :pos) (:op rel) (flip-rel-op (:op rel)))
          lin (flatten-linear-expr (->FDSub (:lhs rel) [(:rhs rel)]) domains)
          vc (:var-coeffs lin)
          bt (:bool-terms lin)]
    ;; Pure constant
    (and (empty? vc) (empty? bt))
    (when-not (rel-eval-const (:offset lin) op)
      (pb/ctx-unsat! ctx))

    ;; Single var, no bool terms
    (and (clojure.core/= (clojure.core/count vc) 1) (empty? bt))
    (b/cond
      :let [[v c] (first vc)
            plan (get plans v)]
      (clojure.core/= (:primary plan) :const)
      (when-not (rel-eval-const (+' (*' c (dom-min (:dom plan))) (:offset lin)) op)
        (pb/ctx-unsat! ctx))

      (and (contains? (:encodings plan) :order)
           (contains? #{:< :<= :> :>=} op))
      (pb/post-formula (order-unary-formula plan c (:offset lin) op) ctx :pos)

      (contains? (:encodings plan) :direct)
      (pb/post-formula (direct-unary-formula plan c (:offset lin) op) ctx :pos)

      (contains? (:encodings plan) :order)
      (pb/post-formula (order-unary-formula plan c (:offset lin) op) ctx :pos)

      (or (clojure.core/= op :=) (clojure.core/= op :!=))
      (pb/post-formula (binary-unary-eq-formula plan c (:offset lin) op) ctx :pos)

      (clojure.core/= (:primary plan) :binary)
      (pb/post-formula (binary-unary-ineq-lit! ctx plan c (:offset lin) op) ctx :pos)

      :let [{:keys [terms offset]} (linear->pb-terms ctx lin op :pos)]
      (pb/post-formula (rel->pb-constraint terms offset op) ctx :pos))

    ;; Two direct vars equality/disequality fast path
    (try-two-direct-vars-post! ctx lin op) nil

    ;; Two order vars inequality/equality fast path (0 PB constraints, bounds consistent!)
    (try-two-order-vars-post! ctx lin op) nil

    ;; Three small-domain order vars inequality/equality fast path (0 PB constraints!)
    (try-three-order-vars-post! ctx lin op) nil

    ;; Two binary vars inequality/equality fast path (pure CNF bit-vector circuits, 0 PB!)
    (try-two-binary-vars-post! ctx lin op) nil

    ;; Unit Boolean sum vs single FD var fast path (adder tree / totalizer, 0 PB!)
    (try-bool-sum-vs-var-post! ctx lin op) nil

    ;; General linear PB constraint
    :let [{:keys [terms offset]} (linear->pb-terms ctx lin op :pos)]
    (pb/post-formula (rel->pb-constraint terms offset op) ctx :pos)))

(defn- try-fast-unary-rel-lit
  "Zero-allocation fast path for simple (var <op> int) or (int <op> var) relations
   when `var` is :const, :direct (for = / !=), or :order (for < / <= / > / >=).
   Returns a symbolic literal / boolean, or ::miss if not handled."
  [plans op lhs rhs]
  (let [[plan k eff-op]
        (cond
          (integer? rhs) (when-let [p (get plans lhs)] [p rhs op])
          (integer? lhs) (when-let [p (get plans rhs)] [p lhs (swap-rel-op op)])
          :else nil)]
    (if (nil? plan)
      ::miss
      (let [encs (:encodings plan)]
        (cond
          (clojure.core/= (:primary plan) :const)
          (rel-eval-const (-' (dom-min (:dom plan)) k) eff-op)

          (and (or (clojure.core/= eff-op :=) (clojure.core/= eff-op :!=))
               (contains? encs :direct))
          (let [l (direct-eq-lit plan k)]
            (if (clojure.core/= eff-op :=) l (lit-not l)))

          (and (contains? encs :order)
               (or (clojure.core/= eff-op :<=) (clojure.core/= eff-op :<)
                   (clojure.core/= eff-op :>=) (clojure.core/= eff-op :>)))
          (case eff-op
            :<= (order-le-lit plan k)
            :<  (order-lt-lit plan k)
            :>= (order-ge-lit plan k)
            :>  (order-gt-lit plan k))

          :else ::miss)))))

(defn- reify-fd-rel! [rel ctx polarity]
  (let [{:keys [domains plans]} (fd-ctx ctx)
        op (:op rel)
        fast (try-fast-unary-rel-lit plans op (:lhs rel) (:rhs rel))]
    (if-not (identical? fast ::miss)
      fast
      (b/cond
        :let [lin (flatten-linear-expr (->FDSub (:lhs rel) [(:rhs rel)]) domains)
              vc (:var-coeffs lin)
              bt (:bool-terms lin)]
    ;; Pure constant
    (and (empty? vc) (empty? bt))
    (rel-eval-const (:offset lin) op)

    ;; Single var, no bool terms
    (and (clojure.core/= (clojure.core/count vc) 1) (empty? bt))
    (b/cond
      :let [[v c] (first vc)
            plan (get plans v)]
      (clojure.core/= (:primary plan) :const)
      (rel-eval-const (+' (*' c (dom-min (:dom plan))) (:offset lin)) op)

      (and (contains? (:encodings plan) :order)
           (contains? #{:< :<= :> :>=} op))
      (pb/reify-formula (order-unary-formula plan c (:offset lin) op) ctx polarity)

      (contains? (:encodings plan) :direct)
      (pb/reify-formula (direct-unary-formula plan c (:offset lin) op) ctx polarity)

      (contains? (:encodings plan) :order)
      (pb/reify-formula (order-unary-formula plan c (:offset lin) op) ctx polarity)

      (or (clojure.core/= op :=) (clojure.core/= op :!=))
      (pb/reify-formula (binary-unary-eq-formula plan c (:offset lin) op) ctx polarity)

      (clojure.core/= (:primary plan) :binary)
      (binary-unary-ineq-lit! ctx plan c (:offset lin) op)

      :let [{:keys [terms offset]} (linear->pb-terms ctx lin op polarity)]
      (pb/reify-formula (rel->pb-constraint terms offset op) ctx polarity))

    ;; Two direct vars equality/disequality fast path (0 PB constraints!)
    :let [direct-reified (try-two-direct-vars-reify! ctx lin op polarity)]
    (some? direct-reified) direct-reified

    ;; Two order vars inequality fast path (0 PB constraints!)
    :let [order-reified (try-two-order-vars-reify! ctx lin op polarity)]
    (some? order-reified) order-reified

    ;; Three small-domain order vars inequality fast path (0 PB constraints!)
    :let [order3-reified (try-three-order-vars-reify! ctx lin op polarity)]
    (some? order3-reified) order3-reified

    ;; Two binary vars inequality/equality fast path (pure CNF bit-vector circuits, 0 PB!)
    :let [bin-reified (try-two-binary-vars-reify! ctx lin op polarity)]
    (some? bin-reified) bin-reified

    ;; General linear PB constraint
    :let [{:keys [terms offset]} (linear->pb-terms ctx lin op polarity)]
    (pb/reify-formula (rel->pb-constraint terms offset op) ctx polarity)))))

;; Lowering helpers for Phase 1 Global Constraints

(defn- classify-alldiff-item
  "Classify an expression inside all-different as:
   {:kind :const :val n}
   {:kind :affine :var v :shift n :plan plan}
   or {:kind :expr :expr e}."
  [expr domains plans]
  (b/cond
    :let [lin (flatten-linear-expr expr domains)
          vc (:var-coeffs lin)
          bt (:bool-terms lin)]
    (and (empty? vc) (empty? bt))
    {:kind :const :val (pb/->num (:offset lin))}

    (not (and (clojure.core/= (clojure.core/count vc) 1) (empty? bt)))
    {:kind :expr :expr expr}

    :let [[v c] (first vc)
          plan (get plans v)]
    (clojure.core/= (:primary plan) :const)
    {:kind :const :val (pb/->num (+' (*' c (dom-min (:dom plan))) (:offset lin)))}

    (clojure.core/= c 1)
    {:kind :affine :var v :shift (pb/->num (:offset lin)) :plan plan}

    {:kind :expr :expr expr}))

(defn- canonical-linear-key
  "Canonical equivalence key for a linear FD expression after folding :const-planned vars
   and combining identical bool-term expressions."
  [expr domains plans]
  (let [lin (flatten-linear-expr expr domains)
        [vc off]
        (reduce (fn [[m o] [v c]]
                  (let [plan (get plans v)]
                    (if (clojure.core/= (:primary plan) :const)
                      [m (+' o (*' c (dom-min (:dom plan))))]
                      [(assoc m v c) o])))
                [{} (:offset lin)]
                (:var-coeffs lin))
        bc (reduce (fn [m [c be]]
                     (let [nxt (+' (get m be 0) c)]
                       (if (zero? nxt) (dissoc m be) (assoc m be nxt))))
                   {}
                   (:bool-terms lin))]
    [vc bc (pb/->num off)]))

(defn- post-all-different! [^FDAllDifferent c ctx]
  (b/cond
    :let [{:keys [domains plans]} (fd-ctx ctx)
          except-zero? (:except-zero? c)
          raw-exprs (:exprs c)]
    (clojure.core/< (clojure.core/count raw-exprs) 2) nil
    :let [keyed (mapv (fn [e] {:expr e :key (canonical-linear-key e domains plans)}) raw-exprs)
          freqs (frequencies (map :key keyed))
          dup-keys (into #{} (keep (fn [[k cnt]] (when (clojure.core/> cnt 1) k))) freqs)]
    (and (not except-zero?) (seq dup-keys))
    (pb/ctx-unsat! ctx)

    ;; In all-different-except-0, every repeated equivalence class must equal 0 and can then be dropped
    :do (when (and except-zero? (seq dup-keys))
          (let [seen (volatile! #{})]
            (doseq [{:keys [expr key]} keyed]
              (when (and (contains? dup-keys key) (not (contains? @seen key)))
                (vswap! seen conj key)
                (let [[vc bc off] key]
                  (if (and (empty? vc) (empty? bc))
                    (when-not (zero? off)
                      (pb/ctx-unsat! ctx))
                    (pb/post-formula (->FDRel := expr 0) ctx :pos)))))))
    (pb/ctx-unsat? ctx) nil

    :let [exprs (if except-zero?
                  (into [] (keep (fn [{:keys [expr key]}]
                                   (when (and (not (contains? dup-keys key))
                                              (not= key [{} {} 0]))
                                     expr)))
                        keyed)
                  raw-exprs)
          n (clojure.core/count exprs)]
    (clojure.core/< n 2) nil

    :let [items (mapv #(classify-alldiff-item % domains plans) exprs)
          consts (filter #(clojure.core/= (:kind %) :const) items)
          const-vals (if except-zero?
                       (remove zero? (map :val consts))
                       (map :val consts))
          all-direct-affine?
          (every? (fn [it]
                    (or (clojure.core/= (:kind it) :const)
                        (and (clojure.core/= (:kind it) :affine)
                             (contains? (:encodings (:plan it)) :direct))))
                  items)
          union-vals (when all-direct-affine?
                       (reduce
                         (fn [s it]
                           (case (:kind it)
                             :const (conj s (:val it))
                             :affine (let [sh (:shift it)]
                                       (into s (map #(pb/->num (+' (long %) sh)) (:vals (:plan it)))))))
                         #{}
                         items))
          union-size (when union-vals (clojure.core/count union-vals))]

    ;; Pigeonhole contradiction check
    (and all-direct-affine? (not except-zero?) (clojure.core/> n union-size))
    (pb/ctx-unsat! ctx)

    ;; Direct value-based at-most-1 / exactly-1 encoding (ideal for Sudoku, N-Queens, etc.)
    (and all-direct-affine? (clojure.core/<= union-size (max 128 (clojure.core/* n n))))
    (let [const-set (set const-vals)
          permutation? (and (not except-zero?) (clojure.core/= n union-size))
          ^IntClauseStore store (:store ctx)
          ^IdentityHashMap pids (:plan-ids (:ext ctx))]
      (if (and store pids)
        (do
          (doseq [it items
                  :when (clojure.core/= (:kind it) :affine)
                  :let [^PlanIds pid (.get pids (:plan it))]
                  cv const-set]
            (let [raw (pb/->num (-' cv (:shift it)))
                  dl (pid-direct-eq pid raw)]
              (when-not (clojure.core/== dl 0)
                (.addUnit store (int (clojure.core/- dl))))))
          (doseq [val union-vals
                  :when (and (not (and except-zero? (zero? val)))
                             (not (contains? const-set val)))]
            (let [lits (into []
                             (keep (fn [it]
                                     (when (clojure.core/= (:kind it) :affine)
                                       (let [raw (pb/->num (-' val (:shift it)))
                                             dl (pid-direct-eq (.get pids (:plan it)) raw)]
                                         (when-not (clojure.core/== dl 0)
                                           (int dl))))))
                             items)
                  cnt (clojure.core/count lits)]
              (cond
                (and permutation? (zero? cnt)) (pb/ctx-unsat! ctx)
                (and permutation? (clojure.core/== cnt 1)) (.addUnit store (int (clojure.core/nth lits 0)))
                (and permutation? (clojure.core/>= cnt 2)) (pb/emit-int-card! ctx (sat/exactly 1 lits))
                (clojure.core/== cnt 2) (.addBinary store (int (clojure.core/- (int (clojure.core/nth lits 0))))
                                                          (int (clojure.core/- (int (clojure.core/nth lits 1)))))
                (clojure.core/>= cnt 3) (pb/emit-int-card! ctx (sat/at-most 1 lits))))))
        (do
          (doseq [it items
                  :when (clojure.core/= (:kind it) :affine)
                  cv const-set]
            (let [raw (pb/->num (-' cv (:shift it)))]
              (when (dom-contains? (:dom (:plan it)) raw)
                (pb/emit-clause! ctx [(sat/negate (direct-eq-lit (:plan it) raw))]))))
          (doseq [val union-vals
                  :when (and (not (and except-zero? (zero? val)))
                             (not (contains? const-set val)))]
            (let [lits (into []
                             (keep (fn [it]
                                     (when (clojure.core/= (:kind it) :affine)
                                       (let [raw (pb/->num (-' val (:shift it)))]
                                         (when (dom-contains? (:dom (:plan it)) raw)
                                           (direct-eq-lit (:plan it) raw))))))
                             items)]
              (cond
                (and permutation? (empty? lits)) (pb/ctx-unsat! ctx)
                (and permutation? (clojure.core/= (clojure.core/count lits) 1)) (pb/emit-clause! ctx lits)
                (and permutation? (clojure.core/>= (clojure.core/count lits) 2)) (pb/emit-card! ctx (sat/exactly 1 lits))
                (clojure.core/>= (clojure.core/count lits) 2) (pb/emit-card! ctx (sat/at-most 1 lits))))))))

    ;; Large domains / binary / general expressions -> pairwise !=
    (dotimes [i n]
      (dotimes [j n]
        (when (clojure.core/< i j)
          (let [ei (clojure.core/nth exprs i)
                ej (clojure.core/nth exprs j)]
            (if except-zero?
              (pb/post-formula (sat/OR (->FDRel := ei 0)
                                       (->FDRel := ej 0)
                                       (->FDRel :!= ei ej))
                               ctx :pos)
              (pb/post-formula (->FDRel :!= ei ej) ctx :pos))))))))

(defn- post-element! [^FDElement c ctx]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)
          idx (:idx c)
          coll (:coll c)
          val (:val c)
          base (long (:base c))
          m (clojure.core/count coll)]
    (zero? m) (pb/ctx-unsat! ctx)
    ;; Bounds on idx + forward implications: (idx = base + i) => (coll[i] = val)
    :let [idx-plan (get plans idx)]
    :do (do
          (pb/post-formula (->FDRel :>= idx base) ctx :pos)
          (pb/post-formula (->FDRel :<= idx (+' base (dec m))) ctx :pos)
          (dotimes [i m]
            (let [idx-val (+' base i)]
              (when (or (nil? idx-plan) (dom-contains? (:dom idx-plan) idx-val))
                (pb/post-formula (sat/IMP (->FDRel := idx idx-val)
                                          (->FDRel := (clojure.core/nth coll i) val))
                                 ctx :pos)))))
    ;; GAC support clauses on val when coll is constants and both idx & val are direct
    :when-let [val-plan (get plans val)]
    :when (and (contains? (:encodings val-plan) :direct)
               (every? integer? coll)
               (or (nil? idx-plan) (contains? (:encodings idx-plan) :direct)))
    (doseq [v (:vals val-plan)]
      (let [v (long v)
            support-idxs (filterv (fn [i]
                                    (let [iv (+' base i)]
                                      (and (clojure.core/= (long (clojure.core/nth coll i)) v)
                                           (or (nil? idx-plan)
                                               (dom-contains? (:dom idx-plan) iv)))))
                                  (range m))]
        (cond
          (empty? support-idxs)
          (pb/emit-clause! ctx [(sat/negate (direct-eq-lit val-plan v))])
          idx-plan
          (pb/emit-clause! ctx (into [(sat/negate (direct-eq-lit val-plan v))]
                                     (map #(direct-eq-lit idx-plan (long (+' base %)))
                                          support-idxs))))))))

(defn- emit-direct-support!
  "Emit GAC support clause (src = src-val) => OR_{v in allowed-set} (dst = v) directly into store.
   Uses unit clause for 0 supports, tautology-skip for full domain, binary clause for 1 support
   or 1 forbidden value (exact under exactly-1 direct encoding)."
  [^IntClauseStore store ^PlanIds pid-src src-val ^PlanIds pid-dst dst-vals ^HashSet allowed]
  (let [src-val (long src-val)
        lit-src (pid-direct-eq pid-src src-val)
        n-dst (clojure.core/count dst-vals)
        n-ok (if allowed (.size allowed) 0)]
    (cond
      (clojure.core/== n-ok 0)
      (.addUnit store (int (clojure.core/- lit-src)))

      (clojure.core/== n-ok n-dst)
      nil

      (clojure.core/== n-ok 1)
      (let [v (.longValue ^Long (.next (.iterator allowed)))]
        (.addBinary store (int (clojure.core/- lit-src)) (int (pid-direct-eq pid-dst v))))

      (clojure.core/== (clojure.core/- n-dst n-ok) 1)
      (loop [i 0]
        (when (clojure.core/< i n-dst)
          (let [v (long (clojure.core/nth dst-vals i))]
            (if (.contains allowed v)
              (recur (unchecked-inc i))
              (.addBinary store (int (clojure.core/- lit-src)) (int (clojure.core/- (pid-direct-eq pid-dst v))))))))

      :else
      (let [^ints buf (int-array (unchecked-inc n-ok))
            it (.iterator allowed)]
        (aset buf 0 (int (clojure.core/- lit-src)))
        (loop [idx 1]
          (when (.hasNext it)
            (let [v (.longValue ^Long (.next it))]
              (aset buf idx (int (pid-direct-eq pid-dst v)))
              (recur (unchecked-inc idx)))))
        (.addClause store buf (unchecked-inc n-ok))))))

(defn- add-to-set-map! [^HashMap m ^long k ^long v]
  (let [^HashSet s (.get m k)]
    (if s
      (.add s v)
      (let [ns (HashSet. 4)]
        (.add ns v)
        (.put m k ns)))))

(defn- post-table-in-2col-direct!
  "Zero-aux-var bidirectional GAC encoding for 2-column direct-encoded FDTable."
  [^IntClauseStore store ^PlanIds pid0 p0 ^PlanIds pid1 p1 tuples j0 j1]
  (let [j0 (long j0)
        j1 (long j1)
        ^HashMap s0 (HashMap.)
        ^HashMap s1 (HashMap.)
        nt (clojure.core/count tuples)
        vals0 (:vals p0)
        vals1 (:vals p1)]
    (dotimes [i nt]
      (let [t (clojure.core/nth tuples i)
            v0 (long (clojure.core/nth t j0))
            v1 (long (clojure.core/nth t j1))]
        (add-to-set-map! s0 v0 v1)
        (add-to-set-map! s1 v1 v0)))
    (doseq [v0 vals0]
      (let [v0l (long v0)]
        (emit-direct-support! store pid0 v0l pid1 vals1 (.get s0 v0l))))
    (doseq [v1 vals1]
      (let [v1l (long v1)]
        (emit-direct-support! store pid1 v1l pid0 vals0 (.get s1 v1l))))))

(defn- try-post-table-in-3col-dfa!
  "Zero-aux-var direct encoding (forward transition implications + pairwise support clauses)
   for 3-column functional direct-encoded FDTable (e.g. DFA layers from fd/regular).
   Returns true if functional and handled, false otherwise."
  [^IntClauseStore store ^PlanIds pid0 p0 ^PlanIds pid1 p1 ^PlanIds pid2 p2 tuples j0 j1 j2]
  (let [j0 (long j0)
        j1 (long j1)
        j2 (long j2)
        nt (clojure.core/count tuples)
        ^HashMap seen-pairs (HashMap.)
        ^ArrayList unique (ArrayList. nt)]
    ;; Single pass: check (v0, v1) -> v2 functionality and deduplicate projected triples
    (let [functional?
          (loop [i 0]
            (if (clojure.core/< i nt)
              (let [t (clojure.core/nth tuples i)
                    v0 (long (clojure.core/nth t j0))
                    v1 (long (clojure.core/nth t j1))
                    v2 (long (clojure.core/nth t j2))
                    ^HashMap inner (.get seen-pairs v0)]
                (if inner
                  (let [^Long prev (.get inner v1)]
                    (if prev
                      (if (clojure.core/== (.longValue prev) v2)
                        (recur (unchecked-inc i))
                        false)
                      (do (.put inner v1 (Long/valueOf v2))
                          (.add unique (long-array [v0 v1 v2]))
                          (recur (unchecked-inc i)))))
                  (let [ni (HashMap. 4)]
                    (.put ni v1 (Long/valueOf v2))
                    (.put seen-pairs v0 ni)
                    (.add unique (long-array [v0 v1 v2]))
                    (recur (unchecked-inc i)))))
              true))]
      (if-not functional?
        false
        (let [^HashMap s0-to-1 (HashMap.)
              ^HashMap s0-to-2 (HashMap.)
              ^HashMap s2-to-0 (HashMap.)
              ^HashMap s2-to-1 (HashMap.)
              ^HashMap s1-to-0 (HashMap.)
              ^HashMap s1-to-2 (HashMap.)
              nu (.size unique)
              vals0 (:vals p0)
              vals1 (:vals p1)
              vals2 (:vals p2)]
          ;; Emit (A) forward deterministic transition clauses + accumulate (B)-(F) GAC support sets
          (dotimes [i nu]
            (let [^longs tr (.get unique i)
                  v0 (aget tr 0)
                  v1 (aget tr 1)
                  v2 (aget tr 2)
                  l0 (pid-direct-eq pid0 v0)
                  l1 (pid-direct-eq pid1 v1)
                  l2 (pid-direct-eq pid2 v2)]
              (.addTernary store (int (clojure.core/- l0)) (int (clojure.core/- l1)) (int l2))
              (add-to-set-map! s0-to-1 v0 v1)
              (add-to-set-map! s0-to-2 v0 v2)
              (add-to-set-map! s2-to-0 v2 v0)
              (add-to-set-map! s2-to-1 v2 v1)
              (add-to-set-map! s1-to-0 v1 v0)
              (add-to-set-map! s1-to-2 v1 v2)))
          ;; (B) & (E): state_t -> sym_t (soundness + GAC) and state_t -> state_{t+1} (forward GAC)
          (doseq [v0 vals0]
            (let [v0l (long v0)]
              (emit-direct-support! store pid0 v0l pid1 vals1 (.get s0-to-1 v0l))
              (emit-direct-support! store pid0 v0l pid2 vals2 (.get s0-to-2 v0l))))
          ;; (C) & (D): state_{t+1} -> state_t and state_{t+1} -> sym_t (backward GAC)
          (doseq [v2 vals2]
            (let [v2l (long v2)]
              (emit-direct-support! store pid2 v2l pid0 vals0 (.get s2-to-0 v2l))
              (emit-direct-support! store pid2 v2l pid1 vals1 (.get s2-to-1 v2l))))
          ;; (F): sym_t -> state_t and sym_t -> state_{t+1} (symbol GAC)
          (doseq [v1 vals1]
            (let [v1l (long v1)]
              (emit-direct-support! store pid1 v1l pid0 vals0 (.get s1-to-0 v1l))
              (emit-direct-support! store pid1 v1l pid2 vals2 (.get s1-to-2 v1l))))
          true)))))

(defn- post-table-in! [^FDTable c ctx]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)
          exprs (:exprs c)
          k (clojure.core/count exprs)
          columns (mapv #(when-not (integer? %) (get plans %)) exprs)
          valid? (fn [t]
                   (loop [j 0]
                     (if (clojure.core/== j k)
                       true
                       (let [e (clojure.core/nth exprs j)
                             tv (long (clojure.core/nth t j))]
                         (and (if (integer? e)
                                (clojure.core/== (long e) tv)
                                (dom-contains? (:dom (clojure.core/nth columns j)) tv))
                              (recur (unchecked-inc j)))))))
          valid-tuples (into [] (comp (distinct) (filter valid?)) (:tuples c))]
    (empty? valid-tuples) (pb/ctx-unsat! ctx)

    (clojure.core/== (clojure.core/count valid-tuples) 1)
    (let [t (clojure.core/nth valid-tuples 0)]
      (dotimes [j k]
        (pb/post-formula (->FDRel := (clojure.core/nth exprs j) (clojure.core/nth t j)) ctx :pos)))

    ;; Strip constant columns (integer constants or :const-planned FD vars)
    :let [active-cols (loop [j 0 acc (transient [])]
                        (if (clojure.core/< j k)
                          (let [p (clojure.core/nth columns j)]
                            (if (and p (not= (:primary p) :const))
                              (recur (unchecked-inc j) (conj! acc j))
                              (recur (unchecked-inc j) acc)))
                          (persistent! acc)))
          ak (clojure.core/count active-cols)
          ^IntClauseStore store (:store ctx)
          ^IdentityHashMap pids (:plan-ids (:ext ctx))]
    ;; 0 non-constant columns -> already checked non-empty valid-tuples => tautology
    (zero? ak) nil

    ;; 1 non-constant column -> single unary domain clause (0 aux vars!)
    (clojure.core/== ak 1)
    (let [j0 (long (clojure.core/nth active-cols 0))
          e0 (clojure.core/nth exprs j0)
          p0 (clojure.core/nth columns j0)
          vals-ok (into #{} (map #(long (clojure.core/nth % j0))) valid-tuples)]
      (if (and store pids (contains? (:encodings p0) :direct))
        (let [^PlanIds pid0 (.get pids p0)
              all-vals (:vals p0)]
          (when (clojure.core/< (clojure.core/count vals-ok) (clojure.core/count all-vals))
            (let [^ints buf (int-array (clojure.core/count vals-ok))]
              (loop [xs (seq vals-ok) idx 0]
                (when xs
                  (aset buf idx (int (pid-direct-eq pid0 (long (first xs)))))
                  (recur (next xs) (unchecked-inc idx))))
              (.addClause store buf (alength buf)))))
        (pb/post-formula (apply sat/OR (map #(->FDRel := e0 %) vals-ok)) ctx :pos)))

    ;; 2 distinct direct-encoded columns -> zero-aux-var bidirectional GAC!
    (and (clojure.core/== ak 2)
         store pids
         (let [j0 (long (clojure.core/nth active-cols 0))
               j1 (long (clojure.core/nth active-cols 1))
               p0 (clojure.core/nth columns j0)
               p1 (clojure.core/nth columns j1)]
           (and (not= (clojure.core/nth exprs j0) (clojure.core/nth exprs j1))
                (contains? (:encodings p0) :direct)
                (contains? (:encodings p1) :direct))))
    (let [j0 (long (clojure.core/nth active-cols 0))
          j1 (long (clojure.core/nth active-cols 1))
          p0 (clojure.core/nth columns j0)
          p1 (clojure.core/nth columns j1)]
      (post-table-in-2col-direct! store (.get pids p0) p0 (.get pids p1) p1 valid-tuples j0 j1))

    ;; 3 distinct direct-encoded columns with functional (c0, c1) -> c2 (DFA!) -> zero-aux-var direct encoding!
    (and (clojure.core/== ak 3)
         store pids
         (let [j0 (long (clojure.core/nth active-cols 0))
               j1 (long (clojure.core/nth active-cols 1))
               j2 (long (clojure.core/nth active-cols 2))
               e0 (clojure.core/nth exprs j0)
               e1 (clojure.core/nth exprs j1)
               e2 (clojure.core/nth exprs j2)
               p0 (clojure.core/nth columns j0)
               p1 (clojure.core/nth columns j1)
               p2 (clojure.core/nth columns j2)]
           (and (not= e0 e1) (not= e0 e2) (not= e1 e2)
                (contains? (:encodings p0) :direct)
                (contains? (:encodings p1) :direct)
                (contains? (:encodings p2) :direct)
                (try-post-table-in-3col-dfa! store
                                             (.get pids p0) p0
                                             (.get pids p1) p1
                                             (.get pids p2) p2
                                             valid-tuples j0 j1 j2))))
    nil

    ;; General k >= 3 (or NFA / repeated var / non-direct): single-pass HashMap support accumulation!
    (and store pids)
    (let [nt (clojure.core/count valid-tuples)
          ^ints s-ids (int-array nt)
          _ (dotimes [ti nt] (aset s-ids ti (int (pb/fresh-aux-int! ctx))))
          supports (object-array ak)]
      (dotimes [ai ak]
        (let [p (clojure.core/nth columns (long (clojure.core/nth active-cols ai)))]
          (when (contains? (:encodings p) :direct)
            (aset supports ai (HashMap.)))))
      ;; At least one tuple active
      (.addClause store s-ids nt)
      ;; Forward implications + single-pass direct-column support collection
      (dotimes [ti nt]
        (let [t (clojure.core/nth valid-tuples ti)
              sid (aget s-ids ti)
              neg-s (int (clojure.core/- sid))]
          (dotimes [ai ak]
            (let [j (long (clojure.core/nth active-cols ai))
                  p (clojure.core/nth columns j)
                  tv (long (clojure.core/nth t j))
                  ^HashMap sup-map (aget supports ai)]
              (if sup-map
                (let [^PlanIds pid (.get pids p)
                      lit (int (pid-direct-eq pid tv))]
                  (.addBinary store neg-s lit)
                  (let [^ArrayList lst (.get sup-map tv)]
                    (if lst
                      (.add lst (Integer/valueOf sid))
                      (let [nl (ArrayList. 4)]
                        (.add nl (Integer/valueOf (int (clojure.core/- lit))))
                        (.add nl (Integer/valueOf sid))
                        (.put sup-map tv nl)))))
                (let [eq-lit (var-eq-lit ctx p tv :pos)]
                  (cond
                    (true? eq-lit) nil
                    (false? eq-lit) (.addUnit store neg-s)
                    :else (.addBinary store neg-s (int (pb/intern-lit! ctx eq-lit))))))))))
      ;; Emit GAC support clauses for every direct column
      (dotimes [ai ak]
        (when-let [^HashMap sup-map (aget supports ai)]
          (let [j (long (clojure.core/nth active-cols ai))
                p (clojure.core/nth columns j)
                ^PlanIds pid (.get pids p)]
            (doseq [v (:vals p)]
              (let [vl (long v)
                    ^ArrayList lst (.get sup-map vl)]
                (if lst
                  (let [sz (.size lst)
                        ^ints buf (int-array sz)]
                    (dotimes [idx sz]
                      (aset buf idx (.intValue ^Integer (.get lst idx))))
                    (.addClause store buf sz))
                  (.addUnit store (int (clojure.core/- (pid-direct-eq pid vl))))))))))
      nil)

    ;; Symbolic fallback (when ctx is non-int-mode)
    :let [s-vars (mapv (fn [_] (pb/fresh-aux! ctx)) valid-tuples)
          supports (mapv #(when (and % (contains? (:encodings %) :direct)) (HashMap.)) columns)]
    :do (do
          (pb/emit-clause! ctx s-vars)
          (dotimes [ti (clojure.core/count valid-tuples)]
            (let [t (clojure.core/nth valid-tuples ti)
                  s (clojure.core/nth s-vars ti)
                  neg-s (sat/negate s)]
              (dotimes [j k]
                (when-let [plan (clojure.core/nth columns j)]
                  (let [tv (long (clojure.core/nth t j))
                        eq-lit (var-eq-lit ctx plan tv :pos)]
                    (pb/emit-clause! ctx [neg-s eq-lit])
                    (when-let [^HashMap sup (clojure.core/nth supports j)]
                      (let [prior (.get sup tv)]
                        (.put sup tv (if prior (conj prior s) [(sat/negate eq-lit) s]))))))))))
    (dotimes [j k]
      (when-let [^HashMap sup (clojure.core/nth supports j)]
        (let [plan (clojure.core/nth columns j)]
          (doseq [v (:vals plan)]
            (let [vl (long v)]
              (pb/emit-clause! ctx (or (.get sup vl)
                                       [(sat/negate (direct-eq-lit plan vl))])))))))))

(defn- post-table-notin! [^FDTable c ctx]
  (let [{:keys [plans]} (fd-ctx ctx)
        exprs (:exprs c)
        k (clojure.core/count exprs)
        tuples (distinct (:tuples c))]
    (doseq [t tuples]
      (when (not= (clojure.core/count t) k)
        (throw (ex-info "table-notin tuple arity mismatch"
                        {:expected k :actual (clojure.core/count t) :tuple t})))
      ;; Only emit nogood if every coordinate is feasible for plain vars/consts
      (let [feasible? (every? (fn [j]
                                (let [e (clojure.core/nth exprs j)
                                      tv (long (clojure.core/nth t j))]
                                  (cond
                                    (integer? e) (clojure.core/= (long e) tv)
                                    (contains? plans e) (dom-contains? (:dom (get plans e)) tv)
                                    :else true)))
                              (range k))]
        (when feasible?
          (pb/post-formula (apply sat/OR (map (fn [j] (->FDRel :!= (clojure.core/nth exprs j) (clojure.core/nth t j)))
                                              (range k)))
                           ctx :pos))))))

(defn- count->rel [^FDCount c]
  (->FDRel := (sum (mapv (fn [e] (->FDBoolToInt (->FDRel := e (:val c)))) (:exprs c)))
           (:cnt c)))

;; ---------------------------------------------------------------------------
;; Phase 2 Lowering: min-of, max-of, abs, lex, disjunctive, diffn, cumulative
;; ---------------------------------------------------------------------------

(defn- classify-order-item
  "Classify expr as {:kind :const :val long}, {:kind :order-affine :plan p :shift long},
   or {:kind :expr :expr e}."
  [expr domains plans]
  (let [item (classify-alldiff-item expr domains plans)]
    (cond
      (clojure.core/= (:kind item) :const) item
      (and (clojure.core/= (:kind item) :affine)
           (contains? (:encodings (:plan item)) :order))
      (assoc item :kind :order-affine)
      :else {:kind :expr :expr expr})))

(defn- order-item-le-lit [item val]
  (case (:kind item)
    :const (clojure.core/<= (:val item) val)
    :order-affine (order-le-lit (:plan item) (-' val (:shift item)))))

(defn- post-min-max!
  "Lower target = min(exprs) (when min? true) or target = max(exprs) (when min? false).
   Uses zero-aux-var bounds-consistent order clauses when all items are order-encoded/affine.
   Emits forward thresholds at every v in dom(target) (including max) and backward thresholds
   at every v - 1 for v in dom(target) (including min - 1 and interior gaps)."
  [target exprs min? ctx]
  (b/cond
    :let [{:keys [domains plans]} (fd-ctx ctx)
          t-plan (get plans target)
          items (mapv #(classify-order-item % domains plans) exprs)
          all-order? (and (contains? (:encodings t-plan) :order)
                          (every? #(not= (:kind %) :expr) items))]
    all-order?
    (let [t-vals (:vals t-plan)]
      ;; Forward: [target <= v] => [min/max(exprs) <= v] for every v in dom(target)
      (doseq [v t-vals]
        (let [tv (order-le-lit t-plan v)
              e-lits (mapv #(order-item-le-lit % v) items)]
          (if min?
            ;; exists i: e_i <= m  <=>  [m <= v] => OR_i [e_i <= v]
            (pb/emit-clause! ctx (into [(lit-not tv)] e-lits))
            ;; forall i: e_i <= M  <=>  [M <= v] => AND_i [e_i <= v]
            (doseq [el e-lits]
              (pb/emit-clause! ctx [(lit-not tv) el])))))
      ;; Backward: [min/max(exprs) <= v - 1] => [target <= v - 1] for every v in dom(target)
      ;; Covers below-min (v_0 - 1) and all interior domain gaps.
      (doseq [t t-vals]
        (let [v (dec' (long t))
              tv (order-le-lit t-plan v)
              e-lits (mapv #(order-item-le-lit % v) items)]
          (if min?
            ;; forall i: m <= e_i  <=>  [e_i <= v] => [m <= v]
            (doseq [el e-lits]
              (pb/emit-clause! ctx [(lit-not el) tv]))
            ;; exists i: M <= e_i  <=>  (AND_i [e_i <= v]) => [M <= v]
            (pb/emit-clause! ctx (into [tv] (map lit-not e-lits)))))))

    ;; General fallback (binary-encoded vars or general linear sums)
    (do
      (doseq [e exprs]
        (pb/post-formula (->FDRel (if min? :<= :>=) target e) ctx :pos))
      (pb/post-formula (apply sat/OR (map #(->FDRel (if min? :>= :<=) target %) exprs))
                       ctx :pos))))

(defn- post-abs!
  "Lower target = |expr|. Uses zero-aux-var order clauses when both are order-encoded/affine.
   Enforces forward thresholds at every v in dom(target) and backward thresholds at every
   non-negative v - 1 for v in dom(target) so narrowed bounds and domain gaps are exact."
  [^FDAbsConstr c ctx]
  (b/cond
    :let [{:keys [domains plans]} (fd-ctx ctx)
          target (:target c)
          expr (:expr c)
          t-plan (get plans target)
          item (classify-order-item expr domains plans)]
    (and (contains? (:encodings t-plan) :order)
         (clojure.core/= (:kind item) :order-affine))
    (let [t-vals (:vals t-plan)]
      ;; Forward: [target <= v] => |expr| <= v
      (doseq [v t-vals]
        (let [tv (order-le-lit t-plan v)]
          (if (neg? v)
            (pb/emit-clause! ctx [(lit-not tv)])
            (let [le-pos (order-item-le-lit item v)
                  ge-neg (lit-not (order-item-le-lit item (dec' (-' v))))]
              (pb/emit-clause! ctx [(lit-not tv) le-pos])
              (pb/emit-clause! ctx [(lit-not tv) ge-neg])))))
      ;; Backward: |expr| <= v - 1 => [target <= v - 1] (for non-negative v - 1)
      (doseq [t t-vals]
        (let [v (dec' (long t))]
          (when-not (neg? v)
            (let [tv (order-le-lit t-plan v)
                  le-pos (order-item-le-lit item v)
                  ge-neg (lit-not (order-item-le-lit item (dec' (-' v))))]
              (pb/emit-clause! ctx [tv (lit-not le-pos) (lit-not ge-neg)]))))))

    ;; General fallback: a >= e, a >= -e, (a <= e \/ a <= -e)
    (do
      (pb/post-formula (->FDRel :>= target expr) ctx :pos)
      (pb/post-formula (->FDRel :>= target (->FDNeg expr)) ctx :pos)
      (pb/post-formula (sat/OR (->FDRel :<= target expr)
                               (->FDRel :<= target (->FDNeg expr)))
                       ctx :pos))))

(defn- post-lex!
  "Chain encoding for lex<= / lex< (linear O(n) size, pure clauses on order-encoded vars)."
  [^FDLex c ctx polarity]
  (b/cond
    :let [pos? (clojure.core/= polarity :pos)
          xs (if pos? (:xs c) (:ys c))
          ys (if pos? (:ys c) (:xs c))
          strict? (if pos? (:strict? c) (not (:strict? c)))
          n (clojure.core/count xs)]
    (zero? n) (when strict? (pb/ctx-unsat! ctx))
    (clojure.core/= n 1) (pb/post-formula (->FDRel (if strict? :< :<=) (first xs) (first ys)) ctx :pos)
    ;; Chain b_0 = true, b_1 .. b_{n-1}
    :let [bs (into [true] (repeatedly (dec n) #(pb/fresh-aux! ctx)))]
    (dotimes [i n]
      (let [bi (clojure.core/nth bs i)
            xi (clojure.core/nth xs i)
            yi (clojure.core/nth ys i)
            last? (clojure.core/= i (dec n))]
        (if last?
          (pb/post-formula (sat/IMP bi (->FDRel (if strict? :< :<=) xi yi)) ctx :pos)
          (let [b-next (clojure.core/nth bs (inc i))]
            ;; b_i => (x_i <= y_i)
            (pb/post-formula (sat/IMP bi (->FDRel :<= xi yi)) ctx :pos)
            ;; (b_i /\ x_i >= y_i) => b_{i+1}  <=>  (!b_i \/ x_i < y_i \/ b_{i+1})
            (pb/post-formula (sat/OR (lit-not bi) (->FDRel :< xi yi) b-next) ctx :pos)))))))

(defn- expr-bounds-in-ctx [ctx expr]
  (let [{:keys [domains]} (fd-ctx ctx)]
    (linear-bounds (flatten-linear-expr expr domains) domains)))

(defn- post-guarded-le!
  "Post (OR guard-lits (lhs <= rhs)), using zero-PB order clauses when lhs/rhs are
   order-encoded affine expressions (2-var or small-domain 3-var), else delegating to pb/post-formula."
  [ctx guard-lits lhs rhs]
  (let [{:keys [domains plans]} (fd-ctx ctx)
        lin (flatten-linear-expr (->FDSub lhs [rhs]) domains)]
    (if-let [{:keys [terms k]} (normalize-unit-order-terms plans lin :<= 2)]
      (let [[[p1 c1] [p2 c2]] terms]
        (emit-guarded-order-2var-le! ctx guard-lits p1 c1 p2 c2 k))
      (if-let [{:keys [terms k]} (extract-small-three-order-terms plans lin :<=)]
        (let [[[p0 c0] [p1 c1] [p2 c2]] terms]
          (emit-guarded-order-3var-le! ctx guard-lits p0 c0 p1 c1 p2 c2 k))
        (pb/post-formula (apply sat/OR (conj (vec guard-lits) (->FDRel :<= lhs rhs))) ctx :pos)))))

(defn- post-disjunctive! [^FDDisjunctive c ctx]
  (let [starts (:starts c)
        durations (:durations c)
        n (clojure.core/count starts)
        s-bounds (mapv #(expr-bounds-in-ctx ctx %) starts)
        d-bounds (mapv #(expr-bounds-in-ctx ctx %) durations)]
    (dotimes [i n]
      (dotimes [j n]
        (when (clojure.core/< i j)
          (let [[si-lo si-hi] (clojure.core/nth s-bounds i)
                [sj-lo sj-hi] (clojure.core/nth s-bounds j)
                [di-lo di-hi] (clojure.core/nth d-bounds i)
                [dj-lo dj-hi] (clojure.core/nth d-bounds j)
                si (clojure.core/nth starts i) sj (clojure.core/nth starts j)
                di (clojure.core/nth durations i) dj (clojure.core/nth durations j)]
            ;; Skip if either task is definitely zero-duration or already separated
            (when (and (pos? di-hi) (pos? dj-hi)
                       (clojure.core/> (+' si-hi di-hi) sj-lo)
                       (clojure.core/> (+' sj-hi dj-hi) si-lo))
              (let [i-before-j? (clojure.core/<= (+' si-lo di-lo) sj-hi)
                    j-before-i? (clojure.core/<= (+' sj-lo dj-lo) si-hi)
                    zero-guards (cond-> []
                                  (clojure.core/<= di-lo 0) (conj (pb/reify-formula (->FDRel :<= di 0) ctx :pos))
                                  (clojure.core/<= dj-lo 0) (conj (pb/reify-formula (->FDRel :<= dj 0) ctx :pos)))]
                (cond
                  (and (not i-before-j?) (not j-before-i?))
                  (pb/emit-clause! ctx zero-guards)

                  (not i-before-j?)
                  (post-guarded-le! ctx zero-guards (+ sj dj) si)

                  (not j-before-i?)
                  (post-guarded-le! ctx zero-guards (+ si di) sj)

                  :else
                  ;; 1 precedence boolean p_ij: p_ij => (si + di <= sj), !p_ij => (sj + dj <= si)
                  (let [p (pb/fresh-aux! ctx)]
                    (post-guarded-le! ctx (conj zero-guards (sat/! p)) (+ si di) sj)
                    (post-guarded-le! ctx (conj zero-guards p) (+ sj dj) si)))))))))))

(defn- task-active-at-time-lit
  "Return a symbolic literal (or boolean) `act` in :neg polarity meaning:
   (start <= t and start + dur > t) => act.
   Uses 1 single ternary clause (or 0 aux vars!) when start is order-encoded & dur is constant."
  [ctx start dur t]
  (b/cond
    :let [{:keys [domains plans]} (fd-ctx ctx)
          d-lin (flatten-linear-expr dur domains)
          d-const? (and (empty? (:var-coeffs d-lin)) (empty? (:bool-terms d-lin)))]
    (and d-const? (contains? plans start) (contains? (:encodings (get plans start)) :order))
    (let [d (:offset d-lin)
          s-plan (get plans start)
          le-t (order-le-lit s-plan t)
          gt-td (order-gt-lit s-plan (-' t d))]
      (cond
        (or (false? le-t) (false? gt-td)) false
        (true? le-t) gt-td
        (true? gt-td) le-t
        :else
        (let [a (pb/fresh-aux! ctx)]
          (pb/emit-clause! ctx [a (lit-not le-t) (lit-not gt-td)])
          a)))

    (pb/reify-formula (sat/AND (->FDRel :<= start t)
                               (->FDRel :> (+ start dur) t))
                      ctx :neg)))

(def ^:private diffn-grid-area-limit 400)

(defn- post-diffn! [^FDDiffn c ctx]
  (let [xs (:xs c) ys (:ys c) dxs (:dxs c) dys (:dys c)
        n (clojure.core/count xs)
        xb (mapv #(expr-bounds-in-ctx ctx %) xs)
        yb (mapv #(expr-bounds-in-ctx ctx %) ys)
        dxb (mapv #(expr-bounds-in-ctx ctx %) dxs)
        dyb (mapv #(expr-bounds-in-ctx ctx %) dys)]
    (dotimes [i n]
      (dotimes [j n]
        (when (clojure.core/< i j)
          (let [[xi-lo xi-hi] (clojure.core/nth xb i) [xj-lo xj-hi] (clojure.core/nth xb j)
                [yi-lo yi-hi] (clojure.core/nth yb i) [yj-lo yj-hi] (clojure.core/nth yb j)
                [dxi-lo dxi-hi] (clojure.core/nth dxb i) [dxj-lo dxj-hi] (clojure.core/nth dxb j)
                [dyi-lo dyi-hi] (clojure.core/nth dyb i) [dyj-lo dyj-hi] (clojure.core/nth dyb j)
                xi (clojure.core/nth xs i) xj (clojure.core/nth xs j)
                yi (clojure.core/nth ys i) yj (clojure.core/nth ys j)
                dxi (clojure.core/nth dxs i) dxj (clojure.core/nth dxs j)
                dyi (clojure.core/nth dys i) dyj (clojure.core/nth dys j)]
            ;; Skip if any rect has zero size or is guaranteed non-overlapping
            (when (and (pos? dxi-hi) (pos? dyi-hi) (pos? dxj-hi) (pos? dyj-hi)
                       (clojure.core/> (+' xi-hi dxi-hi) xj-lo)
                       (clojure.core/> (+' xj-hi dxj-hi) xi-lo)
                       (clojure.core/> (+' yi-hi dyi-hi) yj-lo)
                       (clojure.core/> (+' yj-hi dyj-hi) yi-lo))
              (let [disjuncts
                    (cond-> []
                      (clojure.core/<= dxi-lo 0) (conj (->FDRel :<= dxi 0))
                      (clojure.core/<= dyi-lo 0) (conj (->FDRel :<= dyi 0))
                      (clojure.core/<= dxj-lo 0) (conj (->FDRel :<= dxj 0))
                      (clojure.core/<= dyj-lo 0) (conj (->FDRel :<= dyj 0))
                      (clojure.core/<= (+' xi-lo dxi-lo) xj-hi) (conj (->FDRel :<= (+ xi dxi) xj))
                      (clojure.core/<= (+' xj-lo dxj-lo) xi-hi) (conj (->FDRel :<= (+ xj dxj) xi))
                      (clojure.core/<= (+' yi-lo dyi-lo) yj-hi) (conj (->FDRel :<= (+ yi dyi) yj))
                      (clojure.core/<= (+' yj-lo dyj-lo) yi-hi) (conj (->FDRel :<= (+ yj dyj) yi)))]
                (case (clojure.core/count disjuncts)
                  0 (pb/ctx-unsat! ctx)
                  1 (pb/post-formula (first disjuncts) ctx :pos)
                  (pb/post-formula (apply sat/OR disjuncts) ctx :pos))))))))
    ;; Redundant 2D cell-occupancy at-most-1 clauses on compact bounding boxes (strong packing propagation!)
    (let [active-rects (into []
                             (for [i (range n)
                                   :let [[x-lo x-hi] (clojure.core/nth xb i)
                                         [y-lo y-hi] (clojure.core/nth yb i)
                                         [_ dx-hi] (clojure.core/nth dxb i)
                                         [_ dy-hi] (clojure.core/nth dyb i)]
                                   :when (and (pos? dx-hi) (pos? dy-hi))]
                               {:idx i
                                :x (clojure.core/nth xs i) :y (clojure.core/nth ys i)
                                :dx (clojure.core/nth dxs i) :dy (clojure.core/nth dys i)
                                :x-lo x-lo :x-end (+' x-hi dx-hi)
                                :y-lo y-lo :y-end (+' y-hi dy-hi)}))]
      (when (clojure.core/>= (clojure.core/count active-rects) 3)
        (let [x-min (apply min (map :x-lo active-rects))
              x-max (apply max (map :x-end active-rects))
              y-min (apply min (map :y-lo active-rects))
              y-max (apply max (map :y-end active-rects))
              w (-' x-max x-min)
              h (-' y-max y-min)
              span-vals (fn [lo hi]
                          (loop [acc (transient []), p lo]
                            (if (clojure.core/< p hi)
                              (recur (conj! acc p) (inc' p))
                              (persistent! acc))))]
          (when (and (pos? w) (pos? h) (clojure.core/<= (*' w h) diffn-grid-area-limit))
            (let [cov-x (into {}
                              (for [{:keys [idx x dx x-lo x-end]} active-rects
                                    px (span-vals x-lo x-end)]
                                [[idx px] (task-active-at-time-lit ctx x dx px)]))
                  cov-y (into {}
                              (for [{:keys [idx y dy y-lo y-end]} active-rects
                                    py (span-vals y-lo y-end)]
                                [[idx py] (task-active-at-time-lit ctx y dy py)]))]
              (doseq [px (span-vals x-min x-max)
                      py (span-vals y-min y-max)]
                (let [occ-lits (into []
                                     (keep (fn [{:keys [idx x-lo x-end y-lo y-end]}]
                                             (when (and (clojure.core/<= x-lo px) (clojure.core/< px x-end)
                                                        (clojure.core/<= y-lo py) (clojure.core/< py y-end))
                                               (let [cx (get cov-x [idx px])
                                                     cy (get cov-y [idx py])]
                                                 (when (and (not (false? cx)) (not (false? cy)))
                                                   (pb/reify-formula (sat/AND cx cy) ctx :neg))))))
                                     active-rects)]
                  (when (clojure.core/>= (clojure.core/count occ-lits) 2)
                    (pb/post-formula (sat/at-most 1 occ-lits) ctx :pos)))))))))))

(defn- post-weighted-active-sum-le!
  "Post sum_i (res_i * act_i) <= capacity, where act_i are boolean literals (in :neg polarity)
   and res_i are integer constants or non-negative FD linear expressions."
  [ctx active-pairs capacity]
  (let [{:keys [domains]} (fd-ctx ctx)
        ;; Expand each (res_i * act_i) into positive linear terms over boolean literals!
        [lhs-terms lhs-const]
        (reduce
          (fn [[ts const-acc] [res-expr act-lit]]
            (cond
              (false? act-lit) [ts const-acc]
              :else
              (let [r-lin (flatten-linear-expr res-expr domains)
                    ;; Positive polarity for r-lin <= ... ensures positive terms use :neg (b => l)
                    ;; and negative terms use :pos (l => b), so demand is never undercounted.
                    {:keys [terms offset]} (linear->pb-terms ctx r-lin :<= :pos)]
                (if (true? act-lit)
                  [(into ts terms) (+' const-acc offset)]
                  ;; res_i * act_i = offset * act_i + sum_k w_k * (act_i /\ l_k)
                  ;; Normalize terms to positive weights so :neg half-reification is exact!
                  (let [{pos-terms :terms pos-const :const}
                        (pb/normalize-linear-expr terms offset
                                                  #(if (sat/not? %) (:literal %) %)
                                                  sat/not?
                                                  sat/negate)
                        ts1 (if (zero? pos-const) ts (conj ts [pos-const act-lit]))
                        ts2 (reduce (fn [acc [w l]]
                                      (let [z (pb/reify-formula (sat/AND act-lit l) ctx :neg)]
                                        (cond
                                          (false? z) acc
                                          (true? z) (conj acc [w true])
                                          :else (conj acc [w z]))))
                                    ts1
                                    pos-terms)]
                    [ts2 const-acc])))))
          [[] 0]
          active-pairs)
        cap-lin (flatten-linear-expr capacity domains)
        {cap-terms :terms cap-off :offset} (linear->pb-terms ctx cap-lin :>= :pos)
        ;; sum(lhs-terms) + lhs-const <= sum(cap-terms) + cap-off
        ;; <=> sum(lhs-terms) - sum(cap-terms) <= cap-off - lhs-const
        all-terms (into lhs-terms (map (fn [[w l]] [(-' w) l]) cap-terms))
        rhs (-' cap-off lhs-const)]
    (pb/post-formula (pb/<= all-terms rhs) ctx :pos)))

(def ^:private cumulative-time-horizon-limit 1000)

(defn- post-cumulative! [^FDCumulative c ctx]
  (let [starts (:starts c)
        durations (:durations c)
        resources (:resources c)
        capacity (:capacity c)
        n (clojure.core/count starts)
        [cap-lo0 cap-hi] (expr-bounds-in-ctx ctx capacity)
        _ (when (neg? cap-hi)
            (throw (ex-info (str "fd/cumulative requires non-negative capacity, got bounds ["
                                 cap-lo0 ", " cap-hi "]")
                            {:capacity capacity :bounds [cap-lo0 cap-hi]})))
        _ (when (neg? cap-lo0)
            (pb/post-formula (->FDRel :>= capacity 0) ctx :pos))
        cap-lo (max 0 cap-lo0)
        tasks (into []
                    (for [i (range n)
                          :let [dur (clojure.core/nth durations i)
                                res (clojure.core/nth resources i)
                                [s-lo s-hi] (expr-bounds-in-ctx ctx (clojure.core/nth starts i))
                                [d-lo0 d-hi] (expr-bounds-in-ctx ctx dur)
                                [r-lo0 r-hi] (expr-bounds-in-ctx ctx res)
                                _ (when (neg? d-hi)
                                    (throw (ex-info (str "fd/cumulative requires non-negative durations, got bounds ["
                                                         d-lo0 ", " d-hi "]")
                                                    {:index i :duration dur :bounds [d-lo0 d-hi]})))
                                _ (when (neg? r-hi)
                                    (throw (ex-info (str "fd/cumulative requires non-negative resources, got bounds ["
                                                         r-lo0 ", " r-hi "]")
                                                    {:index i :resource res :bounds [r-lo0 r-hi]})))
                                _ (when (neg? d-lo0)
                                    (pb/post-formula (->FDRel :>= dur 0) ctx :pos))
                                _ (when (neg? r-lo0)
                                    (pb/post-formula (->FDRel :>= res 0) ctx :pos))
                                d-lo (max 0 d-lo0)
                                r-lo (max 0 r-lo0)]
                          :when (and (pos? d-hi) (pos? r-hi))]
                      {:idx i
                       :start (clojure.core/nth starts i) :s-lo s-lo :s-hi s-hi
                       :dur dur :d-lo d-lo :d-hi d-hi
                       :res res :r-lo r-lo :r-hi r-hi
                       :end-hi (+' s-hi d-hi)}))]
    (when (seq tasks)
      (let [t-min (apply min (map :s-lo tasks))
            t-max (apply max (map :end-hi tasks))
            horizon (-' t-max t-min)]
        (if (clojure.core/<= horizon cumulative-time-horizon-limit)
          ;; Time-indexed decomposition (strong propagation with order encoding + native PB/card)
          (loop [t t-min]
            (when (clojure.core/< t t-max)
              (let [active (filterv (fn [{:keys [s-lo end-hi]}]
                                      (and (clojure.core/<= s-lo t) (clojure.core/< t end-hi)))
                                    tasks)
                    max-load (reduce +' 0 (map :r-hi active))]
                (when (clojure.core/> max-load cap-lo)
                  (let [pairs (mapv (fn [{:keys [start dur res]}]
                                      [res (task-active-at-time-lit ctx start dur t)])
                                    active)]
                    (post-weighted-active-sum-le! ctx pairs capacity))))
              (recur (inc' t))))
          ;; Event-point decomposition for huge horizons (> 1000): O(n^2) size independent of horizon!
          (doseq [tj tasks]
            (let [sj (:start tj)
                  dj (:dur tj)
                  others (filterv (fn [ti]
                                    (and (not= (:idx ti) (:idx tj))
                                         (clojure.core/<= (:s-lo ti) (:s-hi tj))
                                         (clojure.core/> (:end-hi ti) (:s-lo tj))))
                                  tasks)
                  max-load (reduce +' (:r-hi tj) (map :r-hi others))]
              (when (clojure.core/> max-load cap-lo)
                (let [self-act (if (pos? (:d-lo tj))
                                 true
                                 (pb/reify-formula (->FDRel :> dj 0) ctx :neg))
                      pairs (into [[(:res tj) self-act]]
                                  (for [ti others]
                                    [(:res ti)
                                     (pb/reify-formula (sat/AND (->FDRel :<= (:start ti) sj)
                                                                (->FDRel :> (+ (:start ti) (:dur ti)) sj))
                                                       ctx :neg)]))]
                  (post-weighted-active-sum-le! ctx pairs capacity))))))))))

;; ---------------------------------------------------------------------------
;; Phase 3 Lowering: Nonlinear Multiplication (FDMulConstr)
;; ---------------------------------------------------------------------------

(defn- var->shifted-unsigned-bits!
  "Return LSB-first bit vector representing (v - lo) >= 0 for FD var plan.
   Reuses existing BitLits when plan has :binary encoding; otherwise allocates fresh
   bits channeled to (v - lo) via a single linear PB equality."
  [ctx plan]
  (if (contains? (:encodings plan) :binary)
    (mapv #(->BitLit (:var plan) %) (range (long (:nbits plan))))
    (let [lo (dom-min (:dom plan))
          hi (dom-max (:dom plan))
          span (-' hi lo)
          nbits (max 1 (pb/bit-length span))
          bs (vec (repeatedly nbits #(pb/fresh-aux! ctx)))
          bit-terms (mapv (fn [j] [(pb/pow2 j) (clojure.core/nth bs j)]) (range nbits))
          {vts :terms} (var->linear-terms plan)
          all-terms (into bit-terms (map (fn [[w l]] [(-' w) l]) vts))]
      (pb/post-formula (pb/= all-terms 0) ctx :pos)
      bs)))

(defn- binary-plan->unsigned-bits!
  "For a :const or :binary plan with non-negative domain [lo, hi] (lo >= 0),
   return LSB-first bit vector representing exact unsigned value of the variable
   using pure SAT circuits (0 PB constraints)."
  [ctx plan]
  (let [lo (dom-min (:dom plan))
        hi (dom-max (:dom plan))]
    (if (clojure.core/= (:primary plan) :const)
      (bv/int->bits lo (max 1 (pb/bit-length lo)))
      (let [dbits (mapv #(->BitLit (:var plan) %) (range (long (:nbits plan))))]
        (if (zero? lo)
          dbits
          (let [w (max 1 (pb/bit-length hi))]
            (bv/add-unsigned-bits! ctx dbits (bv/int->bits lo w) w)))))))

(defn- post-mul! [^FDMulConstr c ctx]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)
          target (:target c)
          lhs (:lhs c)
          rhs (:rhs c)
          pt (get plans target)
          pl (get plans lhs)
          pr (get plans rhs)]
    ;; 1. Constant operand fast path (after Stage 1 domain tightening)
    (clojure.core/= (:primary pl) :const)
    (pb/post-formula (->FDRel := target (->FDMul [(dom-min (:dom pl)) rhs])) ctx :pos)

    (clojure.core/= (:primary pr) :const)
    (pb/post-formula (->FDRel := target (->FDMul [(dom-min (:dom pr)) lhs])) ctx :pos)

    ;; 2. Squaring fast path on direct-encoded variable (GAC!)
    (and (clojure.core/= lhs rhs) (contains? (:encodings pl) :direct))
    (do
      (doseq [v (:vals pl)]
        (pb/post-formula (sat/IMP (direct-eq-lit pl (long v))
                                  (->FDRel := target (*' v v)))
                         ctx :pos))
      (when (contains? (:encodings pt) :direct)
        (let [by-sq (group-by (fn [v] (*' v v)) (:vals pl))]
          (doseq [tv (:vals pt)]
            (let [sups (mapv #(direct-eq-lit pl (long %)) (get by-sq tv))]
              (if (empty? sups)
                (pb/emit-clause! ctx [(sat/negate (direct-eq-lit pt (long tv)))])
                (pb/emit-clause! ctx (into [(sat/negate (direct-eq-lit pt (long tv)))] sups))))))))

    ;; 3. Small direct-encoded operand fast path (|D| <= 16) -> linear case split
    :let [l-small? (and (contains? (:encodings pl) :direct) (clojure.core/<= (dom-size (:dom pl)) 16))
          r-small? (and (contains? (:encodings pr) :direct) (clojure.core/<= (dom-size (:dom pr)) 16))]
    (or l-small? r-small?)
    (let [[p-small other] (cond
                            (and l-small? r-small?)
                            (if (clojure.core/<= (dom-size (:dom pl)) (dom-size (:dom pr)))
                              [pl rhs]
                              [pr lhs])
                            l-small? [pl rhs]
                            :else [pr lhs])]
      (doseq [v (:vals p-small)]
        (pb/post-formula (sat/IMP (direct-eq-lit p-small (long v))
                                  (->FDRel := target (->FDMul [v other])))
                         ctx :pos)))

    ;; 4a. Pure-SAT non-negative binary shift-and-add multiplier (0 PB constraints!)
    :let [x-lo (dom-min (:dom pl))
          y-lo (dom-min (:dom pr))
          t-lo (dom-min (:dom pt))
          t-hi (dom-max (:dom pt))]
    (and (clojure.core/>= x-lo 0)
         (clojure.core/>= y-lo 0)
         (contains? (:encodings pl) :binary)
         (contains? (:encodings pr) :binary)
         (or (clojure.core/= (:primary pt) :const)
             (and (contains? (:encodings pt) :binary) (clojure.core/>= t-lo 0))))
    (if (neg? t-hi)
      (pb/ctx-unsat! ctx)
      (let [x-bits (binary-plan->unsigned-bits! ctx pl)
            y-bits (binary-plan->unsigned-bits! ctx pr)
            p-bits (bv/mul-unsigned-bits! ctx x-bits y-bits)
            t-bits (binary-plan->unsigned-bits! ctx pt)]
        (pb/post-formula (bv/eq-bits! p-bits t-bits) ctx :pos)))

    ;; 4b. General signed / mixed-encoding shift-and-add multiplier:
    ;;     target = (x_lo + dx)(y_lo + dy) = x_lo*y_lo + y_lo*dx + x_lo*dy + dx*dy
    :let [dx-bits (var->shifted-unsigned-bits! ctx pl)
          dy-bits (var->shifted-unsigned-bits! ctx pr)
          p-bits (bv/mul-unsigned-bits! ctx dx-bits dy-bits)
          {t-terms :terms} (var->linear-terms pt)
          {x-terms :terms} (var->linear-terms pl)
          {y-terms :terms} (var->linear-terms pr)
          terms0 (into (vec t-terms)
                       (concat (when-not (zero? y-lo)
                                 (map (fn [[w l]] [(-' (*' y-lo w)) l]) x-terms))
                               (when-not (zero? x-lo)
                                 (map (fn [[w l]] [(-' (*' x-lo w)) l]) y-terms))))
          [all-terms rhs]
          (reduce-kv (fn [[ts r] k pk]
                       (cond
                         (false? pk) [ts r]
                         (true? pk)  [ts (+' r (pb/pow2 k))]
                         :else       [(conj ts [(-' (pb/pow2 k)) pk]) r]))
                     [terms0 (-' (*' x-lo y-lo) t-lo)]
                     p-bits)]
    (pb/post-formula (pb/= all-terms rhs) ctx :pos)))

(defn- member->formula [^FDMember m ctx]
  (b/cond
    :let [{:keys [plans]} (fd-ctx ctx)
          e (:expr m)
          vals (:vals m)
          plan (get plans e)]
    (nil? plan) (apply sat/OR (map #(->FDRel := e %) vals))
    (clojure.core/= (:primary plan) :const) (contains? vals (dom-min (:dom plan)))
    (not (contains? (:encodings plan) :direct)) (apply sat/OR (map #(->FDRel := e %) vals))
    :let [matching (filterv #(contains? vals %) (:vals plan))]
    (empty? matching) false
    (clojure.core/= (clojure.core/count matching) (clojure.core/count (:vals plan))) true
    (apply sat/OR (map #(direct-eq-lit plan %) matching))))

(extend-protocol pb/IBooleanFormula
  FDRel
  (post-formula [this ctx polarity]
    (if (fd-collect-only? ctx)
      (pb/record-formula-user-bools! this ctx)
      (post-fd-rel! this ctx polarity)))
  (reify-formula [this ctx polarity]
    (if (fd-collect-only? ctx)
      (do (pb/record-formula-user-bools! this ctx) (pb/fresh-aux! ctx))
      (reify-fd-rel! this ctx polarity)))

  FDMember
  (post-formula [this ctx polarity]
    (if (fd-collect-only? ctx)
      (pb/record-formula-user-bools! this ctx)
      (pb/post-formula (member->formula this ctx) ctx polarity)))
  (reify-formula [this ctx polarity]
    (if (fd-collect-only? ctx)
      (do (pb/record-formula-user-bools! this ctx) (pb/fresh-aux! ctx))
      (pb/reify-formula (member->formula this ctx) ctx polarity)))

  FDCount
  (post-formula [this ctx polarity]
    (if (fd-collect-only? ctx)
      (pb/record-formula-user-bools! this ctx)
      (pb/post-formula (count->rel this) ctx polarity)))
  (reify-formula [this ctx polarity]
    (if (fd-collect-only? ctx)
      (do (pb/record-formula-user-bools! this ctx) (pb/fresh-aux! ctx))
      (pb/reify-formula (count->rel this) ctx polarity)))

  FDAllDifferent
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-all-different! this ctx)
      (throw (ex-info "Negated/reified all-different is not supported" {:constraint this}))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified all-different is not supported" {:constraint this})))

  FDGCC
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (do
        (doseq [[v cnt] (:val-counts this)]
          (pb/post-formula (count->rel (->FDCount (:exprs this) v cnt)) ctx :pos))
        (when (:closed? this)
          (let [allowed (map first (:val-counts this))]
            (if (every? integer? allowed)
              (let [vset (into (sorted-set) (map long) allowed)]
                (doseq [e (:exprs this)]
                  (pb/post-formula (->FDMember e vset) ctx :pos)))
              (doseq [e (:exprs this)]
                (pb/post-formula (apply sat/OR (map #(->FDRel := e %) allowed)) ctx :pos))))))
      (throw (ex-info "Negated/reified cardinality is not supported" {:constraint this}))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified cardinality is not supported" {:constraint this})))

  FDElement
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-element! this ctx)
      (throw (ex-info "Negated/reified element is not supported" {:constraint this}))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified element is not supported" {:constraint this})))

  FDTable
  (post-formula [this ctx polarity]
    (let [pos? (if (clojure.core/= polarity :pos) (:positive? this) (not (:positive? this)))]
      (if pos?
        (post-table-in! this ctx)
        (post-table-notin! this ctx))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified table-in/table-notin is not supported" {:constraint this})))

  FDMinConstr
  (post-formula [this ctx _polarity]
    (post-min-max! (:target this) (:exprs this) true ctx))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Internal FDMinConstr cannot be reified directly" {:constraint this})))

  FDMaxConstr
  (post-formula [this ctx _polarity]
    (post-min-max! (:target this) (:exprs this) false ctx))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Internal FDMaxConstr cannot be reified directly" {:constraint this})))

  FDAbsConstr
  (post-formula [this ctx _polarity]
    (post-abs! this ctx))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Internal FDAbsConstr cannot be reified directly" {:constraint this})))

  FDMulConstr
  (post-formula [this ctx _polarity]
    (post-mul! this ctx))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Internal FDMulConstr cannot be reified directly" {:constraint this})))

  FDLex
  (post-formula [this ctx polarity]
    (post-lex! this ctx polarity))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified lex</lex<= is not supported" {:constraint this})))

  FDDisjunctive
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-disjunctive! this ctx)
      (throw (ex-info "Negated/reified disjunctive is not supported" {:constraint this}))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified disjunctive is not supported" {:constraint this})))

  FDDiffn
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-diffn! this ctx)
      (throw (ex-info "Negated/reified diffn is not supported" {:constraint this}))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified diffn is not supported" {:constraint this})))

  FDCumulative
  (post-formula [this ctx polarity]
    (if (clojure.core/= polarity :pos)
      (post-cumulative! this ctx)
      (throw (ex-info "Negated/reified cumulative is not supported" {:constraint this}))))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified cumulative is not supported" {:constraint this})))

  FDGraphConstraint
  (post-formula [this _ctx _polarity]
    (throw (ex-info "Negated/reified graph constraints are not supported" {:constraint this})))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified graph constraints are not supported" {:constraint this})))

  FDCircuit
  (post-formula [this _ctx _polarity]
    (throw (ex-info "Negated/reified circuit/subcircuit is not supported" {:constraint this})))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified circuit/subcircuit is not supported" {:constraint this})))

  FDRegular
  (post-formula [this _ctx _polarity]
    (throw (ex-info "Negated/reified regular is not supported" {:constraint this})))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified regular is not supported" {:constraint this})))

  FDNValue
  (post-formula [this _ctx _polarity]
    (throw (ex-info "Negated/reified nvalue is not supported" {:constraint this})))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified nvalue is not supported" {:constraint this})))

  FDAssignment
  (post-formula [this _ctx _polarity]
    (throw (ex-info "Negated/reified assignment is not supported" {:constraint this})))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified assignment is not supported" {:constraint this})))

  FDValuePrecede
  (post-formula [this _ctx _polarity]
    (throw (ex-info "Negated/reified value-precede is not supported" {:constraint this})))
  (reify-formula [this _ctx _polarity]
    (throw (ex-info "Reified value-precede is not supported" {:constraint this}))))

(defn- validate-and-collect-fd-arith! [expr ctx]
  (if (fd-collect-only? ctx)
    (doseq [b (persistent! (collect-bool-vars-in-fd-arg expr (transient #{})))]
      (pb/record-user-bool! ctx b))
    (let [{:keys [domains]} (fd-ctx ctx)
          lin (flatten-linear-expr expr domains)]
      (doseq [[_ bexpr] (:bool-terms lin)]
        (pb/record-formula-user-bools! bexpr ctx)))))

(extend-protocol pb/IUserBoolCollector
  DomainDecl
  (record-formula-user-bools! [this _ctx]
    (reject-decl-in-bool-pos! this))
  BoolDecl
  (record-formula-user-bools! [this _ctx]
    (reject-decl-in-bool-pos! this))
  FDRel
  (record-formula-user-bools! [this ctx]
    (validate-and-collect-fd-arith! (:lhs this) ctx)
    (validate-and-collect-fd-arith! (:rhs this) ctx))
  FDMember
  (record-formula-user-bools! [this ctx]
    (validate-and-collect-fd-arith! (:expr this) ctx))
  FDCount
  (record-formula-user-bools! [this ctx]
    (doseq [e (:exprs this)]
      (validate-and-collect-fd-arith! e ctx))
    (validate-and-collect-fd-arith! (:val this) ctx)
    (validate-and-collect-fd-arith! (:cnt this) ctx)))

(extend-protocol pb/IGuardedDirect
  FDRel
  (try-post-guarded! [this ctx guard-lits polarity]
    (let [{:keys [domains plans]} (fd-ctx ctx)
          op (if (clojure.core/= polarity :pos) (:op this) (flip-rel-op (:op this)))
          lin (flatten-linear-expr (->FDSub (:lhs this) [(:rhs this)]) domains)]
      (if-let [{:keys [terms k norm-op]} (normalize-unit-order-terms plans lin op 2)]
        (if (clojure.core/= norm-op :<=)
          (let [[[p1 c1] [p2 c2]] terms]
            (emit-guarded-order-2var-le! ctx guard-lits p1 c1 p2 c2 k)
            true)
          false)
        (if-let [{:keys [terms k norm-op]} (extract-small-three-order-terms plans lin op)]
          (if (clojure.core/= norm-op :<=)
            (let [[[p0 c0] [p1 c1] [p2 c2]] terms]
              (emit-guarded-order-3var-le! ctx guard-lits p0 c0 p1 c1 p2 c2 k)
              true)
            false)
          false)))))

;; Participate in zero-Tseitin guarded PB inside (IMP p (fd/<= ...)) and (OR p (fd/< ...))!
;; Return nil for 2-var order-encoded differences so they lower to pure ternary order clauses.
(extend-protocol pb/IGuardedPB
  FDRel
  (single-pb-ineq? [this]
    (contains? #{:< :<= :> :>=} (:op this)))
  (as-norm-ge [this ctx polarity]
    (b/cond
      :let [{:keys [domains plans]} (fd-ctx ctx)
            op (if (clojure.core/= polarity :pos) (:op this) (flip-rel-op (:op this)))
            lin (flatten-linear-expr (->FDSub (:lhs this) [(:rhs this)]) domains)]
      ;; Let 1-var and 2-var order-encoded or binary-encoded inequalities use pure SAT clauses (0 PB!)
      (and (clojure.core/= (clojure.core/count (:var-coeffs lin)) 1)
           (empty? (:bool-terms lin))
           (let [p (get plans (key (first (:var-coeffs lin))))]
             (or (contains? (:encodings p) :order)
                 (clojure.core/= (:primary p) :binary))))
      nil
      (or (some? (normalize-unit-order-terms plans lin op 2))
          (some? (extract-small-three-order-terms plans lin op))
          (some? (extract-small-binary-linear plans lin op)))
      nil
      :let [{:keys [terms offset]} (linear->pb-terms ctx lin op :pos)
            pbc (rel->pb-constraint terms offset op)]
      (pb/as-norm-ge pbc ctx :pos))))

;; ---------------------------------------------------------------------------
;; Stage 4 & 5: Compilation, Solving, Enumeration, Decoding
;; ---------------------------------------------------------------------------

(defn- compile-fd-objective [ctx sense obj-expr]
  (let [{:keys [domains]} (fd-ctx ctx)
        lin (flatten-linear-expr obj-expr domains)
        {:keys [terms offset]} (linear->pb-terms ctx lin := :both)]
    {:sense sense
     :terms terms
     :offset offset}))

(defn- decode-fd-var-arr
  "Fast primitive-array variant of decode-fd-var for CEGAR callbacks."
  [plan sym->int ^booleans pos-arr]
  (let [var-true? (fn [v]
                    (let [id (int (get sym->int v))]
                      (aget pos-arr id)))]
    (case (:primary plan)
      :const (dom-min (:dom plan))

      :direct
      (let [vals (:vals plan)]
        (if (clojure.core/= (clojure.core/count vals) 2)
          (if (var-true? (->DirectLit (:var plan) (second vals)))
            (second vals)
            (first vals))
          (loop [vs (seq vals)]
            (let [val (first vs)]
              (if (var-true? (->DirectLit (:var plan) val))
                val
                (recur (next vs)))))))

      :order
      (let [vals (:vals plan)
            v (:var plan)
            limit (dec (clojure.core/count vals))]
        (loop [i 0]
          (if (clojure.core/< i limit)
            (let [val (clojure.core/nth vals i)]
              (if (var-true? (->OrderLit v val))
                val
                (recur (inc i))))
            (peek vals))))

      :binary
      (let [lb (long (:lo plan))
            v (:var plan)
            nbits (long (:nbits plan))
            total (reduce (fn [acc j]
                            (if (var-true? (->BitLit v j))
                              (+' acc (pb/pow2 j))
                              acc))
                          lb
                          (range nbits))]
        (pb/->num total)))))

(defn- primary-neq-int-lits
  "Return vector of integer DIMACS literals whose disjunction asserts (var != val)
   using only the primary encoding literals of `plan`."
  [plan sym-lit->int ^long val]
  (case (:primary plan)
    :const []
    :direct
    (let [il (sym-lit->int (direct-eq-lit plan val))]
      (if (integer? il) [(clojure.core/- (int il))] []))
    :order
    (let [le-prev (order-lt-lit plan val)
          gt-val (lit-not (order-le-lit plan val))
          l1 (sym-lit->int le-prev)
          l2 (sym-lit->int gt-val)]
      (cond-> []
        (integer? l1) (conj (int l1))
        (integer? l2) (conj (int l2))))
    :binary
    (into []
          (keep (fn [bl]
                  (let [il (sym-lit->int bl)]
                    (when (integer? il) (clojure.core/- (int il))))))
          (binary-bit-lits plan val))))

(defn- find-undirected-cycle-clauses
  "Iterative DFS over active undirected edges; returns vector of cycle-breaking clauses [(!e1 ... !em)]."
  [^long n int-edges lit-true?]
  (let [adj (object-array n)
        _ (dotimes [i n] (aset adj i (java.util.ArrayList.)))
        _ (dotimes [eidx (clojure.core/count int-edges)]
            (let [[u v el] (clojure.core/nth int-edges eidx)]
              (when (lit-true? el)
                (.add ^java.util.ArrayList (aget adj (int u)) [(int v) el (int eidx)])
                (.add ^java.util.ArrayList (aget adj (int v)) [(int u) el (int eidx)]))))
        ^ints parent (int-array n -1)
        ^ints parent-edge (int-array n 0)
        ^ints parent-eidx (int-array n -1)
        ^ints depth (int-array n -1)
        clauses (transient [])]
    (dotimes [start n]
      (when (and (clojure.core/= (aget depth start) -1)
                 (pos? (.size ^java.util.ArrayList (aget adj start))))
        (aset depth start 0)
        (let [stack (java.util.ArrayList.)]
          (.add stack (int-array [start 0]))
          (while (pos? (.size stack))
            (let [^ints frame (.get stack (dec (.size stack)))
                  cur (aget frame 0)
                  idx (aget frame 1)
                  ^java.util.ArrayList nbrs (aget adj cur)]
              (if (clojure.core/< idx (.size nbrs))
                (do
                  (aset frame 1 (inc idx))
                  (let [[nb el eidx] (.get nbrs idx)]
                    (when (not= (int eidx) (aget parent-eidx cur))
                      (let [nb-d (aget depth (int nb))]
                        (cond
                          (clojure.core/= nb-d -1)
                          (do
                            (aset parent (int nb) cur)
                            (aset parent-edge (int nb) (int (if (integer? el) (int el) 0)))
                            (aset parent-eidx (int nb) (int eidx))
                            (aset depth (int nb) (inc (aget depth cur)))
                            (.add stack (int-array [(int nb) 0])))

                          (clojure.core/< nb-d (aget depth cur))
                          (let [cl (transient (if (integer? el) [(clojure.core/- (int el))] []))]
                            (loop [x cur]
                              (when (not= x (int nb))
                                (let [pe (aget parent-edge x)]
                                  (when (not= pe 0)
                                    (conj! cl (clojure.core/- pe))))
                                (recur (aget parent x))))
                            (conj! clauses (persistent! cl))))))))
                (.remove stack (dec (.size stack)))))))))
    (persistent! clauses)))

(defn- find-directed-cycle-clauses
  "Iterative 3-color DFS over active directed edges; returns vector of cycle-breaking clauses [(!e1 ... !em)]."
  [^long n int-edges lit-true?]
  (let [adj (object-array n)
        _ (dotimes [i n] (aset adj i (java.util.ArrayList.)))
        _ (doseq [[u v el] int-edges]
            (when (lit-true? el)
              (.add ^java.util.ArrayList (aget adj (int u)) [(int v) el])))
        ^ints color (int-array n 0) ;; 0=white, 1=gray, 2=black
        ^ints parent (int-array n -1)
        ^ints parent-edge (int-array n 0)
        clauses (transient [])]
    (dotimes [start n]
      (when (and (clojure.core/= (aget color start) 0)
                 (pos? (.size ^java.util.ArrayList (aget adj start))))
        (aset color start 1)
        (let [stack (java.util.ArrayList.)]
          (.add stack (int-array [start 0]))
          (while (pos? (.size stack))
            (let [^ints frame (.get stack (dec (.size stack)))
                  cur (aget frame 0)
                  idx (aget frame 1)
                  ^java.util.ArrayList nbrs (aget adj cur)]
              (if (clojure.core/< idx (.size nbrs))
                (do
                  (aset frame 1 (inc idx))
                  (let [[nb el] (.get nbrs idx)
                        nb-c (aget color (int nb))]
                    (cond
                      (clojure.core/= nb-c 0)
                      (do
                        (aset color (int nb) 1)
                        (aset parent (int nb) cur)
                        (aset parent-edge (int nb) (int (if (integer? el) (int el) 0)))
                        (.add stack (int-array [(int nb) 0])))

                      (clojure.core/= nb-c 1)
                      (let [cl (transient (if (integer? el) [(clojure.core/- (int el))] []))]
                        (loop [x cur]
                          (when (not= x (int nb))
                            (let [pe (aget parent-edge x)]
                              (when (not= pe 0)
                                (conj! cl (clojure.core/- pe))))
                            (recur (aget parent x))))
                        (conj! clauses (persistent! cl))))))
                (do
                  (aset color cur 2)
                  (.remove stack (dec (.size stack))))))))))
    (persistent! clauses)))

(defn- compile-lazy-graph-cuts-fn
  "Build a fast integer-level CEGAR callback (fn [raw-model] nil | {:clauses [...] :cards [...]})
   for all lazy graph/circuit constraints (:hcp, :connected, :path, :tree, :acyclic, :circuit, :subcircuit).
   Returns nil if lazy-graphs is empty."
  [lazy-graphs plans sym->int num-vars]
  (when (seq lazy-graphs)
    (let [nvars-total (int (or num-vars 0))
          sym-lit->int (fn [l]
                         (cond
                           (true? l) true
                           (false? l) false
                           (sat/not? l) (when-let [id (get sym->int (:literal l))] (clojure.core/- (int id)))
                           :else (when-let [id (get sym->int l)] (int id))))
          compiled-specs
          (mapv (fn [{:keys [kind n base succs node-lits simple-edges multigraph?]}]
                  (if (or (clojure.core/= kind :circuit) (clojure.core/= kind :subcircuit))
                    (let [s-info (mapv (fn [s]
                                         (if (integer? s)
                                           {:const (long s)}
                                           (let [p (get plans s)]
                                             {:plan p
                                              :direct? (contains? (:encodings p) :direct)})))
                                       succs)]
                      {:kind kind
                       :n (int n)
                       :base (long base)
                       :succs s-info})
                    (let [int-nodes (mapv sym-lit->int node-lits)
                          int-edges (into []
                                          (keep (fn [[u v el]]
                                                  (let [il (sym-lit->int el)]
                                                    (when (and (some? il) (not (false? il)))
                                                      [(int u) (int v) il]))))
                                          simple-edges)]
                      {:kind kind
                       :n (int n)
                       :multigraph? (boolean multigraph?)
                       :int-nodes int-nodes
                       :int-edges int-edges})))
                lazy-graphs)]
      (fn [raw-model]
        (let [^booleans pos-arr (boolean-array (inc nvars-total))
              _ (doseq [l raw-model]
                  (let [li (int l)]
                    (when (and (pos? li) (clojure.core/<= li nvars-total))
                      (aset pos-arr li true))))
              lit-true? (fn [il]
                          (cond
                            (true? il) true
                            (false? il) false
                            (nil? il) false
                            :else (let [i (int il)]
                                    (if (pos? i)
                                      (aget pos-arr i)
                                      (not (aget pos-arr (clojure.core/- i)))))))
              guard-neg (fn [il]
                          (when-not (true? il)
                            (clojure.core/- (int il))))
              clauses (transient [])
              cards (transient [])]
          (doseq [{:keys [kind n base succs multigraph? int-nodes int-edges]} compiled-specs]
            (cond
              ;; Circuit / Subcircuit: O(n) cycle extraction + cutset / primary-literal subtour elimination
              (or (clojure.core/= kind :circuit) (clojure.core/= kind :subcircuit))
              (let [sub? (clojure.core/= kind :subcircuit)
                    ^ints next-of (int-array n)
                    _ (dotimes [i n]
                        (let [info (clojure.core/nth succs i)
                              v (if-let [cv (:const info)]
                                  cv
                                  (long (decode-fd-var-arr (:plan info) sym->int pos-arr)))]
                          (aset next-of i (int (-' v base)))))
                    ^booleans seen (boolean-array n)
                    cycles (loop [i 0 acc []]
                             (if (clojure.core/< i n)
                               (if (aget seen i)
                                 (recur (inc i) acc)
                                 (let [cyc (loop [cur i members []]
                                             (if (aget seen cur)
                                               members
                                               (do
                                                 (aset seen cur true)
                                                 (recur (aget next-of cur) (conj members cur)))))]
                                   (recur (inc i) (conj acc cyc))))
                               acc))
                    target-cycles (if sub?
                                    (filterv #(clojure.core/>= (clojure.core/count %) 2) cycles)
                                    cycles)
                    ncycs (clojure.core/count target-cycles)]
                (when (clojure.core/>= ncycs 2)
                  (dotimes [cid ncycs]
                    (let [cyc (clojure.core/nth target-cycles cid)
                          cyc-set (set cyc)
                          other (clojure.core/nth target-cycles (clojure.core/rem (inc cid) ncycs))
                          all-direct? (every? (fn [i]
                                                (let [info (clojure.core/nth succs i)]
                                                  (or (some? (:const info)) (:direct? info))))
                                              cyc)]
                      (if (and (not sub?) all-direct?)
                        ;; Strong cutset clause for direct-encoded circuit: at least one node in cyc exits cyc
                        (let [cut (into []
                                        (for [i cyc
                                              :let [info (clojure.core/nth succs i)]
                                              :when (nil? (:const info))
                                              :let [p (:plan info)]
                                              val (:vals p)
                                              :let [j (-' (long val) base)]
                                              :when (not (contains? cyc-set j))
                                              :let [il (sym-lit->int (direct-eq-lit p (long val)))]
                                              :when (integer? il)]
                                          (int il)))]
                          (conj! clauses cut))
                        (if (and sub? all-direct?
                                 (let [w-info (clojure.core/nth succs (first other))]
                                   (or (some? (:const w-info)) (:direct? w-info))))
                          ;; Strong guarded cutset clause for direct-encoded subcircuit
                          (let [u (first cyc)
                                w (first other)
                                self-lit (fn [idx]
                                           (let [info (clojure.core/nth succs idx)]
                                             (when-let [p (:plan info)]
                                               (let [sv (clojure.core/+ base (long idx))]
                                                 (when (contains? (:val-set p) sv)
                                                   (let [il (sym-lit->int (direct-eq-lit p sv))]
                                                     (when (integer? il) (int il))))))))
                                gu (self-lit u)
                                gw (self-lit w)
                                guards (cond-> [] gu (conj gu) gw (conj gw))
                                cut (into guards
                                          (for [i cyc
                                                :let [info (clojure.core/nth succs i)]
                                                :when (nil? (:const info))
                                                :let [p (:plan info)]
                                                val (:vals p)
                                                :let [j (-' (long val) base)]
                                                :when (not (contains? cyc-set j))
                                                :let [il (sym-lit->int (direct-eq-lit p (long val)))]
                                                :when (integer? il)]
                                            (int il)))]
                            (conj! clauses cut))
                          ;; Primary-literal cycle-blocking clause (works for binary/order/mixed)
                          (let [block-cyc (fn [members]
                                            (into []
                                                  (mapcat (fn [i]
                                                            (let [info (clojure.core/nth succs i)]
                                                              (when-let [p (:plan info)]
                                                                (primary-neq-int-lits p sym-lit->int
                                                                                      (clojure.core/+ base (long (aget next-of i))))))))
                                                  members))]
                            (if sub?
                              (conj! clauses (into (block-cyc cyc) (block-cyc other)))
                              (conj! clauses (block-cyc cyc))))))))))

              ;; Undirected forest acyclicity: break every active cycle
              (clojure.core/= kind :acyclic-undir)
              (doseq [cl (find-undirected-cycle-clauses n int-edges lit-true?)]
                (conj! clauses cl))

              ;; Directed DAG / directed tree (arborescence): break every active directed cycle
              (or (clojure.core/= kind :acyclic-dir) (clojure.core/= kind :tree-dir))
              (doseq [cl (find-directed-cycle-clauses n int-edges lit-true?)]
                (conj! clauses cl))

              ;; Connectivity-based constraints (:connected-dir, :connected-undir, :tree-undir, :hcp-undir, :hcp-dir, :path-undir, :path-dir)
              :else
              (let [on-verts (into [] (filter #(lit-true? (clojure.core/nth int-nodes %))) (range n))]
                (when (clojure.core/>= (clojure.core/count on-verts) 2)
                  (if (clojure.core/= kind :connected-dir)
                    ;; Directed strong connectivity: check forward & backward reachability from u0
                    (let [on-set (set on-verts)
                          u0 (or (first (filter #(true? (clojure.core/nth int-nodes %)) on-verts))
                                 (first on-verts))
                          [fwd-adj bwd-adj]
                          (reduce (fn [[fa ba] [u v el]]
                                    (if (and (contains? on-set u) (contains? on-set v) (lit-true? el))
                                      [(update fa u (fnil conj []) v)
                                       (update ba v (fnil conj []) u)]
                                      [fa ba]))
                                  [{} {}]
                                  int-edges)
                          bfs-set (fn [start adj]
                                    (loop [q (conj clojure.lang.PersistentQueue/EMPTY start)
                                           seen #{start}]
                                      (if-let [cur (peek q)]
                                        (let [nbrs (remove seen (get adj cur))]
                                          (recur (into (pop q) nbrs) (into seen nbrs)))
                                        seen)))
                          fwd (bfs-set u0 fwd-adj)
                          bwd (bfs-set u0 bwd-adj)
                          g-u0 (guard-neg (clojure.core/nth int-nodes u0))]
                      (when (clojure.core/< (clojure.core/count fwd) (clojure.core/count on-verts))
                        (let [unreach (filterv #(not (contains? fwd %)) on-verts)
                              w (or (first (filter #(true? (clojure.core/nth int-nodes %)) unreach))
                                    (first unreach))
                              g-w (guard-neg (clojure.core/nth int-nodes w))
                              guards (cond-> [] g-u0 (conj g-u0) g-w (conj g-w))
                              out-cut (into guards
                                            (keep (fn [[u v el]]
                                                    (when (and (contains? fwd u) (not (contains? fwd v)) (integer? el))
                                                      (int el))))
                                            int-edges)]
                          (conj! clauses out-cut)))
                      (when (clojure.core/< (clojure.core/count bwd) (clojure.core/count on-verts))
                        (let [unreach (filterv #(not (contains? bwd %)) on-verts)
                              w (or (first (filter #(true? (clojure.core/nth int-nodes %)) unreach))
                                    (first unreach))
                              g-w (guard-neg (clojure.core/nth int-nodes w))
                              guards (cond-> [] g-u0 (conj g-u0) g-w (conj g-w))
                              in-cut (into guards
                                           (keep (fn [[u v el]]
                                                   (when (and (not (contains? bwd u)) (contains? bwd v) (integer? el))
                                                     (int el))))
                                           int-edges)]
                          (conj! clauses in-cut))))
                    ;; Weakly/undirected connected components (covers :hcp-undir, :hcp-dir, :connected-undir, :tree-undir, :path-undir, :path-dir)
                    (let [adj (reduce (fn [m [u v el]]
                                        (if (lit-true? el)
                                          (-> m
                                              (update u (fnil conj []) v)
                                              (update v (fnil conj []) u))
                                          m))
                                      {}
                                      int-edges)
                          ^ints comp-id (int-array n -1)
                          comps (loop [vs (seq on-verts)
                                       cid 0
                                       acc []]
                                  (if-let [v (first vs)]
                                    (if (not= (aget comp-id (int v)) -1)
                                      (recur (next vs) cid acc)
                                      (let [_ (aset comp-id (int v) (int cid))
                                            comp (loop [q (conj clojure.lang.PersistentQueue/EMPTY v)
                                                        members [v]]
                                                   (if-let [cur (peek q)]
                                                     (let [nexts (filterv (fn [nb]
                                                                            (and (clojure.core/= (aget comp-id (int nb)) -1)
                                                                                 (lit-true? (clojure.core/nth int-nodes nb))))
                                                                          (get adj cur))]
                                                       (doseq [nb nexts]
                                                         (aset comp-id (int nb) (int cid)))
                                                       (recur (into (pop q) nexts) (into members nexts)))
                                                     members))]
                                        (recur (next vs) (inc cid) (conj acc comp))))
                                    acc))
                          ncomps (clojure.core/count comps)]
                      (when (clojure.core/>= ncomps 2)
                        (let [witnesses (mapv (fn [members]
                                                (or (first (filter #(true? (clojure.core/nth int-nodes %)) members))
                                                    (first members)))
                                              comps)
                              other-witness (fn [cid]
                                              (or (first (for [j (range ncomps)
                                                               :when (and (not= j cid)
                                                                          (true? (clojure.core/nth int-nodes (clojure.core/nth witnesses j))))]
                                                           (clojure.core/nth witnesses j)))
                                                  (clojure.core/nth witnesses (clojure.core/rem (inc cid) ncomps))))]
                          (if (clojure.core/= kind :hcp-dir)
                            ;; Single O(m) pass collecting out-cuts and in-cuts per component
                            (let [out-cuts (object-array ncomps)
                                  in-cuts  (object-array ncomps)
                                  _ (dotimes [i ncomps]
                                      (aset out-cuts i (java.util.ArrayList.))
                                      (aset in-cuts i (java.util.ArrayList.)))
                                  _ (doseq [[u v el] int-edges]
                                      (when (integer? el)
                                        (let [cu (aget comp-id (int u))
                                              cv (aget comp-id (int v))]
                                          (when (not= cu cv)
                                            (when (clojure.core/>= cu 0)
                                              (.add ^java.util.ArrayList (aget out-cuts cu) el))
                                            (when (clojure.core/>= cv 0)
                                              (.add ^java.util.ArrayList (aget in-cuts cv) el))))))]
                              (dotimes [cid ncomps]
                                (let [u (clojure.core/nth witnesses cid)
                                      w (other-witness cid)
                                      g-u (guard-neg (clojure.core/nth int-nodes u))
                                      g-w (guard-neg (clojure.core/nth int-nodes w))
                                      guards (cond-> [] g-u (conj g-u) g-w (conj g-w))]
                                  (conj! clauses (into guards ^java.util.ArrayList (aget out-cuts cid)))
                                  (conj! clauses (into guards ^java.util.ArrayList (aget in-cuts cid))))))
                            ;; Undirected cutset per component (single O(m) pass)
                            (let [cuts-arr (object-array ncomps)
                                  _ (dotimes [i ncomps] (aset cuts-arr i (java.util.ArrayList.)))
                                  _ (doseq [[u v el] int-edges]
                                      (when (integer? el)
                                        (let [cu (aget comp-id (int u))
                                              cv (aget comp-id (int v))]
                                          (when (not= cu cv)
                                            (when (clojure.core/>= cu 0)
                                              (.add ^java.util.ArrayList (aget cuts-arr cu) el))
                                            (when (clojure.core/>= cv 0)
                                              (.add ^java.util.ArrayList (aget cuts-arr cv) el))))))]
                              (dotimes [cid ncomps]
                                (let [u (clojure.core/nth witnesses cid)
                                      w (other-witness cid)
                                      g-u (guard-neg (clojure.core/nth int-nodes u))
                                      g-w (guard-neg (clojure.core/nth int-nodes w))
                                      guards (cond-> [] g-u (conj g-u) g-w (conj g-w))
                                      cut-lits (vec ^java.util.ArrayList (aget cuts-arr cid))]
                                  (cond
                                    (and (clojure.core/= kind :hcp-undir) (not multigraph?) (empty? guards))
                                    (if (clojure.core/< (clojure.core/count cut-lits) 2)
                                      (conj! clauses [])
                                      (conj! cards (sat/at-least 2 cut-lits)))

                                    (and (clojure.core/= kind :hcp-undir) (not multigraph?) (clojure.core/<= (clojure.core/count cut-lits) 1))
                                    (conj! clauses guards)

                                    :else
                                    (conj! clauses (into guards cut-lits)))))))))))))))
          (let [cls (persistent! clauses)
                cds (persistent! cards)]
            (when (or (seq cls) (seq cds))
              {:clauses cls :cards cds})))))))

(defn- compile-sat-opt-spec
  "When optimizing a single :order or :binary FD variable on a pure-SAT problem (0 PB constraints),
   return a pure-SAT binary-search spec for pb/solve-ir, or nil."
  [obj-sense obj-expr plans sym->int]
  (when (and obj-sense (contains? plans obj-expr))
    (let [plan (get plans obj-expr)]
      (cond
        (and (contains? (:encodings plan) :order)
             (clojure.core/>= (clojure.core/count (:vals plan)) 2))
        (let [vals (:vals plan)
              le-lits (mapv #(get sym->int (->OrderLit obj-expr %)) (pop vals))]
          (when (every? some? le-lits)
            {:kind :order
             :sense obj-sense
             :vals vals
             :le-lits (mapv int le-lits)}))

        (clojure.core/= (:primary plan) :binary)
        (let [nbits (long (:nbits plan))
              blits (mapv #(get sym->int (->BitLit obj-expr %)) (range nbits))]
          (when (every? some? blits)
            {:kind :binary
             :sense obj-sense
             :lo (:lo plan)
             :hi (:hi plan)
             :bit-lits (mapv int blits)}))))))

(defn- compile-fd-problem [raw-items opts]
  (b/cond
    :let [items (if (sequential? raw-items) raw-items [raw-items])
          obj-sense (cond (some? (:minimize opts)) :min
                          (some? (:maximize opts)) :max
                          :else nil)
          obj-expr (cond (some? (:minimize opts)) (:minimize opts)
                         (some? (:maximize opts)) (:maximize opts)
                         :else nil)
          stage1 (preprocess-stage1 items obj-expr opts)]
    (:unsat? stage1) stage1
    :let [{:keys [domains constraints graphs lazy-graphs graph-bool-vars declared-bool-vars bool-vars]} stage1
          obj-expr' (:obj-expr stage1)
          usage0 (analyze-var-usage constraints domains obj-expr')
          usage (if (and obj-sense (contains? domains obj-expr'))
                  (update usage0 obj-expr' (fnil conj #{}) :order)
                  usage0)
          plans (into {} (for [[v info] domains]
                           [v (plan-var-encoding v info (get usage v))]))
          user-fd-vars (into [] (keep (fn [[v info]] (when (:user? info) v))) domains)
          pids (IdentityHashMap. (clojure.core/count plans))
          ctx (pb/make-int-compile-ctx {:domains domains :plans plans :plan-ids pids})]
    ;; Pre-allocate contiguous SAT variable IDs per FD plan, record bools, emit axioms & constraints
    :do (binding [*known-bool-vars* bool-vars]
          (init-plan-ids! ctx plans pids)
          (doseq [dbv declared-bool-vars]
            (pb/record-user-bool! ctx dbv))
          (doseq [gbv graph-bool-vars]
            (pb/record-user-bool! ctx gbv))
          (doseq [bv bool-vars]
            (pb/record-user-bool! ctx bv))
          (doseq [[_ plan] plans]
            (emit-domain-axioms! ctx plan))
          (doseq [c constraints]
            (pb/post-formula c ctx :pos)))
    ;; Compile optional optimization objective & finalize integer IR directly (zero second pass!)
    :let [obj-spec (when obj-sense
                     (binding [*known-bool-vars* bool-vars]
                       (compile-fd-objective ctx obj-sense obj-expr')))
          mapped (pb/finalize-int-ir ctx obj-spec nil)
          _ (when-let [collision (some (fn [b] (when (contains? domains b) b)) (:user-bools mapped))]
              (throw (ex-info (str "Variable key cannot be used as both an FD integer variable and a Boolean variable: "
                                   (pr-str collision))
                              {:var collision})))
          sat-opt (when (and obj-sense
                             (not (:unsat? (:ir mapped)))
                             (empty? (:pbs (:ir mapped))))
                    (compile-sat-opt-spec obj-sense obj-expr' plans (:sym->int mapped)))
          lazy-cuts-fn (when-not (:unsat? (:ir mapped))
                         (compile-lazy-graph-cuts-fn lazy-graphs plans (:sym->int mapped) (:num-vars (:ir mapped))))]
    (assoc mapped
           :unsat? (:unsat? (:ir mapped))
           :domains domains
           :plans plans
           :graphs graphs
           :lazy-graphs lazy-graphs
           :sat-opt sat-opt
           :lazy-cuts-fn lazy-cuts-fn
           :user-fd-vars user-fd-vars)))

(defn- decode-fd-var [plan sym->int true-vars]
  (let [var-true? (fn [v] (contains? true-vars (int (get sym->int v))))]
    (case (:primary plan)
      :const (dom-min (:dom plan))

      :direct
      (let [vals (:vals plan)]
        (if (clojure.core/= (clojure.core/count vals) 2)
          (if (var-true? (->DirectLit (:var plan) (second vals)))
            (second vals)
            (first vals))
          (loop [vs (seq vals)]
            (let [val (first vs)]
              (if (var-true? (->DirectLit (:var plan) val))
                val
                (recur (next vs)))))))

      :order
      (let [vals (:vals plan)
            v (:var plan)
            limit (dec (clojure.core/count vals))]
        (loop [i 0]
          (if (clojure.core/< i limit)
            (let [val (clojure.core/nth vals i)]
              (if (var-true? (->OrderLit v val))
                val
                (recur (inc i))))
            (peek vals))))

      :binary
      (let [lb (long (:lo plan))
            v (:var plan)
            nbits (long (:nbits plan))
            total (reduce (fn [acc j]
                            (if (var-true? (->BitLit v j))
                              (+' acc (pb/pow2 j))
                              acc))
                          lb
                          (range nbits))]
        (pb/->num total)))))

(defn- decode-solution-map [compiled-fd raw-model]
  (let [{:keys [plans user-fd-vars user-bools sym->int]} compiled-fd
        true-vars (into #{} (filter pos?) raw-model)
        m1 (reduce (fn [m v]
                     (assoc! m v (decode-fd-var (get plans v) sym->int true-vars)))
                   (transient {})
                   user-fd-vars)
        m2 (reduce (fn [m b]
                     (assoc! m b (contains? true-vars (int (get sym->int b)))))
                   m1
                   user-bools)]
    (persistent! m2)))

(def ^:private valid-graph-encodings #{:auto :eager :lazy})

(defn- normalize-fd-opts [opts]
  (let [m (pb/validate-solver-opts! opts)]
    (when (some? (:graph-encoding m))
      (let [ge (:graph-encoding m)]
        (when-not (contains? valid-graph-encodings ge)
          (throw (ex-info (str "Unknown :graph-encoding " (pr-str ge)
                               "; expected :auto, :eager, or :lazy")
                          {:option :graph-encoding
                           :value ge
                           :supported valid-graph-encodings})))))
    m))

;; ---------------------------------------------------------------------------
;; Public Solving & Result Helpers
;; ---------------------------------------------------------------------------

(defn- attach-solution-meta [compiled sol-map stats]
  (let [gs (:graphs compiled)
        m (if (seq gs) (assoc stats :graphs gs) stats)]
    (with-meta sol-map m)))

(defn- compiled-stats [compiled opts compile-ms]
  (if (:unsat? compiled)
    (let [plans (:plans compiled)
          user-fd-vars (:user-fd-vars compiled)
          n-user-fd (clojure.core/count user-fd-vars)
          n-aux-fd (clojure.core/- (clojure.core/count plans) n-user-fd)]
      (assoc (pb/ir-stats {:unsat? true} opts)
             :fd-vars n-user-fd
             :aux-fd-vars (max 0 n-aux-fd)
             :bool-vars (clojure.core/count (set (:user-bools compiled)))
             :aux-sat-vars 0
             :encodings {}
             :compile-ms compile-ms))
    (let [{:keys [ir plans vars user-fd-vars user-bools int-obj sat-opt lazy-graphs]} compiled
          base (pb/ir-stats ir (cond-> (assoc opts :objective int-obj)
                                 sat-opt (assoc :sat-opt sat-opt)))
          n-user-fd (clojure.core/count user-fd-vars)
          n-total-fd (clojure.core/count plans)
          n-aux-fd (clojure.core/- n-total-fd n-user-fd)
          n-bool (clojure.core/count (set user-bools))
          n-aux-sat (clojure.core/count (filter pb/aux-var? vars))
          enc-counts (frequencies
                       (map (fn [[_ plan]]
                              (let [encs (:encodings plan)]
                                (cond
                                  (clojure.core/<= (clojure.core/count encs) 1) (:primary plan)
                                  (and (contains? encs :direct) (contains? encs :order)) :direct+order
                                  (and (contains? encs :direct) (contains? encs :binary)) :direct+binary
                                  :else (:primary plan))))
                            plans))
          n-lazy (clojure.core/count lazy-graphs)]
      (cond-> (assoc base
                     :fd-vars n-user-fd
                     :aux-fd-vars n-aux-fd
                     :bool-vars n-bool
                     :aux-sat-vars n-aux-sat
                     :encodings enc-counts
                     :compile-ms compile-ms)
        (pos? n-lazy) (assoc :lazy-graphs n-lazy)))))

(defn- compile-with-stats [constraints opts]
  (let [t0 (System/nanoTime)
        compiled (compile-fd-problem constraints (assoc opts ::stats-mode? true))
        elapsed (/ (double (clojure.core/- (System/nanoTime) t0)) 1e6)]
    [compiled (compiled-stats compiled opts elapsed)]))

(defn stats
  "Compile a collection of FD/PB/Boolean constraints (without invoking Sat4j) and return
   a map of model and solver-expansion statistics. With a session, return the
   cached statistics from compilation, excluding subsequent queries and cuts.
     :unsat?            true if proved unsatisfiable during compilation/preprocessing
     :solver            target solver engine (:sat, :pb, :custom, or :unsat)
     :fd-vars           number of user-declared FD integer variables
     :aux-fd-vars       number of internal auxiliary FD variables introduced by hoisting
     :bool-vars         number of user Boolean variables
     :sat-vars          total Boolean SAT variables in the compiled solver
     :aux-sat-vars      internal Tseitin/circuit auxiliary SAT variables
     :encodings         map of encoding -> count of FD variables (e.g. {:direct 4, :order 2})
     :clauses           number of CNF clauses
     :clause-literals   total number of literals across all CNF clauses
     :card-constraints  number of native Sat4j cardinality constraints
     :pb-constraints    number of Pseudo-Boolean linear constraints
     :total-constraints total clauses + card-constraints + pb-constraints
     :compile-ms        compilation time in milliseconds
   When :minimize or :maximize is provided in `opts`, also includes :opt-mode and :objective-terms.
   When lazy graph cuts are active, also includes :lazy-graphs."
  ([constraints] (stats constraints nil))
  ([constraints opts]
   (if (session/session? constraints)
     (do
       (when (seq opts)
         (throw (ex-info "Session statistics use the original compilation options" {:opts opts})))
       (session/stats constraints))
     (second (compile-with-stats constraints (normalize-fd-opts opts))))))

;; ---------------------------------------------------------------------------
;; Incremental feasibility queries
;; ---------------------------------------------------------------------------

(defn- unary-assumption [{:keys [op lhs rhs]}]
  (cond
    (integer? rhs) [lhs op rhs]
    (integer? lhs) [rhs (case op :< :> :<= :>= :> :< :>= :<= op) lhs]))

(defn- unary-assumption? [{:keys [user-keys user-bools]} form]
  (let [[k op] (unary-assumption form)]
    (and (contains? user-keys k) (not (contains? user-bools k))
         (#{:= :!= :< :<= :> :>=} op))))

(defn- validate-assumption! [compiled a]
  (if (instance? FDRel a)
    (when-not (unary-assumption? compiled a)
      (throw (ex-info "Expected an assumption comparing a declared FD variable with an integer"
                      {:option :assumptions :assumption a :key (first (unary-assumption a))})))
    (session/validate-bool! compiled a)))

(defn- signed-id [sym->int lit]
  (cond
    (boolean? lit) lit
    (sat/not? lit) (clojure.core/- (sym->int (:literal lit)))
    :else (sym->int lit)))

(defn- match-value [sym->int plan k]
  (let [lits (cond
               (clojure.core/= :const (:primary plan)) []
               (contains? (:encodings plan) :direct) [(direct-eq-lit plan k)]
               (contains? (:encodings plan) :order) [(order-ge-lit plan k) (order-le-lit plan k)]
               :else (binary-bit-lits plan k))]
    (into [] (comp (remove true?) (map #(signed-id sym->int %))) lits)))

(defn- equality-assumption [search sym->int plan op k]
  (if-not (dom-contains? (:dom plan) k)
    [(clojure.core/= op :!=)]
    (let [ids (match-value sym->int plan k)]
      (if (clojure.core/= op :=)
        ids
        [(clojure.core/- (pb/conjunction! search ids))]))))

(defn- bound-assumption [search sym->int plan op k]
  ;; Normalize to x < threshold or its complement without overflowing at MIN/MAX.
  (let [threshold (if (#{:<= :>} op) (inc' k) k)
        lt? (boolean (#{:< :<=} op))
        dom (:dom plan)]
    (cond
      (clojure.core/<= threshold (dom-min dom)) [(not lt?)]
      (clojure.core/> threshold (dom-max dom)) [lt?]
      (contains? (:encodings plan) :order)
      [(signed-id sym->int ((if lt? order-lt-lit order-ge-lit) plan threshold))]

      (contains? (:encodings plan) :direct)
      ;; Exclude the disallowed values of an exactly-one domain.
      (into [] (for [v (:vals plan)
                     :when (not= lt? (clojure.core/< v threshold))]
                 (signed-id sym->int (lit-not (direct-eq-lit plan v)))))

      :else
      (let [bits (mapv sym->int (binary-var-bits plan))
            id (pb/unsigned-lt! search bits (-' threshold (:lo plan)))]
        [(if lt? id (clojure.core/- id))]))))

(defn- assumption-lits [{:keys [plans sym->int]} search form]
  (if (instance? FDRel form)
    (let [[k op val] (unary-assumption form)
          plan (get plans k)]
      (cond
        (clojure.core/= (:primary plan) :const)
        [(rel-eval-const (-' (dom-min (:dom plan)) val) op)]
        (#{:= :!=} op) (equality-assumption search sym->int plan op val)
        :else (bound-assumption search sym->int plan op val)))
    [(signed-id sym->int form)]))

(defn- embedded-declarations [item]
  ;; A top-level conjunction can declare variables used by other constraints.
  ;; Dropping it as one core candidate must leave those declarations in place.
  (let [form (if (sat/labeled? item) (:constraint item) item)]
    (when (or (sat/and? form) (sat/not? form))
      (when-let [decls (seq (filter #(satisfies? sat/IDeclaration %)
                                    (flatten-top-level [form])))]
        (apply sat/AND decls)))))

(defn- switchable-formula? [form]
  ;; Conjunctions and negations can hide declarations or globals that are
  ;; legal at the top level but cannot appear inside an implication.
  (cond
    (sat/not? form) (recur (:literal form))
    (or (sat/and? form) (sat/or? form)) (every? switchable-formula? (:literals form))
    (sat/imp? form) (and (switchable-formula? (:literal1 form))
                         (switchable-formula? (:literal2 form)))
    :else (or (reifiable-formula? form) (not (sat/library-node? form)))))

(defn- fd-core-switch [compiled _]
  (fn [form]
    (cond
      (and (instance? FDRel form) (unary-assumption? compiled form)) {:assume form}
      (switchable-formula? form) (session/formula-switch compiled form))))

(def ^:private fd-adapter
  {:items (fn [model _] (if (sequential? model) model [model]))
   :core-switch fd-core-switch
   :embedded-declarations embedded-declarations
   :compile #'compile-fd-problem
   :stats compiled-stats
   :variables :user-fd-vars
   :validate validate-assumption!
   :translate assumption-lits
   :decode decode-solution-map
   :match (fn [{:keys [plans sym->int]} k v]
            (match-value sym->int (get plans k) v))})

(defn backbone
  "Return a map of all integer and Boolean values fixed across solutions, or
   nil if infeasible or interrupted. Use :vars to select keys, :sample n for
   additional random solutions before exact checks, and :return :solution-report
   for a full :solution and the forced values in :fixed. Branching defaults to
   :random unless you supply :strategy or :solver-fn. Accepts the usual timeouts."
  ([constraints] (backbone constraints nil))
  ([constraints opts] (pb/backbone-model fd-adapter constraints (normalize-fd-opts opts))))

(defn solve
  "Solve a collection of finite-domain, arithmetic, global, PB, and Boolean constraints.
   :return :solution-report gives :status, :solution, :objective and :stats.
   For feasibility queries, :return :unsat-core considers labeled and tracked
   constraints. :return :unsat-core-all-constraints considers every top-level
   constraint. Declarations stay fixed during shrinking.
   Optional opts map supports:
     :timeout              timeout in ms (or conflicts when sat/*timeout-on-conflicts* is true)
     :timeout-on-conflicts conflict-count timeout (mutually exclusive with :timeout)
     :timeout-atom         atom reset to true if a timeout occurs
     :minimize             FD expression to minimize
     :maximize             FD expression to maximize
     :allow-suboptimal?    if true, return best incumbent found before timeout with :optimal? false
     :strategy             Sat4j phase selection strategy (:positive, :negative, :random, :rsat,
                           :rsat-learned, :last-learned, :auto-erase, or IPhaseSelectionStrategy)
     :graph-encoding       connectivity/cycle encoding for :hcp/:connected/:path/:tree/:acyclic/:circuit/:subcircuit
                           (:auto, :eager, or :lazy; :auto uses eager ranks for n <= 128 and incremental lazy cuts for n > 128)
     :opt-strategy         optimization strategy (:auto, :binary, or :linear; :auto uses pure-SAT binary search
                           for single-var objectives on PB-free problems and binary PB search for large spans)
   Returns a unified map {var-key value ...} with Sat4j + encoding stats in metadata,
   or nil if unsatisfiable (or timed out)."
  ([constraints] (solve constraints nil))
  ([constraints opts]
   (pb/solve-model fd-adapter constraints (normalize-fd-opts opts))))

(defn solutions
  "Return a lazy sequence of all distinct solutions (as maps with stats metadata)
   for a collection of FD/PB/Boolean constraints.
   With :minimize or :maximize, enumerate only globally optimal solutions.
   :distinct-by accepts a sequence or set of variable keys. Return one complete
   solution per combination of their values. [] yields at most one solution.
   Blocks only on primary literals of user variables so auxiliary variables never
   produce duplicate user-level solutions."
  ([constraints] (solutions constraints nil))
  ([constraints opts]
   (session/validate-enumeration! constraints opts)
   (b/cond
     :let [opts (normalize-fd-opts opts)
           {:keys [ir plans user-fd-vars user-bools sym->int lazy-cuts-fn int-obj sat-opt] :as compiled}
           (compile-fd-problem constraints opts)
           block-keys (pb/solution-keys (:distinct-by opts) user-fd-vars user-bools)]
     (:unsat? compiled) ()
     :let [primary-sat-syms (mapcat (fn [k]
                                      (if-let [plan (get plans k)]
                                        (primary-sat-vars plan)
                                        [k]))
                                    block-keys)
           block-var-ids (into [] (keep sym->int) primary-sat-syms)]
     (map (fn [res]
            (attach-solution-meta compiled
                                  (decode-solution-map compiled (:model res))
                                  (:stats res)))
          (pb/solutions-ir ir (cond-> (assoc opts
                                             :objective int-obj
                                             :block-vars block-var-ids)
                                sat-opt
                                (assoc :sat-opt sat-opt)
                                lazy-cuts-fn
                                (assoc :lazy-cuts-fn lazy-cuts-fn)))))))

(defn true-bools
  "Given a solution map from fd/solve, return the set of keys whose value is boolean true.
   Returns nil if passed nil."
  [sol]
  (when sol
    (into #{} (keep (fn [[k v]] (when (true? v) k))) sol)))

(defn int-values
  "Given a solution map from fd/solve, return a sub-map containing only the integer-valued keys.
   Returns nil if passed nil."
  [sol]
  (when sol
    (into {} (filter (fn [[_ v]] (integer? v))) sol)))

(defn- single-graph-from-meta [sol]
  (let [gs (:graphs (meta sol))]
    (case (clojure.core/count gs)
      0 nil
      1 (first gs)
      (throw (ex-info (str "Solution contains " (clojure.core/count gs)
                           " graph constraints; pass a specific constraint as (fd/subgraph c sol) or use (fd/subgraphs sol)")
                      {:graph-count (clojure.core/count gs)})))))

(defn subgraph
  "Extract the selected subgraph {:nodes #{...}, :edges [...]} from a solution map `sol`.
   1-arg `(fd/subgraph sol)` works when the solve had a single graph constraint;
   2-arg `(fd/subgraph c sol)` extracts the subgraph for a specific graph constraint `c`.
   Automatically maps indirection variables (:node-var-fn / :edge-var-fn) back to original
   nodes and edge descriptors. Returns nil if `sol` is nil (or has no graph constraints)."
  ([sol]
   (when sol
     (when-let [c (single-graph-from-meta sol)]
       (subgraph c sol))))
  ([^FDGraphConstraint c sol]
   (when sol
     {:nodes (into #{}
                   (comp (filter #(true? (get sol (:var %))))
                         (map :node))
                   (:nodes c))
      :edges (into []
                   (comp (filter #(true? (get sol (:var %))))
                         (map :init))
                   (:edges c))})))

(defn subgraphs
  "Extract a vector of {:nodes #{...}, :edges [...]} subgraphs for all graph constraints
   present in `sol`. Returns nil if `sol` is nil."
  [sol]
  (when sol
    (mapv #(subgraph % sol) (:graphs (meta sol)))))

(defn- edge->ubergraph-init [{:keys [src dest init]}]
  (if (map-edge-init? init)
    (let [extra (dissoc init :src :dest :mirror?)]
      (if (empty? extra) [src dest] [src dest extra]))
    init))

(defn subgraph-inits
  "Extract a flat vector of Ubergraph-ready inits (selected edges + any selected isolated
   nodes, tagging vector/map-valued isolated nodes with ^:node) so you can rebuild the
   subgraph directly via `(apply uber/graph (fd/subgraph-inits sol))`.
   Supports 1-arg `(fd/subgraph-inits sol)` and 2-arg `(fd/subgraph-inits c sol)`.
   Returns nil if `sol` is nil (or has no graph constraints)."
  ([sol]
   (when sol
     (when-let [c (single-graph-from-meta sol)]
       (subgraph-inits c sol))))
  ([^FDGraphConstraint c sol]
   (when sol
     (let [selected? #(true? (get sol (:var %)))
           sel-edges (filterv selected? (:edges c))
           covered (reduce (fn [s {:keys [src dest]}] (-> s (conj src) (conj dest)))
                           #{}
                           sel-edges)
           edge-inits (mapv edge->ubergraph-init sel-edges)]
       (into edge-inits
             (comp (filter selected?)
                   (map :node)
                   (remove #(contains? covered %))
                   (map (fn [node]
                          (if (or (vector? node) (map? node))
                            (vary-meta node assoc :node true)
                            node))))
             (:nodes c))))))
