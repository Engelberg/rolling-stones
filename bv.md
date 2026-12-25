# Fixed-Width Bitvectors (`rolling-stones.bv`)

`rolling-stones.bv` provides fixed-width unsigned bitvector constraints compiled directly into pure SAT bit-blasted circuits (Tseitin CNF with zero Pseudo-Boolean constraints unless optimizing).

Whereas `rolling-stones.fd` models bounded mathematical integers with exact (non-wrapping) arithmetic and global constraints, `rolling-stones.bv` models **fixed-width machine words** (unsigned integers in `0 .. 2^width - 1`) with **modular wrap-around arithmetic** (`mod 2^width`) and native **bitwise operations** (AND, OR, XOR, NOT, shifts, rotations, slicing, concatenation, and individual bit extraction).

## When to Use `bv` Instead of `fd`

- **Bitwise logic & cryptanalysis / reverse engineering:** inverting hash/mixing functions, LFSRs, CRC/checksums, or Feistel rounds built from XOR, shifts, rotations, and modular arithmetic.
- **Hardware & low-level verification:** checking equivalence of bit-twiddling identities, fixed-width ALU circuits, or overflow/wrap-around edge cases.
- **Protocol / binary-format puzzles:** packing and unpacking bit fields with `bv/concat`, `bv/slice`, and `bv/bit`.

## Usage

```clojure
(require '[rolling-stones.core :as sat :refer [! NOT AND OR XOR IFF IMP IF-ELSE COND at-most at-least exactly]])
(require '[rolling-stones.bv :as bv])
```

Like `rolling-stones.fd`, bitvector variables can be named with almost any Clojure value (excluding numbers, booleans, `nil`, and formula/expression/constraint records — use keywords or tagged vectors such as `[:x 1]` for integer-indexed variables), and solutions are returned as `{var-key value ...}` maps (unsigned integers for bitvector variables, `true`/`false` for Boolean variables). Bitvector and Boolean variable keys must be disjoint, and conflicting width declarations for the same variable are rejected.

### Declaring Bitvector Variables

- `(bv/in :x 8)` — declares `:x` as an 8-bit unsigned bitvector (`0..255`).
- `(bv/in-all [:x :y :z] 16)` — bulk-declares `:x`, `:y`, and `:z` as 16-bit unsigned bitvectors.
- `(bv/const 0xFF 8)` — constructs an explicit fixed-width bitvector constant. (Plain Clojure integers are also accepted wherever a bitvector's width can be inferred from a sibling operand, e.g. `(bv/+ :x 1)` or `(bv/= :x 42)`.)

All binary operations require matching bit widths (otherwise an informative width-mismatch error is thrown).

### Basic Example: Mixing Bitwise & Modular Arithmetic

```clojure
;; Find 8-bit x < y such that (x XOR y) = 0x5A and (x + y) mod 256 = 0xA2
=> (bv/solve [(bv/in-all [:x :y] 8)
              (bv/= (bv/xor :x :y) 0x5A)
              (bv/= (bv/+ :x :y) 0xA2)
              (bv/< :x :y)])
{:x 60, :y 102}
```

### Example: Inverting a Bit-Mixing Function

Because every bitwise and modular operation compiles directly into SAT clauses, `bv/solve` can invert multi-step bit-mixing pipelines automatically:

```clojure
(defn forward-mix [x]
  (let [t1 (bit-xor x (unsigned-bit-shift-right x 2))
        t2 (bit-and (+ t1 37) 0xFF)]
    (bit-and (* t2 13) 0xFF)))

(def target (forward-mix 0xA7)) ;; 0xA7 = 167

=> (bv/solve [(bv/in :x 8)
              (bv/= (bv/* (bv/+ (bv/xor :x (bv/shr :x 2)) 37) 13) target)])
{:x 167}
```

### Bit Manipulation: Concat, Slice, Rotate & Single Bits

Bit indexing is **0-based from the least significant bit (LSB)** (`0` = LSB).

```clojure
;; Concatenate two 4-bit nibbles, rotate left by 4 bits, match 0x3B,
;; and assert bit 0 of :hi is true (1)
=> (bv/solve [(bv/in :hi 4)
              (bv/in :lo 4)
              (bv/= (bv/rol (bv/concat :hi :lo) 4) 0x3B)
              (bv/bit :hi 0)])
{:hi 11, :lo 3}
```

`(bv/bit expr idx)` returns a reifiable Boolean formula, so you can combine individual bits freely with `AND`, `OR`, `IMP`, `IF-ELSE`, `at-most`, etc. Likewise, all bitvector comparisons (`bv/=`, `bv/!=`, `bv/<`, `bv/<=`, `bv/>`, `bv/>=`) are reifiable and can be nested inside any `rolling-stones.core` Boolean formula.

### Incremental solving and forced values

Use `(sat/open-session bv/solve model)` to reuse one solver for repeated [feasibility queries](AdvancedTopicsTuningDebugging.md#incremental-solving). You can assume a Boolean literal, a bit of a declared variable or its negation, or a comparison of a variable and a constant in either order. The comparison uses the variable's width, so a four-bit constant of 17 has the same effect as 1.

```clojure
(with-open [s (sat/open-session bv/solve [(bv/in :x 4) (bv/bit :x 3)])]
  [(:varying (sat/backbone-session s [] {:return :solution-report}))
   (sat/backbone-session s [(bv/< :x 9)])])
;; => [#{:x} {:x 8}]
```

The high bit is always set, so `:x` can range from 8 through 15. The backbone classifies the whole variable as varying. Adding the temporary upper bound leaves only 8. Use `bv/backbone` directly on a model to get the same kind of map of forced values.

### Optimization & Enumerating Solutions

Both `bv/solve` and `bv/solutions` accept the same options map as `fd/solve` (`:minimize`, `:maximize`, `:timeout`, `:timeout-on-conflicts`, `:timeout-atom`, `:allow-suboptimal?`, [`:solver`](AdvancedTopicsTuningDebugging.md#4-solver-backend-selection-solver), [`:threads`](AdvancedTopicsTuningDebugging.md#parallel-solving-threads), `:strategy`, `:solver-fn`). When `:minimize` or `:maximize` is passed to `bv/solutions`, it lazily enumerates all distinct optimal solutions:

```clojure
;; 4-bit x, y <= 5 with x + y = 5; find all pairs maximizing (x XOR y)
=> (bv/solutions [(bv/in-all [:x :y] 4)
                  (bv/<= :x 5)
                  (bv/<= :y 5)
                  (bv/= (bv/+ :x :y) 5)]
                 {:maximize (bv/xor :x :y)})
({:x 1, :y 4} {:x 5, :y 0} {:x 0, :y 5} {:x 4, :y 1})
```

### Compile-Time Statistics (`bv/stats`)

`bv/stats` compiles a bitvector model without invoking the solver and reports its SAT expansion:

```clojure
=> (bv/stats [(bv/in-all [:x :y] 8)
              (bv/= (bv/+ :x :y) 0x80)])
{:unsat? false,
 :solver :sat,
 :engine :neon,
 :bv-vars 2,
 :bv-bits 16,
 :bool-vars 0,
 :sat-vars 32,
 :aux-sat-vars 16,
 :clauses 113,
 :clause-literals 377,
 :card-constraints 0,
 :pb-constraints 0,
 :total-constraints 113,
 :compile-ms 2.0979}
```

---

## Bitvector API Summary

* Declaring Variables & Constants
  + `in` — `(bv/in var-key width)` declares an unsigned `width`-bit variable
  + `in-all` — `(bv/in-all var-keys width)` bulk-declares unsigned `width`-bit variables
  + `const` — `(bv/const val width)` constructs an explicit `width`-bit constant
  + `decl?`, `expr?` — predicates for bitvector declarations and expressions
* Bitwise Operations
  + `and`, `or`, `xor` — bitwise AND, OR, XOR over one or more expressions
  + `not` — bitwise NOT (one's complement)
* Shifts & Rotations
  + `shl` — logical shift left by constant `n` bits (zero-fill, truncated to width)
  + `shr` — logical shift right by constant `n` bits (zero-fill)
  + `shift` — logical shift by constant `n` bits (positive = left, negative = right)
  + `rol`, `ror` — rotate left / rotate right by constant `n` bits within width
* Slicing, Concatenation & Bit Extraction
  + `concat` — `(bv/concat hi lo)` concatenates high-order and low-order bitvectors
  + `slice` — `(bv/slice expr lo hi)` extracts bit slice `[lo, hi)` (`0` = LSB) of width `(- hi lo)`
  + `bit` — `(bv/bit expr idx)` returns a Boolean formula for bit `idx` (`0` = LSB)
* Modular Arithmetic (`mod 2^width`)
  + `+` — modular addition
  + `-` — two's complement negation (1-arg) or modular subtraction (2+-arg)
  + `*` — modular multiplication
* Unsigned Comparisons (all reifiable)
  + `=`, `!=`, `<`, `<=`, `>`, `>=`
* Solving & Diagnostics
  + `solve` — returns a `{var value ...}` solution map (or `nil`), with stats/objective in `meta`
  + `(sat/open-session bv/solve model)` — compile a model once for [repeated feasibility queries](AdvancedTopicsTuningDebugging.md#incremental-solving)
  + [`backbone` and `sat/backbone-session`](AdvancedTopicsTuningDebugging.md#forced-values-backbone) find forced values
  + [`:return :solution-report`](AdvancedTopicsTuningDebugging.md#solution-reports) provides explicit status. Standalone feasibility solves also support [`:return :unsat-core`](AdvancedTopicsTuningDebugging.md#unsatisfiable-cores) and `:return :unsat-core-all-constraints` to explain contradictions.
  + `solutions` — lazy sequence of distinct solutions (or all tied optimal solutions with `:minimize`/`:maximize`)
  + `stats` — compile-only report of bitvector and SAT variable/clause counts

### Experimental bit-circuit helpers

`rolling-stones.bv` and `rolling-stones.fd` share the low-level circuit helpers below. These functions may change between minor releases. The bitvector modeling and solving API above remains stable.

* Literals and gates — `lit-not`, `int->bits`, `bit-and!`, `bit-or!`, `bit-xor!`
* Arithmetic — `half-add!`, `full-add!`, `add-unsigned-bits!`, `mul-unsigned-bits!`
* Comparisons — `ult-bits!`, `eq-bits!`
