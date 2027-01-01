# FastHs language reference

FastHs is a strict (call-by-value) Haskell dialect. FastHs values use explicit regions for dynamic storage. The compiler checks region lifetimes and specializes higher-order code. The runtime has no tracing garbage collector. Region capacity is finite, and external libraries can allocate memory independently. See [storage and allocation](DESIGN.md) and [resource contracts](RESOURCES.md).

## 1. Supported Features

### Primitive Types & Literals

- `Int`: 64-bit signed two's-complement integer; decimal, `0b...` binary, `0o...` octal, and `0x...` hex literals (including arbitrary-precision integer literals for `Integer` and compile-time scalar folding for fixed-width/floating types), with optional `_` numeric underscores (`1_000_000`, `0b1010_0101`). `quot`/`rem` trap deterministically on division by zero or `INT64_MIN `quot` (-1)`. Fixed-width signed (`Int8`..`Int64`) and unsigned (`Word`, `Word8`..`Word64`) types live in `Data.Int` and `Data.Word`; region-allocated arbitrary-precision `Integer` and `Ratio`/`Rational` live in `FastPrelude`, `Data.Integer`, and `Data.Ratio`.
- `Float` and `Double` use IEEE 754 binary32 and binary64 respectively and accept decimal fractions, underscores, and scientific notation.
- `Bool`: `False`, `True`; `&&` and `||` short-circuit.
- `Char`: distinct built-in Unicode scalar character type (represented unboxed as a 64-bit scalar at runtime, with `Eq`, `Ord`, `Enum`, `Bounded`, `Show`, `Read`, `ord`, and `chr`); supports full UTF-8 source files, Unicode identifiers and operators (`α`, `⊕`), Literate Haskell `.lhs` files (both Bird-track `>` and LaTeX `\begin{code}`/`\end{code}` blocks), and full Haskell 2010 escapes (`'a'`, `'\n'`, `'\\'`, `'\x41'`, `'\o101'`, `'\^A'`, `'\NUL'`..`'\DEL'`, decimal escapes).
- `Str`: immutable bounds-checked UTF-8 byte slice `{ ptr, i64 }`; string literals live in read-only static storage.
- Unit & tuples: `()` and arbitrary-arity tuples `(a, b, ...)` (unboxed stack/register value types), with tuple sections `(1,)`, `(,2)`, `(1,,3)`.

### Floating point and numeric inference

```haskell
half :: Fractional a => a -> a
half x = x / 2

main = do
  printFloat  (half 1.25e2)                 -- 62.5
  printDouble ((16777216.0 + 1) - 16777216.0) -- 1.0
  printFloat  ((16777216.0 + 1) - 16777216.0) -- 0.0
```

- Complete Haskell 2010 numeric hierarchy: `Num` (`+`, `-`, `*`, `negate`, `abs`, `signum`, `fromInteger :: Integer -> a`), `Real` (`toRational`), `Integral` (`quot`, `rem`, `div`, `mod`, `quotRem`, `divMod`, `toInteger`, `toInt`, plus `fromIntegral`, `even`, `odd`, `gcd`, `lcm`, `^`, `^^`), `Fractional` (`/`, `recip`, `fromRational`, `fromDecimal`), `RealFrac` (`properFraction`, `truncate`, `floor`, `ceiling`, `round` with ties-to-even, `realToFrac`), `Floating` (`pi`, hardware `@llvm.sqrt`, plus pure IEEE-754 `exp`, `log`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh`, `**`, `logBase` with zero `libm` dependency), and `RealFloat` (`floatRadix`, `floatDigits`, `floatRange`, `decodeFloat`, `encodeFloat`, `exponent`, `significand`, `scaleFloat`, `isNaN`, `isInfinite`, `isDenormalized`, `isNegativeZero`, `isIEEE`, `atan2`).
- Supports Haskell 2010 `default (T1, ...)` and `default ()` declarations per module (defaulting to `(Int, Double)` when omitted). Top-level functions can retain numeric constraints; scalar integer literals and `fromIntegral`/`realToFrac` on fixed-width/floating/C scalar types fold at compile time with zero allocation.
- Literals with a decimal point or exponent, such as `3.14`, `-0.0`, `1e5`, and `2.5E-3`, round directly to the target precision, with ties to even. Digits are required on both sides of a decimal point and after an exponent's optional sign. Arbitrary-precision integer literals work directly for `Integer` and fold to wrapped/rounded constants for fixed-width and floating types.
- Floating-point arithmetic preserves signed zero and supports subnormals, infinities, and NaN. With a NaN operand, `/=` is true and `==` and all four ordering comparisons are false. Numeric literal patterns match using `==`.
- `floatToDouble` and `doubleToFloat` convert between precisions. `truncateFloat` and `truncateDouble` round toward zero to produce an `Int` and trap for non-finite or out-of-range values.
- `readFloat` and `readDouble` read whitespace-delimited values from standard input. `printFloat` and `printDouble` write round-trippable decimal text followed by a newline. `showFloat` and `showDouble` return a `Str` and require an active region. [Complete example](../tests/ok/float.hs)

### Algebraic Data Types, Records & Recursive Boxing

- Supports `data` (including empty data declarations `data Void`, empty `case x of {}`, and Haskell 2010 datatype contexts `data Eq a => EqBox a = EqBox a`), `newtype` (including datatype contexts), and `type` synonyms with parametric and higher-kinded polymorphism (`data Compose f g a = Compose (f (g a))`), **Haskell 2010 record syntax** (`data P = P { px, py :: Int }`, field selectors, construction, polymorphic/type-changing record updates, record patterns, `NamedFieldPuns`, `RecordWildCards` `..`, `newtype` records, and `deriving (Show, Read)` record formatting/parsing) and **infix data constructors** (`Expr :+: Expr`, ``a `Con` b``). Omitted fields in record construction are rejected at compile time (matching strict evaluation).
- Boxedness is computed automatically via strongly connected components (SCCs) of `data` type dependencies:
  - **Non-recursive ADTs** (e.g., `Maybe a`, `Either a b`, `Ordering`, tuples): unboxed stack/register value types (`MData`), freely constructed and returned outside regions.
  - User-defined recursive ADTs such as `StrMap`, `IntMap` and syntax trees use `MBox`. Nullary constructors share static constant cells. Constructors with fields allocate in the current region.
- Lists support `[]`, `(:)`, `[e1, e2, ...]`, finite ranges `[a..b]` and `[a,b..c]` (using `Enum`), and **list comprehensions** `[e | p <- xs, let y = ..., cond]` (multi-generator, refutable pattern filtering, built into persistent region arrays via `foldl`/`snoc`).

### List storage and append

Finite ranges, `map`, `filter` and `replicate` produce ordinary `[a]` values backed by a contiguous array in the current region. Producers can reserve a known result size. An unknown size starts at one element. Use `snoc :: [a] -> a -> [a]` to append at the end when building a list from `[]`.

```haskell
let xs = snoc (snoc [] 1) 2
    ys = snoc xs 3
    zs = snoc xs 4
-- xs == [1,2], ys == [1,2,3], zs == [1,2,4]
```

When a sequential append fills capacity, it allocates a block twice as large, copies the live values and appends the new element. A size overflow or insufficient region capacity prints `region capacity exceeded` and exits with status 1. Old blocks are reclaimed at region exit. `x : xs` shares its tail in O(1). Array-backed `tail` and `reverse` return views, and `foldl` visits elements in logical order.

### Functions, Higher-Order Functions & Closure Elimination

- Top-level declarations support multiple equations, **top-level pattern bindings** (`(a, b) = (1, 2)`), **pattern guards** (`| p <- e, let d, cond = rhs` in both equations and `case` alternatives), `where` clauses, top-level and local fixity declarations (`infix`/`infixl`/`infixr`), **polymorphic and constrained local `let`/`where` bindings** (both inferred with H2010 Monomorphism Restriction and explicitly signed with rigid type-variable checking), pattern variable linearity checking, and SCC-based Hindley-Milner top-level type inference (top-level signatures may be omitted and are automatically generalized).
- Supports statically specialized higher-order functions, capturing local lambdas (`\x -> ...`), and local recursive functions (`let`/`where`).
- All closures are eliminated at compile time by `Spec`: captured variables become ordinary parameters with zero heap closures. Ordinary calls and recursion are supported without forcing full inlining; self-tail-recursive functions with scalar parameters lower to MIR loops (`SLoop`/`SContinue`).
- Supports expression/pattern type annotations `(e :: T)`, visible type applications (`read @Int`, `Left @_ @Int`), operator sections `(1 +)`, `(+ 1)`, tuple sections `(1,)`, `(,2)`, `LambdaCase` (`\case`), `MultiWayIf` (`if | ... -> ...`), generic `do` notation over any `Monad` (including refutable-pattern `fail`), `if/then/else`, `case ... of`, as-patterns `xs@(y:ys)`, and numeric, character, and string literal patterns. Pass `-Wall` for compile-time pattern exhaustiveness and redundancy warnings.

### Type classes, higher-kinded types & Monads

```haskell
class Score a where
  score :: a -> Int

instance Score Int where
  score n = n

instance Score a => Score (Maybe a) where
  score Nothing  = 0
  score (Just x) = score x

twice :: Score a => a -> Int
twice x = score x + score x

main = printInt (twice (Just 21))
```

This program prints `42`. Starting from `main`, the compiler specializes `twice` for `Maybe Int` and `score` for both `Maybe Int` and `Int`. Repeated calls share generated functions. Instance selection takes place at compile time and the program calls the selected methods directly.

- Supports **single- and multi-parameter type classes**, **functional dependencies (`| a -> b`)**, **type equality constraints (`a ~ b`)**, **higher-kinded type variables and constructors** with full compile-time kind inference and checking (`kind mismatch` diagnostics), **flexible contexts and flexible instances** (with depth-bounded context reduction), default methods, return-type dispatch, superclasses, and inferred top-level constraints.
- Supports **Rank-2 CPS function-wrapping `newtype`s** (`newtype ParsecT s u m a = ParsecT { unParser :: forall b . ... -> m b }`), built-in **CPP preprocessing** (`#if`/`#ifdef`/`#ifndef`/`#elif`/`#else`/`#endif`/`#define`/`#undef`/`#include`/`MIN_VERSION_base`, automatic host OS macros `mingw32_HOST_OS`/`_WIN32`, `darwin_HOST_OS`/`__APPLE__`, `linux_HOST_OS`/`__linux__`, plus `-DNAME[=VAL]`), **overloaded string literals** (`IsString` defaulting to zero-allocation `Str` or `[Char]` as required), and `deriving (Typeable, Data)` marker instances.
- `FastPrelude` and standard `Prelude` provide the modern `base-4.13` hierarchy: `Semigroup` -> `Monoid`, `Functor` -> `Applicative` -> `Alternative`/`Monad`/`MonadFail`/`MonadPlus`, `Foldable`, `Traversable`, standard `Show` (`ShowS`/`showsPrec`/`showList`), and `Read` (`ReadS`/`readsPrec`/`ReadPrec`/`lexP`). Generic `do` notation works on any `Monad` (including nominal function-wrapping newtypes such as `StateT`, `ReaderT`, and `ParsecT` with zero heap closures), and refutable `<-` bindings desugar through `MonadFail.fail`.
- The compiler type-checks all implementations and emits LLVM definitions only for reachable methods. An empty import such as `import M ()` brings the module's instances into the program.
- A call with no matching instance produces `no instance for`. If two instance heads for the same class can match the same type, the compiler reports `overlapping instances for`. [HKT & Monad example](../tests/ok/hkt_monad.hs) · [Missing instance example](../tests/err/class.hs) · [Overlapping instances example](../tests/err/class_overlap.hs)

#### Checking a proposition without specifying its arity

In [David Turner's SASL example (slides 11 and 21)](https://www.bcs.org/media/5142/facs2019.pdf#page=11), a runtime test asks whether the current value is already a Boolean. If so, that value is the answer. Otherwise the checker tries both possible first arguments. In FastHs the type of the remaining proposition selects the operation.

```haskell
class Taut a where
  taut :: a -> Bool

instance Taut Bool where
  taut b = b

instance Taut a => Taut (Bool -> a) where
  taut f = taut (f True) && taut (f False)

eitherTrue :: Bool -> Bool -> Bool
eitherTrue p q = p || q
```

For `taut eitherTrue`, the compiler resolves `Taut (Bool -> Bool -> Bool)` using the function instance with `a = Bool -> Bool`. Each partial application, such as `eitherTrue False`, still needs one argument. Resolving `Taut (Bool -> Bool)` uses the same instance with `a = Bool`. Now `Taut Bool` returns each result directly. All three choices are static, even when the proposition captures runtime data.

The first three assignments succeed. The last, `(False, False)`, gives the counterexample. Specialization removes the runtime type test, but each argument still offers two choices, so the traversal can visit all `2^n` assignments. Try [the complete example](../tests/ok/taut.hs) or [the runtime truth-table and resource checks](../tests/taut.py).

### Deriving instances

```haskell
data Color = Red | Green | Blue deriving (Eq, Ord, Show, Read, Enum, Bounded)
data Tree a = Leaf a | Branch (Tree a) (Tree a) deriving (Eq, Show, Read)
newtype Age = Age Int deriving (Eq, Show, Read)

main = withRegion 4096 $ do
  putStrLn (show [Green..maxBound])          -- [Green,Blue]
  putStrLn (show (Leaf (Age 7)))            -- Leaf (Age 7)
  putStrLn (show (Leaf Red == Leaf Blue))   -- False
```

A type needs at least one constructor for stock deriving. Write `deriving Eq` for a single class or put several classes in parentheses. Class names may be module-qualified. The empty clause `deriving ()` requests zero instances.

| Class | Stock behavior |
|---|---|
| `Eq` | Compare constructors, then fields from left to right, stopping at the first difference. |
| `Ord` | Order constructors by declaration order. Within a constructor, compare fields lexicographically with `compare`. The type needs an `Eq` instance. |
| `Show` | `show` / `showPrec` / `showsPrec` format constructors, records, infix constructors, and tuples with parenthesization as needed. String concatenation requires an active region. |
| `Read` | `readsPrec` / `read` / `readMaybe` parse constructors, records, infix constructors, tuples, and arbitrarily nested parentheses with zero closures stored in data. |
| `Enum` | All constructors must be nullary. `fromEnum` numbers them from zero and `toEnum` traps on an out-of-range index. The instance also provides `succ`, `pred`, and finite ranges. |
| `Bounded` | Use the first and last constructors of an enumeration. For a single constructor with fields, build each bound using the corresponding bound of each field. |
| `Ix` | Supported for enumerations and single-constructor product types (`range`, `index`, `inRange`, `rangeSize` per H2010 Ch. 11 & 19.2). |

The compiler infers the context from field instances and superclasses. The example needs only `Eq a` for `Eq (Tree a)`. Phantom parameters can stay unconstrained, and mutually recursive types can derive instances together. Missing field instances and overlaps with handwritten instances are reported at the declaration. Only reachable methods generate specialized code. [Complete example](../tests/ok/deriving.hs) · [Read & numeric example](../tests/ok/numeric_read.hs)

All `newtype` declarations are **uniformly nominal** during typechecking and instance selection (including function-wrapping newtypes such as `IO`, `State`, and `Reader`), while erasing to their underlying field representation at zero runtime cost during specialization.

### Native dependent types

Natural number indices, dependent functions and dependent pairs are available by default. No language pragma is needed. Use `forall (n :: Nat).` for an erased index, `foreach (n :: Size) ->` for a retained argument, and `some (n :: Size) | ...` to return a witness with its payload. Import `Data.Sized` for sizes, vectors and bounded indices. A constructor equation or successful `eqSize` guard refines only its own branch.

Natural indices allow sums, products and [integer division and remainder](../tests/ok/dependent_euclid.hs) by positive literals and [provably positive expressions](../tests/ok/dependent_divisors.hs). Write `n / 4` or use `(d > 0)` to justify `n % d`. Division-free predicates must establish the denominator's domain before simplification. An integral difference `z = n-m` also supplies the bounds `z*z >= 0` and `z*(z±1) >= 0`. Predicates such as `(off + len <= n)` also allow signed differences, with `<`, `<=`, `>`, `>=` and `==`. The checker normalizes polynomials up to degree 16, cancels proven positive factors and can split integer intervals of at most 16 values with a joint budget of 128 cases. If no direct interval is available, it can project joint constraints onto up to four factors of products. [Equal-degree powers and weighted products](../tests/ok/dependent_powers.hs) can use strict monotonicity on naturals and nonnegative squares. For [nested divisions](../tests/ok/dependent_nested_div.hs), positive `d` and `e` give `(n/d)/e == n/(d*e)` and `(n/d)%e == (n%(d*e))/d`. The checker retains the digit bounds. It also recognizes [shifts by exact multiples](../tests/ok/dependent_congruence.hs), including `((n+d*e*k)/d)%e == (n/d)%e`. It can multiply nonnegative inequalities and rule out impossible polynomial equalities by enumerating residues for small moduli. It rejects obligations it cannot prove.

[Products of natural indices](../tests/ok/dependent_geometric.hs) admit several exact shortcuts. Integer roots of perfect powers give necessary bounds on products. A product forced to zero can be split by distinct factor. Weighted arithmetic and geometric means prove inequalities such as `3*x*y*z <= x*x*x+y*y*y+z*z*z` when the exponent counts match. The general search still has a work limit.

[Fraction-free elimination](../tests/ok/dependent_ideal.hs) transports polynomial inequalities along equalities. From `x*y==a` and `y*z==b` it derives `a*z==b*x` without dividing by `y`. [Joint elimination modulo small primes](../tests/ok/dependent_field.hs) can also rule out inconsistent polynomial equalities. [Compound conditions](../tests/ok/dependent_paths.hs) can split a proof into up to 16 paths. The checker discharges a goal on every reachable path and only substitutes shared solutions. [Mutually recursive local functions](../tests/ok/dependent_scc.hs) can pass indexed arguments around a cycle. The compiler collects obligations on a bounded walk and checks each proposed signature against all calls and returns.

[Polynomial interval reasoning](../tests/ok/dependent_intervals.hs) can prove `x*x*x + 31250 >= 1875*x` over all naturals. The checker bounds a polynomial recursively in the form `x*p+q` and bisects integer intervals. Every subinterval must close. This search allows 8 variables, 64 nonconstant terms and 511 nodes. For `b*w-a*w*w` with positive `a,b` it also checks the two integers around the vertex, even when `w` is a product.

[Quadratic projection](../tests/ok/dependent_project.hs) can eliminate a variable before searching. For `-a*x² + b*x + p >= 0` with constant `a > 0`, the checker bounds `(2*a*x-b)²` from below by its distance from zero on the integer lattice. The remaining coefficients can be polynomials in other variables. For higher powers it finds the maximum of `b*w-a*w^d` by binary search on forward differences. Product inequalities also narrow the integer intervals of individual factors. These rules have separate work limits and can prove some goals beyond the interval search budget.

A guard can use [stable size projections](../tests/ok/dependent_evidence.hs) and checked `Size` addition or multiplication. For example, `if eqSize (sizeOf xs) 0 then 0 else first xs` is valid for `Vec n Int`. A failed equality yields a strict inequality only when the order is known. `Data.Sized.append` returns `Vec (n + m) a` from two vectors of lengths `n` and `m`.

[Local functions](../tests/ok/dependent_recursive_local.hs) can be mutually recursive. The checker can [infer a shape-preserving contract](../tests/ok/dependent_auto.hs) from a unique direct input in the result family, checking every body against that contract at arbitrary indices. A [local recursive function](../tests/ok/dependent_rec_shape.hs) can also infer a different output length such as `n+m` or `2*n` from an unconditional application in a nonrecursive return branch. The result may depend on [a subset of the input indices](../tests/ok/dependent_projection.hs). Inference can follow simple local aliases and argument permutations through up to eight mutually recursive bindings. [Structured contracts](../tests/ok/dependent_structured.hs) retain separate indices inside products and ordinary constructors such as `Maybe`. A return branch of a `case` may supply the result if its local evidence stays in scope. A complete single-constructor pattern can project its fields. The checker validates the candidate on all branches and calls. [A constrained return call](../tests/ok/dependent_infer_needs.hs) can suggest both the result indices and the required inequalities. Only input indices may occur in the candidate. Both the caller and every recursive edge have to prove the inferred premises. A callback from one indexed family to the same family can generalize its indices independently. For more complex relationships, give explicit signatures and put `forall` inside the callback type.

[Cross-branch inference](../tests/ok/dependent_branch_join.hs) collects the premises of independent return arms and equates their result indices. Direct recursive calls can permute or repeat indexed inputs. For example, returning the first element of the last of three rotating vectors requires all three to be nonempty. The checker rechecks every edge with the inferred contract.

In the [media frame example](../examples/dependent/Frames.hs), `Frame Pixels n` uses a constructor and a natural length. The expected kind selects the constructor namespace. Qualified names, explicit quotes, `index data`, `Bool` and `Ordering` are supported. [Payload indices](../tests/ok/dependent_payload.hs) include `Cell (Just 3)` for `data Cell (v :: Maybe Nat)`. The [structural examples](../tests/ok/dependent_structures.hs) use `Stack [3,2]`, `Tree Nat` and `Maybe (Maybe Nat)`. Use ordinary prefix constructors to promote a parameterized data type. At least one constructor must have a field. A [multi-parameter recursive field](../tests/ok/dependent_multi_kind.hs) can permute and repeat parameters inside checked data types, lists and heterogeneous pairs, as in `Zig (Maybe b) (a,[b])`. [Non-regular examples](../tests/ok/dependent_growing.hs) include `T [a]`, `T (Maybe a)` and `T (T a)`. In a [kind-polymorphic family](../tests/ok/dependent_poly_kind.hs) such as `Depth (t :: Nest a)`, a recursive call on a strict subtree can change the element kind to `Box [Maybe a]`. Each call instantiates the shared kind variables consistently. A result kind may use variables drawn from the inputs, as in `Flip (p :: (a,b)) :: (b,a)`.

[Constructor parameters](../tests/ok/dependent_head.hs) can also transform recursive fields. In `data Bush f a = Leaf a | Branch (Bush f (f a))`, every `Branch` in `Bush Maybe Nat` adds one layer of `Maybe` to the leaf. A [constructor argument](../tests/ok/dependent_higher_head.hs) may supply a fixed prefix, as in `Bush (Pair Bool) Nat`. For a field `h f a` where `f` is also used as `f a`, the first argument of `h` must itself accept a unary constructor. The checker compares the kinds of the remaining slots recursively.

The `affine` pass at `-O2` recognizes [rectangular tail-recursive folds](../tests/ok/dependent_tiles.hs) over `Int`. It checks the complete back edges, invariant bounds, pure cell expressions and an independent reduction by `+`, `*`, `xorI`, `orI` or `andI`. It interchanges the column loop with a group of two or four rows, sharing column expressions and hoisting row expressions. Both directions with unit steps are supported. The operation count and frame budget determine the group size. Empty columns return the seed immediately. The two-row version stays scalar below eight columns. Partial groups also use the scalar loop. A row-dependent inner bound or additional accumulator use prevents this transformation.

For [packed integer arrays](../tests/ok/dependent_memory.hs), `affine` checks perfect nests of two to four increasing unit-step loops. It decodes each index into distinct coordinates using their exact extents. In-place updates must read and write the same cell. A two-dimensional transpose can instead write to a disjoint second plane. Transpose strips use the source stride and L1 data cache geometry. The runtime queries CPUID on supported x86-64 AVX2 builds, with a fallback of 64 sets, 8 ways and 64-byte lines. Each strip has 1 to 32 rows, clipped to the remaining height. A short column loop with dispersed writes may retain its original order. Zero starts, positive extents, product limits and forward capacity are checked at entry. The original loop handles failed guards. [The benchmark](../bench/dependent_memory.py) compares the generated code with `affine` disabled.

For [element-wise integer loops](../tests/ok/dependent_zip.hs), `affine` recognizes copies, addition, subtraction, multiplication and bitwise operations. [Each view](../tests/ok/dependent_affine_views.hs) can have its own affine address `stride*i+offset`. Both coefficients and the loop bounds can vary across irregular rows. The two sources may alias. The runtime checks endpoints and compares each source with the destination using exact mapping, interval separation and stride gcd. When ranges overlap, the runtime solves a linear congruence and clips the solutions to the shared span. A single intersection is safe if both accesses occur during the same iteration. A failed dispatch returns to the original loop before writing. Reversed views use the checked fallback. A forward view may use a negative stride.

On supported x86-64 Clang builds outside Windows, the cost of AVX2 groups of four depends on operation, alignment, cache line size and length. The runtime can also reverse four lanes in a disjoint copy with opposite unit strides. Scalar code handles tails. The [independent stride benchmark](../bench/dependent_affine_views.py) includes a carried dependence and a three-level nest with varying row lengths. The [common stride benchmark](../bench/dependent_zip.py) includes an overlapping copy.

Ordinary `-O2` can remove redundant guards inside the installed `Data.Sized.index`, `Data.Sized.slice` and `Data.Matrix.Sized.at` workers. At an [`if` or `case` join](../tests/ok/dependent_join.hs), the bounds pass merges incoming intervals and keeps checks established on every path reaching the join. An incoming proof can survive a loop only if its operands are unchanged throughout the body. In loops, including [indexed folds](../tests/ok/dependent_views.hs), certified reads can be inlined at each original call site. [Integer sums](../tests/ok/dependent_reductions.hs), [bitwise folds](../tests/ok/dependent_bits.hs) and [nonempty signed extrema](../tests/ok/dependent_extrema.hs) use the existing SIMD-capable runtime. [Chains of adjacent constant slices](../tests/ok/dependent_chains.hs) and two dynamic prefix slices `[0,k)` and `[k,k+m)` of the same vector can become one sum. The [def-use analysis](../tests/ok/dependent_flow.hs) handles interleaved reductions and either order of adjacent ranges, within each branch. Shared intermediates, gaps and mismatched operations prevent fusion. `xorInt`, `orInt` and `andInt` have empty results `0`, `0` and `-1` respectively. [Sized matrix multiplication](../tests/ok/dependent_matmul.hs) specializes compatible inner dimensions while retaining the output allocation guard. [The three modes](../tests/ok/dependent_modes.hs) keep the original rounding choice. `tryMulNative` allows FMA and `tryMulFast` also permits reassociation. For non-fused products with at least four inner elements and four output columns, the portable kernel processes rows outside the packed path in groups of up to four rows. The matrix shape determines the tile width of 4, 8 or 16 columns. Each row ends with a scalar tail if needed. Panels of up to 64 inner elements preserve the accumulation order for each output. [Dense matrix-vector products](../tests/ok/dependent_dimensions.hs) preserve the row count. [Indexed sparse and media operations](../tests/ok/dependent_shaped.hs) can skip the input width comparison in `spmv` and the byte guards in `over` and `mix`. The sparse result length and ordinary APIs retain their checks. Sparse transpose drops explicit zeros, so it packages the actual number of stored entries with the result. Explicit MIR lists enable these rewrites through `bounds` or `all`. Use `--mir-passes=none` to disable it. Reads without a bounds proof retain their checks. Programs using indexed families or importing `Data.Sized` exclude user-defined primitives, raw polymorphic storage and FFI declarations. See the [scope and examples](DEPENDENT.md) and the [dynamic dot product](../examples/dependent/Dot.hs).

Closed `type family` declarations compute indices before specialization. Equations may match several arguments with variables, zero, successors, enumerations or [nested constructors](../tests/ok/dependent_nested.hs) with distinct field variables. Patterns must be disjoint and exhaustive, with nesting depth at most 64. [Positive offsets](../tests/ok/dependent_series.hs) such as `(k+2)` match all naturals from two onward, binding the residual `k`. Calls may recurse on smaller offsets of the same variable or strict subtrees. A two-equation recurrence adding a counter-independent arithmetic expression can reduce symbolically in any counter column if the remaining arguments are passed unchanged and in order. [Symbolic sums](../tests/ok/dependent_cubic.hs) support polynomials of degree at most three in `k+1`, with invariant coefficients and at most 32 expanded terms. One accumulator in a tail call can receive such an increment if it does not occur in that increment. The total is substituted into the base equation. [Fixed strides and nested sums](../tests/ok/dependent_stride.hs) use a literal base per residue for strides greater than one, or a rising-factorial basis for weighted sums of unary prefix functions with literal initial values. Recognized formulas also apply to known counters. A lexicographic termination check allows mutual recursion when a common nonincreasing argument decreases on some edges and all remaining cycles admit a further descent. Evaluation has depth, work and size limits. The [static index example](../examples/dependent/Static.hs) combines formats, powers of two and a recurrence that also reduces at symbolic lengths. Try `:kind Pow2 64` after loading the example in `fhsi`.

[Higher-order type families](../tests/ok/dependent_functions.hs) accept and return checked named functions, partial applications and [anonymous static functions](../tests/ok/dependent_lambda.hs). A lambda captures lexical values and can take multiple arguments. For example, `Twice (\x -> x+n) 2` reduces to `2+2*n`. The checker infers arrow kinds from the expected result and the supplied arguments. Delayed references within a recursive component cannot certify descent. Arrows associate to the right. For `Apply (f :: a -> b) (x :: a) :: b`, the kinds `a` and `b` can themselves be function kinds. `Apply (Apply Twice Inc) 3` evaluates to `5`. The checker rejects partial references within a recursive component and checks arguments even if the callee ignores them. Function values are erased before specialization.

With a known counter, [constant-coefficient linear recurrences](../tests/ok/dependent_companion.hs) can use matrix exponentiation. Initial values can remain symbolic. For example, `Mix a 40 b` with the Fibonacci step reduces to `63245986*a + 102334155*b`. The recurrence needs a complete base table and unchanged arguments outside the counter. Additive terms may include a polynomial in the residual counter of degree at most eight and constant multiples of invariant natural arguments. The transformation allows up to 64 expanded terms and 16 state components in total. It retains the evaluation budget and integer size limit. [An oversized intermediate weight](../tests/ok/dependent_weight_limit.hs) times a zero initial value still contributes zero.

[Polynomial closed forms](../tests/ok/dependent_certificate.hs) may be inferred from seven terms. The compiler checks every base and a polynomial identity for the general step. Integer finite differences ensure an integer-valued candidate, and an exact cross product justifies a positive outer divisor. This covers some variable coefficients and nonlinear recurrences such as `Grow 0 = 1` and `Grow (k+1) = (Grow k * Grow k + Grow k)/(k+1)`. The result is `k+1` at index `k`. This search uses degree at most six, nonnegative monomial coefficients after scaling, and bounded expression sizes.

[Symbolic coefficients](../tests/ok/dependent_parametric.hs) can involve up to three additional parameters with total parameter degree at most two. The checker first bounds that degree in the equations, counting each lag as degree two. It then certifies complete counter identities at the origin, on each axis at 1 and 2, and at each pair of unit coordinates. These determine every coefficient by finite differences. [Geometric, repeated-square and periodic recurrences](../tests/ok/dependent_orbit.hs) have separate rules. For an autonomous update, a full window must recur within 32 steps. The checker uses a period only at indices known to be past the [initial transient](../tests/ok/dependent_eventual.hs).

[Recurrence windows](../tests/ok/dependent_window.hs) also handle variable coefficients and nonlinear arithmetic over the preceding 1 to 16 terms. The compiler requires a complete base table and unchanged natural parameters. Symbolic counters work with one or more lags. For example, `Fib (n+4)` reduces to an expression equal to `3*Fib (n+1)+2*Fib n`. The checker expands constant offsets up to 32 within the shared size and evaluation limits. Larger offsets can remain symbolic. Equality of unresolved terms uses the qualified family name and all arguments.

### Explicit effects

`Effect [FileSystem, Console] a` permits file and console operations. The row is an unordered set. `Effect e a -> Effect [Console, e] a` preserves the input row and adds console access. A lowercase variable has kind `Row` and must occur last in a row literal. Labels are `Console`, `FileSystem`, `Network`, `Clock`, `Random`, `Process`, `Environment`, `Foreign` and `State`. The empty row still denotes an action. A `do` block joins all requirements, including those of callbacks. Functions accept smaller rows, with contravariance for arguments and invariance for ordinary data parameters. An unrestricted `IO` action cannot be narrowed, even to the set of all labels.

Signatures may include compiler-solved row predicates `Subset r1 r2`, `Lacks Cap r`, and `Has Cap r`. Reusable capability sets are declared as kinded row aliases with `type Policy :: Row = [Clock, State]` and checked with `Subset e Policy` or `Effect Policy a`, leaving ordinary list types and `type` synonyms unchanged. Row predicates are checked under rigid assumptions on explicit signatures, discharged at use sites, and erased with no runtime dictionaries. An upper bound (`Subset`) does not by itself justify introducing a capability into a quantified row, and contradictory or ambiguous row constraints are rejected.

Use fully applied `Effect` types in signatures and type synonyms. Nominal type parameters, row predicates, and instance selection cannot depend on rows or attach row constraints to `data`, `newtype`, `class`, or `instance` declarations. Use a complete action as a field or type argument. Constructing `World` and destructuring `IO` are forbidden in user code. Foreign calls need a closed row including `Foreign` or the deprecated unrestricted `IO` enabled with `--allow-io`. Symbol addresses and exact reimports of local pure exports are checked separately. A `dynamic` import must match its `FunPtr` callback and cover every effectful local export because raw pointer casts can select any of them. See the [file example](../examples/effects/PrintFile.hs) and the [full rules and trust boundaries](EFFECTS.md).

### Explicit Regions (`withRegion`) & Mutable Cells (`Ref a`)

A reachable top-level pure function in application source has an implicit
`{-# NoAlloc #-}` contract. A function that needs Region storage can declare
`{-# MaxRegion 4096 #-}` immediately before its signature or definition.
The number is an upper bound in bytes. See [function budgets](RESOURCES.md#function-budgets)
for inheritance through calls, optimization and migration.

- `withRegion :: Int -> Effect e a -> Effect e a` carves a LIFO region of the requested byte capacity from the fixed-capacity pool and reclaims it in O(1) on exit (up to 256 nested regions; exceeding capacity triggers deterministic trap `region capacity exceeded`).
- Static escape enforcement:
  - Every region allocation (boxed constructors, `strAppend`/`showInt`/`readFile`/`newRef`, etc.) must occur inside an active region;
  - `withRegion` can return **region-free** values including `Int`, `Float`, `Double`, `Bool`, `()`, and unboxed ADTs containing only region-free fields.
  - Local variables defined inside a region go out of scope upon exiting the region.
- `Ref a` is a mutable cell in a region. Rule R10 requires its element type to be region-free for `newRef`, `readRef` and `writeRef`.
- `Ptr`, `FunPtr`, `IntPtr`, `WordPtr` and `StablePtr` are conservatively excluded from both `withRegion` results and `Ref` contents. This restriction follows newtype wrappers and the fields of unboxed ADTs.

Import `System.Region (remainingRegionBytes)` to read the current region's logical capacity from the IO owner. Each `remainingRegionBytes :: IO Int` call returns the bytes from the next 8-byte-aligned allocation position to the active limit. The measurement itself consumes no region space. An empty 9-byte region reports 9. Outside a region, or when no space remains after alignment, it returns 0. A nested region reports its own capacity. On exit, the parent's previous capacity is visible again.

This snapshot reserves no memory and cannot guarantee that later work will fit. Budget for padding, intermediate allocations and nested scopes. The existing capacity, depth and lifetime checks still apply. The binding uses the ordinary sequenced FFI and is unavailable to parallel workers and in the `--safe` profile. See the [executable example](../tests/region_bytes.hs).

In ordinary mode, converting a pointer to an `Int` erases its provenance. A saved number cannot extend an allocation's lifetime. The caller must keep addresses from `Foreign.Marshal.Alloc` within the owning region and ensure that any foreign code respects each buffer's bounds, alignment and lifetime.

The [production profile](../qa/README.md) uses `--safe` to exclude raw pointer modules, user-defined primitives and foreign imports. Only exports whose C arguments and return value lower to `i64` and whose result is outside `IO` are eligible. The compiler also checks reachable effects. Explicit resource budgets require separate entry-point analysis.

### Modules, Foreign Function Interface (FFI), & Standard Library (31/31 Haskell 2010 Modules)

- Supports Haskell 2010 module export lists (`module M (x, T, T(..), T(C, f), module N) where`), **mutually recursive (cyclic) module imports**, explicit import lists (`import M (...)`), `hiding` lists (`import M hiding (...)`), `qualified` imports, `as` aliases, and Literate Haskell (`.lhs`) modules.
- Every module implicitly imports `FastPrelude` unless it declares `import qualified Prelude()`, explicitly imports `Prelude`, or explicitly imports `FastPrelude`.
- The Haskell 2010 FFI includes `foreign import ccall` (static functions, `&symbol` addresses and `"dynamic"` calls through `FunPtr`), `foreign export ccall` and the 14 `Foreign.*` modules. FastHs uses regions for its own allocations. Native code can have separate memory requirements.
- `lib/Prelude.hs` and `lib/` provide **all 31/31 Haskell 2010 Standard Library modules** (`Control.Monad`, `Data.Array`, `Data.Bits`, `Data.Char`, `Data.Complex`, `Data.Int`, `Data.Ix`, `Data.List`, `Data.Maybe`, `Data.Ratio`, `Data.Word`, `Foreign`, `Foreign.C`, `Foreign.C.{Error,String,Types}`, `Foreign.ForeignPtr`, `Foreign.Marshal`, `Foreign.Marshal.{Alloc,Array,Error,Utils}`, `Foreign.Ptr`, `Foreign.StablePtr`, `Foreign.Storable`, `Numeric`, `Prelude`, `System.Environment`, `System.Exit`, `System.IO`, `System.IO.Error`) plus modern `base-4.13`/`mtl` compatibility modules, enabling direct compilation of real Hackage libraries (`dlist`, `filepath`, `transformers`, `parsec`).

#### Verified Linux link inputs

The CLI parses `.c`, `.o`, `.a`, `.so`, `.dylib`, `-l`, `-L` and `-Wl,` arguments. Publishing an executable also requires [native stack evidence](../tools/verify/resources.py) for every reachable entry. In the ordinary Linux profile, pass a C adapter as source so the verifier can inspect its compiled frames and transfers. Only reviewed system calls and libraries are allowed across the external boundary. For example, the [SQLite adapter](../native/sqlite.c) requires the matching reviewed source and `-lsqlite3`. See the [exact adapter and library pairs](../tools/verify/adapters.py). Bundled runtimes such as KUDA have separate checks. Closed resource contracts and parallel programs impose additional restrictions.

Try this minimal adapter in an empty directory with `fhs` on PATH.

```sh
printf '%s\n' '#include <stdint.h>' 'int64_t answer(void) { return 42; }' > answer.c
cat > Main.hs <<'EOF'
module Main where
foreign import ccall "answer" answer :: IO Int
main :: IO ()
main = answer >>= printInt
EOF
fhs -O2 Main.hs answer.c -o ok && ./ok  # prints 42
fhs -O2 Main.hs answer.c -lstdc++ -o refused  # exits 2
```

Generic prebuilt objects, archives, shared libraries, search paths and arbitrary linker flags lack the required evidence. The second command can leave LLVM IR but publishes no executable. Run opaque vendor SDKs in a separate process and communicate over an explicit protocol.

## 2. Explicitly Rejected Features & Strict / No-GC Boundary

These diagnostics apply at every optimization level. A `~pat` pattern is accepted for source compatibility and matched strictly.

| Unsupported Feature | Error Message (substring) | Test |
|---|---|---|
| Infinite list ranges (`[1..]`, `[1,2..]`) | `infinite list ranges are not supported` | Parser |
| Deriving `Enum` for constructors with fields | `deriving Enum requires constructors with no fields` | `tests/err/derive_enum.hs` |
| Deriving `Ix` for multi-constructor types with fields | `deriving Ix requires an enumeration or a single constructor` | `tests/err/derive_ix.hs` |
| Ambiguous `Num` under `default ()` | `ambiguous class constraint: FastPrelude.Num` | `tests/err/default_ambiguous.hs` |
| Missing constraint in polymorphic local signature | `missing constraint` | `tests/err/local_sig_constraint.hs` |
| Kind mismatch (e.g. `instance Functor Int`) | `kind mismatch` | `tests/err/kind_mismatch.hs` |
| Excess explicit type applications (`id @Int @Bool`) | `too many type applications` | `tests/err/type_app_too_many.hs` |
| Duplicate pattern variables (`f x x = ...`) | `conflicting definitions for pattern variable` | `tests/err/pat_dup_var.hs` |
| Missing/unknown/duplicate fields in record syntax | `missing field` / `has no field` / `duplicate field` | `tests/err/record_*.hs` |
| Recursive non-function local value bindings | `recursive value bindings are not supported` | Spec |
| Function values escaping into ADTs or tuples | `escapes into data` | `tests/err/escape_data.hs`, `escape_tuple.hs` |
| Unbounded recursive closure/type growth | `unbounded specialization` | `tests/err/escape_grow.hs` |
| Allocation outside any region | `allocation outside of any region` | `tests/err/alloc_outside.hs`, `list_comp_region.hs` |
| Region-backed values escaping `withRegion` | `escapes region` | `tests/err/region_escape.hs`, `tests/err/region_ptr.hs` |
| Storing region-backed values inside `Ref` | `Ref contents must be region-free` | `tests/err/ref_boxed.hs`, `tests/err/ref_ptr.hs` |
| Inconsistent foreign declarations | `conflicting foreign signatures` | `tests/err/ffi_conflicting_import.hs` |
| Export signature differs from definition | `foreign export type mismatch` | `tests/err/ffi_export_mismatch.hs` |
| MIR frame estimate exceeding `--max-frame` | `exceeds the stack frame limit` | `tests/err/frame.hs` |

## 3. `FastPrelude` & Standard Library Modules

The [library](../lib/) contains **243 modules** including [FastPrelude](../lib/FastPrelude.hs). The module names listed above describe the compatibility surface. Look at the module exports for the supported subset. FastHs uses strict evaluation. Native adapters can allocate external memory and depend on operating system facilities.

| Area | Entry points |
|---|---|
| Text, collections and parsing | [Data.Text](../lib/Data/Text.hs), [Data.Map](../lib/Data/Map.hs), [Data.Aeson](../lib/Data/Aeson.hs), [Text.Parsec](../lib/Text/Parsec.hs) |
| Arithmetic and time | [Data.Decimal.Scaled](../lib/Data/Decimal/Scaled.hs), [Data.Time.Zoned](../lib/Data/Time/Zoned.hs), [Numerics](NUMERICS.md), [Statistics](STATISTICS.md) |
| Concurrency and networking | [Workers and parallel loops](CONCURRENCY.md), [Network.Reactor](../lib/Network/Reactor.hs), [Network.WebSocket](../lib/Network/WebSocket.hs) |
| Databases and services | [Native prerequisites](SYSTEM_LIBRARIES.md), [PostgreSQL, Redis and request lifetime](BACKEND.md) |
| Graphics and machine learning | [Studio](STUDIO.md), [Studio 3D](STUDIO3D.md), [KUDA](KUDA.md) |

Tests include [strict_h2010.hs](../tests/ok/strict_h2010.hs), [new_libs.hs](../tests/ok/new_libs.hs), [opt_equiv.hs](../tests/ok/opt_equiv.hs), [props_verify.hs](../tests/ok/props_verify.hs), [prelude_api.hs](../tests/ok/prelude_api.hs), [hkt_monad.hs](../tests/ok/hkt_monad.hs), [stdlib_modules.hs](../tests/ok/stdlib_modules.hs), and [hackage_compat.hs](../tests/ok/hackage_compat.hs).

- **Numeric, bitwise & comparisons**: `Num`, `Real`, `Integral` (`quot`, `rem`, `div`, `mod`, `quotRem`, `divMod`, `fromIntegral`, `even`, `odd`, `gcd`, `lcm`, `^`, `^^`), `Fractional` (`/`, `recip`), `RealFrac` (`properFraction`, `truncate`, `floor`, `ceiling`, `round`), `Floating` (`pi`, `sqrt`, `exp`, `log`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh`, `**`, `logBase`), `min`, `max`, `==`, `/=`, `<`, `<=`, `>`, `>=`, `andI`, `orI`, `xorI`, `shlI`, `shrI`, `ashrI`
- **Booleans, functions, Functor/Applicative/Monad**: `&&`, `||`, `not`, `otherwise`, `id`, `const`, `.`, `flip`, `$`, `fst`, `snd`, `curry`, `uncurry`, `maybe`, `either`, `until`, `error`, `undefined`, `Maybe`, `Either`, `Ordering`, `fmap`, `<$>`, `<$`, `pure`, `liftA2`, `<*>`, `*>`, `<*`, `>>=`, `>>`, `return`, `fail`, `=<<`, `mapM`, `mapM_`, `forM`, `forM_`, `sequence`, `sequence_`, `when`, `unless`, `void`
- **Characters, strings, Show & Read**: `Char`, `ord`, `chr`, `isDigit`, `isUpper`, `isLower`, `isAlpha`, `isAlphaNum`, `isSpace`, `strLen`, `strAt`, `strSlice`, `strEq`, `strCmp`, `strAppend`, `showInt`, `strFromChars`, `strToChars`, `strConcat`, `strNull`, `lines`, `unlines`, `words`, `unwords`, `ShowS`, `show`, `showPrec`, `showsPrec`, `shows`, `showString`, `showChar`, `showParen`, `readsPrec`, `read`, `readMaybe`, `readParen`
- **Tail-recursive list library**: `snoc`, `reverse`, `map`, `filter`, `foldl`, `foldl1`, `foldr`, `foldr1`, `scanl`, `scanr`, `length`, `++`, `concat`, `concatMap`, `zip`, `zip3`, `zipWith`, `zipWith3`, `unzip`, `unzip3`, `null`, `head`, `tail`, `last`, `init`, `!!`, `take`, `drop`, `splitAt`, `span`, `break`, `takeWhile`, `dropWhile`, `replicate`, `sum`, `product`, `maximum`, `minimum`, `and`, `or`, `any`, `all`, `elem`, `notElem`, `elemBy`, `lookup`, `lookupBy`, `enumFromTo`, `enumFromThenTo`
- **I/O, files, processes & regions**: `print`, `printInt`, `readInt`, `printFloat`, `printDouble`, `readFloat`, `readDouble`, `putInt`, `putStr`, `putStrLn`, `ePutStr`, `ePutStrLn`, `putChar`, `openOut`, `hPutStr`, `hPutStrLn`, `hPutInt`, `hClose`, `fileExists`, `readFile`, `writeFile`, `getArgs`, `getEnv`, `system`, `exitWith`, `panic`, `withRegion`, `newRef`, `readRef`, `writeRef`

`system [program, arg1, ...]` runs an executable directly and returns its exit code. Each `Str` is one argument, including empty strings and arguments containing spaces, quotes or backslashes. On Windows the runtime converts UTF-8 paths, arguments and environment variables at the UTF-16 OS boundary. File contents and line endings are read and written as bytes.

### Exact JSON and ordered objects

[`Data.Aeson`](../lib/Data/Aeson.hs) keeps object members in source order. `Object` is now a list of `(String, Value)` pairs. Use `lookup`, `(.:)` or `(.:?)` for a field. Decoding and `object` keep the last occurrence of a repeated key, in its last position. Converting explicitly to `Data.Map` sorts the keys.

`decodeValueStr` and `decode` retain the validated numeric token in `ExactNumber Str` when rendering a `Number Double` would change it or the number exceeds the compact conversion range. A slice can retain its input buffer. Both encoders preserve exact tokens and emit `null` for invalid manually constructed tokens. Use `withNumber` or `FromJSON Double` when floating-point rounding is acceptable. `FromJSON Int` and `FromJSON Integer` require integer tokens and reject overflow for `Int`.

```haskell
case decode "{\"z\":1766899200123456789,\"a\":1.2300}" :: Maybe Value of
  Just v -> putStrLn (strFromChars (encode v))
  Nothing -> putStrLn "invalid input"
```

The result is `{"z":1766899200123456789,"a":1.2300}`. Parsing and rendering use explicit traversal stacks in the region. Budget region space for input size, nesting and output, including indentation for `encodePretty`. See the [boundary tests](../tests/ok/aeson_exact.hs).

### Byte scans and scoped file access

[`Data.ByteScan`](../lib/Data/ByteScan.hs) exposes `mask32 s i value mask`. Bit `k` of its result is set when byte `i + k` and `value` agree on the bits selected by `mask`, for `0 <= k < 32`. Both parameters use their low byte. The load permits unaligned slices and traps if any of those 32 bytes is outside the slice. Use a scalar tail for shorter inputs. `leadingZeros` and `trailingZeros` return 64 for zero. `population` and `Data.Bits.popCount` on `Int` count the set bits of a 64-bit word. These operations can run in scoped workers and under `--safe`. [Example](../tests/ok/bytescan.hs)

[`System.FileView.readFileView`](../lib/System/FileView.hs) takes a regular file path and returns `IO (Maybe Str)` in the current region. Open, size, mapping or read failures return `Nothing`. POSIX files of at least 512 KiB use a private, read-only mapping that is released on region exit. Smaller files and Windows files are read into the region. The input must remain unchanged while borrowed. Concurrent truncation can cause a bus error. Use `readFile` for a private copy. Open views on the owner thread outside `--safe`. Scoped workers can read a view until they join. The driver links file mapping support only when used. If linking `-S` output manually, compile `rt/fastrt.c` with `-DFAST_FILE_VIEWS` for such a program. [Example](../tests/ok/file_view.hs)

A mapped view keeps its file descriptor until region exit. For sequential access, pass a bounded slice to `readWindow :: Str -> IO Str` in a fresh inner region and finish consuming it there. For parallel reductions, `parWindowSum workers f slices` calls `f slice index` at each zero-based list position and sums its `Int` results. Each worker reuses a 60 KiB stack buffer for positioned reads from file mappings. The compiler checks the buffer against `--max-frame` and applies the usual read-only worker restrictions. A nonmapped string, an oversized parallel slice or a failed positioned read uses the original view. [File search example](../bench/fasths/grep.hs)

### Binary data and wide products

- [`Crypto.Hash.SHA256`](../lib/Crypto/Hash/SHA256.hs) accepts raw bytes in `sha256Str` and `sha224Str`. The matching `sha256Chunks` and `sha224Chunks` take `[Str]`, in order, with no separators. Chunk boundaries may fall within UTF-8 characters. Each call returns a raw 32- or 28-byte `Str` in the active region. The runtime retains no input pointer and uses a fixed amount of scratch space. On supported x86-64 Clang builds outside Windows, runtime CPU detection selects SHA instructions. Little-endian AArch64 Clang builds on Linux check `HWCAP_SHA2`. Apple targets with `__ARM_FEATURE_SHA2` use the extension directly. Other targets use the scalar implementation. Define `FASTHS_SHA2_SCALAR` when compiling the runtime to exercise the fallback.
- [`Foreign.Marshal.Utils`](../lib/Foreign/Marshal/Utils.hs) provides `copyStrToPtr dst capacity raw` and `copyPtrToStr src n`. Both preserve NUL bytes. The first checks the declared capacity and supports overlap. The second returns an independent region-owned copy. The caller must ensure that the pointer is live and covers the claimed extent. Raw pointers remain outside `--safe`.
- [`Data.Word.Wide`](../lib/Data/Word/Wide.hs) uses `Int` to hold 64-bit words. `mul64 x y` returns the precise unsigned product as `(high, low)`. `mulHigh64 x y` returns just the upper word. `mulSigned64 x y` interprets both inputs as signed and returns the two's complement product in the same order. For example, `mul64 (-1) 2` returns `(1, -2)` and `mulSigned64 (-1) 2` returns `(-1, -2)`.

#### Native 128-bit integers

`Data.Int` exports `Int128` and `Data.Word` exports `Word128`. [`Data.Wide`](../lib/Data/Wide.hs) exports both and the conversions `int128 high low`, `word128 high low`, `int128Words` and `word128Words`. Each `Int` holds a raw 64-bit word, high first. For example, `word128 0 (-1)` is 2⁶⁴ − 1. Use the word pair at C interfaces. Direct 128-bit foreign exports are unsupported.

Arithmetic and conversion between machine integers wrap modulo 2¹²⁸. The compiler lowers literals, fixed-width `fromIntegral` conversions and arithmetic to LLVM scalars. Integer formatting, reading and conversion through arbitrary-precision `Integer` require a region. `quot` truncates toward zero. Division by zero and signed minimum divided by −1 trap, while `rem minBound (-1)` is zero. `Bits` rejects negative directional shifts, saturates shifts at 128 bits and rotates modulo 128. LLVM may lower division to a compiler runtime call.

#### Fixed records

[`Data.Binary`](../lib/Data/Binary.hs) treats a `Str` as bytes. `encodeRecords width count fill` allocates one payload of `width * count` bytes in the active region and calls `fill` with each zero-based index and its writer. Thread the returned writer through each field in order. Each record must be filled exactly. Invalid sizes, overrun, underfill and returning another buffer's writer trap. `encode width fill` handles one record. An empty collection still requires a positive record width.

```haskell
import Data.Binary
import Data.Word

pack :: Word64 -> Str
pack value = encode 10 (putWord64BE value . putWord16LE 1)

readValue :: Str -> Int -> Maybe Word64
readValue raw i = case recordAt 10 i raw of
  Nothing -> Nothing
  Just row -> getWord64BE row 2
```

Use `putWord8` or `getWord8`, and the `LE` or `BE` suffix for 16, 32, 64 and 128 bits. Offsets are byte offsets, including unaligned ones. `recordCount` and `recordAt` reject partial trailing records. Out-of-range reads return `Nothing`. `recordAt` and `getBytes` return borrowed views valid for the lifetime of the source region. `putBytes` copies its payload. The module uses internal primitives outside the current `--safe` profile.
