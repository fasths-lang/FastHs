# FastHs Compiler & Runtime Design

## 1. Compilation Pipeline

The self-hosted FastHs compiler consists of `src/Main.hs` and the modules under `src/Fhs/`.

```mermaid
flowchart LR
    Src["Source (.hs)"] --> Lex["Lexer + Layout"]
    Lex --> Parse["Parser (AST)"]
    Parse --> Load["Loader (Topo Order)"]
    Load --> Ren["Rename (Scope & Fixity)"]
    Ren --> Des["Desugar (Match/SCC)"]
    Des --> Inf["Infer (SCC HM)"]
    Inf --> Spec["Spec (Closure Elim)"]
    Spec --> Mir["Mir (Storage & Loops)"]
    Mir --> Chk["MirCheck (R1-R12)"]
    Chk --> LL["LLVM (Streaming .ll)"]
    LL --> Clang["clang + rt/fastrt.c"]
    Clang --> Bin["Native Executable"]
```

Stage responsibilities:

1. **Lexer & Layout (`Fhs.Lexer`, `Fhs.Layout`)** retain the spelling of decimal fractions and exponents until their precision is known, distinguish character codes from numeric literals, and apply Haskell 2010 indentation layout.
2. **Parser (`Fhs.Syntax`, `Fhs.Parser`)** reads class and instance declarations and qualified signatures. It keeps operator chains flat for fixity resolution.
3. **Loader & Renamer (`Fhs.Loader`, `Fhs.Rename`)**: topologically loads modules, injects `FastPrelude`, enforces module export/import/`hiding` lists and `module N` re-exports, resolves top-level and local expression/pattern operator precedence via shunting-yard, checks pattern variable linearity, and distinguishes local vs. canonical qualified global names.
4. **Desugaring (`Fhs.Desugar`)**:
   - `Fhs.Derive` expands a renamed `deriving` clause into ordinary instance methods (including record and infix `Show` formatting). Derived methods can share a single constructor-tag function.
   - Generates record field selector functions and lowers records (construction, polymorphic updates, patterns), pattern guards, list comprehensions (via `foldl`/`snoc`), `do`, operator sections, lists, string patterns, concrete local type signatures, and tuples into Core AST;
   - Computes Kosaraju SCCs (`stronglyConnCompInt`) to mark recursive boxed `data` types and split local `let`/`where` bindings (rejecting recursive non-function values);
   - Implements sequential pattern-match compilation with **join-point sharing**: when a row has > 1 failure points and the fall-through exceeds 40 AST nodes, emits `let $fail = \($u :: ()) -> tail`, reducing multi-row nested pattern compilation from exponential to linear while keeping small fall-throughs inline so simple self-tail-recursive loops remain `SLoop`s.
5. **Type inference (`Fhs.Types`, `Fhs.Classes`, `Fhs.Infer`)** checks each method implementation against its instance signature. It reduces class constraints through the instance and superclass declarations before generalizing each group of top-level bindings. Generalized local bindings retain their constraints.
   - After collecting all instance heads, the compiler starts derived contexts empty and reduces field and superclass constraints until no new constraints appear. This handles mutually recursive types and fields with handwritten instances.
   - `Fhs.Effects` checks [effect rows](LANGUAGE.md#explicit-effects) on typed Core with annotations intact. `Fhs.EffectLib` refines signatures using the installed source path and defining name. `Spec` uses the erased `IO` shape and supplies the specialization memo to the verifier.
6. **Static Closure Elimination & Monomorphization (`Fhs.Spec`)**:
   - Starting at `main`, resolve each method to its implementation or default using the concrete class argument. The resolved function enters the ordinary specialization cache, including when passed to a higher-order function.
   - A `newtype` with derived instances retains its type identity through instance selection. Construction and pattern matching then use its single field directly, preserving the field's MIR layout and region properties.
   - Round decimal literals once after selecting the built-in `Float` or `Double` instance. MIR carries the width and exact bits, and LLVM emits typed constants, arithmetic instructions, and IEEE comparisons.
   - Tracks compile-time values `Val = VAtom Atom | VClo Clo` in direct style (zero nested recursive CPS closures) with `StrMap`-indexed memoization;
   - Lifts local lambdas and recursive lambda groups (`LamGroup`) to top-level first-order functions with captured variables flattened into ordinary parameters;
   - Syntactically flattens `FastPrelude.$` and special-cases `FastPrelude.withRegion` so region bodies evaluate with `inRegion = True`;
   - Performs linear single-use `CLet` list-pipeline fusion (inside active regions while strictly preserving evaluation and trap order) across `map`, `filter`, `filterMap`, `mapFilter`, `reverse`, `concatMap`, `sum`, `product`, `length`, `foldl`, `foldr`, and integer ranges, and lowers primitive `Int`/`Char`/`Str` class methods directly;
   - Enforces closure-escape rejection, region allocation contexts, region-free return/Ref checks, and specialization bounds (5000 per head, 1,000,000 total, shape/type depth 30).
7. **Storage-Annotated MIR (`Fhs.Mir`)**: explicitly annotates 4 storage classes (`SReg`, `SSlot`, `SParamVal`, `SParamRef`) and lowers self-tail-recursive functions with scalar or small unboxed value-ADT (`<= 64` bytes) parameters to `SLoop`/`SContinue`.
8. **MIR safety verification** runs in `Fhs.MirCheck` at `-O0`, `-O1` and `-O2`. The `--selftest-mircheck` command checks 44 negative cases across R1–R12 and the export ABI, plus a valid wrapper.
9. **Streaming LLVM IR Emitter (`Fhs.LLVM`)**: streams instructions function-by-function directly to the output file descriptor (`hPutStrLn`) without concatenating the whole module in memory; emits `fastcc` + `nounwind` on parameterized internal functions, `inlinehint` on tiny non-recursive leaf functions, by-value register return for unboxed ADTs `<= 16` bytes, inline `<= 8`-byte literal & pointer-equality fast paths for `strEq`, and deterministic counters + `StrMap`/insertion-order lists guaranteeing byte-identical bootstrap fixpoints across all platforms.

## 2. MIR Safety Rules (R1–R12)

| Rule | Description |
|---|---|
| **R1** | All variable/operand types are valid and match scalar vs. aggregate storage classes. |
| **R2** | Writing to parameters (`SParamVal`/`SParamRef`) is forbidden. |
| **R3** | Path-sensitive initialization check: every variable must be assigned on all paths before any read. |
| **R4** | Every path must terminate with `SReturn`, `STrap`, `SPanic`, `SExit`, `SContinue`, or `SLoop`; no fall-through or statements after terminators. |
| **R5** | Unboxed aggregate destination writes (`SSet`) must not alias any RHS operand. |
| **R6** | Total local stack frame bytes per function must not exceed `--max-frame` (default 65536 bytes). |
| **R7** | `RPrim`, `RCall`, `RCon`, `RField`, and `RTag` argument types, arities, tags, and return types must match. |
| **R8** | Region allocations (`RAlloc`, allocating primitives, calls to `inRegion` functions) are allowed only inside an active region. |
| **R9** | `SRegion` result type must be region-free; `SReturn`/`SContinue` are forbidden inside `SRegion`; all inner locals go out of scope upon exiting `SRegion`, leaving only the destination variable live. |
| **R10** | `Ref` creation, read and write require region-free element types. |
| **R11** | [Parallel tasks](CONCURRENCY.md) borrow inputs read-only. Check worker signatures, region-free results, capture size, nested `Ref`s and the effects of all reachable functions. |
| **R12** | Check effect bounds along the call graph before and after optimization. Validate adapter provenance and foreign symbols. Drop adapter privileges on user callbacks. Open rows depend on frontend and caller checks. |

Before machine lowering, `Fhs.Spec` checks for pointer types in region results and `Ref` contents, including fields in value ADTs and newtype wrappers. The MIR representation alone loses this distinction because `Ptr` and `Int` both lower to `MInt`. Explicit conversion of an address to `Int` loses provenance in ordinary mode.

The verifier checks each export against its specialized function, including the extra world argument for IO. It rejects duplicate exports, reserved runtime symbols and conflicting direct call signatures. The source declaration and the external implementation still need to agree on the C ABI, ownership and lifetime.

With `--safe`, the loader restricts user primitive definitions and foreign imports. MirCheck walks calls from main and every export and rejects unapproved primitives and parallel scopes. A successful check alone establishes no native stack or region capacity bound. See the [verification guide](../qa/README.md) for the separate entry-point analysis and its trusted components.

## 3. Regions, ABI & Zero-Heap Runtime

- **Static Pool & LIFO Regions (`rt/fastrt.c`)**:
  - Regions share a fixed-capacity pool. Applications default to 1 GiB, configurable with `--pool=BYTES`. The compiler uses 4 GiB. Linux uses `.bss` with the medium code model for x86-64 pools of 2 GiB or more. macOS uses zero-fill storage for smaller pools and reserves larger ones with a single `mmap` on first allocation. Windows reserves the address range with `VirtualAlloc` and commits it in 64 KiB increments as needed.
  - Region stack supports up to 256 nested frames with 8-byte aligned bump allocation and O(1) watermark reset on `region_exit`; capacity exhaustion traps deterministically with exit code 1.
- **Data Layout & ABI**:
  - `Int` -> `i64`, `Float` -> `float`, `Double` -> `double`, `Bool` -> `i1`, `()`/`World` -> `i8`, `Str` -> `{ ptr, i64 }`, `MBox`/`MRef` -> `ptr`, unboxed ADTs -> `%Ln = type { i64, ... }` (leading constructor tag).
  - Across the C runtime boundary, `Str` is passed as separate `(ptr, i64)` arguments and returned via a caller-supplied `FastStr *out` pointer to avoid platform struct-ABI discrepancies.
  - Unboxed aggregate arguments `<= 128` bytes are passed by value (larger ones borrowed read-only via `ptr`); unboxed aggregate returns `<= 16` bytes return by value in registers, while larger ones write into a hidden first parameter `ptr noalias %out`.
  - In the C runtime, `fast_alloc_inline` provides an inline bump-pointer fast path for string append/format/alloc, and `fast_rt_str_to_chars` uses an 8-byte ASCII widening fast path; `fhs` reuses precompiled `rt/fastrt.o` on Linux, macOS, and Windows to avoid recompiling the runtime on every build.
- **Floating-point text conversion** uses the same decimal parser in the compiler and runtime. It compares decimal digits with exact binary midpoints using a fixed-size stack buffer. Formatting selects the shortest significand that rounds back to the input value. The native linker discards unused conversion and I/O routines.
- **Allocation boundaries**:
  - POSIX hosts use file descriptors and `fork`/`execve`/`waitpid`. Windows uses binary file descriptors and `CreateProcessW`. It converts each OS argument or environment vector on first access and retains the UTF-8 snapshot for the process lifetime.
  - The emitter declares runtime helpers, LLVM intrinsics and reachable foreign calls. The suite inspects the runtime object's imports, a sample executable's allocator imports, and the removal of unused floating-point functions. On Windows it reads PE imports and the linker map. [Tests](../tests/run.py)
  - `Spec` eliminates closures through specialization. Both `Spec` and `MirCheck` check region escape, including at `-O0`. The runtime checks pool capacity at allocation time. Native adapters may use the C allocator and have separate resource contracts.

### Packed arrays and shared tails

`MList` occupies two machine words, a pointer to the first element and an encoded signed length. `[]` has a null pointer. A cons cell stores its element and tail inline. Packed elements use their LLVM ABI stride, so each `Int` occupies eight bytes. Slices and reversed views share storage and preserve logical evaluation order.

The array header records the initialized frontier, capacity and owning region depth. An append can fill a spare slot only for a prefix at the frontier in the current region. Appending to an older branch, slice, reversed view or outer-region value copies its visible contents first. A full buffer doubles in capacity. Size arithmetic is checked before using the ordinary region allocator. MirCheck verifies types, allocation contexts and region escape for both representations. [LLVM access and append fast path](../rt/list.ll) · [Growth and copying](../rt/list.inc)
