# Staging scalar and fixed-shape derivatives

Use the opt-in build driver on Linux x86-64 with a current compiler and its
matching libraries. Each destination must be new.

~~~sh
python3 -B tools/ad/stage.py qa/ad/Polynomial.hs --differentiate f --no-alloc -o build/ad-grad
python3 -B tools/ad/stage.py qa/ad/Polynomial.hs --differentiate shared --mode jvp -o build/ad-dir
python3 -B tools/ad/stage.py qa/ad/Loss.ir --no-alloc -o build/ad-tensor
python3 -B tools/ad/stage.py qa/ad/Loss.json --reference -o build/ad-boxed
python3 -B qa/ad/test_stage.py -v
python3 -B qa/ad/measure.py
~~~

## Inputs and observable contract

* The source mode accepts a small ASCII module with a simple module header,
  one explicit signature and one equation per function, each on its own line.
  Functions take and return scalar `Double` values. Use literals, variables,
  unshadowed local bindings, addition, subtraction, negation, multiplication
  and direct acyclic calls. For example, `f x y = x*x*y+x` in the first fixture
  gives 14, 13 and 4 at (2,3). Each declaration is checked, including unused
  helpers. Unsupported names, IO, foreign declarations, references, branches,
  recursion and division fail before differentiation. The driver reports the
  source equation line and propagates compiler diagnostics. It exports probes
  in a temporary copy, checks types and effects through the ordinary compiler
  and reads the typed First dump at O0 before MIR simplification. A change to
  the supported dump syntax must pass the structural reader.
* `Loss.json` uses a topological array. Inputs carry a shape, constants a shape
  and finite flat data, reshape a source index and shape, negation and sum one
  index, and add, sub and mul two indices each. The last stage must be scalar.
  Both this format and source mode generate a gradient or one directional JVP.
* `Loss.ir` is the versioned text from `Numeric.DerivativeIR.dumpProgram`.
  Its own derivative kind controls execution. The reader supports fixed
  arithmetic, literals, reshape, broadcast and its adjoint, axis expansion
  and summation. The hexadecimal binary64 field is authoritative. The full
  library additionally supports operations outside the staged subset.
  Every input, seed and intermediate in this format must be finite, even if
  unused. A nonfinite lane returns the canonical quiet NaN for every selector.
  Invalid shapes, references and unsupported primitives reject the build.

An unboxed worker exports `ad_eval` using the C calling convention. It takes
a signed 64-bit selector and one signed 64-bit word per scalar argument and
returns the binary64 result as a signed 64-bit word. Use a bit copy in both
directions. Place row-major primals in declaration order, followed by seeds.
Select flattened primal outputs first, then derivative outputs. For a scalar
gradient, slot zero reads the value and slots one through N read its partials.
For the directional mode the second block supplies the direction and slot one
reads the derivative. Invalid selectors yield a quiet NaN. Evaluate one
selector per call. The allocating reference fixture instead uses a closed
`fast_main` driver with zero-valued inputs. The numerical tests generate
additional drivers with explicit arguments and call the same worker.

## Transformation and limits

The real derivative of a product is the sum of the two weighted input
derivatives. A reverse sweep starts with one at the scalar result, visits
nodes backwards and accumulates a contribution for **each** incoming edge,
including repeated operands. The forward sweep propagates the supplied
directions in topological order. A reshape preserves row-major lane order.
Broadcast repeats references, so its pullback adds contributions to the
same lane. Reductions use a left fold from positive zero in traversal order.
Floating-point evaluation follows binary64 operations at the selected
optimization level. The derivative describes real arithmetic on the finite
domain. It does not differentiate the rounding function. Exceptional values
in ordinary arithmetic follow the compiler's floating-point settings.

Staging happens once on the build host. `--reference` retains the original
schedule. The default performs one forward and one backwards pass after
differentiation.

1. Reading a known lane from an immutable product returns that lane's
   defining scalar. A single-use producer can feed a reduction directly.
   Shared or saved producers keep a single scalar binding for every consumer.
   Shape aliases need no traversal. The pass never duplicates a producer
   to fuse it into separate consumers.
2. Nodes with identical operations, ordered operands and payloads can reuse
   the first computed bits. Constants use their complete bit representation.
   No reassociation, sign-changing zero rewrite or contraction is requested.
3. Retain the transitive operands of every output, checked value and input.
   Only unreachable pure arithmetic may disappear. Failure checks remain
   roots even for a dead numeric result. Exact duplicate checks can share.

The build limits are 64 KiB of input, 128 stages, rank four, 64 lanes per
tensor, 16 scalar input words including seeds and 512 scalar nodes including
derivatives. The source subset additionally limits size to 16 KiB, 32
functions, 1,024 characters per expression and 256 expanded calls.
Dimension products and byte sizes must fit signed 64-bit counters. Zero
extents have zero lanes. Rank zero has one. The driver rejects graphs beyond
the limits. It never silently switches to another execution mode.

## Evidence and resource contract

`plan.json` reports use counts, stores, operations and output selection before
and after optimization. The plan estimates logical payload only. The host
uses dynamic memory to construct the graph. Its peak is unknown and
`--require-host-bound` fails closed. There is no runtime graph construction.
Call the evaluation entry with the runtime initialized, no outstanding
Region and no concurrent or recursive invocation. The caller owns the
argument and result words. Scratch includes scalar temporaries, saved values
and any retained products. A product uses an eight-byte tag and eight bytes
per lane until Region exit. No storage is reclaimed partway through a call.

The generated `Kernel.hs` passes through ordinary MIR and native checks.
See `kernel.mir`, `kernel.ll`, `kernel` and `verification.json` in the bundle.
The MIR is a separate inspection dump. The linked candidate digest, source
and LLVM checksums, target, entry, Region use and native stack report must
agree before publication. `--max-stack`, `--max-region`, `--max-call-depth`
and `--max-region-depth` impose budgets. `--no-alloc` separately rules out
allocation. An unsuccessful build leaves the target absent or preserves an
existing bundle. Use the digests to identify the exact successful build.

On one Linux x86-64 O2 run the polynomial and imported tensor evaluation
entries required 136 and 184 stack bytes respectively with zero Region bytes
and call depth one. The boxed squared-error example required 48 Region
bytes, stack 424 bytes and depth three. The optimized JSON example removed
both two-lane products and their materializations. Its stack bound was 136
bytes. These values depend on the target and compiler.

The [timing sample](../qa/ad/measurement.json) compares the same JSON loss
at O2 with identical checksums. Across 15 alternating pairs the reference
and fused medians were 13.14 and 9.48 ns per selector. Each observation
includes process startup, 2,000 priming calls, 200,000 measured calls, one
output and exit. The denominator is 200,000. The host was shared and the
measurements include scheduling noise. The resource certificates apply to
the individual entries, outside the timing loop.

Regression tests check bit patterns before and after staging at O0, O1 and
O2, compare with analytic results and a library evaluator, and exercise
each positive budget at its boundary and one unit below. The library oracle
uses the LLVM test interpreter. Z3 checks selected real derivative identities
and equality under uninterpreted word operations for fixed schedules.
These checks cover the documented rules and fixtures. They do not prove
every graph or target. The transformation is a separate staging pass and
leaves the compiler's MIR passes and LLVM generator unchanged.

## Fixed-domain reverse loops

Use the [loop planner](../tools/ad/loops.py) for a sum of pointwise terms
over a vector or rectangular matrix. It stages a pure FastHs source module
with one gradient function. It does not change the scalar entry points,
their resource certificates, or their expansion limit.

```sh
python3 -B tools/ad/loops.py qa/ad/Adjacent.json build/Gradient.hs
python3 -B qa/ad/test_loops.py -v
```

Pass one `V.Vector Double` per input or parameter in declaration order.
Matrices use row-major storage. The output pair holds the scalar loss and
the concatenated partials of the active inputs in declaration order.
The JSON manifest gives zero-based offsets by node index. Shape mismatches
and non-finite arguments, loss or gradients fail at run time. Graph errors
are rejected before creating the destination.

The graph uses the same topological array convention as the scalar driver.

* `input` is active and `parameter` supplies runtime values held fixed
  during differentiation. A scalar `const` carries shape `[]` and a singleton list.
* `slice` takes a vector input index, first element and positive length.
  Two views with stride one, offsets zero and one and exactly one element
  of overlap between consecutive terms need just one rolling adjoint.
  More general fan-out adds into the result in increasing lane order.
* `add`, `sub`, `mul` and `neg` share scalar intermediates within each lane.
  Inputs and scalars can broadcast to the reduction domain.
* One optional `matmul` takes two input matrices, possibly the same one.
  Its factors cannot also be pointwise operands. End with `sum`, optionally
  multiplied by a scalar constant. Every stage must reach the loss.
* The staged graph admits up to 128 nodes, 16 arguments, rank two, positive
  extents, at most 2^20 elements per tensor and 2^20 total input elements.
  The host bounds the estimated lane and contraction work before emission.

The default schedule keeps one lane live for pointwise work. For a product
it uses `Data.Matrix.multiply` including its ordered SIMD kernels and computes
only active transpose products. `--policy store` requires the dense matrix
payloads to fit the 2^20-word planning budget. The automatic plan falls
back to lane-by-lane contraction above that limit. `--policy recompute`
separates the primal and pullback sweeps, retains only the inputs and loss,
and recomputes each dot product on demand. This exchanges computation for
storage. The reported saved words count logical matrix payloads and exclude
the result, inputs, runtime headers, captures and alignment.

Build the vector caller with the current library region profile
(`--legacy-regions`) and a bounded enclosing `withRegion`. The compiler
cannot currently certify the dynamic list allocations with `MaxRegion`.
The estimates are not stack or allocation certificates. The loop path
retains each repeated edge and uses ordered binary64 operations. Reduction
order can differ from a scalar tape, in particular for overlapping views
and broadcast gradients. Compare general floating-point results with a
numerical tolerance. The [native tests](../qa/ad/test_loops.py) also
check exact dyadic fixtures, primal and derivative overflow, shape errors,
adjoints of shared operands and the Hessian-vector path. Z3 checks the
local real identities, address bounds and packed tags. The full source
generator is not formally verified.
