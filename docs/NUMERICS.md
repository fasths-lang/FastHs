# Numerical computing

For fixed-shape kernels and opt-in differentiation of scalar functions, see [Staged derivatives](STAGED_AD.md).

Choose the representation before choosing a solver. Use integer or scaled decimal operations for exact units. Use floating point for continuous models and report an error criterion appropriate to the conditioning of the problem.

~~~sh
bin/fhs -O2 --recursion-limit=1024 examples/numeric/Analysis.hs -o build/analysis
build/analysis
bin/fhs -O2 --recursion-limit=1024 examples/numeric/Sensitivity.hs -o build/sensitivity
build/sensitivity
bin/fhs -O2 examples/numeric/TensorAD.hs -o build/tensor-ad
build/tensor-ad
bin/fhs --legacy-regions -O2 examples/numeric/DerivativeIR.hs -o build/derivative-ir
build/derivative-ir
~~~

| Problem | Start here | Suggested independent check |
|---|---|---|
| Differentiate a scalar function | [Forward derivatives](../lib/Numeric/AutoDiff.hs) · [Reverse derivatives](../lib/Numeric/Reverse.hs) | Compare to an analytic derivative away from singularities. |
| Differentiate tensor graphs (grad, JVP, VJP) | [Tensor AD](../lib/Numeric/TensorAD.hs) | Check `<Jv, w> = <v, J^T w>` and compare small cases to `Numeric.AutoDiff.jacobian`. |
| Build and inspect symbolic derivative DAGs | [Derivative IR](../lib/Numeric/DerivativeIR.hs) | Compare interpreted grad/JVP/VJP against `Numeric.TensorAD` and `Numeric.Reverse`. |
| Optimize or integrate | [Quasi-Newton](../lib/Numeric/QuasiNewton.hs) · [Quadrature](../lib/Numeric/Quadrature.hs) · [ODEs](../lib/Numeric/ODE.hs) | Vary starting point and tolerance, inspect convergence. |
| Solve systems | [Factorizations](../lib/Numeric/Factorization.hs) · [SVD](../lib/Numeric/SVD.hs) · [Sparse](../lib/Numeric/Sparse.hs) | Check the residual and sensitivity to input perturbations. |
| Work with dates and cash flows | [Example](../examples/numeric/Finance.hs) · [Yield curves](../lib/Finance/YieldCurve.hs) | Check schedule and units independently of the solver. |
| Process samples | [Statistics](STATISTICS.md) · [Signals](../lib/Numeric/Signal.hs) | Compare against an independent implementation. |

## Tensor automatic differentiation (`Numeric.TensorAD`)

`Numeric.TensorAD` provides an opaque, immutable, topologically ordered binary64 tensor graph alongside `Numeric.Reverse` (preserving the scalar `Numeric.Reverse` API and its packed arithmetic path). Tensors follow [Data.Tensor](../lib/Data/Tensor.hs) conventions: row-major layout, rank-zero scalars (`shape = []`), zero-extent tensors, and trailing-axis broadcasting.

### Supported operations

- Graph inputs (`OpInput`, `addInput`, `declareInput`) and binary64 constants (`OpConst`, `addConst`)
- Trailing-axis broadcast elementwise arithmetic: `OpAdd`, `OpSub`, `OpMul`, and unary `OpNeg`
- Structural views and reductions: `OpReshape`, `OpPermute`, `OpSlice`, `OpSumAxis` (plus `addSumAll` convenience)
- Rank-2 dense matrix multiplication (`OpMatMul`), reusing `Data.Matrix.multiply` (ordered non-FMA inner-index accumulation) with checked row-major layout conversion and fused transpose indexing for `dC @ B^T` and `A^T @ dC`

### Public APIs: `valueGradient`, `jvp`, and `vjp`

Build a graph once with `compileGraph` / `compileScalarGraph` or the pure `GraphBuilder` combinators (`emptyBuilder`, `addInput`, `addMatMul`, ..., `finishGraph` / `finishScalarGraph`). The node count of a compiled graph depends only on the symbolic expression structure, not on matrix dimensions.

- `evalGraph :: Graph -> [Tensor Double] -> Either TensorADError [Tensor Double]` evaluates primal outputs in one forward sweep.
- `jvp :: Graph -> [Tensor Double] -> [Tensor Double] -> Either TensorADError ([Tensor Double], [Tensor Double])` computes `(F(x), J(x) v)` in **one forward sweep** without materializing a dense Jacobian. It requires one tangent tensor per declared input matching each input's exact shape.
- `vjp :: Graph -> [Tensor Double] -> [Tensor Double] -> Either TensorADError ([Tensor Double], [Tensor Double])` computes `(F(x), J(x)^T w)` in **one primal sweep plus one reverse sweep**. It requires one cotangent tensor per graph output matching each output's exact shape. Repeated output references and aliased operands (such as `x * x` or `A @ A`) accumulate all contributions; unused inputs receive zero cotangents of their declared shape.
- `valueGradient :: Graph -> [Tensor Double] -> Either TensorADError (Double, [Tensor Double])` connects scalar-output graphs to `vjp` by supplying the unit cotangent `1.0` of shape `[]`.
- `evalPlan`, `jvpPlan`, `vjpPlan`, `jvpWithStats`, and `vjpWithStats` expose static scratch byte bounds and runtime sweep telemetry so callers can verify linear `O(nodes * tensor_size)` scratch usage rather than `O(input_size * output_size)` Jacobian materialization.

### Shape errors, budgets, non-finite results, and ownership

- **Shape and reference errors**: `compileGraph` and builder operations validate every input index, topological node reference (`0 <= ref < currentNode`), output index, axis bound, permutation bijectivity, slice range (`0 <= start <= extent - dim`), broadcast compatibility, reshape element count, and rank-2 matmul inner dimensions before allocating storage. At evaluation time, `evalGraph`, `jvp`, `vjp`, and `valueGradient` verify argument/seed counts and exact shapes (rejecting wrong rank and equal-sized but differently shaped tensors) before running any kernel. Every failure returns `Left TensorADError` carrying the exact node, input, or output index and shapes, never leaking partially initialized outputs.
- **Separate construction and storage budgets**: `GraphBudget` bounds graph structure (`maxGraphNodes`, `maxRank`) separately from tensor storage (`maxTensorBytes`, `maxTotalBytes`). Element products and `8 * elems` byte counts are checked for 64-bit signed integer overflow before allocation (`SizeOverflow`, `NodeBudgetExceeded`, `StorageBudgetExceeded`).
- **Non-finite results and zero cases**: Constants containing `NaN` or `+/-Infinity` are rejected at build time (`NonFiniteConstant`). Non-finite primal inputs or tangent/cotangent seeds are rejected before kernel execution (`NonFiniteInput`). Non-finite intermediate primals, tangents, or accumulated adjoints abort immediately (`NonFiniteValue`, `NonFiniteDerivative`). Signed zero `-0.0` is finite and preserved by binary64 bit pattern in constants. Zero-extent tensors and empty reductions/products produce exact zero-filled outputs of the mathematically required shape (for example, summing `[2, 0]` on axis `1` yields `[0.0, 0.0]`, and `VJP` of `[0, 3] @ [3, 2]` yields a `[3, 2]` zero gradient for the second operand).
- **Graph immutability and gradient ownership**: A compiled `Graph` is strictly immutable and holds no per-evaluation buffers. Every call to `evalGraph`, `jvp`, `vjp`, or `valueGradient` allocates fresh scratch within the active FastHs Region and returns immutable `Data.Tensor.Tensor Double` values owned independently by the caller. Consecutive calls on the same graph with different inputs or seeds never retain stale adjoints; returned tensors remain valid for the lifetime of the enclosing Region.

## Symbolic derivative programs (`Numeric.DerivativeIR`)

`Numeric.DerivativeIR` lowers a `Numeric.TensorAD.Graph`, a `Numeric.Reverse` node list/tape, or a traced `Numeric.Reverse.Expr` function into an inspectable, closed, topologically ordered derivative program (`DerivProgram`) with explicit primal and seed input signatures, checked per-node shapes, and ordered primal/derivative output references.

### Supported operations and explicit derivative structure

- All tensor operations from `Numeric.TensorAD` (`primal_in`, `const`, `add`, `sub`, `mul`, `neg`, `reshape`, `permute`, `slice`, `sum_axis`, `matmul`) plus explicit derivative operations: `seed_in`, `zeros`, `fill`, `slice_add` (slice scatter-add), `expand_axis` (pullback of `sum_axis`), `broadcast_to`, `reduce_broadcast` (pullback of trailing-axis broadcast), and explicit `permute [1,0]` matrix transposes.
- All scalar arithmetic and transcendental operations from `Numeric.Reverse` (`div`, `abs`, `sign`, `exp`, `log`, `sin`, `cos`, `sqrt`, `tanh`, `tan`, `asin`, `acos`, `atan`, `sinh`, `cosh`, `asinh`, `acosh`, `atanh`) together with numerically stable derivative kernels (`sign_nz`, `zero_nz`, `sech2`, `inv_one_plus_sq`, `inv_hypot1`) that preserve accuracy at large magnitudes (`tanh 25`, `atan 1e155`, `asinh 1e200`, `acosh 1e200`) and kink rejection at `0` (`abs 0`, `signum 0`).
- Shared subexpressions are stored once in topological SSA order, so chains of shared steps exhibit strictly linear DAG growth in both JVP and VJP/Grad expansion. Scalar constants preserve exact IEEE-754 binary64 bit patterns (`0x...`).

### Construction, budgets, failure modes, and artifact lifetime

- Builders: `buildPrimalProgram`, `buildJVPProgram`, `buildVJPProgram`, `buildGradProgram` (from `Numeric.TensorAD.Graph`); `buildScalarPrimalProgram`, `buildScalarJVPProgram`, `buildScalarVJPProgram`, `buildScalarGradProgram` (from `[Numeric.Reverse.Node]`); `compileScalarGrad`, `compileScalarJVP`, `compileScalarVJP` (from traced `Numeric.Reverse.Expr`); and `compileIRProgram` (direct validated IR).
- Separate limits: `DerivBudget` separates primal graph construction (`derivMaxPrimalNodes`) from derivative expansion (`derivMaxDerivNodes`), plus `derivMaxTensorBytes`, `derivMaxTotalBytes`, and `derivMaxRank`. A failed build returns `Left IRError` with exact node/budget/shape diagnostics and produces no usable partial program.
- Serialization and interpretation: `dumpProgram :: DerivProgram -> Str` emits the deterministic `fasths-deriv-ir v1` text representation (also specified in `build/ir.txt`) ready for downstream static evaluation or compilation without an interpreter. `evalProgram`, `evalJVPProgram`, `evalVJPProgram`, and `evalGradProgram` bind new primal values and seeds directly without rebuilding or retracing, preserving all domain and finiteness checks (`IRDomainError`, `IRNonFiniteValue`, `IRSeedShapeMismatch`, `IRProgramKindMismatch`).
- Artifact lifetime: A `DerivProgram` is an immutable, region-allocated value containing no mutable state or closures; it may be dumped or interpreted arbitrarily many times across different inputs and seeds within the lifetime of the Region in which it was constructed. Outputs returned by the reference interpreter are fresh immutable tensors scoped to the Region active during evaluation.

### Verification commands and tolerances

~~~sh
# Automated regression suites (both -O0 and -O2, no --recursion-limit required)
FASTHS_DIR=. bin/fhs --allow-io --legacy-regions -O0 tests/ok/tensor_ad.hs -o build/tensor_ad_o0 && build/tensor_ad_o0
FASTHS_DIR=. bin/fhs --allow-io --legacy-regions -O2 tests/ok/tensor_ad.hs -o build/tensor_ad_o2 && build/tensor_ad_o2
FASTHS_DIR=. bin/fhs --allow-io --legacy-regions -O0 tests/ok/derivative_ir.hs -o build/derivative_ir_o0 && build/derivative_ir_o0
FASTHS_DIR=. bin/fhs --allow-io --legacy-regions -O2 tests/ok/derivative_ir.hs -o build/derivative_ir_o2 && build/derivative_ir_o2

# Runnable examples
FASTHS_DIR=. bin/fhs -O2 examples/numeric/TensorAD.hs -o build/tensor-ad && build/tensor-ad
FASTHS_DIR=. bin/fhs --legacy-regions -O2 examples/numeric/DerivativeIR.hs -o build/derivative-ir && build/derivative-ir
~~~

In [tests/ok/tensor_ad.hs](../tests/ok/tensor_ad.hs), seeded binary64 adjointness checks (`dot(Jv, w) = dot(v, J^T w)`) run across deterministic LCG seeds `101, 202, 303, 404` (plus `505, 606` for repeated-output/unused-input graphs and `777` for the `N = 8192` elementwise map) with combined absolute/relative tolerance `1.0e-11 * (1 + |lhs| + |rhs|)`. In [tests/ok/derivative_ir.hs](../tests/ok/derivative_ir.hs), scalar transcendental checks compare against `Numeric.AutoDiff` within `1.0e-10 * (1 + |a| + |b|)` and large-argument asymptotics within `1.0e-11` relative error.

## Performance

Compare [matrix kernels](../bench/numerics/README.md) on the same machine and thread count. Report packing and allocation boundaries. Separate scalar order, reassociated reductions and fused multiply-add. An exactly representable synthetic input can hide differences that appear with cancellation. See [solver and buffer examples](FLOW.md) for other workload shapes.
