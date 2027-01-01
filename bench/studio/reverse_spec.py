"""Deterministic binary64 specifications, exact oracles, and runner metadata
for the extended Studio reverse AD benchmark (Issue #34).

All input tensors are exact IEEE 754 binary64 dyadic fractions generated from
documented integer seeds using a 31-bit signed-safe LCG (or the historical
Rosenbrock residue formula), guaranteeing bit-identical inputs across FastHs,
C++ (CppAD), GHC (horde-ad), and Python (JAX CPU x64).
"""
from fractions import Fraction
import hashlib
import math
import struct

import numpy as np


# Documented deterministic seeds.
SEED_ROSENBROCK = "mod127-dyadic-64"
SEED_LEAST_SQUARES = 20260029
SEED_TENSOR_VP = 20260030
SEED_RUNNER_ORDER = 20260034

# Documented absolute and relative verification tolerances (binary64).
# Tight enough to reject float32 precision (~1e-7) while permitting backend
# reduction reassociation (~1e-13..1e-12) on sums up to 8192 terms.
TOLERANCES = {
    "rosenbrock_grad": {"rtol": 1.0e-12, "atol": 1.0e-12},
    "least_squares_grad": {"rtol": 1.0e-12, "atol": 1.0e-12},
    "tensor_jvp": {"rtol": 1.0e-12, "atol": 1.0e-12},
    "tensor_vjp": {"rtol": 1.0e-12, "atol": 1.0e-12},
    "adjoint_identity": {"rtol": 1.0e-12, "atol": 1.0e-12},
    "explicit_jacobian": {"rtol": 1.0e-12, "atol": 1.0e-12},
}

# Small rectangular shape used for full explicit Jacobian validation
# (m=3, k=4, p=2 -> 10 differentiated inputs, 6 outputs -> 6x10 Jacobian).
JACOBIAN_SHAPE = (3, 4, 2)
JACOBIAN_SIZE_KEY = "3x4x2"

# Full benchmark case matrix: (workload, size_key, eval_iters_per_round).
# Every workload specifies exact shapes, reduction order, outputs, and
# differentiated arguments in WORKLOAD_SPECS below.
FULL_CASES = [
    ("rosenbrock_grad", "256", 50),
    ("rosenbrock_grad", "2048", 15),
    ("rosenbrock_grad", "8192", 5),
    ("least_squares_grad", "32x24x16", 10),
    ("least_squares_grad", "64x32x16", 5),
    ("tensor_jvp", "16x12x8", 20),
    ("tensor_jvp", "32x24x16", 10),
    ("tensor_vjp", "16x12x8", 20),
    ("tensor_vjp", "32x24x16", 5),
]

# Fast smoke subset covering all four workloads (plus explicit Jacobian check).
SMOKE_CASES = [
    ("rosenbrock_grad", "256", 10),
    ("least_squares_grad", "32x24x16", 5),
    ("tensor_jvp", "16x12x8", 5),
    ("tensor_vjp", "16x12x8", 5),
]

WORKLOAD_SPECS = {
    "rosenbrock_grad": {
        "title": "Rosenbrock chain gradient",
        "origin": "Historical Studio reverse AD benchmark",
        "seed": SEED_ROSENBROCK,
        "formula": "f(x) = sum_{i=0}^{n-2} (100*(x[i+1] - x[i]^2)^2 + (1 - x[i])^2)",
        "inputs": {"x": "[n] (binary64, exact k/64)"},
        "differentiated_args": ["x"],
        "non_differentiated_args": [],
        "reduction_order": "Canonical left-to-right index order i=0..n-2; XLA/horde-ad array sum may reassociate.",
        "returned_outputs": "[value (scalar), grad_x ([n])]",
        "sizes": ["256", "2048", "8192"],
    },
    "least_squares_grad": {
        "title": "Rectangular least-squares loss with broadcast bias (#29)",
        "origin": "Issue #29",
        "seed": SEED_LEAST_SQUARES,
        "formula": "R = A @ W + broadcast(b, [m, p]) - Y; L(W, b; A, Y) = (1 / (2*m*p)) * sum_{i,j} R[i,j]^2",
        "inputs": {
            "A": "[m, k] (binary64, exact k/128)",
            "W": "[k, p] (binary64, exact k/128)",
            "b": "[p] (binary64, exact k/128, broadcast along axis 0 to [m, p])",
            "Y": "[m, p] (binary64, exact k/128)",
        },
        "differentiated_args": ["W", "b"],
        "non_differentiated_args": ["A", "Y"],
        "reduction_order": "Matmul inner index t=0..k-1; squared-residual sum row-major i=0..m-1, j=0..p-1; bias gradient sum over i=0..m-1.",
        "returned_outputs": "[loss (scalar), grad_W ([k, p] row-major), grad_b ([p])]",
        "sizes": ["32x24x16", "64x32x16"],
    },
    "tensor_jvp": {
        "title": "Tensor-valued JVP of tanh(X @ W + b) (#30)",
        "origin": "Issue #30",
        "seed": SEED_TENSOR_VP,
        "formula": "F(W, b; X) = tanh(X @ W + broadcast(b, [m, p])); dZ = J_{W,b} F(W, b; X) . (dW, db)",
        "inputs": {
            "X": "[m, k] (binary64, exact k/256)",
            "W": "[k, p] (binary64, exact k/256)",
            "b": "[p] (binary64, exact k/256, broadcast along axis 0)",
            "dW": "[k, p] (binary64, exact k/256)",
            "db": "[p] (binary64, exact k/256)",
        },
        "differentiated_args": ["W", "b"],
        "non_differentiated_args": ["X"],
        "reduction_order": "Matmul inner index t=0..k-1; elementwise tanh.",
        "returned_outputs": "[Z ([m, p] row-major), dZ ([m, p] row-major)]",
        "sizes": ["16x12x8", "32x24x16"],
    },
    "tensor_vjp": {
        "title": "Tensor-valued VJP of tanh(X @ W + b) (#30)",
        "origin": "Issue #30",
        "seed": SEED_TENSOR_VP,
        "formula": "F(W, b; X) = tanh(X @ W + broadcast(b, [m, p])); (bar_W, bar_b) = (J_{W,b} F)^T . cotZ",
        "inputs": {
            "X": "[m, k] (binary64, exact k/256)",
            "W": "[k, p] (binary64, exact k/256)",
            "b": "[p] (binary64, exact k/256, broadcast along axis 0)",
            "cotZ": "[m, p] (binary64, exact k/256)",
        },
        "differentiated_args": ["W", "b"],
        "non_differentiated_args": ["X"],
        "reduction_order": "Matmul inner index t=0..k-1; pullback sums over i=0..m-1.",
        "returned_outputs": "[Z ([m, p] row-major), bar_W ([k, p] row-major), bar_b ([p])]",
        "sizes": ["16x12x8", "32x24x16"],
    },
}

# Runner registry with honest mechanism & workload support metadata.
# Any workload marked "unsupported" or "fallback" is excluded from matched
# headline speedup claims.
RUNNERS = {
    "FastHs": {
        "family": "FastHs",
        "language": "FastHs",
        "library": "Numeric.Reverse + Numeric.AutoDiff",
        "mechanism": "explicit_scalar_tape_and_dual",
        "mechanism_summary": "Explicit packed scalar tape (Numeric.Reverse.compile) for scalar gradients; tape-free scalar Dual sweep (Numeric.AutoDiff) for JVP; scalar inner-product pullback fallback for VJP.",
        "thread_budget": 1,
        "workloads": {
            "rosenbrock_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "explicit_scalar_tape",
                "note": "Packed Basic arithmetic tape via Numeric.Reverse.compile.",
            },
            "least_squares_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "explicit_scalar_tape",
                "note": "Scalar-tape lowering of matmul + broadcast bias + squared sum via Numeric.Reverse.compile (no tensor-primitive reverse AD in revision 1f806c7).",
            },
            "tensor_jvp": {
                "status": "supported",
                "matched": True,
                "paradigm": "scalar_dual_forward",
                "note": "Tape-free forward-mode Dual sweep (Numeric.AutoDiff.Dual) over Data.Tensor; trace_compile_ns is 0.",
            },
            "tensor_vjp": {
                "status": "fallback",
                "matched": False,
                "paradigm": "scalar_inner_product_pullback_fallback",
                "note": "Fallback: Numeric.Reverse only supports scalar-output tapes, so VJP is emulated via grad of <cotZ, tanh(X@W+b)> on general Tape with cotZ as extra tape inputs (which also yields primal Z as d/dcotZ). Excluded from matched speedup claims.",
            },
        },
    },
    "FastHs/Expr": {
        "family": "FastHs",
        "language": "FastHs",
        "library": "Numeric.Reverse.compileFunction + Data.Tensor",
        "mechanism": "traced_scalar_tape",
        "mechanism_summary": "Symbolic Expr tracing with hash-consing into packed scalar tape via Numeric.Reverse.compileFunction.",
        "thread_budget": 1,
        "workloads": {
            "rosenbrock_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_scalar_tape",
                "note": "Traced Expr expression compiled to Basic packed tape via compileFunction.",
            },
            "least_squares_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_scalar_tape",
                "note": "Traced Data.Tensor Expr (matmul + zipWithBroadcast + reduce) compiled via compileFunction.",
            },
            "tensor_jvp": {
                "status": "unsupported",
                "matched": False,
                "paradigm": "unsupported",
                "note": "Unsupported: Numeric.Reverse.compileFunction builds reverse-mode scalar-output tapes only, not forward-mode tensor JVP.",
            },
            "tensor_vjp": {
                "status": "unsupported",
                "matched": False,
                "paradigm": "unsupported",
                "note": "Unsupported: Numeric.Reverse.compileFunction is restricted to scalar-output reverse tapes; see FastHs fallback lane.",
            },
        },
    },
    "CppAD/Clang": {
        "family": "CppAD",
        "language": "C++17 (Clang)",
        "library": "CppAD 2024.00.00.4",
        "mechanism": "traced_optimized_scalar_tape",
        "mechanism_summary": "Operator-overloading traced scalar tape (CppAD::AD<double>) with dynamic non-differentiated parameters and ADFun::optimize().",
        "thread_budget": 1,
        "workloads": {
            "rosenbrock_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Traced scalar tape optimized with ADFun::optimize(); Forward(0) + Reverse(1).",
            },
            "least_squares_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Scalar tape with (W,b) independent and (A,Y) as dynamic parameters; ADFun::optimize().",
            },
            "tensor_jvp": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Multi-output ADFun (m*p outputs) with Forward(0) + Forward(1) tangent sweep.",
            },
            "tensor_vjp": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Multi-output ADFun (m*p outputs) with Forward(0) + Reverse(1, cotZ) cotangent sweep.",
            },
        },
    },
    "CppAD/GCC": {
        "family": "CppAD",
        "language": "C++17 (GCC)",
        "library": "CppAD 2024.00.00.4",
        "mechanism": "traced_optimized_scalar_tape",
        "mechanism_summary": "Operator-overloading traced scalar tape (CppAD::AD<double>) with dynamic non-differentiated parameters and ADFun::optimize().",
        "thread_budget": 1,
        "workloads": {
            "rosenbrock_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Traced scalar tape optimized with ADFun::optimize(); Forward(0) + Reverse(1).",
            },
            "least_squares_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Scalar tape with (W,b) independent and (A,Y) as dynamic parameters; ADFun::optimize().",
            },
            "tensor_jvp": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Multi-output ADFun (m*p outputs) with Forward(0) + Forward(1) tangent sweep.",
            },
            "tensor_vjp": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_optimized_scalar_tape",
                "note": "Multi-output ADFun (m*p outputs) with Forward(0) + Reverse(1, cotZ) cotangent sweep.",
            },
        },
    },
    "HordeAd/GHC": {
        "family": "HordeAd",
        "language": "Haskell (GHC 9.12.4)",
        "library": "horde-ad 0.3.0.0 + ox-arrays",
        "mechanism": "compiled_symbolic_ast_artifact",
        "mechanism_summary": "AOT GHC-compiled binary building simplified symbolic tensor AST artifacts (AstArtifactRev / AstArtifactFwd) evaluated over unboxed ox-arrays.",
        "thread_budget": 1,
        "workloads": {
            "rosenbrock_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "compiled_symbolic_ast_artifact",
                "note": "Vectorized slice-based Rosenbrock compiled to simplified AstArtifactRev; evaluated with revInterpretArtifact.",
            },
            "least_squares_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "compiled_symbolic_ast_artifact",
                "note": "Native tensor rmatmul2 + rreplicate broadcast bias + rsum0 compiled to simplified AstArtifactRev.",
            },
            "tensor_jvp": {
                "status": "supported",
                "matched": True,
                "paradigm": "compiled_symbolic_ast_artifact",
                "note": "Native tensor AstArtifactFwd via fwdArtifactAdapt + simplifyArtifactFwd + fwdInterpretArtifact.",
            },
            "tensor_vjp": {
                "status": "supported",
                "matched": True,
                "paradigm": "compiled_symbolic_ast_artifact",
                "note": "Native tensor AstArtifactRev via revArtifactAdaptDt + simplifyArtifactRev + revInterpretArtifactDt.",
            },
        },
    },
    "JAX/CPU": {
        "family": "JAX",
        "language": "Python 3.12",
        "library": "jax 0.8.3 + jaxlib 0.8.3 (x64, CPU)",
        "mechanism": "traced_xla_generated_kernel",
        "mechanism_summary": "Python tracing to jaxpr/StableHLO lowered and JIT-compiled by XLA into native CPU kernels with 64-bit mode enabled and single-thread Eigen/BLAS.",
        "thread_budget": 1,
        "workloads": {
            "rosenbrock_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_xla_generated_kernel",
                "note": "jax.jit(jax.value_and_grad(...)).lower(...).compile() on float64 CPU array.",
            },
            "least_squares_grad": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_xla_generated_kernel",
                "note": "jax.jit(jax.value_and_grad(..., argnums=(0,1))).lower(...).compile() using XLA matmul + broadcast.",
            },
            "tensor_jvp": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_xla_generated_kernel",
                "note": "jax.jit(lambda W, b, dW, db, X: jax.jvp(...)).lower(...).compile() on float64 CPU.",
            },
            "tensor_vjp": {
                "status": "supported",
                "matched": True,
                "paradigm": "traced_xla_generated_kernel",
                "note": "jax.jit(lambda W, b, cotZ, X: ... jax.vjp(...)).lower(...).compile() on float64 CPU.",
            },
        },
    },
}

# Backend-specific allocation metric schemas (kept strictly separate from RSS).
BACKEND_METRIC_SCHEMAS = {
    "FastHs": {
        "sampling_method": "System.Region.remainingRegionBytes (allocation-free region watermark delta inside withRegion)",
        "units": {"region_setup_bytes": "bytes", "region_eval_bytes": "bytes", "tape_nodes": "nodes"},
    },
    "FastHs/Expr": {
        "sampling_method": "System.Region.remainingRegionBytes (allocation-free region watermark delta inside withRegion)",
        "units": {"region_setup_bytes": "bytes", "region_eval_bytes": "bytes", "tape_nodes": "nodes"},
    },
    "CppAD/Clang": {
        "sampling_method": "CppAD::ADFun::Memory()/size_op()/size_var() + glibc mallinfo2().uordblks",
        "units": {"cppad_tape_bytes": "bytes", "cppad_size_op": "ops", "cppad_size_var": "vars", "glibc_heap_bytes": "bytes"},
    },
    "CppAD/GCC": {
        "sampling_method": "CppAD::ADFun::Memory()/size_op()/size_var() + glibc mallinfo2().uordblks",
        "units": {"cppad_tape_bytes": "bytes", "cppad_size_op": "ops", "cppad_size_var": "vars", "glibc_heap_bytes": "bytes"},
    },
    "HordeAd/GHC": {
        "sampling_method": "GHC.Stats.getRTSStats (+RTS -T) cumulative allocation, max_live_bytes, max_mem_in_use_bytes, gcs",
        "units": {"ghc_allocated_bytes": "bytes", "ghc_max_live_bytes": "bytes", "ghc_max_mem_in_use_bytes": "bytes", "ghc_gcs": "count"},
    },
    "JAX/CPU": {
        "sampling_method": "Compiled.memory_analysis() (XLA static buffer analysis) + Python tracemalloc.get_traced_memory() peak",
        "units": {"xla_temp_bytes": "bytes", "xla_argument_bytes": "bytes", "xla_output_bytes": "bytes", "xla_generated_code_bytes": "bytes", "python_tracemalloc_peak_bytes": "bytes"},
    },
}


def parse_shape(size_key):
    """Parse a size key like '256' or '32x24x16' into a tuple of ints."""
    parts = [int(p) for p in str(size_key).split("x")]
    if not parts or any(p <= 0 for p in parts):
        raise ValueError(f"invalid size key: {size_key!r}")
    return tuple(parts)


def lcg_ints(seed, count):
    """Portable 31-bit LCG integer stream in [-128, 127].

    Uses state_{t+1} = (1103515245 * state_t + 12345) & 0x7fffffff.
    Max intermediate product is 1103515245 * 2147483647 < 2^62, so it never
    overflows signed 64-bit integers in FastHs, GHC, C++, or Python.
    """
    state = seed & 0x7FFFFFFF
    out = []
    for _ in range(count):
        state = (1103515245 * state + 12345) & 0x7FFFFFFF
        out.append(((state >> 16) & 255) - 128)
    return out


def lcg_dyadic(seed, count, denom):
    """Exact IEEE 754 binary64 dyadic stream with power-of-two denominator."""
    if denom <= 0 or (denom & (denom - 1)) != 0:
        raise ValueError(f"denominator must be a power of 2, got {denom}")
    scale = float(denom)
    return np.array([v / scale for v in lcg_ints(seed, count)], dtype=np.float64)


def float64_sha256(*arrays):
    """Canonical SHA-256 over concatenated little-endian IEEE 754 float64 arrays."""
    h = hashlib.sha256()
    for arr in arrays:
        a = np.ascontiguousarray(arr, dtype="<f8")
        h.update(a.tobytes())
    return h.hexdigest()


def rosenbrock_inputs(n):
    i = np.arange(n, dtype=np.int64)
    x = ((17 * i) % 127 - 63).astype(np.float64) / 64.0
    return {"x": x}


def least_squares_inputs(m, k, p):
    total = m * k + k * p + p + m * p
    raw = lcg_dyadic(SEED_LEAST_SQUARES, total, 128)
    o0 = 0
    o1 = o0 + m * k
    o2 = o1 + k * p
    o3 = o2 + p
    return {
        "A": raw[o0:o1].reshape(m, k),
        "W": raw[o1:o2].reshape(k, p),
        "b": raw[o2:o3].reshape(p),
        "Y": raw[o3:total].reshape(m, p),
    }


def tensor_vp_inputs(m, k, p):
    total = m * k + k * p + p + k * p + p + m * p
    raw = lcg_dyadic(SEED_TENSOR_VP, total, 256)
    o0 = 0
    o1 = o0 + m * k
    o2 = o1 + k * p
    o3 = o2 + p
    o4 = o3 + k * p
    o5 = o4 + p
    return {
        "X": raw[o0:o1].reshape(m, k),
        "W": raw[o1:o2].reshape(k, p),
        "b": raw[o2:o3].reshape(p),
        "dW": raw[o3:o4].reshape(k, p),
        "db": raw[o4:o5].reshape(p),
        "cotZ": raw[o5:total].reshape(m, p),
    }


def input_digest(workload, size_key):
    dims = parse_shape(size_key)
    if workload == "rosenbrock_grad":
        (n,) = dims
        d = rosenbrock_inputs(n)
        return float64_sha256(d["x"])
    if workload == "least_squares_grad":
        m, k, p = dims
        d = least_squares_inputs(m, k, p)
        return float64_sha256(d["A"], d["W"], d["b"], d["Y"])
    if workload == "tensor_jvp":
        m, k, p = dims
        d = tensor_vp_inputs(m, k, p)
        return float64_sha256(d["X"], d["W"], d["b"], d["dW"], d["db"])
    if workload == "tensor_vjp":
        m, k, p = dims
        d = tensor_vp_inputs(m, k, p)
        return float64_sha256(d["X"], d["W"], d["b"], d["cotZ"])
    raise ValueError(f"unknown workload: {workload}")


def output_count(workload, size_key):
    dims = parse_shape(size_key)
    if workload == "rosenbrock_grad":
        (n,) = dims
        return 1 + n
    if workload == "least_squares_grad":
        m, k, p = dims
        return 1 + k * p + p
    if workload == "tensor_jvp":
        m, k, p = dims
        return 2 * m * p
    if workload == "tensor_vjp":
        m, k, p = dims
        return m * p + k * p + p
    raise ValueError(f"unknown workload: {workload}")


def oracle_rosenbrock_grad(n):
    """Exact rational analytic reference (converted to binary64) for Rosenbrock."""
    xs = [Fraction((17 * i) % 127 - 63, 64) for i in range(n)]
    val = Fraction(0)
    grad = [Fraction(0) for _ in range(n)]
    for i in range(n - 1):
        a = xs[i + 1] - xs[i] * xs[i]
        b = 1 - xs[i]
        val += 100 * a * a + b * b
        grad[i] += -400 * xs[i] * a - 2 * b
        grad[i + 1] += 200 * a
    out = np.empty(1 + n, dtype=np.float64)
    out[0] = float(val)
    for i, g in enumerate(grad):
        out[1 + i] = float(g)
    return out


def oracle_least_squares_grad(m, k, p):
    """Exact rational analytic reference for rectangular least-squares with broadcast bias."""
    ints = lcg_ints(SEED_LEAST_SQUARES, m * k + k * p + p + m * p)
    o1 = m * k
    o2 = o1 + k * p
    o3 = o2 + p
    A = [[Fraction(ints[i * k + t], 128) for t in range(k)] for i in range(m)]
    W = [[Fraction(ints[o1 + t * p + j], 128) for j in range(p)] for t in range(k)]
    b = [Fraction(ints[o2 + j], 128) for j in range(p)]
    Y = [[Fraction(ints[o3 + i * p + j], 128) for j in range(p)] for i in range(m)]

    # Residual R[i][j] = sum_t A[i][t]*W[t][j] + b[j] - Y[i][j]
    R = [[Fraction(0) for _ in range(p)] for _ in range(m)]
    sq_sum = Fraction(0)
    for i in range(m):
        Ai = A[i]
        Ri = R[i]
        Yi = Y[i]
        for j in range(p):
            acc = b[j] - Yi[j]
            for t in range(k):
                acc += Ai[t] * W[t][j]
            Ri[j] = acc
            sq_sum += acc * acc

    inv_mp = Fraction(1, m * p)
    loss = sq_sum * Fraction(1, 2 * m * p)

    grad_W = []
    for t in range(k):
        for j in range(p):
            s = Fraction(0)
            for i in range(m):
                s += A[i][t] * R[i][j]
            grad_W.append(float(s * inv_mp))

    grad_b = []
    for j in range(p):
        s = Fraction(0)
        for i in range(m):
            s += R[i][j]
        grad_b.append(float(s * inv_mp))

    return np.array([float(loss), *grad_W, *grad_b], dtype=np.float64)


def oracle_tensor_jvp(m, k, p, basis_idx=None):
    """Analytic binary64 reference for JVP of Z = tanh(X @ W + b)."""
    d = tensor_vp_inputs(m, k, p)
    X, W, b = d["X"], d["W"], d["b"]
    if basis_idx is None:
        dW, db = d["dW"], d["db"]
    else:
        n_w = k * p
        n_in = n_w + p
        if not (0 <= basis_idx < n_in):
            raise ValueError(f"basis_idx out of range: {basis_idx}")
        dW = np.zeros((k, p), dtype=np.float64)
        db = np.zeros((p,), dtype=np.float64)
        if basis_idx < n_w:
            dW.ravel()[basis_idx] = 1.0
        else:
            db[basis_idx - n_w] = 1.0
    U = X @ W + b[None, :]
    Z = np.tanh(U)
    dU = X @ dW + db[None, :]
    sech2 = 1.0 - Z * Z
    dZ = sech2 * dU
    return np.concatenate([Z.ravel(), dZ.ravel()])


def oracle_tensor_vjp(m, k, p, basis_idx=None):
    """Analytic binary64 reference for VJP of Z = tanh(X @ W + b)."""
    d = tensor_vp_inputs(m, k, p)
    X, W, b = d["X"], d["W"], d["b"]
    if basis_idx is None:
        cotZ = d["cotZ"]
    else:
        n_out = m * p
        if not (0 <= basis_idx < n_out):
            raise ValueError(f"basis_idx out of range: {basis_idx}")
        cotZ = np.zeros((m, p), dtype=np.float64)
        cotZ.ravel()[basis_idx] = 1.0
    U = X @ W + b[None, :]
    Z = np.tanh(U)
    bar_U = cotZ * (1.0 - Z * Z)
    bar_W = X.T @ bar_U
    bar_b = np.sum(bar_U, axis=0)
    return np.concatenate([Z.ravel(), bar_W.ravel(), bar_b.ravel()])


def oracle_explicit_jacobian(m, k, p):
    """Analytic explicit Jacobian J of shape [m*p, k*p + p] for F(W, b; X) = tanh(X @ W + b)."""
    d = tensor_vp_inputs(m, k, p)
    X, W, b = d["X"], d["W"], d["b"]
    U = X @ W + b[None, :]
    Z = np.tanh(U)
    sech2 = 1.0 - Z * Z
    n_out = m * p
    n_w = k * p
    n_in = n_w + p
    J = np.zeros((n_out, n_in), dtype=np.float64)
    for i in range(m):
        for j in range(p):
            row = i * p + j
            s = sech2[i, j]
            for t in range(k):
                J[row, t * p + j] = s * X[i, t]
            J[row, n_w + j] = s
    return J


def reference(workload, size_key, basis_idx=None):
    dims = parse_shape(size_key)
    if workload == "rosenbrock_grad":
        (n,) = dims
        return oracle_rosenbrock_grad(n)
    if workload == "least_squares_grad":
        m, k, p = dims
        return oracle_least_squares_grad(m, k, p)
    if workload == "tensor_jvp":
        m, k, p = dims
        return oracle_tensor_jvp(m, k, p, basis_idx=basis_idx)
    if workload == "tensor_vjp":
        m, k, p = dims
        return oracle_tensor_vjp(m, k, p, basis_idx=basis_idx)
    raise ValueError(f"unknown workload: {workload}")


def verify_outputs(workload, values, want):
    """Reject non-finite values, wrong arity, or tolerance violations.

    Returns dict with max_abs_err and max_rel_err.
    """
    arr = np.asarray(values, dtype=np.float64)
    ref = np.asarray(want, dtype=np.float64)
    if arr.shape != ref.shape:
        raise ValueError(f"{workload}: output length mismatch: got {arr.shape}, want {ref.shape}")
    if not np.all(np.isfinite(arr)):
        bad = int(np.count_nonzero(~np.isfinite(arr)))
        raise ValueError(f"{workload}: rejected {bad} non-finite output(s)")
    if not np.all(np.isfinite(ref)):
        raise ValueError(f"{workload}: non-finite reference output")
    tol = TOLERANCES[workload]
    diff = np.abs(arr - ref)
    limit = tol["atol"] + tol["rtol"] * np.abs(ref)
    if np.any(diff > limit):
        idx = int(np.argmax(diff - limit))
        raise ValueError(
            f"{workload}: tolerance violation at index {idx}: "
            f"got={arr[idx]!r}, want={ref[idx]!r}, abs_err={diff[idx]:.3e}, limit={limit[idx]:.3e}"
        )
    max_abs = float(np.max(diff)) if diff.size else 0.0
    denom = np.maximum(np.abs(ref), 1.0e-300)
    max_rel = float(np.max(diff / denom)) if diff.size else 0.0
    return {"max_abs_err": max_abs, "max_rel_err": max_rel}


def check_adjoint_identity(m, k, p, jvp_outputs, vjp_outputs):
    """Validate <cotZ, JVP(dW, db)> == <bar_W, dW> + <bar_b, db>."""
    d = tensor_vp_inputs(m, k, p)
    n_out = m * p
    n_w = k * p
    jvp_arr = np.asarray(jvp_outputs, dtype=np.float64)
    vjp_arr = np.asarray(vjp_outputs, dtype=np.float64)
    if not (np.all(np.isfinite(jvp_arr)) and np.all(np.isfinite(vjp_arr))):
        raise ValueError("adjoint identity: non-finite JVP or VJP output")
    if len(jvp_arr) != 2 * n_out or len(vjp_arr) != n_out + n_w + p:
        raise ValueError("adjoint identity: unexpected output arity")

    dZ = jvp_arr[n_out:2 * n_out]
    bar_W = vjp_arr[n_out:n_out + n_w]
    bar_b = vjp_arr[n_out + n_w:n_out + n_w + p]

    lhs = float(np.dot(d["cotZ"].ravel(), dZ))
    rhs = float(np.dot(bar_W, d["dW"].ravel()) + np.dot(bar_b, d["db"].ravel()))
    if not (math.isfinite(lhs) and math.isfinite(rhs)):
        raise ValueError("adjoint identity: non-finite inner product")
    err = abs(lhs - rhs)
    scale = max(abs(lhs), abs(rhs), 1.0e-300)
    tol = TOLERANCES["adjoint_identity"]
    limit = tol["atol"] + tol["rtol"] * max(abs(lhs), abs(rhs))
    if err > limit:
        raise ValueError(
            f"adjoint identity failed: lhs={lhs:.17g}, rhs={rhs:.17g}, "
            f"abs_err={err:.3e}, limit={limit:.3e}"
        )
    return {"lhs": lhs, "rhs": rhs, "abs_err": err, "rel_err": err / scale}


def verify_jacobian_matrix(label, got_matrix, want_matrix):
    """Compare a runner-materialized small explicit Jacobian against analytic J."""
    got = np.asarray(got_matrix, dtype=np.float64)
    want = np.asarray(want_matrix, dtype=np.float64)
    if got.shape != want.shape:
        raise ValueError(f"{label}: Jacobian shape mismatch {got.shape} != {want.shape}")
    if not np.all(np.isfinite(got)):
        raise ValueError(f"{label}: non-finite entry in explicit Jacobian")
    tol = TOLERANCES["explicit_jacobian"]
    diff = np.abs(got - want)
    limit = tol["atol"] + tol["rtol"] * np.abs(want)
    if np.any(diff > limit):
        pos = np.unravel_index(int(np.argmax(diff - limit)), got.shape)
        raise ValueError(
            f"{label}: explicit Jacobian mismatch at {pos}: "
            f"got={got[pos]!r}, want={want[pos]!r}, abs_err={diff[pos]:.3e}"
        )
    max_abs = float(np.max(diff))
    max_rel = float(np.max(diff / np.maximum(np.abs(want), 1.0e-300)))
    return {"max_abs_err": max_abs, "max_rel_err": max_rel}


def encode_float64_hex_checksum(values):
    """Deterministic digest of binary64 output vector (for raw CSV/replay)."""
    arr = np.ascontiguousarray(values, dtype="<f8")
    return hashlib.sha256(arr.tobytes()).hexdigest()


def parse_double_line(text):
    """Parse a float64 printed by a runner and reject non-finite values."""
    val = float(text.strip())
    if not math.isfinite(val):
        raise ValueError(f"non-finite double in output: {text!r}")
    return val


def double_to_exact_hex(x):
    return struct.pack("<d", float(x)).hex()
