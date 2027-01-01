"""JAX CPU (64-bit) runner for the extended Studio reverse AD benchmark (#34).

Pins single-thread CPU execution (XLA + BLAS/OpenMP), enables binary64
(jax_enable_x64=True), separates cold setup, tracing/XLA compilation, first
execution, and warmed evaluations, synchronizes with block_until_ready before
stopping timers, consumes all results, and reports XLA/Python memory metrics
separately from process RSS.
"""
import os
import sys
import time
import tracemalloc
from pathlib import Path

# Enforce single-thread CPU and binary64 BEFORE importing jax/numpy.
os.environ.setdefault(
    "XLA_FLAGS",
    "--xla_cpu_multi_thread_eigen=false intra_op_parallelism_threads=1",
)
os.environ.setdefault("OMP_NUM_THREADS", "1")
os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
os.environ.setdefault("MKL_NUM_THREADS", "1")
os.environ.setdefault("NUMEXPR_NUM_THREADS", "1")
os.environ.setdefault("JAX_PLATFORMS", "cpu")
os.environ.setdefault("JAX_ENABLE_X64", "1")

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import numpy as np
import jax
import jax.numpy as jnp

jax.config.update("jax_enable_x64", True)

import reverse_spec as spec


def read_vm_hwm_kib():
    try:
        for line in Path("/proc/self/status").read_text().splitlines():
            if line.startswith("VmHWM:"):
                return int(line.split()[1])
    except OSError:
        pass
    return -1


def flatten_outputs(out):
    """Flatten JAX pytree outputs into a contiguous binary64 NumPy 1D vector."""
    leaves = jax.tree_util.tree_leaves(out)
    parts = [np.asarray(leaf, dtype=np.float64).ravel() for leaf in leaves]
    return np.concatenate(parts) if len(parts) > 1 else parts[0]


def consume_all(out):
    """Synchronize asynchronous JAX results and consume all elements into a scalar."""
    jax.block_until_ready(out)
    total = 0.0
    for leaf in jax.tree_util.tree_leaves(out):
        arr = np.asarray(leaf, dtype=np.float64)
        total += float(np.sum(arr))
    return total


def run_baseline():
    tracemalloc.start()
    probe = jax.block_until_ready(jnp.array([0.0], dtype=jnp.float64))
    assert probe.dtype == jnp.float64
    _, peak_py = tracemalloc.get_traced_memory()
    print("mode baseline")
    print(f"vm_hwm_kib {read_vm_hwm_kib()}")
    print(f"metric python_tracemalloc_peak_bytes {int(peak_py)}")
    print("END")


def build_workload(workload, size_key, basis_idx):
    dims = spec.parse_shape(size_key)
    if workload == "rosenbrock_grad":
        (n,) = dims
        d = spec.rosenbrock_inputs(n)
        args = (jax.device_put(d["x"]),)

        def fn(x):
            a = x[1:] - x[:-1] * x[:-1]
            b = 1.0 - x[:-1]
            return jnp.sum(100.0 * a * a + b * b)

        ad_fn = jax.jit(jax.value_and_grad(fn))
        return args, ad_fn

    if workload == "least_squares_grad":
        m, k, p = dims
        d = spec.least_squares_inputs(m, k, p)
        args = (
            jax.device_put(d["W"]),
            jax.device_put(d["b"]),
            jax.device_put(d["A"]),
            jax.device_put(d["Y"]),
        )
        inv_2mp = 1.0 / (2.0 * m * p)

        def ls_loss(W, b, A, Y):
            R = jnp.matmul(A, W) + b - Y
            return inv_2mp * jnp.sum(R * R)

        ad_fn = jax.jit(jax.value_and_grad(ls_loss, argnums=(0, 1)))
        return args, ad_fn

    if workload == "tensor_jvp":
        m, k, p = dims
        d = spec.tensor_vp_inputs(m, k, p)
        if basis_idx >= 0:
            n_w = k * p
            dW = np.zeros((k, p), dtype=np.float64)
            db = np.zeros((p,), dtype=np.float64)
            if basis_idx < n_w:
                dW.ravel()[basis_idx] = 1.0
            else:
                db[basis_idx - n_w] = 1.0
        else:
            dW, db = d["dW"], d["db"]
        args = (
            jax.device_put(d["W"]),
            jax.device_put(d["b"]),
            jax.device_put(dW),
            jax.device_put(db),
            jax.device_put(d["X"]),
        )

        def run_jvp(W, b, dW_arg, db_arg, X):
            return jax.jvp(
                lambda w, bv: jnp.tanh(jnp.matmul(X, w) + bv),
                (W, b),
                (dW_arg, db_arg),
            )

        ad_fn = jax.jit(run_jvp)
        return args, ad_fn

    if workload == "tensor_vjp":
        m, k, p = dims
        d = spec.tensor_vp_inputs(m, k, p)
        if basis_idx >= 0:
            cotZ = np.zeros((m, p), dtype=np.float64)
            cotZ.ravel()[basis_idx] = 1.0
        else:
            cotZ = d["cotZ"]
        args = (
            jax.device_put(d["W"]),
            jax.device_put(d["b"]),
            jax.device_put(cotZ),
            jax.device_put(d["X"]),
        )

        def run_vjp(W, b, cotZ_arg, X):
            Z, vjp_fn = jax.vjp(lambda w, bv: jnp.tanh(jnp.matmul(X, w) + bv), W, b)
            gW, gb = vjp_fn(cotZ_arg)
            return Z, gW, gb

        ad_fn = jax.jit(run_vjp)
        return args, ad_fn

    raise ValueError(f"unsupported workload: {workload}")


def run_ad(workload, size_key, variant, warmup, iters, basis_idx):
    if variant != "jit":
        raise ValueError(f"unsupported JAX variant: {variant}")
    if jax.devices()[0].platform != "cpu":
        raise RuntimeError(f"expected CPU backend, got {jax.devices()}")
    tracemalloc.start()

    # Stage 1: Cold setup (input materialization + device placement in float64).
    t0 = time.perf_counter_ns()
    args, ad_fn = build_workload(workload, size_key, basis_idx)
    jax.block_until_ready(args)
    for a in args:
        if a.dtype != jnp.float64:
            raise RuntimeError(f"expected float64 input, got {a.dtype}")
    t1 = time.perf_counter_ns()
    cold_setup_ns = t1 - t0

    # Stage 2: Tracing + StableHLO lowering + XLA CPU compilation.
    t2 = time.perf_counter_ns()
    compiled = ad_fn.lower(*args).compile()
    t3 = time.perf_counter_ns()
    trace_compile_ns = t3 - t2

    # Stage 3: First execution (synchronizing + consuming all outputs).
    t4 = time.perf_counter_ns()
    first_out = compiled(*args)
    first_sink = consume_all(first_out)
    t5 = time.perf_counter_ns()
    first_exec_ns = max(1, t5 - t4)

    # Unmeasured warm-up evaluations.
    for _ in range(warmup):
        w_out = compiled(*args)
        jax.block_until_ready(w_out)

    # Stage 4: Warmed evaluations (synchronizing every iteration + consuming final result).
    t6 = time.perf_counter_ns()
    last_out = None
    for _ in range(iters):
        last_out = compiled(*args)
        jax.block_until_ready(last_out)
    sink = consume_all(last_out)
    t7 = time.perf_counter_ns()
    warmed_total_ns = max(1, t7 - t6)

    # Outside timed regions: collect outputs and backend memory metrics.
    flat = flatten_outputs(last_out)
    mem = compiled.memory_analysis()
    _, peak_py = tracemalloc.get_traced_memory()
    vm_hwm = read_vm_hwm_kib()

    print(f"cold_setup_ns {cold_setup_ns}")
    print(f"trace_compile_ns {trace_compile_ns}")
    print(f"first_exec_ns {first_exec_ns}")
    print(f"warmed_total_ns {warmed_total_ns}")
    print(f"warmup {warmup}")
    print(f"iters {iters}")
    print(f"sink {sink + 0.0 * first_sink:.17g}")
    print(f"vm_hwm_kib {vm_hwm}")
    print(f"metric xla_temp_bytes {int(getattr(mem, 'temp_size_in_bytes', 0))}")
    print(f"metric xla_argument_bytes {int(getattr(mem, 'argument_size_in_bytes', 0))}")
    print(f"metric xla_output_bytes {int(getattr(mem, 'output_size_in_bytes', 0))}")
    print(f"metric xla_generated_code_bytes {int(getattr(mem, 'generated_code_size_in_bytes', 0))}")
    print(f"metric python_tracemalloc_peak_bytes {int(peak_py)}")
    print(f"OUTPUTS {len(flat)}")
    sys.stdout.write("\n".join(f"{float(v):.17g}" for v in flat) + "\n")


def main():
    args = sys.argv[1:]
    if not args:
        sys.stderr.write("usage: reverse_jax.py --baseline | --ad <workload> <size> <variant> <warmup> <iters> <basis>\n")
        sys.exit(2)
    if args[0] == "--baseline":
        run_baseline()
        return
    if args[0] == "--ad" and len(args) == 7:
        _, workload, size_key, variant, warmup_s, iters_s, basis_s = args
        run_ad(workload, size_key, variant, int(warmup_s), int(iters_s), int(basis_s))
        return
    sys.stderr.write(f"invalid arguments: {args!r}\n")
    sys.exit(2)


if __name__ == "__main__":
    main()
