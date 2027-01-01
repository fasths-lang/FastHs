"""Extended Studio reverse AD benchmark (#34) and preserved legacy Rosenbrock sweep.

Compares correctness, setup cost, tracing/compilation cost, first execution,
warmed steady-state latency, isolated process peak RSS, and backend-specific
allocation metrics across FastHs, CppAD, GHC + horde-ad, and JAX CPU (64-bit).

Preserves the legacy Rosenbrock gradient/H*v API (`TOOLS`, `SIZES`, `analytic`,
`check`, `summarize`, `--legacy`) and the historical CppAD + ADOL-C archive
(`bench/studio/results/reverse.{csv,json}`).
"""
import argparse
import csv
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import random
import resource
from statistics import median
import subprocess
import sys
import tempfile
import threading
import time

import numpy as np

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import reverse_spec as spec

BIN = ROOT / "build/studio"

# Legacy constants preserved for backwards compatibility with test_runner.py,
# replay.py, windows.py, and the historical CppAD/ADOL-C archive.
TOOLS = {
    "FastHs": "reverse",
    "FastHs/Expr": "reverse",
    "CppAD/Clang": "clang++-cppad",
    "CppAD/GCC": "g++-cppad",
    "ADOL-C/Clang": "clang++-adolc",
    "ADOL-C/GCC": "g++-adolc",
}
SIZES = (256, 2048, 8192)

RAW_HEADER = [
    "round",
    "order_index",
    "workload",
    "size",
    "runner",
    "variant",
    "status",
    "matched",
    "input_sha256",
    "output_sha256",
    "output0",
    "output_sum",
    "max_abs_err",
    "max_rel_err",
    "cold_setup_ns",
    "trace_compile_ns",
    "first_exec_ns",
    "warmed_total_ns",
    "iters",
    "warmed_eval_ns",
    "warmup",
    "sink",
    "process_wall_ns",
    "peak_rss_kib",
    "vm_hwm_kib",
    "backend_metrics_json",
]

MEMORY_HEADER = [
    "sample",
    "kind",
    "workload",
    "size",
    "runner",
    "variant",
    "process_wall_ns",
    "peak_rss_kib",
    "vm_hwm_kib",
    "backend_metrics_json",
]

# Single-thread CPU/BLAS/XLA environment pinned uniformly for every runner.
PINNED_ENV_OVERRIDES = {
    "OMP_NUM_THREADS": "1",
    "OPENBLAS_NUM_THREADS": "1",
    "MKL_NUM_THREADS": "1",
    "NUMEXPR_NUM_THREADS": "1",
    "VECLIB_MAXIMUM_THREADS": "1",
    "BLIS_NUM_THREADS": "1",
    "JAX_PLATFORMS": "cpu",
    "JAX_ENABLE_X64": "1",
    "XLA_FLAGS": "--xla_cpu_multi_thread_eigen=false intra_op_parallelism_threads=1",
}


# ---------------------------------------------------------------------------
# Legacy Rosenbrock API (preserved for backwards compatibility)
# ---------------------------------------------------------------------------

def analytic(n, hv):
    i = np.arange(n)
    x, v = (17 * i % 127 - 63) / 64, (11 * i % 61 - 30) / 32
    a, b = x[:-1], x[1:]
    out = np.zeros(n)
    if hv == 0:
        out[:-1] += -400 * a * (b - a * a) + 2 * (a - 1)
        out[1:] += 200 * (b - a * a)
    else:
        out[:-1] += (1200 * a * a - 400 * b + 2) * v[:-1] - 400 * a * v[1:]
        out[1:] += 200 * v[1:] - 400 * a * v[:-1]
    return out


def check(text, want):
    fields = text.splitlines()
    n = len(want)
    if len(fields) != 2 * (1 + n):
        raise ValueError(("output arity", len(fields)))
    times = []
    for offset in (0, n + 1):
        elapsed = int(fields[offset])
        if elapsed <= 0:
            raise ValueError(("invalid timer", elapsed))
        times.append(elapsed)
        values = np.array(fields[offset + 1:offset + 1 + n], dtype=np.float64)
        np.testing.assert_allclose(values, want, rtol=1.0e-14, atol=1.0e-13)
    return times


def summarize(rows, rounds):
    cases = []
    for hv in (0, 1):
        for n in SIZES:
            times = {}
            for name in TOOLS:
                parts = sorted(row for row in rows if row[1:4] == [hv, n, name])
                if [row[0] for row in parts] != list(range(rounds)):
                    raise ValueError((name, n, hv, "missing or duplicate round"))
                times[name] = [row[5] for row in parts]
            med = {k: median(v) for k, v in times.items()}
            peer, label = min((v, k) for k, v in med.items() if not k.startswith("FastHs"))
            cases.append(dict(
                task="H*v" if hv else "gradient",
                size=n,
                fasths_ns=med["FastHs"],
                peer=label,
                peer_ns=peer,
                speedup=peer / med["FastHs"],
                median_ns=med,
                traced_speedup=peer / med["FastHs/Expr"],
                traced_wins=sum(a < b for a, b in zip(times["FastHs/Expr"], times[label])),
                wins=sum(a < b for a, b in zip(times["FastHs"], times[label])),
                mad_ns={k: median(abs(t - med[k]) for t in v) for k, v in times.items()},
            ))
    return cases


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def run_legacy_main(args):
    os.sched_setaffinity(0, {args.core})
    jobs = [(hv, n, label) for hv in (0, 1) for n in SIZES for label in TOOLS]
    rows = []
    rng = random.Random(90317)
    with tempfile.TemporaryDirectory() as work:
        for k in range(args.rounds):
            rng.shuffle(jobs)
            for hv, n, label in jobs:
                method = hv + (2 if label == "FastHs/Expr" else 0)
                run = subprocess.run(
                    [BIN / TOOLS[label]],
                    input=f"{n}\n{method}\n",
                    text=True,
                    capture_output=True,
                    check=True,
                    cwd=work,
                    timeout=45,
                )
                t = check(run.stdout, analytic(n, hv))
                rows.append([k, hv, n, label, *t])
    cases = summarize(rows, args.rounds)
    args.out.mkdir(parents=True, exist_ok=True)
    raw = args.out / "reverse.csv"
    with raw.open("w", newline="") as dst:
        writer = csv.writer(dst, lineterminator="\n")
        writer.writerow(["round", "hvp", "size", "name", "warm_ns", "ns"])
        writer.writerows(rows)
    src = [HERE / f for f in ("reverse.py", "Reverse.hs", "reverse.cpp", "ad.sha256", "build_reverse.sh")]
    src += [ROOT / "lib/Numeric/Reverse.hs", ROOT / "lib/Numeric/AutoDiff.hs"]
    binaries = [BIN / name for name in TOOLS.values()]
    data = dict(
        rounds=args.rounds,
        core=args.core,
        raw_sha256=sha(raw),
        sources={str(p.relative_to(ROOT)): sha(p) for p in src},
        binaries={str(p.relative_to(ROOT)): sha(p) for p in binaries},
        cases=cases,
    )
    (args.out / "reverse.json").write_text(json.dumps(data, indent=2) + "\n")
    for c in cases:
        print("{task:10} {size:8} {fasths_ns:8} {peer_ns:8} {speedup:.3f}x {peer}".format(**c))


# ---------------------------------------------------------------------------
# Extended Issue #34 Reverse AD Comparison Harness
# ---------------------------------------------------------------------------

def runner_command(runner):
    """Return (cmd_prefix, variant, binary_paths_to_hash) for a runner ID."""
    if runner == "FastHs":
        exe = BIN / "reverse"
        return [str(exe)], "explicit", [exe, ROOT / "bin/fhs"]
    if runner == "FastHs/Expr":
        exe = BIN / "reverse"
        return [str(exe)], "expr", [exe, ROOT / "bin/fhs"]
    if runner == "CppAD/Clang":
        exe = BIN / "clang++-cppad"
        return [str(exe)], "cppad", [exe]
    if runner == "CppAD/GCC":
        exe = BIN / "g++-cppad"
        return [str(exe)], "cppad", [exe]
    if runner == "HordeAd/GHC":
        exe = BIN / "horde-reverse"
        return [str(exe)], "ast", [exe]
    if runner == "JAX/CPU":
        py = BIN / "jax-venv/bin/python"
        site_pkgs = sorted((BIN / "jax-venv/lib").glob("python*/site-packages"))
        bin_files = []
        if site_pkgs:
            sp = site_pkgs[0]
            for rel in ("jax/__init__.py", "jaxlib/_jax.so", "jaxlib/cpu_feature_guard.so"):
                cand = sp / rel
                if cand.exists() and not cand.is_symlink():
                    bin_files.append(cand)
        return [str(py), str(HERE / "reverse_jax.py")], "jit", bin_files
    raise ValueError(f"unknown runner: {runner}")


def runner_available(runner):
    cmd, _, _ = runner_command(runner)
    p = Path(cmd[0])
    return p.exists() and os.access(p, os.X_OK)


def run_isolated(cmd, *, cwd, env, timeout=180, core=None):
    """Execute child in isolation and capture stdout, stderr, wall_ns, and peak RSS (KiB).

    Uses GNU `/usr/bin/time -f %M -o <file>` when available so the child's
    `wait4(2)` `ru_maxrss` is measured from a minimal (~1.1 MiB) C parent rather
    than inheriting the parent Python+NumPy RSS (~25 MiB) across fork(2).
    """
    def preexec():
        if core is not None and hasattr(os, "sched_setaffinity"):
            os.sched_setaffinity(0, {core})
        if hasattr(resource, "RLIMIT_STACK"):
            try:
                resource.setrlimit(
                    resource.RLIMIT_STACK,
                    (resource.RLIM_INFINITY, resource.RLIM_INFINITY),
                )
            except (ValueError, OSError):
                pass

    gnu_time = Path("/usr/bin/time")
    rss_file = None
    exec_cmd = list(cmd)
    if gnu_time.exists() and os.access(gnu_time, os.X_OK):
        fd, rss_path = tempfile.mkstemp(prefix="rss_", suffix=".txt", dir=cwd)
        os.close(fd)
        rss_file = Path(rss_path)
        exec_cmd = [str(gnu_time), "-f", "%M", "-o", str(rss_file)] + exec_cmd

    t0 = time.perf_counter_ns()
    proc = subprocess.Popen(
        exec_cmd,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        cwd=cwd,
        env=env,
        text=True,
        preexec_fn=preexec,
    )
    out_chunks = []
    err_chunks = []

    def drain(stream, bucket):
        try:
            bucket.append(stream.read())
        finally:
            stream.close()

    th_out = threading.Thread(target=drain, args=(proc.stdout, out_chunks), daemon=True)
    th_err = threading.Thread(target=drain, args=(proc.stderr, err_chunks), daemon=True)
    th_out.start()
    th_err.start()

    deadline = time.monotonic() + timeout
    while th_out.is_alive() or th_err.is_alive():
        rem = deadline - time.monotonic()
        if rem <= 0:
            proc.kill()
            th_out.join(timeout=2)
            th_err.join(timeout=2)
            os.wait4(proc.pid, 0)
            if rss_file is not None:
                rss_file.unlink(missing_ok=True)
            raise subprocess.TimeoutExpired(cmd, timeout)
        th_out.join(timeout=min(0.2, rem))
        if th_err.is_alive():
            th_err.join(timeout=min(0.2, max(0.01, deadline - time.monotonic())))

    _, status, ru = os.wait4(proc.pid, 0)
    t1 = time.perf_counter_ns()
    rc = os.waitstatus_to_exitcode(status)
    proc.returncode = rc
    stdout = "".join(out_chunks)
    stderr = "".join(err_chunks)

    rss_kib = None
    if rss_file is not None:
        try:
            txt = rss_file.read_text().strip()
            if txt:
                rss_kib = int(txt.splitlines()[-1].strip())
        except (OSError, ValueError):
            rss_kib = None
        finally:
            rss_file.unlink(missing_ok=True)

    if rc != 0:
        raise RuntimeError(
            f"command failed (exit={rc}): {cmd}\nstderr:\n{stderr}\nstdout_head:\n{stdout[:400]}"
        )
    if rss_kib is None or rss_kib <= 0:
        rss_kib = int(ru.ru_maxrss // 1024) if sys.platform == "darwin" else int(ru.ru_maxrss)
    return stdout, stderr, t1 - t0, rss_kib


def parse_baseline_output(text):
    vm_hwm = -1
    metrics = {}
    saw_mode = False
    saw_end = False
    for line in text.splitlines():
        parts = line.strip().split()
        if not parts:
            continue
        if parts == ["mode", "baseline"]:
            saw_mode = True
        elif parts == ["END"]:
            saw_end = True
        elif parts[0] == "vm_hwm_kib" and len(parts) == 2:
            vm_hwm = int(parts[1])
        elif parts[0] == "metric" and len(parts) == 3:
            metrics[parts[1]] = int(parts[2])
        else:
            raise ValueError(f"unexpected baseline line: {line!r}")
    if not (saw_mode and saw_end):
        raise ValueError("incomplete baseline output")
    return {"vm_hwm_kib": vm_hwm, "backend_metrics": metrics}


def parse_ad_output(text, expected_count):
    lines = text.splitlines()
    header = {}
    metrics = {}
    out_idx = None
    for idx, line in enumerate(lines):
        if line.startswith("OUTPUTS "):
            out_idx = idx
            break
        parts = line.strip().split()
        if not parts:
            continue
        if parts[0] == "metric" and len(parts) == 3:
            metrics[parts[1]] = int(parts[2])
        elif len(parts) == 2:
            header[parts[0]] = parts[1]
        else:
            raise ValueError(f"malformed header line: {line!r}")
    if out_idx is None:
        raise ValueError("missing OUTPUTS delimiter")
    count = int(lines[out_idx].split()[1])
    if count != expected_count:
        raise ValueError(f"output count mismatch: got {count}, want {expected_count}")
    val_lines = lines[out_idx + 1:]
    if len(val_lines) != count:
        raise ValueError(f"truncated outputs: got {len(val_lines)} lines, expected {count}")
    values = np.array([spec.parse_double_line(x) for x in val_lines], dtype=np.float64)

    required_ints = (
        "cold_setup_ns",
        "trace_compile_ns",
        "first_exec_ns",
        "warmed_total_ns",
        "warmup",
        "iters",
        "vm_hwm_kib",
    )
    parsed = {}
    for k in required_ints:
        if k not in header:
            raise ValueError(f"missing header field: {k}")
        parsed[k] = int(header[k])
    if "sink" not in header:
        raise ValueError("missing sink field")
    parsed["sink"] = spec.parse_double_line(header["sink"])
    if parsed["cold_setup_ns"] < 0 or parsed["trace_compile_ns"] < 0:
        raise ValueError(f"negative setup/compile timer: {parsed}")
    if parsed["first_exec_ns"] <= 0 or parsed["warmed_total_ns"] <= 0 or parsed["iters"] <= 0:
        raise ValueError(f"nonpositive execution timer or iters: {parsed}")
    parsed["warmed_eval_ns"] = parsed["warmed_total_ns"] / parsed["iters"]
    parsed["backend_metrics"] = metrics
    parsed["outputs"] = values
    return parsed


def median_mad(values):
    if not values:
        raise ValueError("empty sample series")
    med = float(median(values))
    mad = float(median(abs(v - med) for v in values))
    return {
        "median": med,
        "mad": mad,
        "min": float(min(values)),
        "max": float(max(values)),
        "n": len(values),
    }


def build_env():
    env = os.environ.copy()
    env.update(PINNED_ENV_OVERRIDES)
    return env


def invoke_runner_ad(runner, workload, size_key, warmup, iters, basis_idx, *, cwd, env, core, timeout=180):
    cmd, variant, _ = runner_command(runner)
    full_cmd = cmd + ["--ad", workload, size_key, variant, str(warmup), str(iters), str(basis_idx)]
    stdout, _, wall_ns, rss_kib = run_isolated(full_cmd, cwd=cwd, env=env, timeout=timeout, core=core)
    parsed = parse_ad_output(stdout, spec.output_count(workload, size_key))
    parsed["process_wall_ns"] = wall_ns
    parsed["peak_rss_kib"] = rss_kib
    parsed["variant"] = variant
    return parsed


def validate_vector_products(active_runners, vp_shapes, *, cwd, env, core):
    """Validate adjoint identity on all VP shapes and small explicit Jacobian (3x4x2)."""
    jm, jk, jp = spec.JACOBIAN_SHAPE
    j_size = spec.JACOBIAN_SIZE_KEY
    n_out = jm * jp
    n_in = jk * jp + jp
    want_J = spec.oracle_explicit_jacobian(jm, jk, jp)

    results = {
        "explicit_jacobian_shape": {"m": jm, "k": jk, "p": jp, "rows": n_out, "cols": n_in},
        "explicit_jacobian_oracle_sha256": spec.float64_sha256(want_J),
        "adjoint_identity": [],
        "explicit_jacobian": [],
    }

    for runner in active_runners:
        jvp_meta = spec.RUNNERS[runner]["workloads"]["tensor_jvp"]
        vjp_meta = spec.RUNNERS[runner]["workloads"]["tensor_vjp"]
        if jvp_meta["status"] == "unsupported" or vjp_meta["status"] == "unsupported":
            results["explicit_jacobian"].append({
                "runner": runner,
                "status": "unsupported",
                "reason": jvp_meta["note"] if jvp_meta["status"] == "unsupported" else vjp_meta["note"],
            })
            continue

        # 1. Adjoint identity across Jacobian shape + every benchmark VP shape.
        for sz in [j_size] + list(vp_shapes):
            m, k, p = spec.parse_shape(sz)
            jvp_res = invoke_runner_ad(runner, "tensor_jvp", sz, 0, 1, -1, cwd=cwd, env=env, core=core)
            vjp_res = invoke_runner_ad(runner, "tensor_vjp", sz, 0, 1, -1, cwd=cwd, env=env, core=core)
            spec.verify_outputs("tensor_jvp", jvp_res["outputs"], spec.reference("tensor_jvp", sz))
            spec.verify_outputs("tensor_vjp", vjp_res["outputs"], spec.reference("tensor_vjp", sz))
            adj = spec.check_adjoint_identity(m, k, p, jvp_res["outputs"], vjp_res["outputs"])
            results["adjoint_identity"].append({
                "runner": runner,
                "size": sz,
                "jvp_status": jvp_meta["status"],
                "vjp_status": vjp_meta["status"],
                **adj,
            })

        # 2. Small explicit Jacobian (6x10) built column-by-column via JVP and row-by-row via VJP.
        cols = []
        for q in range(n_in):
            r = invoke_runner_ad(runner, "tensor_jvp", j_size, 0, 1, q, cwd=cwd, env=env, core=core)
            spec.verify_outputs("tensor_jvp", r["outputs"], spec.reference("tensor_jvp", j_size, basis_idx=q))
            cols.append(r["outputs"][n_out:2 * n_out])
        J_jvp = np.column_stack(cols)

        rows = []
        for r_idx in range(n_out):
            r = invoke_runner_ad(runner, "tensor_vjp", j_size, 0, 1, r_idx, cwd=cwd, env=env, core=core)
            spec.verify_outputs("tensor_vjp", r["outputs"], spec.reference("tensor_vjp", j_size, basis_idx=r_idx))
            rows.append(r["outputs"][n_out:n_out + n_in])
        J_vjp = np.vstack(rows)

        err_jvp = spec.verify_jacobian_matrix(f"{runner}/JVP", J_jvp, want_J)
        err_vjp = spec.verify_jacobian_matrix(f"{runner}/VJP", J_vjp, want_J)
        err_cross = spec.verify_jacobian_matrix(f"{runner}/JVP-vs-VJP", J_jvp, J_vjp)
        results["explicit_jacobian"].append({
            "runner": runner,
            "status": "passed",
            "jvp_status": jvp_meta["status"],
            "vjp_status": vjp_meta["status"],
            "jvp_vs_analytic": err_jvp,
            "vjp_vs_analytic": err_vjp,
            "jvp_vs_vjp": err_cross,
            "J_jvp": [[float(x) for x in row] for row in J_jvp],
            "J_vjp": [[float(x) for x in row] for row in J_vjp],
        })

    return results


def summarize_ad(raw_rows, memory_rows, rounds, active_runners, cases, seed):
    """Reproducibly compute all summary statistics from raw CSV rows.

    Used by both the live benchmark runner and the independent replay checker.
    """
    if not isinstance(rounds, int) or rounds < 1:
        raise ValueError(f"invalid rounds: {rounds}")

    # Reconstruct exact expected job list and per-round order permutations.
    expected_jobs = []
    unsupported_and_fallback = []
    for workload, size_key, _ in cases:
        for runner in active_runners:
            wmeta = spec.RUNNERS[runner]["workloads"][workload]
            if wmeta["status"] == "unsupported":
                unsupported_and_fallback.append({
                    "workload": workload,
                    "size": size_key,
                    "runner": runner,
                    "status": "unsupported",
                    "matched": False,
                    "excluded_from_speedup": True,
                    "paradigm": wmeta["paradigm"],
                    "note": wmeta["note"],
                })
                continue
            expected_jobs.append((workload, size_key, runner))
            if not wmeta["matched"]:
                unsupported_and_fallback.append({
                    "workload": workload,
                    "size": size_key,
                    "runner": runner,
                    "status": wmeta["status"],
                    "matched": False,
                    "excluded_from_speedup": True,
                    "paradigm": wmeta["paradigm"],
                    "note": wmeta["note"],
                })

    expected_count = rounds * len(expected_jobs)
    if len(raw_rows) != expected_count:
        raise ValueError(f"raw row count mismatch: got {len(raw_rows)}, expected {expected_count}")

    # Verify exact seeded permutation order per round.
    rng = random.Random(seed)
    expected_orders = {}
    for r_idx in range(rounds):
        order = list(expected_jobs)
        rng.shuffle(order)
        expected_orders[r_idx] = {job: pos for pos, job in enumerate(order)}

    # Group and verify every single row.
    grouped = {}
    ref_cache = {}
    digest_cache = {}
    for row in raw_rows:
        r_idx = int(row["round"])
        order_idx = int(row["order_index"])
        workload = row["workload"]
        size_key = row["size"]
        runner = row["runner"]
        status = row["status"]
        matched = row["matched"] in (True, "True", "true", "1", 1)

        if r_idx < 0 or r_idx >= rounds:
            raise ValueError(f"round out of range: {r_idx}")
        job = (workload, size_key, runner)
        if job not in expected_orders[r_idx]:
            raise ValueError(f"unexpected job in raw data: {job}")
        if expected_orders[r_idx][job] != order_idx:
            raise ValueError(
                f"runner order mismatch for round {r_idx} {job}: "
                f"got {order_idx}, expected {expected_orders[r_idx][job]}"
            )

        wmeta = spec.RUNNERS[runner]["workloads"][workload]
        if status != wmeta["status"] or matched != wmeta["matched"]:
            raise ValueError(f"runner status/matched mismatch for {job}")

        if (workload, size_key) not in digest_cache:
            digest_cache[workload, size_key] = spec.input_digest(workload, size_key)
        if row["input_sha256"] != digest_cache[workload, size_key]:
            raise ValueError(f"stale input_sha256 for {job}")

        # Re-check recorded summary outputs and error bounds against independent oracle.
        if (workload, size_key) not in ref_cache:
            ref_cache[workload, size_key] = spec.reference(workload, size_key)
        ref = ref_cache[workload, size_key]
        out0 = spec.parse_double_line(str(row["output0"]))
        out_sum = spec.parse_double_line(str(row["output_sum"]))
        max_abs = spec.parse_double_line(str(row["max_abs_err"]))
        max_rel = spec.parse_double_line(str(row["max_rel_err"]))
        sink = spec.parse_double_line(str(row["sink"]))
        _ = sink
        tol = spec.TOLERANCES[workload]
        ref0 = float(ref[0])
        ref_sum = float(np.sum(ref))
        if abs(out0 - ref0) > tol["atol"] + tol["rtol"] * abs(ref0):
            raise ValueError(f"incorrect output0 for {job} round {r_idx}: {out0} vs {ref0}")
        # Sum of N outputs can accumulate up to N*atol + rtol*sum(|ref|).
        sum_limit = len(ref) * tol["atol"] + tol["rtol"] * float(np.sum(np.abs(ref)))
        if abs(out_sum - ref_sum) > sum_limit:
            raise ValueError(f"incorrect output_sum for {job} round {r_idx}: {out_sum} vs {ref_sum}")
        if max_abs < 0 or max_rel < 0:
            raise ValueError(f"negative error metric for {job}")
        max_ref_mag = float(np.max(np.abs(ref))) if len(ref) else 0.0
        if max_abs > tol["atol"] + tol["rtol"] * max_ref_mag:
            raise ValueError(f"max_abs_err exceeds tolerance for {job}: {max_abs}")

        cold_ns = int(row["cold_setup_ns"])
        trace_ns = int(row["trace_compile_ns"])
        first_ns = int(row["first_exec_ns"])
        warmed_total_ns = int(row["warmed_total_ns"])
        iters = int(row["iters"])
        warmed_eval_ns = float(row["warmed_eval_ns"])
        wall_ns = int(row["process_wall_ns"])
        peak_rss_kib = int(row["peak_rss_kib"])
        vm_hwm_kib = int(row["vm_hwm_kib"])
        if cold_ns < 0 or trace_ns < 0 or first_ns <= 0 or warmed_total_ns <= 0 or iters <= 0:
            raise ValueError(f"invalid timing values in round {r_idx} for {job}")
        if not math.isclose(warmed_eval_ns, warmed_total_ns / iters, rel_tol=1e-12, abs_tol=1e-9):
            raise ValueError(f"warmed_eval_ns mismatch in round {r_idx} for {job}")
        if wall_ns <= 0 or peak_rss_kib <= 0:
            raise ValueError(f"invalid process wall/RSS in round {r_idx} for {job}")

        bmetrics = (
            json.loads(row["backend_metrics_json"])
            if isinstance(row["backend_metrics_json"], str)
            else row["backend_metrics_json"]
        )
        grouped.setdefault(job, []).append({
            "round": r_idx,
            "cold_setup_ns": cold_ns,
            "trace_compile_ns": trace_ns,
            "first_exec_ns": first_ns,
            "warmed_eval_ns": warmed_eval_ns,
            "process_wall_ns": wall_ns,
            "peak_rss_kib": peak_rss_kib,
            "vm_hwm_kib": vm_hwm_kib,
            "max_abs_err": max_abs,
            "max_rel_err": max_rel,
            "output_sha256": row["output_sha256"],
            "backend_metrics": bmetrics,
        })

    # Verify complete rounds 0..rounds-1 for every expected job.
    for job in expected_jobs:
        recs = sorted(grouped.get(job, []), key=lambda x: x["round"])
        if [x["round"] for x in recs] != list(range(rounds)):
            raise ValueError(f"missing or duplicate rounds for {job}")
        grouped[job] = recs

    # Summarize memory baseline rows.
    baseline_grouped = {}
    for row in memory_rows:
        if row["kind"] != "baseline":
            continue
        runner = row["runner"]
        rss_kib = int(row["peak_rss_kib"])
        wall_ns = int(row["process_wall_ns"])
        if rss_kib <= 0 or wall_ns <= 0:
            raise ValueError(f"invalid baseline memory row for {runner}")
        bmetrics = (
            json.loads(row["backend_metrics_json"])
            if isinstance(row["backend_metrics_json"], str)
            else row["backend_metrics_json"]
        )
        baseline_grouped.setdefault(runner, []).append({
            "peak_rss_kib": rss_kib,
            "vm_hwm_kib": int(row["vm_hwm_kib"]),
            "process_wall_ns": wall_ns,
            "backend_metrics": bmetrics,
        })

    baselines = {}
    for runner, recs in sorted(baseline_grouped.items()):
        rss_stats = median_mad([r["peak_rss_kib"] for r in recs])
        wall_stats = median_mad([r["process_wall_ns"] for r in recs])
        baselines[runner] = {
            "peak_rss_kib": rss_stats,
            "peak_rss_mib": {k: round(v / 1024.0, 3) if k != "n" else v for k, v in rss_stats.items()},
            "process_wall_ns": wall_stats,
            "backend_metrics_median": {
                k: float(median(r["backend_metrics"][k] for r in recs if k in r["backend_metrics"]))
                for k in sorted({mk for r in recs for mk in r["backend_metrics"]})
            },
        }

    # Build per-case summaries and matched speedup tables.
    case_summaries = []
    for workload, size_key, eval_iters in cases:
        runners_data = {}
        matched_runners = {}
        for runner in active_runners:
            wmeta = spec.RUNNERS[runner]["workloads"][workload]
            if wmeta["status"] == "unsupported":
                runners_data[runner] = {
                    "status": "unsupported",
                    "matched": False,
                    "paradigm": wmeta["paradigm"],
                    "note": wmeta["note"],
                }
                continue
            recs = grouped[(workload, size_key, runner)]
            base_rss = baselines[runner]["peak_rss_kib"]["median"] if runner in baselines else 0.0
            warm_stats = median_mad([r["warmed_eval_ns"] for r in recs])
            first_stats = median_mad([r["first_exec_ns"] for r in recs])
            trace_stats = median_mad([r["trace_compile_ns"] for r in recs])
            cold_stats = median_mad([r["cold_setup_ns"] for r in recs])
            rss_stats = median_mad([r["peak_rss_kib"] for r in recs])
            bmetric_keys = sorted({mk for r in recs for mk in r["backend_metrics"]})
            bmetrics_med = {
                k: float(median(r["backend_metrics"][k] for r in recs if k in r["backend_metrics"]))
                for k in bmetric_keys
            }
            entry = {
                "status": wmeta["status"],
                "matched": wmeta["matched"],
                "paradigm": wmeta["paradigm"],
                "note": wmeta["note"],
                "cold_setup_ns": cold_stats,
                "trace_compile_ns": trace_stats,
                "first_exec_ns": first_stats,
                "warmed_eval_ns": warm_stats,
                "peak_rss_kib": rss_stats,
                "delta_rss_kib_median": float(rss_stats["median"] - base_rss),
                "max_abs_err": float(max(r["max_abs_err"] for r in recs)),
                "max_rel_err": float(max(r["max_rel_err"] for r in recs)),
                "backend_metrics_median": bmetrics_med,
            }
            runners_data[runner] = entry
            if wmeta["matched"]:
                matched_runners[runner] = (entry["warmed_eval_ns"]["median"], [r["warmed_eval_ns"] for r in recs])

        # Compute matched speedup comparisons ONLY among matched runners.
        matched_speedup = None
        if "FastHs" in matched_runners:
            fhs_med, fhs_series = matched_runners["FastHs"]
            peer_items = [(v[0], k, v[1]) for k, v in matched_runners.items() if not k.startswith("FastHs")]
            if peer_items:
                best_peer_ns, best_peer_name, best_peer_series = min(peer_items, key=lambda x: x[0])
                per_peer = {}
                for p_ns, p_name, p_series in sorted(peer_items, key=lambda x: x[1]):
                    per_peer[p_name] = {
                        "peer_median_ns": p_ns,
                        "speedup_vs_peer": p_ns / fhs_med,
                        "fasths_ratio": fhs_med / p_ns,
                        "fasths_wins": sum(a < b for a, b in zip(fhs_series, p_series)),
                        "fasths_slower": fhs_med > p_ns,
                    }
                matched_speedup = {
                    "fasths_runner": "FastHs",
                    "fasths_median_ns": fhs_med,
                    "best_peer": best_peer_name,
                    "best_peer_median_ns": best_peer_ns,
                    "speedup_vs_best_peer": best_peer_ns / fhs_med,
                    "fasths_ratio_vs_best_peer": fhs_med / best_peer_ns,
                    "fasths_wins_vs_best_peer": sum(a < b for a, b in zip(fhs_series, best_peer_series)),
                    "fasths_slower_than_best_peer": fhs_med > best_peer_ns,
                    "per_peer": per_peer,
                }

        case_summaries.append({
            "workload": workload,
            "size": size_key,
            "eval_iters_per_round": eval_iters,
            "input_sha256": digest_cache[workload, size_key],
            "runners": runners_data,
            "matched_speedup": matched_speedup,
        })

    return {
        "baselines": baselines,
        "cases": case_summaries,
        "unsupported_and_fallback": unsupported_and_fallback,
    }


def collect_hardware_and_versions(active_runners, core):
    cpu = "unknown"
    try:
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith("model name"):
                cpu = line.split(":", 1)[1].strip()
                break
    except OSError:
        pass
    mem_total_kib = -1
    try:
        for line in Path("/proc/meminfo").read_text().splitlines():
            if line.startswith("MemTotal:"):
                mem_total_kib = int(line.split()[1])
                break
    except OSError:
        pass
    kernel = os.uname().release
    is_wsl = "microsoft" in kernel.lower() or "wsl" in kernel.lower()

    def first_line(cmd):
        try:
            return subprocess.check_output(cmd, text=True, stderr=subprocess.STDOUT, timeout=15).splitlines()[0].strip()
        except Exception as exc:
            return f"unavailable ({exc})"

    versions = {
        "python": sys.version.splitlines()[0],
        "host_numpy": np.__version__,
        "clang++": first_line(["clang++", "--version"]),
        "g++": first_line(["g++", "--version"]),
        "fasths_git_rev": first_line(["git", "rev-parse", "--short", "HEAD"]),
    }
    if "HordeAd/GHC" in active_runners:
        ghc_bin = BIN / "toolchain/ghc/bin/ghc"
        cabal_bin = BIN / "toolchain/bin/cabal"
        versions["ghc"] = first_line([str(ghc_bin), "--version"])
        versions["cabal"] = first_line([str(cabal_bin), "--version"])
        versions["horde_ad"] = "0.3.0.0 (pinned in bench/studio/horde/cabal.project.freeze)"
    if "JAX/CPU" in active_runners:
        py_jax = BIN / "jax-venv/bin/python"
        versions["jax_stack"] = first_line([
            str(py_jax), "-c",
            "import jax, jaxlib, numpy, scipy; "
            "print(f'jax={jax.__version__} jaxlib={jaxlib.__version__} "
            "numpy={numpy.__version__} scipy={scipy.__version__}')",
        ])
    if "CppAD/Clang" in active_runners or "CppAD/GCC" in active_runners:
        versions["cppad"] = "2024.00.00.4-1build1 (Ubuntu 24.04, verified via bench/studio/ad.sha256)"

    return {
        "platform": platform.platform(),
        "machine": platform.machine(),
        "kernel": kernel,
        "wsl2": is_wsl,
        "cpu": cpu,
        "logical_cpus": os.cpu_count(),
        "mem_total_kib": mem_total_kib,
        "pinned_core": core,
        "thread_budget": 1,
        "rss_sampling_method": (
            "/usr/bin/time -f %M (Linux wait4 rusage.ru_maxrss from minimal C parent to avoid Python fork RSS floor), "
            "cross-checked with /proc/self/status VmHWM where supported"
        ),
        "env_overrides": PINNED_ENV_OVERRIDES,
        "compiler_flags": {
            "FastHs": "bin/fhs --allow-io --legacy-regions -O2 -march=native --recursion-limit=1024",
            "CppAD/Clang": "clang++ -std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG -DUSE_CPPAD",
            "CppAD/GCC": "g++ -std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG -DUSE_CPPAD",
            "HordeAd/GHC": "ghc 9.12.4 -O2 -fexpose-all-unfoldings -fspecialise-aggressively -fdicts-cheap -flate-dmd-anal -rtsopts -threaded -with-rtsopts=-N1 -T",
            "JAX/CPU": "jax_enable_x64=True JAX_PLATFORMS=cpu XLA_FLAGS='--xla_cpu_multi_thread_eigen=false intra_op_parallelism_threads=1'",
        },
        "versions": versions,
    }


def tracked_sources():
    paths = [
        HERE / "reverse.py",
        HERE / "reverse_spec.py",
        HERE / "reverse_jax.py",
        HERE / "replay.py",
        HERE / "Reverse.hs",
        HERE / "reverse.cpp",
        HERE / "build_reverse.sh",
        HERE / "ad.sha256",
        HERE / "ghc.sha256",
        HERE / "jax.requirements.txt",
        HERE / "horde/horde-reverse.cabal",
        HERE / "horde/cabal.project",
        HERE / "horde/Main.hs",
        ROOT / "lib/Numeric/Reverse.hs",
        ROOT / "lib/Numeric/AutoDiff.hs",
        ROOT / "lib/Data/Tensor.hs",
    ]
    freeze = HERE / "horde/cabal.project.freeze"
    if freeze.exists():
        paths.append(freeze)
    return paths


def fmt_us(ns):
    if ns >= 1_000_000:
        return f"{ns / 1e6:.2f} ms"
    return f"{ns / 1e3:.2f} us"


def render_markdown_report(report):
    hw = report["hardware"]
    lines = [
        "# Studio Reverse AD Benchmark Comparison (Issue #34)",
        "",
        "Reproducible binary64 comparison of correctness, setup/compile cost, steady-state latency, and isolated memory across **FastHs**, **CppAD**, **GHC + horde-ad**, and **JAX CPU (64-bit)**.",
        "",
        "> **Historical series preserved separately:** The prior CppAD and ADOL-C Rosenbrock gradient + H*v results remain untouched in [`reverse.csv`](reverse.csv) and [`reverse.json`](reverse.json).",
        "",
        "## Environment, Pinning, and Thread Budget",
        "",
        f"- **Host CPU**: {hw['cpu']} ({hw['logical_cpus']} logical CPUs)",
        f"- **Kernel / OS**: `{hw['kernel']}` (WSL2: `{hw['wsl2']}`)",
        f"- **CPU affinity / thread budget**: pinned to core `{hw['pinned_core']}`, single-threaded (`1` thread across OpenMP, BLAS, XLA Eigen, GHC RTS `-N1`, and FastHs serial execution)",
        f"- **Rounds / warm-up / order seed**: `{report['rounds']}` measured rounds per supported case after `{report['warmup']}` warm-up evaluations per isolated process; runner order randomized per round with seed `{report['seed']}`",
        f"- **Mode**: `{report['mode']}`",
        "",
        "### Pinned Toolchains and Flags",
        "",
        "| Runner | Library / Mechanism | Toolchain & Flags |",
        "|---|---|---|",
    ]
    for r in report["active_runners"]:
        meta = spec.RUNNERS[r]
        flag = hw["compiler_flags"].get(r, hw["compiler_flags"].get("FastHs", ""))
        lines.append(f"| `{r}` | {meta['library']} (`{meta['mechanism']}`) | `{flag}` |")

    lines += [
        "",
        "## Workload Specifications and Verification Tolerances",
        "",
        "| Workload | Shapes | Differentiated Args | Non-Diff Args | Outputs | Tolerance (`rtol`, `atol`) |",
        "|---|---|---|---|---|---|",
    ]
    for w, wspec in spec.WORKLOAD_SPECS.items():
        tol = spec.TOLERANCES[w]
        lines.append(
            f"| `{w}` ({wspec['origin']}) | {', '.join(wspec['sizes'])} | "
            f"`{', '.join(wspec['differentiated_args'])}` | "
            f"`{', '.join(wspec['non_differentiated_args']) or 'none'}` | "
            f"{wspec['returned_outputs']} | `{tol['rtol']:.0e}`, `{tol['atol']:.0e}` |"
        )
    lines.append("")
    for w, wspec in spec.WORKLOAD_SPECS.items():
        lines.append(f"- **`{w}`**: `{wspec['formula']}`. Reduction order: {wspec['reduction_order']}")

    lines += [
        "",
        "## Correctness, Adjoint Identity, and Small Explicit Jacobian Validation",
        "",
        "Every measured execution checks all returned outputs for finiteness (`NaN`/`Inf` rejected) and verifies them against an independent exact rational (`fractions.Fraction`) or analytic binary64 reference before accepting timing results.",
        "",
        "### Adjoint Identity (`<cotZ, JVP(dW, db)> == <bar_W, dW> + <bar_b, db>`)",
        "",
        "| Runner | Shape | JVP / VJP Mode | `lhs` | `rhs` | Abs Err | Rel Err |",
        "|---|---|---|---:|---:|---:|---:|",
    ]
    for row in report["checks"]["adjoint_identity"]:
        lines.append(
            f"| `{row['runner']}` | `{row['size']}` | `{row['jvp_status']}` / `{row['vjp_status']}` | "
            f"`{row['lhs']:.12g}` | `{row['rhs']:.12g}` | `{row['abs_err']:.2e}` | `{row['rel_err']:.2e}` |"
        )

    lines += [
        "",
        f"### Small Explicit Jacobian (`{spec.JACOBIAN_SIZE_KEY}`, 6x10 matrix)",
        "",
        "| Runner | Status | JVP vs Analytic (max abs) | VJP vs Analytic (max abs) | JVP vs VJP (max abs) |",
        "|---|---|---:|---:|---:|",
    ]
    for row in report["checks"]["explicit_jacobian"]:
        if row["status"] != "passed":
            lines.append(f"| `{row['runner']}` | `{row['status']}` | — | — | — |")
        else:
            lines.append(
                f"| `{row['runner']}` | `passed` (`{row['jvp_status']}`/`{row['vjp_status']}`) | "
                f"`{row['jvp_vs_analytic']['max_abs_err']:.2e}` | "
                f"`{row['vjp_vs_analytic']['max_abs_err']:.2e}` | "
                f"`{row['jvp_vs_vjp']['max_abs_err']:.2e}` |"
            )

    lines += [
        "",
        "## Steady-State Warmed Latency (Median +/- MAD per Evaluation)",
        "",
        "Matched speedup compares `FastHs` only against **matched** peers (`matched=True`). Fallback and unsupported cases are reported separately and excluded from speedup claims.",
        "",
        "| Workload | Size | " + " | ".join(f"`{r}`" for r in report["active_runners"]) + " | Best Matched Peer | FastHs vs Best Peer |",
        "|---|---|" + "---:|" * len(report["active_runners"]) + "---|---:|",
    ]
    for case in report["cases"]:
        cells = []
        for r in report["active_runners"]:
            d = case["runners"][r]
            if d["status"] == "unsupported":
                cells.append("unsupported")
            else:
                tag = " *(fallback)*" if d["status"] == "fallback" else ""
                w = d["warmed_eval_ns"]
                cells.append(f"{fmt_us(w['median'])} +/- {fmt_us(w['mad'])}{tag}")
        ms = case["matched_speedup"]
        if ms is None:
            peer_col = "excluded (unmatched)"
            spd_col = "excluded"
        else:
            peer_col = f"`{ms['best_peer']}` ({fmt_us(ms['best_peer_median_ns'])})"
            note = " (FastHs slower)" if ms["fasths_slower_than_best_peer"] else ""
            spd_col = f"{ms['speedup_vs_best_peer']:.2f}x{note}"
        lines.append(f"| `{case['workload']}` | `{case['size']}` | " + " | ".join(cells) + f" | {peer_col} | {spd_col} |")

    lines += [
        "",
        "## Setup, Tracing/Compilation, and First Execution Cost (Median +/- MAD)",
        "",
        "| Workload | Size | Runner | Mechanism | Cold Setup | Trace / Compile | First Execution | Warmed Eval |",
        "|---|---|---|---|---:|---:|---:|---:|",
    ]
    for case in report["cases"]:
        for r in report["active_runners"]:
            d = case["runners"][r]
            if d["status"] == "unsupported":
                continue
            lines.append(
                f"| `{case['workload']}` | `{case['size']}` | `{r}` | `{d['paradigm']}` | "
                f"{fmt_us(d['cold_setup_ns']['median'])} +/- {fmt_us(d['cold_setup_ns']['mad'])} | "
                f"{fmt_us(d['trace_compile_ns']['median'])} +/- {fmt_us(d['trace_compile_ns']['mad'])} | "
                f"{fmt_us(d['first_exec_ns']['median'])} +/- {fmt_us(d['first_exec_ns']['mad'])} | "
                f"{fmt_us(d['warmed_eval_ns']['median'])} +/- {fmt_us(d['warmed_eval_ns']['mad'])} |"
            )

    lines += [
        "",
        "## Memory Usage: Isolated Peak Process RSS and Runtime Baselines",
        "",
        f"Peak RSS sampling method: {hw.get('rss_sampling_method', 'isolated Linux wait4 ru_maxrss (KiB)')}. Backend-specific allocation metrics are reported in a separate column/schema with their own units.",
        "",
        "### Runtime Baselines (`--baseline`, empty startup)",
        "",
        "| Runner | Baseline Peak RSS (KiB) | Baseline Peak RSS (MiB) | Baseline Wall Time |",
        "|---|---:|---:|---:|",
    ]
    for r in report["active_runners"]:
        if r in report["baselines"]:
            b = report["baselines"][r]
            lines.append(
                f"| `{r}` | {b['peak_rss_kib']['median']:.0f} +/- {b['peak_rss_kib']['mad']:.0f} | "
                f"{b['peak_rss_mib']['median']:.2f} | {fmt_us(b['process_wall_ns']['median'])} |"
            )

    lines += [
        "",
        "### Workload Peak RSS (KiB, median +/- MAD, and Delta above Baseline)",
        "",
        "| Workload | Size | Runner | Peak RSS (KiB) | Delta vs Baseline (KiB) | Backend-Specific Metrics (Separate Units) |",
        "|---|---|---|---:|---:|---|",
    ]
    for case in report["cases"]:
        for r in report["active_runners"]:
            d = case["runners"][r]
            if d["status"] == "unsupported":
                continue
            bm = ", ".join(f"{k}={int(round(v))}" for k, v in d["backend_metrics_median"].items())
            lines.append(
                f"| `{case['workload']}` | `{case['size']}` | `{r}` | "
                f"{d['peak_rss_kib']['median']:.0f} +/- {d['peak_rss_kib']['mad']:.0f} | "
                f"{d['delta_rss_kib_median']:+.0f} | `{bm}` |"
            )

    lines += [
        "",
        "### Backend-Specific Allocation Metric Definitions",
        "",
    ]
    for r in report["active_runners"]:
        sch = spec.BACKEND_METRIC_SCHEMAS[r]
        unit_str = ", ".join(f"`{k}` ({u})" for k, u in sch["units"].items())
        lines.append(f"- **`{r}`**: {sch['sampling_method']}. Fields: {unit_str}.")

    lines += [
        "",
        "## Unsupported Cases, Fallbacks, and Limitations",
        "",
        "### Excluded Fallback and Unsupported Cases",
        "",
        "| Workload | Size | Runner | Classification | Reason |",
        "|---|---|---|---|---|",
    ]
    for item in report["unsupported_and_fallback"]:
        lines.append(
            f"| `{item['workload']}` | `{item['size']}` | `{item['runner']}` | "
            f"`{item['status']}` (`{item['paradigm']}`) | {item['note']} |"
        )

    lines += [
        "",
        "### Key Limitations and Cases Where FastHs Is Slower",
        "",
        "- **Scalar-tape lowering vs tensor-primitive AD (`least_squares_grad`)**: FastHs at revision `1f806c7` differentiates scalar expressions (`Numeric.Reverse`), not dense tensor primitives. On rectangular least squares (`32x24x16`, `64x32x16`), FastHs and CppAD expand matmul + broadcast bias into tens of thousands of scalar tape nodes, whereas JAX XLA and `horde-ad` differentiate dense matrix operations directly. FastHs is consequently slower than JAX/CPU (and CppAD) on steady-state rectangular least squares, and tracing `FastHs/Expr` over `Data.Tensor` incurs high trace setup cost as node count grows.",
        "- **No native vector-output VJP in `Numeric.Reverse` (`tensor_vjp`)**: `Numeric.Reverse` supports scalar outputs only. `FastHs` computes `tensor_vjp` via an explicit scalar inner-product pullback fallback (`grad <cotZ, tanh(X@W+b)>`) on the general non-packed `Tape` (because `Tanh` is not in the packed `Basic` arithmetic subset), making it significantly slower than CppAD, `horde-ad`, and JAX on larger shapes. It is validated for correctness, adjoint identity, and explicit Jacobian, but excluded from matched speedup claims.",
        "- **Setup/compilation trade-offs**: JAX CPU incurs hundreds of milliseconds of Python tracing + XLA compilation per shape and a ~170+ MiB Python/XLA runtime baseline RSS, which dominates cold-start workloads even when warmed XLA matmul kernels are fastest. `HordeAd/GHC` pays symbolic AST simplification cost upfront and runs inside the GHC runtime (see setup and baseline RSS tables above).",
        "- **Execution environment**: Measured single-threaded on one pinned logical core under WSL2 Linux x86-64. Results do not represent multi-threaded throughput, GPU accelerators, or native bare-metal Linux/macOS/Windows.",
        "",
        "## Preserved Historical Series (CppAD & ADOL-C Rosenbrock)",
        "",
        "The original CppAD and ADOL-C Rosenbrock chain gradient and Hessian-vector product series is preserved untouched in [`reverse.csv`](reverse.csv) and [`reverse.json`](reverse.json).",
        "",
    ]
    hist_path = HERE / "results/reverse.json"
    if hist_path.exists():
        hist = json.loads(hist_path.read_text())
        lines += [
            "| Task | Size | FastHs (ns) | FastHs/Expr (ns) | Best Peer | Peer (ns) | Historical Speedup |",
            "|---|---:|---:|---:|---|---:|---:|",
        ]
        for hc in hist.get("cases", []):
            lines.append(
                f"| `{hc['task']}` | {hc['size']} | {hc['fasths_ns']} | "
                f"{hc['median_ns']['FastHs/Expr']} | `{hc['peer']}` | {hc['peer_ns']} | {hc['speedup']:.3f}x |"
            )
        lines.append("")
    return "\n".join(lines).rstrip("\n") + "\n"


def replay_ad_results(out_dir, check_binaries=False):
    """Replay and verify all summaries, hashes, rounds, outputs, adjoints, and Jacobians."""
    report_path = out_dir / "reverse_ad_report.json"
    raw_path = out_dir / "reverse_ad_raw.csv"
    mem_path = out_dir / "reverse_ad_memory.csv"
    checks_path = out_dir / "reverse_ad_checks.json"

    for p in (report_path, raw_path, mem_path, checks_path):
        if not p.exists():
            raise ValueError(f"missing artifact for replay: {p}")

    report = json.loads(report_path.read_text())
    if sha(raw_path) != report["raw_sha256"]:
        raise ValueError(f"raw_sha256 mismatch: {raw_path}")
    if sha(mem_path) != report["memory_sha256"]:
        raise ValueError(f"memory_sha256 mismatch: {mem_path}")
    if sha(checks_path) != report["checks_sha256"]:
        raise ValueError(f"checks_sha256 mismatch: {checks_path}")

    for name, expected_sha in report["sources"].items():
        p = (ROOT / name).resolve()
        if not p.is_relative_to(ROOT) or not p.exists() or sha(p) != expected_sha:
            raise ValueError(f"stale source digest: {name}")

    if check_binaries:
        for name, expected_sha in report["binaries"].items():
            p = (ROOT / name).resolve()
            if not p.is_relative_to(ROOT) or not p.exists() or sha(p) != expected_sha:
                raise ValueError(f"stale binary digest: {name}")

    with raw_path.open(newline="") as f:
        it = csv.reader(f)
        hdr = next(it, None)
        if hdr != RAW_HEADER:
            raise ValueError(f"invalid raw CSV header: {hdr}")
        raw_rows = [dict(zip(RAW_HEADER, row)) for row in it]

    with mem_path.open(newline="") as f:
        it = csv.reader(f)
        hdr = next(it, None)
        if hdr != MEMORY_HEADER:
            raise ValueError(f"invalid memory CSV header: {hdr}")
        mem_rows = [dict(zip(MEMORY_HEADER, row)) for row in it]

    checks = json.loads(checks_path.read_text())
    if checks != report["checks"]:
        raise ValueError("checks JSON mismatch against report")

    # Re-verify stored adjoint identities and explicit 6x10 Jacobians against oracles.
    jm, jk, jp = spec.JACOBIAN_SHAPE
    want_J = spec.oracle_explicit_jacobian(jm, jk, jp)
    if checks.get("explicit_jacobian_oracle_sha256") != spec.float64_sha256(want_J):
        raise ValueError("stale explicit Jacobian oracle hash")
    adj_tol = spec.TOLERANCES["adjoint_identity"]
    for row in checks.get("adjoint_identity", []):
        lhs = spec.parse_double_line(str(row["lhs"]))
        rhs = spec.parse_double_line(str(row["rhs"]))
        err = abs(lhs - rhs)
        if err > adj_tol["atol"] + adj_tol["rtol"] * max(abs(lhs), abs(rhs)):
            raise ValueError(f"adjoint identity failed in replay: {row}")
    for row in checks.get("explicit_jacobian", []):
        if row["status"] == "passed":
            spec.verify_jacobian_matrix(f"replay/{row['runner']}/JVP", row["J_jvp"], want_J)
            spec.verify_jacobian_matrix(f"replay/{row['runner']}/VJP", row["J_vjp"], want_J)
            spec.verify_jacobian_matrix(f"replay/{row['runner']}/cross", row["J_jvp"], row["J_vjp"])

    cases = [(c["workload"], c["size"], c["eval_iters_per_round"]) for c in report["cases"]]
    recomputed = summarize_ad(
        raw_rows,
        mem_rows,
        report["rounds"],
        report["active_runners"],
        cases,
        report["seed"],
    )
    if recomputed["baselines"] != report["baselines"]:
        raise ValueError("replayed baselines do not match report")
    if recomputed["cases"] != report["cases"]:
        raise ValueError("replayed case summaries do not match report")
    if recomputed["unsupported_and_fallback"] != report["unsupported_and_fallback"]:
        raise ValueError("replayed unsupported/fallback records do not match report")
    return report


def run_comparison_main(args):
    if args.replay:
        rep = replay_ad_results(args.out, check_binaries=args.binaries)
        print(
            f"reverse_ad_raw.csv  {len(rep['cases'])} cases x {rep['rounds']} rounds "
            f"x {len(rep['active_runners'])} runners OK"
        )
        return

    if args.rounds < 1:
        raise SystemExit("nonpositive round count")

    if hasattr(os, "sched_setaffinity"):
        os.sched_setaffinity(0, {args.core})

    requested_runners = args.runners or list(spec.RUNNERS.keys())
    for r in requested_runners:
        if r not in spec.RUNNERS:
            raise SystemExit(f"unknown runner: {r}")

    available = [r for r in requested_runners if runner_available(r)]
    missing = [r for r in requested_runners if r not in available]
    if missing and not args.allow_missing:
        raise SystemExit(
            f"missing built runners: {missing}. Run `bash bench/studio/build_reverse.sh --fetch-all` "
            f"or pass --allow-missing / --runners."
        )
    if not available:
        raise SystemExit("no available runners")

    cases = list(spec.SMOKE_CASES if args.smoke else spec.FULL_CASES)
    if args.workloads:
        allowed_w = set(args.workloads)
        cases = [c for c in cases if c[0] in allowed_w]
        if not cases:
            raise SystemExit(f"no cases matching workloads: {args.workloads}")

    rounds = args.rounds
    warmup = args.warmup
    seed = args.seed
    env = build_env()
    hw = collect_hardware_and_versions(available, args.core)

    with tempfile.TemporaryDirectory() as work:
        # 1. Measure isolated runtime baselines.
        memory_rows = []
        baseline_samples = 1 if args.smoke else 3
        for runner in available:
            cmd, variant, _ = runner_command(runner)
            for s_idx in range(baseline_samples):
                stdout, _, wall_ns, rss_kib = run_isolated(
                    cmd + ["--baseline"], cwd=work, env=env, timeout=60, core=args.core
                )
                parsed = parse_baseline_output(stdout)
                memory_rows.append({
                    "sample": s_idx,
                    "kind": "baseline",
                    "workload": "baseline",
                    "size": "-",
                    "runner": runner,
                    "variant": variant,
                    "process_wall_ns": wall_ns,
                    "peak_rss_kib": rss_kib,
                    "vm_hwm_kib": parsed["vm_hwm_kib"],
                    "backend_metrics_json": json.dumps(parsed["backend_metrics"], sort_keys=True),
                })

        # 2. Validate vector products (adjoint identity + small explicit Jacobian).
        vp_shapes = sorted({sz for w, sz, _ in cases if w in ("tensor_jvp", "tensor_vjp")})
        checks = validate_vector_products(available, vp_shapes, cwd=work, env=env, core=args.core)

        # 3. Precompute exact references and input digests.
        refs = {(w, sz): spec.reference(w, sz) for w, sz, _ in cases}
        digests = {(w, sz): spec.input_digest(w, sz) for w, sz, _ in cases}

        # 4. Run randomized rounds across isolated child processes.
        jobs = []
        eval_iters_map = {}
        for w, sz, eval_iters in cases:
            eval_iters_map[(w, sz)] = 2 if args.smoke else eval_iters
            for runner in available:
                if spec.RUNNERS[runner]["workloads"][w]["status"] != "unsupported":
                    jobs.append((w, sz, runner))

        effective_cases = [(w, sz, eval_iters_map[(w, sz)]) for w, sz, _ in cases]
        rng = random.Random(seed)
        raw_rows = []
        for r_idx in range(rounds):
            order = list(jobs)
            rng.shuffle(order)
            for order_idx, (workload, size_key, runner) in enumerate(order):
                iters = eval_iters_map[(workload, size_key)]
                wmeta = spec.RUNNERS[runner]["workloads"][workload]
                res = invoke_runner_ad(
                    runner, workload, size_key, warmup, iters, -1,
                    cwd=work, env=env, core=args.core, timeout=180,
                )
                errs = spec.verify_outputs(workload, res["outputs"], refs[(workload, size_key)])
                out_arr = res["outputs"]
                raw_rows.append({
                    "round": r_idx,
                    "order_index": order_idx,
                    "workload": workload,
                    "size": size_key,
                    "runner": runner,
                    "variant": res["variant"],
                    "status": wmeta["status"],
                    "matched": wmeta["matched"],
                    "input_sha256": digests[(workload, size_key)],
                    "output_sha256": spec.encode_float64_hex_checksum(out_arr),
                    "output0": f"{float(out_arr[0]):.17g}",
                    "output_sum": f"{float(np.sum(out_arr)):.17g}",
                    "max_abs_err": f"{errs['max_abs_err']:.17g}",
                    "max_rel_err": f"{errs['max_rel_err']:.17g}",
                    "cold_setup_ns": res["cold_setup_ns"],
                    "trace_compile_ns": res["trace_compile_ns"],
                    "first_exec_ns": res["first_exec_ns"],
                    "warmed_total_ns": res["warmed_total_ns"],
                    "iters": res["iters"],
                    "warmed_eval_ns": f"{res['warmed_eval_ns']:.17g}",
                    "warmup": res["warmup"],
                    "sink": f"{res['sink']:.17g}",
                    "process_wall_ns": res["process_wall_ns"],
                    "peak_rss_kib": res["peak_rss_kib"],
                    "vm_hwm_kib": res["vm_hwm_kib"],
                    "backend_metrics_json": json.dumps(res["backend_metrics"], sort_keys=True),
                })

        # 5. Dedicated isolated memory snapshot per (workload, size, runner) with iters=1, warmup=0.
        for workload, size_key, _ in effective_cases:
            for runner in available:
                if spec.RUNNERS[runner]["workloads"][workload]["status"] == "unsupported":
                    continue
                res = invoke_runner_ad(
                    runner, workload, size_key, 0, 1, -1,
                    cwd=work, env=env, core=args.core, timeout=180,
                )
                spec.verify_outputs(workload, res["outputs"], refs[(workload, size_key)])
                memory_rows.append({
                    "sample": 0,
                    "kind": "isolated_single_eval",
                    "workload": workload,
                    "size": size_key,
                    "runner": runner,
                    "variant": res["variant"],
                    "process_wall_ns": res["process_wall_ns"],
                    "peak_rss_kib": res["peak_rss_kib"],
                    "vm_hwm_kib": res["vm_hwm_kib"],
                    "backend_metrics_json": json.dumps(res["backend_metrics"], sort_keys=True),
                })

    summary = summarize_ad(raw_rows, memory_rows, rounds, available, effective_cases, seed)

    args.out.mkdir(parents=True, exist_ok=True)
    raw_path = args.out / "reverse_ad_raw.csv"
    mem_path = args.out / "reverse_ad_memory.csv"
    checks_path = args.out / "reverse_ad_checks.json"
    report_path = args.out / "reverse_ad_report.json"
    md_path = args.out / "reverse_ad_report.md"

    with raw_path.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=RAW_HEADER, lineterminator="\n")
        w.writeheader()
        w.writerows(raw_rows)

    with mem_path.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=MEMORY_HEADER, lineterminator="\n")
        w.writeheader()
        w.writerows(memory_rows)

    checks_path.write_text(json.dumps(checks, indent=2) + "\n")

    bin_paths = []
    for r in available:
        _, _, bps = runner_command(r)
        for bp in bps:
            if bp not in bin_paths and bp.exists():
                bin_paths.append(bp)

    report = {
        "schema_version": 1,
        "mode": "smoke" if args.smoke else "full",
        "command": " ".join(sys.argv),
        "rounds": rounds,
        "warmup": warmup,
        "seed": seed,
        "core": args.core,
        "active_runners": available,
        "missing_runners": missing,
        "tolerances": spec.TOLERANCES,
        "workload_specs": spec.WORKLOAD_SPECS,
        "runner_specs": {r: spec.RUNNERS[r] for r in available},
        "backend_metric_schemas": {r: spec.BACKEND_METRIC_SCHEMAS[r] for r in available},
        "hardware": hw,
        "historical_series": {
            "raw_csv": "bench/studio/results/reverse.csv",
            "report_json": "bench/studio/results/reverse.json",
            "note": "Preserved CppAD and ADOL-C Rosenbrock gradient and H*v historical series.",
        },
        "raw_sha256": sha(raw_path),
        "memory_sha256": sha(mem_path),
        "checks_sha256": sha(checks_path),
        "sources": {str(p.relative_to(ROOT)): sha(p) for p in tracked_sources()},
        "binaries": {str(p.relative_to(ROOT)): sha(p) for p in bin_paths},
        "checks": checks,
        "baselines": summary["baselines"],
        "cases": summary["cases"],
        "unsupported_and_fallback": summary["unsupported_and_fallback"],
    }
    report_path.write_text(json.dumps(report, indent=2) + "\n")
    md_path.write_text(render_markdown_report(report))

    # Immediate self-replay verification before returning success.
    replay_ad_results(args.out, check_binaries=True)

    for c in report["cases"]:
        ms = c["matched_speedup"]
        if ms:
            print(
                f"{c['workload']:18s} {c['size']:9s} FastHs={fmt_us(ms['fasths_median_ns']):>10s} "
                f"best={ms['best_peer']:12s} ({fmt_us(ms['best_peer_median_ns']):>10s}) "
                f"speedup={ms['speedup_vs_best_peer']:.3f}x"
            )
        else:
            print(f"{c['workload']:18s} {c['size']:9s} (excluded from matched speedup claims)")


def main():
    p = argparse.ArgumentParser(description="Studio reverse AD benchmark (#34)")
    p.add_argument("--rounds", type=int, default=15)
    p.add_argument("--warmup", type=int, default=3)
    p.add_argument("--core", type=int, default=2)
    p.add_argument("--seed", type=int, default=spec.SEED_RUNNER_ORDER)
    p.add_argument("--out", type=Path, default=HERE / "results")
    p.add_argument("--smoke", action="store_true", help="Run fast smoke subset (defaults to 2 rounds if --rounds omitted)")
    p.add_argument("--runners", nargs="+", help="Explicit subset of runners to execute")
    p.add_argument("--workloads", nargs="+", help="Explicit subset of workloads to execute")
    p.add_argument("--allow-missing", action="store_true", help="Skip runners whose binaries are not built")
    p.add_argument("--replay", action="store_true", help="Verify summaries and hashes from raw data without running binaries")
    p.add_argument("--binaries", action="store_true", help="With --replay, also verify executable binary SHA-256 digests")
    p.add_argument("--legacy", action="store_true", help="Run the preserved legacy Rosenbrock gradient+H*v sweep")
    args = p.parse_args()
    if args.smoke and "--rounds" not in sys.argv:
        args.rounds = 2
    if args.smoke and "--warmup" not in sys.argv:
        args.warmup = 1
    if args.legacy:
        if args.rounds < 1:
            p.error("nonpositive round count")
        run_legacy_main(args)
        return
    run_comparison_main(args)


if __name__ == "__main__":
    main()
