"""Regression checks for timing, oracle, competitor selection, and Issue #34 AD harness.

Requires only Python + NumPy; heavyweight AD peers (CppAD, GHC/horde-ad, JAX) remain
optional for the regular compiler test suite.
"""
import csv
import json
from pathlib import Path
import random
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np

import replay
import reverse
import reverse_spec as spec
import run
import stream


class Benchmarks(unittest.TestCase):
    def test_repeated_runs_keep_cold_and_steady_results_separate(self):
        want = run.reference(4, 17)
        sequence = [400, 300, 200, 100, 9, 8, 7, 6, 5, 4, 3, 2, 1]
        output = " ".join(f"{t} {want}" for t in sequence)
        self.assertEqual(stream.decode(output, want), sequence)
        for broken in (output + " 3 4", output.replace(str(want), "0", 1),
                       output.replace("300 ", "-2 ", 1), output[:output.rindex(" ")]):
            with self.assertRaises(ValueError):
                stream.decode(broken, want)
        data = [[0, "PCM16", 17, name, want, *sequence] for name, _, _ in run.methods(4)]
        result = stream.summarize(data, 1, [(4, 17)])
        self.assertEqual([result[k][0]["fasths_ns"] for k in ("first", "steady", "total")],
                         [400, 5, 1045])
        with self.assertRaises(ValueError):
            stream.summarize(data[1:] + data[-1:], 1, [(4, 17)])

    def test_replay_checks_all_values_and_rounds(self):
        value = str(run.reference(2, 17))
        data = [["0", "RGBA", "17", name, "1", value, "2", value]
                for name, _, _ in run.methods(2)]
        self.assertEqual(replay.forward(data, 1, [(2, 17)])[0]["wins"], 0)
        for idx, wrong in [(0, "1"), (3, "missing"), (4, "0"), (5, "1"), (7, "2")]:
            bad = [r[:] for r in data]
            bad[-1][idx] = wrong
            with self.assertRaises(ValueError):
                replay.forward(bad, 1, [(2, 17)])
        rev = [["0", str(h), str(n), name, "1", "2"]
               for h in (0, 1) for n in reverse.SIZES for name in reverse.TOOLS]
        self.assertEqual(len(replay.sweeps(rev, 1)), 6)
        for bad in [rev[:-1], rev + rev[:1], rev[:-1] + rev[:1]]:
            with self.assertRaises(ValueError):
                replay.sweeps(bad, 1)

    def test_traced_and_explicit_share_the_same_peer(self):
        for label in ("FastHs", "FastHs/Expr"):
            rows = [[0, h, n, name, 5, 1 if name == label else 5]
                    for h in (0, 1) for n in reverse.SIZES for name in reverse.TOOLS]
            for item in reverse.summarize(rows, 1):
                self.assertFalse(item["peer"].startswith("FastHs"))
                self.assertEqual(item["speedup"], 5 if label == "FastHs" else 1)
                self.assertEqual(item["traced_speedup"], 5 if label == "FastHs/Expr" else 1)

    def test_gradient_and_hessian_oracles(self):
        # Two variables, H*[1,0] and H*[0,1] from the analytic Hessian.
        x, y = -63 / 64, -46 / 64
        a, b = -30 / 32, -19 / 32
        g = [400 * x**3 - 400 * x * y + 2 * x - 2, 200 * y - 200 * x**2]
        hv = [(1200 * x * x - 400 * y + 2) * a - 400 * x * b, -400 * x * a + 200 * b]
        for method, values in enumerate((g, hv)):
            want = reverse.analytic(2, method)
            text = "1\n" + "\n".join(map(str, values)) + "\n"
            self.assertEqual(reverse.check(text * 2, want), [1, 1])
            with self.assertRaises(AssertionError):
                reverse.check("1\n0\n0\n" + text, want)

    def test_warm_and_recorded_checksums(self):
        for output in ("4 10 1 9", "1 9 4 10", "1 10 0 10", "2 10 1", "3 10 1 nan"):
            with patch("run.subprocess.run", return_value=SimpleNamespace(stdout=output)):
                with self.assertRaises(ValueError):
                    run.measure(0, 31, "FastHs", 0, 10)

    def test_oracles(self):
        self.assertEqual(run.reference(1, 1), .9375 / 1.0625**2)
        self.assertEqual([run.reference(t, 65536) for t in range(2, 6)],
                         [2614634496, 4159053568, 2177661184, 7513274880])

    def test_best_of_each_group_by_median(self):
        rows = []
        for name, _, _ in run.methods(0):
            times = {"FastHs-eight": [2, 3, 4], "Rust-pair": [5, 2, 6]}.get(name, [1, 12, 13])
            for index, ns in enumerate(times):
                rows.append([index, run.TASKS[0], 9, name, "1", "1", str(ns), "1"])
        case = run.summarize(rows[::-1], 3, [(0, 9)])[0]
        self.assertEqual((case["fasths"], case["peer"], case["speedup"], case["wins"]),
                         ("FastHs-eight", "Rust-pair", 5 / 3, 2))
        self.assertEqual(case["mad_ns"]["FastHs-eight"], 1)
        for invalid in (rows[1:], rows + [rows[0]]):
            with self.assertRaises(ValueError):
                run.summarize(invalid, 3, [(0, 9)])


class ReverseADComparisonTests(unittest.TestCase):
    def test_deterministic_inputs_and_digests(self):
        d1 = spec.input_digest("rosenbrock_grad", "256")
        d2 = spec.input_digest("rosenbrock_grad", "256")
        self.assertEqual(d1, d2)
        self.assertNotEqual(d1, spec.input_digest("rosenbrock_grad", "2048"))
        ls = spec.least_squares_inputs(3, 4, 2)
        self.assertEqual((ls["A"].shape, ls["W"].shape, ls["b"].shape, ls["Y"].shape),
                         ((3, 4), (4, 2), (2,), (3, 2)))
        # Verify exact dyadic values (multiples of 1/128).
        for arr in ls.values():
            scaled = arr * 128.0
            np.testing.assert_array_equal(scaled, np.rint(scaled))
        with self.assertRaises(ValueError):
            spec.lcg_dyadic(1, 4, 100)

    def test_least_squares_oracle_matches_finite_differences(self):
        for m, k, p in ((3, 4, 2), (5, 3, 4)):
            d = spec.least_squares_inputs(m, k, p)
            want = spec.oracle_least_squares_grad(m, k, p)
            A, W, b, Y = d["A"], d["W"], d["b"], d["Y"]

            def loss(Wm, bv):
                R = A @ Wm + bv[None, :] - Y
                return 0.5 * float(np.sum(R * R)) / (m * p)

            self.assertAlmostEqual(want[0], loss(W, b), places=14)
            eps = 1.0e-6
            fd_W = np.zeros_like(W)
            for i in range(k):
                for j in range(p):
                    Wp, Wm = W.copy(), W.copy()
                    Wp[i, j] += eps
                    Wm[i, j] -= eps
                    fd_W[i, j] = (loss(Wp, b) - loss(Wm, b)) / (2.0 * eps)
            fd_b = np.zeros_like(b)
            for j in range(p):
                bp, bm = b.copy(), b.copy()
                bp[j] += eps
                bm[j] -= eps
                fd_b[j] = (loss(W, bp) - loss(W, bm)) / (2.0 * eps)
            np.testing.assert_allclose(want[1:1 + k * p], fd_W.ravel(), rtol=1e-9, atol=1e-10)
            np.testing.assert_allclose(want[1 + k * p:], fd_b, rtol=1e-9, atol=1e-10)

    def test_tensor_vp_oracles_adjoint_and_explicit_jacobian(self):
        m, k, p = spec.JACOBIAN_SHAPE
        n_out = m * p
        n_in = k * p + p
        jvp_out = spec.oracle_tensor_jvp(m, k, p)
        vjp_out = spec.oracle_tensor_vjp(m, k, p)
        adj = spec.check_adjoint_identity(m, k, p, jvp_out, vjp_out)
        self.assertLess(adj["abs_err"], 1.0e-14)

        J_analytic = spec.oracle_explicit_jacobian(m, k, p)
        self.assertEqual(J_analytic.shape, (n_out, n_in))
        J_jvp = np.column_stack([
            spec.oracle_tensor_jvp(m, k, p, basis_idx=q)[n_out:2 * n_out]
            for q in range(n_in)
        ])
        J_vjp = np.vstack([
            spec.oracle_tensor_vjp(m, k, p, basis_idx=r)[n_out:n_out + n_in]
            for r in range(n_out)
        ])
        spec.verify_jacobian_matrix("jvp", J_jvp, J_analytic)
        spec.verify_jacobian_matrix("vjp", J_vjp, J_analytic)
        spec.verify_jacobian_matrix("cross", J_jvp, J_vjp)

        # Cross-check against central finite differences on F(W, b; X) = tanh(X @ W + b).
        d = spec.tensor_vp_inputs(m, k, p)
        eps = 1.0e-6
        J_fd = np.zeros_like(J_analytic)
        for q in range(n_in):
            Wp, Wm = d["W"].copy(), d["W"].copy()
            bp, bm = d["b"].copy(), d["b"].copy()
            if q < k * p:
                Wp.ravel()[q] += eps
                Wm.ravel()[q] -= eps
            else:
                bp[q - k * p] += eps
                bm[q - k * p] -= eps
            Zp = np.tanh(d["X"] @ Wp + bp[None, :]).ravel()
            Zm = np.tanh(d["X"] @ Wm + bm[None, :]).ravel()
            J_fd[:, q] = (Zp - Zm) / (2.0 * eps)
        np.testing.assert_allclose(J_analytic, J_fd, rtol=1e-8, atol=1e-9)

        # Perturbing one output breaks adjoint identity.
        bad_jvp = jvp_out.copy()
        bad_jvp[n_out] += 1.0e-5
        with self.assertRaises(ValueError):
            spec.check_adjoint_identity(m, k, p, bad_jvp, vjp_out)

    def test_verify_outputs_rejects_nonfinite_and_float32_drift(self):
        want = spec.reference("rosenbrock_grad", "8")
        spec.verify_outputs("rosenbrock_grad", want, want)
        for bad_val in (float("nan"), float("inf"), float("-inf")):
            bad = want.copy()
            bad[3] = bad_val
            with self.assertRaises(ValueError):
                spec.verify_outputs("rosenbrock_grad", bad, want)
        # Float32-level relative error (~1e-7) must be rejected.
        f32 = want.astype(np.float32).astype(np.float64)
        with self.assertRaises(ValueError):
            spec.verify_outputs("rosenbrock_grad", f32, want)
        # Wrong length must be rejected.
        with self.assertRaises(ValueError):
            spec.verify_outputs("rosenbrock_grad", want[:-1], want)

    def test_runner_output_parsers_validate_timers_and_outputs(self):
        good_base = "mode baseline\nvm_hwm_kib 2048\nmetric foo 42\nEND\n"
        parsed_base = reverse.parse_baseline_output(good_base)
        self.assertEqual(parsed_base["vm_hwm_kib"], 2048)
        self.assertEqual(parsed_base["backend_metrics"]["foo"], 42)
        with self.assertRaises(ValueError):
            reverse.parse_baseline_output("mode baseline\n")

        good_ad = (
            "cold_setup_ns 100\ntrace_compile_ns 200\nfirst_exec_ns 50\n"
            "warmed_total_ns 120\nwarmup 2\niters 3\nsink 3.0\nvm_hwm_kib 4096\n"
            "metric tape_nodes 10\nOUTPUTS 2\n1.0\n2.0\n"
        )
        parsed = reverse.parse_ad_output(good_ad, 2)
        self.assertAlmostEqual(parsed["warmed_eval_ns"], 40.0)
        self.assertEqual(parsed["backend_metrics"]["tape_nodes"], 10)
        for broken in (
            good_ad.replace("first_exec_ns 50", "first_exec_ns 0"),
            good_ad.replace("warmed_total_ns 120", "warmed_total_ns -1"),
            good_ad.replace("cold_setup_ns 100", "cold_setup_ns -5"),
            good_ad.replace("2.0", "nan"),
            good_ad.replace("OUTPUTS 2", "OUTPUTS 3"),
        ):
            with self.assertRaises(ValueError):
                reverse.parse_ad_output(broken, 2)

    def _build_synthetic_archive(self, out_dir, rounds=3, seed=20260034):
        active_runners = ["FastHs", "FastHs/Expr", "CppAD/Clang", "HordeAd/GHC", "JAX/CPU"]
        cases = [
            ("rosenbrock_grad", "256", 5),
            ("least_squares_grad", "32x24x16", 4),
            ("tensor_jvp", "16x12x8", 4),
            ("tensor_vjp", "16x12x8", 4),
        ]
        jobs = [
            (w, sz, r)
            for w, sz, _ in cases
            for r in active_runners
            if spec.RUNNERS[r]["workloads"][w]["status"] != "unsupported"
        ]
        refs = {(w, sz): spec.reference(w, sz) for w, sz, _ in cases}
        digests = {(w, sz): spec.input_digest(w, sz) for w, sz, _ in cases}

        # Deliberately make FastHs faster on Rosenbrock, slower on least_squares.
        timing_table = {
            ("rosenbrock_grad", "FastHs"): [10000, 10200, 10400],
            ("rosenbrock_grad", "FastHs/Expr"): [10500, 10600, 10700],
            ("rosenbrock_grad", "CppAD/Clang"): [14000, 14500, 15000],
            ("rosenbrock_grad", "HordeAd/GHC"): [25000, 25500, 26000],
            ("rosenbrock_grad", "JAX/CPU"): [60000, 61000, 62000],
            ("least_squares_grad", "FastHs"): [120000, 121000, 122000],
            ("least_squares_grad", "FastHs/Expr"): [280000, 281000, 282000],
            ("least_squares_grad", "CppAD/Clang"): [90000, 91000, 92000],
            ("least_squares_grad", "HordeAd/GHC"): [70000, 71000, 72000],
            ("least_squares_grad", "JAX/CPU"): [55000, 56000, 57000],
            ("tensor_jvp", "FastHs"): [4000, 4100, 4200],
            ("tensor_jvp", "CppAD/Clang"): [18000, 18500, 19000],
            ("tensor_jvp", "HordeAd/GHC"): [22000, 22500, 23000],
            ("tensor_jvp", "JAX/CPU"): [50000, 51000, 52000],
            ("tensor_vjp", "FastHs"): [40000, 41000, 42000],
            ("tensor_vjp", "CppAD/Clang"): [16000, 16500, 17000],
            ("tensor_vjp", "HordeAd/GHC"): [20000, 20500, 21000],
            ("tensor_vjp", "JAX/CPU"): [48000, 49000, 50000],
        }
        rss_base = {"FastHs": 1500, "FastHs/Expr": 1500, "CppAD/Clang": 3500,
                    "HordeAd/GHC": 12000, "JAX/CPU": 210000}

        rng = random.Random(seed)
        raw_rows = []
        for r_idx in range(rounds):
            order = list(jobs)
            rng.shuffle(order)
            for order_idx, (w, sz, runner) in enumerate(order):
                iters = dict(((cw, csz), ci) for cw, csz, ci in cases)[(w, sz)]
                ref = refs[(w, sz)]
                wmeta = spec.RUNNERS[runner]["workloads"][w]
                eval_ns = timing_table[(w, runner)][r_idx]
                raw_rows.append({
                    "round": r_idx,
                    "order_index": order_idx,
                    "workload": w,
                    "size": sz,
                    "runner": runner,
                    "variant": "test",
                    "status": wmeta["status"],
                    "matched": wmeta["matched"],
                    "input_sha256": digests[(w, sz)],
                    "output_sha256": spec.encode_float64_hex_checksum(ref),
                    "output0": f"{float(ref[0]):.17g}",
                    "output_sum": f"{float(np.sum(ref)):.17g}",
                    "max_abs_err": "0",
                    "max_rel_err": "0",
                    "cold_setup_ns": 5000,
                    "trace_compile_ns": 0 if (w == "tensor_jvp" and runner == "FastHs") else 50000,
                    "first_exec_ns": eval_ns + 5000,
                    "warmed_total_ns": eval_ns * iters,
                    "iters": iters,
                    "warmed_eval_ns": f"{float(eval_ns):.17g}",
                    "warmup": 2,
                    "sink": f"{float(np.sum(ref)) * iters:.17g}",
                    "process_wall_ns": 5_000_000,
                    "peak_rss_kib": rss_base[runner] + 512,
                    "vm_hwm_kib": rss_base[runner] + 512,
                    "backend_metrics_json": json.dumps({"sample_bytes": 1024}),
                })

        memory_rows = [
            {
                "sample": 0,
                "kind": "baseline",
                "workload": "baseline",
                "size": "-",
                "runner": r,
                "variant": "test",
                "process_wall_ns": 1_000_000,
                "peak_rss_kib": rss_base[r],
                "vm_hwm_kib": rss_base[r],
                "backend_metrics_json": json.dumps({"sample_bytes": 0}),
            }
            for r in active_runners
        ]

        jm, jk, jp = spec.JACOBIAN_SHAPE
        want_J = spec.oracle_explicit_jacobian(jm, jk, jp)
        jvp_ref = spec.oracle_tensor_jvp(jm, jk, jp)
        vjp_ref = spec.oracle_tensor_vjp(jm, jk, jp)
        adj = spec.check_adjoint_identity(jm, jk, jp, jvp_ref, vjp_ref)
        checks = {
            "explicit_jacobian_shape": {"m": jm, "k": jk, "p": jp, "rows": jm * jp, "cols": jk * jp + jp},
            "explicit_jacobian_oracle_sha256": spec.float64_sha256(want_J),
            "adjoint_identity": [
                {"runner": "FastHs", "size": spec.JACOBIAN_SIZE_KEY,
                 "jvp_status": "supported", "vjp_status": "fallback", **adj},
            ],
            "explicit_jacobian": [
                {
                    "runner": "FastHs",
                    "status": "passed",
                    "jvp_status": "supported",
                    "vjp_status": "fallback",
                    "jvp_vs_analytic": {"max_abs_err": 0.0, "max_rel_err": 0.0},
                    "vjp_vs_analytic": {"max_abs_err": 0.0, "max_rel_err": 0.0},
                    "jvp_vs_vjp": {"max_abs_err": 0.0, "max_rel_err": 0.0},
                    "J_jvp": [[float(x) for x in row] for row in want_J],
                    "J_vjp": [[float(x) for x in row] for row in want_J],
                },
            ],
        }

        summary = reverse.summarize_ad(raw_rows, memory_rows, rounds, active_runners, cases, seed)
        raw_path = out_dir / "reverse_ad_raw.csv"
        mem_path = out_dir / "reverse_ad_memory.csv"
        checks_path = out_dir / "reverse_ad_checks.json"
        report_path = out_dir / "reverse_ad_report.json"

        with raw_path.open("w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=reverse.RAW_HEADER, lineterminator="\n")
            w.writeheader()
            w.writerows(raw_rows)
        with mem_path.open("w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=reverse.MEMORY_HEADER, lineterminator="\n")
            w.writeheader()
            w.writerows(memory_rows)
        checks_path.write_text(json.dumps(checks, indent=2) + "\n")

        report = {
            "schema_version": 1,
            "mode": "smoke",
            "command": "synthetic",
            "rounds": rounds,
            "warmup": 2,
            "seed": seed,
            "core": 2,
            "active_runners": active_runners,
            "missing_runners": [],
            "tolerances": spec.TOLERANCES,
            "workload_specs": spec.WORKLOAD_SPECS,
            "runner_specs": {r: spec.RUNNERS[r] for r in active_runners},
            "backend_metric_schemas": {r: spec.BACKEND_METRIC_SCHEMAS[r] for r in active_runners},
            "hardware": {"cpu": "test", "kernel": "linux", "wsl2": False, "logical_cpus": 4,
                         "pinned_core": 2, "thread_budget": 1, "compiler_flags": {}, "versions": {}},
            "raw_sha256": reverse.sha(raw_path),
            "memory_sha256": reverse.sha(mem_path),
            "checks_sha256": reverse.sha(checks_path),
            "sources": {str(p.relative_to(reverse.ROOT)): reverse.sha(p) for p in reverse.tracked_sources()},
            "binaries": {},
            "checks": checks,
            "baselines": summary["baselines"],
            "cases": summary["cases"],
            "unsupported_and_fallback": summary["unsupported_and_fallback"],
        }
        report_path.write_text(json.dumps(report, indent=2) + "\n")
        return report

    def test_summarize_ad_excludes_fallback_and_reports_slower_cases(self):
        with tempfile.TemporaryDirectory() as tmp:
            rep = self._build_synthetic_archive(Path(tmp))
            by_w = {c["workload"]: c for c in rep["cases"]}
            # Rosenbrock: FastHs faster than best matched peer (CppAD/Clang).
            ros = by_w["rosenbrock_grad"]["matched_speedup"]
            self.assertEqual(ros["best_peer"], "CppAD/Clang")
            self.assertFalse(ros["fasths_slower_than_best_peer"])
            self.assertAlmostEqual(ros["speedup_vs_best_peer"], 14500 / 10200)
            # Least squares: JAX/CPU is fastest -> FastHs is explicitly flagged slower.
            ls = by_w["least_squares_grad"]["matched_speedup"]
            self.assertEqual(ls["best_peer"], "JAX/CPU")
            self.assertTrue(ls["fasths_slower_than_best_peer"])
            self.assertLess(ls["speedup_vs_best_peer"], 1.0)
            # Tensor VJP: FastHs is fallback -> matched_speedup MUST be None (excluded).
            self.assertIsNone(by_w["tensor_vjp"]["matched_speedup"])
            self.assertEqual(by_w["tensor_vjp"]["runners"]["FastHs"]["status"], "fallback")
            self.assertEqual(by_w["tensor_vjp"]["runners"]["FastHs/Expr"]["status"], "unsupported")
            # Delta RSS computed against baseline.
            self.assertEqual(by_w["rosenbrock_grad"]["runners"]["FastHs"]["delta_rss_kib_median"], 512.0)

    def test_replay_ad_roundtrip_and_tamper_rejections(self):
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            self._build_synthetic_archive(d)
            # Clean archive must pass replay.
            replayed = replay.reverse_ad(d)
            self.assertEqual(len(replayed["cases"]), 4)

            def copy_and_mutate(mutator):
                with tempfile.TemporaryDirectory() as sub:
                    sd = Path(sub)
                    for name in ("reverse_ad_raw.csv", "reverse_ad_memory.csv",
                                 "reverse_ad_checks.json", "reverse_ad_report.json"):
                        (sd / name).write_bytes((d / name).read_bytes())
                    mutator(sd)
                    with self.assertRaises(ValueError):
                        replay.reverse_ad(sd)

            # 1. Stale raw_sha256
            def m_stale_raw(sd):
                (sd / "reverse_ad_raw.csv").write_text((sd / "reverse_ad_raw.csv").read_text() + "\n")
            copy_and_mutate(m_stale_raw)

            # 2. Stale source digest
            def m_stale_src(sd):
                rep = json.loads((sd / "reverse_ad_report.json").read_text())
                k = next(iter(rep["sources"]))
                rep["sources"][k] = "0" * 64
                (sd / "reverse_ad_report.json").write_text(json.dumps(rep))
            copy_and_mutate(m_stale_src)

            # Helper to mutate CSV rows AND re-hash raw_sha256 so semantic checks are tested.
            def mutate_csv(fn):
                def m(sd):
                    p = sd / "reverse_ad_raw.csv"
                    lines = p.read_text().splitlines()
                    hdr = lines[0].split(",")
                    rows = list(csv.DictReader(lines))
                    rows = fn(rows)
                    with p.open("w", newline="") as f:
                        w = csv.DictWriter(f, fieldnames=hdr, lineterminator="\n")
                        w.writeheader()
                        w.writerows(rows)
                    rep = json.loads((sd / "reverse_ad_report.json").read_text())
                    rep["raw_sha256"] = reverse.sha(p)
                    (sd / "reverse_ad_report.json").write_text(json.dumps(rep))
                return m

            # 3. Missing round row
            copy_and_mutate(mutate_csv(lambda rows: rows[:-1]))
            # 4. Duplicate round row
            copy_and_mutate(mutate_csv(lambda rows: rows + [rows[0]]))
            # 5. Tampered runner order_index
            def m_order(rows):
                rows[0]["order_index"] = str(int(rows[0]["order_index"]) + 1)
                return rows
            copy_and_mutate(mutate_csv(m_order))
            # 6. Stale input_sha256
            def m_input_hash(rows):
                rows[0]["input_sha256"] = "f" * 64
                return rows
            copy_and_mutate(mutate_csv(m_input_hash))
            # 7. Incorrect output0 value
            def m_wrong_out0(rows):
                rows[0]["output0"] = str(float(rows[0]["output0"]) + 1.0)
                return rows
            copy_and_mutate(mutate_csv(m_wrong_out0))
            # 8. Non-finite output_sum
            def m_nan_sum(rows):
                rows[0]["output_sum"] = "nan"
                return rows
            copy_and_mutate(mutate_csv(m_nan_sum))

            # 9. Corrupted explicit Jacobian entry
            def m_bad_jac(sd):
                cp = sd / "reverse_ad_checks.json"
                checks = json.loads(cp.read_text())
                checks["explicit_jacobian"][0]["J_jvp"][0][0] += 1.0e-3
                cp.write_text(json.dumps(checks))
                rep = json.loads((sd / "reverse_ad_report.json").read_text())
                rep["checks"] = checks
                rep["checks_sha256"] = reverse.sha(cp)
                (sd / "reverse_ad_report.json").write_text(json.dumps(rep))
            copy_and_mutate(m_bad_jac)

            # 10. Corrupted adjoint identity
            def m_bad_adj(sd):
                cp = sd / "reverse_ad_checks.json"
                checks = json.loads(cp.read_text())
                checks["adjoint_identity"][0]["lhs"] += 1.0e-3
                cp.write_text(json.dumps(checks))
                rep = json.loads((sd / "reverse_ad_report.json").read_text())
                rep["checks"] = checks
                rep["checks_sha256"] = reverse.sha(cp)
                (sd / "reverse_ad_report.json").write_text(json.dumps(rep))
            copy_and_mutate(m_bad_adj)

            # 11. Corrupted summary median in report JSON
            def m_bad_summary(sd):
                rep = json.loads((sd / "reverse_ad_report.json").read_text())
                rep["cases"][0]["runners"]["FastHs"]["warmed_eval_ns"]["median"] = 1.0
                (sd / "reverse_ad_report.json").write_text(json.dumps(rep))
            copy_and_mutate(m_bad_summary)

    def test_historical_series_preserved(self):
        hist_csv = reverse.HERE / "results/reverse.csv"
        hist_json = reverse.HERE / "results/reverse.json"
        self.assertTrue(hist_csv.exists())
        self.assertTrue(hist_json.exists())
        meta = json.loads(hist_json.read_text())
        self.assertEqual(meta["raw_sha256"], reverse.sha(hist_csv))
        self.assertEqual(len(meta["cases"]), 6)
        peers = {k for c in meta["cases"] for k in c["median_ns"]}
        self.assertIn("CppAD/Clang", peers)
        self.assertIn("ADOL-C/Clang", peers)


if __name__ == "__main__":
    unittest.main()
