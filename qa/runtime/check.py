#!/usr/bin/env python3
"""Bounded, repeatable runtime and generated LLVM checks for Linux."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

from instrument import HOOK, instrument

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
PASS = "dynamically_tested"
CAPACITY = "region capacity exceeded"
RANGE = "invalid FFI memory range"
MUTABLE = "Str destination outside active regions"
TRAPS = {
    "outside": "allocation outside of any region", "underflow": "region stack underflow",
    "negative_cap": "region capacity must be non-negative", "pool": CAPACITY,
    "depth": "region nesting depth exceeded", "exhaust": CAPACITY, "nested": CAPACITY,
    "negative_size": "negative allocation size", "huge": CAPACITY,
    "grow": "input buffer capacity exceeded", "append": "strAppend: length overflow",
    "str_eq": "strEq: invalid length", "str_cmp": "strCmp: invalid length",
    "str_copy": MUTABLE, "str_poke": MUTABLE, "str_bounds": "strCopy: bounds out of range",
    "list_zero_stride": CAPACITY, "list_negative_stride": CAPACITY, "list_multiply": CAPACITY,
    "copy_null": RANGE, "move_negative": RANGE, "fill_wrap": RANGE,
    "handles_fatal": "openOut: handle capacity exceeded", "hook": "invalid tracked allocation",
}
ASAN = "AddressSanitizer: use-after-poison"
MSAN = "MemorySanitizer: use-of-uninitialized-value"
CONTROLS = {
    "address": {"asan_scope": ASAN, "asan_padding": ASAN,
                "ubsan": "runtime error: signed integer overflow"},
    "memory": {"msan": MSAN},
    "none": {},
}
FLAGS = {
    "address": ["-fsanitize=address,undefined", "-DFAST_RT_ASAN", "-fno-sanitize-recover=all"],
    "memory": ["-fsanitize=memory", "-DFAST_RT_MSAN", "-fno-sanitize-recover=all", "-fPIE"],
    "none": [],
}


def require(ok, detail):
    if not ok:
        raise ValueError(detail)


def command(cmd, data=b"", timeout=60):
    return subprocess.run(cmd, cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                          input=data, capture_output=True, timeout=timeout)


def build(cmd):
    result = command(cmd)
    require(result.returncode == 0, f"{cmd} failed: {result.stderr[:2000]!r}")


def measure(cmd, *, panic=None, data=b"", output=b"", timeout=60):
    proc = command(cmd, data, timeout)
    lines = proc.stderr.splitlines()
    detail = f"{cmd} returned {proc.returncode}, stdout {proc.stdout[:300]!r}, stderr {proc.stderr[:1200]!r}"
    require(proc.returncode == (1 if panic else 0), detail)
    require(output is None or proc.stdout == output, detail)
    require(lines and lines[0].startswith(b"FASTHS_METRICS "), detail)
    require(lines[1:] == ([panic.encode()] if panic else []), detail)
    stats = json.loads(lines[0][len(b"FASTHS_METRICS "):])
    fields = {"allocations", "inline_allocations", "region_peak_bytes", "region_max_depth",
              "stack_sample_bytes", "errors"}
    require(set(stats) == fields and all(type(n) is int and n >= 0 for n in stats.values()), detail)
    require(stats["errors"] == int(bool(panic)) and
            stats["inline_allocations"] <= stats["allocations"], detail)
    return stats, proc.stdout


def control(cmd, expected):
    result = command(cmd)
    require(result.returncode != 0 and expected.encode() in result.stderr,
            f"missing {expected}: exit {result.returncode}, stderr {result.stderr[:1000]!r}")


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class Run:
    def __init__(self, args, temp):
        self.args, self.temp = args, temp
        self.cc = [args.cc, "-g", "-fno-builtin", "-fno-omit-frame-pointer",
                   "-DFAST_POOL_SIZE=1048576ULL", "-DFAST_RT_TRACK", *FLAGS[args.sanitizer]]
        self.link = ["-pie"] if args.sanitizer == "memory" else []
        self.checks, self.stats, self.artifacts, self.mix = [], {}, {}, {}

    def check(self, name, action):
        try:
            action()
        except (ValueError, KeyError, OSError, subprocess.SubprocessError) as exc:
            self.checks.append(dict(name=name, status="failed", detail=str(exc)))
            print(f"FAIL {name} {exc}", file=sys.stderr)
            return False
        self.checks.append(dict(name=name, status=PASS))
        return True

    def run_c(self):
        exe = self.temp / "probe"
        if not self.check("build_probe", lambda: build([
                *self.cc, "-O1", *self.link, "-Wall", "-Wextra", "-Werror", HERE / "probe.c", "-o", exe])):
            return
        self.artifacts["probe"] = digest(exe)

        def fixture(case, trap=None):
            data = b"a" * 256 + b"b\r\n" + b"c" * 10000 + b"d" if case == "buffer" else b""
            metrics, _ = measure([exe, case], panic=trap, data=data)
            if case == "exact":
                require((metrics["allocations"], metrics["region_peak_bytes"],
                         metrics["region_max_depth"]) == (4, 25, 2), metrics)
            if case == "depth_max":
                require(metrics["region_max_depth"] == 256, metrics)
            self.stats[case] = metrics

        for case in ("exact", "depth_max", "overlap", "lists", "handles", "buffer"):
            self.check(case, lambda: fixture(case))
        for case, trap in TRAPS.items():
            self.check(case, lambda: fixture(case, trap))
        for case, diagnostic in CONTROLS[self.args.sanitizer].items():
            self.check("control_" + case, lambda: control([exe, case], diagnostic))

        def randomized():
            metrics, data = measure([exe, "random", str(self.args.operations), str(self.args.seed)],
                                    output=None, timeout=1200)
            mix = json.loads(data)
            require(set(mix) == {"enter", "exit", "plain", "inline", "list", "string"} and
                    all(type(n) is int and n >= 0 for n in mix.values()) and
                    sum(mix.values()) == self.args.operations and
                    sum(mix.values()) - mix["enter"] - mix["exit"] == metrics["allocations"], mix)
            self.stats["random"] = metrics
            self.mix = mix

        self.check("random", randomized)

        def invalid_pool(pool):
            proc = command([self.args.cc, f"-DFAST_POOL_SIZE={pool}ULL", "-fsyntax-only",
                            ROOT / "rt/fastrt.c"])
            require(proc.returncode == 1 and b"invalid FAST_POOL_SIZE" in proc.stderr, proc.stderr)

        for pool in (0, 2**63):
            self.check(f"invalid_pool_{pool}", lambda: invalid_pool(pool))

    def run_generated(self):
        rt = self.temp / "fastrt.o"
        if not self.check("build_runtime", lambda: build([
                *self.cc, "-O1", "-c", ROOT / "rt/fastrt.c", "-o", rt])):
            return
        self.artifacts["fastrt.o"] = digest(rt)
        fhs = Path(os.environ.get("FHS", ROOT / "bin/fhs")).resolve()
        if not self.check("compiler_identity", lambda: self.artifacts.update(fhs=digest(fhs))):
            return

        def generate(source, opt):
            path = self.temp / "source.ll"
            path.unlink(missing_ok=True)
            safe = ["--safe"] if source.name == "zero.hs" else []
            build([fhs, opt, *safe, "-S", source, "-o", path])
            return path.read_text(encoding="utf-8")

        def compile_ir(name, ir, opt="-O1"):
            src, exe = self.temp / (name + ".ll"), self.temp / name
            src.write_text(ir, encoding="utf-8")
            build([*self.cc, opt, *self.link, "-Wno-override-module", src, rt, "-o", exe])
            self.artifacts[name] = digest(exe)
            return exe

        def tracked(source, opt):
            return instrument(generate(source, opt), self.args.sanitizer)

        def alloc(name, opt):
            exe = compile_ir(name, tracked(HERE / "alloc.hs", opt), opt)
            metrics, _ = measure([exe], output=b"41\n42\nok!\n")
            require((metrics["allocations"], metrics["inline_allocations"],
                     metrics["region_max_depth"], metrics["region_peak_bytes"]) ==
                    (3, 2, 2, 48), metrics)
            self.stats[name] = metrics

        def odd(name, opt):
            exe = compile_ir(name, tracked(HERE / "odd.hs", opt), opt)
            metrics, _ = measure([exe], output=b"77\n")
            require((metrics["allocations"], metrics["inline_allocations"],
                     metrics["region_peak_bytes"]) == (1, 0, 3), metrics)
            self.stats[name] = metrics

        def regions(name, opt):
            source = ROOT / "tests/ok/regions.hs"
            exe = compile_ir(name, tracked(source, opt), opt)
            metrics, _ = measure([exe], output=source.with_suffix(".out").read_bytes())
            require(metrics["region_max_depth"] == 2 and metrics["region_peak_bytes"] <= 24576,
                    metrics)
            self.stats[name] = metrics

        def zero(name, opt):
            ir = tracked(HERE.parent / "profile/zero.hs", opt)
            # Call the actual exported entry under test, even when main is empty.
            flush = "  call void @fast_rt_flush()"
            require(ir.count(flush) == 1, "unexpected main")
            ir = ir.replace(flush, "  %sample = call i64 @qa_step(i64 1, i64 9)\n"
                            "  call void @fast_rt_print_int(i64 %sample)\n" + flush)
            exe = compile_ir(name, ir, opt)
            metrics, _ = measure([exe], output=b"42\n")
            require(metrics["allocations"] == metrics["region_peak_bytes"] == 0, metrics)
            self.stats[name] = metrics

        for opt in ("-O0", "-O1", "-O2"):
            for test in (alloc, odd, regions, zero):
                name = test.__name__ + opt
                self.check(name, lambda: test(name, opt))

        def reject_drift():
            ir = generate(HERE / "alloc.hs", "-O2")
            for broken in (ir.replace("store ptr %next,", "store ptr %other,"),
                           ir + "  store ptr %next, ptr @fast_rt_cur_ptr\n", instrument(ir)):
                try:
                    instrument(broken)
                except ValueError:
                    continue
                raise ValueError("unchecked cursor mutation")
        self.check("instrumentation_rejects_drift", reject_drift)

        def boundary(name, call, panic):
            ir = tracked(HERE / "alloc.hs", "-O2")
            enter = "  call void @fast_rt_region_enter(i64 128)"
            require(ir.count(enter) == 1, "unexpected region entry")
            ir = ir.replace(enter, enter + "\n  %test = call " + call)
            exe = compile_ir(name, ir)
            metrics, _ = measure([exe], panic=panic)
            require(metrics["allocations"] == 0, metrics)
            self.stats[name] = metrics

        # These synthetic callers exercise the ABI before relying on a size
        # computed by any particular frontend or LLVM layout.
        self.check("llvm_stride", lambda: boundary(
            "llvm_stride", "%fast.list @fh_list_alloc(i64 2, i64 9223372036854775807)", CAPACITY))
        self.check("llvm_negative", lambda: boundary(
            "llvm_negative", "ptr @fh_alloc(i64 -1)", "negative allocation size"))

        def generated_control():
            # A volatile load in generated IR must itself be instrumented.
            # No C function reads from the allocation for this control.
            ir = tracked(HERE / "alloc.hs", "-O2")
            asan = self.args.sanitizer == "address"
            prefix = "  call void @fast_rt_region_exit()\n" if asan else ""
            probe = prefix + """  %probe = load volatile i64, ptr %p
  %probeZero = icmp eq i64 %probe, 0
  br i1 %probeZero, label %say, label %after
say:
  call void @fast_rt_print_int(i64 0)
  br label %after
after:"""
            exe = compile_ir("control_llvm", ir.replace(HOOK, HOOK + "\n" + probe))
            control([exe], ASAN if asan else MSAN)
        if self.args.sanitizer != "none":
            self.check("control_llvm", generated_control)

    def report(self):
        if self.args.c_only:
            self.checks.append(dict(name="generated", status="pending"))
        if self.args.sanitizer == "none":
            self.checks.append(dict(name="sanitizers", status="pending"))
        failed = sum(c["status"] == "failed" for c in self.checks)
        passed = sum(c["status"] == PASS for c in self.checks)
        status = "failed" if failed else PASS if passed and passed == len(self.checks) else "pending"
        return dict(status=status, passed=passed, failed=failed, checks=self.checks,
                    operations=sum(self.mix.values()), operation_types=self.mix, seed=self.args.seed,
                    sanitizer=self.args.sanitizer, flags=self.cc, link_flags=self.link,
                    runtime_opt="-O1", application_opts=["-O0", "-O1", "-O2"],
                    artifacts_sha256=self.artifacts, metrics=self.stats)


def positive(text):
    value = int(text)
    if not 0 < value < 2**64:
        raise argparse.ArgumentTypeError("expected a positive uint64")
    return value


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--operations", type=positive, default=10000)
    parser.add_argument("--seed", type=positive, default=12345)
    parser.add_argument("--cc", default=os.environ.get("CLANG", "clang"))
    parser.add_argument("--c-only", action="store_true")
    parser.add_argument("--report", type=Path, default=ROOT / "build/runtime.json")
    parser.add_argument("--sanitizer", choices=FLAGS, default="address")
    args = parser.parse_args()
    args.report.parent.mkdir(parents=True, exist_ok=True)
    args.report.write_text(json.dumps({"status": "pending"}), encoding="utf-8")
    with tempfile.TemporaryDirectory(prefix="fasths-runtime-") as temp:
        run = Run(args, Path(temp))
        run.run_c()
        if not args.c_only:
            run.run_generated()
        report = run.report()
    args.report.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"Runtime {report['status']}, {report['passed']} passed, {report['failed']} failed, "
          f"{report['operations']} operations")
    return {PASS: 0, "failed": 1, "pending": 2}[report["status"]]


if __name__ == "__main__":
    sys.exit(main())
