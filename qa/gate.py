#!/usr/bin/env python3
"""Produce per-job evidence. Only accept.py can combine a complete release."""
import argparse
import gzip
import hashlib
import os
from pathlib import Path
import platform
import re
import subprocess
import sys
import time

import corpus
import evidence as e

ROOT = Path(__file__).resolve().parents[1]
PY = sys.executable
WIN = os.name == "nt"
# Allow the hosted Intel Mac enough time for all the compiler invocations.
REGRESSION_TIMEOUT = 6000 if (os.environ.get("RUNNER_OS") == "macOS" and os.environ.get("RUNNER_ARCH") == "X64") else 1800
FHS = ROOT / "bin" / ("fhs.exe" if WIN else "fhs")
LEVELS = ("pr", "nightly", "release", "native", "shard", "soak")
CONTROL_SUITES = ("ffi", "profile", "runtime", "semantics", "mutation", "replay", "tests")


def output(cmd):
    return subprocess.check_output(cmd, text=True, timeout=30).strip()


def revision():
    return output(["git", "rev-parse", "HEAD"])


def dirty():
    return bool(output(["git", "status", "--porcelain", "--untracked-files=normal"]))


def result_counts(log):
    summaries = re.findall(r"^Summary: (\d+) passed, (\d+) failed\s*$", log, re.M)
    e.require(len(summaries) == 1, "missing or ambiguous regression summary")
    passed, failed = map(int, summaries[0])
    e.require(passed >= 245 and not failed and "PASS MirCheck self-test" in log
              and len(re.findall("^PASS ", log, re.M)) == passed and not re.search("^FAIL", log, re.M),
              "inconsistent regression totals")
    root = ROOT / "tests"
    labels = [row.replace("\\", "/") for row in log.splitlines() if row.startswith("PASS ")]
    expected = []
    for group in ("ok", "rt"):
        for source in (root / group).iterdir():
            if source.suffix in (".hs", ".lhs"):
                expected.extend(f"PASS {group}/{source.name} (-O{level})" for level in (0, 2))
    for source in (root / "err").glob("*.hs"):
        expected.append("PASS err/" + source.name)
        if source.stem.startswith("parallel_"):
            expected.append("PASS err/" + source.name + " (-O0)")
    for label in expected:
        e.require(labels.count(label) == 1, "missing or duplicate regression: " + label)
    return {"passed": passed, "failed": failed}


def unit_command(suite):
    # Collection tests intentionally print blocked results. Let unittest
    # release buffered diagnostics only on failure, leaving the summary last.
    return [PY, "-m", "unittest", "discover", "-v", "-b", "-s", "qa/" + suite]


class Job:
    def __init__(self, args):
        self.args = args
        self.out = args.out.resolve()
        self.out.mkdir(parents=True, exist_ok=False)
        self.location = self.out / "compiler-validation.json"
        self.report = {
            "kind": "compiler-validation", "schema": 1, "level": args.level, "status": "pending",
            "host": platform.system() + "-" + platform.machine().lower(),
            "source_commit": revision(), "source_dirty": dirty(), "properties": {},
            "input_preconditions": ["trusted clean checkout", "64-bit native target",
                                    "single-owner FastHs runtime outside scoped workers"],
            "trusted_components": {"status": "trusted_assumption",
                                   "files": {f: e.sha(f) for f in e.INPUTS},
                                   "external": ["OS and ABI", "Clang/LLVM", "linker", "Python", "Z3", "GHC oracle",
                                                "sanitizer runtimes", "CI runner and evidence store"]},
            "environment": {k: os.environ.get(k) for k in ("ASAN_OPTIONS", "MSAN_OPTIONS", "TSAN_OPTIONS",
                                                            "UBSAN_OPTIONS", "CLANG", "OPT", "OBJDUMP")},
            "release_certified": False,
        }
        self.save()

    def save(self):
        e.write(self.location, self.report)

    def step(self, name, command, check=None, timeout=1800, env=None):
        row = {"status": "pending", "command": list(map(str, command))}
        self.report["properties"][name] = row
        self.save()
        log = self.out / (name + ".log")
        start = time.monotonic()
        try:
            with log.open("wb") as f:
                proc = subprocess.run(command, env=env, stdin=subprocess.DEVNULL, stdout=f,
                                      stderr=subprocess.STDOUT, timeout=timeout)
            row["exit"] = proc.returncode
            if proc.returncode:
                row["status"] = "pending" if proc.returncode == 2 and (self.out / (name + ".json")).is_file() and \
                    e.read(self.out / (name + ".json")).get("status", "").lower() == "pending" else "failed"
                row["detail"] = log.read_text(errors="replace")[-1400:]
            else:
                if check:
                    row.update(check(log.read_text(errors="replace")) or {})
                row["status"] = e.DYNAMIC
        except FileNotFoundError as exc:
            row.update(status="pending", detail=str(exc))
        except (subprocess.SubprocessError, OSError, KeyError, ValueError, TypeError, IndexError) as exc:
            row.update(status="failed", detail=str(exc))
        row["seconds"] = round(time.monotonic() - start, 3)
        print(name, row["status"], row["seconds"], row.get("detail", "")[-300:], flush=True)
        self.save()
        return row["status"] == e.DYNAMIC

    def json_step(self, name, cmd, check, switch="--report", **options):
        path = self.out / (name + ".json")

        def verify(_):
            data = e.read(path)
            check(data)
            return {key: data[key] for key in ("passed", "failed", "operations", "events", "elapsed_ns",
                    "valid", "negative", "parser", "critical", "detected", "alive2", "z3") if key in data}

        return self.step(name, [PY, *cmd, switch, path], verify, **options)

    def bootstrap(self, _):
        seed = gzip.decompress(Path("bootstrap/fhs.ll.gz").read_bytes())
        e.require(seed == Path("bin/fhs.ll").read_bytes() == Path("build/fhs-stage3.ll").read_bytes(),
                  "bootstrap fixpoint disagreement")
        digest = hashlib.sha256(seed).hexdigest()
        self.report.update(artifact_sha256=e.sha(FHS), seed_ir_sha256=digest,
                           compiler_version=re.match(rb"; Generated by FastHs (\S+)", seed)[1].decode())
        return {"ir_sha256": digest, "runtime_objects": {name: e.sha(ROOT / name) for name in e.OBJECTS}}

    def run(self):
        lvl = self.args.level
        cc = os.environ.get("CLANG", "clang")
        self.report.update(target=output([cc, "-dumpmachine"]), llvm_version=output([cc, "--version"]).splitlines()[0])
        build = (["pwsh", "-NoProfile", "-File", "bootstrap/build.ps1", "-Check"] if WIN else
                 ["make", "-B", "bootstrap-check", "all"])
        if not self.step("bootstrap", build, self.bootstrap):
            return
        compiler = self.report["artifact_sha256"]
        os.environ.update(FHS=str(FHS), FASTHS_DIR=str(ROOT))
        expanded = lvl in ("nightly", "release")
        if lvl not in ("shard", "soak"):
            self.step("regression", [PY, "-u", "tests/run.py"], result_counts,
                      timeout=REGRESSION_TIMEOUT)
            self.json_step("abi", ["qa/abi/check.py"], lambda data: e.abi(data, compiler))
        if lvl == "native":
            return
        if lvl in ("pr", "nightly", "release"):
            for suite in CONTROL_SUITES:
                self.step("unit-" + suite, unit_command(suite), self.check_units)
            self.step("llvm", [os.environ.get("OPT", "opt"), "-passes=verify", "-disable-output", "bin/fhs.ll"])
            self.json_step("parallel", ["qa/runtime/parallel.py"],
                           lambda data: e.parallel(data, compiler))
            self.step("series", [PY, "tests/check_series.py"],
                      lambda log: e.require("240 series checks matched" in log, "incomplete series checks"))
            n = e.EVENTS if expanded else 10000
            for tool, seed in [("address", 12345), ("memory", 67890)]:
                if tool == "memory" and not expanded:
                    continue
                self.json_step(tool, ["qa/runtime/check.py", "--sanitizer", tool, "--operations", str(n),
                                      "--seed", str(seed)], lambda data: e.runtime(data, tool, n, compiler))
            if expanded:
                self.step("kuda-cpu", ["make", "test-kuda"])
                self.step("benchmark", [PY, "bench/run.py"],
                          env=dict(os.environ, RUNS="3", GHC="", BENCH_OUT=str(self.out / "bench.md")))
                self.json_step("mutation", ["qa/mutation/run.py", "--require-z3"] +
                               (["--require-alive2"] if lvl == "release" else []),
                               lambda data: e.mutation(data, compiler, lvl == "release"))
        if lvl not in ("shard",):
            self.check_stream(compiler)
        if lvl in ("pr", "nightly", "shard"):
            count = {"pr": (24, 20, 56), "nightly": (60, 120, 1000)}
            shards, index = (e.SHARDS, self.args.index) if lvl == "shard" else (1, 0)
            totals = e.COUNTS if lvl == "shard" else dict(zip(e.COUNTS, count[lvl]))
            seed = self.args.seed
            cmd = ["qa/semantics/run.py", "--require-ghc", "--seed", str(seed), "--shards", str(shards),
                   "--shard-index", str(index)]
            if lvl == "shard":
                cmd += ["--workers", "3"]
            for k, num in totals.items():
                cmd += ["--" + k, str(num)]
            def validate_campaign(data):
                e.semantics(data, compiler, totals, shards, index, seed)
                corpus.audit(data, seed, totals, shards, index)

            self.json_step("semantics", cmd, validate_campaign, switch="--out", timeout=20000)

    @staticmethod
    def check_units(log):
        matches = re.findall(r"^Ran (\d+) tests? in ", log, re.M)
        e.require(len(matches) == 1 and int(matches[0]) > 0 and log.rstrip().endswith("\nOK")
                  and " ... skipped " not in log, "empty, incomplete or skipped checks")
        return {"passed": int(matches[0]), "failed": 0}

    def check_stream(self, compiler):
        for entry in e.ENTRIES:
            binary = self.out / entry
            self.json_step(entry, ["qa/profile/verify.py", "qa/profile/zero.hs", "-o", binary,
                                  "--entry", entry, "--safe", "--no-alloc", "--bounded",
                                  "--max-stack", "4096", "--max-region", "0"],
                           lambda d: e.application(d, entry, compiler, binary), switch="--emit-verification-report")
        events = 1000000 if self.args.level == "pr" else e.EVENTS
        seconds = {"nightly": 15, "soak": e.SOAK}.get(self.args.level, 0)

        def verify(data):
            e.replay(data, compiler, events, seconds, self.out / "replay-elf")
            e.require(len({e.sha(self.out / k) for k in e.ENTRIES}) == 1, "different application images")
            for key in e.ENTRIES:
                app = e.read(self.out / (key + ".json"))
                e.require(app["llvm_ir_sha256"] == data["llvm_ir_sha256"], "different replay IR")

        self.json_step("replay", ["qa/replay/run.py", "--events", str(events), "--seconds", str(seconds),
                                  "--keep-executable", self.out / "replay-elf"],
                       verify, timeout=seconds + 900)

    def finish(self):
        statuses = {row["status"] for row in self.report["properties"].values()}
        if self.report.get("artifact_sha256") != (e.sha(FHS) if FHS.exists() else None):
            self.report["error"] = "compiler changed during validation"
        objects = self.report["properties"].get("bootstrap", {}).get("runtime_objects", {})
        if any(not (ROOT / name).is_file() or e.sha(ROOT / name) != value
               for name, value in objects.items()):
            self.report["error"] = "linked runtime object changed during verification"
        if self.report["source_commit"] != revision() or dirty() or self.report["source_dirty"]:
            self.report["error"] = "uncommitted inputs or source revision changed during validation"
        if "failed" in statuses or "error" in self.report:
            status = "failed"
        elif not statuses or statuses - e.PASS:
            status = "pending"
        else:
            status = e.DYNAMIC
        self.report["status"] = status
        self.save()
        e.write(self.out / "manifest.json", e.manifest(self.out))
        print(self.location, status, self.report.get("error", ""))
        return {e.DYNAMIC: 0, "failed": 1, "pending": 2}[status]


def main():
    os.chdir(ROOT)
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("level", choices=LEVELS)
    p.add_argument("--out", type=Path, required=True, help="fresh directory")
    p.add_argument("--seed", type=int, default=e.SEED)
    p.add_argument("--index", type=int, default=0)
    args = p.parse_args()
    if not 0 <= args.index < e.SHARDS or (args.level == "shard" and args.seed != e.SEED):
        p.error("invalid shard or release seed")
    job = Job(args)
    try:
        job.run()
    except (OSError, ValueError, subprocess.SubprocessError) as exc:
        job.report["error"] = str(exc)
    return job.finish()


if __name__ == "__main__":
    sys.exit(main())
