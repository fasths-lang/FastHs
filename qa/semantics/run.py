#!/usr/bin/env python3
"""Differential, type and parser verification. Exit 2 means incomplete evidence."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import asdict, replace
import hashlib
from itertools import islice
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time

from generate import negative, program, smaller, Source, syntax
from model import Action, Expr, interpret, Observation, Program
from render import ghc_compat, render, render_batch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "qa"))
from mir_model import Machine
EXE = ".exe" if os.name == "nt" else ""
GENERATORS = {"valid": program, "negative": negative, "parser": syntax}
OK = "Dynamically tested"
BAD_PHI = """define i32 @bad(i1 %c) {
entry:
  br i1 %c, label %a, label %join
a:
  br label %join
join:
  %x = phi i32 [0, %entry]
  ret i32 %x
}
"""


class Failure(Exception):
    def __init__(self, kind, stage, detail):
        self.kind, self.stage, self.detail = kind, stage, detail
        super().__init__(f"{stage}: {kind}: {detail}")

    @property
    def signature(self):
        return self.kind, self.stage


def observe(cmd, cwd, data, timeout, stage):
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        with subprocess.Popen(cmd, cwd=cwd, stdin=subprocess.PIPE, stdout=out, stderr=err,
                              start_new_session=os.name != "nt",
                              env=dict(os.environ, FASTHS_DIR=str(ROOT))) as proc:
            try:
                proc.communicate(data.encode(), timeout=timeout)
            except subprocess.TimeoutExpired:
                if os.name != "nt":
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                else:
                    proc.kill()
                proc.wait()
                raise Failure("hangs", stage, f"timeout after {timeout} seconds")

        def read(stream):
            if stream.tell() > 2**20:
                raise Failure("output_limit", stage, "over 1 MiB of output")
            stream.seek(0)
            return stream.read().decode("utf-8", errors="replace").replace("\r\n", "\n")

        result = Observation(proc.returncode, read(out), read(err))
        if result.code < 0 or result.code >= 0x80000000:
            raise Failure("crashes", stage, asdict(result))
        return result


def source(case):
    return render(case) if isinstance(case, Program) else case.text


def actions(value):
    if isinstance(value, tuple):
        for x in value:
            yield from actions(x)
    elif isinstance(value, Action):
        yield "io." + value.op
        yield from actions(value.args)
    elif isinstance(value, Expr):
        for x in value.walk():
            yield x.ty + "." + x.op


def check_frontend(kind, case, result):
    if case.diagnostic:
        if result.code == 0:
            raise Failure("invalid_accepted", kind, case.diagnostic)
        if result.code != 1 or case.diagnostic not in result.stderr:
            raise Failure("wrong_diagnostic", kind, asdict(result))
    else:
        count = 2 if case.family in ("record-ok", "class-ok") else 1
        if (result.code or result.stderr or
                not result.stdout.startswith(f"module Main (0 imports, {count} decls)\n")
                or not result.stdout.endswith("  eqn f x = ...\n")):
            raise Failure("parser_mismatch", kind, asdict(result))


def compare(expected, actual, stage):
    if actual != expected:
        raise Failure("mismatches", stage, {"expected": asdict(expected), "observed": asdict(actual)})


def mir_observation(dump, number, stage):
    """Check the same compilation that emitted the native image, including dead arms."""
    try:
        result = Machine(dump, [number]).run()
    except (ValueError, RecursionError) as error:
        raise Failure("mir_rejected", stage, str(error)) from error
    if result["status"] not in ("returned", "trap", "exit"):
        raise Failure("mir_rejected", stage, result)
    return Observation(result["exit_code"], result["stdout"], result["stderr"])


def shared_observations(obs):
    """Exclude precisely the four incompatible nonfinite Rational conversions.

    GHC and FastHs use different representations for infinity, NaN and negative
    zero as Rational. All 36 FastHs outputs still have their own golden check.
    """
    lines = obs.stdout.splitlines(keepends=True)
    if len(lines) != 36:
        raise Failure("mismatches", "upstream-length", asdict(obs))
    return replace(obs, stdout="".join(lines[:27] + lines[31:]))


def reductions(case):
    if isinstance(case, Program):
        yield from smaller(case)
    else:
        # Keep syntax and negative type contexts intact while shrinking literals.
        for match in re.finditer(r"(?<![\w.])-?[1-9][0-9]*\b", case.text):
            yield replace(case, text=case.text[:match.start()] + "0" + case.text[match.end():])


def minimize(case, signature, check, attempts=40):
    """Bounded greedy reduction. Only retain a replay of the same failure stage."""
    while attempts > 0:
        for trial in reductions(case):
            attempts -= 1
            try:
                check(trial)
            except Failure as error:
                if error.signature == signature:
                    case = trial
                    break
            if not attempts:
                return case
        else:
            break
    return case


def dump(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(path.name + ".tmp")
    tmp.write_text(json.dumps(value, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    tmp.replace(path)


def tool(name, defaults):
    override = os.environ.get(name)
    if override:
        return shutil.which(override)
    return next((shutil.which(c) for c in defaults if shutil.which(c)), None)


class Campaign:
    def __init__(self, args, work):
        self.args, self.work = args, work
        self.fhs = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXE))).resolve()
        self.ghc = tool("GHC", ["ghc"])
        self.opt = tool("OPT", ["opt"] + [f"opt-{n}" for n in range(24, 17, -1)])
        self.counters, self.features = Counter(), Counter()
        self.digest = hashlib.sha256()
        self.ghc_digest = hashlib.sha256()
        self.batch_size = args.ghc_batch_size
        self.workers = args.workers
        self.shapes = {"valid": set(), "negative": set()}
        self.start = time.monotonic()
        self.ranges = {name: range(args.shard_index, getattr(args, name), args.shards)
                       for name in GENERATORS}
        self.report = {"status": "Pending", "seed": args.seed, "shards": args.shards,
                       "workers": self.workers,
                       "shard_index": args.shard_index,
                       "requested": {k: len(v) for k, v in self.ranges.items()},
                       "totals": {k: getattr(args, k) for k in GENERATORS},
                       "ghc": {"status": "Pending", "tested": 0, "incompatible": 0,
                               "mode": "batch-native" if self.batch_size else "individual",
                               "batch_size": self.batch_size, "batches": 0,
                               "required": args.require_ghc or bool(self.batch_size)},
                       "failures": [], "mismatches": 0, "crashes": 0, "hangs": 0,
                       "llvm_failures": 0, "valid": 0, "negative": 0, "parser": 0}

    def save(self):
        self.report.update(coverage=dict(self.features), checks=dict(self.counters),
                           distinct_shapes={k: len(v) for k, v in self.shapes.items()},
                           digest=self.digest.hexdigest(), seconds=round(time.monotonic() - self.start, 3))
        if self.report["ghc"]["tested"]:
            self.report["ghc"]["observations_sha256"] = self.ghc_digest.hexdigest()
        dump(self.args.out, self.report)

    def call(self, stage, cmd, data=""):
        return observe(cmd, self.work, data, self.args.timeout, stage)

    def verify(self, path, label):
        return self.call(label, [self.opt, "-passes=verify", "-disable-output", path])

    def prepare(self):
        if not self.fhs.is_file():
            raise FileNotFoundError(f"missing FastHs compiler {self.fhs}")
        self.report["compiler_sha256"] = hashlib.sha256(self.fhs.read_bytes()).hexdigest()
        if not self.ranges["valid"]:
            return
        if self.report["ghc"]["required"] and not self.ghc:
            raise FileNotFoundError("GHC required but unavailable (set GHC)")
        if not self.opt:
            raise FileNotFoundError("missing LLVM opt (set OPT)")
        result = self.call("opt-version", [self.opt, "--version"])
        if result.code or "LLVM" not in result.stdout:
            raise Failure("tool_error", "opt-version", asdict(result))
        self.report["llvm"] = result.stdout.splitlines()[0]
        ir = self.work / "control.ll"
        ir.write_text(BAD_PHI, encoding="utf-8")
        result = self.verify(ir, "llvm-control")
        if result.code != 1 or "PHINode" not in result.stderr:
            raise Failure("tool_error", "llvm-control", asdict(result))
        self.counters["llvm_invalid_control"] += 1
        if self.ghc:
            version = self.call("ghc-version", [self.ghc, "--numeric-version"])
            if version.code or not re.fullmatch(r"\d+(\.\d+)+", version.stdout.strip()):
                raise Failure("tool_error", "ghc-version", asdict(version))
            self.report["ghc"]["version"] = version.stdout.strip()

    def compile_batch(self, members, trial=False):
        prefix = "Reduced" if trial else "Oracle"
        hs = self.work / (prefix + ".hs")
        app = self.work / (prefix + EXE)
        app.unlink(missing_ok=True)
        hs.write_text(render_batch(members), encoding="utf-8")
        result = self.call("ghc-build", [self.ghc, "-ignore-dot-ghci", "-v0", "-j1", "-O0",
                                          "-fforce-recomp", hs, "-o", app])
        if result != Observation(0, "", "") or not app.is_file():
            raise Failure("tool_error", "ghc-build", asdict(result))
        # An unknown selector must never accidentally execute a real test.
        control = self.call("ghc-selector", [app, "-1"])
        if control != Observation(73, "", ""):
            raise Failure("tool_error", "ghc-selector", asdict(control))
        if not trial:
            self.report["ghc"]["batches"] += 1
        return app

    def cases(self, kind, indices):
        if kind != "valid" or not self.batch_size:
            for index in indices:
                yield index, GENERATORS[kind](self.args.seed, index), None
            return
        for start in range(0, len(indices), self.batch_size):
            group = [(i, program(self.args.seed, i)) for i in indices[start:start + self.batch_size]]
            compatible = [(i, c) for i, c in group if c.family != "strict-trap"]
            app = None
            if compatible:
                try:
                    app = self.compile_batch(compatible)
                except (Failure, OSError):
                    folder = self.args.out.parent / (self.args.out.stem + ".failures") / f"batch-{group[0][0]}"
                    dump(folder / "inputs.json", {i: c.stdin for i, c in compatible})
                    (folder / "Oracle.hs").write_text(render_batch(compatible), encoding="utf-8")
                    raise
            for index, case in group:
                yield index, case, app

    def check(self, kind, case, ghc_cmd=None):
        src = self.work / "Main.hs"
        src.write_text(source(case), encoding="utf-8")
        if kind in ("negative", "parser"):
            flag = "-S" if kind == "negative" else "--dump-ast"
            ll = self.work / "negative.ll"
            ll.unlink(missing_ok=True)
            result = self.call(kind, [self.fhs, flag, src, "-o", ll])
            check_frontend(kind, case, result)
            if ll.exists():
                raise Failure("unexpected_ir", kind, "frontend-only check emitted LLVM IR")
            return
        if kind == "upstream":
            expected = Observation(0, (ROOT / "tests/ok/ghc_compat.out").read_text(encoding="utf-8"), "")
            data = ""
        else:
            expected, data = interpret(case), case.stdin
        for opt in ("-O0", "-O1", "-O2"):
            app = self.work / ("candidate" + EXE)
            ll = self.work / "candidate.ll"
            for path in (app, ll):
                path.unlink(missing_ok=True)
            limits = ["--recursion-limit=1024"] if kind == "upstream" else []
            dump = ["--dump-mir"] if kind == "valid" else []
            result = self.call("compiler" + opt, [self.fhs, opt, *limits, *dump, src, "-o", app])
            if ll.is_file():
                ir = self.verify(ll, "llvm" + opt)
                if ir.code:
                    raise Failure("llvm_failures", "llvm" + opt, asdict(ir))
            if result.code or not app.is_file() or not ll.is_file():
                raise Failure("compiler_rejected", "compiler" + opt, asdict(result))
            if kind == "valid":
                (self.work / "candidate.mir").write_text(result.stdout, encoding="utf-8")
                compare(expected, mir_observation(result.stdout, case.number, "mir"+opt), "mir"+opt)
            compare(expected, self.call("native" + opt, [app], data), "native" + opt)
        if kind == "upstream" and self.ghc:
            hs = self.work / "Shared.hs"
            hs.write_text(ghc_compat(case.text), encoding="utf-8")
            cmd = [self.ghc, "-ignore-dot-ghci", "-v0", "-Wno-deprecated-flags",
                   "-Wno-overlapping-patterns", hs, "-e", "main"]
            actual = self.call("ghc-upstream", cmd)
            compare(shared_observations(expected), shared_observations(actual), "ghc-upstream")
            self.counters["ghc_upstream_lines"] += len(shared_observations(actual).stdout.splitlines())
            self.report["ghc"]["excluded_upstream"] = "Lines 28–31: nonfinite and signed-zero Rational"
        if kind == "valid" and case.family != "strict-trap" and self.ghc:
            if self.batch_size:
                if ghc_cmd is None:
                    # During reduction the AST changes on each trial.
                    ghc_cmd = [self.compile_batch([(0, case)], trial=True), "0"]
            else:
                hs = self.work / "Compatible.hs"
                hs.write_text(render(case, ghc=True), encoding="utf-8")
                ghc_cmd = [self.ghc, "-ignore-dot-ghci", "-v0", hs, "-e", "main"]
            actual = self.call("ghc", ghc_cmd, data)
            compare(expected, actual, "ghc")
            return actual

    def preserve(self, kind, index, case, failure):
        folder = self.args.out.parent / (self.args.out.stem + ".failures") / f"{kind}-{index}"
        folder.mkdir(parents=True, exist_ok=True)
        item = {"kind": kind, "index": index, "family": case.family,
                "reason": failure.kind, "stage": failure.stage, "detail": failure.detail,
                "artifacts": str(folder)}
        self.report["failures"].append(item)
        self.report[failure.kind] = self.report.get(failure.kind, 0) + 1
        self.report["status"] = "Failed"
        self.save()

        def store_case(name, value):
            (folder / (name + ".hs")).write_text(source(value), encoding="utf-8")
            dump(folder / (name + ".json"), asdict(value))
            if isinstance(value, Program):
                (folder / (name + ".in")).write_text(value.stdin, encoding="utf-8")
                dump(folder / (name + ".expected.json"), asdict(interpret(value)))
                if value.family != "strict-trap":
                    (folder / (name + ".ghc.hs")).write_text(render(value, ghc=True), encoding="utf-8")

        store_case("original", case)
        if (self.batch_size and kind == "valid" and case.family != "strict-trap"
                and (self.work / "Oracle.hs").exists()):
            shutil.copyfile(self.work / "Oracle.hs", folder / "Oracle.hs")
        if kind != "upstream":
            budget = 2 if failure.kind == "hangs" else 40
            reduced = minimize(case, failure.signature, lambda x: self.check(kind, x), budget)
            store_case("reduced", reduced)

    def execute(self, kind, index, case, batch_app=None):
        if self.batch_size and kind == "valid" and case.family != "strict-trap":
            if not batch_app:
                raise Failure("tool_error", "ghc-build", "missing batch executable")
            return self.check(kind, case, [batch_app, str(index)])
        return self.check(kind, case)

    def run_case(self, kind, index, case, batch_app=None):
        try:
            actual = self.execute(kind, index, case, batch_app)
        except Failure as error:
            self.preserve(kind, index, case, error)
            raise
        self.record(kind, index, case, actual)

    def record(self, kind, index, case, actual):
        self.digest.update(f"{kind}/{index}/".encode())
        text = source(case)
        self.digest.update(hashlib.sha256(text.encode()).digest())
        if kind in self.shapes:
            shape = re.sub(r"(?<![\w.])-?[0-9]+\b", "N", text)
            self.shapes[kind].add(hashlib.sha256(shape.encode()).digest())
        self.features[kind + "." + case.family] += 1
        if kind in ("valid", "upstream"):
            self.counters["llvm_verified"] += 3
            for level in ("O0", "O1", "O2"):
                self.counters[level] += 1
        if kind == "valid":
            self.counters["mir_checked"] += 3
            self.digest.update(case.stdin.encode())
            self.features.update(set(actions(case.body)))
            if case.number in (-(1 << 63), -1, 0, 1, (1 << 63) - 1):
                self.features["input." + str(case.number)] += 1
            if case.family == "strict-trap":
                self.report["ghc"]["incompatible"] += 1
            elif self.ghc:
                if not isinstance(actual, Observation):
                    raise Failure("tool_error", "ghc", "missing observation")
                record = [index, case.stdin, actual.code, actual.stdout, actual.stderr]
                self.ghc_digest.update((json.dumps(record) + "\n").encode())
                self.report["ghc"]["tested"] += 1
        if kind == "upstream":
            self.counters["upstream_derived"] += 1
        else:
            self.report[kind] += 1

    def groups(self, kind, indices):
        # Never advance into the next native GHC batch while its predecessor's
        # binary is executing. There is at most one pending case per workspace.
        width = self.batch_size if kind == "valid" and self.batch_size else max(1, len(indices))
        for start in range(0, len(indices), width):
            cases = self.cases(kind, indices[start:start + width])
            while group := list(islice(cases, self.workers)):
                yield group

    def run_generated(self):
        if self.workers == 1:
            for kind, indices in self.ranges.items():
                for offset, (index, case, app) in enumerate(self.cases(kind, indices), 1):
                    self.run_case(kind, index, case, app)
                    if offset % 256 == 0:
                        self.save()
                self.save()
            return

        workers = []
        for n in range(self.workers):
            directory = self.work / f"worker-{n}"
            directory.mkdir()
            worker = Campaign(self.args, directory)
            worker.fhs, worker.ghc, worker.opt = self.fhs, self.ghc, self.opt
            workers.append(worker)
        with ThreadPoolExecutor(max_workers=self.workers) as pool:
            for kind, indices in self.ranges.items():
                for group in self.groups(kind, indices):
                    futures = [pool.submit(worker.execute, kind, *entry)
                               for worker, entry in zip(workers, group)]
                    # Only this thread changes evidence. Commit observations in
                    # source order even when processes finish out of order.
                    errors = []
                    for (index, case, _), future in zip(group, futures):
                        if errors and future.cancelled():
                            continue
                        try:
                            actual = future.result()
                        except (Failure, OSError) as error:
                            errors.append((index, case, error))
                            for sibling in futures:
                                sibling.cancel()
                        else:
                            if not errors:
                                self.record(kind, index, case, actual)
                                if self.report[kind] % 256 == 0:
                                    self.save()
                    if errors:
                        # Only a successful prefix earns credit. Retain every
                        # confirmed defect from siblings already in flight.
                        for index, case, error in errors:
                            if isinstance(error, Failure):
                                self.preserve(kind, index, case, error)
                        raise errors[0][2]
                self.save()

    def run(self):
        self.save()
        try:
            self.prepare()
            if self.ranges["valid"] and self.args.shard_index == 0:
                compat = ROOT / "tests/ok/ghc_compat.hs"
                self.run_case("upstream", 0, Source("ghc_compat", compat.read_text(encoding="utf-8")))
            self.run_generated()
            if hashlib.sha256(self.fhs.read_bytes()).hexdigest() != self.report["compiler_sha256"]:
                raise Failure("compiler_changed", "provenance", "compiler changed during verification")
            ghc = self.report["ghc"]
            if ghc["tested"]:
                ghc["status"] = OK
            if ghc["required"] and (not ghc["tested"] or
                                    self.report["valid"] != ghc["tested"] + ghc["incompatible"]):
                self.report["reason"] = "no complete compatible GHC comparison on this shard"
                return 2
            self.report["status"] = OK
            return 0
        except Failure as failure:
            if not self.report["failures"]:
                self.report[failure.kind] = self.report.get(failure.kind, 0) + 1
                self.report["failures"].append({"stage": failure.stage, "reason": failure.kind,
                                                "detail": failure.detail})
            self.report["status"] = "Failed"
            return 1
        except OSError as error:
            self.report["reason"] = str(error)
            return 1 if self.report["status"] == "Failed" else 2
        finally:
            self.save()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, default=419)
    parser.add_argument("--valid", type=int, default=12)
    parser.add_argument("--negative", type=int, default=10)
    parser.add_argument("--parser", type=int, default=24)
    parser.add_argument("--shards", type=int, default=1)
    parser.add_argument("--shard-index", type=int, default=0)
    parser.add_argument("--workers", type=int, choices=range(1, 5), default=1,
                        help="bounded concurrent case checks, each with an isolated workspace")
    parser.add_argument("--timeout", type=int, default=30)
    parser.add_argument("--out", type=Path, default=ROOT / "build/qa/semantics.json")
    parser.add_argument("--require-ghc", action="store_true")
    parser.add_argument("--ghc-batch-size", type=int, default=0,
                        help="native GHC cases per build (2..128, 0 keeps individual checks)")
    args = parser.parse_args()
    if args.ghc_batch_size and not 2 <= args.ghc_batch_size <= 128:
        parser.error("expected batch size 0 or 2..128")
    totals = [getattr(args, k) for k in GENERATORS]
    if (min(totals) < 0 or args.timeout <= 0 or not 0 <= args.shard_index < args.shards
            or args.shard_index >= max(totals)):
        parser.error("expected nonnegative counts, positive timeout and a nonempty valid shard")
    with tempfile.TemporaryDirectory() as work:
        runner = Campaign(args, Path(work))
        status = runner.run()
        print(json.dumps(runner.report, sort_keys=True))
        return status


if __name__ == "__main__":
    sys.exit(main())
