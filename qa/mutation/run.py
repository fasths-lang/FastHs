"""Build isolated FastHs verifier/lowering probes. A crash is never a kill."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
from tempfile import TemporaryDirectory

from mutants import CRITICAL

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def execute(work, cmd, timeout=90):
    return subprocess.run(cmd, cwd=work, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          text=True, errors="replace", timeout=timeout)


def controls_passed(proc):
    summary = re.fullmatch(r"mircheck selftest: ([1-9][0-9]*)/\1 rejected as expected\n"
                           r"mutation controls passed\n", proc.stdout)
    return proc.returncode == 0 and not proc.stderr and summary is not None and int(summary[1]) >= 20


def classify(proc, mutant):
    if controls_passed(proc):
        return "survived"
    if proc.returncode == 1 and proc.stderr.strip() == "error: " + mutant.witness:
        return "detected"
    return "invalid"


def probe(work, mutant=None):
    result = {"name": mutant.name if mutant else "control", "status": "invalid"}
    try:
        with TemporaryDirectory(dir=work) as tmp:
            case = Path(tmp)
            shutil.copytree(work / "src", case / "src")
            shutil.copyfile(work / "Probe.hs", case / "Probe.hs")
            if mutant:
                path = case / "src/Fhs" / mutant.module
                result.update(module=mutant.module, original_sha256=digest(path))
                path.write_text(mutant.apply(path.read_text(encoding="utf-8")), encoding="utf-8")
                result["mutation_sha256"] = digest(path)
            binary = case / ("probe" + EXT)
            compiler = execute(case, [FHS, "-O0", "--recursion-limit=256", "-isrc", "Probe.hs", "-o", binary.name])
            if compiler.returncode:
                result.update(stage="compile", exit_code=compiler.returncode,
                              detail=(compiler.stderr + compiler.stdout)[-2000:])
                return result
            result["artifact_sha256"] = digest(binary)
            proc = execute(case, [binary], timeout=10)
            if mutant:
                result["status"] = classify(proc, mutant)
            elif controls_passed(proc):
                result["status"] = "dynamically_tested"
            result.update(stage="execute", exit_code=proc.returncode,
                          detail=(proc.stderr + proc.stdout).strip()[-2000:])
    except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
        result["detail"] = str(exc)
    return result


def campaign(work):
    shutil.copytree(ROOT / "src/Fhs", work / "src/Fhs")
    shutil.copyfile(HERE / "Probe.hs", work / "Probe.hs")
    control = probe(work)
    results = []
    for mutant in CRITICAL:
        if control["status"] != "dynamically_tested":
            result = {"name": mutant.name, "status": "pending"}
        else:
            result = probe(work, mutant)
        results.append(result)
        print(mutant.name, result["status"], flush=True)
    counts = {key: sum(r["status"] == key for r in results)
              for key in ("detected", "invalid", "survived", "pending")}
    return {"critical": len(CRITICAL), **counts, "control": control, "mutants": results,
            "probe_sha256": digest(work / "Probe.hs")}


def status(report):
    if (not report["critical"] or report["control"]["status"] != "dynamically_tested"
            or report["detected"] != report["critical"]):
        return "failed"
    if any(report[t]["status"] == "failed" for t in ("alive2", "z3")):
        return "failed"
    if any(report[t]["status"] != "formally_proven" for t in report["required_provers"]):
        return "pending"
    return "dynamically_tested"


def require_unchanged(report):
    if digest(FHS) != report["compiler_sha256"]:
        raise ValueError("compiler changed during mutation campaign")
    for item in report["mutants"]:
        if "original_sha256" in item:
            path = ROOT / "src/Fhs" / item["module"]
            if digest(path) != item["original_sha256"]:
                raise ValueError(f"{item['module']} changed during mutation campaign")


def main():
    from translation import verify
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", type=Path, default=ROOT / "build/qa/mutation.json")
    parser.add_argument("--require-alive2", action="store_true")
    parser.add_argument("--require-z3", action="store_true")
    args = parser.parse_args()
    required = [t for t in ("alive2", "z3") if getattr(args, "require_" + t)]
    args.report.parent.mkdir(parents=True, exist_ok=True)
    report = {"kind": "critical-mutations", "required_provers": required, "status": "pending"}
    args.report.write_text(json.dumps(report), encoding="utf-8")
    try:
        with TemporaryDirectory() as tmp:
            work = Path(tmp)
            report["compiler_sha256"] = digest(FHS)
            report.update(campaign(work))
            report.update(verify(work, FHS, execute))
            require_unchanged(report)
            report["status"] = status(report)
    except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
        report.update(status="failed", error=str(exc))
    args.report.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(args.report, report["status"])
    return {"dynamically_tested": 0, "failed": 1, "pending": 2}[report["status"]]


if __name__ == "__main__":
    raise SystemExit(main())
