"""Time the checked design demo stages in dependency order and check their artifacts."""
import argparse
import json
import os
from pathlib import Path
import runpy
import tempfile
import time

from measure import ROOT, check, digest


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    os.sched_setaffinity(0, {2})
    demo = runpy.run_path(str(ROOT/"examples/design/run.py"))
    entry, invoke = demo["main"], demo["run"]
    stages = ["interface", "test", "delivery", "task", "rewire", "prove", "exposure"]
    times = {k: [] for k in stages}
    files = {}
    with tempfile.TemporaryDirectory(dir=ROOT/"build") as tmp:
        d = Path(tmp)
        entry.__globals__["OUT"] = d
        for block in range(-1, 9):
            pending = list(stages)

            def timed(*argv):
                tag = pending.pop(0)
                t = time.perf_counter_ns()
                invoke(*argv)
                elapsed = time.perf_counter_ns()-t
                if block >= 0:
                    times[tag].append(elapsed)

            entry.__globals__["run"] = timed
            entry()
            check(not pending, "missing design stage")
            for f in d.glob("*.json"):
                obj = json.loads(f.read_bytes())
                check(bool(obj), f.name)
            for name in ["Interface", "Delivery", "Compare", "Exposure"]:
                html = d/(name+".html")
                check(html.stat().st_size > 500, name)
            record = {f.name: f.stat().st_size for f in sorted(d.iterdir()) if f.suffix in (".html", ".json")}
            check(not files or files.keys() == record.keys(), "missing design output")
            files = record
            for f in d.iterdir():
                if f.is_file():
                    f.unlink()
    args.out.write_text(json.dumps(dict(compiler=digest(ROOT/"bin/fhs"), ns=times, final_bytes=files),
                                    indent=2)+"\n")


if __name__ == "__main__":
    main()
