"""Record the system-libc build decisions independently of static musl timings."""
import argparse
import json
import os
from pathlib import Path
import subprocess as sp
import tempfile

from measure import ROOT, check, digest
import grep


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--parent", type=Path)
    args = ap.parse_args()
    rows = []
    commands = [("candidate", ROOT, ["-O2", "-march=x86-64-v3"]),
                ("candidate", ROOT, ["-O2", "-march=x86-64"]),
                ("candidate", ROOT, ["-O2", "-march=x86-64-v3", "--recursion-limit=4096"]),
                ("candidate", ROOT, ["-O0", "-march=x86-64-v3", "--recursion-limit=8192"]),
                ("candidate", ROOT, ["-O0", "-march=x86-64-v3", "--recursion-limit=6000"])]
    if args.parent:
        commands.append(("parent", args.parent.resolve(), commands[0][2]))
    for label, tree, flags in commands:
        with tempfile.TemporaryDirectory(dir=ROOT/"build") as tmp:
            exe = Path(tmp)/"program"
            p = sp.run([tree/"bin/fhs", *flags, "-ibench/fasths", "--json", "bench/fasths/grep.hs",
                        "-o", exe], cwd=tree, env=dict(os.environ, FASTHS_DIR="."), capture_output=True)
            result = json.loads(p.stdout)
            row = dict(tree=label, flags=flags, code=p.returncode, status=result["status"],
                       ir=result["ir_sha256"], written=exe.exists())
            check(row["written"] == result["binary_written"], row)
            if p.returncode:
                check(p.returncode == 2 and not exe.exists(), row)
                row["reason"] = result["reason"]
            else:
                check(row["status"] == "proven" and digest(exe) == result["binary_sha256"], row)
                row["stack_bytes"] = result["native_stack"]["entries"]["fast_main"]["bytes"]
                try:
                    row["fixtures"] = grep.fixtures(Path(tmp), {"verified": [exe]})
                except RuntimeError as e:
                    if "recursion limit exceeded" not in str(e):
                        raise
                    row["runtime"] = "recursion limit exceeded during fixtures"
            print(row, flush=True)
            rows.append(row)
    args.out.write_text(json.dumps(rows, indent=2)+"\n")


if __name__ == "__main__":
    main()
