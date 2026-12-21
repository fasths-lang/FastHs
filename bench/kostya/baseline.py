#!/usr/bin/env python3
"""Recompile the old kernels with the pinned, unmodified release in a separate directory."""
import hashlib
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import tempfile

from prepare import REFERENCE, build_fasths
from run import BUILD, ROOT, require, sha

ARCHIVE = Path(__file__).resolve().parent / "results/samples.jsonl"
OLD = BUILD / "primary-bin"
REBUILT = BUILD / "rebuilt-bin"
IDENTITIES = ARCHIVE.with_name("baseline-ir.json")


def canonical_ir(path):
    """Only replace the compiler-generated directory in match failure locations."""
    pattern = (rb'(@\.msg[0-9]+ = private unnamed_addr constant )\[([0-9]+) x i8\] c"'
               rb'(/[^"\n]+)(/lib/[^"\n]+:[0-9]+:[0-9]+: pattern match failure\\00")')

    def message(match):
        # Length includes a single terminating NUL. Reject inconsistent constants.
        require(int(match[2]) == len(match[3]) + len(match[4]) - 3, "bad message length")
        return match[1] + b"<source root>" + match[4]
    return hashlib.sha256(re.sub(pattern, message, path.read_bytes())).hexdigest()


def check_release_ir(path):
    proof = json.loads(path.with_suffix(".json").read_text())
    ir = path.with_suffix(".ll")
    identity = json.loads(IDENTITIES.read_text())[path.name]
    require(sha(ir) == proof["ir_sha256"] and canonical_ir(ir) == identity["canonical_sha256"]
            and proof["native_stack"]["runtime_sources_sha256"] == identity["runtime_sha256"]
            and proof["source_sha256"] == identity["source_sha256"]
            and proof["binary_sha256"] == sha(path) and proof["status"] == "proven"
            and proof["native_stack"]["status"] == "proven"
            and proof["native_stack"]["candidate_sha256"] == sha(path), "release mismatch " + path.name)


def archived():
    with ARCHIVE.open() as stream:
        return json.loads(next(stream))


def main():
    require("microsoft" in os.uname().release.lower(), "use WSL")
    meta = archived()
    BUILD.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=BUILD) as work:
        root = Path(work)
        data = subprocess.check_output(["git", "archive", meta["fasths_commit"],
                                        "Makefile", "src", "lib", "rt", "bootstrap", "tools/verify"], cwd=ROOT)
        subprocess.run(["tar", "-x", "-C", root], input=data, check=True)
        (root / "build").mkdir()
        (root / "build/verify-python").symlink_to(ROOT / "build/verify-python", target_is_directory=True)
        parent = root / "bench/kostya"
        parent.mkdir(parents=True)
        for module in ["Signals"] + [src[0] for src in REFERENCE.values()]:
            shutil.copyfile(ARCHIVE.parents[1] / (module+".hs"), parent / (module+".hs"))
        subprocess.run(["make", "bin/fhs"], cwd=root, check=True)
        build_fasths(root, REFERENCE)
        files = root / "build/kostya/bin"
        for short in REFERENCE:
            name = short + "-hs"
            check_release_ir(files / name)
            same = sha(files / name) == meta["binary_sha256"].get(name)
            print(name, "IR matches", "identical ELF" if same else "rebuilt ELF", sha(files / name))
        if not REBUILT.exists():
            shutil.copytree(files, REBUILT)
        else:
            for short in REFERENCE:
                check_release_ir(REBUILT / (short+"-hs"))


if __name__ == "__main__":
    main()
