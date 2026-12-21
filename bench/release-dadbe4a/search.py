"""Byte searches on two immutable corpus sizes. Compare full stdout and status."""
import argparse
from hashlib import sha256
import json
import os
from pathlib import Path
import random
import shutil
from statistics import median
import subprocess as sp
import tempfile
from time import perf_counter_ns

from measure import check, digest
import grep


def run(size, peer):
    with tempfile.TemporaryDirectory(dir=grep.BUILD) as path:
        work = Path(path)
        files, parts, corpus = grep.corpus(work, "dadbe4a12ef33b0098d1c3939a12079088f193d4", size)
        rows = []
        for source, flags, pat, names, jobs in grep.workloads(files, parts):
            os.sched_setaffinity(0, {2} if jobs == 1 else {2, 3, 4, 5})
            args = grep.arguments(flags, pat, names, jobs)
            cmds = {"FastHs": [grep.FH, *args], "rg": [peer, *grep.BLOOD_MODE, *args]}
            expected = grep.reference(work, flags, pat, names)
            times = {t: [] for t in cmds}
            rng = random.Random(419)
            for i in range(-2, 9):
                order = list(cmds)
                rng.shuffle(order)
                for t in order:
                    start = perf_counter_ns()
                    p = sp.run(cmds[t], cwd=work, input=b"", capture_output=True)
                    ns = perf_counter_ns()-start
                    grep.verify(cmds[t], p, expected)
                    if i >= 0:
                        times[t].append(ns)
            print(size, source, flags, pat, jobs, [round(median(t)/1e6, 4) for t in times.values()],
                  flush=True)
            rows.append(dict(source=source, flags=flags, pattern=pat, jobs=jobs, ns=times,
                             status=expected[0], stdout_sha256=sha256(expected[1]).hexdigest(),
                             bytes=len(expected[1])))
        check(len(rows) == 20, "coverage")
        return dict(input=corpus, rows=rows)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", type=Path, required=True)
    args = ap.parse_args()
    peer = Path(shutil.which("rg"))
    grep.BUILD.mkdir(parents=True, exist_ok=True)
    # Use the static musl recipe in bench/grep.md. This separate -S lane
    # does not certify a final executable via the native gate.
    flags, compiler, link = grep.build("musl")
    with tempfile.TemporaryDirectory(dir=grep.BUILD) as path:
        tests = grep.fixtures(Path(path), {"FastHs": [grep.FH]})
    result = dict(fixtures=tests, flags=flags, compiler=compiler, link=link,
                  FastHs=digest(grep.FH), rg=digest(peer),
                  version=sp.check_output([peer, "--version"], text=True).splitlines()[0])
    for size in [64, 512]:
        result[str(size)] = run(size, peer)
        args.out.write_text(json.dumps(result, indent=2)+"\n")


if __name__ == "__main__":
    main()
