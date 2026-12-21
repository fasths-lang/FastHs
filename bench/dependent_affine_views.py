"""Measure independent affine addressing, carried dependencies and nested irregular rows."""
import json
import os

from dependent_tiles import BASELINE
from dependent_zip import build_pair
from verified_pair import ROOT, paired, run, sha

WORK = ROOT / "build/perf-goal/dependent_affine_views"
SOURCE = ROOT / "tests/ok/dependent_affine_views.hs"
DRIVER = """main :: IO ()
main = withRegion 134217728 $ do
  mode <- readInt
  n <- readInt
  let k = if mode == 5 then n*n+n else 2*n+3
      a = make k
      b = make k
      c = make k
  start <- Time.getMonotonicNs
  let out = if mode == 0 then blend 0 n 1 0 1 1 1 2 a b c
            else if mode == 1 then blend 0 n (-1) n (-1) (n+1) (-1) (n+2) a b c
            else if mode == 2 then blend 0 n 0 0 1 0 1 0 a b c
            else if mode == 3 then blend 0 n 2 0 2 2 2 1 a a a
            else if mode == 4 then blend 0 n 1 0 1 0 1 1 a b a
            else wedge n a c
  end <- Time.getMonotonicNs
  printInt (checksum k out)
  printInt (end - start)
"""


def reference(mode, n):
    size = n*n+n if mode == 5 else 2*n+3
    cells = [2*i+3 for i in range(size)]
    if mode == 5:
        for p in range(n):
            for r in range(p+1):
                for i in range(r):
                    cells[p*n+r+i] = 2*(p*n+2*r-i)+3
    else:
        for i in range(n):
            if mode == 0:
                cells[i+2] = 2
            elif mode == 1:
                cells[n+2-i] = 2
            elif mode == 2:
                cells[i] = 2*i
            elif mode == 3:
                cells[2*i+1] = 4
            else:
                cells[i+1] = 2*i+3-cells[i]
    total = sum((i+1)*x for i,x in enumerate(cells))
    return (total+(1 << 63)) % (1 << 64) - (1 << 63)


def main():
    source, images, reports = build_pair(WORK, SOURCE, DRIVER, b"fast.tryAffineInt", 2)
    results = []
    for mode, label in enumerate(("offsets","descending","broadcast","interleaved","carried","wedge")):
        for n in ((127,255) if mode == 5 else (32771,524287)):
            data = f"{mode}\n{n}\n".encode()
            expected = reference(mode,n)

            def sample(index):
                _, out = run(ROOT,[images[index]],data)
                value, ns = map(int,out.split())
                if value != expected or ns <= 0:
                    raise ValueError((images[index],label,n,expected,value,ns))
                return ns/1e6

            timing = paired(f"{label} {n}",11,sample)
            results.append(dict(kernel=label,n=n,checksum=expected,**timing))
    summary = dict(baseline=BASELINE,compiler_sha256=sha(ROOT / "bin/fhs"),source_sha256=sha(source),
                   affinity=sorted(os.sched_getaffinity(0)),artifacts=reports,results=results)
    (WORK / "samples.json").write_text(json.dumps(summary,indent=2)+"\n")


if __name__ == "__main__":
    main()
