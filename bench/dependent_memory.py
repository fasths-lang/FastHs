"""Measure packed loop interchange and transpose strips with only affine toggled."""
import json
import os
import re

from dependent_tiles import BASELINE
from verified_pair import ROOT, certificate, paired, run, sha

WORK = ROOT / "build/perf-goal/dependent_memory"
SOURCE = ROOT / "tests/ok/dependent_memory.hs"
DRIVER = """main :: IO ()
main = withRegion 134217728 $ do
  mode <- readInt
  m <- readInt
  n <- readInt
  let len = if mode == 0 then m*n else 2*m*n
      a = make len
  start <- Time.getMonotonicNs
  let b = if mode == 0 then sweep m n a else transposeCopy m n a
  end <- Time.getMonotonicNs
  printInt (checksum len b)
  printInt (end - start)
"""


def reference(mode, m, n):
    total = 0
    if mode:
        total = sum((i+1)*(2*i+3) for i in range(m*n))
    for j in range(n):
        for i in range(m):
            p = j*m+i
            if mode:
                total += (m*n+p+1)*(2*(i*n+j)+3)
            else:
                total += (p+1)*(2*p+3+i-j)
    return (total+(1 << 63)) % (1 << 64) - (1 << 63)


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    source = WORK / "Main.hs"
    lib = SOURCE.read_text().split("main ::")[0]
    source.write_text(lib.replace("module Main where", "module Main where\nimport qualified System.Time as Time") + DRIVER)
    images = [WORK / "baseline", WORK / "default"]
    reports, dumps = {}, []
    for image, flags in zip(images, [[BASELINE], []]):
        cmd = ["bin/fhs", "-O2", *flags]
        _, report = run(ROOT, [*cmd, "--json", source, "-o", image])
        reports[image.name] = certificate(json.loads(report), source, image)
        ll = image.with_suffix(".dump.ll")
        _, dump = run(ROOT, [*cmd, "-S", "--dump-mir", source, "-o", ll])
        if sha(ll) != reports[image.name]["ir"]:
            raise ValueError("MIR dump does not match the certified image")
        dumps.append(dict(re.findall(rb"^fn (\w+)([ (].*?^})", dump, re.M | re.S)))
    left, right = dumps
    changed = [name for name in left if left[name] != right.get(name)]
    outer = [name for name in changed if b"alg_permuted:" in right[name]]
    rows = [name for name in changed if b"prim[fast.tryAffineInt]" in right[name]]
    if (left.keys() != right.keys() or len(changed) != 3 or len(outer) != 2 or len(rows) != 1
            or set(outer) & set(rows) or sum(b"alg_width:" in right[name] for name in outer) != 1
            or any(b"alg_permuted:" in fn or b"prim[fast.tryAffineInt]" in fn for fn in left.values())
            or not any(b"call "+rows[0]+b"(" in right[name] and b"alg_width:" in right[name] for name in outer)):
        raise ValueError("expected the in-place and transpose schedules plus the transpose row fallback")

    def measure(mode, m, n):
        expected = reference(mode, m, n)
        data = f"{mode}\n{m}\n{n}\n".encode()

        def sample(index):
            _, out = run(ROOT, [images[index]], data)
            value, ns = map(int, out.split())
            if value != expected or ns < 0:
                raise ValueError((images[index], mode, m, n, expected, value, ns))
            return ns/1e6

        label = "transpose" if mode else "in-place"
        timing = paired(f"{label} {m}x{n}", 11, sample)
        return dict(kernel=label, rows=m, cols=n, checksum=expected, **timing)

    print("                           baseline    default")
    cases = [(0,1024,1024), (0,1025,1023), (1,1024,1024), (1,1025,1023),
             (1,4096,128), (1,4097,128), (1,2048,256), (1,2049,256),
             (1,1024,512), (1,1025,512)]
    summary = dict(baseline=BASELINE, compiler_sha256=sha(ROOT / "bin/fhs"), source_sha256=sha(source),
                   affinity=sorted(os.sched_getaffinity(0)), artifacts=reports,
                   results=[measure(*case) for case in cases])
    (WORK / "samples.json").write_text(json.dumps(summary, indent=2)+"\n")


if __name__ == "__main__":
    main()
