"""Measure guarded integer loops and the overlapping scalar fallback on Linux."""
import json
import os
import re

from dependent_tiles import BASELINE
from verified_pair import ROOT, certificate, paired, run, sha

WORK = ROOT / "build/perf-goal/dependent_zip"
SOURCE = ROOT / "tests/ok/dependent_zip.hs"
DRIVER = """main :: IO ()
main = withRegion 134217728 $ do
  mode <- readInt
  pitch <- readInt
  rows <- readInt
  let n = pitch*rows
      a = make (n+1)
      b = make n
      c = make n
      src = primListSlice a 0 n
      dst = primListSlice a 1 n
  start <- Time.getMonotonicNs
  let result = if mode == 0 then plus 1 n src b
               else if mode == 1 then combine 1 n src b c
               else if mode == 2 then triangle pitch rows src b
               else copy n src dst
  end <- Time.getMonotonicNs
  printInt (checksum n result)
  printInt (end - start)
"""


def reference(mode, pitch, rows):
    total = 0
    for i in range(pitch*rows):
        value = i*2+3
        if mode == 0 and i:
            value *= 2
        elif mode == 1 and i:
            value *= value
        elif mode == 2 and i % pitch < i // pitch:
            value = 0
        elif mode == 3:
            # The source cell is the previous iteration's destination.
            value = 3
        total += (i+1)*value
    return (total+(1 << 63)) % (1 << 64) - (1 << 63)


def build_pair(work, fixture, driver, primitive, count):
    work.mkdir(parents=True, exist_ok=True)
    source = work / "Main.hs"
    lib = fixture.read_text().split("main ::")[0]
    source.write_text(lib.replace("module Main where", "module Main where\nimport qualified System.Time as Time") + driver)
    images = [work / "baseline", work / "default"]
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
    if (left.keys() != right.keys() or len(changed) != count
            or any(primitive in left[name] or right[name].count(primitive) != 1 for name in changed)):
        raise ValueError(f"expected {count} {primitive!r} loops and no unrelated changes")
    return source, images, reports


def main():
    source, images, reports = build_pair(WORK, SOURCE, DRIVER, b"fast.tryZipInt", 4)

    def measure(mode, label, pitch, rows):
        expected = reference(mode,pitch,rows)
        data = f"{mode}\n{pitch}\n{rows}\n".encode()

        def sample(index):
            _, out = run(ROOT, [images[index]], data)
            value, ns = map(int, out.split())
            if value != expected or ns <= 0:
                raise ValueError((images[index], label, pitch, rows, expected, value, ns))
            return ns/1e6

        timing = paired(f"{label} {pitch}x{rows}", 15, sample)
        return dict(kernel=label, pitch=pitch, rows=rows, checksum=expected, **timing)

    print("                           baseline    default")
    cases = [(0,"add",256,256), (1,"multiply",256,256), (2,"triangle",256,256),
             (0,"add",1025,1023), (1,"multiply",1025,1023), (2,"triangle",1025,1023),
             (3,"overlap",1025,1023)]
    summary = dict(baseline=BASELINE, compiler_sha256=sha(ROOT / "bin/fhs"), source_sha256=sha(source),
                   affinity=sorted(os.sched_getaffinity(0)), artifacts=reports,
                   results=[measure(*case) for case in cases])
    (WORK / "samples.json").write_text(json.dumps(summary, indent=2)+"\n")


if __name__ == "__main__":
    main()
