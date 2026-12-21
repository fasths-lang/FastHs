"""Check arbitrary UTF-8 bytes and JSON masks, then time complete parser clients."""
import argparse
import json
import os
from pathlib import Path
import random
import runpy
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/parsers"
BASE = "1bade48b49e2d17deae2e37a4949c5ac53f60c23"


def build(name, src, root=ROOT, flags=()):
    exe = WORK / name
    subprocess.run([ROOT / "bin/fhs", "-O2", *flags, ROOT / "bench/fasths" / src, "-o", exe],
                   check=True, env=dict(os.environ, FASTHS_DIR=str(root)))
    return exe


def oracle(s):
    try:
        s.decode("utf-8")
        yield 1
    except UnicodeDecodeError:
        yield 0
    # Match the existing permissive strToChars contract independently.
    # Invalid sequences consume their first byte, surrogate code points
    # round-trip through strToChars but are rejected by validUTF8.
    i = h = 0
    while i < len(s):
        b = s[i]
        n = 2 if 194 <= b < 224 else 3 if 224 <= b < 240 else 4 if 240 <= b <= 244 else 1
        if n == 1:
            code = b
        else:
            try:
                code = ord(s[i:i+n].decode("utf-8", "surrogatepass"))
            except UnicodeDecodeError:
                code, n = b, 1
        h = (h * 31 + code) & ((1 << 64) - 1)
        i += n
    yield h if h < (1 << 63) else h - (1 << 64)
    quote = escape = False
    for j in range(0, len(s), 32):
        mask = 0
        for i, c in enumerate(s[j:j+32]):
            if escape:
                escape = False
            elif c == 34:
                quote = not quote
            elif quote and c == 92:
                escape = True
            elif not quote and c in b"{}[],:":
                mask |= 1 << i
        yield mask


def sanitized(exe):
    instrument = runpy.run_path(str(ROOT / "qa/runtime/instrument.py"))["instrument"]
    ir = exe.with_suffix(".ll").read_text()
    path = exe.with_suffix(".asan.ll")
    path.write_text(instrument(ir, "address"))
    app = exe.with_suffix(".asan")
    subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-fno-builtin", "-Wno-override-module",
                    "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
                    "-DFAST_POOL_SIZE=268435456", "-DFAST_RT_TRACK", "-DFAST_RT_ASAN",
                    path, ROOT / "rt/fastrt.c", "-o", app], check=True)
    return app


def differential(rng, sanitize):
    records = [bytes([i, j]) for i in range(256) for j in range(256)]
    for n in range(66):
        for seq in (b"\xc0\x80", b"\xc1\xbf", b"\xe0\x9f\xbf", b"\xed\xa0\x80",
                    b"\xf0\x8f\xbf\xbf", b"\xf4\x90\x80\x80", b"\xf5\x80\x80\x80",
                    b"\xf8", b"\x80", b"\xc2\x80", b"\xe0\xa0\x80", b"\xed\x9f\xbf",
                    b"\xf4\x8f\xbf\xbf", b"\xf0\x90\x80\x80"):
            records += [b"x"*n + seq, b"x"*n + seq + b":"*35]
        for k in range(5):
            records.append(b'"' + b"a"*n + b"\\"*k + b'",:],[{":' + b" " * 64)
    for _ in range(5000):
        size = rng.randrange(1, 255)
        records += [rng.randbytes(size), bytes(rng.choices(b'{}[],:\\\\"abc ', k=size)),
                    "".join(rng.choices("文\\λ😀,a\"[]", k=size//4)).encode()]
    for text in ["λ", "中", "😀", "λ中文a😀"]:
        encoded = text.encode() * 16
        for off in range(8):
            for bad in [b"", b"\\xff", b"\\xed\\xa0\\x80", b"\\x80"]:
                records.append(b"_" * off + encoded[:19] + bad + encoded[19:])
    records += [b"a"*i for i in range(127, 256)]
    records += [b""]
    path = WORK / "check.bin"
    path.write_bytes(b"".join(bytes([len(s)]) + s for s in records))
    for flags, name in [((), "check"), (("--mir-passes=all",), "check-all")]:
        exe = build(name, "byte_checks.hs", flags=flags)
        if sanitize:
            exe = sanitized(exe)
        auto = subprocess.check_output([exe, path], timeout=30)
        base = subprocess.check_output([exe, path], timeout=30, env=dict(os.environ, FASTHS_HW="off"))
        if base != auto:
            raise ValueError("automatic and baseline byte operations disagree")
        actual = iter(map(int, auto.split()))
        for s in records:
            expected = list(oracle(s))
            got = [next(actual, None) for _ in expected]
            if expected != got:
                raise ValueError((s, expected, got))
        if next(actual, None) is not None:
            raise ValueError("extra output")
        print(name, len(records), "UTF-8 and JSON mask records OK", flush=True)


def measure(legacy, new, rng, runs):
    csv = b'alpha,beta,"a,b","x""y","two\nlines",last\r\n' * 2048
    rows = ["a"*124 + '\\"[]'] * 1024
    encoded = json.dumps(rows, separators=(",", ":")).encode()
    mixed = "中abc😀".encode() + b"r" * 127
    tests = [
        ("CSV", csv, 2048 * (5+4+3+3+9+4), 8, "csv", "csv-str"),
        ("JSON", encoded, sum(map(len, rows)), 8, "json", "json-str"),
        ("structure", encoded, len(rows)+1, 80, "scan", "scan-mask"),
        ("ascii256", b"a"*256, 256, 65536, "chars", None),
        ("ascii4096", b"a"*4096, 4096, 4096, "chars", None),
        ("ascii16384", b"a"*16384, 16384, 1024, "chars", None),
        ("ascii", b"a"*524288, 524288, 32, "chars", None),
        ("mixed", mixed*4096, 132*4096, 32, "chars", None),
        ("latin", "λ".encode()*196608, 196608, 32, "chars", None),
        ("emoji", "😀".encode()*98304, 98304, 32, "chars", None),
        ("CJK", "中文".encode()*65536, 131072, 32, "chars", None),
    ]
    results = {}
    for key, data, expected, repeat, normal, fast in tests:
        path = WORK / (key + ".input")
        path.write_bytes(data)
        cases = {"base": (legacy, normal), "new": (new, normal)}
        if key.startswith("ascii"):
            cases["baseline"] = (new, normal)
        if fast:
            cases["direct"] = (new, fast)
        samples = {k: [] for k in cases}
        for i in range(runs+1):
            order = list(cases)
            rng.shuffle(order)
            for k in order:
                exe, mode = cases[k]
                env = os.environ.copy()
                if k == "baseline":
                    env["FASTHS_SIMD"] = "baseline"
                start = time.perf_counter_ns()
                out = subprocess.check_output([exe, mode, path], input=f"{repeat}\n".encode(), timeout=60, env=env)
                elapsed = (time.perf_counter_ns() - start) / 1e6
                if int(out) != expected * repeat:
                    raise ValueError((key, k, expected * repeat, out))
                if i:
                    samples[k].append(elapsed)
        results[key] = dict(bytes=len(data), repeat=repeat, ms=samples)
        print(key, len(data), repeat,
              " ".join(f"{k} {statistics.median(v):.4f}ms" for k, v in samples.items()), flush=True)
    (WORK / "samples.json").write_text(json.dumps(results, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=7)
    parser.add_argument("--sanitize", action="store_true")
    args = parser.parse_args()
    WORK.mkdir(parents=True, exist_ok=True)
    rng = random.Random(419)
    differential(rng, args.sanitize)
    if args.sanitize:
        exe = sanitized(build("slices", ROOT / "tests/ok/slice_parsers.hs"))
        if subprocess.check_output([exe]) != (ROOT / "tests/ok/slice_parsers.out").read_bytes():
            raise ValueError("slice parser output mismatch")
        raise SystemExit(0)
    with tempfile.TemporaryDirectory(dir=WORK) as temp:
        archive = subprocess.check_output(["git", "archive", BASE, "lib", "rt"], cwd=ROOT)
        subprocess.run(["tar", "-x", "-C", temp], input=archive, check=True)
        old = build("legacy", "parse.hs", temp, ["-DLEGACY"])
        measure(old, build("current", "parse.hs"), rng, args.runs)
