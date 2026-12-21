"""Release measurements, Linux. Execute from the checkout with the CLI shown in README."""
import argparse
from hashlib import sha256
import json
import os
from pathlib import Path
import random
import statistics
import subprocess as sp
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BENCH = ROOT / "bench"
sys.path.insert(0, str(BENCH))
import comparison
import compare_parallel
from rattle import run as race

SEEDS = (419, 20261221)
SIZES = dict(fib=[25, 31, 38], loop=[1000001, 100000000], adt=[17411, 500000],
             lists=[8192, 5000000], dot=[8193, 2000003], sieve=[65537, 2000003],
             lines=[8192, 131072])
JOBS = dict(dot=3, sieve=2, adt=0)
FILES = dict(arith="tests/ok/arith.hs", contracts="qa/profile/zero.hs",
             simd="tests/ok/parallel_simd.hs")


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def check(cond, context):
    if not cond:
        raise ValueError(context)


def fixture(d, case, n):
    if case == "lines":
        f = d / f"{n}.txt"
        rows = [bytes([65 + i % 26])*255 for i in range(n)]
        f.write_bytes(b"\n".join(rows))
        return b"", [f], sum(len(row)+row[-1] for row in rows), digest(f)
    if case in ("dot", "sieve"):
        expected = race.reference(JOBS[case], n)
    elif case == "lists":
        expected = sum(3*k*(k+1) for k in (max(n-i, 0)//2 for i in range(40)))
    else:
        expected = comparison.oracle(case, n)
    data = f"{n}\n".encode()
    return data, [], expected, sha256(data).hexdigest()


def sources(d, case):
    if case in FILES:
        return {"FastHs": ROOT / FILES[case]}
    if case in ("dot", "sieve"):
        return {"FastHs": BENCH/"rattle/Kernels.hs", "Rust": BENCH/"rattle/src/main.rs",
                "Clang": HERE/"packed.c"}
    p = BENCH / "comparison"
    c, hs = (p, p) if case in ("lines", "lists") else (BENCH/"c", BENCH/"haskell")
    src = BENCH/"fasths"/(case+".hs")
    if case == "lists":
        text = src.read_text()
        check(text.count("s <- oneRound n") == 1, "lists source changed")
        src = d/"distinct.hs"
        src.write_text(text.replace("s <- oneRound n", "s <- oneRound (n-40+k)"))
    elif case == "lines":
        src = p/"fhs_lines.hs"
    return {"FastHs": src, "Clang": c/(case+".c"), "GHC": hs/(case+".hs"),
            "Rust": p/"kernels.rs"}


def build(tool, src, d, tree, flags=("-O2",), rss=False, relative=False):
    exe = d/"app"
    env = dict(os.environ, FASTHS_DIR="." if relative else str(tree), LC_ALL="C.UTF-8")
    args = {"Rust": ["rustc", "--edition=2024", "-C", "opt-level=2"],
            "Clang": ["clang", "-O2"],
            "GHC": ["ghc", "-O2", "-v0", "-fforce-recomp", "-outputdir", d]}
    cmd = [*args.get(tool, [tree/"bin/fhs", *flags, "--json"]), src, "-o", exe]
    if rss:
        cmd = ["/usr/bin/time", "-o", d/"peak", "-f", "%M", "--", *cmd]
    t = time.perf_counter_ns()
    p = sp.run(cmd, cwd=tree, env=env, capture_output=True)
    dt = time.perf_counter_ns()-t
    check(not p.returncode, (cmd, p.stdout[-700:], p.stderr[-700:]))
    meta = dict(ns=dt, size=exe.stat().st_size, binary=digest(exe), source=digest(src))
    if rss:
        meta["peak_kib"] = int((d/"peak").read_text())
    if tool not in args:
        report = json.loads(p.stdout)
        check(report["status"] == "proven" and report["binary_written"] and
              report["binary_sha256"] == meta["binary"], tool)
        main = report["native_stack"]["entries"]["fast_main"]
        meta.update(ir=report["ir_sha256"], stack=main["bytes"], frames=main["call_depth"],
                    queries=len(report["queries"]))
    return exe, meta


def invocation(tool, case, n, exe, data, tail):
    if case in ("sieve", "dot") or tool == "Rattle":
        return [exe, str(JOBS[case]), str(n)], b""
    if tool == "Rust":
        return [exe, case, *tail], data
    return [exe, *tail], data


def sample(cmd, data, expect, peak=False):
    if peak:
        cmd = ["/usr/bin/time", "-f", "%M", "--", *cmd]
    start = time.perf_counter_ns()
    p = sp.run(cmd, input=data, capture_output=True)
    elapsed = time.perf_counter_ns()-start
    check(p.returncode == 0 and p.stdout == f"{expect}\n".encode(),
          (cmd, data, expect, p.returncode, p.stdout[:150], p.stderr[:150]))
    if peak:
        return int(p.stderr.strip())
    check(not p.stderr, p.stderr[:150])
    return elapsed


def blocks(keys):
    for seed in SEEDS:
        rng = random.Random(seed)
        for i in range(-2, 15):
            order = list(keys)
            rng.shuffle(order)
            yield seed, i, order


def group(cmds, answer):
    samples = {k: [] for k in cmds}
    for seed, i, order in blocks(cmds):
        for tool in order:
            ns = sample(*cmds[tool], answer)
            if i >= 0:
                samples[tool].append(ns)
    rss = {tool: [sample(*cmd, answer, peak=True) for _ in range(3)] for tool, cmd in cmds.items()}
    print(answer, {k: round(statistics.median(v)/1e6, 4) for k, v in samples.items()}, flush=True)
    return dict(expected=answer, ns=samples, peak_kib=rss)


def runtime(args, d):
    rows = {}
    for case, sizes in SIZES.items():
        print(case, flush=True)
        src = sources(d, case)
        if args.tag:
            src["rc1"] = src["FastHs"]
        apps, evidence = {}, {}
        for tool, path in src.items():
            dest = d/(case+tool)
            dest.mkdir()
            flags = ("-O2", "--recursion-limit=4096") if case in ("dot", "sieve") else ("-O2",)
            apps[tool], evidence[tool] = build(tool, path, dest, args.tag if tool == "rc1" else ROOT, flags)
        if case in JOBS:
            apps["Rattle"] = args.rattle/"kernels.proved"
            check(digest(args.rattle/"main.rs") == digest(BENCH/"rattle/src/main.rs"), "Rattle source")
            evidence["Rattle"] = dict(binary=digest(apps["Rattle"]), source=digest(args.rattle/"main.rs"))
        # All CLI inputs here are nonnegative. The shared Rattle CLI requires positive sizes.
        edges = [1, 2, 7, 17] if case in JOBS or case == "lines" else [0, 1, 2, 7, 17]
        for n in edges + sizes:
            data, tail, answer, key = fixture(d, case, n)
            cmds = {t: invocation(t, case, n, exe, data, tail) for t, exe in apps.items()}
            if n in edges:
                for cmd in cmds.values():
                    sample(*cmd, answer)
            else:
                rows[f"{case}-{n}"] = dict(group(cmds, answer), input_sha256=key, artifact=evidence)
    return rows

def compile_tests(args, d, verification):
    rows = {}
    for case in (FILES if verification else ["fib", "loop", "adt", "lists"]):
        files = sources(d, case)
        refs = {"FastHs": ROOT}
        if verification:
            refs["parent"] = args.parent
            if args.tag:
                refs["rc1"] = args.tag
            files = dict.fromkeys(refs, files["FastHs"])
        else:
            # Specialize the multi-case front end to compile a single CLI per timing.
            rust = files["Rust"].read_text()
            rust = rust.replace("let key = args.next().unwrap();", f'let key = "{case}";')
            rust = rust.replace("key.as_str()", "key")
            files["Rust"] = d/"main.rs"
            files["Rust"].write_text(rust)
        print("build", case, flush=True)
        ref, products = None, {}
        samples = {t: [] for t in files}
        parent_proof = None
        if not verification:
            data, _, want, _ = fixture(d, case, 23 if case == "fib" else 1337)
        # The final extra builds with GNU time are exclusively for RSS.
        for seed, i, order in [*blocks(files), (None, 0, list(files))]:
            for tool in order:
                with tempfile.TemporaryDirectory(dir=d) as tmp:
                    # A library path is embedded in two SIMD failure strings. Use the
                    # same relative lookup root in every checkout for this fixture.
                    app, meta = build(tool, files[tool], Path(tmp), refs.get(tool, ROOT),
                                      rss=seed is None, relative=case == "simd")
                    if verification:
                        out = sp.check_output([app], timeout=15)
                        fp = sha256(out).hexdigest()
                        ref = ref or fp
                        check(ref == fp, (tool, case, out))
                        meta["output"] = fp
                        if tool in ("FastHs", "parent"):
                            fingerprint = tuple(meta[k] for k in ("ir", "binary", "stack", "frames"))
                            parent_proof = parent_proof or fingerprint
                            check(fingerprint == parent_proof, (case, tool, "changed proof input"))
                    else:
                        sample([app], data, want)
                    if seed is None:
                        del meta["ns"]
                        products[tool] = meta
                    elif i >= 0:
                        samples[tool].append(meta["ns"])
        if verification:
            for col in ("ir", "binary", "output", "stack", "frames"):
                check(products["FastHs"][col] == products["parent"][col], (case, col))
        print({k: round(statistics.median(v)/1e6, 3) for k, v in samples.items()}, flush=True)
        rows[case] = dict(ns=samples, product=products)
        (d.parent/("partial-"+args.phase+".json")).write_text(json.dumps(rows))
    return rows


def proof(d):
    src = BENCH/"fasths/fib.hs"
    rows = {}
    for opt, limit in [("-O2", None), ("-O0", None), ("-O0", 4), ("-O0", 64)]:
        dest = d/f"{opt}-{limit}"
        dest.mkdir()
        flags = [opt] + ([f"--recursion-limit={limit}"] if limit else [])
        if opt == "-O0" and limit is None:
            p = sp.run([ROOT/"bin/fhs", *flags, "--json", src, "-o", dest/"app"],
                       capture_output=True)
            r = json.loads(p.stdout)
            check(p.returncode != 0 and not (dest/"app").exists() and not r["binary_written"]
                  and r["status"] == "unsupported" and "recursive native call" in r["reason"], r)
            meta = dict(status="refused", reason=r["reason"], code=p.returncode)
        else:
            app, meta = build("FastHs", src, dest, ROOT, flags)
            p = sp.run([app], input=b"20\n", capture_output=True)
            if limit == 4:
                check(p.returncode > 0 and b"recursion limit exceeded" in p.stderr and not p.stdout, p)
            else:
                check(p.returncode == 0 and p.stdout == b"6765\n" and not p.stderr, p)
            del meta["ns"]
            meta.update(status="guard" if limit == 4 else "ok", stdout=p.stdout.decode().strip(),
                        stderr=p.stderr.decode().strip(), code=p.returncode)
        rows[" ".join(flags)] = meta
    return rows


def parallel(args, d):
    rows = {}
    apps = {}
    manifests = {}
    for name, tree in [("FastHs", ROOT), ("rc1", args.tag)]:
        if tree is None:
            continue
        for case in ("parallel", "channel", "fused"):
            dest = d/(case+name)
            dest.mkdir()
            app, meta = build(name, BENCH/"fasths"/(case+".hs"), dest, tree)
            apps[name, case] = app
            manifests[case+name] = meta
    n, repeats = 4000000, 25
    steps = [("channel", "channel", "1000000", 499999500000),
             ("packed", "fused", f"0 8 {n} {repeats}", compare_parallel.expected(n, repeats, False)),
             ("quadratic", "fused", f"1 8 {n} {repeats}", compare_parallel.expected(n, repeats, True))]
    # Independent 64-bit XOR checksum, outside timing.
    import numpy as np
    x = np.arange(n, dtype=np.int64)
    total = 0
    for k in range(1, repeats+1):
        v = x+k
        total += int(np.sum(((v*v+k) ^ (v >> 3)), dtype=np.int64))
    steps.append(("xor", "fused", f"2 8 {n} {repeats}", compare_parallel.signed(total)))
    for label, case, inp, answer in steps:
        cmds = {name: ([app], (inp+"\n").encode()) for (name, key), app in apps.items() if key == case}
        if case == "channel":
            os.sched_setaffinity(0, {2, 3})
        else:
            os.sched_setaffinity(0, set(range(8)))
        rows[label] = group(cmds, answer)
    os.sched_setaffinity(0, set(range(8)))
    cmds = {f"{name}-{w}": ([app], f"{w} 100000000\n".encode())
            for (name, key), app in apps.items() if key == "parallel" for w in (0, 1, 2, 4, 8)}
    rows["hash"] = group(cmds, -6675705937983193021)
    return dict(rows=rows, artifact=manifests)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("phase", choices=["core", "build", "verify", "proof", "parallel"])
    parser.add_argument("--tag", type=Path, help="built historical v0.5.0-rc.1 tree")
    parser.add_argument("--rattle", type=Path, help="verified Rattle build directory")
    parser.add_argument("--parent", type=Path, help="built 5950afd checkout")
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    os.sched_setaffinity(0, {2})
    for key in ("tag", "parent", "rattle"):
        p = getattr(args, key)
        if p:
            setattr(args, key, p.resolve())
    dest = ROOT/"build/preview"
    dest.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=dest) as tmp:
        d = Path(tmp)
        if args.phase == "core":
            report = runtime(args, d)
        elif args.phase == "proof":
            report = proof(d)
        elif args.phase == "parallel":
            report = parallel(args, d)
        else:
            report = compile_tests(args, d, args.phase == "verify")
    args.out.write_text(json.dumps(report, indent=2, allow_nan=False)+"\n")


if __name__ == "__main__":
    main()
