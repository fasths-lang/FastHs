#!/usr/bin/env python3
"""Additional correctness and attribution probes. Never include these in the timing table."""
import json
import math
import os
import resource
import re
import statistics
import subprocess
import time

from run import BUILD, EXE, INPUT, ROOT, binary, require, sha, validate


def words(case):
    # Extract exactly the operations Clang or GCC left between the clock reads.
    text = subprocess.check_output(["objdump", "-d", "-M", "intel", "--no-show-raw-insn",
                                    binary(case)], text=True)
    main = text.split("<main>:\n", 1)[1].split("\n\n", 1)[0]
    between = re.split(r"call\s+[a-f0-9]+ <clock@plt>", main)
    require(len(between) == 5, "inspect clock call sites for " + case)
    return between[1].strip().splitlines()[:-1]


def means(data, expected_length):
    rows = json.loads(data)["coordinates"]
    require(len(rows) == expected_length, "row count")
    return [math.fsum(row[k] for row in rows) / expected_length for k in "xyz"]


def probe_json(raw, rows=65536):
    # Keep the byte layout, options, escaped strings and traversal order.
    # No reserialization and no substitution for any z coordinate.
    close = next(m.start() for i, m in enumerate(re.finditer(rb",\n    \{", raw), 1) if i == rows)
    original = raw[:close] + raw[raw.rindex(b"\n  ],"):]
    reduced, count = re.subn(rb'("[xy]": -?[0-9.]+e[+-])\d\d', rb"\g<1>00", original)
    require(len(original) == len(reduced) and count == 2 * rows, "unexpected input format")
    samples = {}
    for key, data in [("original", original), ("zero_exponent", reduced)]:
        path = BUILD / (key + ".json")
        path.write_bytes(data)
        samples[key] = dict(size=len(data), rows=rows, sha256=sha(path), ns=[],
                            expected=means(data, rows))
    env = dict(os.environ)
    env.pop("KOSTYA_TIMING", None)
    for n in range(4):
        for k in list(samples)[::1 if n % 2 == 0 else -1]:
            argv = [binary("json-hs"), BUILD / (k + ".json")]
            t = time.monotonic_ns()
            result = subprocess.run(argv, text=True, capture_output=True, env=env, check=True, timeout=60)
            elapsed = time.monotonic_ns() - t
            got = list(map(float, result.stdout.split()))
            require(len(got) == 3 and all(math.isclose(x, y, rel_tol=1e-12)
                                          for x, y in zip(got, samples[k]["expected"])), got)
            if n:
                samples[k]["ns"].append(elapsed)
    for record in samples.values():
        record["median_ns"] = statistics.median(record["ns"])
    return samples


def check_numbers(raw):
    # Each generated coordinate goes through both runtime precisions. The
    # existing differential driver exits at the first strtof/strtod bit mismatch.
    tokens = re.findall(rb'"[xyz]": ([^,\n]+),', raw)
    require(len(tokens) == 3 * 524288, "missing generated coordinates")
    path = BUILD / "decimal-oracle"
    subprocess.run(["clang", "-O1", "-fno-builtin", "-fno-inline", ROOT / "bench/c/decimal_parse.c",
                    ROOT / "rt/fastrt.c", "-o", path], check=True)
    output = subprocess.check_output([path, "valid", str(len(tokens))], input=b"\n".join(tokens)+b"\n",
                                     timeout=90)
    return dict(tokens=len(tokens), precisions=[32, 64], checksum=int(output.split()[0]))


def check_primes():
    # Independent oracle using Eratosthenes.
    n = 5000000
    prime = bytearray([1]) * (n+1)
    prime[:2] = bytes(2)
    for i in range(2, math.isqrt(n) + 1):
        if prime[i]:
            prime[i*i::i] = bytes((n-i*i)//i + 1)
    values = [i for i in range(n+1) if prime[i] and str(i).startswith("32338")]
    validate("primes", json.dumps(values))
    return values


def stack_probes(data):
    # Probe the alternatives separately, without replacing any timed executable.
    dest = BUILD / "probes"
    dest.mkdir(exist_ok=True)
    env = dict(os.environ, FASTHS_DIR=str(ROOT), CLANG="clang")
    env.pop("KOSTYA_TIMING", None)
    result = {}
    for limit in [4096, 12793, 25599, None]:
        name = f"dom-{limit}" if limit else "json-native"
        out = dest / name
        flags = ([f"--recursion-limit={limit}", "--pool=8589934592"] if limit else
                 ["-march=native", "--recursion-limit=256", "--pool=1073741824"])
        src = "JsonDom.hs" if limit else "Json.hs"
        cmd = ["bin/fhs", "-O2", *flags, "-ibench/kostya", "--json", "bench/kostya/" + src,
               "-o", str(out.relative_to(ROOT))]
        build = subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, text=True,
                               timeout=180, preexec_fn=compiler_stack)
        proof = json.loads(build.stdout)
        out.with_suffix(".json").write_text(build.stdout)
        record = dict(command=cmd, status=proof["status"], reason=proof.get("reason"),
                      source_sha256=proof["source_sha256"], build_returncode=build.returncode)
        if proof["status"] == "proven":
            require(proof["binary_sha256"] == sha(out) and build.returncode == 0, name)
            run = subprocess.run([out, data], capture_output=True, text=True, env=env, timeout=90)
            record.update(returncode=run.returncode, stderr=run.stderr.strip(), stdout=run.stdout.strip())
            if run.returncode == 0:
                validate("json", run.stdout)
        else:
            require(build.returncode != 0 and not proof["binary_written"], name)
        result[name] = record
    return result


def compiler_stack():
    resource.setrlimit(resource.RLIMIT_STACK, (resource.RLIM_INFINITY, resource.RLIM_INFINITY))


def main():
    require("microsoft" in os.uname().release.lower(), "use WSL")
    os.environ.pop("KOSTYA_TIMING", None)
    os.sched_setaffinity(0, {2})
    data = BUILD / "input.json"
    require(sha(data) == INPUT, "input digest")
    raw = data.read_bytes()
    mean = means(raw, 524288)
    validate("json", " ".join(map(str, mean)))
    full = subprocess.run([EXE / "json-dom-hs", data], capture_output=True, text=True, timeout=60)
    require(full.returncode == 0 and not full.stderr, "whole-document Aeson failure: " + full.stderr)
    validate("json", full.stdout)
    clang = words("base64-c")
    gcc = words("base64-gcc")
    require(any("encode" in line for line in gcc) and not any("call" in line for line in clang),
            "inspect the Base64 encoding loops again")
    result = dict(decimal_oracle=check_numbers(raw), whole_document_stdout=full.stdout.strip(), full_json_means=mean,
                  json_exponents=probe_json(raw), primes=check_primes(),
                  base64_encode_assembly=dict(clang=clang, gcc=gcc), stack_probes=stack_probes(data))
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
