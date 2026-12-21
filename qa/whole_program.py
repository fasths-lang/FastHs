#!/usr/bin/env python3
"""Check FastHs source contracts against independent MIR, LLVM JIT and linked processes.

Only build and run trusted local programs. Offline checking never executes a
binary from a receipt. A receipt digest must come from a trusted copy.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
from hashlib import sha256
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys

import mir_model
import mir_types
from mir_model import Machine
import rattle_spec
from replay_ledger import verify_app, require, bound_file

ROOT = Path(__file__).resolve().parents[1]
ORIGINAL = ROOT/"bench/rattle/Kernels.hs"
FHS = ROOT/"bin"/("fhs.exe" if os.name == "nt" else "fhs")
RUNTIME = [ROOT/"rt"/name for name in ("fastrt.o","parallel.o")]
LEVELS = ("O0","O1","O2")
FIELDS = ("exit_code","stdout_hex","stderr_hex")
STATUS = {"returned","trap","exit"}
ENV = dict(os.environ,FASTHS_DIR=str(ROOT))
MODELS = [Path(__file__), Path(mir_types.__file__), Path(mir_model.__file__), Path(rattle_spec.__file__)]


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def save(path, data):
    path.write_text(json.dumps(data,ensure_ascii=True,sort_keys=True,indent=2,allow_nan=False)+"\n",
                    encoding="utf-8")
    return digest(path)


def validate_case(c):
    require(isinstance(c,dict) and set(c)=={"argv","inputs","expected"}, "unexpected contract keys")
    require(type(c["argv"]) is list and all(type(a) is str and "\0" not in a for a in c["argv"]),
            "invalid program arguments")
    require(type(c["inputs"]) is list and all(type(a) is int and -(1<<63) <= a < 1<<63 for a in c["inputs"]),
            "expected signed i64 input sequence")
    obs = c["expected"]
    require(isinstance(obs,dict) and set(obs)==set(FIELDS)|{"status"} and obs["status"] in STATUS,
            "invalid expected status")
    require(type(obs["exit_code"]) is int and -(1<<63) <= obs["exit_code"] < 1<<63 and
            (obs["status"]=="exit" or obs["exit_code"]==int(obs["status"]=="trap")),
            "invalid expected process result")
    for field in ("stdout_hex","stderr_hex"):
        require(type(obs[field]) is str and re.fullmatch("(?:[a-f0-9]{2})*",obs[field]),"invalid byte string")


def require_cases(cases):
    require(type(cases) is list and cases, "missing cases")
    seen = set()
    for c in cases:
        validate_case(c)
        key = (tuple(c["argv"]),tuple(c["inputs"]))
        require(key not in seen,"duplicate input")
        seen.add(key)


def process_result(cmd,c,timeout):
    stdin = "".join(str(v)+"\n" for v in c["inputs"]).encode()
    try:
        p = subprocess.run(cmd+c["argv"],input=stdin,capture_output=True,timeout=timeout,env=ENV)
    except subprocess.TimeoutExpired as exc:
        return {"failure":"timeout","stdout_hex":(exc.stdout or b"").hex(),
                "stderr_hex":(exc.stderr or b"").hex(),"exit_code":None}
    return dict(exit_code=p.returncode,stdout_hex=p.stdout.hex(),stderr_hex=p.stderr.hex())


def execute(bundle, c, fuel, timeout):
    ir, exe = bundle/"program.ll", bundle/"program"
    dump = (bundle/"application.mir").read_text(encoding="utf-8")
    result = Machine(dump,c["inputs"],argv=c["argv"],fuel=fuel).run()
    mir = {key:result[key] for key in (*FIELDS,"status","reason","location","effects")}
    mir["steps"] = sum(result["steps"].values())
    lli = process_result(["lli",*["--extra-object="+str(p) for p in RUNTIME],str(ir)],c,timeout)
    native = process_result([str(exe.resolve())],c,timeout)
    return {"mir":mir,"llvm":lli,"native":native}


def compare(expected,row):
    failures = []
    mir = row["mir"]
    if (mir["status"] != expected["status"] or mir["effects"] or mir["steps"] <= 0 or
            any(type(mir[k]) != type(expected[k]) or mir[k] != expected[k] for k in FIELDS)):
        failures.append("mir")
    # Linux waitpid exposes the low eight bits only. Signals are negative
    # in subprocess results and never equal a normal exit.
    posix = {key:expected[key] for key in FIELDS}
    posix["exit_code"] &= 255
    for layer in ("llvm","native"):
        if row[layer] != posix or type(row[layer]["exit_code"]) is not int:
            failures.append(layer)
    return failures


def compile_pair(src, directory, level, flags):
    directory.mkdir()
    duplicate = directory/"independent"
    duplicate.mkdir()
    for dest, mode, report in ((directory,"--dump-mir","application.mir"),
                               (duplicate,"--json","artifact.json")):
        cmd = [FHS,"-"+level,*flags,mode,src,"-o",dest/"program"]
        result = subprocess.run(cmd,env=ENV,capture_output=True,timeout=180,cwd=ROOT)
        (directory/report).write_bytes(result.stdout)
        (dest/"compiler.log").write_bytes(result.stderr)
        require(result.returncode==0, "compiler rejected build, see "+str(dest/"compiler.log"))
    for f in ("program","program.ll"):
        require(digest(directory/f) == digest(duplicate/f), "unstable output "+f)
    Machine((directory/"application.mir").read_text(encoding="utf-8")).check()
    subprocess.run(["opt","-passes=verify","-disable-output",directory/"program.ll"],
                   check=True,timeout=60)
    return evidence(src,directory)


def evidence(source,directory):
    files = ("program","program.ll","application.mir","artifact.json",
             "independent/program","independent/program.ll")
    hashes = {name:digest(directory/name) for name in files}
    for name in ("program","program.ll"):
        require(hashes[name] == hashes["independent/"+name], "builds disagree on "+name)
    report = verify_app(directory/"artifact.json",hashes["artifact.json"],source,
                        directory/"program.ll",directory/"program")
    return {"sha256":hashes,"app":report}


def read_suite(folder,mode,sizes):
    source = folder/"Main.hs"
    if mode in ("frozen","guarded"):
        spec = ORIGINAL.read_text(encoding="utf-8")
        if mode == "guarded":
            spec = rattle_spec.guarded_source(spec)
        require(source.read_text(encoding="utf-8") == spec,"source does not match contract")
        cases = rattle_spec.suite(sizes, mode == "guarded")
    else:
        require(mode == "file" and not sizes,"invalid suite mode")
        cases = json.loads((folder/"contract.json").read_bytes())
    require_cases(cases)
    return cases


def verify(folder, pin):
    data = json.loads(bound_file(folder/"receipt.json",pin))
    require(data["schema"] == 1 and data["system"] == "Linux","unknown process model")
    require(data["models"] == {p.name:digest(p) for p in MODELS}, "different verification models")
    source = folder/"Main.hs"
    bound_file(source,data["source"])
    cases = read_suite(folder,data["mode"],data["sizes"])
    require(cases == data["cases"],"contract differs")
    require(set(data["runs"]) == set(LEVELS),"missing optimization level")
    failures = []
    for level in LEVELS:
        claim = data["runs"][level]
        require(evidence(source,folder/level) == claim["artifacts"], "artifact mismatch at "+level)
        require(len(claim["observations"]) == len(cases),"incomplete suite")
        for i,(c,row) in enumerate(zip(cases,claim["observations"])):
            bad = compare(c["expected"],row)
            if bad:
                failures.append({"level":level,"case":i,"argv":c["argv"],"layers":bad})
    require(not failures,"observations differ "+json.dumps(failures))
    return dict(status="matched",mode=data["mode"],levels=list(LEVELS),cases_per_level=len(cases),
                observations=len(cases)*len(LEVELS)*3,receipt_sha256=pin)


def run(a):
    require(platform.system()=="Linux", "runner requires Linux ELF and waitpid")
    require(a.jobs >= 1 and a.fuel > 0 and a.timeout > 0,"invalid execution limit")
    require((a.source is None)==(a.contract is None) and not (a.source and a.guarded),
            "supply source and contract together, or use the benchmark")
    folder = a.out.resolve()
    folder.mkdir(parents=True)
    source = folder/"Main.hs"
    mode = "file" if a.source else "guarded" if a.guarded else "frozen"
    sizes = [] if a.source else a.sizes
    if a.source:
        shutil.copyfile(a.source,source)
        shutil.copyfile(a.contract,folder/"contract.json")
        for suffix in (".contracts.json",".resources.json"):
            extra = Path(str(a.source)+suffix)
            if extra.is_file():
                shutil.copyfile(extra,Path(str(source)+suffix))
    elif a.guarded:
        source.write_text(rattle_spec.guarded_source(ORIGINAL.read_text(encoding="utf-8")),encoding="utf-8")
    else:
        shutil.copyfile(ORIGINAL,source)
        require(digest(source)==digest(ORIGINAL),"changed timing program")
    cases = read_suite(folder,mode,sizes)
    flags = ["-march=x86-64-v3","--recursion-limit=4096"]
    versions = {t:subprocess.check_output([t,"--version"],text=True).splitlines()[0] for t in ("opt","lli","clang")}
    report = dict(schema=1,system=platform.system(),machine=platform.machine(),versions=versions,
                  source=digest(source),compiler=digest(FHS),runtime={p.name:digest(p) for p in RUNTIME},
                  models={p.name:digest(p) for p in MODELS},mode=mode,sizes=sizes,cases=cases,
                  flags=flags,fuel=a.fuel,timeout=a.timeout,runs={})
    for level in LEVELS:
        sub = folder/level
        artifacts = compile_pair(source,sub,level,flags)
        with ThreadPoolExecutor(max_workers=a.jobs) as pool:
            rows = list(pool.map(lambda c: execute(sub,c,a.fuel,a.timeout),cases))
        report["runs"][level] = {"artifacts":artifacts,"observations":rows}
        save(sub/"observations.json",rows)
        failures = [(i,compare(c["expected"],row)) for i,(c,row) in enumerate(zip(cases,rows))]
        print(level,len(rows),"cases, mismatches",[x for x in failures if x[1]],flush=True)
    require(digest(FHS)==report["compiler"] and all(digest(p)==report["runtime"][p.name] for p in RUNTIME),
            "toolchain changed during execution")
    pin = save(folder/"receipt.json",report)
    print("receipt",pin,flush=True)
    return verify(folder,pin)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    mode = p.add_mutually_exclusive_group(required=True)
    mode.add_argument("--out",type=Path)
    mode.add_argument("--check",type=Path)
    p.add_argument("--sha256")
    p.add_argument("--source",type=Path)
    p.add_argument("--contract",type=Path)
    p.add_argument("--guarded",action="store_true")
    p.add_argument("--sizes",type=int,nargs="+",default=[1,7,17])
    p.add_argument("--jobs",type=int,default=3)
    p.add_argument("--timeout",type=int,default=15)
    p.add_argument("--fuel",type=int,default=5000000)
    a = p.parse_args()
    try:
        require(bool(a.check)==bool(a.sha256),"check mode needs a trusted SHA-256")
        result = verify(a.check,a.sha256) if a.check else run(a)
    except (KeyError,TypeError,ValueError,OSError,subprocess.SubprocessError) as error:
        print(json.dumps({"status":"failed","reason":str(error)}))
        return 1
    print(json.dumps(result))
    return 0


if __name__=="__main__":
    sys.exit(main())
