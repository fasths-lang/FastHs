#!/usr/bin/env python3
"""Prove scalar FastHs process specifications from MIR through a linked ELF entry."""
import argparse
import json
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys

import whole_program as wp
import symbolic_program as sym
import target_os
from target_x64 import Image, X64, check
from proof import Refused
import z3

SUITE = Path(__file__).with_name("scalar_programs.json")
FLAGS = ["-march=x86-64-v3","--recursion-limit=4096"]
MODELS = [Path(__file__),Path(sym.__file__),Path(target_os.__file__),
          *[Path(sys.modules[name].__file__) for name in ("target_x64","mir_types","symexec","ir_safety")]]


def solve(smt,timeout):
    context = z3.Context()
    solver=z3.Solver(ctx=context)
    solver.set(timeout=timeout)
    solver.from_string(smt)
    result=solver.check()
    if result==z3.unknown:
        raise target_os.OutsideModel("solver inconclusive "+solver.reason_unknown())
    if result==z3.unsat:
        return "unsat",None
    x=z3.BitVec("x",64,ctx=context)
    return "sat",solver.model().eval(x,model_completion=True).as_signed_long()


def discharge(out,checks,timeout):
    out.mkdir()
    results=[]
    for name,formula,expect in checks:
        solver=z3.Solver()
        solver.add(formula)
        path=out/(name+".smt2")
        path.write_text(solver.to_smt2(),encoding="utf-8")
        status,x=solve(path.read_text(encoding="utf-8"),timeout)
        receipt=dict(name=name,status=status,expected=expect,x=x,sha256=wp.digest(path))
        results.append(receipt)
        wp.save(out/"queries.json",results)
        check(status==expect,"unexpected solver outcome "+json.dumps(receipt))
    return results


def concrete(contract,n):
    cases=sym.specification(contract,sym.word(n))
    active=[(k,v) for guard,k,v in cases if z3.is_true(z3.simplify(guard))]
    check(len(active)==1,"ambiguous or missing expected result")
    kind,v=active[0]
    if kind=="print":
        spec=wp.rattle_spec.observation(str(z3.simplify(v).as_signed_long())+"\n")
    else:
        spec=wp.rattle_spec.observation(error=v.decode("utf-8"))
    return dict(argv=[],inputs=[n],expected=spec)


def replace_once(data,old,new):
    check(data.count(old)==1 and len(old)==len(new),"mutation site changed")
    return data.replace(old,new)


def controls(path,binary,mir,ir,contract,x):
    # Apply changes only to copies of the fixture, never to the application.
    cases=sym.specification(contract,x)
    image=Image(binary)
    base,code=image.entry("fast_main")
    offset=image.offset(base,len(code),5)
    changed=replace_once(code,bytes.fromhex("488d3c40"),bytes.fromhex("488d3c80"))
    altered=binary[:offset]+changed+binary[offset+len(code):]
    message=next(a for a,_,n,_,flags in image.loads if flags==4 and
                 b"negative" in image.slice(a,n,4))
    data=next(image.slice(a,n,4) for a,_,n,_,flags in image.loads if a==message)
    begin=image.offset(message,len(data),4)
    corrupt=binary[:begin]+replace_once(data,b"negative",b"Negative")+binary[begin+len(data):]
    bad_mir=replace_once(mir,"prim[*](3,","prim[*](5,")
    bad_ir=replace_once(ir,"mul i64 3,","mul i64 5,")
    (path/"mutant.mir").write_text(bad_mir,encoding="utf-8")
    (path/"mutant.ll").write_text(bad_ir,encoding="utf-8")
    (path/"mutant-code.elf").write_bytes(altered)
    (path/"mutant-data.elf").write_bytes(corrupt)
    subprocess.run(["opt","-passes=verify","-disable-output",path/"mutant.ll"],check=True,timeout=30)
    traces={"mutant-mir":sym.Mir(bad_mir,x).execute(),"mutant-llvm":sym.llvm(bad_ir,x),
            "mutant-code":X64(altered,x).execute(),"mutant-data":X64(corrupt,x).execute()}
    return [(k,z3.Not(sym.valid(t,cases)),"sat") for k,t in traces.items()]


def prove(directory,contract,timeout,mutate=False):
    source=directory/"Main.hs"
    wp.save(directory/"spec.json",contract)
    out=directory/"O2"
    artifacts=wp.compile_pair(source,out,"O2",FLAGS)
    mir=(out/"application.mir").read_text(encoding="utf-8")
    ir=(out/"program.ll").read_text(encoding="utf-8")
    binary=(out/"program").read_bytes()
    x,checks,summary=sym.obligations(contract,mir,ir,binary)
    if mutate:
        checks += controls(directory,binary,mir,ir,contract,x)
    queries=discharge(directory/"smt",checks,timeout)
    witnesses=sorted({q["x"] for q in queries if q["status"]=="sat"} | {-(1<<63),-1,0,1,(1<<63)-1})
    rows=[]
    for n in witnesses:
        case=concrete(contract,n)
        row=wp.execute(out,case,500000,10)
        check(not wp.compare(case["expected"],row),"dynamic witness differs "+str(n))
        rows.append({"contract":case,"observed":row})
    check(wp.evidence(source,out)==artifacts,"changed image")
    return dict(source=wp.digest(source),contract=wp.digest(directory/"spec.json"),artifacts=artifacts,
                entry=summary,queries=queries,witnesses=rows,
                controls={p.name:wp.digest(p) for p in directory.glob("mutant*")})


def replay(folder,pin,timeout):
    report=json.loads(wp.bound_file(folder/"proof.json",pin))
    check(report["schema"]==1 and report["programs"],"absent programs")
    check(report["models"]=={p.name:wp.digest(p) for p in MODELS},"different verification models")
    if report["suite"]:
        expected={row["name"]:row for row in json.loads(SUITE.read_bytes())}
        check(expected.keys()==report["programs"].keys(),"missing suite member")
    statuses={"sat":0,"unsat":0}
    count=0
    for name,item in report["programs"].items():
        check(re.fullmatch("[a-z0-9_-]+",name),"invalid entry")
        d=folder/name
        src=d/"Main.hs"
        wp.bound_file(src,item["source"])
        contract=json.loads(wp.bound_file(d/"spec.json",item["contract"]))
        if report["suite"]:
            check(contract==expected[name]["contract"] and src.read_text(encoding="utf-8")==expected[name]["source"],
                  "changed suite or specification")
        check(wp.evidence(src,d/"O2")==item["artifacts"],"artifact mismatch")
        required={"partition":"unsat","mir":"unsat","llvm":"unsat","x86_64":"unsat",
                  **{"case-"+str(i):"sat" for i in range(len(contract))}}
        if report["suite"] and name=="affine":
            required.update({"mutant-"+t:"sat" for t in ("mir","llvm","code","data")})
            check(set(item["controls"])=={"mutant.mir","mutant.ll","mutant-data.elf","mutant-code.elf"},
                  "missing negative controls")
        for key,digest in item["controls"].items():
            check(key in {"mutant.mir","mutant.ll","mutant-data.elf","mutant-code.elf"},"invalid control")
            wp.bound_file(d/key,digest)
        for rec in item["queries"]:
            label=rec["name"]
            check(required.pop(label,None)==rec["status"]==rec["expected"],"missing or wrong outcome")
            smt=wp.bound_file(d/"smt"/(label+".smt2"),rec["sha256"]).decode()
            result,_=solve(smt,timeout)
            check(result==rec["expected"],"solver replay mismatch")
            if result=="sat":
                witness=rec["x"]
                check(type(witness) is int and -(1<<63)<=witness<1<<63,"bad witness")
                # x may not occur in a constant guard.
                if "(declare-fun x " in smt:
                    fixed=smt+"\n(assert (= x (_ bv"+str(witness%(1<<64))+" 64)))\n"
                    check(solve(fixed,timeout)[0]=="sat","bad counterexample")
            statuses[result]+=1
        check(not required,"incomplete query list")
        ns={q["x"] for q in item["queries"] if q["status"]=="sat"} | {-(1<<63),-1,0,1,(1<<63)-1}
        for w in item["witnesses"]:
            n=w["contract"]["inputs"][0]
            check(n in ns and concrete(contract,n)==w["contract"] and
                  not wp.compare(w["contract"]["expected"],w["observed"]),"bad witness observation")
            ns.remove(n)
            count+=1
        check(not ns,"missing witness")
    return dict(status="replayed",programs=len(report["programs"]),queries=statuses,
                observed_inputs=count,sha256=pin)


def run(args):
    check(platform.system()=="Linux" and platform.machine()=="x86_64","requires Linux x86-64")
    check((args.source is None)==(args.contract is None),"use source and contract together")
    folder=args.out.resolve()
    folder.mkdir(parents=True)
    report=dict(schema=1,suite=not args.source,flags=FLAGS,z3=z3.get_version_string(),
                compiler=wp.digest(wp.FHS),models={p.name:wp.digest(p) for p in MODELS},programs={})
    if args.source:
        fixtures=[dict(name="application",source=args.source.read_text(encoding="utf-8"),
                       contract=json.loads(args.contract.read_bytes()))]
    else:
        fixtures=json.loads(SUITE.read_bytes())
    for fixture in fixtures:
        name=fixture["name"]
        check(re.fullmatch("[a-z0-9_-]+",name),"invalid fixture")
        d=folder/name
        d.mkdir()
        if args.source:
            shutil.copyfile(args.source,d/"Main.hs")
            for suffix in (".contracts.json",".resources.json"):
                original=Path(str(args.source)+suffix)
                if original.is_file():
                    shutil.copyfile(original,d/("Main.hs"+suffix))
        else:
            (d/"Main.hs").write_text(fixture["source"],encoding="utf-8")
        proof=prove(d,fixture["contract"],args.timeout,report["suite"] and name=="affine")
        report["programs"][name]=proof
        print(name,len(proof["queries"]),"queries",len(proof["witnesses"]),"inputs",flush=True)
    check(wp.digest(wp.FHS)==report["compiler"],"compiler changed")
    pin=wp.save(folder/"proof.json",report)
    print("proof",pin,flush=True)
    return replay(folder,pin,args.timeout)


def main():
    p=argparse.ArgumentParser(description=__doc__)
    mode=p.add_mutually_exclusive_group(required=True)
    mode.add_argument("--out",type=Path)
    mode.add_argument("--check",type=Path)
    p.add_argument("--sha256")
    p.add_argument("--source",type=Path)
    p.add_argument("--contract",type=Path)
    p.add_argument("--timeout",type=int,default=10000)
    args=p.parse_args()
    try:
        check(args.timeout>0 and bool(args.check)==bool(args.sha256),"invalid timeout or missing digest")
        result=replay(args.check,args.sha256,args.timeout) if args.check else run(args)
    except (Refused,ValueError,KeyError,TypeError,OSError,SyntaxError,subprocess.SubprocessError,
            z3.Z3Exception,RecursionError) as error:
        print(json.dumps(dict(status="failed",reason=str(error))))
        return 1
    print(json.dumps(result))
    return 0


if __name__=="__main__":
    sys.exit(main())
