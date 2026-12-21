"""Independent references and process timings for the four library extensions."""
import argparse
from decimal import Decimal as D, localcontext
from fractions import Fraction
from hashlib import sha256
import json
import math
import os
from pathlib import Path
import platform
import random
import statistics
import struct
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
SRC = ROOT/"tests/stats_extensions.hs"
FHS = ROOT/"bin"/("fhs.exe" if os.name == "nt" else "fhs")
FILES = ["Numeric/Stable","Statistics/Sample","AI/Binary","Audio/Signal"]


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def check(ok, why):
    if not ok:
        raise ValueError(why)


def numeric(x, y):
    with localcontext() as ctx:
        # Retain the tiny tail when 1+exp(-abs(x)) is very close to one.
        ctx.prec = 380
        x, y = D(x), D(y)
        one = D(1)
        p = one/(one+(-x).exp())
        return list(map(float, ((x.exp()+y.exp()).ln(), p, (one+(-x).exp()).ln(),
                                (one+x.exp()).ln(), p-one, p)))


def fixtures():
    rng = random.Random(20261220)
    nums = [(x, y) for x in [-1000.,-744.,-708.,-40.,-1.,-0.,0.,1.,40.,708.,744.,1000.]
            for y in (x,0.,-x)]
    nums += [(rng.uniform(-80,80),rng.uniform(-80,80)) for _ in range(60)]
    cases = [(k, [rng.randrange(-1000,1001) for _ in range(n)])
             for n in (0,1,2,3,8,17,127,128,129,513)
             for k in (-1,0,1,n//2,n,2**63-1)]
    cases += [(1,[-1e300,1e16,1.,-1e16,1e300]), (2,[2.]*7), (0,[1e308]*4)]
    return nums,cases


def request(nums, cases, frames):
    fields = [len(nums)]
    for pair in nums:
        fields.extend(pair)
    fields.append(len(cases))
    for k, xs in cases:
        fields.extend([k, len(xs), *xs])
    fields.append(frames)
    return (" ".join(map(str,fields))+"\n").encode()


def verify(raw, pcm, refs, cases, frames):
    values = iter(raw.splitlines())
    check(next(values) == b"1","infinite or missing values")
    errors = [0.]*6
    for row in refs:
        for i, ref in enumerate(row):
            got = float(next(values))
            delta = abs(got-ref)
            # Relative bound with absolute subnormal floor. A lost gradient
            # at +40 is many orders of magnitude outside the floor.
            scale = max(1e-13*abs(ref), 4*math.ulp(0.))
            check(delta <= scale, ("number",i,got,ref,scale))
            errors[i] = max(errors[i],delta/scale)
    for k,xs in cases:
        valid = k >= 0 and 2*k < len(xs)
        check(int(next(values)) == valid, ("trim",k,len(xs)))
        if valid:
            keep = sorted(xs)[k:len(xs)-k]
            ref = float(sum(map(Fraction,keep))/len(keep))
            got = float(next(values))
            check(math.isclose(got,ref,rel_tol=3e-15,abs_tol=1e-15), ("mean",got,ref))
    check([int(next(values)) for _ in range(3)] == [44100,1,frames],"format")
    check(len(pcm) == 2*frames, "PCM length")
    for i,(sample,) in enumerate(struct.iter_unpack("<h",pcm)):
        check(sample == round(((i-32768)+((i*7919+23)%65536-32768))/2), ("PCM",i))
    check(next(values,None) is None,"trailing output")
    return errors


def run(folder, samples):
    folder.mkdir(parents=True,exist_ok=False)
    nums,cases = fixtures()
    refs = [numeric(*pair) for pair in nums]
    paths = [SRC, Path(__file__).resolve(), ROOT/"bin/fhs.ll", *(ROOT/"lib"/(m+".hs") for m in FILES)]
    data = dict(system=platform.platform(), machine=platform.machine(),
                files={p.relative_to(ROOT).as_posix():digest(p) for p in paths},
                numeric_rows=len(nums),trim_cases=len(cases),pcm_frames=65536,runs={})
    # Include process startup and I/O, and keep cold compilation separate.
    workloads = dict(numbers=(nums*3,refs*3,[],0), trim=([],[],cases,0), audio=([],[],[],65536))
    for label in ("O0","O1","O2"):
        exe = folder/(label+(".exe" if os.name=="nt" else ""))
        start = time.perf_counter_ns()
        compiled = subprocess.run([FHS,"-"+label,"--json","--recursion-limit=4096",SRC,"-o",exe],
                          env=dict(os.environ,FASTHS_DIR=str(ROOT)),stdout=subprocess.PIPE,timeout=120)
        (folder/(label+".json")).write_bytes(compiled.stdout)
        compiled.check_returncode()
        info = json.loads(compiled.stdout)
        elapsed = time.perf_counter_ns()-start
        check(info["status"]=="proven" and info["binary_sha256"]==digest(exe),"unbound artifact")
        item = data["runs"][label] = dict(build_ns=elapsed,binary_sha256=digest(exe),timings={})
        for name,(rows,expected,stats,n) in workloads.items():
            stream = request(rows,stats,n)
            times = []
            for visit in range(samples+1):
                cwd = folder/(label+"-"+name+str(visit))
                cwd.mkdir()
                start = time.perf_counter_ns()
                result = subprocess.run([exe],cwd=cwd,input=stream,capture_output=True,timeout=45)
                wall = time.perf_counter_ns()-start
                check(result.returncode==0,(result.returncode,result.stderr))
                check(not result.stderr,result.stderr)
                pcm = (cwd/"mono.pcm").read_bytes()
                if visit == 0:
                    output = result.stdout+pcm
                    err = verify(result.stdout,pcm,expected,stats,n)
                    (folder/(label+"-"+name+".out")).write_bytes(output)
                    if name == "numbers":
                        item["max_budget_fraction"] = err
                else:
                    check(result.stdout+pcm==output,"output drift")
                    times.append(wall)
            item["timings"][name] = dict(input=sha256(stream).hexdigest(),output=sha256(output).hexdigest(),
                                         ns=times,median_ns=statistics.median(times))
        print(label, "passed", {k:v["median_ns"] for k,v in item["timings"].items()},flush=True)
    (folder/"history.json").write_text(json.dumps(data,indent=2,allow_nan=False)+"\n",encoding="utf-8")


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--out",type=Path,required=True)
    p.add_argument("--samples",type=int,default=7)
    opt = p.parse_args()
    check(opt.samples>0,"positive sample count")
    run(opt.out.resolve(),opt.samples)
