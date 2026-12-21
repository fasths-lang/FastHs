"""Execute rational error contracts against native FastHs numeric and statistics code."""
from argparse import ArgumentParser
from collections import Counter
from hashlib import sha256
import json
import math
import os
from pathlib import Path
import random
import re
import subprocess
import sys

from budget import Bound, Q, bits, compensated, expm1, from_bits, panel, require, sample

ROOT=Path(__file__).resolve().parents[2]
EXT=".exe" if os.name=="nt" else ""
HERE=Path(__file__).resolve().parent


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def fraction(q):
    # Degree-19 subnormal inputs have denominators exceeding 20,000 bits.
    return [hex(q.numerator),hex(q.denominator)]


def nodes():
    text=(ROOT/"lib/Numeric/Quadrature.hs").read_text(encoding="utf-8")
    values=re.findall(r"= (0\.\d+)\*pair (0\.\d+)",text)
    require(len(values)==4,"Gauss table changed")
    return [(float(w),float(x)) for w,x in values]


def hypot(a,b,raw):
    v=from_bits(raw)
    if math.isinf(a) or math.isinf(b):
        require(v==math.inf,"infinite norm")
    elif math.isnan(a) or math.isnan(b):
        require(math.isnan(v),"NaN norm")
    elif not a and not b:
        require(raw==0,"zero norm sign")
    else:
        require(math.isfinite(v) and v>=max(abs(a),abs(b)),"invalid finite norm")
        squared=Q(a)**2+Q(b)**2
        gap=4*Q(math.ulp(v))
        require(max(Q(v)-gap,0)**2<=squared<=(Q(v)+gap)**2,"norm outside four ulps")


def generate(seed):
    rng=random.Random(seed)
    small=[0.,-0.,.5,-.5,math.nextafter(.5,0.),math.nextafter(-.5,0.)]
    small+=[math.ldexp(sign,k) for k in (-1074,-1022,-1000,-100,-54,-53,-52,-30,-12,-2)
            for sign in (-1,1)]
    small+=[rng.uniform(-.5,.5) for _ in range(48)]
    for x in small:
        yield [0,bits(x)]
    for k in range(16):
        yield [1,k]
    one=math.ulp(0.)
    samples=[[],[7.],[0.,-0.],[1.,1.],[1e16,1.,-1e16],[one,-one,one],[one,0.],
             [1e12+i%3 for i in range(257)],[1e100,1.,-1e100]*45,
             [1e100]*128,[0.1]*259,[1.,-1.]*64,[1.,1.,1.,3.]*64,
             [1.,1.,1.,3.]*32,[1.,1.,1.,4.]*32]
    for n in (2,3,4,5,7,15,31,63,64,65,125,126,127,128,129,130,131,132,255,256,257,513,1025):
        samples += [[rng.uniform(-10,12) for _ in range(n)],
                    [math.ldexp(rng.uniform(-1,1),rng.randint(-450,450)) for _ in range(n)]]
    for xs in samples:
        yield [2,len(xs),*map(bits,xs)]
    for a,b in [(-0.,0.),(math.inf,math.nan),(math.nan,3.),(-3.,4.),(one,one),
                (sys.float_info.max,one),(1e300,1e300),(1e-300,-1e-300)]:
        yield [3,bits(a),bits(b)]
    for _ in range(48):
        yield [3,*(bits(math.ldexp(rng.uniform(-1,1),rng.randint(-1074,1017))) for _ in range(2))]


def certify(cases,observations):
    table=nodes()
    output=iter(observations)
    counts=Counter()
    bounds=[]
    def take():
        answer=next(output,None)
        require(type(answer) is int and -(1<<63)<=answer<1<<63,"missing or invalid native word")
        return answer

    def record(tag,v,extra=Q(0)):
        raw=take()
        v.check(raw)
        counts[tag]+=1
        bounds.append(dict(index=i,kind=tag,raw=raw,ideal=fraction(v.ideal),
                           radius=fraction(v.radius),approximation=fraction(extra)))

    for i,(op,*args) in enumerate(cases):
        if op==0:
            record("expm1",*expm1(from_bits(args[0])))
        elif op==1:
            record("gauss8",*panel(args[0],table))
        elif op==2:
            n,*raw=args
            require(len(raw)==n,"invalid sample")
            xs=list(map(from_bits,raw))
            record("compensated",compensated(map(Bound.given,xs)))
            require(take()==int(n>=2),"sample domain disagreement")
            if n>=2:
                m,v,path=sample(xs)
                record("mean-"+path,m)
                record("variance-"+path,v)
        else:
            hypot(*map(from_bits,args),take())
            counts["hypot"]+=1
    sentinel=object()
    require(next(output,sentinel) is sentinel,"unexpected extra output")
    require(counts["variance-raw"]>0 and counts["variance-centered"]>0,"missing sample path")
    return dict(counts=dict(counts),bounds=bounds)


def run(out,seed):
    out.mkdir(parents=True)
    cases=list(generate(seed))
    stdin=(str(len(cases))+"\n"+"\n".join(" ".join(map(str,row)) for row in cases)+"\n").encode()
    (out/"input.txt").write_bytes(stdin)
    fhs=ROOT/"bin"/("fhs"+EXT)
    src=HERE/"Numbers.hs"
    report=dict(seed=seed,cases=len(cases),compiler=digest(fhs),source=digest(src),
                input_sha256=sha256(stdin).hexdigest(),levels={})
    for level in ("O0","O1","O2"):
        binary=out/(level+EXT)
        flags=["-"+level,"--recursion-limit=4096"]
        env=dict(os.environ,FASTHS_DIR=str(ROOT))
        compiled=subprocess.run([fhs,*flags,"--json",src,"-o",binary],env=env,capture_output=True,timeout=120)
        (out/(level+".build.json")).write_bytes(compiled.stdout)
        require(compiled.returncode==0,"cannot compile "+level+" "+compiled.stderr.decode(errors="replace"))
        receipt=json.loads(compiled.stdout)
        require(receipt["status"]=="proven" and receipt["binary_sha256"]==digest(binary),"artifact mismatch")
        proc=subprocess.run([binary],input=stdin,capture_output=True,timeout=30)
        (out/(level+".out")).write_bytes(proc.stdout)
        require(proc.returncode==0 and not proc.stderr,"execution failed "+repr(proc.stderr))
        result=certify(cases,list(map(int,proc.stdout.splitlines())))
        details=out/(level+".bounds.json")
        details.write_text(json.dumps(result["bounds"],indent=2)+"\n",encoding="utf-8")
        report["levels"][level]=dict(flags=flags,artifact=digest(binary),counts=result["counts"],
                                    bounds=digest(details),stdout=sha256(proc.stdout).hexdigest())
        print(level,len(cases),result["counts"],flush=True)
    path=out/"numbers.json"
    path.write_text(json.dumps(report,indent=2)+"\n",encoding="utf-8")
    print(digest(path))


if __name__=="__main__":
    p=ArgumentParser(description=__doc__)
    p.add_argument("--out",type=Path,required=True)
    p.add_argument("--seed",type=int,default=6419)
    a=p.parse_args()
    run(a.out.resolve(),a.seed)
