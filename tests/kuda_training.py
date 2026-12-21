"""Same-input device and simulator checks for all non-matrix KUDA entries."""
import argparse
from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import re
import struct
import subprocess

import numpy as np
import kuda_reductions

ROOT = Path(__file__).resolve().parents[1]
GUARD = bytes([0xa5])*64
SEED = 381729
MATRICES = {"mm", "mm_bias_relu", "mm_micro"}
REDUCTIONS = {name: len(ops) for name, ops in kuda_reductions.OPS.items()}
EPS = float(np.float32(1e-6))


def require(ok, message):
    if not ok:
        raise ValueError(message)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def ptx_checks(data, archive, names):
    require(data in archive, "the linked archive does not contain this PTX")
    entries = re.findall(r"^\.visible \.entry (\w+)\((.*?)^}", data.decode(), re.M | re.S)
    names = set(names) | MATRICES
    require(len(entries) == len(names) and {n for n,_ in entries} == names, "entry coverage")
    word = {"bar.sync":"B", "st.shared":"W", "ld.shared":"R", "shfl.sync.down.b32":"S"}
    phases = {}
    for name, body in entries:
        if name in MATRICES:
            continue
        require("atom." not in body and "bar.arrive" not in body, name+" synchronization")
        observed = "".join(word[token] for token in re.findall(
            r"\b(bar\.sync|st\.shared|ld\.shared|shfl\.sync.down.b32)\b", body))
        expected = "BSSSSSWBRSSSSSWBR"*REDUCTIONS.get(name, 0)
        require(observed == expected, name+" reduction phases")
        if expected:
            require(len(re.findall(r"bar\.sync\s+0;",body)) == expected.count("B"), name+" barrier id")
            phases[name] = kuda_reductions.validate(name,body)
            phases[name]["trace"] = observed
            kuda_reductions.controls(name,body)
    return phases


@dataclass
class Trial:
    name: str
    blocks: int
    args: list
    # Index of original allocation -> (FP64 mathematical reference, error budget).
    expected: dict

    def serialize(self, stream):
        stream.write(struct.pack("<32sII",self.name.encode(),self.blocks,len(self.args)))
        previous = {}
        for i, arg in enumerate(self.args):
            if isinstance(arg,np.ndarray):
                if id(arg) in previous:
                    stream.write(struct.pack("<II",2,previous[id(arg)]))
                else:
                    previous[id(arg)] = i
                    require(arg.dtype in (np.dtype("<f4"),np.dtype("<u2")), "unsupported array")
                    stream.write(struct.pack("<II",1,arg.nbytes))
                    stream.write(arg.tobytes())
            elif arg is None:
                stream.write(struct.pack("<II",3,0))
            elif isinstance(arg,int):
                stream.write(struct.pack("<Ii",0,arg))
            else:
                stream.write(struct.pack("<If",0,arg))
        require(self.expected and self.expected.keys() <= set(previous.values()), self.name+" outputs")

    def check(self, stream):
        seen = set()
        results = []
        for i, arg in enumerate(self.args):
            if not isinstance(arg,np.ndarray) or id(arg) in seen:
                continue
            seen.add(id(arg))
            require(stream.read(64)==GUARD,self.name+" leading guard")
            data = stream.read(arg.nbytes)
            require(len(data)==arg.nbytes and stream.read(64)==GUARD,self.name+" trailing guard")
            if i not in self.expected:
                require(data==arg.tobytes(),self.name+" changed read-only argument "+str(i))
                continue
            ref, budget = self.expected[i]
            actual = np.frombuffer(data,"<f4").reshape(ref.shape)
            finite = np.isfinite(ref)
            require(np.all(actual[~finite]==ref[~finite]),self.name+" nonfinite classification")
            diff = np.abs(actual[finite].astype("d")-ref[finite])
            allowance = np.broadcast_to(budget,ref.shape)[finite]
            require(np.all(np.isfinite(diff)) and np.all(np.isfinite(allowance)) and
                    np.all(diff<=allowance),f"{self.name} arg {i} budget exceeded, max {diff.max(initial=0)}")
            if self.name=="softmax":
                require(np.all(actual>=0) and np.all(np.abs(actual.sum(axis=1,dtype="d")-1)<2e-5),
                        "softmax normalization")
            if self.name=="metrics":
                require(np.all(actual[:,1]==ref[:,1]), "top-1 tie-breaking")
            if self.name=="rope_neox_part":
                require(np.array_equal(actual[:,64:].view("u4"),arg[:,64:].view("u4")), "rotated suffix")
            if np.all(allowance==0):
                require(data==ref.astype("<f4").tobytes(),self.name+" expected identical bits")
            fraction = np.divide(diff, allowance, out=np.zeros_like(diff), where=allowance>0)
            results.append(dict(argument=i, lanes=actual.size, special=int((~finite).sum()),
                                max_error=float(diff.max(initial=0)), max_fraction=float(fraction.max(initial=0))))
        return results


def out(x):
    return np.full(x.shape, np.nan, "<f4")


def spec(x, atol=3e-6, rtol=3e-5):
    x = np.asarray(x, dtype="d")
    return x, atol+rtol*np.where(np.isfinite(x),np.abs(x),0.)


def exact(x):
    return np.asarray(x,dtype="d"), 0.


def blocks(n):
    return (n+127)//128


def softmax(x):
    ex = np.exp(x-x.max(axis=-1,keepdims=True))
    return ex/ex.sum(axis=-1,keepdims=True)


def trials():
    rng = np.random.Generator(np.random.PCG64(SEED))

    def sample(*shape):
        return rng.uniform(-1,1,size=shape).astype("<f4")

    # Both sides of warp, block and float4 boundaries, plus an extra row block.
    for n in (1,31,32,33,127,128,129,512,513,65539):
        a,b,g = sample(n),sample(n),sample(n)
        x,y,d = (v.astype("d") for v in (a,b,g))
        for name,ref in (("vec_add",x+y),("vec_mul",x*y)):
            # Qwen uses the left input as an output for residual additions.
            dst = a if n%2 else out(a)
            yield Trial(name,blocks(n),[a,b,dst,n],{0 if dst is a else 2:exact(ref.astype("f"))})
        s = 1/(1+np.exp(-x))
        yield Trial("silu_mul",blocks(n),[a,b,b,n],{1:spec(x*s*y)})
        yield Trial("sigmoid_mul",blocks(n),[a,b,a,n],{0:spec(x/(1+np.exp(-y)))})
        yield Trial("silu_backward",blocks(n),[a,b,g,out(a),out(a),n],
                    {3:spec(d*y*s*(1+x*(1-s))),4:spec(d*x*s)})
        m,v = sample(n),np.abs(sample(n))
        m1 = .9*m.astype("d")+.1*d
        v1 = .999*v.astype("d")+.001*d*d
        w = x-.001*(m1/.1)/(np.sqrt(v1/.001)+1e-8)
        yield Trial("adam_update",blocks(n),[a,g,m,v,n,.001,.1,.001],
                    {0:spec(w),2:spec(m1),3:spec(v1)})
    for rows in (1,11,12,128,129):
        a = sample(rows,rows)
        mask = np.triu(np.ones_like(a,dtype=bool),1)
        yield Trial("scaled_causal",blocks(rows*rows),[a,rows,.25],
                    {0:exact(np.where(mask,-np.inf,a.astype("d")*.25))})
    for r,c in ((9,1),(129,7),(9,31),(9,32),(9,33),(9,127),(9,128),(9,129),(9,512),(9,513),(9,2048)):
        a,g,b = sample(r,c), sample(r,c),sample(c)
        a[0] = 0.
        if c > 1:
            a[1,0] = a[1,-1] = 2.
        x,dy,weight = (v.astype("d") for v in (a,g,b))
        inv = 1/np.sqrt(np.mean(x*x,axis=1,keepdims=True)+EPS)
        derivative = inv*(weight*dy-x*np.mean(x*dy*weight,axis=1,keepdims=True)*inv**2)
        yield Trial("rmsnorm",r,[a,b,a,r,c,EPS],{0:spec(x*inv*weight)})
        yield Trial("rms_backward",blocks(r),[a,b,g,out(a),r,c,EPS],{3:spec(derivative,2e-5)})
        z = a.copy()
        if c>1:
            z[2,1:] = -np.inf
            z[3,0] = 1000
            z[4,-1] = -1000
        scores = z.astype("d")
        p = softmax(scores)
        yield Trial("softmax",r,[z,out(z),r,c],{1:spec(p,1e-7)})
        labels = np.arange(r,dtype="<f4")%c
        labels[:9] = (0,c-1,0,-1,c,np.nan,np.inf,-np.inf,.5)
        stats = np.full((r,2),np.inf,"d")
        stats[:,1] = scores.argmax(axis=1)
        for j in range(r):
            y = float(labels[j])
            if 0<=y<c and y.is_integer():
                high = scores[j].max()
                stats[j,0] = high-scores[j,int(y)]+np.log(np.exp(scores[j]-high).sum())
        yield Trial("metrics",r,[z,labels,out(stats),r,c],{2:spec(stats,8e-6)})
        prob = p.astype("<f4")
        pp = prob.astype("d")
        delta = pp*(dy-np.sum(pp*dy,axis=1,keepdims=True))*.25
        yield Trial("softmax_backward",blocks(r),[prob,g,out(a),r,c,.25],{2:spec(delta)})
        yield Trial("ce_backward",blocks(r*c),[prob,labels,r,c],
                    {0:spec((pp-(labels[:,None]==np.arange(c)))/r,1e-8)})
    yield from qwen(sample)

def qwen(sample):
    for t in (1,9,128):
        pair = sample(t,8,2,256)
        n = t*2048
        q,gate = pair[:,:,0].copy(),pair[:,:,1].copy()
        yield Trial("unpack_qgate",blocks(n),[pair,out(q),out(gate),n,256],
                    {1:exact(q),2:exact(gate)})
        k,v = sample(t,2,256), sample(t,2,256)
        for heads,src in ((8,q),(2,k)):
            x = src.reshape(-1,256)
            ref = x.astype("d")
            angle = np.repeat(np.arange(t),heads)[:,None]*1e7**(-np.arange(32)/32)
            rotated = (ref[:,:32]+1j*ref[:,32:64])*np.exp(1j*angle)
            ref[:,:32],ref[:,32:64] = rotated.real,rotated.imag
            yield Trial("rope_neox_part",blocks(t*heads*32),[x,t*heads,256,heads,0,1e7,64],
                        {0:spec(ref,4e-5)})
        key = np.repeat(k.astype("d"),4,axis=1)
        value = np.repeat(v.astype("d"),4,axis=1)
        dots = np.einsum("thd,jhd->thj",q.astype("d"),key)/16
        mask = np.arange(t)[None,None,:] > np.arange(t)[:,None,None]
        scores = np.where(mask,-np.inf,dots)
        yield Trial("gqa_scores",blocks(scores.size),[q,k,out(scores),t],{2:spec(scores,4e-6)})
        p = softmax(scores).astype("<f4")
        ref = np.einsum("thj,jhd->thd",p.astype("d"),value)
        yield Trial("gqa_out",blocks(n),[p,v,out(q),t],{2:spec(ref,3e-6)})
        weights = (sample(13,2048).view("<u4")>>16).astype("<u2")
        ids = ((np.arange(t)*7+12)%13).astype("<f4")
        ref = (weights[ids.astype(int)].astype("<u4")<<16).view("<f4")
        yield Trial("embed_bf16",blocks(n),[weights,ids,out(ref),n],{2:exact(ref)})
    for t,c,snapshot in ((1,127,False),(3,129,True),(8,6144,False)):
        a,state,w = sample(t,c),sample(c,3),sample(c,4)
        series = np.concatenate([state.T,a],axis=0).astype("d")
        windows = np.lib.stride_tricks.sliding_window_view(series,4,axis=0)
        values = (windows*w).sum(axis=-1)
        outputs = {0:spec(values/(1+np.exp(-values))),1:exact(series[-3:].T)}
        snap = None
        if snapshot:
            snap = out(windows[:-1,:,1:])
            outputs[4] = exact(windows[:-1,:,1:])
        yield Trial("ssm_conv_silu",blocks(c),[a,state,w,a,snap,t,c,4],outputs)
    for t,hk,hv,s,snapshot in ((1,2,2,7,False),(5,2,4,33,True),(128,16,16,128,False)):
        qkv = sample(t,2*hk+hv,s)
        alpha,beta,dt,decay = sample(t,hv),sample(t,hv),sample(hv),-np.abs(sample(hv))
        alpha[0,0] = 24.0
        state = sample(hv,s,s)
        current = state.astype("d")
        ref = np.empty((t,hv,s),"d")
        history = []
        for j in range(t):
            rows = qkv[j].astype("d")
            q,k,v = np.split(rows,[hk,2*hk])
            q = q/np.sqrt(np.sum(q*q,axis=1,keepdims=True)+EPS)
            k = k/np.sqrt(np.sum(k*k,axis=1,keepdims=True)+EPS)
            q,k = q[np.arange(hv)%hk],k[np.arange(hv)%hk]
            x = alpha[j].astype("d")+dt
            softplus = np.where(x>20,x,np.logaddexp(0,x))
            current *= np.exp(softplus*decay)[:,None,None]
            gain = 1/(1+np.exp(-beta[j].astype("d")))
            correction = (v-np.einsum("hji,hi->hj",current,k))*gain[:,None]
            current += np.einsum("hj,hi->hji",correction,k)
            ref[j] = np.einsum("hji,hi->hj",current,q)/np.sqrt(s)
            if snapshot and j+1<t:
                history.append(current.copy())
        snap = None
        outputs = {5:spec(current,2e-5),6:spec(ref,2e-5)}
        if snapshot:
            snap = out(np.stack(history))
            outputs[7] = spec(np.stack(history),2e-5)
        yield Trial("gdn_step",blocks(hv*s),[qkv,alpha,beta,dt,decay,state,out(ref),snap,t,hk,hv,s,EPS],outputs)


def check_stream(jobs, stream):
    records = [dict(name=job.name, blocks=job.blocks, outputs=job.check(stream)) for job in jobs]
    require(not stream.read(1), "trailing data")
    return records


def run(folder, replay):
    jobs = list(trials())
    names = sorted({j.name for j in jobs})
    archive = ROOT/"build/libkuda.a"
    app = ROOT/"build/kuda-training"
    ptx, source = folder/"kernels.ptx",folder/"input.bin"
    if not replay:
        folder.mkdir(parents=True, exist_ok=False)
        subprocess.run([os.environ.get("CLANG","clang"),"-O3","-nocudainc","-nocudalib","--cuda-device-only",
                        "--cuda-gpu-arch=sm_70","-S","rt/kuda/kernels.cu","-o",ptx],cwd=ROOT,check=True)
        with source.open("xb") as stream:
            stream.write(struct.pack("<I",len(jobs)))
            for job in jobs:
                job.serialize(stream)
    else:
        import tempfile
        with tempfile.TemporaryFile() as stream:
            stream.write(struct.pack("<I",len(jobs)))
            for job in jobs:
                job.serialize(stream)
            stream.seek(0)
            require(hashlib.file_digest(stream,"sha256").hexdigest()==sha(source),"different inputs")
    phases = ptx_checks(ptx.read_bytes(),archive.read_bytes(),names)
    def hashes():
        return {p.name:sha(p) for p in (ptx,source,app,archive,Path(__file__),
                                         Path(kuda_reductions.__file__),ROOT/"tests/kuda_training.c")}
    report = dict(files=hashes(),phases=phases,seed=SEED,entries=names,trials=len(jobs),runs={})
    for mode in ("cpu","cuda","cuda-repeat"):
        path = folder/(mode+".bin")
        device = folder/(mode+".log")
        if not replay:
            with source.open("rb") as data,path.open("xb") as capture,device.open("xb") as log:
                subprocess.run([app],env={**os.environ,"FASTHS_KUDA":mode.split("-")[0]},stdin=data,
                               stdout=capture,stderr=log,check=True,timeout=180)
        with path.open("rb") as stream:
            records = check_stream(jobs,stream)
        device_name = device.read_text().strip()
        require(("CPU" in device_name)==(mode=="cpu") and device_name, "device selection")
        report["runs"][mode] = dict(device=device_name,sha256=sha(path),observations=records)
        outputs = [output for r in records for output in r["outputs"]]
        print(device_name,len(names),"entries",len(jobs),"launches",sum(o["lanes"] for o in outputs),
              "lanes",max(o["max_fraction"] for o in outputs),"max fraction",flush=True)
    require(report["runs"]["cuda"]==report["runs"]["cuda-repeat"],"inconsistent CUDA captures")
    require(hashes()==report["files"],"changed executable or inputs")
    target = folder/"report.json"
    if replay:
        require(json.loads(target.read_text())==report,"changed report")
    else:
        target.write_text(json.dumps(report,indent=2,allow_nan=False)+"\n")
    print(sha(target))


if __name__=="__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder",type=Path)
    parser.add_argument("--replay",action="store_true")
    opts = parser.parse_args()
    run(opts.folder.resolve(),opts.replay)
