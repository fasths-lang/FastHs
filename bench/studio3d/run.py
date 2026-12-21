"""Linux single-core measurements against double-precision Bullet and ODE."""
import csv
import hashlib
import io
import json
import os
from pathlib import Path
import platform
import re
from statistics import median
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[2]
HERE = ROOT/"bench/studio3d"
FHS = ROOT/"bin/fhs"
CC = os.environ.get("CLANG", "clang")
CXX = os.environ.get("CXX", "clang++")
BULLET = Path(os.environ.get("BULLET_PREFIX", "/usr"))
INC = BULLET/"include/bullet"
LIB = Path(os.environ.get("BULLET_LIB", str(BULLET/"lib"/(platform.machine()+"-linux-gnu"))))
ODE = Path(os.environ.get("ODE_PREFIX", "/usr"))
ODE_LIB = Path(os.environ.get("ODE_LIB", str(ODE/"lib"/(platform.machine()+"-linux-gnu"))))
CASES = ("free_fall", "spheres_floor", "four_box_stacks", "mixed_spinning")
ENGINES = ("FastHs", "Bullet", "ODE")


def run(args, dest):
    env = dict(os.environ, FASTHS_DIR=str(ROOT),
               LD_LIBRARY_PATH=f"{LIB}:{ODE_LIB}:"+os.environ.get("LD_LIBRARY_PATH", ""))
    return subprocess.check_output(args, cwd=dest, text=True, env=env)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def physics(tmp):
    base = ["-O3", "-ffp-contract=off"]
    run([CC, *base, "-c", ROOT/"native/rigid.c", "-o", "rigid.o"], tmp)
    links = ["BulletDynamics", "BulletCollision", "LinearMath"]
    run([CXX, "-std=c++17", *base, "-DBT_USE_DOUBLE_PRECISION", "-I"+str(INC), "-I"+str(ODE/"include"),
         HERE/"physics.cpp", "rigid.o", "-L"+str(LIB), *["-l"+s+"-float64" for s in links],
         "-L"+str(ODE_LIB), "-lode", "-o", "physics"], tmp)
    rows = list(csv.DictReader(io.StringIO(run(["./physics"], tmp))))
    assert len(rows) == len(CASES)*len(ENGINES)*9
    results = {}
    for case, label in enumerate(CASES):
        groups = {}
        for trial in range(9):
            order = [a["engine"] for a in rows if a["case"] == str(case) and a["run"] == str(trial)]
            assert order == [ENGINES[(trial+j)%3] for j in range(3)]
        for name in ENGINES:
            r = [a for a in rows if a["case"] == str(case) and a["engine"] == name]
            assert [int(a["run"]) for a in r] == list(range(9))
            assert all(int(a["bodies"]) == (576 if case < 2 else 256) for a in r)
            ns = [int(a["ns"]) for a in r]
            assert min(ns) > 0
            groups[name] = dict(ns=ns, median_ms=median(ns)/1e6,
                                max_y_error_m=max(float(a["max_height_error_m"]) for a in r))
        groups["ratio"] = groups["FastHs"]["median_ms"]/groups["Bullet"]["median_ms"]
        groups["ode_ratio"] = groups["FastHs"]["median_ms"]/groups["ODE"]["median_ms"]
        groups["bodies"] = int(r[0]["bodies"])
        results[label] = groups
    return dict(hz=120, steps=240, iterations=10, precision="float64", sleeping=False,
                warmups=1, trials=9, cases=results,
                order="FastHs, Bullet, ODE, rotate left each trial",
                ode_sha256=digest(ODE_LIB/"libode.so"),
                bullet_sha256={s:digest(LIB/("lib"+s+"-float64.so")) for s in links})


def render(tmp):
    command = [FHS, "-O2", "--recursion-limit=4096", HERE/"Render.hs",
               ROOT/"native/viewport.c", "-o", "render"]
    run(command, tmp)
    triangles, *samples = map(int, run(["./render"], tmp).split())
    assert triangles == 2868 and len(samples) == 42 and min(samples) > 0
    old, new = [], []
    for i in range(21):
        a, b = samples[2*i:2*i+2]
        old.append(b if i%2 else a)
        new.append(a if i%2 else b)
    first, second = [(tmp/name).read_bytes() for name in ("old.rgba", "new.rgba")]
    assert len(first) == len(second) == 960*540*4
    assert len(set(first[::4])) > 12 and len(set(second[::4])) > 12
    different = [j for j in range(0,len(first),4) if first[j:j+4]!=second[j:j+4]]
    def boundary(data, j):
        neighbours = []
        if j//4%960: neighbours.append(j-4)
        if j//4%960!=959: neighbours.append(j+4)
        if j>=3840: neighbours.append(j-3840)
        if j+3840<len(data): neighbours.append(j+3840)
        return any(data[j:j+4]!=data[n:n+4] for n in neighbours)
    assert all(boundary(first,i) or boundary(second,i) for i in different)
    assert len(different) < 960*540*.001
    return dict(size=[960,540], triangles=triangles, warmups=1, trials=21,
                edge_pixels_different=len(different), reference_ns=old, viewport_ns=new,
                reference_ms=median(old)/1e6, viewport_ms=median(new)/1e6,
                ratio=median(new)/median(old))


def main():
    cpu = int(os.environ.get("BENCH_CPU", min(os.sched_getaffinity(0))))
    os.sched_setaffinity(0,{cpu})
    folder = ROOT/"build/studio3d"
    folder.mkdir(parents=True,exist_ok=True)
    with tempfile.TemporaryDirectory(dir=folder) as name:
        tmp = Path(name)
        header = (INC/"LinearMath/btScalar.h").read_text()
        version = re.search(r"#define\s+BT_BULLET_VERSION\s+(\d+)", header)
        ode_version = re.search(r'#define\s+dODE_VERSION\s+"([\d.]+)"',
                                (ODE/"include/ode/version.h").read_text())
        files = ["native/rigid.c","native/viewport.c","lib/Graphics/Mesh.hs",
                 "lib/Graphics/Viewport.hs","lib/Graphics/Scene.hs","bench/studio3d/physics.cpp",
                 "bench/studio3d/Render.hs","bench/studio3d/run.py"]
        result = dict(cpu=re.search(r"model name\s*:\s*(.*)", Path("/proc/cpuinfo").read_text())[1],
                      logical_cpu=cpu, os=platform.release(), bullet=int(version[1]), ode=ode_version[1],
                      clang=run([CC,"--version"],tmp).splitlines()[0],
                      cxx=run([CXX,"--version"],tmp).splitlines()[0],
                      fhs=run([FHS,"--version"],tmp).strip(), fhs_sha256=digest(FHS),
                      inputs={s:digest(ROOT/s) for s in files}, physics=physics(tmp), raster=render(tmp))
    output = folder/"results.json"
    output.write_text(json.dumps(result,indent=2)+"\n",encoding="utf-8")
    for label, record in result["physics"]["cases"].items():
        print(label, *(f"{name} {record[name]['median_ms']:.4f} ms" for name in ENGINES))
    rec=result["raster"]
    print("raster",rec["viewport_ms"],rec["reference_ms"],rec["ratio"],rec["edge_pixels_different"])


if __name__ == "__main__":
    main()
