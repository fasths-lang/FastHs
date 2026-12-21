"""Alternating, hardware-only Cycles and WebGPU renders of the same scene.

Use the Blender Python interpreter for scene construction and EXR readback.
Only the browser can launch the regular Studio WebGPU worker.
"""
import hashlib
from array import array
import importlib.util
import json
import math
import os
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
OUT = ROOT/"build/studio3d"
PAGE = OUT/"FastHs-Studio.html"
DXR = os.environ.get("STUDIO_DXR") == "1"
DEVICES = os.environ.get("CYCLES_DEVICES", "OPTIX,CUDA").split(",")
CASES = [("boxes", 384, 216, 16), ("boxes", 960, 540, 32), ("knots", 960, 540, 32),
         ("knots", 1920, 1080, 64)]
CAMERA = [-.30, -.18, -.06, .06, .18, .30]


def knots():
    # Two closed trefoil tubes, deliberately stressing the BVH with many
    # short triangles and overlapping axis-aligned boxes.
    for index, color in enumerate(((.08, .62, .59), (.88, .32, .09))):
        vertices, faces = [], []
        m, n = 160, 16
        for i in range(m):
            t = math.tau*i/m
            sin, cos = math.sin, math.cos
            p = np.array([2.52*index-1.26 + .37*(sin(t)+2*sin(2*t)),
                          1.35+.37*(cos(t)-2*cos(2*t)), -.47*sin(3*t)])
            axis = np.array([.37*(cos(t)+4*cos(2*t)), .37*(-sin(t)+4*sin(2*t)), -1.41*cos(3*t)])
            axis /= np.linalg.norm(axis)
            u = np.cross(axis, [0., 0., 1.])
            u /= np.linalg.norm(u)
            v = np.cross(axis, u)
            for j in range(n):
                a = math.tau*j/n
                vertices.append(tuple(p+.172*(u*cos(a)+v*sin(a))))
                x, y = i*n, (i+1)%m*n
                k = (j+1)%n
                faces.extend([(x+j, x+k, y+k), (x+j, y+k, y+j)])
        yield color, vertices, faces


def compare(case, width, height, samples, tmp):
    # Import the exact diffuse shader, lens and lamp from the CPU benchmark.
    spec = importlib.util.spec_from_file_location("studio_diffuse", HERE/"cycles.py")
    common = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(common)
    common.bpy = bpy
    common.WIDTH, common.HEIGHT, common.SPP = width, height, samples
    if case == "knots":
        room = list(common.scene_meshes())[:2]
        common.scene_meshes = lambda: room+list(knots())
    scene, rows = common.setup()
    scene.render.use_persistent_data = True
    scene.cycles.device = "GPU"
    pref = bpy.context.preferences.addons["cycles"].preferences
    names = {}
    for kind in DEVICES:
        if kind not in ("CUDA", "OPTIX", "HIP", "METAL"):
            raise ValueError("Unsupported hardware device")
        pref.compute_device_type = kind
        devices = [d for d in pref.get_devices_for_type(kind) if d.type == kind]
        if len(devices) != 1:
            raise RuntimeError(f"Expected exactly one {kind} GPU, found {len(devices)}")
        names[kind] = devices[0].name
    def choose(kind):
        pref.compute_device_type = kind
        for device in pref.devices:
            device.use = device.type == kind
        assert [d.type for d in pref.devices if d.use] == [kind]

    source = tmp/"scene.json"
    raw = tmp/"gpu.rgba32"
    header = [*scene.camera.location, common.U, 0, 0, 0, common.U*height/width, 0, 0, 0, -1, 0, 0,
              *common.LIGHT, common.SIZE, 1, 1, 1, common.RADIANCE, 0, samples, 3, 0, height, 319]
    source.write_text(json.dumps(dict(width=width, height=height, header=header, samples=samples,
                                      geometry=np.asarray(rows).ravel().tolist()), allow_nan=False))
    def cycles(seed):
        scene.cycles.seed = seed
        start = time.perf_counter_ns()
        if "FINISHED" not in bpy.ops.render.render(write_still=False):
            raise RuntimeError("Cycles render failed")
        return (time.perf_counter_ns()-start)/1e6

    timings, first, errors = {}, {}, {}
    native = None
    if DXR:
        sys.path.insert(0, str(ROOT/"tools"))
        from studio3d_dxr import Frame
        data = array("d", header+np.asarray(rows).ravel().tolist())
        start = time.perf_counter_ns()
        native = Frame(width,height,len(rows),0,data)
        first["dxr_setup_ms"] = (time.perf_counter_ns()-start)/1e6
        names["DXR"] = native.device
    for kind in DEVICES:
        choose(kind)
        # Keep each Cycles backend warm for the whole block. Changing the
        # backend per frame invalidates its persistent render session.
        block = {kind: [], "WebGPU": []}
        if native:
            block["DXR"] = []
            if native.device != names[kind]:
                raise RuntimeError("DXR and Cycles selected different adapters")
        with subprocess.Popen([os.environ.get("NODE","node"), HERE/"gpu_frame.cjs", PAGE],
                              stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as driver:
            try:
                for j in range(-1, 6):
                    eye = CAMERA[j] if j>=0 else 0
                    scene.camera.location.x = eye
                    if native:
                        native.data[0] = eye
                    order = list(block)
                    shift = j%len(order)
                    for backend in order[shift:]+order[:shift]:
                        if backend == kind:
                            ms = cycles(320+j)
                        elif backend == "DXR":
                            start = time.perf_counter_ns()
                            result = native.render(samples,320+j)
                            ms = (time.perf_counter_ns()-start)/1e6
                        else:
                            job = dict(scene=str(source) if j==-1 else None, seed=320+j, eye=eye,
                                       dump=str(raw) if j==5 else None)
                            driver.stdin.write(json.dumps(job)+"\n")
                            driver.stdin.flush()
                            answer = json.loads(driver.stdout.readline())
                            ms = answer["ms"]
                            names["WebGPU"] = answer["adapter"]
                            names["browser"] = answer["browser"]
                        if j==-1:
                            first.setdefault(kind, {})[backend] = ms
                        else:
                            block[backend].append(ms)
            finally:
                driver.stdin.close()
                if driver.wait(timeout=20) != 0:
                    raise RuntimeError("GPU frame driver failed")
        exr = tmp/(kind+".exr")
        bpy.data.images["Render Result"].save_render(str(exr), scene=scene)
        image = bpy.data.images.load(str(exr))
        pixels = np.empty(4*width*height, dtype=np.float32)
        image.pixels.foreach_get(pixels)
        reference = pixels.reshape(height,width,4)[::-1,:,:3]
        bpy.data.images.remove(image)
        actual = np.fromfile(raw, dtype="<f4").reshape(height,width,4)
        assert np.all(actual[:,:,3] == 1) and np.isfinite(actual).all()
        rendered = actual[:,:,:3]/samples
        def blocks(x):
            return x.reshape(height//12,12,width//12,12,3).mean(axis=(1,3))
        mean = reference.mean()
        assert mean > .01 and rendered.mean() > .01
        err = dict(cycles_mean=float(mean), studio_mean=float(rendered.mean()),
                   relative_l1=float(abs(reference-rendered).mean()/mean),
                   relative_l1_12px_blocks=float(abs(blocks(reference)-blocks(rendered)).mean()/mean))
        assert err["relative_l1"] < .25 and err["relative_l1_12px_blocks"] < .08, err
        errors[kind] = err
        if native:
            actual = np.frombuffer(result, dtype=np.float32).reshape(height,width,4)
            assert np.all(actual[:,:,3] == 1) and np.isfinite(actual).all()
            rendered = actual[:,:,:3]/samples
            pair = dict(cycles_mean=float(mean), studio_mean=float(rendered.mean()),
                        relative_l1=float(abs(reference-rendered).mean()/mean),
                        relative_l1_12px_blocks=float(abs(blocks(reference)-blocks(rendered)).mean()/mean))
            assert pair["relative_l1"]<.25 and pair["relative_l1_12px_blocks"]<.08, pair
            errors["DXR_"+kind] = pair
        medians = {k:statistics.median(v) for k,v in block.items()}
        timings[kind] = dict(milliseconds=block,median_ms=medians)
        print("RESULT",case,width,kind,medians,err,flush=True)
    if native:
        native.close()
    return dict(case=case, width=width,height=height,spp=samples,triangles=len(rows),devices=names,
                first_ms=first,timings=timings,errors=errors,scene_sha256=hashlib.sha256(source.read_bytes()).hexdigest())


if __name__ == "__main__":
    if "--" not in sys.argv:
        subprocess.run([os.environ.get("BLENDER","blender"), "-b","--factory-startup","--python-exit-code",
                        "1","--python",Path(__file__).resolve(),"--","gpu"], check=True)
    else:
        import bpy
        import numpy as np
        tests = []
        with tempfile.TemporaryDirectory(dir=OUT) as temp:
            for case in CASES:
                tests.append(compare(*case, Path(temp)))
        inputs = {p.relative_to(ROOT).as_posix():hashlib.sha256(p.read_bytes()).hexdigest()
                  for p in (HERE/"gpu_frame.cjs",HERE/"gpu_cycles.py",HERE/"cycles.py",PAGE)}
        if DXR:
            for k in ("native/studio_dxr.cpp","native/studio_dxr.hlsl","native/pathtrace.c",
                      "tools/studio3d_dxr.py","tools/studio3d_dxr.ps1","build/studio3d/studio_dxr.dll"):
                inputs[k]=hashlib.sha256((ROOT/k).read_bytes()).hexdigest()
        report = dict(blender=bpy.app.version_string,build=bpy.app.build_hash.decode(),inputs=inputs,cases=tests,
                      warmups=1,seeds=list(range(320,326)),camera_x=CAMERA,comparison_seed=325,indirect_bounces=2,
                      timing="Rotated order. Cycles persistent data, reused WebGPU worker, optional static DXR. "
                             "WebGPU includes BVH rebuild and upload. DXR reuses its built scene. "
                             "Both include linear readback. EXR and disk I/O excluded.")
        (OUT/"gpu-cycles.json").write_text(json.dumps(report,indent=2,allow_nan=False)+"\n")
