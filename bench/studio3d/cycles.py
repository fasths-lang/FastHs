"""Pinned CPU path tracing comparison on a diffuse, single-light triangle scene.

Measure the in-memory renderer calls. Read back scene-linear pixels through
EXR after timing because Render Result does not expose the pixel array.
"""
import ctypes as ct
import hashlib
import json
import math
import os
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
SCALE = int(os.environ.get("TRACE_SCALE", "1"))
if SCALE not in (1, 2):
    raise ValueError("TRACE_SCALE must be 1 or 2")
WIDTH, HEIGHT, SPP = 192*SCALE, 108*SCALE, 16
LIGHT = (-1, 4, 1)
SIZE, RADIANCE, U = 2, 12, .73


def launch():
    cpu = int(os.environ.get("BENCH_CPU", min(os.sched_getaffinity(0))))
    os.sched_setaffinity(0, {cpu})
    out = ROOT/"build/studio3d"
    out.mkdir(exist_ok=True, parents=True)
    clang = os.environ.get("CLANG", "clang")
    with tempfile.TemporaryDirectory(dir=out) as tmp:
        lib = Path(tmp)/"trace.so"
        result = Path(tmp)/"timings.json"
        subprocess.run([clang, "-O3", "-ffp-contract=off", "-fPIC", "-shared",
                        ROOT/"native/pathtrace.c", "-o", lib], check=True)
        subprocess.run([os.environ.get("BLENDER", "blender"), "-b", "--factory-startup", "-t", "1",
                        "--python-exit-code", "1", "--python", Path(__file__).resolve(),
                        "--", lib, result], check=True,
                       env=dict(os.environ, OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1"))
        report = json.loads(result.read_text())
        report.update(logical_cpu=cpu,
                      cpu=next(line.split(":", 1)[1].strip()
                               for line in Path("/proc/cpuinfo").read_text().splitlines()
                               if line.startswith("model name")),
                      clang=subprocess.check_output([clang, "--version"], text=True).splitlines()[0],
                      inputs={s: hashlib.sha256((ROOT/s).read_bytes()).hexdigest()
                              for s in ("bench/studio3d/cycles.py", "native/pathtrace.c")})
        (out/"cycles.json").write_text(json.dumps(report, indent=2, allow_nan=False)+"\n")
        print(report["median_ms"], report["error"])


def scene_meshes():
    grey = (.57, .57, .57)
    yield grey, [(-9, 0, 8), (9, 0, 8), (9, 0, -4), (-9, 0, -4)], [(0, 1, 2), (0, 2, 3)]
    yield grey, [(-9, 0, -4), (9, 0, -4), (9, 9, -4), (-9, 9, -4)], [(0, 1, 2), (0, 2, 3)]
    for x, h, z, color in [(-1, 2, -.4, (.07, .63, .42)), (1, 1.2, .3, (.81, .23, .06))]:
        p = [(x+(.64 if i & 1 else -.64), h if i & 2 else 0, z+(.64 if i & 4 else -.64))
             for i in range(8)]
        quads = [(0, 2, 3, 1), (4, 5, 7, 6), (0, 4, 6, 2), (1, 3, 7, 5),
                 (0, 1, 5, 4), (2, 6, 7, 3)]
        yield color, p, [t for a, b, c, d in quads for t in ((a, b, c), (a, c, d))]


def setup():
    bpy.ops.wm.read_factory_settings(use_empty=True)
    scene = bpy.context.scene
    scene.render.engine = "CYCLES"
    scene.render.resolution_x, scene.render.resolution_y = WIDTH, HEIGHT
    scene.render.resolution_percentage = 100
    scene.render.image_settings.file_format = "OPEN_EXR"
    scene.render.image_settings.color_depth = "32"
    scene.render.use_persistent_data = False
    c = scene.cycles
    c.device, c.samples, c.max_bounces = "CPU", SPP, 2
    c.use_denoising = c.use_adaptive_sampling = False
    c.pixel_filter_type = "BOX"
    c.sample_clamp_indirect = 0
    scene.world = None
    cam = bpy.data.cameras.new("Camera")
    cam.sensor_fit, cam.lens = "HORIZONTAL", cam.sensor_width/(2*U)
    scene.camera = bpy.data.objects.new("Eye", cam)
    scene.collection.objects.link(scene.camera)
    scene.camera.location = (0, 1.35, 5)
    lamp = bpy.data.lights.new("Emitter", "AREA")
    lamp.shape, lamp.size = "SQUARE", SIZE
    lamp.energy = RADIANCE*math.pi*SIZE**2
    light = bpy.data.objects.new("Lamp", lamp)
    light.location, light.rotation_euler.x = LIGHT, -math.pi/2
    scene.collection.objects.link(light)
    rows = []
    for color, vertices, faces in scene_meshes():
        mesh = bpy.data.meshes.new("Mesh")
        mesh.from_pydata(vertices, [], faces)
        obj = bpy.data.objects.new("Object", mesh)
        scene.collection.objects.link(obj)
        material = bpy.data.materials.new("Diffuse")
        material.use_nodes = True
        nodes = material.node_tree
        nodes.nodes.clear()
        bsdf = nodes.nodes.new("ShaderNodeBsdfDiffuse")
        bsdf.inputs["Color"].default_value = (*color, 1)
        bsdf.inputs["Roughness"].default_value = 0
        output = nodes.nodes.new("ShaderNodeOutputMaterial")
        nodes.links.new(bsdf.outputs[0], output.inputs[0])
        mesh.materials.append(material)
        for a, b, d in faces:
            rows.append([0, *vertices[a], *vertices[b], *vertices[d], *color, 1, 0])
    return scene, rows


def compare(path, report):
    assert len(os.sched_getaffinity(0)) == 1
    scene, rows = setup()
    trace = ct.CDLL(path).hs3_trace
    trace.argtypes, trace.restype = [ct.c_int64]*5, ct.c_int64
    n = len(rows)
    offset = 28+34*n
    data = np.zeros(offset+3*WIDTH*HEIGHT, dtype=np.float64)
    data[:28] = [*scene.camera.location, U, 0, 0, 0, U*HEIGHT/WIDTH, 0, 0, 0, -1, 0, 0,
                 *LIGHT, SIZE, 1, 1, 1, RADIANCE, 0, SPP, 3, 0, HEIGHT, 319]
    data[28:28+15*n] = np.asarray(rows).ravel()
    samples = {"Cycles": [], "FastHs": []}
    for j in range(-1, 6):
        scene.cycles.seed = 320+j
        data[27] = scene.cycles.seed
        for name in (list(samples) if j%2 else list(reversed(samples))):
            start = time.perf_counter_ns()
            if name == "Cycles":
                assert "FINISHED" in bpy.ops.render.render(write_still=False)
            else:
                assert trace(data.ctypes.data, len(data), n, WIDTH, HEIGHT)
            elapsed = time.perf_counter_ns()-start
            if j >= 0:
                samples[name].append(elapsed)
    exr = report.with_suffix(".exr")
    bpy.data.images["Render Result"].save_render(str(exr), scene=scene)
    image = bpy.data.images.load(str(exr))
    pixels = np.empty(4*WIDTH*HEIGHT, dtype=np.float32)
    image.pixels.foreach_get(pixels)
    reference = pixels.reshape(HEIGHT, WIDTH, 4)[::-1, :, :3]
    native = data[offset:].reshape(HEIGHT, WIDTH, 3)/SPP
    def blocks(a):
        return a.reshape(HEIGHT//12, 12, WIDTH//12, 12, 3).mean(axis=(1, 3))
    error = dict(cycles_mean=float(reference.mean()), native_mean=float(native.mean()),
                 relative_l1=float(abs(reference-native).mean()/reference.mean()),
                 relative_l1_12px_blocks=float(abs(blocks(reference)-blocks(native)).mean()/reference.mean()))
    print(error, flush=True)
    assert reference.mean() > .01 and native.mean() > .01
    assert error["relative_l1"] < .25, error
    assert error["relative_l1_12px_blocks"] < .08, error
    ms = {k: statistics.median(v)/1e6 for k, v in samples.items()}
    result = dict(blender=bpy.app.version_string, build=bpy.app.build_hash.decode(),
                  width=WIDTH, height=HEIGHT, spp=SPP, triangles=n, device="CPU", threads=1,
                  indirect_bounces=2, warmups=1, trials=6, nanoseconds=samples, median_ms=ms, error=error,
                  seeds=[320,321,322,323,324,325], comparison_seed=325,
                  timing="Cycles bpy.ops.render.render vs hs3_trace. Excludes scene creation and file I/O.")
    report.write_text(json.dumps(result, allow_nan=False))


if __name__ == "__main__":
    if "--" in sys.argv:
        import bpy
        import numpy as np
        compare(sys.argv[-2], Path(sys.argv[-1]))
    else:
        launch()
