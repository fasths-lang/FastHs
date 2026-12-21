"""Measure three production paths from one pinned, background Blender process."""
import ctypes as ct
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import statistics
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
SOURCES = ("native/deform.c", "native/rigid.c", "bench/studio3d/blender.py")
NOW = time.perf_counter_ns
I = ct.c_int64


def digest(path):
    with open(path, "rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def launch():
    cpu = int(os.environ.get("BENCH_CPU", min(os.sched_getaffinity(0))))
    os.sched_setaffinity(0, {cpu})
    clang = os.environ.get("CLANG", "clang")
    binary = os.environ.get("BLENDER", "blender")
    folder = ROOT/"build/studio3d"
    folder.mkdir(exist_ok=True, parents=True)
    with tempfile.TemporaryDirectory(dir=folder) as tmp:
        lib = Path(tmp)/"studio.so"
        subprocess.run([clang, "-O3", "-ffp-contract=off", "-fPIC", "-shared",
                        *SOURCES[:2], "-o", lib], cwd=ROOT, check=True)
        subprocess.run([binary, "-b", "--factory-startup", "-t", "1", "--python-exit-code", "1",
                        "--python", Path(__file__).resolve(), "--", lib, Path(tmp)/"out.json"],
                       check=True, env=dict(os.environ, OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1"))
        data = json.loads((Path(tmp)/"out.json").read_text())
        data.update(logical_cpu=cpu, os=platform.release(), native_sha256=digest(lib),
                    cpu=next(s.split(":", 1)[1].strip() for s in Path("/proc/cpuinfo").read_text().splitlines()
                             if s.startswith("model name")),
                    clang=subprocess.check_output([clang, "--version"], text=True).splitlines()[0],
                    inputs={s: digest(ROOT/s) for s in SOURCES})
        (folder/"blender.json").write_text(json.dumps(data, indent=2)+"\n")


def timings(samples):
    result = {key: {"ns": times, "median_ms": statistics.median(times)/1e6} for key, times in samples.items()}
    result["blender_over_native"] = result["Blender"]["median_ms"]/result["FastHs"]["median_ms"]
    return result


def skinning(lib):
    bpy.ops.wm.read_factory_settings(use_empty=True)
    ctx = bpy.context
    # A vertex-only mesh isolates deformation from rebuilding face normals.
    side = 256
    n = side*side
    xyz = np.zeros((n, 3), np.float32)
    xyz[:, 0] = np.tile(np.linspace(-.4, .4, side), side)
    xyz[:, 1] = np.repeat(np.linspace(.05, 1.95, side), side)
    xyz[:, 2] = np.sin(xyz[:, 0]*5)*.15
    mesh = bpy.data.meshes.new("Bind")
    mesh.vertices.add(n)
    mesh.vertices.foreach_set("co", xyz.ravel())
    mesh.update()
    obj = bpy.data.objects.new("Subject", mesh)
    ctx.collection.objects.link(obj)
    arm = bpy.data.armatures.new("Rig")
    rig = bpy.data.objects.new("Rig", arm)
    ctx.collection.objects.link(rig)
    ctx.view_layer.objects.active = rig
    rig.select_set(True)
    bpy.ops.object.mode_set(mode="EDIT")
    parent = None
    for j in range(2):
        b = arm.edit_bones.new("J"+str(j))
        b.head, b.tail, b.parent = (0, j, 0), (0, j+1, 0), parent
        parent = b
    bpy.ops.object.mode_set(mode="OBJECT")
    pose = list(rig.pose.bones)
    for bone in pose:
        bone.rotation_mode = "QUATERNION"
    groups = [obj.vertex_groups.new(name=b.name) for b in pose]
    data = np.zeros(32+14*n, np.float64)
    bones = data[:32].reshape(2, 16)
    bones[:, 0] = [-1, 0]
    bones[1, 2] = 1
    rows = data[32:].reshape(n, 14)
    rows[:, :3] = xyz
    rows[:, 4] = 1
    for k in range(side):
        ids = list(range(k*side, (k+1)*side))
        t = (k+.5)/side
        for j, weight in enumerate([1-t, t]):
            groups[j].add(ids, weight, "REPLACE")
            rows[k*side:(k+1)*side, 7+j] = weight
    modifier = obj.modifiers.new(name="Rig", type="ARMATURE")
    modifier.object = rig
    modifier.use_deform_preserve_volume = False
    ctx.view_layer.update()
    graph = ctx.evaluated_depsgraph_get()
    out = {k: np.empty_like(xyz) for k in ("Blender", "FastHs")}
    samples = {k: [] for k in out}
    error = 0
    for i in range(-3, 31):
        angles = (.31*math.sin(.23*i+.1), .81*math.cos(.17*i))
        rotations = [(math.cos(a/2), 0., 0., math.sin(a/2)) for a in angles]
        for key in (list(out) if i%2 else list(reversed(out))):
            start = NOW()
            if key == "Blender":
                for b, q in zip(pose, rotations):
                    b.rotation_quaternion = q
                ctx.view_layer.update()
                obj.evaluated_get(graph).data.vertices.foreach_get("co", out[key].ravel())
            else:
                for b, q in zip(bones, rotations):
                    b[4:8] = (q[1], q[2], q[3], q[0])
                ok = lib.hs3_skin(data.ctypes.data, len(data), 2, n)
                np.copyto(out[key], rows[:, 11:14], casting="unsafe")
                assert ok
            elapsed = NOW()-start
            if i >= 0:
                samples[key].append(elapsed)
        delta = float(np.max(np.abs(out["Blender"]-out["FastHs"])))
        assert delta < 2e-5 and np.max(np.abs(out["FastHs"]-xyz)) > .01, delta
        error = max(error, delta)
    return dict(vertices=n, bones=2, trials=31, warmups=3, max_component_error=error, **timings(samples))


def subdivision(lib):
    from mathutils.kdtree import KDTree
    bpy.ops.wm.read_factory_settings(use_empty=True)
    ctx = bpy.context
    side = 64
    n = side*side
    def idx(i, j):
        return (i%side)*side+(j%side)
    faces = [(idx(i,j), idx(i+1,j), idx(i+1,j+1), idx(i,j+1))
             for i in range(side) for j in range(side)]
    angles = np.arange(side)*math.tau/side
    u, v = np.repeat(angles, side), np.tile(angles, side)
    xyz = np.column_stack(((2+.51*np.cos(v))*np.cos(u),
                           (2+.51*np.cos(v))*np.sin(u), .51*np.sin(v))).astype(np.float32)
    mesh = bpy.data.meshes.new("Closed quads")
    mesh.from_pydata(xyz.tolist(), [], faces)
    mesh.update()
    obj = bpy.data.objects.new("Torus", mesh)
    ctx.collection.objects.link(obj)
    sub = obj.modifiers.new(name="One level", type="SUBSURF")
    sub.subdivision_type = "CATMULL_CLARK"
    sub.levels = sub.render_levels = 1
    sub.use_limit_surface = False
    ctx.view_layer.update()
    graph = ctx.evaluated_depsgraph_get()
    data = np.zeros(66*n, np.float64)
    data[3*n:7*n] = np.ravel(faces)
    samples = {"Blender": [], "FastHs": []}
    output = {k: np.empty((4*n, 3), np.float32) for k in samples}
    error = 0
    mapping = None
    for i in range(-3, 21):
        xyz[:, 2] = .51*np.sin(v)+.09*np.sin(u*3+i*.23)
        for key in (list(samples) if i%2 else list(reversed(samples))):
            start = NOW()
            if key == "Blender":
                mesh.vertices.foreach_set("co", xyz.ravel())
                mesh.update()
                ctx.view_layer.update()
                result = obj.evaluated_get(graph).data
                result.vertices.foreach_get("co", output[key].ravel())
                assert len(result.vertices) == 4*n and len(result.polygons) == 4*n
            else:
                data[:3*n] = xyz.ravel()
                size = lib.hs3_subdiv(data.ctypes.data, len(data), n, n, 1)
                assert size == 4*n
                np.copyto(output[key].ravel(), data[7*n:19*n], casting="unsafe")
            elapsed = NOW()-start
            if i >= 0:
                samples[key].append(elapsed)
        if mapping is None:
            tree = KDTree(4*n)
            for j, pos in enumerate(output["Blender"]):
                tree.insert(pos, j)
            tree.balance()
            mapping = np.array([tree.find(pos)[1] for pos in output["FastHs"]])
            assert len(set(mapping)) == 4*n
            # Compare all output faces without relying on either vertex numbering.
            native = mapping[data[25*n:41*n].astype(np.int32).reshape(-1,4)]
            assert {tuple(sorted(f)) for f in native} == {
                tuple(sorted(poly.vertices)) for poly in result.polygons}
        delta = float(np.max(np.abs(output["Blender"][mapping]-output["FastHs"])))
        assert delta < 2e-5, delta
        error = max(error, delta)
    return dict(input_quads=n, output_quads=4*n, output_points=4*n, levels=1, limit_surface=False,
                trials=21, warmups=3, max_component_error=error, **timings(samples))

def rigid(lib):
    side, steps = 12, 120
    src = [[1, 0, 0, -.5, 20, 20, .5, 0, 0, 0, 1]+[0]*6+[0, .5, 0]]
    for i in range(side*side):
        src.append([0, (i%side-6)*1.2, (i//side-6)*1.2, 2+.05*(i%6),
                    .3, .3, .3, 0, 0, 0, 1]+[0]*6+[1, .5, 0])
    # Blender is Z-up. Remap Y/Z for the native solver.
    rows = np.array(src, dtype=np.float64)
    rows[:, [2, 3, 5, 6]] = rows[:, [3, 2, 6, 5]]
    n = len(rows)
    samples = {"Blender": [], "FastHs": []}
    errors = {key: 0. for key in samples}
    for trial in range(-1, 5):
        for key in (list(samples) if trial%2 else list(reversed(samples))):
            if key == "Blender":
                # A new scene prevents point-cache playback on repeated trials.
                bpy.ops.wm.read_factory_settings(use_empty=True)
                ctx = bpy.context
                scene = ctx.scene
                scene.render.fps = 120
                scene.render.fps_base = 1
                scene.gravity = (0, 0, -9.81)
                bpy.ops.rigidbody.world_add()
                w = scene.rigidbody_world
                w.substeps_per_frame, w.solver_iterations = 1, 10
                w.point_cache.frame_start, w.point_cache.frame_end = 1, steps+1
                bpy.ops.mesh.primitive_cube_add(size=2)
                ground = ctx.object
                ground.scale, ground.location = (20, 20, .5), (0, 0, -.5)
                bpy.ops.rigidbody.object_add(type="PASSIVE")
                ground.rigid_body.collision_shape = "BOX"
                ground.rigid_body.friction = math.sqrt(.5)
                ground.select_set(False)
                bpy.ops.mesh.primitive_uv_sphere_add(segments=8, ring_count=4, radius=.3)
                base = ctx.object
                objects = []
                for i, row in enumerate(src[1:]):
                    b = base if i==0 else bpy.data.objects.new("Sphere", base.data)
                    if i:
                        ctx.collection.objects.link(b)
                    b.location = row[1:4]
                    b.select_set(True)
                    objects.append(b)
                bpy.ops.rigidbody.objects_add(type="ACTIVE")
                for b in objects:
                    r = b.rigid_body
                    r.collision_shape, r.mass, r.friction, r.restitution = "SPHERE", 1, math.sqrt(.5), 0
                    r.linear_damping = r.angular_damping = 0
                    r.use_deactivation = False
                scene.frame_set(1)
                start = NOW()
                for step in range(2, steps+2):
                    scene.frame_set(step)
                elapsed = NOW()-start
                graph = ctx.evaluated_depsgraph_get()
                coords = [tuple(b.evaluated_get(graph).matrix_world.translation) for b in objects]
            else:
                size = lib.hs3_size(n)
                arena = ct.create_string_buffer(size)
                ptr = ct.addressof(arena)
                assert lib.hs3_init(ptr, size, n)
                for i, r in enumerate(rows):
                    assert lib.hs3_put(ptr, i, r.ctypes.data)
                start = NOW()
                for _ in range(steps):
                    assert lib.hs3_step(ptr, 120, 10, -9810) >= 0
                elapsed = NOW()-start
                end = np.empty_like(rows)
                assert lib.hs3_read(ptr, 0, n, end.ctypes.data)
                coords = end[1:, [1, 3, 2]]
            error = max(math.dist(pos, [r[1], r[2], .3]) for pos, r in zip(coords, src[1:]))
            assert len(coords)==side*side and np.isfinite(coords).all() and error < .004, (key, error, coords[0])
            errors[key] = max(errors[key], error)
            if trial >= 0:
                samples[key].append(elapsed)
    return dict(bodies=side*side, steps=steps, iterations=10, hz=120, trials=5, warmups=1,
                max_position_error_m=errors, **timings(samples))


if __name__ == "__main__":
    if "--" not in sys.argv:
        launch()
    else:
        import bpy
        import numpy as np
        lib = ct.CDLL(sys.argv[-2])
        for name, arity in (("skin", 4), ("size", 1), ("init", 3), ("put", 3), ("step", 4),
                            ("read", 4), ("subdiv", 5)):
            fn = getattr(lib, "hs3_"+name)
            fn.argtypes, fn.restype = [I]*arity, I
        assert len(os.sched_getaffinity(0)) == 1
        result = dict(blender=bpy.app.version_string, build=bpy.app.build_hash.decode(),
                      skinning=skinning(lib), subdivision=subdivision(lib), rigid=rigid(lib))
        Path(sys.argv[-1]).write_text(json.dumps(result, allow_nan=False))
        for name in ("skinning", "subdivision", "rigid"):
            print(name, result[name]["blender_over_native"])
