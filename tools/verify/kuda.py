"""Build and check the bundled Linux KUDA archive. No prebuilt frame records.

Both make and the private verifier start with the same reviewed source bytes.
Only the latter's fresh archive, which must match the supplied one byte for
byte, reaches the linker. Never load the archive or run an application here.
"""
from concurrent.futures import ThreadPoolExecutor
import hashlib
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
ARCHIVE = ROOT / "build/libkuda.a"
LINK = ["-ldl", "-lm", "-pthread"]
DIGEST = '42e5f294822bb437eaaa2cae155798c55ca2dd705fe55e476b4a2520e502ed20'


def digest(data):
    return hashlib.sha256(data).hexdigest()


def sources(root):
    base = root / "rt/kuda"
    files = [p for p in base.rglob("*") if p.suffix in {".c", ".h", ".S", ".cu", ".py"}]
    files.extend([root / "rt/parallel.c", root / "rt/parallel_cpu.inc"])
    return {p.relative_to(root).as_posix(): p.read_bytes() for p in sorted(files)}


def source_hash(files):
    return digest(b"".join(name.encode() + b"\0" + hashlib.sha256(files[name]).digest()
                           for name in sorted(files)))


def build(clang, work, run):
    files = sources(ROOT)
    if source_hash(files) != DIGEST:
        raise ValueError("unreviewed KUDA runtime sources")
    for name, data in files.items():
        target = work / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)

    # Keep the paths embedded in object files identical across checkouts.
    out = work / "build/kuda"
    out.mkdir(parents=True)
    include = ["-Irt/kuda/upstream/include", "-Irt/kuda/upstream/src", "-Ibuild/kuda"]
    flags = ["-ffunction-sections", "-fdata-sections", "-fno-stack-protector",
             "-fno-jump-tables", "-fno-optimize-sibling-calls", "-fstack-usage"]
    kernels = "rt/kuda/kernels.cu"

    def device():
        run([clang, "-O3", "-nocudainc", "-nocudalib", "--cuda-device-only",
             "--cuda-gpu-arch=sm_70", "-S", kernels, "-o", "build/kuda/kernels.ptx"], work)
        run([clang, "-c", "rt/kuda/ptx.S", "-o", "ptx.o"], work)

    def compile_unit(name):
        unit = Path(name).stem
        opts = ["-O2", "-fno-inline"]
        if unit == "sim":
            run([clang, *include, "-DKUDA_SIM", "-DKUDA_DESCRIPTORS", "-E", "-P",
                 "-x", "c", kernels, "-o", "build/kuda/descriptor.i"], work)
            # Execute only the generator in the reviewed private copy.
            with (out / "descriptor.i").open("rb") as inp, (out / "descriptors.inc").open("wb") as dst:
                subprocess.run([sys.executable, "-I", "-B", "rt/kuda/descriptors.py"], cwd=work,
                               stdin=inp, stdout=dst, check=True, timeout=30)
            opts = ["-O3"]
        elif unit == "kfatbin":
            # The two container readers use identically named static helpers.
            opts.extend(["-Drd16=kfatbin_rd16", "-Drd32=kfatbin_rd32"])
        elif unit == "parallel":
            opts = ["-O2", "-pthread", "-fno-builtin"]
        run([clang, *opts, *flags, *include, "-c", name, "-o", unit + ".o"], work)
        return unit

    with ThreadPoolExecutor(max_workers=4) as pool:
        ptx = pool.submit(device)
        units = list(pool.map(compile_unit, (p for p in files if p.endswith(".c"))))
        ptx.result()
    run(["ar", "rcsD", "libkuda.a", *[u + ".o" for u in units], "ptx.o"], work)
    return [u for u in units if u != "parallel"]


# The tensor binding is the only FastHs entry to the driver. In particular
# the general C API can load third-party simulator descriptors, which would
# invalidate the finite invocation table below.
# Check exact LLVM signatures, including System.Time in the examples.
BINDINGS = {"declare void @fast_kuda_begin()", "declare i32 @clock_gettime(i32, ptr)"}
for _sig, _names in {
    "i64 @kh_{}()": "gpu mark",
    "i64 @kh_{}(i64)": "rows cols softmax qwen_result",
    "i64 @kh_{}(i64, i64)": "alloc metrics ce_back",
    "i64 @kh_{}(i64, i64, i64)": "binary rms",
    "i64 @kh_{}(i64, i64, i64, i64)": "mm",
    "i64 @kh_{}(i64, i64, i64, float)": "uniform",
    "i64 @kh_{}(i64, i64, float)": "softmax_back",
    "void @kh_{}()": "end sync trim",
    "void @kh_{}(i64)": "rewind",
    "void @kh_{}(ptr)": "name",
    "void @kh_{}(ptr, ptr)": "qwen_prepare",
    "void @kh_{}(i64, float)": "mask",
    "void @kh_{}(i64, ptr, i64)": "download upload",
    "void @kh_{}(i64, i64, i64, i64)": "mm_batch",
    "void @kh_{}(ptr, ptr, i64, i64)": "checkpoint",
    "void @kh_{}(i64, i64, i64, i64, i64)": "silu_back mm_bias_relu",
    "void @kh_{}(i64, i64, i64, i64, i64, float)": "adam",
}.items():
    BINDINGS.update("declare " + _sig.format(name) for name in _names.split())
IMPORTS = set(("calloc cosf dlclose dlopen dlsym expf fclose ferror fgetc fileno fopen fread "
               "free fseek fstat ftell fwrite getenv logf malloc mmap munmap pow powf rewind "
               "sinf snprintf sqrtf strcmp strcpy strlen strncpy sysconf").split())
# Fields of the two static kuda_backend tables used in the reviewed core.
# Do not infer eligibility from a symbol prefix or a matching signature.
SITES = {
    "api": {"kuInit": "probe", "kuCtxCreate_v2": "ctx_create", "kuCtxDestroy_v2": "ctx_destroy",
            "kuCtxSynchronize": "ctx_sync", "kuDeviceGetName": "device_name",
            "kuDeviceGetAttribute": "device_attr", "kuDeviceTotalMem_v2": "device_total_mem"},
    "module": {"module_image_arch": "device_attr", "func_smem_attrs": "device_attr",
               "kuda_module_destroy": "module_unload", "module_load_sim": "module_load",
               "module_load_data": "module_load_image", "kuModuleGetFunction": "lookup"},
    "launch": {"check_dims": "device_attr", "kuLaunchKernel": "device_attr launch"},
    "mem": {"kuMemAlloc_v2": "mem_alloc", "kuMemFree_v2": "mem_free", "kuMemGetInfo_v2": "mem_info",
            "kuMemcpyHtoD_v2": "memcpy_h2d", "kuMemcpyDtoH_v2": "memcpy_d2h",
            "kuMemcpyDtoD_v2": "memcpy_d2d", "kuMemsetD8_v2": "memset_d8", "kuMemsetD32_v2": "memset_d32"},
    "stream": {"kuda_stream_destroy": "stream_destroy", "kuda_event_destroy": "event_destroy"},
}


def check_ir(text, roots):
    declarations = {line.strip() for line in text.splitlines() if line.lstrip().startswith("declare ")}
    if (roots != {"fast_main"} or "declare void @fast_kuda_begin()" not in declarations or
            any(line not in BINDINGS and not re.match(r"declare [^@]*@(?:fast_rt_|llvm\.)", line)
                for line in declarations)):
        raise ValueError("KUDA requires the bundled tensor API and clock without other FFI or exports")


def check_archive(archive, rebuilt):
    if archive.is_symlink() or not archive.is_file() or digest(archive.read_bytes()) != rebuilt:
        raise ValueError("unverified KUDA archive: rebuild with make -B kuda using the same Clang")


def targets(work):
    # The only backends returned by kuInit are these two immutable tables.
    # Every member except the optional CUDA-only lookup has both targets.
    slots = {}
    for unit in ("upstream/src/backend_sim", "cuda"):
        text = (work / "rt/kuda" / (unit + ".c")).read_text()
        body = re.search(r"static const struct kuda_backend \w+ = \{([^}]+)\};", text)[1]
        table = dict(re.findall(r"\.(\w+)\s*=\s*(\w+)\s*,", body))
        for name, target in table.items():
            slots.setdefault(name, set()).add(target)
    if len(slots) != 31 or any(len(v) != (1 if k == "lookup" else 2) for k, v in slots.items()):
        raise ValueError("incomplete KUDA backend tables")
    return slots


def driver_calls(work):
    """Resolve driver imports by caller in the pinned, non-inlined bridge."""
    source = (work / "rt/kuda/cuda.c").read_text()
    imports = {"cu" + n for n in re.findall(r"\bX\((\w+)\)", source)} | {"cuFuncGetParamInfo"}
    driver = {}
    sections = re.split(r"^static (?:int|CUresult|CUstream) (\w+)\(", source, flags=re.M)
    for name, body in zip(sections[1::2], sections[2::2]):
        calls = set(re.findall(r"\b(cu[A-Z]\w*|param_info)\(", body))
        if "param_info" in calls:
            calls.remove("param_info")
            calls.add("cuFuncGetParamInfo")
        if calls:
            driver[name] = sorted(calls)
    if set().union(*driver.values()) != imports:
        raise ValueError("unreviewed CUDA driver bindings")
    return driver


def evidence(work, units, functions, stack_usage):
    reports = {u: (work / (u + ".su")).read_text() for u in units}
    owners = {u: set(stack_usage([r])) for u, r in reports.items()}
    tables = targets(work)
    calls = {}
    for unit, sites in SITES.items():
        for name, fields in sites.items():
            if name in owners[unit] and name in functions:
                calls[name] = set().union(*(tables[field] for field in fields.split()))

    # sim_launch can run every descriptor in the built-in kernel module.
    desc = (work / "build/kuda/descriptors.inc").read_text()
    invokes = set(re.findall(r"^static void (invoke_\w+)\(", desc, re.M))
    if not invokes or invokes != {n for n in owners["sim"] if n.startswith("invoke_")}:
        raise ValueError("incomplete KUDA simulator descriptors")
    if "sim_launch" in functions and "sim_launch" in owners["backend_sim"]:
        calls["sim_launch"] = invokes
    # cpu_mm may be inlined into the shared loop or its descriptor entry.
    for name in {"invoke_mm", "invoke_mm_bias_relu", "matrix_product", "cpu_mm"} & owners["sim"] & functions.keys():
        calls[name] = {"fast_rt_parallel"}

    # All indirect calls in cuda.c are to the imported CUDA driver. They
    # never include application callbacks or simulator invocations.
    driver = {n: names for n, names in driver_calls(work).items()
              if n in owners["cuda"] and n in functions}
    for target in set().union(*tables.values()):
        unit = ("bsp_default" if target == "kuda_sim_module_load_image" else
                "backend_sim" if target.startswith("sim_") else "cuda")
        if target not in owners[unit] or target not in functions:
            raise ValueError("missing KUDA backend target: " + target)
    if not invokes.issubset(functions):
        raise ValueError("missing KUDA invocation target")
    kernels = {"rows"} & owners["sim"] & functions.keys()
    if "sim_launch" not in calls or not kernels:
        raise ValueError("missing KUDA simulator or matrix callback")
    imports = {n: IMPORTS for names in owners.values() for n in names}
    profile = dict(sources_sha256=DIGEST, archive_sha256=digest((work / "libkuda.a").read_bytes()),
                   units={u: dict(object_sha256=digest((work / (u + ".o")).read_bytes()),
                                  frames_sha256=digest(r.encode())) for u, r in reports.items()},
                   callbacks={k: sorted(v) for k, v in calls.items()}, driver_functions=driver,
                   matrix_workers=sorted(kernels))
    return list(reports.values()), imports, profile


def main():
    def run(cmd, cwd):
        subprocess.run(cmd, cwd=cwd, check=True, timeout=120, env=dict(os.environ, LC_ALL="C"))

    ARCHIVE.parent.mkdir(exist_ok=True)
    with tempfile.TemporaryDirectory(dir=ARCHIVE.parent) as tmp:
        work = Path(tmp)
        build(sys.argv[1], work, run)
        (work / "libkuda.a").replace(ARCHIVE)


if __name__ == "__main__":
    main()
