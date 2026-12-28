"""Cross-check the source inventory with FastHs's own front end, including CPP."""
from concurrent.futures import ThreadPoolExecutor
import os
from platform import machine
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import z3

from compiler_bridge import ROOT, EXT, compile_file_ir
from inventory import MIR_PASSES
from ir_safety import verify_ir_safety
from proof import require

HOSTS = {"Main": "fhs", "Fhsi": "fhsi", "Fhsfmt": "fhsfmt", "Fhsls": "fhsls"}


def inventory_pool():
    src = Path(__file__).with_name("SourceInventory.hs").read_text(encoding="utf-8")
    sizes = re.findall(r"^main = withRegion (\d+) \$ do$", src, re.M)
    require(len(sizes) == 1, "expected one source inventory region")
    return int(sizes[0])


def inventory_flags(platform, arch, pool):
    if platform == "darwin":
        require(arch.lower() == "arm64", "macOS inventory requires Apple Silicon")
        return ["-Wl,-stack_size,0x10000000"]
    if platform == "windows":
        return ["-Xlinker", "/STACK:268435456"]
    # The audit host links the same static region as bootstrap/host.py.
    # x86-64's small code model cannot address a region above 2 GiB.
    if platform == "linux" and arch == "x86_64" and pool >= 1 << 31:
        return ["-mcmodel=medium", "-no-pie"]
    return []


def parse_inventory(text, host, platform, auditor):
    lines = text.splitlines()
    require(lines and lines[0].split("\t") == ["passes", *MIR_PASSES],
            "compiled MIR pass list and inventory disagree")
    for line in lines[1:]:
        kind, name, *values = line.split("\t")
        module = host if name == "Main" else name
        if kind == "module":
            auditor.parsed_modules.add(module)
            continue
        if kind == "ffi":
            require(len(values) == 5 and values[0].startswith(name + "."), "malformed binding " + line)
            global_name, symbol, line_number, mode, mask = values
            key = module + ":" + line_number
            item = dict(binding=global_name[len(name)+1:], symbol=symbol, mode=mode, mask=int(mask))
            variants = auditor.foreign_imports.setdefault(key, {})
            require(variants.setdefault(platform, item) == item, "conflicting binding " + key)
            continue
        require(kind in ("core", "prim") and len(values) == 1 and values[0].startswith(name + "."),
                f"no typed definition for {line}")
        ident = values[0][len(name) + 1:]
        if not (ident[0].isalpha() or ident.startswith("_")):
            ident = "(" + ident + ")"
        if module != "InventoryLibrary":
            auditor.typed_defs.setdefault((module, ident), {})[platform] = kind


def binding_contract(module, binding, symbol, mode, mask, masks):
    """A function pointer names a later worker action. Loading it does not call the worker."""
    require(0 <= mask <= 511, "invalid adapter mask")
    if symbol.startswith("&"):
        require((module, binding, symbol) == ("System.Trace", "job", "&fhs_trace_send"),
                "unreviewed address binding")
        require(mode == "function-address", "expected a typed function pointer")
        return mask, 0
    require(mode == "IO", "foreign calls must retain unrestricted IO")
    return 512 | mask, 512 | masks.get(symbol.encode(), 0)


def check_bindings(auditor):
    """Match each source line, including both CPP arms, to its actual typed declaration."""
    from verify_effect_mir import native_policy
    masks = native_policy()
    expected = {}
    for group in ("compiler", "library"):
        for module in auditor.inventory[group]["modules"]:
            text = (ROOT / module["path"]).read_text(encoding="utf-8")
            for m in re.finditer(r'^foreign\s+import\s+ccall\s+"([^"]+)"\s+(\w+)\s*::', text, re.M):
                key = module["module"] + ":" + str(text.count("\n", 0, m.start()) + 1)
                expected[key] = (m[1], m[2])
    observed = auditor.foreign_imports
    require(expected and observed.keys() == expected.keys(),
            "missing or extra foreign declarations " + str(expected.keys() ^ observed.keys()))
    index = z3.BitVec("shipped_import_index", 16)
    checks = []
    for key in sorted(expected):
        symbol, binding = expected[key]
        require(observed[key], "no platform evidence for " + key)
        for item in observed[key].values():
            require((item["symbol"], item["binding"]) == (symbol, binding), "wrong binding " + key)
            value, policy = binding_contract(key.split(":")[0], binding, symbol, item["mode"],
                                             item["mask"], masks)
            checks.append(z3.Implies(index == len(checks), z3.BitVecVal(value, 10) == policy))
    require(len(checks) < 65536, "too many foreign imports")
    auditor.ledger.prove_valid("Fhs.EffectPrim", "effect_shipped_c_bindings", z3.And(*checks),
                               kind="bounded", detail=f"{len(expected)} raw ccall declarations, "
                               f"{len(checks)} typed observations across the three platform configurations.")


def check_sources(auditor, harnesses):
    """Build a host probe like bootstrap/host.py, then discard the probe executable."""
    platform = "windows" if os.name == "nt" else "darwin" if sys.platform == "darwin" else "linux"
    with tempfile.TemporaryDirectory(prefix="fhs-source-") as tmp:
        tmp = Path(tmp)
        exe = tmp / ("inventory" + EXT)
        ll = tmp / "inventory.ll"
        ir, _ = compile_file_ir(ROOT / "tools/z3_verify/SourceInventory.hs",
                                extra_include=("src",), flags=("-O1",))
        auditor.record_ir("SourceInventory", ir, verify_ir_safety(ir, require_main=True))
        ll.write_text(ir, encoding="utf-8")
        pool = inventory_pool()
        flags = inventory_flags(platform, machine(), pool)
        subprocess.run([os.environ.get("CLANG", "clang"), "-O0", "-Wno-override-module",
                        f"-DFAST_POOL_SIZE={pool}ULL", *flags, ll, "rt/fastrt.c", "-o", exe],
                       cwd=ROOT, check=True, timeout=180)

        def run(mode, system, path):
            cmd = [exe, mode, system, path]
            if sys.platform.startswith("linux"):
                # Same host stack allowance as bootstrap/host.py in the Makefile.
                cmd = ["sh", "-c", 'ulimit -s unlimited 2>/dev/null || true; exec "$@"', "inventory", *cmd]
            process = subprocess.run(cmd, cwd=ROOT, encoding="utf-8", timeout=180,
                                     stdout=subprocess.PIPE)
            require(process.returncode == 0,
                    f"inventory {mode} {system} {path} exited {process.returncode}: "
                    + process.stdout[-500:])
            return process.stdout

        source = tmp / "InventoryLibrary.hs"
        modules = auditor.inventory["library"]["modules"]
        imports = "".join("import qualified " + m["module"] + "\n" for m in modules
                          if m["module"] != "FastPrelude")
        source.write_text("module InventoryLibrary where\nimport FastPrelude\n" + imports
                          + "main :: IO ()\nmain = return ()\n", encoding="utf-8")
        for system in ("linux", "windows", "darwin"):
            for host in HOSTS:
                parse_inventory(run("inventory", system, f"src/{host}.hs"), host, system, auditor)
            parse_inventory(run("inventory", system, source), None, system, auditor)
        check_bindings(auditor)

        def demand(job):
            label, host, path = job
            names = run("src/" if host else "lib/", platform, path).splitlines()
            if host:
                names = [host + name[4:] if name.startswith("Main.") else name for name in names]
            return label, names

        jobs = [(f"bin/{name}.ll", host, f"src/{host}.hs") for host, name in HOSTS.items()]
        jobs += [(p.relative_to(ROOT).as_posix(), None, p) for p in sorted((ROOT / "tests/ok").glob("*.hs"))]
        for label, text in harnesses:
            path = tmp / f"{label}.hs"
            path.write_text(text, encoding="utf-8")
            jobs.append((label, None, path))
        with ThreadPoolExecutor(max_workers=4) as pool:
            for label, names in pool.map(demand, jobs):
                require(label in auditor.ir_stats, f"missing IR for specialization probe {label}")
                for name in names:
                    auditor.demanded.setdefault(name, label)
