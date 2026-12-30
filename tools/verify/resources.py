"""Closed, per-entry static resource contracts for the FastHs binary gate."""
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess

import adapters
import effects
import kuda
import native
import native_image as images
import stack as stack_gate
from proof import Refused, require
from ranges import intervals

ROOT = Path(__file__).resolve().parents[2]
# The native analysis excludes panic and empty-flush edges using the reviewed
# C implementation. Changing that implementation requires reviewing these edges.
RUNTIME_SHA256 = "39708dd82f1c6d9fa92fafa9d1bcebe7194aa3e8de77f0c80b06722d44d46f40"


def run(command, cwd=None):
    result = subprocess.run(command, cwd=cwd, capture_output=True, timeout=120,
                            env=dict(os.environ, LC_ALL="C"))
    if result.returncode:
        message = (result.stderr or result.stdout)[-2048:].decode(errors="replace")
        raise effects.Violation(f"{command[0]} exited {result.returncode}: {message}")
    return result.stdout.decode(errors="replace").strip()


def settings(command, ir, closed):
    kind = images.host(platform.system(), platform.machine())
    index = command.index(ir)
    require(index >= 2 and command[1] in ("-O0", "-O1", "-O2"), "unmodelled optimization level")
    flags, rt, extras = command[2:index], Path(command[index + 1]), command[index+2:-2]
    common = ["-Wno-override-module", "-fno-stack-protector", "-fno-builtin",
              "-ffunction-sections", "-fdata-sections", *images.LINK[kind]]
    require(flags[:len(common)] == common, "unmodelled native build options")
    flags = flags[len(common):]
    defines = []
    if not closed and flags and flags[-1] in ("-DFAST_FILE_VIEWS", "-DFASTHS_SHA2_SCALAR"):
        defines.append(flags.pop())
    pool = effects.POOL
    if flags and (match := re.fullmatch(r"-DFAST_POOL_SIZE=([0-9]+)ULL", flags[-1])):
        pool = int(match[1])
        flags = flags[:-1]
    expected = ["-mcmodel=medium", "-no-pie"] if kind == images.LINUX and pool >= 1 << 31 else []
    if closed and kind != images.LINUX:
        require(pool < 1 << 31, "closed resources require a static pool smaller than 2 GiB here")
        if kind == images.WINDOWS:
            defines.append("-DFAST_STATIC_POOL")
    require(0 < pool < 1 << 63 and flags == expected, "unsupported runtime pool or flags")
    require(rt.resolve() in (ROOT / "rt/fastrt.c", ROOT / "rt/fastrt.o"),
            "expected the trusted FastHs runtime")
    bundled = (not closed and kind == images.LINUX and len(extras) >= 4
               and extras[-3:] == kuda.LINK and Path(os.path.abspath(extras[-4])) == kuda.ARCHIVE)
    if bundled:
        extras = extras[:-4]
    march, extra, libraries, parallel = [], [], [], False
    for arg in extras:
        if re.fullmatch(r"-march=(?:native|x86-64(?:-v[34])?)", arg):
            march.append(arg)
        elif not closed and Path(arg).resolve() in (ROOT / "rt/parallel.o", ROOT / "rt/parallel.c"):
            parallel = True
        elif parallel and arg == "-pthread":
            continue
        elif not closed and kind == images.WINDOWS and arg in ("-lws2_32", "-lbcrypt"):
            libraries.append(arg)
        elif not closed and kind == images.LINUX and arg in adapters.LINK:
            libraries.append(arg)
        elif not closed and arg.endswith(".c"):
            extra.append(Path(arg).resolve(strict=True))
        else:
            raise Refused("unsupported", "no native stack evidence for link input " + arg
                          + ". Use a supported source adapter or run opaque libraries in a separate process.",
                          property="native_stack")
    require(not (parallel and extra), "unmodelled parallel FFI callbacks")
    require(not bundled or not (extra or libraries), "unmodelled KUDA link inputs")
    return kind, command[0], command[1], pool, march, extra, defines, parallel or bundled, libraries, bundled


def check_limit(entry, policy, key, bound):
    if key in policy and bound > policy[key]:
        raise Refused("resource_limit", f"{key} bound {bound} exceeds budget {policy[key]}",
                      entry=entry, property=key, bound=bound, budget=policy[key])


def closed_entries(data, program, proof, report, policies, pool):
    contracts = json.loads((ROOT / "qa/ffi/contracts.json").read_bytes())
    ir = data.decode()
    parsed = effects.functions(ir)
    root = report["resources"] = dict(
        version=1, status="pending", runtime_pool_bytes=pool, runtime_sha256=RUNTIME_SHA256,
        contracts_sha256=effects.CONTRACT_SHA256, entries={}, size_intervals=[], options={},
        assumptions=["single non-reentrant native ABI call, sufficient stack, no active region",
                     "first fast_main invocation or initialized runtime for an export",
                     "trusted safe MIR lowering, LLVM toolchain and reviewed runtime contracts"],
        excluded=["host and CRT, shared libraries, signals, page rounding and OS overhead",
                  "scheduling, page faults, WCET, termination and total process RSS"])
    report["scope"].append("static resources for selected entries")
    report["excluded"] = ["general termination", "unmodelled runtime and FFI behavior",
                          "general machine-code correctness"]
    bounds = intervals(program, proof, root["size_intervals"])
    for entry, policy in policies.items():
        item = root["entries"][entry] = dict(policy=policy, status="pending")
        try:
            summary, graph, runtime, loops = effects.analyze(
                ir, entry, contracts, pool=pool, bounds=bounds, parsed=parsed)
        except effects.MayBlock as error:
            raise Refused("may_block", str(error), entry=entry, property="no_blocking",
                          call_path=error.path) from error
        except effects.Violation as error:
            raise Refused("resource_limit", str(error), entry=entry, property="region") from error
        except effects.Inconclusive as error:
            raise Refused("unsupported", str(error), entry=entry) from error
        item.update(region_bytes=summary.span, region_depth=summary.depth, calls=graph,
                    runtime_contracts=runtime, loops=loops, no_alloc=not summary.allocates)
        if policy["no_alloc"] and summary.allocates:
            raise Refused("resource_limit", "reachable allocation or region reservation",
                          entry=entry, property="no_alloc")
        check_limit(entry, policy, "max_region", summary.span)
        check_limit(entry, policy, "max_region_depth", summary.depth)

    return root


def summarize(data, report, closed, pool):
    """Attach evidence for every linked entry without granting a closed profile."""
    summaries = report["resource_summary"] = {}
    parsed = contracts = None
    ir = data.decode()
    for name, frame in report["native_stack"]["entries"].items():
        item = summaries[name] = dict(native_stack_bytes=frame["bytes"],
                                      call_depth=frame["call_depth"])
        if name in closed:
            entry = closed[name]
            item.update(status="proven", basis="closed",
                        **{k: entry[k] for k in ("no_alloc", "region_bytes", "region_depth")})
            continue
        # This inference never supplies facts to a policy check. A rejected
        # explicit contract is fatal before this reporting path is reached.
        try:
            if contracts is None:
                contracts = json.loads((ROOT / "qa/ffi/contracts.json").read_bytes())
                parsed = effects.functions(ir)
            use, _, _, _ = effects.analyze(ir, name, contracts, pool=pool, parsed=parsed)
        except (effects.Inconclusive, effects.Violation, RecursionError, OSError, json.JSONDecodeError) as error:
            item.update(status="unknown", no_alloc=None, region_bytes=None,
                        region_depth=None, reason=str(error)[:256])
        else:
            item.update(status="proven", basis="ir", no_alloc=not use.allocates,
                        region_bytes=use.span, region_depth=use.depth)


def check(args, command, data, program, proof, report, policies, limits, work, guarded=None, limit=None):
    kind, clang, level, pool, march, extra, defines, parallel, libraries, bundled = settings(
        command, args.ir, bool(policies))
    approved = adapters.prepare(extra, libraries, work) if kind == images.LINUX else {}
    wide = kind != images.WINDOWS and bool(re.search(rb"\b[us](?:div|rem) i128 ", data))
    rt = ROOT / "rt/fastrt.c"
    require(stack_gate.runtime_hash(rt.parent) == stack_gate.RUNTIME and
            hashlib.sha256(rt.read_bytes()).hexdigest() == RUNTIME_SHA256,
            "unreviewed FastHs runtime for static stack checks")
    roots = {name for name, fn in program.items() if not fn.header.startswith("define internal ")}
    root = (closed_entries(data, program, proof, report, policies, pool)
            if policies else dict(entries={}, options={}))
    if kind == images.LINUX:
        objdump = os.environ.get("OBJDUMP", "objdump")
    else:
        name = "llvm-objdump" + (".exe" if kind == images.WINDOWS else "")
        sibling = Path(shutil.which(clang) or clang).resolve().with_name(name)
        objdump = os.environ.get("OBJDUMP", str(sibling) if sibling.is_file() else name)
    opt = os.environ.get("OPT", None if kind == images.WINDOWS else "opt")
    private = work / "app.ll"
    private.write_bytes(data)
    # Run the independent tool queries alongside both LLVM checks.
    # Never start object generation until all checks have completed.
    with ThreadPoolExecutor(max_workers=5) as executor:
        target = executor.submit(run, [clang, "-dumpmachine"])
        queries = {tool: executor.submit(run, [tool, "--version"])
                    for tool in (clang, opt, objdump) if tool is not None}
        native.verify_ir(opt, work, run, executor)
        root["target"] = target.result()
        root["tools"] = {tool: version.result().partition("\n")[0] for tool, version in queries.items()}
    require(re.fullmatch(images.TRIPLES[kind], root["target"]), "unsupported native target")
    if bundled:
        kuda.check_ir(data.decode("utf-8"), roots)
        # A matching archive is required, but only the verifier's fresh
        # private copy is linked. The scheduler comes from native.build.
        units = kuda.build(clang, work, run)
        archive_hash = hashlib.sha256((work / "libkuda.a").read_bytes()).hexdigest()
        kuda.check_archive(kuda.ARCHIVE, archive_hash)
        libraries = ["libkuda.a", *kuda.LINK]
    if kind == images.LINUX:
        require(root["tools"][objdump].startswith("GNU objdump"), "requires GNU objdump")
    if opt is None:
        import llvmlite
        root["tools"]["llvmlite"] = llvmlite.__version__
    # The accelerated SHA implementation pulls in the SIMD headers.
    # Skip those headers only when neither IR nor any extra C input
    # can call the three SHA entry points. Keep the portable definitions.
    scalar = "-DFASTHS_SHA2_SCALAR"
    if not extra and b"fast_rt_sha2_" not in data and scalar not in defines:
        defines.append(scalar)
    if kind == images.WINDOWS:
        # Keep small builds cheap. With foreign objects, any runtime entry
        # may be used, even if the application IR never names it directly.
        if extra or re.search(rb"@fast_rt_(?:base64|matmul_f64|jacobi_f64|sparse_f64|schur_f64|"
                              rb"media_kernel|media_into|json_columns|try_(?:affine|zip)_int|"
                              rb"block_rows|reduce_int|str_to_chars)\(", data):
            defines.append("-DFASTHS_WIN_KERNELS")
        else:
            defines.append("-DFASTHS_SIMD_SCALAR")
    runtime_tools = None
    if kind == images.LINUX and not extra:
        versions = [re.search(r"\bversion (\d+\.\d+\.\d+)", root["tools"][tool]) for tool in (clang, opt)]
        if all(versions) and versions[0][1] == versions[1][1]:
            runtime_tools = opt, objdump
    image = native.build(run, work, clang, level, rt, pool, roots, root["options"], march,
                         runtime_tools=runtime_tools,
                         extra=extra, defines=defines, parallel=parallel, wide=wide,
                         kind=kind, libraries=libraries)
    contents = image.read_bytes()
    root["candidate_sha256"] = hashlib.sha256(contents).hexdigest()
    # Clang writes UTF-8 source paths even when Python -I uses a Windows
    # legacy code page. Keep strict decoding for the entire certificate.
    reports = ["app.su", "rt.su"]
    if parallel:
        reports.append("parallel.su")
    if wide:
        reports.append("wide.su")
    reports.extend(f"extra{i}.su" for i in range(len(extra)))
    usages = [(work / name).read_text(encoding="utf-8") for name in reports]
    for i in range(len(extra)):
        sections = run([objdump, "-h", f"extra{i}.o"], work)
        require(not re.search(r"\s(?:\.(?:preinit_array|init_array|fini_array|init|fini|ctors|dtors|CRT|tls)|"
                              r"__mod_init_func|__mod_term_func|__thread_init|__init_offsets)\b",
                              sections), "unmodelled C startup or shutdown callback")
    if kind == images.LINUX:
        segments = native.segments(contents)
        code = native.decode(run([objdump, "-d", "-M", "intel", "--section=.text",
                                  "--no-show-raw-insn", image.name], work))
        reserve = native.main_stack(contents, code)
    else:
        windows = kind == images.WINDOWS
        segments, reserve, text = images.pe(contents) if windows else images.mach(contents, kind)
        section = ".text" if windows else "__text"
        intel = [] if kind == images.MAC_ARM else ["--x86-asm-syntax=intel"]
        listing = run([objdump, "-d", "-z", "--print-imm-hex", "--section=" + section,
                       *intel, image.name], work)
        table = ((work / "image.map").read_text(encoding="utf-8", errors="replace") if windows else
                 run([objdump, "--macho", "--indirect-symbols", image.name], work))
        code = images.decode(kind, listing, table, text, native.stack_usage(usages))
    root["load_segments"] = segments
    boundaries = {}
    ku = None
    if bundled:
        records, boundaries, ku = kuda.evidence(work, units, code, native.stack_usage)
        require(ku["archive_sha256"] == archive_hash, "KUDA archive changed during linking")
        usages.extend(records)
    for i, name in approved.items():
        for caller in native.stack_usage([usages[len(usages) - len(extra) + i]]):
            boundaries[caller] = set(adapters.IMPORTS[name].split())
    stack_gate.check(proof, report, roots, code, usages, limits, contents, parallel, program,
                     kind, reserve, boundaries=boundaries, guarded=guarded, limit=limit, kuda=ku)
    if approved:
        profile = report["native_stack"]
        profile["adapters"] = {name: adapters.DIGEST[name] for name in approved.values()}
        profile["assumptions"].append("trusted system adapters and shared libraries fit host reserve")
        profile["excluded"].append("client library internals and external IO")
        if "worker.c" in approved.values():
            profile["excluded"].append("independent native worker thread stack and C job")
            profile["assumptions"].append("native worker jobs never enter FastHs or share its regions")
    report["native_stack"].update({key: root[key] for key in ("target", "tools", "options")})
    for entry, item in root["entries"].items():
        try:
            stack = native.bound(code, usages, entry, set(item["calls"]) | set(item["runtime_contracts"]), kind)
        except effects.Inconclusive as error:
            raise Refused("unsupported", str(error), entry=entry, property="native_stack") from error
        # The image already includes any retained static pool. Adding the
        # region span to this figure would charge the same memory twice.
        item.update(stack=stack, memory_bytes=segments["bytes"] + stack["bytes"],
                    no_blocking=True, no_heap=True)
        policy = item["policy"]
        stack_gate.certify(proof, entry, stack, {
            "max_stack": policy.get("max_stack", (1 << 63) - 1),
            "max_call_depth": policy.get("max_call_depth", (1 << 63) - 1)}, closed=True)
        check_limit(entry, policy, "max_static", segments["bytes"])
        check_limit(entry, policy, "max_memory", item["memory_bytes"])
        item["status"] = "proven"

    summarize(data, report, root["entries"], pool)
    if (private.read_bytes() != data or image.read_bytes() != contents or
            stack_gate.runtime_hash(rt.parent) != stack_gate.RUNTIME or
            hashlib.sha256(Path(args.source).read_bytes()).hexdigest() != report["source_sha256"] or
            any(hashlib.sha256(Path(s["path"]).read_bytes()).hexdigest() != s["sha256"]
                for s in report["specifications"])):
        raise Refused("tool_error", "inputs changed during static resource verification")
    root["status"] = "proven"
    return image
