"""Native stack certificates for every FastHs entry, including ordinary I/O."""
import hashlib
import z3

import effects
import native
import native_image as images
from proof import Refused, require


# Review callback sets, TLS, thread reservations and the Linux entry
# switch together. Application code cannot inherit these runtime facts.
SOURCES = ("fastrt.c", "float.inc", "list.inc", "sha2.inc", "binary.inc", "simd.inc", "linear.inc", "media.inc", "columns.inc", "wide.inc", "io.inc",
           "stack.S", "windows.inc", "fileview.inc", "parallel.c", "parallel_cpu.inc")
RUNTIME = "243ffd0b18c008c1d4e2ce6375d9e90f1a1f0545850f73a40172f15d86f4764b"


def runtime_hash(directory):
    return hashlib.sha256(b"".join((directory / name).read_bytes() for name in SOURCES)).hexdigest()


def certify(proof, entry, stack, policy, *, closed=False, guarded=None, limit=None):
    """Inductive check, independent of the path search. For any remaining
    capacity meeting a function's advertised bound, can a frame exhaust it
    or a successor start below its bound? The sum of two positive i63
    bounds fits in 64 bits, so no obligation relies on modular wrap."""
    frames = stack["frames"]
    owners = {}
    for component in stack.get("bounded_components", {}).values():
        require(not closed and guarded and component["limit"] == limit and
                1 <= limit < native.MAX_CALL_DEPTH, "unverified recursion limit")
        for name in component["members"]:
            require(name in guarded and name not in owners and name in frames,
                    "invalid recursive component")
            owners[name] = component
    for label, metric, summary, charge in (
            ("bytes", "max_stack", "subtree_bytes", "charged_bytes"),
            ("call_depth", "max_call_depth", "subtree_depth", None)):
        capacity = policy[metric]
        bound = stack[label]
        require(bound == frames[entry][summary], "inconsistent native entry bound")
        if bound > capacity:
            raise Refused("resource_limit", f"{metric} bound {bound} exceeds budget {capacity}",
                          entry=entry, property=metric, bound=bound, budget=capacity,
                          call_path=stack["critical_path" if charge else "depth_path"])
        # For each unsigned threshold T, there exists R >= B with R < T
        # iff B < T. Use the least admissible capacity as the witness.
        # This keeps every frame and edge in the solver query, without a
        # symbolic search over thousands of overlapping capacity ranges.
        violations = [z3.ULT(z3.BitVecVal(capacity, 64), frames[entry][summary])]
        for name, frame in frames.items():
            own = frame[charge] if charge else 1
            require(0 < own < 1 << 63 and 0 < frame[summary] < 1 << 63,
                    "invalid native stack certificate")
            component = owners.get(name)
            base = frame[summary]
            if component:
                base = component["base_bytes" if charge else "base_depth"]
                step = component["step_bytes"] if charge else 1
                require(0 < base and 0 < step and frame[summary] == base + limit * step,
                        "inconsistent bounded recursion summary")
            available = z3.BitVecVal(base, 64)
            violations.append(z3.ULT(available, own))
            tails = set(stack["tail_jumps"][name])
            for child in stack["calls"][name]:
                cost = 0 if not closed and child in tails else own
                if component and owners.get(child) is component:
                    require(child in guarded[name], "unverified recursive machine edge")
                    # Both ends use the same B + rank * step. Subtract
                    # the child's bound from the available capacity. This
                    # slack is at least step (no wrap, even at rank one).
                    violations.append(z3.ULT(z3.BitVecVal(step, 64), cost))
                else:
                    required = z3.BitVecVal(cost, 64) + frames[child][summary]
                    violations.append(z3.ULT(available, required))
        suffix = " (closed entry)" if closed else ""
        proof.check("native stack " + label + suffix, z3.Or(*violations), entry=entry)


def check(proof, report, roots, functions, usages, limits, contents, parallel, program, kind, reserve, *,
          boundaries=None, guarded=None, limit=None, kuda=None):
    policy = dict(max_stack=native.MAX_STACK, max_call_depth=native.MAX_CALL_DEPTH)
    for key, budget in limits.items():
        policy[key] = min(budget, policy[key])
    profile = report["native_stack"] = dict(
        version=1, status="pending", candidate_sha256=hashlib.sha256(contents).hexdigest(),
        entries={}, policy=policy,
        host_reserve_bytes=native.HOST_RESERVE,
        runtime_sources_sha256=RUNTIME,
        assumptions=["single, non-reentrant native ABI invocation, trusted runtime and toolchain",
                     "C callers supply the reported stack plus host headroom for each export",
                     "system libraries fit the host reserve, no asynchronous signal stack usage"],
        excluded=["CRT and loader, libc internals, foreign callers and signals"])
    report["scope"].append("native stack and live call depth for every public entry")
    report["excluded"] = ["general termination", "general machine-code correctness",
                          "unmodelled runtime and FFI behavior"]
    sizes = native.stack_usage(usages)
    if limit is not None:
        app = native.stack_usage([usages[0]])
        require(all(n in app for n in functions.keys() & guarded.keys()),
                "guarded function without application stack record")
        profile["recursion_limit"] = limit
        profile["guarded_calls"] = {k: sorted(v) for k, v in guarded.items()}
    runtime = native.stack_usage([usages[1]])
    require(reserve >= native.MAX_STACK + native.HOST_RESERVE, "insufficient linked main stack reservation")
    profile.update(main_stack_bytes=reserve, platform=kind,
                   main_stack_source={images.LINUX: "ELF private stack", images.WINDOWS: "PE SizeOfStackReserve"}
                   .get(kind, "Mach-O LC_MAIN.stacksize"))
    if kind == images.WINDOWS:
        profile["linked_functions"] = sorted(functions)
    if kind != images.LINUX:
        profile["assumptions"].append("OS honors stack reservation, startup and guards leave sufficient space")
    scheduler, kernels = {}, []
    if kuda:
        require(kind == images.LINUX and parallel, "invalid KUDA host profile")
        profile["kuda"] = kuda
        profile["assumptions"].append("reviewed KUDA dispatch tables, non-reentrant libcuda and system libraries fit host reserve")
        profile["excluded"].append("GPU device execution, driver internals and device stack")
    if parallel:
        scheduler = native.stack_usage([usages[2]])
        kernels = sorted(n for n in functions if n.startswith("range.worker_") and n in program)
        for name, fn in program.items():
            for block in fn.blocks.values():
                for line in block:
                    if any("@" + k + "(" in line for k in (
                            "fast_rt_parallel", "fast_rt_sum", "fast_rt_series", "fast_rt_select")):
                        require(name.startswith("launch.worker_") and kernels,
                                "unknown parallel callback in " + name)
        if kuda:
            kernels.extend(kuda["matrix_workers"])
        if "start_worker" in functions or "schedule" in functions:
            require("worker_main" in functions, "worker entry missing from native function map")
        if "worker_main" in functions:
            roots = roots | {"worker_main"}
            require(native.WORKER_STACK >= native.MAX_STACK + native.HOST_RESERVE,
                    "insufficient worker stack reservation")
            profile["worker_stack_bytes"] = native.WORKER_STACK
        profile["parallel_kernels"] = kernels
    for entry in sorted(roots):
        try:
            graph = native.trace(functions, sizes, entry, runtime=runtime, scheduler=scheduler,
                                 kernels=kernels, kind=kind, boundaries=boundaries, kuda=kuda)
            evidence = native.summarize(graph, entry, guarded=guarded, limit=limit)
        except effects.Inconclusive as exc:
            raise Refused("unsupported", str(exc), entry=entry, property="native_stack",
                          call_path=getattr(exc, "path", [entry])) from exc
        profile["entries"][entry] = evidence
        certify(proof, entry, evidence, policy, guarded=guarded, limit=limit)
        evidence.update(status="proven", required_stack_bytes=evidence["bytes"] + native.HOST_RESERVE)
    profile["status"] = "proven"
