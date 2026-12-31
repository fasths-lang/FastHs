"""Bound stack on the linked executable for each FastHs ABI.

Clang's .su static sizes alone may omit pushed outgoing arguments. Trace
the actual stack deltas too, failing on inconsistent joins or dynamic frames.
"""
from collections import deque
from concurrent.futures import ThreadPoolExecutor
import re
import struct

import arm64
import native_image as images
from effects import ALLOC, CHECK, ENTER, EXIT, FLUSH, Inconclusive, Violation

# Size of the private main stack. External system libraries and the host
# are outside the proof. Keep their headroom separate from the program.
MAX_STACK = 100 << 20
MAX_CALL_DEPTH = 25_600
WORKER_STACK = 128 << 20
HOST_RESERVE = 64 << 10


def verify_ir(opt, work, run, executor=None):
    # Refuse a no-op verifier before trusting its exit status.
    invalid = work / "invalid.ll"
    invalid.write_text("""define i64 @invalid(i1 %b) {
entry:
  br i1 %b, label %a, label %join
a:
  %value = add i64 1, 2
  br label %join
join:
  ret i64 %value
}
""")

    def verify(path):
        if opt is not None:
            run([opt, "-passes=verify", "-disable-output", path])
        else:
            # Native Windows LLVM packages can omit opt. Use LLVM's
            # verifier directly, with the very same negative control.
            import llvmlite.binding as llvm
            try:
                with llvm.parse_assembly(path.read_text(encoding="utf-8")) as module:
                    module.verify()
            except RuntimeError as exc:
                raise Violation(str(exc)) from exc

    # opt runs in isolated processes. Keep both llvmlite calls serial
    # when using LLVM in-process on Windows.
    actual = executor.submit(verify, work / "app.ll") if opt and executor else None
    try:
        verify(invalid)
    except Violation as exc:
        if "does not dominate all uses" not in str(exc):
            raise
    else:
        raise Violation("LLVM verifier accepted invalid SSA")
    if actual is None:
        verify(work / "app.ll")
    else:
        actual.result()


def build(run, work, clang, level, rt, pool, roots, opts, march=(), *, extra=(), defines=(), parallel=False, wide=False,
          kind=images.LINUX, libraries=(), runtime_tools=None):
    """Build exactly one private candidate for every requested entry."""
    common = ["-fstack-usage", "-ffunction-sections", "-fdata-sections", "-fno-builtin",
              "-fno-stack-protector", "-Wno-override-module", "-fno-jump-tables"]
    windows = kind == images.WINDOWS
    if windows:
        common.append("-fms-runtime-lib=dll")
    if kind == images.LINUX and pool >= 1 << 31:
        common.append("-mcmodel=medium")
    # The C frontend's -fno-jump-tables does not apply to input .ll files.
    opts["app"] = [level, *common, *march, "-mllvm", "-max-jump-table-size=1"]
    # Permit SIMD evaluation of independent terms with an ordered reduction.
    # Do not enable FP reassociation, contraction, or change foreign C builds.
    if level == "-O2" and not extra and any(m in ("-march=x86-64-v3", "-march=x86-64-v4")
                                            for m in march):
        opts["app"].extend(["-mllvm", "-force-ordered-reductions"])
    # The Win64 scheduler and OS wrappers must keep imports at their IAT
    # call sites. fastrt.c isolates these wrappers from optimized kernels.
    runtime_level = "-O2" if "-DFASTHS_WIN_KERNELS" in defines else "-O0" if windows else "-O1"
    rt_flags = ["-fno-inline", f"-DFAST_POOL_SIZE={pool}ULL", *defines, *common]
    opts["runtime"] = [runtime_level, *rt_flags]
    opts["link"] = images.link_options(kind, roots)
    if kind == images.LINUX and pool >= 1 << 31:
        opts["link"].append("-no-pie")
    jobs = [[clang, *opts["app"], "-c", "app.ll", "-o", "app.o"]]
    if runtime_tools:
        opts["emit_runtime"] = ["-emit-llvm", "-Xclang", "-disable-llvm-passes"]
        jobs.append([clang, *opts["runtime"], *opts["emit_runtime"], "-c", rt, "-o", "full.bc"])
    else:
        jobs.append([clang, *opts["runtime"], "-c", rt, "-o", "rt.o"])
    objects = ["app.o", "rt.o"]
    if kind == images.LINUX:
        opts["stack"] = [f"-DFAST_STACK_BYTES={MAX_STACK + HOST_RESERVE}"]
        jobs.append([clang, *opts["stack"], "-c", rt.with_name("stack.S"), "-o", "stack.o"])
        objects.append("stack.o")
    if parallel:
        # Both runtime translation units can include cpuid.h.
        thread = [] if windows else ["-pthread"]
        opts["parallel"] = ["-O0" if windows else runtime_level, *rt_flags, "-D__get_cpuid_max=parallel_cpuid_max",
                            f"-DWORKER_STACK={WORKER_STACK}u", *thread]
        jobs.append([clang, *opts["parallel"], "-c", rt.with_name("parallel.c"), "-o", "parallel.o"])
        objects.extend(["parallel.o", *thread])
    if wide:
        # Supply the reviewed integer helpers with their own frame records.
        jobs.append([clang, *opts["runtime"], "-x", "c", "-c", rt.with_name("wide.inc"),
                     "-o", "wide.o"])
        objects.append("wide.o")
    # Inputs and outputs are private to this build. Complete every job
    # before linking or removing the temporary directory on failure.
    with ThreadPoolExecutor(max_workers=4) as pool_jobs:
        list(pool_jobs.map(lambda command: run(command, work), jobs))
    if runtime_tools:
        # Only GNU/Linux, matching LLVM releases and no foreign objects.
        # Keep main for the CRT and every symbol required by the actual
        # objects. GlobalDCE follows references inside the runtime, including
        # callbacks. Compile the reduced module with fresh .su evidence.
        opt, objdump = runtime_tools
        inputs = [obj for obj in objects if obj.endswith(".o") and obj != "rt.o"]
        listing = run([objdump, "-t", *inputs], work)
        symbols = set(re.findall(r"\*UND\*\s+[0-9a-f]+\s+(\w+)$", listing, re.M))
        if "__real_fast_main" not in symbols or "fast_rt_init" not in symbols:
            raise Violation("missing runtime symbol references")
        opts["trim_runtime"] = ["-passes=internalize,globaldce",
                                "-internalize-public-api-list=" + ",".join(sorted(symbols | {"main"}))]
        run([opt, *opts["trim_runtime"], "full.bc", "-o", "trim.bc"], work)
        run([clang, *opts["runtime"], "-c", "trim.bc", "-o", "rt.o"], work)
    for i, path in enumerate(extra):
        obj = f"extra{i}.o"
        run([clang, *opts["app"], "-c", path, "-o", obj], work)
        objects.append(obj)
    image = "image.exe" if windows else "image"
    run([clang, *opts["link"], *objects, *libraries, "-o", image], work)
    return work / image


def segments(image):
    """Count loadable bytes once, including zero-fill such as the region pool."""
    if (len(image) < 64 or image[:7] != b"\x7fELF\x02\x01\x01" or
            image[18:20] != b"\x3e\0" or image[16:18] not in (b"\x02\0", b"\x03\0")):
        raise Inconclusive("expected a linked ELF64 x86-64 image")
    offset, = struct.unpack_from("<Q", image, 32)
    size, count = struct.unpack_from("<HH", image, 54)
    if size != 56 or count == 0xffff or offset + size * count > len(image):
        raise Inconclusive("invalid ELF program headers")
    total = writable = zero_fill = 0
    for i in range(count):
        kind, flags, start, _, _, file_bytes, mem_bytes, _ = struct.unpack_from(
            "<II6Q", image, offset + i * size)
        if kind != 1:  # PT_LOAD
            continue
        if file_bytes > mem_bytes or start + file_bytes > len(image):
            raise Inconclusive("invalid ELF load segment")
        total += mem_bytes
        zero_fill += mem_bytes - file_bytes
        if flags & 2:  # PF_W
            writable += mem_bytes
    if total == 0:
        raise Inconclusive("missing ELF load segments")
    return dict(bytes=total, writable_bytes=writable, zero_fill_bytes=zero_fill)


def main_stack(image, functions):
    """Check the reviewed entry switch in the *linked* image. The linker
    must have placed the complete reservation in writable zero-fill."""
    code = functions.get("__wrap_fast_main", [])
    ops = [" ".join(text.split()) for _, text in code[:7]]
    if (len(ops) != 7 or ops[:2] != ["push rbp", "mov rbp,rsp"] or
            ops[4:] != ["mov rsp,rbp", "pop rbp", "ret"] or
            not re.fullmatch(r"call [0-9a-f]+ <fast_main>", ops[3]) or
            not any("<__wrap_fast_main>" in ins for name in ("main", "run_main")
                    for _, ins in functions.get(name, []))):
        raise Inconclusive("missing or unrecognized fixed main stack switch")
    load = re.fullmatch(r"lea rsp,\[rip([+-]0x[0-9a-f]+)\]", ops[2])
    if not load:
        raise Inconclusive("unknown main stack address")
    top = code[3][0] + int(load[1], 16)
    start = top - MAX_STACK - HOST_RESERVE
    offset, = struct.unpack_from("<Q", image, 32)
    size, count = struct.unpack_from("<HH", image, 54)
    for i in range(count):  # program headers already validated by segments()
        kind, flags, _, base, _, file_bytes, mem_bytes, _ = struct.unpack_from(
            "<II6Q", image, offset + i * size)
        if (kind == 1 and flags & 2 and top % 16 == 0 and
                base + file_bytes <= start and top <= base + mem_bytes):
            return top - start
    raise Inconclusive("main stack is not fully reserved in writable zero-fill")


def stack_usage(reports):
    sizes = {}
    for report in reports:
        for row in report.splitlines():
            fields = row.split("\t")
            if len(fields) != 3 or not fields[1].isdigit():
                raise Inconclusive("malformed Clang stack-usage record")
            name = fields[0].rsplit(":", 1)[-1]
            if name in sizes:
                raise Inconclusive("ambiguous native frame: " + name)
            sizes[name] = int(fields[1]) if fields[2] == "static" else None
    return sizes


def decode(disassembly):
    if isinstance(disassembly, dict):
        return disassembly
    functions = {}
    current = None
    for line in disassembly.splitlines():
        header = re.fullmatch(r"([0-9a-f]+) <([^>]+)>:", line)
        if header:
            current = header[2]
            if current in functions:
                raise Inconclusive("ambiguous native symbol: " + current)
            functions[current] = []
        elif current and line.strip():
            ins = re.fullmatch(r"\s*([0-9a-f]+):\s*(.+)", line)
            if not ins:
                raise Inconclusive("unparsed instruction: " + line)
            functions[current].append((int(ins[1], 16), ins[2].split("#")[0].strip()))
    return functions


# No implicit stack mutation or control transfer. Explicit destinations in
# the SP register family are rejected even on otherwise harmless opcodes.
ORDINARY = set(("adc add and bsf bsr bswap bt btc btr bts cmp dec endbr64 imul inc "
                "lea lzcnt mov movabs movsx movsxd movzx mul neg nop not or rol ror sar "
                "sbb shl shld shr shrd sub test xor movaps movups movdqa movdqu "
                "movq movd movss movsd pxor xorps xorpd paddq punpcklqdq "
                "addss addsd subss subsd mulss mulsd divss divsd minss minsd maxss maxsd ucomisd ucomiss "
                "cvttps2dq cvtdq2ps cvtsi2sd cvtsi2ss cvtsd2ss cvtss2sd cltq cdqe cdq cqo "
                "idiv div popcnt tzcnt movsxd movnti movhps movlps movlhps movddup "
                "movmskps movmskpd pcmpeqb pcmpeqd pcmpeqw pmovmskb pmuludq pmullw "
                "pshufb pshufd pshuflw pshufhw psrldq pslldq palignr pblendw "
                "punpcklbw punpcklwd punpckldq punpckhqdq punpckhbw punpckhwd punpckhdq "
                "pand pandn por paddb paddw paddd psubb psubw psubd psubq pcmpgtd "
                "psllq pslld psllw psrlq psrld psrlw psraw psrad pshufw pandn "
                "andps orps andnps andpd orpd andnpd addps addpd subps subpd mulps mulpd "
                "shufps shufpd unpcklps unpckhps unpcklpd unpckhpd movapd movupd "
                "cvttsd2si cvttss2si cmpsd cmpss comisd comiss sqrtsd sqrtss "
                "cpuid xgetbv sha256rnds2 sha256msg1 sha256msg2 packuswb pminub divpd divps "
                "shlx shrx sarx rorx vpermps vucomiss movlpd movhpd pmaxub pminsw pmaxsw psubusw psubusb vpbroadcastb vpbroadcastd vpcmpeqb vpmovm2b vpmovb2m vpcompressb vpopcntq vpbroadcastw pause rdtsc umonitor umwait xend kmovd kmovw kshiftrb kxnorw "
                "vbroadcastsd vbroadcastss vcvtqq2pd vcvtqq2ps vextracti32x4 vextracti64x4 "
                "vgatherqpd vgatherqps vinsertf128 vinsertf64x4 vinserti128 vinserti64x4 "
                "vinsertps vmovdqa64 vmovdqu64 vmovhpd vmovhps vpackssdw vpacksswb "
                "vpandq vpblendd vpermpd vpermq vpermt2q blendvpd pmovsxdq pmovzxbd pmovsxbd pmovzxbq pmovzxdq pextrq pminud vinserti32x4 vpextrq vpgatherqq vpminsq "
                "vpmullq vpternlogd vptestmq vpxord vpxorq vshuff64x2 vucomisd "
                "vzeroupper vextractf128 vextracti128 vblendvpd vpbroadcastq "
                "vpcmpgtq vpmovzxbq cmpeqsd cmpltsd cmplesd cmpunordsd cmpneqsd "
                "cmpnlesd cmpnltsd cmpordsd cmpeqss cmpltss cmpless cmpunordss "
                "cmpneqss cmpnless cmpnltss cmpordss").split())
ORDINARY.update("v" + name for name in tuple(ORDINARY) if name.startswith(
    ("mov", "p", "shuf", "unpck", "xor", "and", "or", "add", "sub", "mul", "div", "cvt", "cmp")))
CONDITION = r"(?:a|ae|b|be|c|e|g|ge|l|le|na|nae|nb|nbe|nc|ne|ng|nge|nl|nle|no|np|ns|nz|o|p|pe|po|s|z)"
GPR64_NO_SP = r"r(?:[abcd]x|[ds]i|bp|[89]|1[0-5])"
# LLVM and GNU objdump print the scale on opposite sides of the index.
ADDRESS64 = (rf"\[(?:{GPR64_NO_SP}|rsp)(?:\+(?:[1248]\*{GPR64_NO_SP}|{GPR64_NO_SP}(?:\*[1248])?))?"
             r"(?:[+-]0x[0-9a-f]+)?\]")
VECTOR_ADDRESS = rf"(?:{ADDRESS64}|\[rip(?:[+-]0x[0-9a-f]+)?\])"
FMA3 = re.compile(r"vfn?m(?:add|sub)(?:132|213|231)([ps][sd])")


# EVEX has 32 registers even on 128- and 256-bit AVX-512VL instructions.
# Keep VEX-only forms on the narrower register files below.
EVEX_NUMBER = r"(?:[0-9]|[12][0-9]|3[01])"
EVEX_MASK = r"(?:\{k[1-7]\}(?:\{z\})?)?"
EVEX_KERNELS = {"vcvtuqq2pd", "vextractf32x4", "vpermi2q", "vpermilps",
                "vpscatterqq", "vscatterqpd", "vpcmpeqq"}


def evex_kernel(op, args):
    """Check exact vector widths, immediate lanes and scatter write masks."""
    for width in ("xmm", "ymm", "zmm"):
        vec = width + EVEX_NUMBER
        mem = width.upper() + "WORD PTR " + VECTOR_ADDRESS
        if op == "vcvtuqq2pd":
            pattern = rf"{vec}{EVEX_MASK},(?:{vec}|{mem})"
        elif op == "vextractf32x4":
            if width == "xmm":
                continue
            lane = "[01]" if width == "ymm" else "[0-3]"
            pattern = rf"xmm{EVEX_NUMBER}{EVEX_MASK},{vec},0x{lane}"
        elif op == "vpermi2q":
            pattern = rf"{vec}{EVEX_MASK},{vec},(?:{vec}|{mem})"
        elif op == "vpermilps":
            pattern = rf"{vec}{EVEX_MASK},(?:{vec}|{mem}),0x[0-9a-f]{{1,2}}"
        elif op == "vpcmpeqq":
            pattern = rf"k[0-7],{vec},(?:{vec}|{mem})"
        elif op in ("vpscatterqq", "vscatterqpd"):
            # LLVM prints the scale first. GNU prints it after the index.
            # Only memory and the mask change, never the address registers.
            index = rf"(?:8\*{vec}|{vec}\*8)"
            pattern = rf"QWORD PTR \[{GPR64_NO_SP}\+{index}(?:[+-]0x[0-9a-f]+)?\] ?\{{k[1-7]\}},{vec}"
        else:
            return False
        if re.fullmatch(pattern, args):
            return True
    return False


# SSE forms emitted by Clang on x86-64. These only write an XMM
# register, except PEXTRB. The trace invalidates a saved base on an EBP write.
SSE_XMM = r"xmm(?:[0-9]|1[0-5])"
SSE_SOURCE = rf"(?:{SSE_XMM}|XMMWORD PTR {VECTOR_ADDRESS})"
SSE_GPR = r"(?:e(?:[abcd]x|[ds]i|bp)|r(?:[89]|1[0-5])d)"
SSE_PAIR = {"pcmpeqq", "addsubpd", "haddpd", "pmuldq", "psadbw", "cmpunordpd",
            "packusdw", "packsswb", "packssdw"}
STACK_ALIGNMENT_PADDING = {
    "rsp,-0x20": 31, "rsp,0xffffffffffffffe0": 31,
    "rsp,-0x40": 63, "rsp,0xffffffffffffffc0": 63,
}


def delta(op, args):
    if op in SSE_PAIR and re.fullmatch(rf"{SSE_XMM},{SSE_SOURCE}", args):
        return 0
    if op == "blendpd" and re.fullmatch(rf"{SSE_XMM},{SSE_SOURCE},0x[0-3]", args):
        return 0
    if op == "pextrb" and re.fullmatch(rf"{SSE_GPR},{SSE_XMM},0x[0-9a-f]", args):
        return 0
    if op == "pinsrd" and re.fullmatch(rf"{SSE_XMM},{SSE_GPR},0x[0-3]", args):
        return 0
    if op in EVEX_KERNELS and evex_kernel(op, args):
        return 0
    # These three-operand instructions only write a vector. Packed
    # memory operands span a full register. Scalar FMA reads one element.
    # Limit EVEX masks to the destination and reject unsupported modifiers.
    fma = FMA3.fullmatch(op) if op.startswith("vf") else None
    if fma or op in {"vpsllvq", "vpsllvd", "vpsrlvq", "vpsrlvd", "vpsravd", "vpsravq", "vpackusdw", "vpmuldq"}:
        scalar = {"ss": "DWORD", "sd": "QWORD"}.get(fma[1]) if fma else None
        for width in (("xmm",) if scalar else ("xmm", "ymm", "zmm")):
            vec = width + EVEX_NUMBER
            mask = EVEX_MASK
            mem = (scalar or width.upper()+"WORD") + " PTR " + VECTOR_ADDRESS
            if re.fullmatch(rf"{vec}{mask},{vec},(?:{vec}|{mem})", args):
                return 0
    # PREFETCHT0 takes one byte memory operand and changes no registers.
    if op == "prefetcht0" and re.fullmatch("BYTE PTR " + ADDRESS64, args):
        return 0
    # A masked load/store changes a vector or memory, never a GPR.
    if op == "vmaskmovpd":
        vec = r"ymm(?:[0-9]|1[0-5])"
        mem = "YMMWORD PTR " + ADDRESS64
        if re.fullmatch(rf"(?:{vec},{vec},{mem}|{mem},{vec},{vec})", args):
            return 0
    # These AVX forms write only the vector register bank. Require
    # exact register classes and arity for each disassembled form.
    if op == "vperm2i128":
        vec = r"ymm(?:[0-9]|1[0-5])"
        mem = "YMMWORD PTR " + VECTOR_ADDRESS
        if re.fullmatch(rf"{vec},{vec},(?:{vec}|{mem}),0x[0-9a-f]{{1,2}}", args):
            return 0
    if op in {"vmovshdup", "vmovsldup"}:
        for width in ("xmm", "ymm"):
            vec = width + r"(?:[0-9]|1[0-5])"
            mem = width.upper() + "WORD PTR " + VECTOR_ADDRESS
            if re.fullmatch(rf"{vec},(?:{vec}|{mem})", args):
                return 0
    if op == "vsqrtpd" and re.fullmatch(r"xmm(?:[0-9]|1[0-5]),xmm(?:[0-9]|1[0-5])", args):
        return 0
    if op in {"vcmpeq_uqsd", "vcmplepd", "vcmpneq_oqpd"} and re.fullmatch(
            r"xmm(?:[0-9]|1[0-5]),xmm(?:[0-9]|1[0-5]),xmm(?:[0-9]|1[0-5])", args):
        return 0
    # Extract a word to a non-stack 32-bit register. Memory destinations
    # and writes to the stack or frame pointer do not match.
    if op in {"pextrw", "vpextrw"} and re.fullmatch(
            r"(?:e(?:[abcd]x|[ds]i)|r(?:[89]|1[0-5])d),xmm(?:[0-9]|1[0-5]),0x[0-7]", args):
        return 0
    if op in {"vminsd", "vmaxsd",
              "cvtdq2pd", "minpd", "maxpd", "movhlps", "vsqrtsd", "vpinsrq", "vpinsrd", "sqrtpd",
              "cmpeqpd", "cmplepd", "cmpltpd", "cmpnltpd", "cmpnlepd", "pcmpgtb",
              "cmpneqpd", "pinsrw"} and re.fullmatch(
            r"xmm(?:[0-9]|1[0-5]),.+", args):
        return 0
    # AVX2 byte shuffles, packed arithmetic and FP64 contraction.
    # VTEST only sets flags. All other destinations must be vector registers.
    if op in {"vpcmpeqq", "vcvtdq2pd", "vblendpd", "vcmpnlepd", "vcmpltpd", "vperm2f128",
              "vbroadcasti128", "vpcmpgtb", "vpermd", "vpmaddubsw", "vpmaddwd",
              "vpmulhuw", "vpaddusb", "vpaddsw", "vptest", "vmaxpd"} and re.fullmatch(
                  r"[xy]mm(?:[0-9]|1[0-5]),.+", args):
        return 0
    # Clang 19 emits this widening load in the AVX-512 range kernels.
    # Only the vector register is written. Never admit an SP destination.
    if op in {"vpmovsxbq", "vporq"} and re.fullmatch(r"[xyz]mm(?:[12]?\d|3[01]),.+", args):
        return 0
    # Clang on Win64 folds a 64-bit load into BZHI's second operand.
    # Only the destination and flags change. RSP can be a read-only base.
    if op == "bzhi" and re.fullmatch(rf"{GPR64_NO_SP},QWORD PTR {ADDRESS64},{GPR64_NO_SP}", args):
        return 0
    # Register forms use a common operand width and no SP destination.
    if op in {"andn", "bzhi", "bextr"} and re.fullmatch(
            r"(?:r(?:[abcd]x|[ds]i|bp|[89]|1[0-5])(?:,r(?:[abcd]x|[ds]i|[bs]p|[89]|1[0-5])){2}|"
            r"(?:e(?:[abcd]x|[ds]i|bp)|r(?:[89]|1[0-5])d)(?:,(?:e(?:[abcd]x|[ds]i|[bs]p)|r(?:[89]|1[0-5])d)){2})", args):
        return 0
    # BMI1 BLSR clears the low set bit. Only admit equal-width register
    # operands with a non-stack destination. The frame pointer check in
    # trace still applies when RBP is being used to recover RSP.
    if op == "blsr" and re.fullmatch(
            r"(?:(?:r(?:[abcd]x|[ds]i|bp|[89]|1[0-5])),r(?:[abcd]x|[ds]i|[bs]p|[89]|1[0-5])|"
            r"(?:e(?:[abcd]x|[ds]i|bp)|r(?:[89]|1[0-5])d),(?:e(?:[abcd]x|[ds]i|[bs]p)|r(?:[89]|1[0-5])d))", args):
        return 0
    # CWDE sign-extends AX into EAX. The instruction has no operands.
    if op == "cwde" and not args:
        return 0
    # LLVM shows a sign-extended immediate as negative. A 64-bit PUSH
    # still consumes eight bytes even for the short immediate encoding.
    if op == "push" and re.fullmatch(r"-0x[0-9a-f]{1,8}", args) and int(args, 16) >= -(1 << 31):
        return 8
    if op == "push" and re.fullmatch(r"(?:0x[0-9a-f]+|QWORD PTR .+)", args):
        return 8
    if op in ("push", "pop") and re.fullmatch(r"r(?:[abcd]x|[ds]i|bp|[89]|1[0-5])", args):
        return 8 if op == "push" else -8
    if op in ("sub", "add") and re.fullmatch(r"rsp,0x[\da-f]+", args):
        count = int(args[4:], 16)
        if count < 1 << 31:
            return count if op == "sub" else -count
    if op == "lea" and (step := re.fullmatch(r"rsp,\[rsp([+-]0x[0-9a-f]+)\]", args)):
        displacement = int(step[1], 16)
        if -(1 << 31) <= displacement < 1 << 31:
            return -displacement
    if op == "lock" and re.fullmatch(r"(?:cmpxchg|or|and|add|sub|xadd|inc|dec) (?:Q|D)WORD PTR .+", args):
        if not re.search(r",(?:rsp|esp|sp|spl)$", args):
            return 0
    if op in ("mulx", "xchg") and not re.search(r"(?:^|,)\s*(?:rsp|esp|sp|spl)(?:,|$)", args):
        return 0
    if op in ("cs", "data16") and re.match(r"(?:(?:cs|data16) )*nop\b", args):
        return 0
    if ((op in ORDINARY or re.fullmatch(r"(?:set|cmov)" + CONDITION, op)) and
            not re.match(r"(?:rsp|esp|sp|spl)(?:,|$)", args)):
        return 0
    raise Inconclusive("unsupported native stack/control instruction: " + op + " " + args)


# Only reviewed non-reentrant library boundaries. Stubs and the library
# internals are outside the certificate. Import identity comes from the
# linked image or its map, never just from a user function's name.
SYSTEM = set(("mmap munmap read write close lseek open pread fstat _exit __errno_location fork "
              "execve waitpid memcpy memset memmove memcmp").split())
# System.Time and Network.Socket use these POSIX imports on both platforms.
# They have no application callback. As with read/write, the ordinary
# profile charges library internals to the external reserve.
POSIX_IO = {"clock_gettime", "connect", "socket", "listen", "accept", "setsockopt",
            "bind", "send", "recv", "shutdown", "getaddrinfo", "freeaddrinfo"}
# Linux geteuid() is a scalar libc query without an application callback. As
# with fstat, the external implementation is charged to the host reserve.
LINUX_SYSTEM = POSIX_IO | {"memfd_create", "ftruncate", "fcntl", "flock", "msync", "usleep", "geteuid"}
THREAD_SYSTEM = set(("__sched_cpucount getenv nanosleep pthread_attr_destroy pthread_attr_init "
                     "pthread_attr_setstacksize pthread_cond_destroy pthread_cond_init "
                     "pthread_cond_signal pthread_cond_wait pthread_create pthread_join "
                     "pthread_mutex_lock pthread_mutex_unlock sched_getaffinity sched_getcpu "
                     "sched_setaffinity sched_yield strcmp syscall").split())
DARWIN = POSIX_IO | set("__error _NSGetEnviron fstat$INODE64 bzero __bzero memset_pattern16".split())
WIN_SYSTEM = set(images.WIN_PROVIDERS) | set(("_write _read _close _lseeki64 _errno _wsopen_s VirtualAlloc CompareStringOrdinal "
                  "MultiByteToWideChar WideCharToMultiByte CreateProcessW CloseHandle "
                  "GetExitCodeProcess WaitForSingleObject").split())
WIN_THREADS = set(("AcquireSRWLockExclusive ReleaseSRWLockExclusive SleepConditionVariableSRW "
                   "WakeConditionVariable InitializeConditionVariable _beginthreadex SwitchToThread "
                   "Sleep GetNumaProcessorNode GetCurrentProcessorNumber GetActiveProcessorGroupCount "
                   "GetProcessAffinityMask GetCurrentProcess SetThreadAffinityMask GetCurrentThread").split())
NORETURN = {"fast_rt_panic", "fast_rt_panic_str", "fast_rt_exit", "_exit@plt"}


class Growth(Inconclusive):
    def __init__(self, path):
        self.path = path
        super().__init__("recursive native call grows the stack: " + " -> ".join(path))


def windows_probes(code, size):
    """Accept the Win64 ABI's constant stack probe sequence only as
    a unit. The CRT helper probes the requested range and preserves RAX."""
    if not any("<__chkstk>" in text for _, text in code):
        return code
    targets = {int(m[1], 16) for _, text in code
               if (m := re.fullmatch(r"\w+ ([0-9a-f]+) <.*>", text))}
    result = code.copy()
    for i, (addr, text) in enumerate(code):
        if not re.fullmatch(r"call [0-9a-f]+ <__chkstk>", text):
            continue
        m = re.fullmatch(r"mov eax,(0x[0-9a-f]+)", code[i-1][1]) if i else None
        if (not m or i+1 >= len(code) or code[i+1][1] != "sub rsp,rax"
                or int(m[1], 16) > size or addr in targets or code[i+1][0] in targets):
            raise Inconclusive("unknown Win64 stack probe sequence")
        result[i] = addr, "nop"
        result[i+1] = code[i+1][0], "sub rsp," + m[1]
    return result


def trace(functions, sizes, entry, allowed=None, runtime=(), scheduler=(), kernels=(), kind=images.LINUX, *,
          boundaries=None, kuda=None):
    """Collect reachable instructions. Only a verified closed resource entry
    may exclude infeasible runtime edges. All other entries include errors."""
    frames, graph, tails, excluded, external = {}, {}, {}, set(), set()
    may_return, must_stop, tail_callers = set(), [], {}
    closed = allowed is not None
    arm = kind == images.MAC_ARM
    system = SYSTEM | {images.LINUX: LINUX_SYSTEM, images.WINDOWS: WIN_SYSTEM,
                       images.MAC_ARM: DARWIN}[kind]
    threads = THREAD_SYSTEM | (WIN_THREADS if kind == images.WINDOWS else set())
    todo = [entry]
    while todo:
        name = todo.pop()
        if name in frames:
            continue
        if ((closed and name not in allowed) or not functions.get(name) or
                sizes.get(name) is None):
            raise Inconclusive("unknown, dynamic or missing native frame: " + name)
        code = functions[name]
        locations = {addr: i for i, (addr, _) in enumerate(code)}
        if kind == images.WINDOWS:
            code = windows_probes(code, sizes[name])
        # A final BL to a local noreturn wrapper can precede Mach-O zero fill.
        # Keep the words in the CFG so any branch into them still fails.
        terminal_call_end = len(code)
        if arm:
            while terminal_call_end and code[terminal_call_end - 1][1] == "udf #0x0":
                terminal_call_end -= 1
        elif kind == images.LINUX:
            # A linker can align the following symbol with x86 NOPs. Keep their
            # addresses in the CFG. Only a direct local call whose entire tail
            # closure cannot return can suppress its own fallthrough below.
            while terminal_call_end and re.fullmatch(
                    r"xchg\s+ax,ax|(?:(?:data16|cs)\s+)*nop(?:\s+(?:WORD|DWORD|QWORD) PTR "
                    r"\[rax(?:\+rax\*1)?(?:\+0x0)?\])?", code[terminal_call_end - 1][1]):
                terminal_call_end -= 1
        # Optimized code also uses the ABI frame register as an ordinary
        # local. Track it only when the function restores SP from it.
        uses_base = any(re.match(r"(?:sub\s+sp, x29,|mov\s+rsp,rbp|lea\s+rsp,\[rbp)", ins)
                        for _, ins in code)
        # Track the saved frame pointer and alignment uncertainty through
        # joins. Padding can only be discarded by restoring the saved base.
        pending, seen, calls, jumps = [(0, 0, None, False)], {}, set(), set()
        peak = 0
        while pending:
            i, depth, saved, aligned = pending.pop()
            if i in seen:
                if (depth, saved, aligned) != seen[i]:
                    raise Inconclusive("inconsistent stack depth in " + name)
                continue
            if i >= len(code) or depth < 0:
                raise Inconclusive("unexpected fallthrough or stack underflow in " + name)
            seen[i] = (depth, saved, aligned)
            peak = max(peak, depth)
            parts = code[i][1].split(None, 1)
            op = parts[0]
            args = parts[1] if len(parts) == 2 else ""
            if op == "ret":
                if depth or aligned or args:
                    raise Inconclusive("unbalanced native return in " + name)
                may_return.add(name)
                continue
            if op == ("brk" if arm else "ud2"):
                continue
            if op in ("call", "jmp", "xbegin") or re.fullmatch("j" + CONDITION, op):
                dest = re.fullmatch(r"([0-9a-f]+) <([^>]+)>", args)
                if not dest:
                    # In the pinned runtime these C pointer fields have a
                    # closed set of assignments. A discarded target cannot
                    # have its address stored by any live initializer.
                    ku_call = (kuda and not closed and kind == images.LINUX and op == "call" and
                               re.fullmatch(r"(?:r(?:[abcd]x|[sd]i|bp|[89]|1[0-5])|QWORD PTR \[r\w+(?:[+-]0x[\da-f]+)?\])", args))
                    if ku_call and name in kuda["callbacks"]:
                        targets = kuda["callbacks"][name]
                        if not targets:
                            raise Inconclusive("empty KUDA callback set in " + name)
                        calls.update(targets)
                    elif ku_call and kuda["driver_functions"].get(name):
                        external.update("libcuda.so.1:" + n for n in kuda["driver_functions"][name])
                    elif arm and name == "current_role" and name in scheduler and op == "call":
                        external.add("Darwin TLS descriptor")
                    elif (name in scheduler and name in ("schedule", "execute", "run_slice", "fast_rt_series")
                            and op in ("jmp", "call") and kernels):
                        if op == "jmp" and (depth or aligned):
                            raise Inconclusive("unbalanced scheduler tail transfer in " + name)
                        (calls if op == "call" else jumps).update(kernels)
                        if op == "jmp":
                            continue
                    elif not closed and name in runtime and op == "call" and name in (
                            "fd_write_buf", "fast_rt_h_set_buf"):
                        if "rewind_input" in functions:
                            calls.add("rewind_input")
                        else:
                            excluded.add((name, "uninitialized restore_position"))
                    elif not closed and name in runtime and op == "call" and name in (
                            "sha2_update", "sha2_finish", "fast_rt_sha2_bytes"):
                        # Apple Silicon can fold the feature check to true
                        # and remove the scalar implementation entirely.
                        blocks = {"sha2_scalar", "sha2_x86", "sha2_arm"} & functions.keys()
                        if not blocks or not blocks.issubset(runtime):
                            raise Inconclusive("missing reviewed SHA-2 target")
                        calls.update(blocks)
                    else:
                        raise Inconclusive("indirect or unresolved control transfer in " + name + ": " + args)
                    pending.append((i + 1, depth, saved, aligned))
                    continue
                addr, target = int(dest[1], 16), dest[2]
                if op != "call" and addr in locations:
                    pending.append((locations[addr], depth, saved, aligned))
                else:
                    if op != "call" and (depth or aligned):
                        raise Inconclusive("nonzero stack delta at tail transfer in " + name)
                    if not closed and target.endswith("@plt") and (
                            target[:-4] in system or name in scheduler and target[:-4] in threads
                            or kind == images.LINUX and boundaries and target[:-4] in boundaries.get(name, ())):
                        external.add(target)
                        if op != "call" and target not in NORETURN:
                            may_return.add(name)
                    elif not functions.get(target) or functions[target][0][0] != addr:
                        raise Inconclusive("non-entry transfer from " + name + " to " + target)
                    elif closed and ((name in (ENTER, CHECK, EXIT, ALLOC) and target == "fast_rt_panic")
                                     or (name == FLUSH and target == "flush_slot")):
                        excluded.add((name, target))
                    else:
                        if closed and name in (ENTER, EXIT) and target == "sync_region_ptrs":
                            allowed.add(target)
                        (calls if op == "call" else jumps).add(target)
                    if op == "call" and target in NORETURN:
                        continue
                    if op == "call" and target in calls and (i + 1 == terminal_call_end or
                            (kind == images.WINDOWS and code[i + 1][1] == "int3")):
                        # Suppress only this fallthrough edge, subject to the
                        # nonreturn check on the entire tail closure below.
                        must_stop.append((name, target))
                        continue
                if op == "jmp":
                    continue
            elif arm:
                if uses_base and not aligned and op == "add" and (m := re.fullmatch(r"x29, sp, " + arm64.IMM, args)):
                    saved = depth - int(m[1], 0)
                elif uses_base and not aligned and op == "mov" and args == "x29, sp":
                    saved = depth
                elif not aligned and saved is not None and op == "and" and args.startswith("sp,"):
                    depth += arm64.alignment(code, i)
                    aligned = True
                elif saved is not None and op == "sub" and (m := re.fullmatch(r"sp, x29, " + arm64.IMM, args)):
                    depth, aligned = saved + int(m[1], 0), False
                else:
                    if ((re.match(r"[wx]29,", args) and not op.startswith("st")) or
                            (op.startswith("ld") and re.match(r"[wx]\d+, [wx]29,", args))):
                        saved = None
                    depth = arm64.step(op, args, depth)
            elif uses_base and not aligned and op == "mov" and args == "rbp,rsp":
                saved = depth
            elif (uses_base and not aligned and kind == images.WINDOWS and op == "lea" and
                  (base := re.fullmatch(r"rbp,\[rsp\+(0x[0-9a-f]+)\]", args))):
                saved = depth - int(base[1], 16)
            elif saved is not None and op == "and" and args in STACK_ALIGNMENT_PADDING:
                # Rounding RSP down can cost up to alignment - 1 bytes.
                # Keep that charge until the original base is restored.
                depth += STACK_ALIGNMENT_PADDING[args]
                aligned = True
            elif saved is not None and op == "mov" and args == "rsp,rbp":
                depth, aligned = saved, False
            elif (saved is not None and op == "lea" and
                  (restore := re.fullmatch(r"rsp,\[rbp([+-]0x[0-9a-f]+)\]", args))):
                depth, aligned = saved - int(restore[1], 16), False
            else:
                if saved is not None and (re.match(r"(?:rbp|ebp|bp|bpl)(?:,|$)", args) or
                                          (op in ("xchg", "mulx", "lock") and "bp" in args)):
                    saved = None
                depth += delta(op, args)
            pending.append((i + 1, depth, saved, aligned))

        own = max(peak, sizes[name]) + 8 + 128
        frames[name] = {"clang_bytes": sizes[name], "observed_sp_delta": peak,
                        "charged_bytes": own}
        graph[name] = sorted(calls | jumps)
        # If both kinds of transfer exist, charge the ordinary call.
        tails[name] = sorted(jumps - calls)
        for target in jumps:
            tail_callers.setdefault(target, []).append(name)
        todo.extend(graph[name])
    returning = list(may_return)
    while returning:
        for caller in tail_callers.get(returning.pop(), ()):
            if caller not in may_return:
                may_return.add(caller)
                returning.append(caller)
    for caller, callee in must_stop:
        if callee in may_return:
            raise Inconclusive("unexpected fallthrough after returning call in " + caller)
    return dict(frames=frames, calls=graph, tail_jumps=tails,
                excluded_by_contract=sorted(excluded), external_calls=sorted(external))


def route(graph, start, end):
    """Reconstruct one diagnostic path without storing a path per frame."""
    parents, queue = {start: None}, deque([start])
    while queue:
        name = queue.popleft()
        if name == end:
            path = []
            while name is not None:
                path.append(name)
                name = parents[name]
            return path[::-1]
        for child in graph[name]:
            if child not in parents:
                parents[child] = name
                queue.append(child)
    raise Inconclusive("disconnected native call graph")


def components(graph, entry):
    """Iterative Kosaraju traversal. Components are in caller-first order."""
    reverse = {name: [] for name in graph}
    for name, children in graph.items():
        for child in children:
            reverse[child].append(name)
    seen, finished, todo = set(), [], [(entry, False)]
    while todo:
        name, done = todo.pop()
        if done:
            finished.append(name)
        elif name not in seen:
            seen.add(name)
            todo.append((name, True))
            todo.extend((child, False) for child in graph[name])
    if len(seen) != len(graph):
        raise Inconclusive("disconnected native call graph")
    groups, group = [], {}
    for root in reversed(finished):
        if root in group:
            continue
        members, pending = [], [root]
        while pending:
            name = pending.pop()
            if name not in group:
                group[name] = root
                members.append(name)
                pending.extend(reverse[name])
        groups.append(members)
    return groups, group


def summarize(result, entry, *, charge_jumps=False, guarded=None, limit=None):
    """Collapse tail cycles and independently checked descending cycles.
    For a guarded component, bound(r) = exit_bound + r * max_internal_cost.
    Rank zero still enters a real frame and can invoke the panic path."""
    frames, graph, tails = result["frames"], result["calls"], result["tail_jumps"]
    groups, group = components(graph, entry)
    paths = {}
    for members in reversed(groups):
        root = group[members[0]]
        peak, depth = 0, 0
        growth = 0
        missing = None
        steps = [None, None]
        for name in members:
            own = frames[name]["charged_bytes"]
            if own > peak:
                peak, steps[0] = own, (name, None)
            if depth < 1:
                depth, steps[1] = 1, (name, None)
            free = set() if charge_jumps else set(tails[name])
            for fn in graph[name]:
                grows = fn not in free
                if group[fn] == root:
                    if not guarded or fn not in guarded.get(name, ()):
                        missing = (name, fn)
                    if grows:
                        growth = max(growth, own)
                    continue
                size = frames[fn]["subtree_bytes"] + (own if grows else 0)
                count = frames[fn]["subtree_depth"] + int(grows)
                if size > peak:
                    peak, steps[0] = size, (name if grows else None, group[fn])
                if count > depth:
                    depth, steps[1] = count, (name if grows else None, group[fn])
        if growth:
            if missing or charge_jumps or limit is None or not 1 <= limit < MAX_CALL_DEPTH:
                src, dst = missing or next((n, f) for n in members for f in graph[n] if group[f] == root)
                raise Growth(route(graph, entry, src) + route(graph, dst, src))
            result.setdefault("bounded_components", {})[root] = dict(
                members=sorted(members), limit=limit, base_bytes=peak,
                base_depth=depth, step_bytes=growth)
            peak += limit * growth
            depth += limit
        paths[root] = steps
        for name in members:
            frames[name].update(subtree_bytes=peak, subtree_depth=depth)

    def witness(index):
        path, root = [], group[entry]
        while root is not None:
            name, root = paths[root][index]
            if name is not None:
                path.append(name)
        return path

    result.update(bytes=frames[entry]["subtree_bytes"], call_depth=frames[entry]["subtree_depth"],
                  critical_path=witness(0), depth_path=witness(1))
    return result


def bound(disassembly, reports, entry, allowed, kind=images.LINUX):
    # Preserve the conservative resource profile's charge for each transfer.
    return summarize(trace(decode(disassembly), stack_usage(reports), entry, allowed, kind=kind),
                     entry, charge_jumps=True)
