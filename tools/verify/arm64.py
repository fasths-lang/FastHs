"""Stack effects of the Apple Silicon instructions emitted by Clang."""
import re

from effects import Inconclusive


# Branches and returns are handled by the common CFG walker. Keep a
# positive list even for instructions with no implicit stack effects.
ORDINARY = set("""
adc adcs add addp adds adr adrp and ands asr asrv bfi bfxil bic bics bif bit bsl
cas casa casal casl ccmn ccmp cinc cinv clz cls cmeq cmge cmgt cmhi cmhs
cmle cmlt cmn cmp cneg cnt csel cset csetm csinc csinv csneg dmb dup eon eor eor3 bcax
ext extr fabs facge fadd faddp fccmp fcmeq fcmge fcmgt fcmlt fcmp fcsel fabd fcvtn fcvtn2 fcvt fcvtas fcvtms fcvtps fcvtzs fcvtzu
fdiv fmadd fmax fmaxnm fmin fmov fmsub fmul fneg fnmadd fnmsub fnmul frinti frintm
frintn frintp frintz fsqrt fsub ins lsl lslv lsr lsrv madd mls mneg mov movi movk
movn movz mrs msub mul mvn mvni neg negs ngc ngcs nop orn orr rev rev16 rev32 rev64
ror rorv rbit sbc sbcs sbfiz sbfx scvtf sdiv sha256h sha256h2 sha256su0 sha256su1
shl shrn sli smaddl smov smsubl smulh smull sshl sshll sshll2 sshr sub subs sxtb sxth sxtw tbl trn1 tst
ubfiz ubfx ucvtf udiv umaddl uminv umaxv umov umlal umlal2 umsubl umulh umull umull2 uaddw uaddw2 udot ushll ushll2 ushl
ushr usra uxtb uxth uxtw xtn xtn2 yield zip1 zip2 uzp1 uzp2 addv uaddlv uaddlp lslv
""".split())
MEMORY = set("""
ldar ldarb ldarh ldapr ldaprb ldaprh ldapur ldaxr ldaxrb ldaxrh ldxr
ldp ldpsw ldnp ldr ldrb ldrh ldrsb ldrsh ldrsw ldur ldurb ldurh ldursb ldursh ldursw
stlr stlrb stlrh stlxr stlxrb stlxrh stxr stp stnp str strb strh stur sturb sturh
ld1 ld1r ld2 ld3 ld4 st1 st2 st3 st4 prfm
""".split())
IMM = r"#(-?(?:0x[0-9a-f]+|[0-9]+))"


# STLUR is a release store with a signed nine-bit byte offset. It has
# no pre-indexed or post-indexed encoding and never writes its base.
REGISTER = r"(?:[0-9]|[12][0-9]|30)"
RELEASE_STORE = re.compile(rf"[wx](?:{REGISTER}|zr), \[(?:x{REGISTER}|sp)(?:, {IMM})?\]")


def step(op, args, depth):
    """Return the new distance below entry SP. Only constant adjustments
    are admissible. Never infer a frame size from a register's name."""
    base = op.split(".", 1)[0]
    if op in ("sub", "add") and (m := re.fullmatch(r"sp, sp, " + IMM + r"(, lsl #(?:12|0xc))?", args)):
        offset = int(m[1], 0) << (12 if m[2] else 0)
        depth += offset if op == "sub" else -offset
    elif op == "stlur":
        store = RELEASE_STORE.fullmatch(args)
        if not store or not -256 <= int(store[1] or "0", 0) <= 255:
            raise Inconclusive("unsupported arm64 release store: " + args)
    elif base in MEMORY or re.fullmatch(r"(?:ldadd|ldset|ldclr|swp|cas)(?:a?l?)[bh]?", base):
        # A post-indexed replicate load can advance a GPR. Never treat a
        # changed frame pointer as a reliable source for an SP restore.
        if base == "ld1r" and re.search(r"\[(?:x29|fp)\](?:,|!)", args):
            raise Inconclusive("unsupported arm64 FP writeback: " + op + " " + args)
        if re.search(r"\[sp\b", args):
            pre = re.search(r"\[sp, " + IMM + r"\]!$", args)
            post = re.search(r"\[sp\], " + IMM + "$", args)
            if pre or post:
                if base not in ("ldp", "stp", "ldr", "str", "ldrb", "strb", "ldrh", "strh"):
                    raise Inconclusive("unsupported arm64 SP writeback: " + op + " " + args)
                depth -= int((pre or post)[1], 0)
            elif "!" in args or "]," in args:
                raise Inconclusive("unresolved arm64 SP writeback: " + args)
    elif base not in ORDINARY or re.match(r"w?sp(?:,|$)", args):
        raise Inconclusive("unsupported arm64 stack/control instruction: " + op + " " + args)
    if depth % 16:
        raise Inconclusive("misaligned arm64 stack")
    return depth


def alignment(code, index):
    """Recover the straight-line Clang sequence computing aligned SP.
    Reject any alternate entry into the sequence, including a loop edge."""
    match = re.fullmatch(r"and sp, (x[0-9]+), #0xffffffffffffffc0", code[index][1])
    if not match or index < 1:
        raise Inconclusive("unknown arm64 alignment")
    reg = match[1]
    first = index - 1
    low = re.fullmatch(rf"sub {reg}, {reg}, " + IMM, code[first][1])
    if low:
        first -= 1
    high = re.fullmatch(rf"sub {reg}, sp, " + IMM + r"(, lsl #(?:12|0xc))?", code[first][1])
    if first < 0 or not high:
        raise Inconclusive("unknown arm64 frame before alignment")
    interior = {addr for addr, _ in code[first+1:index+1]}
    for _, ins in code:
        branch = re.fullmatch(r"(?:call|jmp|jne) ([0-9a-f]+) <.*>", ins)
        if branch and int(branch[1], 16) in interior:
            raise Inconclusive("branch into arm64 alignment sequence")
    amount = (int(high[1], 0) << (12 if high[2] else 0)) + (int(low[1], 0) if low else 0)
    if amount < 0 or amount % 16:
        raise Inconclusive("unexpected arm64 alignment size")
    return amount + 48  # SP is 16-byte aligned on entry.
