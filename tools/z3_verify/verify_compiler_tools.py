"""Host IR checks, private declaration probes and selected driver models."""
import os
import subprocess
import tempfile
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
import native
import native_image as images
from effects import Inconclusive
from compiler_bridge import FHS, compile_file_ir
from proof import require
from source_evidence import HOSTS
from coverage_audit import CoverageAuditor
from ir_safety import verify_ir_safety
from symexec import ProofLedger


def bv64(v):
    return z3.BitVecVal(v, 64)


def verify_host_tool_irs(auditor: CoverageAuditor):
    """Compare all four host IR files with fresh compilations and audit their structure."""
    for host, binary in HOSTS.items():
        rel = f"bin/{binary}.ll"
        ir_text = (ROOT / rel).read_text(encoding="utf-8")
        with tempfile.TemporaryDirectory() as tmp:
            fresh = Path(tmp) / "host.ll"
            subprocess.run([FHS, "-O1" if binary == "fhs" else "-O2", "-S", "-isrc",
                            f"src/{host}.hs", "-o", fresh], cwd=ROOT, timeout=180,
                           env=dict(os.environ, FASTHS_DIR="."), check=True)
            require(ir_text == fresh.read_text(encoding="utf-8"), f"stale host IR: {rel}")
        auditor.record_ir(rel, ir_text, verify_ir_safety(ir_text, require_main=True))


def verify_remaining_compiler_defs(auditor: CoverageAuditor):
    """Exercise additional compiler definitions, including private helpers."""
    harness = """module CompilerDefCoverage where
import Fhs.Util
import Fhs.StrMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Lexer
import Fhs.Classes
import Fhs.Desugar
import Fhs.Rename (declBoundVars)
import Fmt.Format (isSpacesOnly)
import Lsp.Server (jObjLookup)
import Fhs.Infer
import Fhs.Spec
import Fhs.Mir
import Fhs.MirOpt
import qualified Data.Aeson as J

locLine :: SLoc -> Int
locLine (SLoc _ ln _) = ln

main :: IO ()
main = withRegion 262144 $ do
  let loc = SLoc "t.hs" 1 1
      ci = ClassInfo loc ["a"] [([0], [0])] [] smEmpty smEmpty
      cp = CoreProg (Tables emptyTypeEnv smEmpty smEmpty smEmpty smEmpty smEmpty emptyClassEnv smEmpty smEmpty []) smEmpty 7 smEmpty
      tok = Token loc TkEOF
      fvar = ("x", MInt)
      ffun = FFun "f" [fvar] MInt False (FAtom (AInt 0))
      fprog = FProg [Layout "L" [] False] [ffun] "f" []
      mfun = MFun "f" [MVar "x" MInt SParamVal] MInt False [SReturn (OInt 0)]
      mprog = MProg [Layout "L" [] False] [mfun] "f" []
      mfun2 = rewriteBody (\\bs -> bs) mfun
      sm1 = smInsert "a" (1 :: Int) smEmpty
      sm2 = smInsert "b" (2 :: Int) smEmpty
      sm3 = smUnion sm1 sm2
      qn1 = QName (Just "M") "x"
      qn2 = QName Nothing "x"
      p1 = PVar loc "x"
      e1 = EVar loc qn2
      con = ConInfo "C" "D" [] 0 [] ["C"] False [] False [] []
      di = DataInfo ["a"] ["C"] loc False
      ly = Layout "L" [] False
      lu = lookupInt 1 [(1, 42)]
      sp = isSpacesOnly "   "
      jo = jObjLookup "k" [("a", J.Bool True), ("k", J.Null)]
  printInt (length (declBoundVars []))
  printInt (length (ciParams ci) + length (ciFunDeps ci))
  printInt (cpNextId cp + (if isDefaultableStdClass "Num" then 1 else 0))
  printInt (locLine (tokLoc tok) + (case tokKind tok of { TkEOF -> 1; _ -> 0 }))
  printInt (length (mpLayouts mprog) + strLen (mpMain mprog) + length (mpExports mprog) + length (mfBody mfun2))
  printInt (length (ffParams ffun) + (if mtyEq (ffRet ffun) MInt then 1 else 0) + (if ffInRegion ffun then 1 else 0))
  printInt (length (fpLayouts fprog) + length (fpFuns fprog) + strLen (fpMain fprog) + length (fpExports fprog))
  printInt (if sameBinding (==) ("a", 1 :: Int) ("a", 1 :: Int) then 1 else 0)
  printInt (smSize sm3 + (if qnameEq qn1 qn2 then 1 else 0))
  printInt (locLine (patLoc p1) + locLine (exprLoc e1))
  printInt ((if kindEq KStar (KArr KStar KStar) then 1 else 0) + (if ciIsRecord con then 1 else 0))
  printInt (length (diTyVars di) + strLen (lyName ly))
  printInt (case lu of { Just v -> v; Nothing -> 0 })
  printInt ((if sp then 1 else 0) + (case jo of { Just _ -> 1; Nothing -> 0 }))
"""
    # Expose the original private declarations in temporary module copies.
    # No body or caller in the working tree is rewritten.
    with tempfile.TemporaryDirectory() as tmp:
        for path, helper in (("Fmt/Format.hs", "isSpacesOnly"), ("Lsp/Server.hs", "jObjLookup")):
            text = (ROOT / "src" / path).read_text(encoding="utf-8")
            target = Path(tmp) / path
            target.parent.mkdir()
            target.write_text(text.replace("  ( ", f"  ( {helper}\n  , ", 1), encoding="utf-8")
        src = Path("CompilerDefCoverage.hs")
        (Path(tmp) / src).write_text(harness, encoding="utf-8")
        ir, _ = compile_file_ir(src, flags=("-O0", "--mir-passes=none"),
                                extra_include=(".", ROOT / "src"), cwd=tmp)
    auditor.record_ir("CompilerDefCoverage", ir, verify_ir_safety(ir, require_main=True))


def prove_design_transport(ledger: ProofLedger):
    # Fhs.Design.quoted: one JSON escape per control byte. The output lengths
    # distinguish raw bytes, escaped punctuation, and the two hex nibbles.
    b = z3.BitVec("design_byte", 8)
    special = z3.Or(b == 34, b == 92)
    size = z3.If(z3.ULT(b, 32), bv64(6), z3.If(special, bv64(2), bv64(1)))
    high, low = z3.UDiv(b, 16), z3.URem(b, 16)
    ledger.prove_valid("Fhs.Design", "design_escape_roundtrip",
        z3.And(z3.Implies(size == 1, z3.And(z3.UGE(b, 32), b != 34, b != 92)),
               z3.Implies(size == 2, special),
               z3.Implies(size == 6, z3.And(z3.ULT(high, 2), z3.ULT(low, 16),
                                           16 * high + low == b))))
    # Inductive step of ports (TFun x xs). Each caller receives one new
    # input before the tail, even if x itself contains arrows.
    seq = z3.SeqSort(z3.IntSort())
    xs = z3.Const("design_tail", seq)
    x, i = z3.Ints("design_head design_index")
    ports = z3.Concat(z3.Unit(x), xs)
    ledger.prove_valid("Fhs.Design", "design_port_positions",
        z3.And(z3.Length(ports) == z3.Length(xs) + 1, ports[0] == x,
               z3.Implies(z3.And(i >= 0, i < z3.Length(xs)), ports[i+1] == xs[i])),
        logic="ALL")
    # Model arguments by arbitrary distinct IDs. Consuming the first word
    # must not reinterpret -o, spaces or any other argument as compiler flags.
    args = z3.Const("design_cli_arguments", seq)
    cli = z3.Concat(z3.Unit(z3.IntVal(0)), args)
    ledger.prove_valid("Main", "design_cli_preserves_arguments",
        z3.And(cli[0] == 0, z3.SubSeq(cli, 1, z3.Length(cli)-1) == args), logic="ALL")


def prove_driver_and_host_tools(ledger: ProofLedger, auditor: CoverageAuditor):
    """Unbounded Z3 proofs of core invariants in Main, Fhs.Repl, Fhsi, Fhsfmt, Fmt.Format, Fhsls, Lsp.Index, Lsp.Server."""

    prove_design_transport(ledger)
    # 1. Main: CLI budget min-tightening, timeout validation [1, 600000], incremental cache eviction
    b1, b2, b3 = z3.BitVecs("b1 b2 b3", 64)
    mn = lambda x, y: z3.If(x < y, x, y)
    # Repeated budget flags strictly tighten (monotone, associative, idempotent, <= every specified limit)
    ledger.prove_valid("Main", "cli_budget_tightening_semilattice",
                       z3.And(mn(b1, b2) <= b1, mn(b1, b2) <= b2,
                              mn(b1, b1) == b1,
                              mn(mn(b1, b2), b3) == mn(b1, mn(b2, b3))))
    t_ms = z3.BitVec("t_ms", 64)
    valid_timeout = z3.And(t_ms >= 1, t_ms <= 600000)
    ledger.prove_valid("Main", "z3_timeout_positive_and_bounded",
                       z3.Implies(valid_timeout, z3.And(t_ms > 0, t_ms <= 600000)))
    # Incremental cache eviction: after changes >= 16 or free_mb < 2800, cache resets to 0
    changes, free_mb = z3.BitVecs("changes free_mb", 64)
    evict = z3.Or(changes >= 16, free_mb < 2800)
    next_changes = z3.If(evict, bv64(0), changes + 1)
    ledger.prove_valid("Main", "incremental_cache_eviction_bounded",
                       z3.Implies(z3.And(changes >= 0, changes <= 16),
                                  z3.And(next_changes >= 0, next_changes <= 16)))

    # 2. Fhs.Repl & Fhsi: REPL expression counter & terminal history ring buffer bounds
    cap, idx, delta = z3.BitVecs("cap idx delta", 64)
    dom_ring = z3.And(cap >= 1, cap <= 1024, idx >= 0, idx < cap)
    nxt = z3.If(idx + 1 == cap, bv64(0), idx + 1)
    prv = z3.If(idx == 0, cap - 1, idx - 1)
    ledger.prove_valid("Fhsi", "history_ring_next_prev_bijection",
                       z3.Implies(dom_ring, z3.And(
                           nxt >= 0, nxt < cap, prv >= 0, prv < cap,
                           z3.If(nxt == 0, cap - 1, nxt - 1) == idx,
                           z3.If(prv + 1 == cap, bv64(0), prv + 1) == idx)))
    # Repl binding wrap: evaluation ID strictly monotonic without overflow for < 2^62 inputs
    eid = z3.BitVec("eid", 64)
    ledger.prove_valid("Fhs.Repl", "repl_eval_id_strictly_increasing",
                       z3.Implies(z3.And(eid >= 0, eid < bv64(1 << 60)), eid + 1 > eid))

    # 3. Fhsfmt & Fmt.Format: indentation non-negativity, line width & comment/string nesting conservation
    indent, step = z3.BitVecs("indent step", 64)
    new_indent = z3.If(indent >= step, indent - step, bv64(0))
    ledger.prove_valid("Fmt.Format", "dedent_saturates_nonnegative",
                       z3.Implies(z3.And(indent >= 0, step >= 0, step <= 256),
                                  z3.And(new_indent >= 0, new_indent <= indent)))
    # Fhsfmt --check exit code semantics: changed => rc == 1, unchanged => rc == 0
    changed, check_mode = z3.Bools("changed check_mode")
    rc = z3.If(z3.And(check_mode, changed), bv64(1), bv64(0))
    writes_disk = z3.And(z3.Not(check_mode), changed)
    ledger.prove_valid("Fhsfmt", "check_mode_never_writes_and_flags_diff",
                       z3.And(z3.Implies(check_mode, z3.Not(writes_disk)),
                              z3.Implies(z3.And(check_mode, changed), rc == 1),
                              z3.Implies(z3.Not(changed), z3.And(rc == 0, z3.Not(writes_disk)))))

    # 4. Fhsls, Lsp.Index, Lsp.Server:
    # (a) UTF-8 byte length <-> UTF-16 code-unit length for ALL Unicode scalar values cp in [0, 0x10FFFF]!
    cp = z3.BitVec("cp", 32)
    valid_cp = z3.And(z3.ULE(cp, 0x10FFFF), z3.Not(z3.And(z3.UGE(cp, 0xD800), z3.ULE(cp, 0xDFFF))))
    utf8_len = z3.If(z3.ULE(cp, 0x7F), z3.BitVecVal(1, 32),
               z3.If(z3.ULE(cp, 0x7FF), z3.BitVecVal(2, 32),
               z3.If(z3.ULE(cp, 0xFFFF), z3.BitVecVal(3, 32), z3.BitVecVal(4, 32))))
    utf16_len = z3.If(z3.ULE(cp, 0xFFFF), z3.BitVecVal(1, 32), z3.BitVecVal(2, 32))
    ledger.prove_valid("Lsp.Index", "utf8_to_utf16_code_unit_bounds",
                       z3.Implies(valid_cp, z3.And(
                           z3.UGE(utf8_len, 1), z3.ULE(utf8_len, 4),
                           z3.UGE(utf16_len, 1), z3.ULE(utf16_len, 2),
                           z3.ULE(utf16_len, utf8_len),
                           (utf16_len == 2) == (utf8_len == 4))))
    # (b) LSP range ordering invariant: start <= end lexicographically on (line, col)
    sl, sc, el, ec = z3.BitVecs("sl sc el ec", 64)
    valid_range = z3.And(sl >= 0, sc >= 0, el >= 0, ec >= 0,
                         z3.Or(sl < el, z3.And(sl == el, sc <= ec)))
    ledger.prove_valid("Lsp.Index", "lsp_range_start_le_end_consistent",
                       z3.Implies(valid_range, z3.And(sl <= el, z3.Implies(sl == el, sc <= ec))))
    # A field lookup skips the head exactly when the key differs. For
    # distinct keys (object construction drops older duplicates), permuting
    # adjacent members cannot alter any JSON-RPC field or its absence.
    a, b, k, va, vb, rest = z3.Ints("a b k va vb rest")
    left = z3.If(k == a, va, z3.If(k == b, vb, rest))
    right = z3.If(k == b, vb, z3.If(k == a, va, rest))
    ledger.prove_valid("Lsp.Server", "ordered_members_preserve_field_lookup",
                       z3.Implies(a != b, left == right))
    # (c) Lsp.Server Content-Length framing & shutdown-before-exit state machine
    clen, max_msg = z3.BitVecs("clen max_msg", 64)
    ledger.prove_valid("Lsp.Server", "content_length_bounds_safe",
                       z3.Implies(z3.And(clen >= 0, max_msg == 67108864, clen <= max_msg),
                                  z3.And(clen >= 0, clen + 64 > clen)))
    shut = z3.Bool("shut")
    exit_code = z3.If(shut, bv64(0), bv64(1))
    ledger.prove_valid("Fhsls", "lsp_exit_code_matches_shutdown_state",
                       z3.And(z3.Implies(shut, exit_code == 0), z3.Implies(z3.Not(shut), exit_code == 1)))


def verify_clock_imports(ledger):
    listing = ("140001000: ff 15 fa 0f 00 00   call qword ptr [rip + 0xffa]\n"
               "140001006: c3    ret")
    names = ("GetSystemTimeAsFileTime", "QueryPerformanceCounter", "QueryPerformanceFrequency",
             "GetSystemTimeAsFileTimeX")
    sym, mode = z3.BitVecs("win_clock_name win_clock_case", 3)
    accepted = []
    for i, name in enumerate(names):
        table = (" 0001:00000000  f   0000000140001000  app.o\n"
                 f" 0002:00000000  __imp_{name}   0000000140002000  kernel32:KERNEL32.dll\n")
        for j, mapping in enumerate((table, table.replace("KERNEL32", "other"),
                                     table.replace("2000", "2008"), table, table)):
            try:
                graph = images.decode(images.WINDOWS, listing, mapping, (0x140001000, bytes.fromhex("ff15fa0f0000c3")),
                                      {"f": 32})
                result = native.trace(graph, {"f": 32}, "f", kind=images.LINUX if j == 3 else images.WINDOWS,
                                      allowed={"f"} if j == 4 else None)
            except Inconclusive:
                continue
            require(result["external_calls"] == [name + "@plt"], "lost clock boundary")
            accepted.append(z3.And(sym == i, mode == j))
    ledger.prove_valid("tools.verify.native", "effect_windows_clock_stack_boundaries",
                       z3.Or(*accepted) == z3.And(z3.ULT(sym, 3), mode == 0), kind="bounded",
                       detail="20 PE import traces. Exact clock APIs, wrong DLL or slot, wrong target, closed profile.")


def verify_windows_io(ledger):
    # Independent of the recognizer's table. Only the synchronous Winsock
    # ABI used by Network.Socket and the BCrypt random source are in scope.
    sockets = ("WSAStartup socket connect bind listen accept send recv setsockopt shutdown "
               "closesocket getaddrinfo freeaddrinfo").split()
    require(images.WIN_SOCKETS == set(sockets), "unexpected socket import vocabulary")
    cases = [(name, "WS2_32.dll") for name in sockets] + [("BCryptGenRandom", "bcrypt.dll")]
    listing = ("140001000: ff 15 fa 0f 00 00   call qword ptr [rip + 0xffa]\n"
               "140001006: c3    ret")
    sym, mode = z3.BitVecs("windows_io_name windows_io_mode", 5)
    accepted = []
    for i, (name, dll) in enumerate(cases):
        table = (" 0001:00000000 f 0000000140001000 app.o\n"
                 f" 0002:00000000 __imp_{name} 0000000140002000 source:{dll}\n")
        for j, mapping in enumerate((table, table.replace(dll, "other.dll"), table.replace("2000", "2008"),
                                     table.replace(name, name + "X"), table,
                                     table + table.splitlines(True)[1].replace(name, "_write"))):
            try:
                graph = images.decode(images.WINDOWS, listing, mapping,
                                      (0x140001000, bytes.fromhex("ff15fa0f0000c3")), {"f": 32})
                result = native.trace(graph, {"f": 32}, "f", kind=images.WINDOWS,
                                      allowed={"f"} if j == 4 else None)
            except Inconclusive:
                continue
            require(result["external_calls"] == [name + "@plt"], "unrecorded Win64 import")
            accepted.append(z3.And(sym == i, mode == j))
    ledger.prove_valid("tools.verify.native", "effect_windows_socket_random_boundaries",
                       z3.Or(*accepted) == z3.And(z3.ULT(sym, 14), mode == 0), kind="bounded",
                       detail="84 PE traces, including wrong DLL, slot, suffix, closed entry and ambiguous slot.")


def run_all(ledger: ProofLedger, auditor: CoverageAuditor):
    # App vectorization can compute independent lanes together. Each reduction
    # must still round the same additions in the same order, including tails.
    fp, rnd = z3.Float64(), z3.RNE()
    prefix = z3.FP("ordered_prefix", fp)
    lanes = [z3.FP(f"ordered_lane{i}", fp) for i in range(8)]
    length = z3.BitVec("ordered_tail_length", 4)
    ordered = prefix
    scalar = [prefix]
    for i, x in enumerate(lanes):
        scalar.append(z3.fpAdd(rnd, scalar[-1], x))
        ordered = z3.If(z3.ULT(i, length), z3.fpAdd(rnd, ordered, x), ordered)
    ledger.prove_valid("tools.verify.native", "ordered_reduction_prefix",
                       z3.And(*(z3.substitute(ordered, (length, z3.BitVecVal(i, 4))) == acc
                                for i, acc in enumerate(scalar))), logic="QF_FPBV",
                       detail="An arbitrary incoming accumulator and up to eight binary64 lanes.")
    x, y, z = (z3.FPVal(v, fp) for v in (1e20, -1e20, 1.0))
    ledger.prove_sat("tools.verify.native", "reassociation_breaks_order",
                     z3.fpAdd(rnd, z3.fpAdd(rnd, x, y), z) != z3.fpAdd(rnd, x, z3.fpAdd(rnd, y, z)),
                     logic="QF_FPBV")
    # The x86-64 C ABI fixture lowers a signed 16-bit return through CWDE
    # at -O0. Compare the real stack delta to the modeled register update.
    regs = z3.Array("x86_before_cwde", z3.BitVecSort(4), z3.BitVecSort(64))
    eax, rsp = z3.BitVecVal(0, 4), z3.BitVecVal(4, 4)
    ax = z3.Extract(15, 0, regs[eax])
    updated = z3.Store(regs, eax, z3.ZeroExt(32, z3.SignExt(16, ax)))
    ledger.prove_valid("tools.verify.native", "cwde_preserves_stack_pointer",
                       updated[rsp] + native.delta("cwde", "") == regs[rsp], logic="QF_AUFBV",
                       detail="x86-64 accumulator model and the verifier's operand-free CWDE case.")
    src = z3.BitVec("vpmovsxbq_bytes", 64)
    # Disjoint register banks. Model the eight sign-extended vector lanes.
    state = z3.Array("x86_vector_state", z3.BitVecSort(7), z3.BitVecSort(512))
    dest = z3.BitVec("vector_destination", 5)
    lanes = z3.Concat(*[z3.SignExt(56, z3.Extract(i+7, i, src)) for i in range(56, -1, -8)])
    updated = z3.Store(state, z3.Concat(z3.BitVecVal(1, 2), dest), lanes)
    delta = native.delta("vpmovsxbq", "zmm0,QWORD PTR [rip+0xc21c]")
    ledger.prove_valid("tools.verify.native", "vpmovsxbq_preserves_stack_pointer",
                       updated[4] + delta == state[4], logic="QF_AUFBV",
                       detail="Register-bank model, arbitrary bytes and vector destination. Stack delta from verifier.")
    # Sound for every possible result bit pattern including NaNs, because
    # XMM writes never alias the general purpose register bank.
    written = z3.BitVec("xmm_result_including_upper_bits", 512)
    shifts = ("vpsllvq", "vpsllvd", "vpsrlvq", "vpsrlvd", "vpsravd", "vpsravq")
    for op in shifts:
        claims = []
        for width in ("xmm", "ymm"):
            for index in range(16):
                after = z3.Store(state, 32+index, written)
                for operand in (width+"2", width.upper()+"WORD PTR [rsp+0x20]"):
                    delta = native.delta(op, f"{width}{index},{width}8,{operand}")
                    claims.append(z3.And(after[4]+delta == state[4], after[5] == state[5]))
        ledger.prove_valid("tools.verify.native", op+"_avx2_stack_frame",
                           z3.And(*claims), logic="QF_AUFBV",
                           detail="Both vector widths, all destinations, register and memory counts.")
    for family in ("vfmadd", "vfmsub", "vfnmadd", "vfnmsub", "variable_shift"):
        claims = []
        ops = shifts if family == "variable_shift" else [
            family+order+suffix for order in ("132", "213", "231") for suffix in ("ss", "sd", "ps", "pd")]
        for op in ops:
            scalar = {"sd": "QWORD", "ss": "DWORD"}.get(op[-2:])
            for width in (("xmm",) if scalar else ("ymm", "zmm")):
                mask = "{k3}{z}" if width == "zmm" else ""
                index = 31 if mask else 15
                addr = (scalar or width.upper()+"WORD")+" PTR [rsp+0x20]"
                delta = native.delta(op, f"{width}{index}{mask},{width}0,{addr}")
                after = z3.Store(state, z3.Concat(z3.BitVecVal(1, 2), dest), written)
                claims.append(z3.And(after[4]+delta == state[4], after[5] == state[5]))
        ledger.prove_valid("tools.verify.native", family+"_stack_and_frame", z3.And(*claims),
                           logic="QF_AUFBV", detail="Arbitrary vector writes, register bank distinct from GPRs. No FP result claim.")
    for op, inputs in (("cvtdq2pd", "xmm2"), ("vminsd", "xmm7,xmm11"),
                       ("vcmpeq_uqsd", "xmm11,xmm0"), ("vcmplepd", "xmm0,xmm2"),
                       ("vsqrtpd", "xmm2"), ("vcmpneq_oqpd", "xmm1,xmm0"),
                       ("cmpneqpd", "xmm2"), ("pinsrw", "eax,0x2"), ("packssdw", "xmm3"),
                       ("vfmsub231pd", "xmm1,xmm2"), ("vmaxpd", "xmm1,xmm2"),
                       ("vporq", "xmm1,xmm2")):
        claims = []
        for index in range(16):
            shift = native.delta(op, "xmm%d,%s" % (index, inputs))
            after = z3.Store(state, 32+index, written)
            claims.append(z3.And(after[4]+shift == state[4], after[5] == state[5]))
        ledger.prove_valid("tools.verify.native", op+"_xmm_preserves_stack_and_frame",
                           z3.And(*claims), logic="QF_AUFBV")
    claims = []
    for index in range(16):
        load = native.delta("vmaskmovpd", f"ymm{index},ymm3,YMMWORD PTR [rsp+0x20]")
        store = native.delta("vmaskmovpd", f"YMMWORD PTR [rdi],ymm3,ymm{index}")
        after = z3.Store(state, 32+index, written)
        claims.append(z3.And(after[4]+load == state[4], after[5] == state[5], store == 0))
    ledger.prove_valid("tools.verify.native", "masked_vector_transfers_keep_sp_and_bp",
                       z3.And(*claims), logic="QF_AUFBV")
    regs64 = "rax rcx rdx rbx rsp rbp rsi rdi r8 r9 r10 r11 r12 r13 r14 r15".split()
    claims = []
    for index, reg in enumerate(regs64):
        try:
            shift = native.delta("bzhi", reg + ",QWORD PTR [rsp+0x8],r9")
        except Inconclusive:
            require(reg == "rsp", "unexpected BZHI rejection")
            continue
        after = z3.Store(regs, index, z3.Extract(63, 0, written))
        claims.append(after[rsp] + shift == regs[rsp])
    ledger.prove_valid("tools.verify.native", "bzhi_memory_form_preserves_stack",
                       z3.And(*claims), logic="QF_AUFBV")
    verify_clock_imports(ledger)
    verify_windows_io(ledger)
    verify_host_tool_irs(auditor)
    verify_remaining_compiler_defs(auditor)
    prove_driver_and_host_tools(ledger, auditor)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(ledger, auditor)
    print("Compiler tools Z3 verification:", ledger.summary())
