"""Release controls for the default stack gate and optional recursion budgets."""
from copy import deepcopy
import hashlib
import json
import os
from pathlib import Path
import platform
import subprocess
import sys
import tempfile
import threading
import unittest

ROOT = Path(__file__).resolve().parents[1]
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
LINUX = platform.system() == "Linux" and platform.machine() == "x86_64"
sys.path[:0] = [str(ROOT / "tools/verify"), str(ROOT / "build/verify-python")]
import native
import adapters
import native_image as images
from effects import Inconclusive
from ir import functions
from proof import Proof, Refused
import recursion
import stack
import z3


GROW = """module Main where
grow :: Int -> Int
grow n = if n <= 0 then 0 else xorI n (grow (n-1) + 3)
main :: IO ()
main = do
  n <- readInt
  printInt (grow n)
"""
# Both ordinary and tail calls pass a second, hidden pointer for the result.
MUTUAL = """module Main where
data Quad = Quad Int Int Int Int
first :: Int -> Quad
first n = if n <= 0 then Quad 0 2 3 4 else
  case second (n-1) of
    Quad a b c d -> Quad (xorI n (a + 3)) b c d
second :: Int -> Quad
second n = if n <= 0 then Quad 0 2 3 4 else first (n-1)
score :: Int -> Int
score n = case first n of
  Quad a b c d -> a + b + c + d
main :: IO ()
main = do
  n <- readInt
  printInt (score n)
"""
RECUR_STR = """module Main where
prefix :: Int -> Str
prefix n = if n <= 0 then "@name.recur" else strAppend "a" (prefix (n-1))
main :: IO ()
main = withRegion 4096 $ do
  n <- readInt
  putStrLn (prefix n)
"""
READ = """module Main where
go :: Int -> IO ()
go s = do
  x <- readInt
  if x == 0 then printInt s else do
    a <- readInt
    b <- readInt
    c <- readInt
    d <- readInt
    e <- readInt
    f <- readInt
    g <- readInt
    h <- readInt
    go (s + x + a + b + c + d + e + f + g + h)
main :: IO ()
main = go 0
"""
# Retain the negative control after bind chains become loops. This
# continuation still has an observable write after the recursive action.
READ_NONTAIL = READ.replace(" + h)\n", " + h)\n    printInt x\n")
EXPORT = """identity :: Int -> Int
identity x = x
foreign export ccall "scalar" identity :: Int -> Int
"""


class Machine(unittest.TestCase):
    def test_win64_unsigned_saturating_pack(self):
        for args in ("xmm8,xmm8,xmm13", "ymm2,ymm4,ymm5",
                     "xmm1,xmm3,XMMWORD PTR [rsp+0x20]", "zmm8{k1}{z},zmm2,zmm31"):
            self.assertEqual(native.delta("vpackusdw", args), 0)
        for args in ("rsp,xmm8,xmm13", "xmm8,xmm8,rbp", "xmm8,xmm8,ymm13",
                     "xmm8,xmm8,YMMWORD PTR [rsp]", "xmm8,xmm8", "xmm8,xmm8,xmm13,rsp"):
            with self.subTest(args=args), self.assertRaises(Inconclusive):
                native.delta("vpackusdw", args)

    def test_native_evex_kernels_with_high_registers_and_masks(self):
        cases = {
            "vpsrlvq": "ymm19,ymm19,ymm2",
            "vpmuldq": "ymm20,ymm20,ymm23",
            "vcvtuqq2pd": "zmm2,zmm2",
            "vextractf32x4": "xmm1,ymm16,0x1",
            "vpcmpeqq": "k3,ymm21,ymm1",
            "vpermi2q": "zmm2,zmm4,zmm3",
            "vpermilps": "zmm0,ZMMWORD PTR [r14+0x1dc],0x1b",
            "vpscatterqq": "QWORD PTR [rcx+8*ymm22] {k1},ymm26",
            "vscatterqpd": "QWORD PTR [rbp+zmm6*8+0x0]{k1},zmm7",
            "bextr": "rcx,rax,r12",
        }
        for op, args in cases.items():
            with self.subTest(op=op):
                self.assertEqual(native.delta(op, args), 0)
                for invalid in ("rsp," + args.split(",", 1)[1], args + ",rsp"):
                    with self.assertRaises(Inconclusive):
                        native.delta(op, invalid)
        for op, args in (
                ("vpmuldq", "ymm16,xmm0,ymm1"), ("vpmuldq", "ymm32,ymm0,ymm1"),
                ("vextractf32x4", "xmm1,ymm16,0x2"), ("vextractf32x4", "xmm1,zmm16,0x4"),
                ("vpcmpeqq", "k8,ymm21,ymm1"), ("vcvtuqq2pd", "zmm8,ymm1"),
                ("vpermi2q", "zmm0,zmm32,zmm0"), ("vpermilps", "zmm1,zmm2,0x100"),
                ("vpscatterqq", "QWORD PTR [rcx+8*ymm22]{k0},ymm26"),
                ("vscatterqpd", "QWORD PTR [rbp+zmm6*8]{k1},ymm7"),
                ("vscatterqpd", "QWORD PTR [rbp+zmm6*8],zmm7"),
                ("bextr", "rcx,rax,ebx")):
            with self.subTest(op=op, args=args), self.assertRaises(Inconclusive):
                native.delta(op, args)

    def test_variable_packed_shifts(self):
        for op in ("vpsllvq", "vpsllvd", "vpsrlvq", "vpsrlvd", "vpsravd", "vpsravq"):
            for args in ("ymm4,ymm8,ymm2", "ymm0,ymm16,ymm1", "xmm0,xmm1,xmm15", "ymm3,ymm2,YMMWORD PTR [rsp+0x20]",
                         "xmm1,xmm2,XMMWORD PTR [r15+rax*8]", "zmm31{k7}{z},zmm16,zmm1",
                         "zmm0,zmm1,ZMMWORD PTR [rip-0x100]"):
                self.assertEqual(native.delta(op, args), 0)
            for args in ("rsp,ymm8,ymm2", "rbp,ymm8,ymm2", "ymm2,ymm8,xmm2",
                         "ymm0,ymm32,ymm1", "xmm0,xmm1,YMMWORD PTR [rax]", "xmm1,xmm2",
                         "YMMWORD PTR [rsp],ymm1,ymm2", "ymm1,rsp,ymm2", "zmm0,zmm1,zmm32",
                         "zmm1{k0},zmm2,zmm3", "zmm1{z},zmm2,zmm3", "zmm0,ymm1,zmm2"):
                with self.assertRaises(Inconclusive):
                    native.delta(op, args)

    def test_fma3_forms(self):
        for family in ("vfmadd", "vfmsub", "vfnmadd", "vfnmsub"):
            for order in ("132", "213", "231"):
                for suffix in ("ss", "sd", "ps", "pd"):
                    op = family+order+suffix
                    width = {"sd": "QWORD", "ss": "DWORD"}.get(suffix, "XMMWORD")
                    self.assertEqual(native.delta(op, "xmm1,xmm2,"+width+" PTR [rsp+0x10]"), 0)
                    if suffix.startswith("p"):
                        self.assertEqual(native.delta(op, "zmm31{k2},zmm1,zmm0"), 0)
                        self.assertEqual(native.delta(op, "ymm2,ymm1,YMMWORD PTR [r8]"), 0)
                    else:
                        with self.assertRaises(Inconclusive):
                            native.delta(op, "ymm1,ymm2,ymm3")
                    for args in ("xmm1,xmm2", "xmm4,xmm2,rsp", "xmm0,ymm1,xmm2", "xmm1,xmm2,xmm3,xmm4",
                                 "rsp,xmm0,xmm1", "xmm0,xmm1,YMMWORD PTR [rdi]", "zmm1{k8},zmm2,zmm3"):
                        with self.subTest(op=op, args=args), self.assertRaises(Inconclusive):
                            native.delta(op, args)
        for op in ("vfmadd123pd", "vfnmsub231", "vfmadd231dd"):
            with self.assertRaises(Inconclusive):
                native.delta(op, "xmm0,xmm1,xmm2")

    def test_prefetch_memory_operand(self):
        for mem in ("[rsi+rax*1+0x200]", "[rdx+r9*4-0x10]", "[rdx+rax+0x200]", "[r15]"):
            self.assertEqual(native.delta("prefetcht0", "BYTE PTR "+mem), 0)
        for args in ("rsp", "BYTE PTR rsp", "BYTE PTR [rax],rsp",
                     "BYTE PTR [r16]", "WORD PTR [rsi]", "BYTE PTR [rdi+rax*3]"):
            with self.assertRaises(Inconclusive):
                native.delta("prefetcht0", args)

    def test_word_extract(self):
        for op in ("pextrw", "vpextrw"):
            for dst in ("eax", "esi", "r15d"):
                self.assertEqual(native.delta(op, dst + ",xmm3,0x2"), 0)
            for args in ("esp,xmm1,0x1", "ebp,xmm1,0x2", "eax,xmm16,0x2",
                         "eax,xmm1,0x8", "WORD PTR [rsp],xmm1,0x1"):
                with self.assertRaises(Inconclusive):
                    native.delta(op, args)

    def test_integer_permutation(self):
        for args in ("ymm12,ymm8,ymm10,0x20", "ymm0,ymm15,YMMWORD PTR [rsp+0x10],0xff"):
            self.assertEqual(native.delta("vperm2i128", args), 0)
        for args in ("rsp,ymm8,ymm10,0x20", "ymm16,ymm8,ymm10,0x20", "ymm0,xmm1,ymm2,0x20",
                     "ymm0,ymm1,XMMWORD PTR [rax],0x20", "ymm0,ymm1,ymm2", "ymm0,ymm1,ymm2,0x100"):
            with self.assertRaises(Inconclusive):
                native.delta("vperm2i128", args)

    def test_duplicate_single_lanes(self):
        for op in ("vmovshdup", "vmovsldup"):
            for args in ("xmm7,xmm10", "ymm0,ymm15", "xmm1,XMMWORD PTR [rsp+0x10]",
                         "ymm1,YMMWORD PTR [rip+0x10]"):
                self.assertEqual(native.delta(op, args), 0)
            for args in ("rsp,xmm1", "xmm16,xmm1", "ymm1,xmm0", "xmm2,YMMWORD PTR [rax]",
                         "xmm1,rbp", "xmm0,xmm1,xmm2", "XMMWORD PTR [rsp],xmm1"):
                with self.assertRaises(Inconclusive):
                    native.delta(op, args)

    def test_avx2_register_destinations(self):
        for op in ("vcmpeq_uqsd", "vcmplepd", "vcmpneq_oqpd"):
            self.assertEqual(native.delta(op, "xmm1,xmm11,xmm0"), 0)
            for args in ("rsp,xmm2,xmm1", "rbp,xmm2,xmm1", "ymm0,xmm0,xmm0",
                         "xmm16,xmm2,xmm1", "xmm0,xmm1", "xmm1,rsp,xmm0", "[rsp],xmm1,xmm0"):
                with self.assertRaises(Inconclusive):
                    native.delta(op, args)
        self.assertEqual(native.delta("vsqrtpd", "xmm2,xmm2"), 0)
        for args in ("rsp,xmm2", "xmm1,rbp", "xmm16,xmm0", "[rsp],xmm1",
                     "xmm1,xmm2,xmm3", "xmm1", "ymm0,xmm0"):
            with self.assertRaises(Inconclusive):
                native.delta("vsqrtpd", args)
        for op in ("vminsd", "vmaxsd",
                   "cvtdq2pd", "minpd", "maxpd", "movhlps", "vsqrtsd", "vpinsrq", "vpinsrd", "sqrtpd",
                   "cmpeqpd", "cmplepd", "cmpltpd", "cmpnltpd", "cmpnlepd", "pcmpgtb",
                   "cmpneqpd", "pinsrw", "packssdw"):
            self.assertEqual(native.delta(op, "xmm4,xmm0"), 0)
            for dst in ("rsp", "esp", "sp", "spl", "rbp", "ymm1", "xmm16"):
                with self.subTest(op=op, dst=dst), self.assertRaises(Inconclusive):
                    native.delta(op, dst + ",xmm0")
        for op in ("vpcmpeqq", "vcvtdq2pd", "vblendpd", "vcmpnlepd", "vcmpltpd", "vperm2f128",
                   "vbroadcasti128", "vpcmpgtb", "vpermd", "vpmaddubsw", "vpmaddwd",
                   "vpmuldq", "vpmulhuw", "vpaddusb", "vpaddsw", "vptest", "vmaxpd"):
            self.assertEqual(native.delta(op, "ymm14,ymm12,ymm2"), 0)
            # VPMULDQ also has EVEX forms. Its VEX-only peers stop at ymm15.
            invalid_register = "ymm32" if op == "vpmuldq" else "ymm16"
            if op == "vpmuldq":
                self.assertEqual(native.delta(op, "ymm16,ymm1,ymm2"), 0)
            for dst in ("rsp", "esp", "sp", "spl", "rbp", invalid_register, "DWORD PTR [rsp]"):
                with self.subTest(op=op, dst=dst), self.assertRaises(Inconclusive):
                    native.delta(op, dst + ",ymm1,ymm2")

        self.assertEqual(native.delta("vporq", "zmm1,zmm1,ZMMWORD PTR [rip+0x5ce8]"), 0)
        for dst in ("rsp", "esp", "rbp", "zmm32"):
            with self.assertRaises(Inconclusive):
                native.delta("vporq", dst + ",zmm1,zmm2")

    def test_bmi_registers(self):
        for op in ("andn", "bzhi"):
            for args in ("rax,rax,r8", "edx,r8d,esp", "r9,rsp,rbx"):
                self.assertEqual(native.delta(op, args), 0)
            for args in ("rsp,rax,r8", "esp,eax,esi", "rax,r8d,rcx", "rax,rax", "r15,DWORD PTR [rdi],rax"):
                with self.assertRaises(Inconclusive):
                    native.delta(op, args)
            with self.assertRaises(Inconclusive):
                self.analyze(f"100: push rbp\n101: mov rbp,rsp\n104: {op} rbp,rdi,rdx\n109: mov rsp,rbp\n10c: pop rbp\n10d: ret")

    def test_masked_vector_memory(self):
        for args in ("ymm5,ymm0,YMMWORD PTR [r14+8*r8]", "YMMWORD PTR [rdx+8*r13-0x60],ymm7,ymm5"):
            self.assertEqual(native.delta("vmaskmovpd", args), 0)
        for args in ("rsp,ymm0,YMMWORD PTR [r14]", "ymm0,ymm1,YMMWORD PTR [r14+8*rsp]",
                     "YMMWORD PTR [rdx],ymm16,ymm1", "YMMWORD PTR [rsp],ymm0,rbp"):
            with self.assertRaises(Inconclusive):
                native.delta("vmaskmovpd", args)

    def test_bzhi_load(self):
        for args in ("rcx,QWORD PTR [rsp+0x60],r15", "r10,QWORD PTR [r14+8*r10],rdx",
                     "r15,QWORD PTR [rdi],rax", "rax,QWORD PTR [r9+rcx*4-0x8],rbx"):
            self.assertEqual(native.delta("bzhi", args), 0)
            with self.assertRaises(Inconclusive):
                native.delta("andn", args)
        for args in ("rsp,QWORD PTR [rax],rcx", "eax,QWORD PTR [rsi],rbx",
                     "rax,QWORD PTR [r16],rbx", "rax,QWORD PTR [rcx+3*rdi],rbx",
                     "rax,QWORD PTR [rsp],edx", "rax,QWORD PTR [rsp],rdx,rsp"):
            with self.assertRaises(Inconclusive):
                native.delta("bzhi", args)
        with self.assertRaises(Inconclusive):
            self.analyze("100: push rbp\n101: mov rbp,rsp\n104: bzhi rbp,QWORD PTR [rsi],rax\n109: mov rsp,rbp\n10c: pop rbp\n10d: ret")

    def test_blsr_does_not_write_sp(self):
        for args in ("rdi,rdi", "r8,rsp", "r15d,eax", "eax,r9d"):
            self.assertEqual(native.delta("blsr", args), 0)
        for args in ("rsp,rax", "esp,ecx", "sp,di", "spl,dl", "eax,rdi", "r8,r9d",
                     "rdi,QWORD PTR [rax]", "rax", "rdi,rax,rsp"):
            with self.subTest(args=args), self.assertRaises(Inconclusive):
                native.delta("blsr", args)
        with self.assertRaises(Inconclusive):
            self.analyze("100: push rbp\n101: mov rbp,rsp\n104: blsr rbp,rdi\n109: mov rsp,rbp\n10c: pop rbp\n10d: ret")

    def test_native_boundaries_are_caller_specific_and_closed_by_default(self):
        fn = native.decode("100 <f>:\n100: call 200 <PQclear@plt>\n105: ret")
        for kwargs in ({}, {"boundaries": {"g": {"PQclear"}}},
                       {"allowed": {"f"}, "boundaries": {"f": {"PQclear"}}}):
            with self.assertRaises(Inconclusive):
                native.trace(fn, {"f": 8}, "f", **kwargs)
        evidence = native.trace(fn, {"f": 8}, "f", boundaries={"f": {"PQclear"}})
        self.assertEqual(evidence["external_calls"], ["PQclear@plt"])

    def test_adapter_digest_and_link_pair(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            with self.assertRaisesRegex(Refused, "missing reviewed"):
                adapters.prepare([], ["-lpq"], tmp)
            old = adapters.ROOT
            self.addCleanup(setattr, adapters, "ROOT", old)
            adapters.ROOT = tmp
            path = tmp / "redis.c"
            path.write_text("/* different bytes */")
            with self.assertRaisesRegex(Refused, "unreviewed"):
                adapters.prepare([path], ["-lhiredis"], tmp)

    def analyze(self, body, callee="jmp 100 <f>"):
        code = "100 <f>:\n" + body + "\n200 <g>:\n200: " + callee + "\n205: ret"
        return native.summarize(native.trace(native.decode(code), {"f": 32, "g": 64}, "f"), "f")

    def test_tail_cycle_and_mixed_cycle(self):
        pure = self.analyze("100: jmp 200 <g>")
        self.assertEqual((pure["bytes"], pure["call_depth"]), (64+136, 1))
        for body, callee in [("100: call 200 <g>\n105: ret", "jmp 100 <f>"),
                             ("100: jmp 200 <g>", "call 100 <f>")]:
            with self.assertRaises(native.Growth):
                self.analyze(body, callee)
        with self.assertRaises(Inconclusive):
            self.analyze("100: push rdi\n101: jmp 200 <g>")
        with self.assertRaises(Inconclusive):
            self.analyze("100: push rdi\n101: jne 100 <f>\n102: pop rdi\n103: ret")
        with self.assertRaises(Inconclusive):
            self.analyze("100: call rax\n101: ret")

    def test_bounded_machine_cycle_needs_every_ir_edge(self):
        # f jumps to g. g pushes a frame for f and has an exit to the
        # panic path. The last frame still exists when its budget is zero.
        f, g = "f.recur", "g.recur"
        graph = dict(frames={n: dict(charged_bytes=k) for n, k in [(f, 96), (g, 160), ("stop", 448)]},
                     calls={f: [g], g: [f, "stop"], "stop": []},
                     tail_jumps={f: [g], g: [], "stop": []})
        guarded = {f: {g}, g: {f}}
        policy = dict(max_stack=native.MAX_STACK, max_call_depth=native.MAX_CALL_DEPTH)
        limit = 6
        result = native.summarize(deepcopy(graph), f, guarded=guarded, limit=limit)
        component, = result["bounded_components"].values()
        self.assertEqual(component, dict(members=[f, g], limit=6, base_bytes=608, base_depth=2, step_bytes=160))
        self.assertEqual((result["bytes"], result["call_depth"]), (608 + 6*160, 2 + 6))

        def certify(summary, edges=guarded, depth=limit):
            stack.certify(Proof({}, 5000), f, summary, policy, guarded=edges, limit=depth)

        certify(result)
        for edges in ({}, {f: set(), g: {f}}, {f: {g}, g: set()}):
            with self.subTest(edges=edges), self.assertRaises(native.Growth):
                native.summarize(deepcopy(graph), f, guarded=edges, limit=limit)
            with self.assertRaises(Refused):
                certify(result, edges)
        for depth in (None, 0, native.MAX_CALL_DEPTH):
            with self.subTest(depth=depth), self.assertRaises(native.Growth):
                native.summarize(deepcopy(graph), f, guarded=guarded, limit=depth)
        with self.assertRaises(Refused):
            certify(result, depth=limit+1)
        with self.assertRaises(native.Growth):
            native.summarize(deepcopy(graph), f, guarded=guarded, limit=limit, charge_jumps=True)
        with self.assertRaises(Refused):
            stack.certify(Proof({}, 5000), f, result, policy, closed=True, guarded=guarded, limit=limit)

        # Keep all advertised sums consistent. Only the inductive Z3
        # checks on the actual machine edges can detect these reductions.
        for field, total, delta in [("step_bytes", "bytes", limit), ("base_bytes", "bytes", 1),
                                    ("base_depth", "call_depth", 1)]:
            bad = deepcopy(result)
            component, = bad["bounded_components"].values()
            component[field] -= 1
            bad[total] -= delta
            for n in (f, g):
                bad["frames"][n]["subtree_bytes" if total == "bytes" else "subtree_depth"] -= delta
            with self.subTest(field=field), self.assertRaises(Refused) as failed:
                certify(bad)
            self.assertEqual(failed.exception.details["status"], "counterexample")

    def test_least_capacity_is_a_complete_witness(self):
        # Any counterexample above the lower bound is also a counterexample
        # at the lower bound. Prove both implications for all 64-bit inputs,
        # including values where signed and unsigned comparisons disagree.
        remaining, base, need = z3.BitVecs("remaining base need", 64)
        old = z3.And(z3.UGE(remaining, base), z3.ULT(remaining, need))
        new = z3.ULT(base, need)
        witness = z3.substitute(old, (remaining, base))
        proof = Proof({}, 5000)
        proof.check("old counterexample implies new", z3.And(old, z3.Not(new)))
        proof.check("new gives old counterexample", z3.And(new, z3.Not(witness)))

    def test_stack_queries_have_no_symbolic_capacity_search(self):
        from z3.z3util import get_vars

        class Inspect(Proof):
            def check(proof, name, condition, **kwargs):
                self.assertEqual(get_vars(condition), [])
                super().check(name, condition, **kwargs)

        graph = dict(frames={"f": dict(charged_bytes=32), "exit": dict(charged_bytes=64)},
                     calls={"f": ["f", "exit"], "exit": []}, tail_jumps={"f": [], "exit": []})
        guarded = {"f": {"f"}}
        stack_info = native.summarize(graph, "f", guarded=guarded, limit=2)
        proof = Inspect({}, 5000)
        stack.certify(proof, "f", stack_info, dict(max_stack=native.MAX_STACK,
                      max_call_depth=native.MAX_CALL_DEPTH), guarded=guarded, limit=2)
        self.assertEqual([q["result"] for q in proof.queries], ["unsat", "unsat"])

    def test_deep_graph_at_and_above_default(self):
        self.assertEqual((native.MAX_STACK, native.MAX_CALL_DEPTH), (104857600, 25600))
        policy = dict(max_stack=native.MAX_STACK, max_call_depth=native.MAX_CALL_DEPTH)
        count = native.MAX_CALL_DEPTH
        names = list(map(str, range(count+1)))
        edges = {name: names[i+1:i+2] for i, name in enumerate(names)}
        result = dict(frames={n: dict(charged_bytes=4096) for n in names},
                      calls=edges, tail_jumps={n: [] for n in names})
        result["tail_jumps"]["0"] = ["1"]
        exact = native.summarize(result, "0")
        self.assertEqual((exact["bytes"], exact["call_depth"]), (native.MAX_STACK, count))
        stack.certify(Proof({}, 5000), "0", exact, policy)
        result["tail_jumps"]["0"] = []
        for frame in result["frames"].values():
            frame["charged_bytes"] = 144
        too_deep = native.summarize(result, "0")
        with self.assertRaises(Refused) as failure:
            stack.certify(Proof({}, 5000), "0", too_deep, policy)
        self.assertEqual(failure.exception.details["property"], "max_call_depth")
        self.assertEqual(failure.exception.details["call_path"], names)
        edges[names[-1]] = ["0"]
        with self.assertRaises(native.Growth):
            native.summarize(result, "0")
        result["tail_jumps"] = edges
        self.assertEqual(native.summarize(result, "0")["call_depth"], 1)

    def test_terminal_call_must_never_return(self):
        fn = {"f": [(1, "call 2 <g>")], "g": [(2, "jmp 3 <h>")], "h": [(3, "ret")]}
        sizes = dict.fromkeys(fn, 0)
        with self.assertRaisesRegex(Inconclusive, "fallthrough"):
            native.trace(fn, sizes, "f")
        fn["h"] = [(3, "ud2")]
        self.assertEqual(native.trace(fn, sizes, "f")["calls"]["f"], ["g"])
        fn["f"].append((4, "int3"))
        self.assertEqual(native.trace(fn, sizes, "f", kind=images.WINDOWS)["calls"]["f"], ["g"])
        fn["h"] = [(3, "ret")]
        with self.assertRaisesRegex(Inconclusive, "fallthrough"):
            native.trace(fn, sizes, "f", kind=images.WINDOWS)
        fn["f"] = [(1, "int3")]
        with self.assertRaisesRegex(Inconclusive, "int3"):
            native.trace(fn, sizes, "f", kind=images.WINDOWS)

    def test_z3_rejects_bad_inductive_summaries(self):
        for key in ("subtree_bytes", "subtree_depth"):
            result = self.analyze("100: call 200 <g>\n105: ret", "ret")
            result["frames"]["f"][key] -= 1
            result["bytes" if key == "subtree_bytes" else "call_depth"] -= 1
            with self.assertRaises(Refused) as failure:
                stack.certify(Proof({}, 5000), "f", result,
                              dict(max_stack=native.MAX_STACK, max_call_depth=native.MAX_CALL_DEPTH))
            self.assertEqual(failure.exception.details["status"], "counterexample")


def small_stack():
    import resource
    resource.setrlimit(resource.RLIMIT_STACK, (128 << 10, 128 << 10))


class Publication(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory(prefix="FastHs stack 路径 ")
        self.addCleanup(directory.cleanup)
        self.work = Path(directory.name)
        self.app, self.src = self.work / ("my app.exe" if os.name == "nt" else "my app"), self.work / "Main.hs"
        self.app.write_bytes(b"previous build")

    def build(self, text, *args, status="proven", env=ENV):
        self.src.write_text(text)
        before = self.app.read_bytes()
        proc = subprocess.run([FHS, *args, "--json", self.src, "-o", self.app], cwd=self.work,
                              env=env, capture_output=True, timeout=60)
        self.assertEqual(proc.returncode, 0 if status == "proven" else 2, (proc.stdout[:512], proc.stderr))
        report = json.loads(proc.stdout)
        self.assertEqual(report["status"], status, report.get("reason"))
        written = status == "proven" and "verify" not in args
        self.assertEqual(report["binary_written"], written)
        self.assertFalse(list(self.work.glob(".fhs-*")))
        if not written:
            self.assertEqual(self.app.read_bytes(), before)
        if status == "proven":
            profile = report["native_stack"]
            self.assertEqual(profile["status"], "proven")
            self.assertEqual(profile["platform"], images.host(platform.system(), platform.machine()))
            self.assertLessEqual(profile["policy"]["max_stack"], 100 << 20)
            self.assertGreaterEqual(profile["main_stack_bytes"], native.MAX_STACK + native.HOST_RESERVE)
            if written:
                self.assertEqual(profile["candidate_sha256"], hashlib.sha256(self.app.read_bytes()).hexdigest())
                self.assertEqual(report["binary_sha256"], profile["candidate_sha256"])
            for name in profile["entries"]:
                item = profile["entries"][name]
                self.assertEqual(item["required_stack_bytes"], item["bytes"] + (64 << 10))
                self.assertEqual([q["result"] for q in report["queries"]
                                  if q["property"] in ("native stack bytes", "native stack call_depth")
                                  and q["entry"] == name],
                                 ["unsat", "unsat"])
        return report

    @unittest.skipUnless(LINUX, "Linux adapters")
    def test_unpaired_client_library_is_rejected(self):
        for arg in ("-lpq", "-lsqlite3", "-lhiredis", "-lpthread", "-lunknown"):
            self.build("main :: IO ()\nmain = printInt 1\n", arg, status="unsupported")

    @unittest.skipUnless(LINUX, "GNU objdump and LLVM bitcode")
    def test_runtime_selection_and_failed_pruning(self):
        src = "module Main where\nmain = printInt 17\n"
        options = self.build(src, "-O2")["native_stack"]["options"]
        scalar = "-DFASTHS_SHA2_SCALAR"
        self.assertIn(scalar, options["runtime"])
        self.assertEqual(subprocess.check_output([self.app]), b"17\n")

        sha = 'import Crypto.Hash.SHA256\nmain = withRegion 16384 $ putStrLn (sha256Hex "abc")\n'
        hashed = self.build("module Main where\n" + sha, "-O2")["native_stack"]
        self.assertNotIn(scalar, hashed["options"]["runtime"])
        self.assertEqual(subprocess.check_output([self.app]), hashlib.sha256(b"abc").hexdigest().encode() + b"\n")

        # Force a different LLVM version in the tool report. The ordinary
        # runtime build must still verify the same program and print 17.
        tool = self.work / "opt-proxy"
        tool.write_text('#!/bin/sh\nif [ "$1" = --version ]; then echo "LLVM version 0.0.0"; exit; fi\n'
                        'exec "$REAL_OPT" "$@"\n')
        tool.chmod(0o700)
        env = dict(ENV, OPT=str(tool), REAL_OPT=ENV.get("OPT", "opt"))
        full = self.build(src, "-O2", env=env)["native_stack"]["options"]
        self.assertNotIn("trim_runtime", full)
        self.assertEqual(subprocess.check_output([self.app]), b"17\n")

        # Negative control succeeds, but the separate real-module check
        # fails. A concurrent verification error must block publication.
        tool.write_text('#!/bin/sh\ncase "$*" in *app.ll*) echo failed-real-ir >&2; exit 1;; esac\n'
                        'exec "$REAL_OPT" "$@"\n')
        bad = self.build(src, "-O2", env=env, status="tool_error")
        self.assertIn("failed-real-ir", bad["reason"])

        if "trim_runtime" in options:
            self.assertIn("fast_rt_print_int", options["trim_runtime"][-1].split(","))
            tool.write_text('#!/bin/sh\ncase "$1" in *globaldce*) echo failed-pruning >&2; exit 1;; esac\n'
                            'exec "$REAL_OPT" "$@"\n')
            bad = self.build(src, "-O2", env=env, status="tool_error")
            self.assertIn("failed-pruning", bad["reason"])

    def test_growing_recursion_never_published(self):
        for flags in [("-O0",), ("-O2",), ("verify", "-O2"), ("-O1",)]:
            bad = self.build(GROW, *flags, status="unsupported")
            self.assertEqual(bad["property"], "native_stack")
            self.assertEqual(bad["call_path"][0], "fast_main")
            self.assertIn("grow", bad["call_path"][-1])
        bad = self.build(READ_NONTAIL, "-O0", status="unsupported")
        self.assertIn("recursive native call", bad["reason"])
        self.assertIn("tail call", self.app.with_suffix(".ll").read_text())

    def emit_ir(self, source, *options):
        self.src.write_text(source)
        ll = self.app.with_suffix(".ll")
        subprocess.run([FHS, "-O0", "-S", *options, self.src, "-o", ll], cwd=self.work,
                       env=ENV, check=True, timeout=30)
        return ll.read_text()

    def run_depth(self, n, expected):
        run = subprocess.run([self.app], input=f"{n}\n".encode(), capture_output=True, timeout=10)
        outcome = (0, expected, b"") if expected is not None else (1, b"", b"recursion limit exceeded\n")
        self.assertEqual((run.returncode, run.stdout, run.stderr), outcome)

    def test_recursion_limit_option_and_unchanged_acyclic_ir(self):
        self.assertIsNone(recursion.parse_limit([]))
        for n in ("1", "25599"):
            self.assertEqual(recursion.parse_limit([n]), int(n))
            text = self.emit_ir(GROW, "--recursion-limit=" + n, "--max-frame=65536")
            self.assertIn(".recur(i32 " + n + ",", text)
        plain = self.emit_ir(GROW)
        self.assertNotIn(".recur", plain)
        self.assertNotIn("%rec.", plain)
        loop = GROW.replace("grow :: Int -> Int\ngrow n = if n <= 0 then 0 else xorI n (grow (n-1) + 3)",
                            "grow :: Int -> Int\ngrow n = if n <= 0 then 0 else grow (n-1)")
        self.assertEqual(self.emit_ir(loop), self.emit_ir(loop, "--recursion-limit=1"))
        invalid = ["", "-1", "0", "01", "+1", "1 ", " 1", "1.0", "1e2", "0x10",
                   "25600", "18446744073709551617"]
        for values in [[v] for v in invalid] + [["1", "1"], ["1", "2"]]:
            with self.subTest(values=values), self.assertRaises(Refused):
                recursion.parse_limit(values)
        args = [["--recursion-limit=" + v] for v in invalid]
        args += [["--recursion-limit"], ["--recursion-limit", "5"],
                 ["--recursion-limit=1", "--max-frame=65536", "--recursion-limit=2"]]
        for options in args:
            with self.subTest(args=options):
                result = subprocess.run([FHS, *options, "-S", self.src, "-o", self.app],
                                        cwd=self.work, env=ENV, capture_output=True, timeout=10)
                self.assertEqual(result.returncode, 1)
                self.assertIn(b"--recursion-limit", result.stderr)
                self.assertEqual(self.app.read_bytes(), b"previous build")

    def test_recursion_mutated_ir(self):
        def inspect(text, limit=6):
            return recursion.inspect_ir(Proof({}, 5000), functions(text), text, limit)

        ir = self.emit_ir(GROW, "--recursion-limit=6")
        graph = inspect(ir)
        worker, = graph
        self.assertEqual(graph[worker], {worker})
        for limit in (None, 0, 5, 7, 25600):
            with self.subTest(limit=limit), self.assertRaises(Refused):
                inspect(ir, limit)
        changes = [
            (".recur(i32 6,", ".recur(i32 7,"),
            ("ret i64 %rec.result", "ret i64 0"),
            ("noinline nounwind {", "nounwind {"),
            ("i32 %rec.left, i64", "i64 %rec.left, i64"),
            ("icmp eq i32 %rec.left, 0", "icmp eq i32 %rec.left, 1"),
            ("label %rec.stop, label %rec.body", "label %rec.body, label %rec.stop"),
            ("call void @fast_rt_panic(ptr @.rec.limit)", "call void @fast_rt_flush()"),
            ("%rec.empty =", "call void @fast_rt_flush()\n  %rec.empty ="),
            ("sub i32 %rec.left, 1", "sub i32 %rec.left, 2"),
            ("sub i32 %rec.left, 1", "add i32 %rec.left, 1"),
            (".recur(i32 %rec.next,", ".recur(i32 %rec.left,"),
            (".recur(i32 %rec.next,", ".recur(i32 6,"),
            ("sub i32 %rec.left, 1", f"sub i32 %rec.left, 1\n  %addr = ptrtoint ptr @{worker} to i64"),
        ]
        for old, new in changes:
            with self.subTest(change=new):
                self.assertIn(old, ir)
                with self.assertRaises(Refused):
                    inspect(ir.replace(old, new, 1))
        with self.assertRaises(Refused):
            inspect(ir + f"\n@address = private constant ptr @{worker}\n")

    def test_bounded_single_and_mutual_recursion(self):
        for level in ("-O0", "-O1", "-O2"):
            for src, answer in ((GROW, b"14\n"), (MUTUAL, b"21\n")):
                with self.subTest(level=level, mutual=src == MUTUAL):
                    report = self.build(src, level, "--recursion-limit=6")
                    profile = report["native_stack"]
                    self.assertEqual(profile["recursion_limit"], 6)
                    self.assertIn(("native recursion strict descent", "unsat"),
                                  [(q["property"], q["result"]) for q in report["queries"]])
                    graph = profile["guarded_calls"]
                    self.assertEqual(len(graph), 2 if src == MUTUAL else 1)
                    for name, children in graph.items():
                        self.assertEqual(set(children), set(graph) - {name} if src == MUTUAL else {name})
                    if src == MUTUAL:
                        ir = self.app.with_suffix(".ll").read_text()
                        self.assertIn(".recur(i32 6, ptr %out,", ir)
                        self.assertIn(".recur(i32 %rec.next, ptr %out,", ir)
                        self.assertIn(".recur(i32 %rec.next, ptr %slot_", ir)
                    self.run_depth(5, answer)
                    self.run_depth(6, None)
        self.build(MUTUAL, "-O0", status="unsupported")
        self.build(GROW, "-O0", "--recursion-limit=1")
        self.run_depth(0, b"0\n")
        self.run_depth(1, None)

    def test_recursion_string_abi_and_independent_exported_components(self):
        self.build(RECUR_STR, "-O0", "--recursion-limit=3")
        self.assertIn("tail call fastcc { ptr, i64 }", self.app.with_suffix(".ll").read_text())
        self.run_depth(2, b"aa@name.recur\n")
        self.run_depth(3, None)
        # Three entries in each component succeed. Resetting the budget on
        # a self call would accept 3, sharing it across components rejects 2.
        src = GROW.replace("main :: IO ()", '''other :: Int -> Int
other n = if n <= 0 then grow 2 else n * other (n-1)
foreign export ccall "nested" other :: Int -> Int
main :: IO ()''').replace("printInt (grow n)", "printInt (other n)")
        profile = self.build(src, "-O0", "--recursion-limit=3")["native_stack"]
        self.assertEqual(set(profile["entries"]), {"fast_main", "nested"})
        self.assertEqual(len(profile["guarded_calls"]), 2)
        for entry in profile["entries"].values():
            self.assertEqual(len(entry["bounded_components"]), 2)
        ir = self.app.with_suffix(".ll").read_text()
        self.assertIn("Main_grow(i64 2)", ir)
        self.assertIn("Main_other(i64 %ca0)", ir)
        self.run_depth(2, b"14\n")
        self.run_depth(3, None)

    def test_recursion_stack_and_call_depth_budgets(self):
        flags = ("-O0", "--recursion-limit=6")
        profile = self.build(GROW, *flags)["native_stack"]
        entry = profile["entries"]["fast_main"]
        self.assertTrue(entry["bounded_components"])
        exact = self.build(GROW, "verify", *flags, f"--max-stack={entry['bytes']}",
                           f"--max-call-depth={entry['call_depth']}")["native_stack"]
        self.assertEqual(exact["recursion_limit"], 6)
        self.assertEqual(exact["entries"], profile["entries"])
        for key, field in (("stack", "bytes"), ("call-depth", "call_depth")):
            bad = self.build(GROW, *flags, f"--max-{key}={entry[field]-1}", status="resource_limit")
            self.assertEqual(bad["property"], "max_" + key.replace("-", "_"))
            self.assertEqual((bad["bound"], bad["budget"]), (entry[field], entry[field]-1))

    def test_recursion_incremental_cache_hit(self):
        self.src.write_text(GROW)
        result = subprocess.run([FHS, "--incremental", "-O0", "--recursion-limit=6", self.src, "-o", self.app],
                                cwd=self.work, env=ENV, input=b"build\nbuild\nquit\n",
                                capture_output=True, timeout=60)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual([l.split()[-1] for l in result.stdout.splitlines()], [b"mir=miss", b"mir=hit"])
        self.run_depth(5, b"14\n")
        self.run_depth(6, None)

    def test_recursion_in_parallel_worker_uses_depth_per_path(self):
        src = """module Main where
import Control.Concurrent
fib :: Int -> Int
fib i = if i <= 1 then 1 else fib (i-1) + fib (i-2)
main :: IO ()
main = withRegion 4096 $ do
  n <- readInt
  printInt (sum (parGenerate 2 n fib))
"""
        profile = self.build(src, "-O0", "--recursion-limit=6")["native_stack"]
        worker, = profile["guarded_calls"]
        self.assertIn(worker, profile["entries"]["worker_main"]["bounded_components"])
        ir = self.app.with_suffix(".ll").read_text()
        self.assertEqual(ir.count(f"@{worker}(i32 %rec.next,"), 2)
        self.assertIn("Main_fib(i64 %p_index_", ir)
        # Counting total work, or sharing a mutable counter between sibling
        # calls or separate parallel invocations, would reject this input.
        self.run_depth(7, b"33\n")
        self.run_depth(8, None)

    def test_recursion_limit_cannot_certify_a_c_cycle(self):
        helper = self.work / "more.c"
        helper.write_text("long long more(long long n) {return n ? n ^ (3+more(n-1)) : 0;}\n")
        source = GROW.replace("main ::", 'foreign import ccall "more" more :: Int -> IO Int\nmain ::')
        source = source.replace("printInt (grow n)", "more (grow n) >>= printInt")
        rejected = self.build(source, "-O0", "--recursion-limit=6", helper, status="unsupported")
        self.assertEqual(rejected["property"], "native_stack")
        self.assertIn("more", rejected["reason"])

    def test_io_loop_and_exact_limits(self):
        compiled = self.build(READ, "-O2")["native_stack"]
        entry = compiled["entries"]["fast_main"]
        self.assertLess(entry["bytes"], 16384)
        rows = 100000
        run = subprocess.run([self.app], preexec_fn=small_stack if LINUX else None, timeout=10, check=True,
                             input=b"1 2 3 4 5 6 7 8 9\n"*rows + b"0\n", capture_output=True)
        self.assertEqual(run.stdout, f"{45 * rows}\n".encode())
        verified = self.build(READ, "verify", "-O2", f"--max-stack={entry['bytes']}",
                              f"--max-call-depth={entry['call_depth']}")
        self.assertEqual(verified["native_stack"]["entries"], compiled["entries"])
        if LINUX:
            self.assertEqual(verified["native_stack"]["candidate_sha256"], compiled["candidate_sha256"])
        for key, field in [("stack", "bytes"), ("call-depth", "call_depth")]:
            bad = self.build(READ, "-O2", f"--max-{key}={entry[field]-1}", f"--max-{key}=9999999",
                             status="resource_limit")
            self.assertEqual(bad["bound"], entry[field])
            self.assertEqual(bad["budget"], entry[field]-1)

    def test_effect_loop_has_the_same_stack_certificate_and_refusal(self):
        typed = READ.replace("IO ()", "Effect [Console] ()")
        reports = []
        for src in (READ, typed):
            non_tail = READ_NONTAIL if src == READ else READ_NONTAIL.replace("IO ()", "Effect [Console] ()")
            bad = self.build(non_tail, "-O0", status="unsupported")
            self.assertIn("recursive native call", bad["reason"])
            debug = self.build(src, "-O0")["native_stack"]
            stack = self.build(src, "-O2")["native_stack"]
            reports.append((bad["call_path"], debug["entries"], stack["entries"], stack["candidate_sha256"]))
        self.assertEqual(reports[0], reports[1])
        rows = 100000
        data = b"1 2 3 4 5 6 7 8 9\n" * rows + b"0\n"
        self.assertEqual(subprocess.check_output([self.app], input=data, timeout=15),
                         f"{45 * rows}\n".encode())

    def test_export_selection_cannot_hide_a_cycle(self):
        src = GROW.replace("main ::", EXPORT + "main ::").replace("  n <- readInt", "  let n = 100000")
        bad = self.build(src, "--resource-entry=scalar", status="unsupported")
        self.assertEqual(bad["entry"], "fast_main")
        src = src[:src.index("main ::")] + '''foreign export ccall "bad" grow :: Int -> Int
main :: IO ()
main = return ()
'''
        for flags in [(), ("--resource-entry=scalar",)]:
            bad = self.build(src, *flags, status="unsupported")
            self.assertEqual(bad["entry"], "bad")
        good = self.build(src.replace("xorI n (grow (n-1) + 3)", "n"), "--resource-entry=scalar")
        self.assertEqual(set(good["native_stack"]["entries"]), {"fast_main", "bad", "scalar"})
        self.assertEqual(set(good["resources"]["entries"]), {"scalar"})

    def test_default_caps_and_independent_worker(self):
        src = """module Main where
foreign import ccall "step" step :: Int -> IO Int
main :: IO ()
main = step 2 >>= printInt
"""
        c = self.work / "helper.c"
        # Touch an entire frame larger than the process's initial stack
        # limit, so this would fail if the fixed main stack were missing.
        c.write_text("""long long step(long long n) {
            volatile unsigned char data[2097152];
            for (int i=0; i<2097152; i++) data[i] = n;
            return data[0] + data[2097151];
        }""")
        proof = self.build(src, "-O0", c)["native_stack"]
        self.assertGreater(proof["entries"]["fast_main"]["bytes"], 1 << 20)
        self.assertEqual(subprocess.check_output([self.app], preexec_fn=small_stack if LINUX else None, timeout=5), b"4\n")
        c.write_text("long long step(long long n) { volatile char data[104857601]; data[0] = n; return data[0]; }")
        bad = self.build(src, "-O0", c, status="resource_limit")
        self.assertEqual((bad["property"], bad["budget"]), ("max_stack", native.MAX_STACK))
        c.write_text("long long f0(long long x) { return x; }\n" + "".join(
            f"long long f{i}(long long x) {{return f{i-1}(x)+1;}}\n" for i in range(1, 257)) +
            "long long step(long long n) {return f256(n);}")
        deep = self.build(src, "-O0", c)["native_stack"]["entries"]["fast_main"]
        self.assertGreater(deep["call_depth"], 256)
        self.assertEqual(subprocess.check_output([self.app], timeout=5), b"258\n")
        bad = self.build(src, "-O0", c, "--max-call-depth=256", status="resource_limit")
        self.assertEqual((bad["property"], bad["budget"]), ("max_call_depth", 256))
        example = (ROOT / "tests/ok/parallel.hs").read_text()
        checked = self.build(example, "-O2")["native_stack"]
        self.assertIn("worker_main", checked["entries"])
        self.assertTrue(checked["parallel_kernels"])
        self.assertEqual(checked["worker_stack_bytes"], 128 << 20)
        self.assertIn("-DWORKER_STACK=134217728u", checked["options"]["parallel"])
        for kernel in checked["parallel_kernels"]:
            self.assertIn(kernel, checked["entries"]["worker_main"]["frames"])

    def test_incremental_effect_only_change_blocks_publication(self):
        self.src.write_text("module Main where\nimport Other\nmain :: Effect [Console] ()\n"
                            "main = emit >> printInt 41\n")
        module = self.work / "Other.hs"
        module.write_text("module Other where\nemit :: Effect [Console] ()\nemit = return ()\n")
        with subprocess.Popen([FHS, "--incremental", "-O2", self.src, "-o", self.app],
                              env=ENV, cwd=self.work, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE) as process:
            timer = threading.Timer(45, process.kill)
            timer.start()
            try:
                for expected in (b"mir=miss", b"mir=hit"):
                    process.stdin.write(b"build\n")
                    process.stdin.flush()
                    self.assertIn(expected, process.stdout.readline())
                previous = self.app.read_bytes()
                stat = module.stat()
                # Same size, mtime and erased code. Only the imported contract changed.
                module.write_text(module.read_text().replace("Console", "Network"))
                os.utime(module, ns=(stat.st_atime_ns, stat.st_mtime_ns))
                out, err = process.communicate(b"build\n", timeout=30)
                self.assertEqual(process.returncode, 1, (out, err))
                self.assertIn(b"effect mismatch", err)
                self.assertIn(b"Network", err)
                self.assertNotIn(b"built", out)
                self.assertEqual(self.app.read_bytes(), previous)
                self.assertEqual(subprocess.check_output([self.app], timeout=10).splitlines(), [b"41"])
            finally:
                timer.cancel()
                if process.poll() is None:
                    process.kill()

    def test_incremental_cache_hit_rechecks_foreign_frames(self):
        self.src.write_text("""module Main where
foreign import ccall "step" step :: Int -> IO Int
main :: IO ()
main = step 2 >>= printInt
""")
        c = self.work / "helper.c"
        c.write_text("long long step(long long n) { return n+1; }")
        with subprocess.Popen([FHS, "--incremental", "-O0", self.src, c, "-o", self.app],
                              env=ENV, cwd=self.work, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE) as process:
            timer = threading.Timer(45, process.kill)
            timer.start()
            try:
                for line in (b"mir=miss", b"mir=hit"):
                    process.stdin.write(b"build\n")
                    process.stdin.flush()
                    self.assertIn(line, process.stdout.readline())
                previous = self.app.read_bytes()
                c.write_text("long long step(long long n) { return n ? 1 + step(n-1) : 0; }")
                out, err = process.communicate(b"build\n", timeout=30)
                self.assertEqual(process.returncode, 2, (out, err))
                self.assertIn(b"recursive native call", err)
                self.assertNotIn(b"built", out)
                self.assertEqual(previous, self.app.read_bytes())
            finally:
                timer.cancel()
                if process.poll() is None:
                    process.kill()

    def test_tool_failure_and_opaque_inputs(self):
        self.build(READ, env=dict(ENV, OBJDUMP=str(self.work / "missing")), status="tool_error")
        self.build(READ, "verify", env=dict(ENV, OPT="/bin/true"), status="tool_error")
        self.build(READ, "unknown.o", status="unsupported")
        c = self.work / "helper.c"
        c.write_text("long long more(long long n) {return n ? (n ^ (3+more(n-1))) : 0;}\n")
        src = GROW.replace("grow :: Int -> Int\ngrow n = if n <= 0 then 0 else xorI n (grow (n-1) + 3)",
                           'foreign import ccall "more" grow :: Int -> IO Int').replace("printInt (grow n)", "grow n >>= printInt")
        bad = self.build(src, "-O0", c, status="unsupported")
        self.assertIn("more", bad["reason"])
        c.write_text("long long more(long long n) {volatile char a[n]; a[0]=42; return a[0];}")
        self.assertIn("dynamic", self.build(src, "-O0", c, status="unsupported")["reason"])
        c.write_text("__attribute__((constructor)) void init(void) {} long long more(long long n){return n;}")
        self.assertIn("startup", self.build(src, "-O0", c, status="unsupported")["reason"])
        c.write_text("long long more(long long n) {return n+1;}\n")
        self.build(src, "-O0", c)
        self.assertEqual(subprocess.check_output([self.app], input=b"90\n"), b"91\n")


if __name__ == "__main__":
    unittest.main()
