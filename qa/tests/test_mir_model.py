"""Compare a textual MIR execution against independent values and linked images."""
import math
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT/"qa"))
from mir_model import Machine, MIN, MAX, floating, fp_bits, Trap, wide

TREE = """module Main where
data Tree = Leaf Int | Branch Tree Tree
eval :: Tree -> Int
eval t = case t of
  Leaf i -> i
  Branch a b -> eval a + eval b
main :: IO ()
main = withRegion 4096 $ do
  x <- readInt
  let t = Branch (Leaf x) (Leaf 10)
  printInt (eval t)
"""

FP = """module Main where
rounding :: Float -> Float -> Float
rounding x y = (x + y) - x
main :: IO ()
main = do
  printInt (truncateFloat (rounding 16777216.0 1.0))
"""

EXT = ".exe" if os.name == "nt" else ""
FHS = ROOT/"bin"/("fhs"+EXT)

SCALAR = """module Main where
tri :: Int -> Int -> Int
tri x a = if x > 0 then tri (x-1) (a+x) else a
main :: IO ()
main = do
  n <- readInt
  printInt (tri n 0)
"""
ARRAY = """module Main where
import qualified Data.Vector as V
start :: Int -> Int
start i = 1 + 3*i
main :: IO ()
main = withRegion 1024 $ do
  n <- readInt
  let a = V.toList (V.generate 5 start)
      b = primListPoke a 1 42
  printInt (primPackedAt b n)
"""


class Differential(unittest.TestCase):
    def test_unambiguous_literals_and_workers(self):
        case = ROOT/"tests/ok/mir_observable.hs"
        for level in ("-O0", "-O2"):
            dump, exe = self.build(case.read_text(encoding="utf-8"), level)
            self.assertIn(r'"a, \x22x\x22\x5c\x0a"', dump)
            self.assertIn("parallel[range] ", dump)
            self.assertIn("parallel[map] ", dump)
            observed = Machine(dump).run()
            self.assertEqual(observed["status"], "returned", observed)
            self.assertEqual(observed["stdout"], case.with_suffix(".out").read_text(encoding="utf-8"))
            self.assertEqual(subprocess.check_output([exe], text=True, timeout=5),
                             case.with_suffix(".out").read_text(encoding="utf-8"))

    def build(self, program, level, recursion=None):
        directory = tempfile.TemporaryDirectory(prefix="FastHs MIR ")
        self.addCleanup(directory.cleanup)
        src = Path(directory.name)/"Main.hs"
        src.write_text(program, encoding="utf-8")
        env = dict(os.environ, FASTHS_DIR=str(ROOT))
        exe = src.with_suffix(EXT)
        flags = ["--recursion-limit="+str(recursion)] if recursion else []
        dump = subprocess.check_output([FHS, level, *flags, "-S", "--dump-mir", src, "-o", src.with_suffix(".ll")],
                                       env=env, text=True, timeout=45)
        subprocess.run([FHS, level, *flags, src, "-o", exe], check=True, env=env, timeout=90)
        return dump, exe

    def compare(self, program, cases, recursion=None):
        for level in ("-O0", "-O1", "-O2"):
            dump, exe = self.build(program, level, recursion)
            for n, answer in cases:
                with self.subTest(level=level, n=n, answer=answer):
                    result = Machine(dump, [n]).run()
                    proc = subprocess.run([exe], input=f"{n}\n", text=True, capture_output=True, timeout=5)
                    if type(answer) is int:
                        self.assertEqual((result["status"], result["stdout"]), ("returned", f"{answer}\n"), result)
                        self.assertEqual((proc.returncode, proc.stderr), (0, ""))
                    else:
                        self.assertEqual((result["status"], result["reason"]), ("trap", answer), result)
                        self.assertEqual(proc.returncode, 1)
                        self.assertIn(answer, proc.stderr)
                    self.assertEqual(proc.stdout, result["stdout"])

    def test_loop_and_array(self):
        self.compare(SCALAR, [(-1, 0), (0, 0), (100, 5050)])
        self.compare(ARRAY, [(0, 1), (1, 42), (4, 13), (-1, "packed list index bounds"),
                             (5, "packed list index bounds")])
        self.compare(ARRAY.replace("1024", "56"), [(1, "region capacity exceeded")])

    def test_scalar_boundaries(self):
        self.compare(SCALAR.replace("tri n 0", "n + 1"), [(MAX, MIN), (-1, 0)])
        self.compare(SCALAR.replace("tri n 0", "quot (-7) n"),
                     [(-2, 3), (2, -3), (0, "divide by zero")])

    def test_incomplete_and_unsupported(self):
        dump, _ = self.build(SCALAR, "-O2")
        limited = Machine(dump, [1000], fuel=30).run()
        self.assertEqual((limited["status"], limited["reason"]), ("incomplete", "fuel"))
        stop = Machine(dump, [1000], stop=limited["location"][1]).run()
        self.assertEqual(stop["reason"], "breakpoint")
        self.assertEqual(stop["location"], limited["location"])
        self.assertLess(sum(stop["steps"].values()), 30)
        for bad in (dump.replace("prim[+]", "prim[unknown]"),
                    dump.replace(":bool@reg", ":i64@reg")):
            self.assertEqual(Machine(bad, [1]).run()["status"], "unsupported")
        with self.assertRaises(ValueError):
            Machine(dump.rstrip()[:-1])

    def test_memory_preconditions(self):
        dump, _ = self.build(ARRAY, "-O2")
        unchecked = dump.replace("fast.packedAt]", "fast.packedAtKnown]")
        self.assertEqual(Machine(unchecked, [7]).run()["reason"], "violated proven range")
        uninit = re.sub(r"prim\[fast\.listPoke\]\((\w+), .*\)", r"\1", dump, count=1)
        self.assertEqual(Machine(uninit, [0]).run()["reason"], "uninitialized read")

    def test_boxed_value_ref_and_parallel_captures(self):
        self.compare(TREE, [(7, 17), (-10, 0), (MAX, MIN+9)], recursion=64)
        for name, answer in (("refs",58), ("owned_parallel",94)):
            # incRef has ten recursive iterations. Win64 retains the intervening IO calls.
            self.compare((ROOT/"tests/ok"/(name+".hs")).read_text(encoding="utf-8"), [(0,answer)],
                         recursion=64 if name=="refs" else None)

    def test_blocking_fifo_early_close_batches_and_linked_maps(self):
        for name in ("channel", "channel_batch", "parallel"):
            case = ROOT/"tests/ok"/(name+".hs")
            source = case.read_text(encoding="utf-8")
            dump, exe = self.build(source, "-O2")
            expected = case.with_suffix(".out").read_text(encoding="utf-8")
            self.assertEqual(subprocess.check_output([exe], text=True, timeout=10), expected)
            for reverse in (False, True):
                result = Machine(dump, fuel=4000000, reverse_schedule=reverse).run()
                self.assertEqual((result["status"], result["stdout"]), ("returned", expected), result)
                if name.startswith("channel"):
                    self.assertGreater(result["synchronizations"]["fast.channelReceive"], 4000)

    def test_fp_midpoints_specials_and_conversions(self):
        self.compare(FP, [(0,0)])
        self.compare(FP.replace("rounding 16777216.0 1.0", "1.0 / 0.0"),
                     [(0,"floating-point value out of Int range")])
        for ty, p, max_float in (("f32",24,0x7f7fffff), ("f64",53,0x7fefffffffffffff)):
            def fp(op, *args):
                return floating(ty, op, args)
            one = float(2**p)
            self.assertEqual(fp("add", one, 1.), one)
            self.assertEqual(fp("add", one+2., 1.), one+4.)
            self.assertEqual(fp("mul", fp_bits(ty,1), 0.5), 0.0)
            self.assertEqual(fp("mul", fp_bits(ty,3), 0.5), fp_bits(ty,2))
            self.assertEqual(fp("mul", fp_bits(ty,max_float), 2.), math.inf)
            self.assertTrue(math.isnan(fp("div", 0., 0.)))
            self.assertEqual(fp("div", 1., -0.), -math.inf)
            self.assertEqual(math.copysign(1.,fp("add",-0.,-0.)), -1.)
            self.assertEqual(math.copysign(1.,fp("sub",-1.,-1.)), 1.)
            self.assertTrue(fp("une", math.nan, 0.))
            with self.assertRaises(Trap):
                fp("truncate", math.inf)
            self.assertEqual(fp("fromInt", 2**p+1), one)
            self.assertEqual(fp("sqrt", fp_bits(ty, 1)), math.sqrt(fp_bits(ty,1)) if ty == "f64"
                             else fp_bits(ty,0x1a3504f3))
            self.assertTrue(math.isnan(fp("sqrt", -1.)))
            self.assertEqual(math.copysign(1.,fp("sqrt",-0.)), -1.)
            self.assertEqual(fp("sqrt",2.), math.sqrt(2.) if ty == "f64" else fp_bits(ty,0x3fb504f3))
            for bits in (0, 1, max_float, max_float+2, -1):
                self.assertEqual(fp("toBits", fp("fromBits", bits)),
                                 bits & 0xffffffff if ty == "f32" else bits)

    def test_wide_and_unsigned(self):
        prog = """module Main where
main :: IO ()
main = do
  x <- readInt
  let a = primWidePack x 0
      b = primWidePack (-1) (-1)
  printInt (primWideHi (primWideSdiv a b))
"""
        self.compare(prog,[(3,-3),(-7,7),(MIN,"arithmetic overflow")])
        m = (1 << 128)-1
        self.assertEqual(wide("pack",-1,-1),m)
        self.assertEqual(wide("sext",-1),m)
        self.assertEqual(wide("zext",-1), (1<<64)-1)
        self.assertEqual(wide("add", m, 1), 0)
        self.assertEqual(wide("mul",m,m), 1)
        self.assertEqual(wide("sub",0,1),m)
        self.assertTrue(wide("slt",m,0))
        self.assertFalse(wide("ult",m,0))
        self.assertEqual(wide("shl",1,-1),1<<127)
        self.assertEqual(wide("lshr",m,255),1)
        self.assertEqual(wide("ashr",m,255),m)
        self.assertEqual(wide("srem",1<<127,m),0)
        self.assertEqual(wide("srem",m-4,3),m-1)
        self.assertEqual(wide("udiv",m,2),m//2)
        for op in ("sdiv","srem","udiv","urem"):
            with self.assertRaises(Trap):
                wide(op, m, 0)
        vm = Machine(self.build(SCALAR, "-O0")[0])
        for op,x,y in (("cttz",0,64),("cttz",MIN,63),("ctlz",0,64),("ctpop",-1,64)):
            self.assertEqual(vm.primitive("fast."+op,[x],"i64"),y)
        for op,y in (("uquot",MAX),("urem",1),("umulHigh",1)):
            self.assertEqual(vm.primitive("fast."+op,[-1,2],"i64"),y)

    def test_external_observations_are_ordered_and_consumed(self):
        source = TREE.replace("main ::", 'foreign import ccall "fhs_external" external :: Int -> IO Int\nmain ::')
        source = source.replace("printInt (eval t)", "r <- external (eval t)\n  printInt r")
        with tempfile.TemporaryDirectory() as d:
            src = Path(d)/"Main.hs"
            src.write_text(source, encoding="utf-8")
            dump = subprocess.check_output([FHS, "-O2", "-S", "--dump-mir", src, "-o", src.with_suffix(".ll")],
                                           env=dict(os.environ, FASTHS_DIR=str(ROOT)), text=True, timeout=45)
        event = dict(name="fhs_external", args=[17], result=23)
        good = Machine(dump,[7],effects=[event]).run()
        self.assertEqual((good["status"],good["stdout"],good["effects"]), ("returned","23\n",[event]))
        for events in ([], [dict(event,name="wrong")], [dict(event,args=[7])], [event,event], [dict(event,result=True)]):
            self.assertEqual(Machine(dump,[7],effects=events).run()["status"],"unsupported")


class Static(unittest.TestCase):
    def test_workers_effects_and_channel_failures(self):
        prog = """L0 [boxed] (([] Int), 32 bytes) = []() | :(i64, list(L0))
=== MIR Entry: start ===
fn start(w:unit@param_val) -> unit  [frame=128 bytes] {
v:unit@reg = region(256) {
u:unit@reg = prim[fast.printInt](11, w)
r:list(L0)@reg = parallel[channel] go(2, 2, w)
v:unit@reg = ()
}
return v
}
fn go(i:i64@param_val, w:unit@param_val) -> i64  [frame=8 bytes] {
if false {
h:i64@reg = call helper(w)
return h
} else {
return i
}
}
fn helper(w:unit@param_val) -> i64  [frame=8 bytes] {
p:unit@reg = prim[fast.printInt](12, w)
return 1
}"""
        result = Machine(prog).run()
        self.assertEqual((result["status"],result["stdout"]),("unsupported",""))
        bad = prog.replace("if false", "if true").replace("p:unit@reg = prim[fast.printInt](12, w)",
                                                          "p:i64@reg = prim[fast.channelReceive](w)")
        self.assertEqual(Machine(bad).run()["reason"], "channel: receive outside consumer")
        self.assertEqual(Machine(bad.replace("go(2, 2,", "go(2, 3,")).run()["reason"], "channel: invalid scope")
        self.assertEqual(Machine(bad.replace("[channel]","[range]")).run()["reason"],
                         "channel primitive outside channel")
        self.assertEqual(Machine(bad.replace("channelReceive](w)", "channelBatch](0, 1, 2, 3, 4, w)")).run()["reason"],
                         "channel: invalid batch size")

    def test_window_sum_and_atomic_operations(self):
        prog = """L0 [boxed] (([] Str), 40 bytes) = []() | :(str, list(L0))
=== MIR Entry: start ===
fn start(w:unit@param_val) -> unit  [frame=128 bytes] {
v:unit@reg = region(256) {
a:list(L0)@reg = prim[fast.listAlloc](2)
b:list(L0)@reg = prim[fast.listPoke](a, 1, "b")
c:list(L0)@reg = prim[fast.listPoke](b, 0, "foo")
r:i64@reg = parallel[windowSum] count(2, c)
v:unit@reg = prim[fast.printInt](r, w)
}
return v
}
fn count(s:str@param_val, i:i64@param_val) -> i64  [frame=8 bytes] {
n:i64@reg = prim[fast.strLen](s)
p:i64@reg = prim[*](n, i)
return p
}"""
        for reverse in (True,False):
            self.assertEqual(Machine(prog,reverse_schedule=reverse).run()["stdout"],"1\n")
        code = """u:unit@reg = region(16) {
a:atomic@reg = prim[fast.atomic.new](1, 42, w)
b:i64@reg = prim[fast.atomic.add](a, 0, 2, w)
c:i64@reg = prim[fast.atomic.cas](a, 0, 42, 49, w)
d:i64@reg = prim[fast.atomic.cas](a, 0, 44, 47, w)
e:i64@reg = prim[fast.atomic.acquire](a, 0, w)
u:unit@reg = prim[fast.printInt](e, w)
}
return u"""
        self.assertEqual(self.run_body(code)["stdout"],"47\n")
        self.assertEqual(self.run_body(code.replace("a, 0,", "a, -1,"))["reason"],"invalid atomic index")
        self.assertEqual(self.run_body(code.replace("(1, 42", "(0, 42"))["reason"],"invalid atomic array length")

    def test_program_arguments_and_ordered_io_error(self):
        code = """x:str@reg = prim[fast.argAt](1, w)
p:unit@reg = prim[fast.putStr](1, x, w)
e:unit@reg = prim[fast.ioRaise](2, 0, "where", "failure", "in", w)
return e"""
        self.assertEqual(self.run_body(code)["reason"], "argAt: index out of bounds")
        result = self.run_body(code, argv=["参数"])
        self.assertEqual((result["stdout"],result["stderr"]), ("参数","where: in: failure\n"))
        code = "a:unit@reg = prim[fast.ioTryEnter](w)\n"+code.replace("return e",
            "b:unit@reg = prim[fast.ioTryExit](w)\ns:str@reg = prim[fast.ioErrMsg](w)\n"
            "c:unit@reg = prim[fast.ioClearErr](w)\nd:unit@reg = prim[fast.putStr](1, s, w)\nreturn d")
        self.assertEqual(self.run_body(code, argv=["first "])["stdout"], "first failure")

    def test_persistent_prefix_and_reversed_integer_reductions(self):
        header = "=== MIR Layouts ===\nL0 [boxed] (([] Int), 32 bytes) = []() | :(i64, list(L0))\n"
        body = """=== MIR Entry: start ===
fn start(w:unit@param_val) -> unit  [frame=192 bytes] {
u:unit@reg = region(512) {
z:list(L0)@reg = const_cell L0#0
a:list(L0)@reg = prim[fast.listSnoc](4, z, 2)
b:list(L0)@reg = prim[fast.listSnoc](0, a, 3)
c:list(L0)@reg = prim[fast.listSnoc](0, a, 4)
both:list(L0)@reg = prim[fast.listAppend](b, c)
r:list(L0)@reg = prim[fast.listReverse](both)
x:i64@reg = prim[fast.reduceInt](r, 0)
u:unit@reg = prim[fast.printInt](x, w)
}
return u
}"""
        for op, want in enumerate((11,2,4,7,7,0)):
            program = (header+body).replace("(r, 0)", "(r, "+str(op)+")")
            self.assertEqual(Machine(program).run()["stdout"], str(want)+"\n")

    def run_body(self, text, **kw):
        code = "=== MIR Entry: start ===\nfn start(w:unit@param_val) -> unit  [frame=48 bytes] {\n"
        return Machine(code+text+"\n}\n", **kw).run()

    def test_dead_code_definite_initialization_and_control(self):
        for bad in ("a:i64@reg = prim[+](false, 1)", "a:i64@reg = call absent(1)",
                    "a:bool@reg = prim[+](0, 1)", "continue", "return 1", "a:i64@slot = 1",
                    "loop {\na:i64@reg = 0\n}", "w:unit@reg = ()", "unknown", "a:i64@reg = 1\nreturn a"):
            result = self.run_body("v:unit@reg = prim[fast.printInt](42, w)\nif true {\nreturn w\n} else {\n"+bad+"\n}")
            self.assertEqual((result["status"],result["stdout"]),("unsupported",""),bad)
        partial = "if true {\nx:i64@reg = 1\n} else {\n}\ny:unit@reg = prim[fast.printInt](x, w)\nreturn y"
        self.assertIn("uninitialized", self.run_body(partial)["reason"])
        self.assertEqual(self.run_body(partial.replace("else {\n}", "else {\nx:i64@reg = 3\n}"))["stdout"], "1\n")

    def test_switch_and_observable_failures(self):
        body = 'switch 2 {\ncase 1:\nexit 9\ncase 2:\ntrap "fail"\ndefault:\nreturn w\n}'
        self.assertEqual(self.run_body(body)["reason"],"fail")
        self.assertEqual(self.run_body(body.replace("switch 2","switch 1"))["exit_code"],9)
        self.assertEqual(self.run_body(body.replace("switch 2","switch 42"))["status"],"returned")
        for bad in (body.replace("case 1", "case 2"),body.replace("default:", "case 3:")):
            with self.assertRaises(ValueError):
                self.run_body(bad)
        self.assertEqual(self.run_body("loop {\ncontinue\n}", fuel=20)["status"],"incomplete")

    def test_region_capacity_nesting_and_lifetime(self):
        code = """r:unit@reg = region(16) {
a:ref(i64)@reg = prim[fast.newRef](7, w)
v:i64@reg = region(8) {
b:ref(i64)@reg = prim[fast.newRef](8, w)
v:i64@reg = prim[fast.readRef](b, w)
}
c:ref(i64)@reg = prim[fast.newRef](v, w)
r:unit@reg = prim[fast.printInt](v, w)
}
return r"""
        self.assertEqual(self.run_body(code)["stdout"],"8\n")
        self.assertEqual(self.run_body(code, pool=15)["reason"],"region capacity exceeded")
        self.assertEqual(self.run_body(code.replace("(8) {","(9) {"))["reason"],"region capacity exceeded")
        self.assertEqual(self.run_body(code.replace("(16)","(-1)"))["reason"],"region capacity must be non-negative")
        leak = "x:ref(i64)@reg = region(8) {\nx:ref(i64)@reg = prim[fast.newRef](7, w)\n}\nreturn w"
        self.assertEqual(self.run_body(leak)["status"],"unsupported")
        self.assertEqual(self.run_body("x:unit@reg = region(0) {\nreturn w\n}\nreturn w")["reason"],
                         "return in region")

    def test_layout_checks_and_reverse_alias(self):
        header = "=== MIR Layouts ===\nL0 [boxed] (([] Int), 32 bytes) = []() | :(i64, list(L0))\n"
        code = """=== MIR Entry: start ===
fn start(w:unit@param_val) -> unit  [frame=192 bytes] {
u:unit@reg = region(48) {
a:list(L0)@reg = prim[fast.listAlloc](3)
b:list(L0)@reg = prim[fast.listPoke](a, 1, 5)
r:list(L0)@reg = prim[fast.listReverse](a)
s:list(L0)@reg = prim[fast.listSlice](r, 1, 2)
t:list(L0)@reg = prim[fast.listPoke](s, 0, 8)
v:i64@reg = prim[fast.packedAt](b, 1)
u:unit@reg = prim[fast.printInt](v, w)
}
return u
}"""
        self.assertEqual(Machine(header+code).run()["stdout"], "8\n")
        self.assertEqual(Machine(header.replace("32 bytes","8 bytes")+code).run()["reason"],
                         "inconsistent layout size")
        self.assertEqual(Machine(header+code.replace("fast.packedAt](b","fast.packedAtForward](s")).run()["reason"],
                         "violated forward layout")
        self.assertEqual(Machine(header+code.replace("(r, 1, 2)","(r, 2, 2)")).run()["status"], "trap")


if __name__ == "__main__":
    unittest.main()
