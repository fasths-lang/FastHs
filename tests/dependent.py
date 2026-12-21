"""Native witness, representation and bounds checks with and without optimization."""
from contextlib import contextmanager
import json
import os
from pathlib import Path
import re
import struct
import subprocess
import sys
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
FHS = ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs")
SOURCE = ROOT / "examples" / "dependent" / "Dot.hs"


class DependentPrograms(unittest.TestCase):
    def test_closed_type_families(self):
        src = SOURCE.with_name("Static.hs")
        for args in [("-O0",), ("-O2",), ("-O2", "--mir-passes=all")]:
            with self.subTest(opts=args), self.native(src.read_text(), *args) as (image, mir):
                p = self.run_image(image)
                self.assertEqual(p.returncode, 0, p.stderr)
                self.assertEqual(p.stdout, "15\n20\n")
                self.assertNotRegex(mir, r"Main_(Pow2|Stride|Padded|Flip|Bytes)\b")
        for query, kind in [("Pow2 0", "Nat = 1"), ("Pow2 64", "Nat = 18446744073709551616"),
                            ("Bytes (Flip Samples) 2", "Nat = 8"), ("Flip Samples", "Main.Format = Main.Pixels"),
                            ("Padded n 8", "Nat = (8 + (4 * n))"), ("Vec (Pow2 4) Int", "*")]:
            result = subprocess.check_output([FHS, "--repl-kind=" + query, src],
                                             text=True, timeout=15, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            self.assertEqual(result.strip(), f"{query} :: {kind}")

    def test_static_callbacks(self):
        src = ROOT / "tests/ok/dependent_functions.hs"
        for query, kind in [("OnTrue Flag", "Nat = 5"), ("Fold Add 0 [1,2,3]", "Nat = 6"),
                            ("Lift Twice (Shift 3) 2", "Nat = 14"),
                            ("Apply (Apply Twice Inc) 3", "Nat = 5"),
                            ("Compose Flag Flip True", "Nat = 1"),
                            ("Shift 5", "(Nat -> Nat) = (Main.Add 5)"),
                            ("Twice (Add 2) 3", "Nat = 7")]:
            result = subprocess.check_output([FHS, "--repl-kind=" + query, src],
                                             text=True, timeout=15, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            self.assertEqual(result.strip(), f"{query} :: {kind}")
        for file in ("functions", "certificate"):
            fixture = ROOT / f"tests/ok/dependent_{file}.hs"
            with self.native(fixture.read_text(), "-O2") as (image, mir):
                self.assertNotRegex(mir, r"Main_(Twice|Shift|Grow|Triangle|Chaos)\b")
                self.assertEqual(self.run_image(image).stdout, fixture.with_suffix(".out").read_text())

    @unittest.skipUnless(sys.platform.startswith("linux") or os.name == "nt", "Linux or Win64 runtime harness")
    def test_zip_runtime(self):
        with tempfile.TemporaryDirectory() as tmp:
            image = Path(tmp) / ("zip_runtime.exe" if os.name == "nt" else "zip_runtime")
            link = (["-fms-runtime-lib=dll", "-Wl,/nodefaultlib:libcmt", "-Wl,/OPT:REF"]
                    if os.name == "nt" else ["-Wl,--gc-sections"])
            subprocess.run([os.environ.get("CLANG", "clang"), "-O2", "-fno-builtin", "-ffunction-sections",
                            "-fdata-sections", *link, ROOT/"tests/zip_runtime.c", "-o", image],
                           check=True, timeout=90)
            subprocess.run([image], check=True, timeout=15)
            for setting in ({"FASTHS_HW":"off"}, {"FASTHS_SIMD":"baseline"}):
                subprocess.run([image, "baseline"], env=dict(os.environ, **setting), check=True, timeout=15)

    def test_lambda_closures(self):
        src = ROOT / "tests/ok/dependent_lambda.hs"
        for query, want in [(r"Lift (\g x -> g (g x)) 7", "Nat = 21"),
                            (r"Apply (\b -> b) True", "Bool = True"),
                            (r"Apply (\g -> g 5) (Capture 3)", "Nat = 8"),
                            (r"Apply (\n -> (\m -> n+m)) 4", r"(Nat -> Nat) = (\m -> (4 + m))"),
                            ("Capture x", r"(Nat -> Nat) = (\x' -> (x + x'))")]:
            answer = subprocess.check_output([FHS, "--repl-kind="+query, src], text=True,
                                             timeout=15, env=dict(os.environ,FASTHS_DIR=str(ROOT)))
            self.assertEqual(answer.strip(), f"{query} :: {want}")
        for fixture in ("lambda", "orbit", "parametric", "scc", "paths"):
            file = ROOT / f"tests/ok/dependent_{fixture}.hs"
            with self.native(file.read_text(), "-O2") as (image,mir):
                self.assertNotRegex(mir, r"Main_(Apply|Capture|Twice|Lift|Tower|Exp|Wheel|Scaled|Curve)\b")
                self.assertEqual(self.run_image(image).stdout,file.with_suffix(".out").read_text())

    def test_mutual_recursion_budget(self):
        src = (ROOT / "tests/ok/dependent_scc.hs").read_text()
        for depth in (3,8):
            with self.subTest(depth=depth), self.native(src, "-O0", f"--recursion-limit={depth}") as (image,_):
                result = self.run_image(image)
                if depth == 3:
                    self.assertNotEqual(result.returncode,0)
                    self.assertIn("recursion limit exceeded",result.stderr)
                    self.assertEqual(result.stdout,"")
                else:
                    self.assertEqual(result.returncode,0,result.stderr)
                    self.assertEqual(result.stdout,"2\n")

    def test_affine_views(self):
        src = ROOT / "tests/ok/dependent_affine_views.hs"
        reference = {}
        for opts in (("-O0","--mir-passes=none"), ("-O0","--mir-passes=affine"),
                     ("-O2",), ("-O2","--mir-passes=all")):
            with self.subTest(opts=opts), self.native(src.read_text(), *opts) as (image,mir):
                self.assertEqual(mir.count("prim[fast.tryAffineInt]"), 0 if "--mir-passes=none" in opts else 2)
                for n in (1,2,7,8,15,16,19,31,64,65,97):
                    result = self.run_image(image,n)
                    self.assertEqual(result.returncode,0,result.stderr)
                    self.assertEqual(reference.setdefault(n,result.stdout),result.stdout)
                    baseline = subprocess.run([image],input=f"{n}\n",text=True,capture_output=True,
                                              timeout=5,env=dict(os.environ,FASTHS_HW="off"),check=True)
                    self.assertEqual(baseline.stdout,result.stdout)
                self.assertEqual(reference[19],src.with_suffix(".out").read_text())

    def test_zip_interchange(self):
        src = ROOT / "tests/ok/dependent_zip.hs"
        for opts in (("-O0","--mir-passes=none"), ("-O0","--mir-passes=affine"),
                     ("-O2",), ("-O2","--mir-passes=all")):
            with self.subTest(opts=opts), self.native(src.read_text(),*opts) as (image,mir):
                self.assertEqual(mir.count("prim[fast.tryZipInt]"), 0 if "--mir-passes=none" in opts else 4)
                result = self.run_image(image,11,6)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, src.with_suffix(".out").read_text())
                baseline = subprocess.run([image], input="11\n6\n", text=True, capture_output=True, timeout=5,
                                          env=dict(os.environ,FASTHS_HW="off"), check=True)
                self.assertEqual(baseline.stdout,result.stdout)

    def test_zip_guards(self):
        source = (ROOT / "tests/ok/dependent_zip.hs").read_text().split("main ::")[0]
        source += """main :: IO ()
main = withRegion 65536 $ do
  start <- readInt
  end <- readInt
  n <- readInt
  rev <- readInt
  let a = make n
      b = if rev == 1 then reverse a else a
  printInt (checksum 37 (plus start end b (make 37)))
"""
        for opts in (("-O0","--mir-passes=none"), ("-O2","--mir-passes=all")):
            with self.native(source,*opts) as (image,mir):
                for start,end,n,rev in ((1,36,37,0),(0,37,37,1),(5,5,0,0),(7,2,4,1),(0,1,1,1)):
                    data = [i*2+3 for i in range(37)]
                    for i in range(start,end):
                        data[i] += 2*(n-1-i if rev else i)+3
                    result = self.run_image(image,start,end,n,rev)
                    self.assertEqual(result.returncode,0,result.stderr)
                    self.assertEqual(int(result.stdout),sum(i*x for i,x in enumerate(data,1)))
                for start,end,n in ((-1,1,3),(0,38,38),(0,37,36),(0,1,0),(3,1<<62,37)):
                    result = self.run_image(image,start,end,n,0)
                    self.assertNotEqual(result.returncode,0)
                    self.assertIn("packed list index bounds",result.stderr)

    def test_memory_interchange(self):
        src = ROOT / "tests/ok/dependent_memory.hs"
        text = src.read_text()
        for opts in (("-O0", "--mir-passes=none"), ("-O0", "--mir-passes=affine"),
                     ("-O2",), ("-O2", "--mir-passes=all")):
            with self.subTest(opts=opts), self.native(text, *opts) as (image, mir):
                optimized = "--mir-passes=none" not in opts
                self.assertEqual(mir.count("alg_permuted:bool"), 4 if optimized else 0)
                self.assertEqual(mir.count("prim[fast.packedAtKnown]"), 4 if optimized else 0)
                self.assertEqual("alg_axis_3:" in mir, optimized)
                self.assertEqual("alg_width:" in mir, optimized)
                result = self.run_image(image, 5, 7, 3, 2)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, src.with_suffix(".out").read_text())

    def test_memory_strips(self):
        text = (ROOT / "tests/ok/dependent_memory.hs").read_text().split("main ::")[0] + """main :: IO ()
main = withRegion 8388608 $ do
  m <- readInt
  n <- readInt
  printInt (copyTest m n)
"""
        with self.native(text, "-O2") as (image, mir):
            self.assertIn("alg_width:", mir)
            for width, stride in ((32,7), (32,513), (16,128), (16,640), (8,256), (8,768), (4,512), (4,1024)):
                for rows in (1,width-1,width,width+1,2*width,2*width+3):
                    data = [i*2+3 for i in range(rows*stride)]
                    dst = [data[i*stride+j] for j in range(stride) for i in range(rows)]
                    result = self.run_image(image, rows, stride)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(int(result.stdout), sum(i*x for i,x in enumerate(data+dst,1)),
                                     (rows,stride))

    def test_memory_fallback(self):
        text = (ROOT / "tests/ok/dependent_memory.hs").read_text().split("main ::")[0]
        text = text.replace("sweep :: Int ->", "sweep :: Int -> Int ->",1)
        text = text.replace("sweep m n xs", "sweep start m n xs",1).replace("in rows 0 xs","in rows start xs",1)
        text += """main :: IO ()
main = withRegion 65536 $ do
  start <- readInt
  m <- readInt
  n <- readInt
  len <- readInt
  rev <- readInt
  let a = make len
      b = if rev == 1 then reverse a else a
  printInt (checksum len (sweep start m n b))
"""
        for opts in (("-O0","--mir-passes=affine"), ("-O2","--mir-passes=all")):
            with self.native(text,*opts) as (image, mir):
                self.assertIn("alg_permuted:", mir)
                for start,m,n,rev in ((2,4,3,0), (0,3,4,1), (0,-1,3,0), (0,0,3,0), (3,2,3,0)):
                    cells = [2*i+3 for i in range(12)]
                    if rev:
                        cells.reverse()
                    for i in range(start,m):
                        for j in range(n):
                            cells[j*m+i] += i-j
                    result = self.run_image(image, start,m,n,12,rev)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(int(result.stdout), sum(i*x for i,x in enumerate(cells,1)))
                for rows,cols in ((3,5),(1 << 62,4)):
                    result = self.run_image(image, 0,rows,cols,12,0)
                    self.assertNotEqual(result.returncode, 0)
                    self.assertIn("packed list index bounds", result.stderr)

    def test_rectangle_interchange(self):
        src = ROOT / "tests/ok/dependent_tiles.hs"
        low, high = -(1 << 63), (1 << 63)-1

        def signed(n):
            return (n-low) % (1 << 64) + low

        def oracle(start, end, lo, hi, salt, seed):
            grid = seed + sum((i*salt) ^ (j+7) for i in range(start, end) for j in range(lo, hi))
            back = seed
            for i in range(end, start, -1):
                for j in range(hi, lo, -1):
                    back ^= ((i*j+salt) | (i+j*3)) + j
            carried = seed
            for i in range(5):
                for j in range(3):
                    carried = carried*3 + i+j
            ragged = seed + sum(i*j for i in range(6) for j in range(i))
            return list(map(signed, (grid, back, carried, ragged)))

        cases = [(4,1,0,2,1,4), (1,1,0,3,2,0), (-2,3,6,3,0,7), (-4,5,-3,2,high,low),
                 (low,low+7,low,low+3,-8,10), (high-5,high,high-2,high,13,high),
                 (low,low+1,0,1,1,low), (high-1,high,0,1,2,3), (-21,11,-8,7,-10,-13),
                 (low,low+5,-4,3,5,12), (low,low+5,-4,4,5,12), (high-5,high,-1,8,2,-3)]
        for opts in (("-O0", "--mir-passes=none"), ("-O0", "--mir-passes=affine"),
                     ("-O2",), ("-O2", "--mir-passes=all")):
            with self.subTest(opts=opts), self.native(src.read_text(), *opts) as (image, mir):
                workers = re.findall(r"^fn \w+_tile([24])\(", mir, re.M)
                self.assertEqual(sorted(workers), [] if "--mir-passes=none" in opts else ["2", "4"])
                for dims in cases:
                    result = self.run_image(image, *dims)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(list(map(int, result.stdout.splitlines())), oracle(*dims), dims)
                if workers:
                    # The empty column loop returns the seed even with
                    # 2^64-1 outer iterations. Scanning them would time out.
                    result = self.run_image(image, low, high, 3, 3, 1, 41)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(list(map(int, result.stdout.splitlines())), oracle(0,0,3,3,1,41))
        with tempfile.TemporaryDirectory() as tmp:
            dump = subprocess.check_output([FHS, "-S", "-O0", "--mir-passes=affine", "--max-frame=160",
                                            "--dump-mir", src, "-o", Path(tmp)/"small.ll"],
                                           env=dict(os.environ, FASTHS_DIR=str(ROOT)), text=True, timeout=30)
            self.assertEqual(re.findall(r"^fn \w+_tile([24])\(", dump, re.M), ["2", "2"])

    def test_other_rectangle_operations(self):
        template = """module Main where
grid :: Int -> Int -> Int -> Int
grid width height seed =
  let outer i s =
        if i < width then
          let inner j a = if j > 0 then inner (j-1) (EXPR) else a
          in outer (i+1) (inner height s)
        else s
  in outer 0 seed
main :: IO ()
main = do
  n <- readInt
  printInt (grid n 3 7)
"""
        for expr, fold, tiled in (("a * (i+j)", lambda a,v: a*v, True),
                                  ("orI (i+j) a", lambda a,v: a|v, True),
                                  ("andI a (i+j)", lambda a,v: a&v, True),
                                  ("a - (i+j)", lambda a,v: a-v, False),
                                  ("a + quot (i+j) 3", lambda a,v: a+v//3, False)):
            with self.subTest(expr=expr), self.native(template.replace("EXPR", expr), "-O2") as (image, dump):
                self.assertEqual("_tile4(" in dump, tiled)
                expected = 7
                for i in range(5):
                    for j in range(3,0,-1):
                        expected = fold(expected, i+j)
                result = self.run_image(image, 5)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, f"{expected}\n")

    def test_companion_and_constructor_parameters(self):
        for source, query, expected in (
                ("window", "Fib (n+2)", "((Main.Fib (n + 1)) + (Main.Fib n))"),
                ("window", "State a (n+1)", "(Main.State a (n + 1))"),
                ("window", "State 3 150", "958"),
                ("window", "Fn 18", "1"),
                ("higher_head", "Height (Branch (Leaf (Leaf 4)))", "1"),
                ("companion", "Fib 100", "354224848179261915075"),
                ("companion", "Mix a 40 b", "((63245986 * a) + (102334155 * b))"),
                ("companion", "Cost 60 7", "193898220829896009049"),
                ("head", "Depth (Branch (Branch (Leaf (Just (Just 3)))))", "2"),
                ("head", "Steps (Go (Go (End (Both True 3) (Both 3 (Both True 3)))))", "2")):
            src = ROOT / f"tests/ok/dependent_{source}.hs"
            result = subprocess.check_output([FHS, "--repl-kind="+query, src], text=True,
                                             timeout=15, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            self.assertEqual(result.strip(), f"{query} :: Nat = {expected}")

    def test_long_do(self):
        def block(n):
            return ("module Main where\nmain :: IO ()\nmain = withRegion 16777216 $ do\n"
                    + "".join(f"  printInt {i}\n" for i in range(1, n+1)))

        for opt in ("-O0", "-O2"):
            with self.native(block(128), opt) as (image, _):
                p = self.run_image(image)
                self.assertEqual(p.returncode, 0, p.stderr)
                self.assertEqual(list(map(int, p.stdout.splitlines())), list(range(1, 129)))
        with tempfile.TemporaryDirectory() as tmp:
            src, ll = Path(tmp) / "Main.hs", Path(tmp) / "main.ll"
            for n in (256, 257):
                src.write_text(block(n))
                ll.unlink(missing_ok=True)
                p = subprocess.run([FHS, "-O2", "-S", src, "-o", ll],
                                   env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                                   text=True, capture_output=True, timeout=30)
                self.assertEqual(p.returncode, int(n > 256), p.stderr)
                self.assertEqual(ll.exists(), n <= 256)
                if n > 256:
                    self.assertIn("unbounded specialization", p.stderr)

    def test_format_and_length(self):
        frames = SOURCE.with_name("Frames.hs").read_text()
        for opts in [("-O0",), ("-O2",), ("-O2", "--mir-passes=all")]:
            with self.subTest(opts=opts), self.native(frames, *opts) as (image, _):
                p = self.run_image(image)
                self.assertEqual(p.returncode, 0, p.stderr)
                self.assertEqual(p.stdout, "8\n4\nwrong byte count\n")

    def test_checked_size(self):
        program = r"""module Main where
import Data.Sized

value :: Int -> Int -> Size
value mode n =
  case mode of
    0 -> fromInteger (fromInt n)
    1 -> fromInteger (Integer False [n])
    2 -> fromInteger (Integer False [n,223372036,9])
    3 -> fromInteger (Integer False [0,n])
    4 -> fromInteger (Integer False [0,0,n])
    5 -> fromInteger (Integer False [0,0,0,n])
    6 -> fromInteger (Integer True [n])
    7 -> fromInteger (fromInt n) + 1
    8 -> fromInteger (fromInt n) - 1
    _ -> fromInteger (fromInt n) * 2

main :: IO ()
main = withRegion 1048576 $ do
  mode <- readInt
  n <- readInt
  printInt (sizeInt (value mode n))
"""
        hi = 2**63 - 1
        valid = [(0, 0, 0), (0, hi, hi), (1, 999999999, 999999999),
                 (2, 854775807, hi), (3, 1, 10**9), (4, 9, 9 * 10**18),
                 (7, hi-1, hi), (8, 1, 0), (9, hi//2, hi-1)]
        invalid = [(0, -1), (1, -1), (1, 10**9), (1, hi), (2, 854775808),
                   (3, -1), (3, 10**9), (4, 10), (4, -1), (5, 1), (6, 1),
                   (7, hi), (8, 0), (9, hi//2 + 1)]
        for opt in ("-O0", "-O2"):
            with self.native(program, opt) as (image, _):
                for mode, n, result in valid + [(k, i, None) for k, i in invalid]:
                    with self.subTest(opt=opt, mode=mode, n=n):
                        p = self.run_image(image, mode, n)
                        if result is None:
                            self.assertNotEqual(p.returncode, 0)
                            self.assertIn("Size out of range", p.stderr)
                        else:
                            self.assertEqual(p.returncode, 0, p.stderr)
                            self.assertEqual(p.stdout, f"{result}\n")

    def test_indexed_read_only(self):
        program = r"""module Main where
import Data.Sized
import qualified Data.Vector as V

main :: IO ()
main = withRegion 1048576 $ do
  n <- readInt
  i <- readInt
  let raw = V.generate n (\j -> 100+j)
      rev = V.fromList (reverse (V.toList raw))
  case withSize rev of
    Pack k xs -> case mkFin k i of
      Just ix -> printInt (index xs ix)
      Nothing -> printInt (raw V.! i)
"""
        cases = [(("-O0",), False), (("-O2",), True), (("-O2", "--mir-passes=none"), False),
                 (("-O2", "--mir-passes=range"), False), (("-O0", "--mir-passes=bounds"), True),
                 (("-O0", "--mir-passes=all"), True)]
        for args, optimized in cases:
            with self.subTest(args=args), self.native(program, *args) as (image, mir):
                typed = re.search(r"^fn fh[0-9]+_Data_Sized_index .*?^}", mir, re.M | re.S)
                self.assertIsNotNone(typed)
                self.assertEqual("prim[fast.packedAtKnown]" in typed[0], optimized)
                self.assertIn("prim[fast.packedAt]", mir)
                for n, i in [(0, 0), (1, 0), (5, 0), (5, 3), (5, 4), (5, 5), (5, -1)]:
                    p = self.run_image(image, n, i)
                    if 0 <= i < n:
                        self.assertEqual(p.returncode, 0, p.stderr)
                        self.assertEqual(p.stdout, f"{100 + n - 1 - i}\n")
                    else:
                        self.assertNotEqual(p.returncode, 0)
                        self.assertIn("packed list index bounds", p.stderr)

    @contextmanager
    def native(self, program, *args):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Main.hs"
            image = Path(tmp) / ("main.exe" if os.name == "nt" else "main")
            src.write_text(program)
            p = subprocess.run([FHS, *args, "--dump-mir", src, "-o", image],
                               env=dict(os.environ, FASTHS_DIR=str(ROOT)), timeout=60,
                               capture_output=True, text=True)
            self.assertEqual(p.returncode, 0, p.stderr)
            yield image, p.stdout

    def run_image(self, image, *values):
        return subprocess.run([image], input="".join(f"{v}\n" for v in values),
                              text=True, capture_output=True, timeout=5)

    def test_structure_queries(self):
        src = ROOT / "tests/ok/dependent_structures.hs"
        for query, kind in [("SumList", "[Nat] -> Nat"), ("Stack", "[Nat] -> *"),
                            ("SumList [3,4,5]", "Nat = 12"), ("Rows 4 2", "Nat = 10"),
                            ("Even 17", "Bool = False"),
                            ("Total (Fork (Leaf 2) 7 (Leaf 9))", "Nat = 18"),
                            ("Weight (Flatten (Just (Just 8)))", "Nat = 8")]:
            result = subprocess.check_output([FHS, "--repl-kind=" + query, src],
                                             text=True, timeout=15, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            self.assertEqual(result.strip(), f"{query} :: {kind}")

    def test_dependent_kernels(self):
        cases = [(("-O0", "--mir-passes=none"), False), (("-O0", "--mir-passes=range"), False),
                 (("-O0", "--mir-passes=bounds"), True), (("-O0", "--mir-passes=all"), True),
                 (("-O2",), True)]
        for fixture in ("reductions", "matmul", "chains", "extrema", "modes", "flow", "bits"):
            src = ROOT / f"tests/ok/dependent_{fixture}.hs"
            for args, optimized in cases:
                with self.subTest(name=fixture, args=args), self.native(src.read_text(), *args) as (image, mir):
                    def body(name):
                        return re.search(r"^fn fh\d+_" + name + r" .*?^}", mir, re.S | re.M)[0]
                    if fixture == "reductions":
                        self.assertEqual("fast.reduceInt" in body("Data_Sized_sumInt"), optimized)
                        self.assertEqual("fast.reduceInt" in body("Main_adjacent"), optimized)
                        self.assertEqual(body("Main_adjacent").count("fast.listSlice"), int(optimized))
                        self.assertNotIn("fast.reduceInt", body("Main_run"))
                    elif fixture == "chains":
                        for name in ("Main_left", "Main_right", "Main_prefix"):
                            self.assertEqual(body(name).count("fast.reduceInt"), int(optimized))
                            self.assertEqual(body(name).count("fast.listSlice"), int(optimized))
                        separate = body("Main_separate")
                        self.assertNotIn("fast.reduceInt", separate)
                        self.assertEqual(separate.count("Data_Sized_sumInt("), 2)
                    elif fixture == "flow":
                        for name in ("mix", "choose"):
                            worker = body("Main_" + name)
                            self.assertEqual(worker.count("fast.reduceInt"), 2 if optimized else 0)
                            self.assertEqual(worker.count("Data_Sized_sumInt("), 0 if optimized else 4)
                        for name in ("shared", "different"):
                            worker = body("Main_" + name)
                            self.assertEqual(worker.count("Data_Sized_sumInt("), 2)
                            self.assertNotIn("fast.reduceInt", worker)
                    elif fixture == "bits":
                        for name, op in (("xorInt", 3), ("orInt", 4), ("andInt", 5)):
                            worker = body("Data_Sized_" + name)
                            self.assertEqual("prim[fast.reduceInt]" in worker, optimized)
                            if optimized:
                                self.assertIn(f", {op})", worker)
                        self.assertEqual(body("Main_segments").count("fast.reduceInt"), int(optimized))
                        self.assertEqual(body("Main_mixed").count("Data_Sized_xorInt("), 2)
                    elif fixture == "extrema":
                        for name, op in (("minimumInt", 1), ("maximumInt", 2)):
                            worker = body("Data_Sized_" + name)
                            self.assertEqual("prim[fast.reduceInt]" in worker, optimized)
                            if optimized:
                                self.assertIn(f", {op})", worker)
                    elif fixture == "modes":
                        for suffix, mode in (("", 0), ("Native", 1), ("Fast", 2)):
                            worker = body("Data_Matrix_Sized_tryMul" + suffix)
                            self.assertEqual(f"prim[fast.matmulF64]({mode}," in worker, optimized)
                            self.assertIn("Data_Matrix_Sized_fits", worker)
                        self.assertIn("prim[/=]", body("Data_Matrix_multiplyWith"))
                    else:
                        typed = body("Data_Matrix_Sized_tryMul")
                        self.assertEqual("fast.matmulF64" in typed, optimized)
                        self.assertIn("Data_Matrix_Sized_fits", typed)
                        self.assertIn("prim[/=]", body("Data_Matrix_multiplyWith"))
                    p = self.run_image(image)
                    self.assertEqual(p.returncode, 0, p.stderr)
                    self.assertEqual(p.stdout, src.with_suffix(".out").read_text())
                    if fixture == "bits" and optimized:
                        scalar = subprocess.run([image], env=dict(os.environ, FASTHS_HW="off"),
                                                text=True, capture_output=True, timeout=10)
                        self.assertEqual(scalar.returncode, 0, scalar.stderr)
                        self.assertEqual(scalar.stdout, p.stdout)

    def test_joined_ranges_and_partial_checks(self):
        src = ROOT / "tests/ok/dependent_join.hs"
        for opts in (("-O0", "--mir-passes=none"), ("-O0", "--mir-passes=bounds"),
                     ("-O0", "--mir-passes=all"), ("-O2",)):
            fast = "--mir-passes=none" not in opts
            with self.subTest(opts=opts), self.native(src.read_text(), *opts) as (image, mir):
                for name in ("joined", "switched", "checked", "partial"):
                    body = re.search(r"^fn fh\d+_Main_"+name+r"\(.*?^}", mir, re.M | re.S)[0]
                    self.assertEqual(body.count("prim[fast.strAtKnown]"), int(fast and name != "partial"))
                for x, y in ((2, 1), (0, 0), (1, -1), (1, 2)):
                    p = self.run_image(image, x, y)
                    self.assertEqual(p.returncode, 0, p.stderr)
                    self.assertEqual(list(map(int, p.stdout.split())), [
                        97+x+(4 if y >= 0 else 0), 2*(97+x)+(3 if y > 0 else -4),
                        97+x+(97+x if y > 0 else 3),
                        97+((x&1) if y == 0 else 2+(x&1) if y == 1 else 5), 97+x+max(0, y)])
                for x, y in ((2, 2), (3, 0), (-1, 0), (2**63-1, 1)):
                    p = self.run_image(image, x, y)
                    self.assertNotEqual(p.returncode, 0)
                    self.assertIn("out of bounds", p.stderr)

    def test_ordered_matrix_tiles(self):
        # Compare every bit of the ordered result through a modular
        # checksum. The first two entries expose accidental contraction.
        program = r"""module Main where
import Data.Sized
import qualified Data.Matrix.Sized as M
import qualified Data.Matrix as R

left :: Int -> Int -> Double
left i t = if t == 0 then -1.0 else if t == 1 then 1.0000000074505806
  else if i == 0 then 0.0 else fromIntegral (rem (17*i+3*t) 13 - 6) / 7.0
right :: Int -> Int -> Double
right t j = if t == 0 then 1.0 else if t == 1 then 0.9999999925494194
  else fromIntegral (rem (11*j+2*t) 19 - 9) / 11.0

digest :: R.Matrix -> Int
digest a =
  let go i j h =
        if i == R.rows a then h else if j == R.columns a then go (i+1) 0 h
        else go i (j+1) (65599*h + f64ToBits (R.at a i j))
  in go 0 0 0

main :: IO ()
main = withRegion 4194304 $ do
  x <- readInt
  y <- readInt
  z <- readInt
  case (toSize x,toSize y,toSize z) of
    (Just m,Just k,Just n) -> case (M.generate m k left,M.generate k n right) of
      (Just a,Just b) -> case M.tryMul a b of
        Just c -> printInt (digest (M.forget c))
        _ -> printInt (-1)
      _ -> printInt (-2)
    _ -> printInt (-3)
"""
        def reference(m, k, n):
            h = 0
            for i in range(m):
                for j in range(n):
                    s = 0.0
                    for t in range(k):
                        x = (-1., 1.+2**-27)[t] if t < 2 else ((17*i+3*t) % 13-6)/7 if i else 0.
                        y = (1., 1.-2**-27)[t] if t < 2 else ((11*j+2*t) % 19-9)/11
                        s += x*y
                    h = (65599*h + struct.unpack("<q", struct.pack("<d", s))[0]) % 2**64
            return (h + 2**63) % 2**64 - 2**63

        shapes = [(0, 64, 9), (3, 0, 17), (2, 9, 0), (1, 3, 7), (1, 4, 8),
                  (3, 4, 4), (3, 15, 16), (4, 16, 16), (4, 65, 12), (5, 32, 23), (5, 32, 24),
                  (3, 63, 7), (4, 64, 8), (5, 65, 9),
                  (3, 63, 15), (4, 64, 16), (5, 65, 17), (7, 129, 33), (9, 385, 31)]
        for flags in (("-O0", "--mir-passes=none"), ("-O2",)):
            with self.native(program, *flags) as (image, _):
                for shape in shapes:
                    expected = reference(*shape)
                    with self.subTest(flags=flags, shape=shape):
                        p = self.run_image(image, *shape)
                        self.assertEqual(p.returncode, 0, p.stderr)
                        self.assertEqual(int(p.stdout), expected)

    def test_shaped_workers(self):
        src = ROOT / "tests/ok/dependent_shaped.hs"
        for args, optimized in [(("-O0", "--mir-passes=none"), False),
                                (("-O0", "--mir-passes=bounds"), True),
                                (("-O0", "--mir-passes=all"), True), (("-O2",), True)]:
            with self.subTest(args=args), self.native(src.read_text(), *args) as (image, mir):
                def body(name):
                    return re.search(r"^fn fh\d+_" + name + r" .*?^}", mir, re.S | re.M)[0]
                for op, raw, mode in (("over", "overRGBA", 3), ("mix", "mixPCM16", 1)):
                    typed = body("Data_Media_Sized_" + op)
                    self.assertEqual(f"prim[fast.mediaKernel]({mode}," in typed, optimized)
                    self.assertEqual("Data_Media_" + raw + "(" in typed, not optimized)
                    self.assertIn("prim[rem]", body("Data_Media_" + raw))
                typed = body("Numeric_Sparse_Sized_spmv")
                self.assertEqual("Numeric_Sparse_multiplyMatched(" in typed, optimized)
                self.assertEqual("Numeric_Sparse_multiplyVector(" in typed, not optimized)
                self.assertIn("Data_Sized_fromVector(", typed)
                self.assertIn("prim[/=]", body("Numeric_Sparse_multiplyVector"))
                p = self.run_image(image)
                self.assertEqual(p.returncode, 0, p.stderr)
                self.assertEqual(p.stdout, src.with_suffix(".out").read_text())

    def test_slice_matrix_and_fold(self):
        src = (ROOT / "tests/ok/dependent_views.hs").read_text()
        for args, optimized in [(("-O0",), False), (("-O2",), True),
                                (("-O2", "--mir-passes=none"), False),
                                (("-O0", "--mir-passes=bounds"), True),
                                (("-O0", "--mir-passes=all"), True)]:
            with self.subTest(args=args), self.native(src, *args) as (image, mir):
                def function(name):
                    return re.search(r"^fn fh\d+_" + name + r" .*?^}", mir, re.S | re.M)[0]
                self.assertEqual("fast.listSlice" in function("Data_Sized_slice"), optimized)
                self.assertEqual("fast.binaryRead" in function("Data_Matrix_Sized_at"), optimized)
                self.assertIn("out of bounds", function("Data_Vector_slice"))
                self.assertIn("out of bounds", function("Data_Matrix_at"))
                loops = [fn for fn in re.findall(r"^fn .*?^}", mir, re.S | re.M)
                         if "loop {" in fn and "Data_Sized_finFor" in fn]
                self.assertEqual(sorted(fn.count("fast.packedAtKnown") for fn in loops),
                                 [1, 2] if optimized else [0, 0])
                for off, count in ((0, 0), (0, 5), (1, 3), (3, 1), (5, 0)):
                    for i, j in ((0, 0), (0, 2), (1, 0), (1, 2)):
                        p = self.run_image(image, off, count, i, j)
                        self.assertEqual(p.returncode, 0, p.stderr)
                        cell = 23 if (i, j) == (1, 2) else 9
                        self.assertEqual(list(map(int, p.stdout.splitlines())),
                                         [16, 0, 4, 0, count * (5 - off), count, cell, cell])
                hi = 2**63 - 1
                for off, count in ((-1, 1), (1, -1), (6, 0), (5, 1), (hi, 1), (1, hi)):
                    p = self.run_image(image, off, count, 0, 0)
                    self.assertNotEqual(p.returncode, 0)
                    self.assertIn("Data.Vector.slice: out of bounds", p.stderr)
                for i, j in ((-1, 0), (2, 0), (0, -1), (0, 3), (1, hi)):
                    p = self.run_image(image, 0, 5, i, j)
                    self.assertNotEqual(p.returncode, 0)
                    self.assertIn("Data.Matrix.at: out of bounds", p.stderr)

    def test_shared_representation(self):
        """128 statically different lengths must not create 128 specializations."""
        program = r"""module Main where
import Data.Sized
import qualified Data.Vector as V
rep :: foreach (n :: Size) -> Int -> Vec n Int
rep n x = tabulate n (\_ -> x)
main :: IO ()
main = withRegion 16777216 $ do
  print [LENGTHS]
"""
        exprs = [f"V.length (forget (rep {i} 7))" for i in range(128)]
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            src = tmp / "Lengths.hs"
            src.write_text(program.replace("LENGTHS", ",".join(exprs)))
            for opt in ("-O0", "-O2"):
                image = tmp / ("lengths.exe" if os.name == "nt" else "lengths")
                # Show's list printer uses ordinary verified native recursion.
                subprocess.run([FHS, opt, "--recursion-limit=1024", src, "-o", image],
                               env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True, timeout=60)
                values = json.loads(subprocess.check_output([image], text=True, timeout=10))
                self.assertEqual(values, list(range(128)))
                ir = image.with_suffix(".ll").read_text()
                workers = re.findall(r"^define [^\n]* @fh\d+_Main_rep\(([^)]*)\)", ir, re.M)
                self.assertEqual(len(workers), 1)
                self.assertRegex(workers[0], r"^i64 %\w+, i64 %\w+$")

    def test_dot(self):
        env = dict(os.environ, FASTHS_DIR=str(ROOT))
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            image = tmp / ("dot.exe" if os.name == "nt" else "dot")
            unchecked = tmp / "Unchecked.hs"
            unchecked.write_text(SOURCE.read_text().replace("eqSize n m", "True"))
            for opt in ("-O0", "-O2"):
                mir = subprocess.check_output([FHS, opt, "--dump-mir", SOURCE, "-o", image],
                                              env=env, text=True, timeout=45)
                # The loop must carry the one checked index to both reads.
                workers = re.findall(r"^fn .*?^}", mir, re.S | re.M)
                loops = [fn for fn in workers if "_Data_Sized_finFor(" in fn and "loop {" in fn]
                self.assertEqual(len(loops), 1)
                read = r"prim\[fast.packedAtKnown\]" if opt == "-O2" else r"call fh[0-9]+_Data_Sized_index"
                reads = re.findall(read + r"\((\w+), (\w+)\)", loops[0])
                self.assertEqual(len(reads), 2)
                self.assertNotEqual(reads[0][0], reads[1][0])
                self.assertEqual(reads[0][1], reads[1][1])
                self.assertEqual("prim[fast.packedAtKnown]" in mir, opt == "-O2")
                for a, b in [(0, 0), (3, 3), (0, 1), (3, 2), (2, 3), (4096, 4096),
                             (-1, 3), (3, -1), (4096, 4097), (2**63-1, 0)]:
                    with self.subTest(opt=opt, a=a, b=b):
                        if min(a, b) < 0:
                            expected = "negative length"
                        elif max(a, b) > 4096:
                            expected = "too large"
                        elif a != b:
                            expected = "different lengths"
                        else:
                            expected = str(a * (a + 1) * (2 * a + 1) // 6)
                        output = subprocess.check_output([image], input=f"{a}\n{b}\n",
                                                         text=True, timeout=5)
                        self.assertEqual(output, expected + "\n")
                bad = subprocess.run([FHS, opt, "-S", unchecked, "-o", tmp / "unchecked.ll"],
                                     env=env, text=True, capture_output=True, timeout=15)
                self.assertEqual(bad.returncode, 1, bad.stderr)
                self.assertIn("dependent index mismatch", bad.stderr)
                self.assertFalse((tmp / "unchecked.ll").exists())


if __name__ == "__main__":
    unittest.main()
