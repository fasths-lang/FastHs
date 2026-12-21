"""Exercise Linux ABI assumptions with the linked runtime and fault injection."""
from dataclasses import replace
from pathlib import Path
import os
import platform
import random
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0,str(ROOT/"qa"))
from target_os import Process, Environment, OutsideModel


class Contracts(unittest.TestCase):
    def test_entry_and_fp(self):
        env = Environment("x86_64","nearest-even",True,True,8192)
        env.check(8192)
        for changes in (dict(rounding="toward-zero"),dict(gradual=False), dict(masked=False),
                        dict(thread_count=2),dict(machine="unknown"),dict(stack_bytes=8191)):
            with self.assertRaises(OutsideModel):
                replace(env,**changes).check(8192)

    def test_read_and_write_completion(self):
        p = Process(b" \t-17+8",[-1,2,1,-1,2],[-1,1,-1,1,-2,1])
        p.print_int(p.read_int())
        p.print_int(p.read_int())
        self.assertEqual(p.out[1],b"-18\n")
        self.assertEqual(sum(1 for e in p.trace if e[-1] == -1),4)
        with self.assertRaises(OutsideModel):
            p.observation()
        p.exit(257)
        self.assertEqual(p.observation(),(1,b"-18\n",b""))
        with self.assertRaises(OutsideModel):
            p.print_int(0)
        with self.assertRaises(OutsideModel):
            p.exit(0)
        stopped = Process(b"7 8")
        self.assertEqual(stopped.read_int(),7)
        stopped.exit(0)
        with self.assertRaises(OutsideModel):
            stopped.read_int()


@unittest.skipUnless(sys.platform.startswith("linux") and platform.machine() in ("x86_64","aarch64"),
                     "Linux x86-64 or ARM64 required")
class Native(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory(prefix="FastHs-target-")
        cls.addClassCleanup(tmp.cleanup)
        cls.probe = Path(tmp.name)/"probe"
        subprocess.run([os.getenv("CLANG","clang"),"-O2","-fno-fast-math","-frounding-math",
                        "-Wl,--gc-sections","-Wl,--wrap=read","-Wl,--wrap=write",ROOT/"rt/fastrt.o",
                        ROOT/"qa/target_probe.c","-lm","-o",cls.probe],check=True,timeout=60)

    def test_controls(self):
        for mode,expect in [("default",(1,1,1,1)),("down",(0,1,1,1)),("flush",(1,0,1,0))]:
            observed = tuple(map(int,subprocess.check_output([self.probe,mode],timeout=5).split()))
            self.assertEqual(observed,expect)
            env = Environment(platform.machine(),"nearest-even" if observed[0] else "other",
                              bool(observed[1] and observed[3]),bool(observed[2]),8192)
            if mode == "default":
                env.check(8192)
            else:
                with self.assertRaises(OutsideModel):
                    env.check(8192)

    def compare(self,stdin,n,code,reads=(),writes=()):
        model = Process(stdin,reads,writes)
        for _ in range(n):
            x = model.read_int()
            if x is None:
                break
            model.print_int(x)
        if model.exit_code is None:
            if code=="panic":
                model.panic(b"failed")
            else:
                model.exit(code)
        def arg(plan):
            return ",".join(map(str,plan))
        native = subprocess.run([self.probe,arg(reads),arg(writes),str(n),str(code)],
                                input=stdin,capture_output=True,timeout=5)
        self.assertEqual((native.returncode,native.stdout,native.stderr),model.observation(),
                         (stdin[:16],reads,writes,model.trace[:10]))

    def test_boundaries(self):
        for data in (b"",b"+",b"abc",b"12+34",b"\v-9223372036854775808 9223372036854775807",
                     b"18446744073709551616 000",b"9"*8201+b" -1"):
            for limit in ((),(-1,1,-1,3,2),(-2,),(0,)):
                self.compare(data,2,257,limit)
        for writes in ((),(-1,1,1,0),(-2,),(-1,2,1,1,1,-2),(-1,1,2,-1)):
            for code in (0,-1,256,"panic"):
                self.compare(b"123",1,code,writes=writes)

    def test_random_partial_transfers(self):
        rng = random.Random(5243)
        for _ in range(64):
            data = b"\n".join(str(rng.randrange(-2**70,2**70)).encode() for _ in range(6))
            self.compare(data,6,rng.choice([-3,0,7,257,"panic"]),
                         rng.choices([-2,-1,0,1,2,8,11,29],k=12),rng.choices([-2,-1,0,1,2,7,19],k=10))


if __name__ == "__main__":
    unittest.main()
