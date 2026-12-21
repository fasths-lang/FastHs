"""Run the public DAP and sampling clients against a fresh compiler dump."""
from hashlib import sha256
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import unittest

ROOT = Path(__file__).resolve().parents[1]
COMMAND = [sys.executable, "-B", ROOT/"tools/fhs_debug.py"]
SOURCE = """module Main where
spin :: Int -> Int -> Int
spin n acc = if n <= 0 then acc else spin (n - 1) (acc + n)
main :: IO ()
main = do
  n <- readInt
  printInt (spin n 0)
"""


class Debug(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory(prefix="FastHs 调试 ")
        self.addCleanup(folder.cleanup)
        src = Path(folder.name)/"Main.hs"
        src.write_text(SOURCE, encoding="utf-8")
        self.path = src.with_suffix(".mir")
        self.dump = subprocess.check_output([ROOT/"bin"/("fhs.exe" if os.name=="nt" else "fhs"),
            "-O0", "-S", "--dump-mir", src, "-o", src.with_suffix(".ll")],
            env=dict(os.environ, FASTHS_DIR=str(ROOT)), timeout=30)
        self.path.write_bytes(self.dump)

    def test_debug(self):
        with subprocess.Popen(COMMAND, stdin=subprocess.PIPE, stdout=subprocess.PIPE) as child:
            timer = threading.Timer(20, child.kill)
            timer.start()
            self.addCleanup(timer.cancel)
            seq = 0

            def receive():
                header = child.stdout.readline()
                self.assertTrue(header.startswith(b"Content-Length: "), header)
                self.assertEqual(child.stdout.readline(), b"\r\n")
                return json.loads(child.stdout.read(int(header.split(b":")[1])))

            def request(cmd, ok=True, **args):
                nonlocal seq
                seq += 1
                body = json.dumps(dict(type="request", command=cmd, seq=seq,
                                       arguments=args), ensure_ascii=False).encode()
                child.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode()+body)
                child.stdin.flush()
                response = receive()
                self.assertEqual((response["request_seq"], response["success"]), (seq, ok), response)
                return response.get("body", {})

            def event(name):
                msg = receive()
                self.assertEqual(msg["event"], name, msg)
                return msg["body"]

            request("initialize")
            request("continue", False)
            request("launch", program=str(self.path), inputs=[3])
            event("initialized")
            line = next(i for i,s in enumerate(self.dump.splitlines(),1) if b"prim[+]" in s)
            source = dict(path=str(self.path))
            response = request("setBreakpoints", source=source, breakpoints=[dict(line=1),dict(line=line)])
            self.assertEqual([pt["verified"] for pt in response["breakpoints"]], [False, True])
            request("configurationDone")
            self.assertEqual(event("stopped")["reason"], "breakpoint")
            frames = request("stackTrace")["stackFrames"]
            self.assertEqual(frames[0]["line"], line)
            self.assertTrue(frames[0]["name"].endswith("Main_spin"))
            self.assertTrue(frames[-1]["name"].endswith("Main_main"))
            ref = request("scopes", frameId=1)["scopes"][0]["variablesReference"]
            self.assertIn("3", [a["value"] for a in request("variables",variablesReference=ref)["variables"]])
            request("next")
            self.assertEqual(event("stopped")["reason"], "step")
            self.assertEqual(request("stackTrace")["stackFrames"][0]["line"], line+1)
            request("continue")
            self.assertEqual(event("stopped")["reason"], "breakpoint")
            request("setBreakpoints", source=source, breakpoints=[])
            request("stepOut")
            event("stopped")
            self.assertLess(len(request("stackTrace")["stackFrames"]), len(frames))
            request("continue")
            self.assertEqual(event("output")["output"], "6\n")
            self.assertEqual(event("exited")["exitCode"], 0)
            event("terminated")
            request("disconnect")
            self.assertEqual(child.wait(timeout=5), 0)

    def test_sample(self):
        out = subprocess.check_output([*COMMAND,"--profile",self.path,"40000"],timeout=30)
        report = json.loads(out)
        self.assertEqual(report["mir_sha256"],sha256(self.dump).hexdigest())
        self.assertEqual(report["result"]["stdout"], "800020000\n")
        samples = report["samples"]
        name,n = report["functions"][0]
        self.assertTrue(name.endswith("_Main_spin"))
        self.assertGreater(n, len(samples)*.8)
        self.assertGreaterEqual(n, 3)
        times = [tick for tick, _, _ in samples]
        self.assertEqual(times, sorted(set(times)))
        print("MIR wall samples", len(samples), name, n)
        bad = subprocess.run([*COMMAND,"--profile",self.path,"--fuel=1"], capture_output=True,timeout=5)
        self.assertEqual(bad.returncode, 1)
        self.assertEqual(json.loads(bad.stdout)["result"]["status"], "incomplete")


if __name__ == "__main__":
    unittest.main()
