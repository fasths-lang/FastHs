"""End-to-end row checking, predicates, named policies, diagnostics, native actions, and byte-for-byte zero-cost regression."""
import os
from pathlib import Path
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))

CLOCK = """module Main where
import qualified System.Time as T

main :: Effect [Clock, Console] ()
main = withRegion 65536 $ do
  before <- T.getMonotonicNs
  now <- T.getTime
  after <- T.getMonotonicNs
  printInt (if before > 0 && after >= before && now > 0 then 1 else 0)
"""
WORKER = """module Worker (apply, announce) where
apply :: (a -> Effect e b) -> a -> Effect e b
apply f x = f x
announce task = printInt 10 >> task
"""
CALLER = """module Main where
import Worker

main :: Effect [Console, FileSystem] ()
main = withRegion 65536 $ do
  exists <- announce (apply fileExists ("Worker.hs" :: Str))
  if exists then printInt 20 else printInt 0
"""
POLICY_MOD = """module Policies (ComputeAllowed, OutAllowed, PureOnly) where
type PureOnly :: Row = []
type ComputeAllowed :: Row = [Clock, State]
type OutAllowed :: Row = [Console, Clock, State]
"""
POLICY_NAMED = """module Main where
import Policies

step :: Int -> Effect PureOnly Int
step x = return (if x < 0 then x + 1 else xorI x 13)

runStep :: (Subset e ComputeAllowed, Lacks Network e) => Effect e a -> Effect e a
runStep action = action

logThen :: Has Console e => Effect e Int -> Effect e Int
logThen action = do
  n <- action
  printInt n
  return n

main :: Effect OutAllowed ()
main = do
  x <- readInt
  y <- logThen (runStep (step x))
  printInt (y + 1)
"""
POLICY_SEQUENCING = """module Main where
import Policies
import qualified System.Time as T

runStep :: Subset e ComputeAllowed => Effect e a -> Effect e a
runStep action = action

withoutNetwork :: Lacks Network e => Effect e a -> Effect e a
withoutNetwork action = action

logThen :: Has Console e => Effect e a -> Effect e a
logThen action = putStrLn "start" >> action

bump :: Ref Int -> Effect ComputeAllowed Int
bump cell = do
  n <- readRef cell
  t <- T.getMonotonicNs
  let next = n + (if t > 0 then 1 else 0)
  writeRef cell next
  return next

main :: Effect OutAllowed ()
main = withRegion 65536 $ do
  cell <- newRef (4 :: Int)
  n0 <- runStep (return 10 :: Effect PureOnly Int)
  n1 <- withoutNetwork (runStep (bump cell))
  n2 <- logThen (bump cell)
  printInt (n0 + n1 + n2)
"""


def run(directory, *args, stdin=b"", error=None):
    p = subprocess.run(args, cwd=directory, capture_output=True, env=ENV, input=stdin, timeout=60)
    if error:
        if p.returncode != 1 or error not in p.stderr:
            raise AssertionError((args, p.returncode, p.stderr))
        if b"parse error" in p.stderr.lower():
            raise AssertionError(("parse error masked expected diagnostic", args, p.stderr))
    elif p.returncode:
        raise AssertionError((args, p.returncode, p.stderr))
    return p.stdout.replace(b"\r\n", b"\n"), p.stderr.replace(b"\r\n", b"\n")


def main():
    with tempfile.TemporaryDirectory(prefix="fhs-row-native-") as d:
        folder = Path(d)
        src = folder / "Main.hs"
        exe = folder / ("probe" + EXT)
        ll = folder / "probe.ll"

        def native(source, flags, cases):
            src.write_text(source, encoding="utf-8")
            exe.unlink(missing_ok=True)
            run(folder, FHS, *flags, src.name, "-o", exe)
            for args, data, expected in cases:
                got, _ = run(folder, exe, *args, stdin=data)
                if got != expected:
                    raise AssertionError((flags, args, data, got, expected))

        (folder / "Worker.hs").write_text(WORKER, encoding="utf-8")
        (folder / "Policies.hs").write_text(POLICY_MOD, encoding="utf-8")
        (folder / "hello.txt").write_bytes(b"Hello, FastHs!")
        src.write_text(CALLER.replace("Console, FileSystem", "Console"), encoding="utf-8")
        prev_err = None
        for flags in (("--repl-check",), ("--repl-check",), ("-O2", "-S", "-o", ll)):
            _, stderr = run(folder, FHS, *flags, src.name, error=b"effect mismatch")
            if b"FileSystem" not in stderr or b"fileExists" not in stderr:
                raise AssertionError(("missing witness detail in cross-module diagnostic", stderr))
            if prev_err is not None and stderr != prev_err:
                raise AssertionError(("unstable diagnostic across invocations", prev_err, stderr))
            prev_err = stderr
            if ll.exists():
                raise AssertionError("published IR despite an omitted cross-module effect")

        # Named policy rejection must name the policy, identify the offending
        # capability, stay identical between --repl-check and -O2 -S, and emit no IR.
        src.write_text("""module Main where
import Policies
import qualified Network.Socket as S
runStep :: Subset e ComputeAllowed => Effect e a -> Effect e a
runStep x = x
main :: Effect [Network] ()
main = runStep (S.tcpConnect "127.0.0.1" 80 >> return ())
""", encoding="utf-8")
        p_err = None
        for flags in (("--repl-check",), ("-O2", "-S", "-o", ll)):
            _, stderr = run(folder, FHS, *flags, src.name, error=b"effect mismatch")
            for marker in (b"ComputeAllowed", b"Network", b"runStep", b"tcpConnect"):
                if marker not in stderr:
                    raise AssertionError(("missing policy witness marker", marker, stderr))
            if p_err is not None and stderr != p_err:
                raise AssertionError(("policy diagnostic drifted", p_err, stderr))
            p_err = stderr
            if ll.exists():
                raise AssertionError("published IR despite a policy violation")

        typed = (ROOT / "tools/z3_verify/EffectAudit.hs").read_text(encoding="utf-8")
        legacy, count = re.subn(r"Effect (?:\[[^]]*\]|e)", "IO", typed)
        if count != 6 or "Effect " in legacy:
            raise AssertionError("invalid erasure fixture")

        policy_expanded = (POLICY_NAMED
                           .replace("import Policies\n", "")
                           .replace("PureOnly", "[]")
                           .replace("ComputeAllowed", "[Clock, State]")
                           .replace("OutAllowed", "[Console, Clock, State]"))
        policy_legacy = (policy_expanded
                         .replace("(Subset e [Clock, State], Lacks Network e) => ", "")
                         .replace("Has Console e => ", "")
                         .replace("Effect []", "IO")
                         .replace("Effect e", "IO")
                         .replace("Effect [Console, Clock, State]", "IO"))

        example = (ROOT / "examples/effects/PrintFile.hs").read_text(encoding="utf-8")
        traversal = (ROOT / "tools/z3_verify/EffectMap.hs").read_text(encoding="utf-8")
        for opt in ("-O0", "-O1", "-O2"):
            observed = []
            for program in (typed, legacy):
                src.write_text(program, encoding="utf-8")
                ll.unlink(missing_ok=True)
                mir, _ = run(folder, FHS, opt, "-S", "--dump-mir", src.name, "-o", ll)
                if not mir.strip() or b"define i32 @fast_main" not in ll.read_bytes():
                    raise AssertionError("missing MIR or LLVM")
                observed.append((mir, ll.read_bytes()))
                native(program, [opt], [([], b"5\n", b"8\n9\n"), ([], b"-1\n", b"0\n1\n")])
            if observed[0] != observed[1]:
                raise AssertionError(f"Effect added code or changed optimization at {opt}")

            # Named policies, expanded row predicates and legacy IO must emit
            # identical MIR and LLVM at -O0, -O1 and -O2 with identical runtime behavior.
            pol_observed = []
            for program in (POLICY_NAMED, policy_expanded, policy_legacy):
                src.write_text(program, encoding="utf-8")
                ll.unlink(missing_ok=True)
                mir, _ = run(folder, FHS, opt, "-S", "--dump-mir", src.name, "-o", ll)
                if not mir.strip() or b"define i32 @fast_main" not in ll.read_bytes():
                    raise AssertionError("missing policy MIR or LLVM")
                pol_observed.append((mir, ll.read_bytes()))
                native(program, [opt], [([], b"5\n", b"8\n9\n"), ([], b"-1\n", b"0\n1\n")])
            if not (pol_observed[0] == pol_observed[1] == pol_observed[2]):
                raise AssertionError(f"Named policy or row predicate changed emitted IR at {opt}")

            # Observable sequencing of logThen ("start" printed before bump result).
            native(POLICY_SEQUENCING, [opt], [([], b"", b"start\n21\n")])

            if opt != "-O1":
                # Large traversal, empty input and failure at the third
                # element. The fourth callback must not run.
                native(traversal, [opt], [([], b"", b"2\n50001\n50000\n0\n1\n2\n3\n42\n")])
                native(CALLER, [opt], [([], b"", b"10\n20\n")])
                native(CLOCK, [opt], [([], b"", b"1\n")])
                native(example, [opt], [([], b"", b"Usage: print-file FILE\n"),
                                        (["hello.txt"], b"", b"Reading file\nHello, FastHs!\n")])
    print("Native effects, policies, predicates, diagnostics, module boundaries, and identical MIR/LLVM at -O0, -O1 and -O2 passed.")


if __name__ == "__main__":
    main()
