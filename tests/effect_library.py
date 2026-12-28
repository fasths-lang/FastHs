"""Exercise typed standard-library calls with and without their permissions.

Each positive program must pass both the front end and MIR checks. Compile
only to IR so even network, exit and optional C adapters have no external
effects during the tests. Test each required label separately, then check
class constraints and the trusted source boundary.
"""
import os
from pathlib import Path
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[1]
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()


# Qualified imports also exercise re-exports and name resolution.
CASES = (
    ("Prelude", "Console", 'L.putStrLn ("hi" :: String)'),
    ("FastPrelude", "Console", "L.printFloat 1.25"),
    ("System.IO", "Console", "L.getLine"),
    ("FastPrelude", "FileSystem", 'L.writeFile "log" "text"'),
    ("System.IO", "FileSystem", 'L.readFile "log" >>= (\\s -> return (strLen s))'),
    ("System.IO", "Console,FileSystem", 'L.hPutStrLn L.stdout "x"'),
    ("System.IO", "FileSystem,Console", 'L.withFile "log" L.ReadMode (\\_ -> printInt 0)'),
    ("System.FileView", "FileSystem", 'L.readFileView "log"'),
    ("Network.Socket", "Network", 'L.tcpConnect "127.0.0.1" 1'),
    ("Network.HTTP", "Network", 'L.httpGet "localhost" 80 "/"'),
    ("System.Time", "Clock", "L.getTime"),
    ("System.Clock", "Clock", "L.virtualClock 0 0 >>= L.sample"),
    ("System.Time", "Clock,Console", 'L.timeAction (putStrLn "tick")'),
    ("Crypto.Random", "Random", "L.getRandomBytes 4"),
    ("Data.UUID", "Clock,Random", "L.newV7"),
    ("System.Exit", "Process", "L.exitSuccess"),
    ("System.Process", "Process", 'L.spawn "tool" []'),
    ("System.Process", "Process", 'L.spawnSupervised "/bin/true" []'),
    ("System.Posix", "Process", "L.watchShutdown"),
    ("System.Posix", "FileSystem", 'L.mkdir "state" 448'),
    ("System.Posix", "FileSystem", 'L.unlink "file"'),
    ("System.CPU", "Process", "L.current"),
    ("System.Environment", "Environment", 'L.lookupEnv "PATH"'),
    ("Foreign.Marshal.Alloc", "Foreign", "L.mallocBytes 8"),
    ("Foreign.C.String", "Foreign,Environment", 'L.withCString "x" (\\_ -> getArgs)'),
    ("FastPrelude", "State", "L.newRef (1 :: Int) >>= L.readRef"),
    ("Control.Concurrent.Atomic", "State", "L.newAtomicInt 0 >>= L.loadAcquire"),
    ("Control.Exception", "FileSystem,Console", 'L.finally (fileExists "log") (printInt 0)'),
)

# These declarations are intentionally unused. Rejecting their signatures
# must not depend on a particular specialization being reached from main.
BAD_CLASSES = (
    """import Foreign.ForeignPtr
bad :: ForeignPtr a -> Effect [Foreign] ()
bad fp = finalizeForeignPtr fp""",
    """import Control.Monad.IO.Class
bad :: IO a -> Effect [] a
bad action = liftIO action""",
    """import Control.Monad.IO.Class
bad :: Effect [] ()
bad = liftIO (printInt 7)""",
    """import Control.Monad.IO.Class
bad :: Effect [] ()
bad = let f x = liftIO x in f (printInt 7)""",
    """import Control.Monad.IO.Class
bad :: Effect [] ()
bad = let f :: MonadIO m => IO a -> m a
          f x = liftIO x
      in f (printInt 7)""",
    """class Inject m where
  inject :: a -> m a
instance Inject IO where
  inject x = printInt 1 >> return x
bad :: Effect [] ()
bad = inject ()""",
    """class Inject m where
  inject :: a -> m a
instance Inject IO where
  inject x = printInt 1 >> return x
bad :: Effect [] ()
bad = let f x = if x == 0 then inject () else f (x - 1)
      in f 0""",
)


def source(module, labels, action):
    return f"""module Main where
import FastPrelude
import qualified {module} as L
main :: Effect [{",".join(labels)}] ()
main = withRegion 33554432 $ do
  _ <- {action}
  return ()
"""


def main():
    checked = rejected = 0
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    with tempfile.TemporaryDirectory(prefix="fhs-effect-library-") as directory:
        tmp = Path(directory)
        src, ir = tmp / "Main.hs", tmp / "Main.ll"

        def compile_one(program, flags, missing=None):
            src.write_text(program, encoding="utf-8")
            ir.unlink(missing_ok=True)
            command = [FHS, "-S", *flags, "-i" + str(tmp), src, "-o", ir]
            result = subprocess.run(command, env=env, cwd=tmp, capture_output=True, text=True, timeout=45)
            if missing is None:
                ok = result.returncode == 0 and ir.is_file() and "define " in ir.read_text(encoding="utf-8")
            else:
                ok = (result.returncode != 0 and "effect mismatch" in result.stderr
                      and missing in result.stderr and not ir.exists())
            if not ok:
                raise AssertionError(f"{flags} missing={missing!r}\n{program}\n{result.stderr}")

        for module, row, action in CASES:
            labels = row.split(",")
            for flags in (("-O0", "--mir-passes=none"), ("-O2", "--mir-passes=all")):
                compile_one(source(module, labels, action), flags)
                checked += 1
            for missing in labels:
                keep = [label for label in labels if label != missing]
                compile_one(source(module, keep, action), ("-O2",), missing)
                rejected += 1

        for body in BAD_CLASSES:
            compile_one(f"module Main where\n{body}\nmain :: IO ()\nmain = return ()\n",
                        ("-O2",), "unrestricted IO")
            rejected += 1

        # A source module supplied earlier on the search path is ordinary
        # user code even if its module name and exported API match exactly.
        (tmp / "System").mkdir()
        (tmp / "System/Time.hs").write_text(
            'module System.Time where\ngetTime :: IO Int\ngetTime = printInt 0 >> return 7\n')
        compile_one(source("System.Time", ["Clock"], "L.getTime"), ("-O2",), "unrestricted IO")
        rejected += 1
    print(f"Library effects passed {checked} positive and {rejected} negative checks.")


if __name__ == "__main__":
    main()
