"""Differential check of the progression shortcut and modular arithmetic."""
import os
from pathlib import Path
import random
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""


def wrap(n):
    return (n + 2**63) % 2**64 - 2**63


def linear(x):
    return x * (x + 1) // 2


def squares(x):
    return x * (x + 1) * (2*x + 1) // 6


def main():
    rng = random.Random(45)
    if os.name != "nt":
        import resource
        _, hard = resource.getrlimit(resource.RLIMIT_STACK)
        resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
    with tempfile.TemporaryDirectory() as work:
        apps = {opt: Path(work) / ("series" + opt + EXT) for opt in ("0", "2")}
        for opt, exe in apps.items():
            subprocess.run([ROOT / "bin" / ("fhs" + EXT), "-O" + opt, ROOT / "tests" / "series_oracle.hs",
                            "-o", exe], check=True, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        if "call i64 @fast_rt_series(" not in apps["2"].with_suffix(".ll").read_text():
            raise RuntimeError("missing series optimization")
        for i in range(240):
            n = rng.choice([0, 1, 2, 3, 4, 37, 511, 1283, 65535, rng.randint(2**48, 2**63-1)])
            a, b, c = [wrap(rng.getrandbits(64)) for _ in range(3)]
            lo = rng.randint(-2**63 + (n == 0), 2**63 - n - 1)
            hi = lo + n - 1
            expected = wrap(a*(squares(hi)-squares(lo-1)) + b*(linear(hi)-linear(lo-1)) + c*n)
            args = f"{1+i%8} {a} {b} {c} {lo} {hi}\n".encode()
            for opt in (["2"] if n > 65535 else ["0", "2"]):
                actual = int(subprocess.check_output([apps[opt]], input=args, timeout=10))
                if actual != expected:
                    raise ValueError((i, opt, args, actual, expected))
    print("240 series checks matched arbitrary-precision arithmetic")


if __name__ == "__main__":
    main()
