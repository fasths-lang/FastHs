"""Compare the public Decimal API with Python integer arithmetic."""
from pathlib import Path
import os
import random
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SCALE = 10**12
LIMIT = 10**38
SOURCE = r"""module Main where
import qualified Data.Decimal as D

output :: Maybe D.Decimal -> IO ()
output value = case value of
  Nothing -> putStrLn "!"
  Just n -> putStrLn (D.format n)

one :: Str -> Str -> IO ()
one a b = withRegion 1048576 $ do
  case (D.parse (strToChars a), D.parse (strToChars b)) of
    (Just x, Just y) -> do
      output (D.add x y)
      output (D.subtract x y)
      let test mode = do
            output (D.multiply mode x y)
            output (D.divide mode x y)
            output (D.quantize mode x y)
      test D.TowardZero
      test D.Down
      test D.Up
      test D.HalfEven
    _ -> panic "unexpected parse failure"

main :: IO ()
main = withRegion 8388608 $ do
  args <- getArgs
  IO (\world ->
    let go [] w = ()
        go (a:b:rest) w = let _ = unIO (one a b) w in go rest w
        go _ w = primExit 1 w
    in go args world)
"""


def text(value):
    if value is None or abs(value) >= LIMIT:
        return "!"
    q, r = divmod(abs(value), SCALE)
    return ("-" if value < 0 else "") + f"{q}.{r:012}"


def rounded(x, y, mode, unit=1):
    if y == 0:
        return "!"
    negative = (x < 0) != (y < 0)
    q, r = divmod(abs(x), abs(y))
    up = [False, negative and r > 0, not negative and r > 0,
          2*r > abs(y) or (2*r == abs(y) and q % 2 == 1)][mode]
    return text((-1 if negative else 1) * (q + up) * unit)


def oracle(x, y):
    yield text(x + y)
    yield text(x - y)
    for mode in range(4):
        yield rounded(x*y, SCALE, mode)
        yield rounded(x*SCALE, y, mode)
        yield rounded(x, y, mode, y) if y > 0 else "!"


def check():
    rng = random.Random(419)
    edge = [0, 1, 2, 3, SCALE//2, SCALE-1, SCALE, SCALE+1, 2**63, 2**64, 10**25, LIMIT-1]
    edge += [-v for v in edge[1:]]
    cases = [(x, y) for x in edge for y in edge]
    def sample():
        bound = rng.choice((10, SCALE+1, 2**64, 10**25, LIMIT))
        return rng.randrange(1-bound, bound)
    cases.extend((sample(), sample()) for _ in range(2000))
    with tempfile.TemporaryDirectory() as temp:
        source, exe = Path(temp) / "Decimal.hs", Path(temp) / ("decimal.exe" if os.name == "nt" else "decimal")
        source.write_text(SOURCE)
        for level in ("-O0", "-O2"):
            subprocess.run([os.environ.get("FHS", ROOT/"bin/fhs"), level, source, "-o", exe],
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)), timeout=90, check=True)
            for i in range(0, len(cases), 128):
                batch = cases[i:i+128]
                args = [text(v) for pair in batch for v in pair]
                actual = subprocess.check_output([exe, *args], text=True, timeout=30).splitlines()
                assert len(actual) == len(batch)*14
                for j, pair in enumerate(batch):
                    expected = list(oracle(*pair))
                    result = actual[j*14:j*14+14]
                    assert result == expected, (level, pair, result, expected)
            print(level, len(cases), "decimal pairs,", len(cases)*14, "checks OK")


if __name__ == "__main__":
    check()
