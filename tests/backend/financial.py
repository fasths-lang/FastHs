from decimal import Decimal, localcontext, ROUND_HALF_EVEN
import random

from support import HERE, ROOT, Path, build, subprocess, sys, tempfile
sys.path.insert(0, str(ROOT / "tools/backend"))
from timezone_table import table


def test():
    with tempfile.TemporaryDirectory() as d:
        path = Path(d)
        zones = ("module Zones where\nimport Data.Time.Zoned\nny = " + table("America/New_York", 2024, 2027)
                 + "\nsh = " + table("Asia/Shanghai", 2024, 2027) + "\n")
        (path / "Zones.hs").write_text(zones)
        exe = path / "financial"
        rng = random.Random(124)
        with localcontext() as ctx:
            ctx.prec = 100
            values = ["0", "-1.125", "-1.135", "1.125", "1.135", "9"*36+".995", "9"*58,
                      "0.000000000000000001", "999999999999999999999999.999999"]
            values += [str(rng.randint(-10**24, 10**24)) + "." + str(rng.randrange(10**18)).zfill(18)
                       for _ in range(300)]
            want = []
            for s in values:
                dec = Decimal(s).quantize(Decimal(".01"), rounding=ROUND_HALF_EVEN)
                want.append("overflow" if abs(dec) >= 10**36 else format(dec, "f"))
        values += ["3.", "1e4", "-", "123.1234567890123456789"]
        want += ["invalid"] * 4
        for level in ("-O0", "-O2"):
            build(HERE / "Financial.hs", exe, level=level, options=["-i"+d, "--recursion-limit=1024"])
            out = subprocess.check_output([exe, *values], timeout=12, text=True).splitlines()
            assert out == want, [(i, j, k) for i, j, k in zip(values, out, want) if j != k][:3]
            print(level, "zone transitions and", len(values), "decimal checks OK")


if __name__ == "__main__":
    test()
