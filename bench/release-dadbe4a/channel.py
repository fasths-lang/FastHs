"""Keep all run times plus message latency quantiles. Raw ns stored locally."""
from hashlib import sha256
from itertools import product
import argparse
import json
import os
from pathlib import Path
import random
import struct
import subprocess as sp

from measure import ROOT, HERE, SEEDS, digest, check


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    os.sched_setaffinity(0, {2, 3})
    exe = ROOT/"build/channel-probe"
    sp.run(["clang", "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror", "-pthread",
            HERE/"channel.c", ROOT/"rt/parallel.o", "-o", exe], check=True)
    rows = []
    proc = sp.Popen([exe], stdin=sp.PIPE, stdout=sp.PIPE)
    with (ROOT/"build/channel-message-ns.bin").open("wb") as raw:
        for seed in SEEDS:
            rng = random.Random(seed)
            for block in range(-2, 15):
                offset = rng.randrange(10)
                order = list(product([0, 1], [-1, offset]))
                rng.shuffle(order)
                for impl, index in order:
                    proc.stdin.write(f"{impl} {index}\n".encode())
                    proc.stdin.flush()
                    ns, result = struct.unpack("<QQ", proc.stdout.read(16))
                    check(result == 499999500000 and ns > 0, "channel checksum or duration")
                    record = dict(seed=seed, block=block, tool=["FastHs", "C11"][impl],
                                  offset=index, ns=ns, checksum=result)
                    if index != -1:
                        data = proc.stdout.read(800000)
                        times = sorted(struct.unpack("<100000Q", data))
                        check(0 < times[0] <= times[-1] <= ns, "nonphysical timestamp")
                        record.update(messages=100000, p50=times[49999], p99=times[98999],
                                      p999=times[99899], peak=times[-1],
                                      sha256=sha256(data).hexdigest())
                        if block >= 0:
                            raw.write(data)
                    if block >= 0:
                        rows.append(record)
    proc.stdin.close()
    check(proc.wait(timeout=5) == 0, "channel driver exit")
    args.out.write_text(json.dumps(dict(driver=digest(exe), runtime=digest(ROOT/"rt/parallel.o"),
                                        rows=rows), indent=2)+"\n")


if __name__ == "__main__":
    main()
