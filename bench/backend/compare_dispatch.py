"""Compare the indexed router to the same FastHs source before indexing."""
import argparse
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "tests/backend"))
from support import build


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--base", required=True, help="baseline revision in this checkout")
    args = parser.parse_args()
    base = subprocess.check_output(
        ["git", "rev-parse", "--verify", "--end-of-options", args.base + "^{commit}"],
        cwd=ROOT, text=True).strip()
    original = subprocess.check_output(
        ["git", "show", base + ":lib/Network/HTTP/Route.hs"], cwd=ROOT, text=True)
    cpu = sorted(os.sched_getaffinity(0))[0]
    with tempfile.TemporaryDirectory() as directory:
        work = Path(directory)
        # Use the identical executable entry point and compiler on both sources.
        # Rename only the imported module so the old version can be compiled
        # without replacing any library files in the checkout.
        (work / "Previous.hs").write_text(
            original.replace("module Network.HTTP.Route", "module Previous"))
        (work / "Dispatch.hs").write_text(
            (HERE / "Dispatch.hs").read_text().replace("Network.HTTP.Route", "Previous"))
        build(work / "Dispatch.hs", work / "before", options=["-i" + directory])
        build(HERE / "Dispatch.hs", work / "indexed")
        samples = {"before": [], "indexed": []}
        for i in range(9):
            for key in (list(samples) if i % 2 else list(reversed(samples))):
                value = subprocess.check_output(["taskset", "-c", str(cpu), work / key], timeout=10)
                samples[key].append(int(value) / 20000)
        print(json.dumps({"base": base, "cpu": cpu, "ns_per_lookup": samples,
                          "speedup": statistics.median(samples["before"]) /
                                     statistics.median(samples["indexed"])}))


if __name__ == "__main__":
    main()
