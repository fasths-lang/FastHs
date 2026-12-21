#!/usr/bin/env python3
"""Populate build/kostya on Ubuntu 24.04 WSL without installing system packages."""
import argparse
import os
from pathlib import Path
import resource
import subprocess

from run import ROOT, BUILD, UPSTREAM, EXE, PIN, INPUT, require, sha, version

HERE = Path(__file__).resolve().parent
SYS = BUILD / "sysroot"
LIB = SYS / "usr/lib/x86_64-linux-gnu"
PACKAGES = "ruby3.2 libruby3.2 libssl-dev libeigen3-dev libjq-dev libjq1 libonig5 libyajl-dev libyajl2 libsimdjson-dev libsimdjson19"
SOURCES = {
    "upstream": ("kostya/benchmarks", PIN),
    "aklomp": ("aklomp/base64", "096abd8427f802643a700abd0c578b682d8c64b2"),
    "yyjson": ("ibireme/yyjson", "8b4a38dc994a110abaec8a400615567bd996105f"),
}
REFERENCE = {
    "bf": ("Brain", 256, ["-march=native"]),
    "matmul": ("Matrix", 256, ["-march=native"]),
    "primes": ("Primes", 256, ["-march=native", "--pool=4294967296"]),
    "base64": ("Base64", 1024, ["-march=native", "--pool=134217728"]),
    "json": ("Json", 256, ["--pool=1073741824"]),
    "json-dom": ("JsonDom", 256, ["--pool=8589934592"]),
}

PROGRAMS = dict(REFERENCE, **{
    "bf-runs": ("BrainRuns", 256, ["-march=native"]),
    "matmul-blocked": ("MatrixBlocked", 256, ["-march=native"]),
    "matmul-native": ("MatrixNative", 256, ["-march=native"]),
    "primes-dense": ("PrimesDense", 256, ["-march=native", "--pool=268435456"]),
    "base64-bytes": ("Base64Bytes", 1024, ["-march=native", "--pool=134217728"]),
    "json-fold": ("JsonFold", 256, ["-march=native", "--pool=1073741824"]),
    "json-columns": ("JsonColumns", 256, ["-march=native", "--pool=1073741824"]),
})


def checkout(directory, repo, rev):
    path = BUILD / directory
    if not path.exists():
        subprocess.run(["git", "init", "-q", path], check=True)
        subprocess.run(["git", "-c", "credential.helper=", "fetch", "-q", "--depth=1",
                        f"https://github.com/{repo}.git", rev], cwd=path, check=True)
        subprocess.run(["git", "checkout", "-q", "--detach", rev], cwd=path, check=True)
    require(version("git", "-C", path, "rev-parse", "HEAD") == rev, f"wrong revision in {path}")
    subprocess.run(["git", "-C", path, "diff", "--exit-code", "HEAD"], check=True)


def packages():
    downloads = BUILD / "packages"
    downloads.mkdir(exist_ok=True)
    subprocess.run(["apt-get", "download", *PACKAGES.split()], cwd=downloads, check=True)
    for pkg in downloads.glob("*.deb"):
        subprocess.run(["dpkg-deb", "--extract", pkg, SYS], check=True)


def generate():
    data = BUILD / "input.json"
    if not data.exists():
        # generate_json.rb is unmodified and targets an absolute path.
        dest = Path("/tmp/1.json")
        env = dict(os.environ, LD_LIBRARY_PATH=str(LIB),
                   RUBYLIB=f"{SYS}/usr/lib/ruby/3.2.0:{LIB}/ruby/3.2.0")
        dest.symlink_to(data)
        try:
            subprocess.run([SYS / "usr/bin/ruby3.2", "--disable-gems", "-e",
                            "srand(42); load ARGV.fetch(0)", UPSTREAM / "json/generate_json.rb"],
                           env=env, check=True)
        finally:
            if dest.is_symlink() and dest.readlink() == data:
                dest.unlink()
    require(sha(data) == INPUT, "unexpected generated JSON digest")


def build_fasths(root=ROOT, programs=PROGRAMS):
    resource.setrlimit(resource.RLIMIT_STACK, (resource.RLIM_INFINITY, resource.RLIM_INFINITY))
    exe = root / "build/kostya/bin"
    exe.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ, FASTHS_DIR=str(root), CLANG="clang")
    for target, (module, limit, flags) in programs.items():
        out = exe / (target + "-hs")
        cmd = ["bin/fhs", "-O2", *flags, f"--recursion-limit={limit}", "-ibench/kostya",
               "--json", f"bench/kostya/{module}.hs", "-o", out.relative_to(root)]
        with out.with_suffix(".json").open("w") as proof:
            subprocess.run(cmd, cwd=root, env=env, check=True, stdout=proof)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--offline", action="store_true", help="reuse previously prepared dependencies")
    args = parser.parse_args()
    require("microsoft" in os.uname().release.lower(), "use WSL")
    os.environ["PATH"] = str(Path.home() / ".cargo/bin") + ":/usr/local/bin:/usr/bin:/bin"
    os.environ["GIT_TERMINAL_PROMPT"] = "0"
    EXE.mkdir(parents=True, exist_ok=True)
    if args.offline:
        os.environ["CARGO_NET_OFFLINE"] = "true"
    else:
        packages()
    for key, (repo, rev) in SOURCES.items():
        require(not args.offline or (BUILD / key).exists(), f"missing {key}")
        checkout(key, repo, rev)
    generate()
    subprocess.run(["bash", HERE / "native.sh"], check=True)
    build_fasths()


if __name__ == "__main__":
    main()
