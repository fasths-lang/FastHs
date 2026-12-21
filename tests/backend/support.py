"""Local-only FastHs builds. All linked system adapters must carry stack evidence."""
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
HERE = ROOT / "tests/backend"
sys.path.insert(0, str(ROOT / "tests/native"))
from run import PGROOT, postgres_path, service

def build(source, exe, adapters=(), flags=(), level="-O2", more=(), options=()):
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    inc = PGROOT / "include/postgresql"
    if not Path("/usr/include/postgresql/libpq-fe.h").is_file() and inc.is_dir():
        env["C_INCLUDE_PATH"] = str(inc) + os.pathsep + env.get("C_INCLUDE_PATH", "")
    files = [ROOT / "native" / name for name in adapters]
    for f in files:
        subprocess.run([env.get("CLANG", "clang"), "-Wall", "-Wextra", "-Werror",
                        "-fsyntax-only", f], env=env, check=True)
    args = [ROOT / "bin/fhs", level, "--json", *options, "-i" + str(HERE), source,
            *more, *files, *flags, "-o", exe]
    p = subprocess.run(args, cwd=ROOT, env=env, stdout=subprocess.PIPE, text=True, timeout=180)
    if p.returncode:
        raise RuntimeError(json.loads(p.stdout).get("reason", p.stdout[:500]) if p.stdout else p.returncode)
    report = json.loads(p.stdout)
    proof = report["native_stack"]
    assert report["binary_written"] and proof["status"] == "proven"
    assert proof["candidate_sha256"] == hashlib.sha256(Path(exe).read_bytes()).hexdigest()
    assert proof.get("adapters", {}) == {f.name: hashlib.sha256(f.read_bytes()).hexdigest()
                                         for f in files}


def check(name, *args, **kwargs):
    with tempfile.TemporaryDirectory(prefix="fhs-service-") as tmp:
        exe = Path(tmp) / name
        for level in ("-O0", "-O2"):
            build(HERE / (name + ".hs"), exe, *args, level=level, **kwargs)
            subprocess.run([exe], cwd=tmp, timeout=20, check=True)
            print(level, name, "OK", flush=True)
