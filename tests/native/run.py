"""Linux optional adapters. Isolated Unix sockets, temporary DBs, loopback TCP."""
from contextlib import contextmanager
import hashlib
import json
import os
from pathlib import Path
import select
import shutil
import signal
import socket
import subprocess
import tempfile
import threading
import time

ROOT = Path(__file__).resolve().parents[2]
NATIVE = ROOT / "native"
TESTS = ROOT / "tests/native"
PGROOT = ROOT / "build/local-pg/tools/usr"


# Only the adapters exercised by NativeTest. The verifier independently
# checks their paths and bytes against tools/verify/adapters.py.
SYSTEM_ADAPTERS = ("linux.c", "postgres.c", "redis.c", "sqlite.c", "worker.c")


def adapter_sources(directory):
    paths = [directory / name for name in SYSTEM_ADAPTERS]
    for path in paths:
        if not path.is_file():
            raise FileNotFoundError(path)
    return paths


def test_adapter_selection():
    with tempfile.TemporaryDirectory() as tmp:
        directory = Path(tmp)
        for name in SYSTEM_ADAPTERS:
            (directory / name).touch()
        # Different C translation units can legitimately reuse a local name.
        for name in ("deform.c", "rigid.c"):
            (directory / name).write_text("static int mul(int x) { return x * x; }\n")
        assert [p.name for p in adapter_sources(directory)] == list(SYSTEM_ADAPTERS)
        (directory / "worker.c").unlink()
        try:
            adapter_sources(directory)
        except FileNotFoundError as exc:
            assert exc.args == (directory / "worker.c",)
        else:
            raise AssertionError("missing worker adapter accepted")


def postgres_path():
    if os.environ.get("PGBIN"):
        return Path(os.environ["PGBIN"])
    found = shutil.which("initdb")
    if found:
        return Path(found).parent
    for prefix in (Path("/usr"), PGROOT):
        for initdb in sorted(prefix.glob("lib/postgresql/*/bin/initdb"), reverse=True):
            return initdb.parent
    raise RuntimeError("Install PostgreSQL server tools or set PGBIN")


def build(out, level):
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    for include in (Path("/usr/include/postgresql"), PGROOT / "include/postgresql"):
        if (include / "libpq-fe.h").exists():
            env["C_INCLUDE_PATH"] = os.pathsep.join(filter(None, [str(include), env.get("C_INCLUDE_PATH")]))
            break
    compiler = ROOT / "bin/fhs"
    adapters = adapter_sources(NATIVE)
    for c in adapters:
        subprocess.run([env.get("CLANG", "clang"), "-Wall", "-Wextra", "-Werror", "-fsyntax-only", c],
                       env=env, check=True)
    cmd = [compiler, level, "--json", TESTS / "NativeTest.hs", TESTS / "job.c", *adapters,
           "-lhiredis", "-lsqlite3", "-l:libpq.so.5", "-lpthread", "-o", out]
    p = subprocess.run(cmd, cwd=ROOT, text=True, stdout=subprocess.PIPE, env=env, timeout=120)
    result = json.loads(p.stdout)
    if p.returncode:
        raise RuntimeError(result.get("reason", result))
    evidence = result["native_stack"]
    assert evidence["status"] == "proven" and result["binary_written"]
    assert evidence["candidate_sha256"] == hashlib.sha256(out.read_bytes()).hexdigest()
    assert evidence["adapters"] == {c.name: hashlib.sha256(c.read_bytes()).hexdigest() for c in adapters}
    assert any("worker thread" in x for x in evidence["excluded"])


@contextmanager
def service(cmd, directory, ready):
    with (directory / "service.log").open("wb") as log:
        p = subprocess.Popen(cmd, cwd=directory, stdout=log, stderr=log,
                             env={k: v for k, v in os.environ.items() if not k.startswith("PG")})
        try:
            for _ in range(200):
                if p.poll() is not None:
                    break
                if ready():
                    yield
                    return
                time.sleep(0.05)
            raise RuntimeError((directory / "service.log").read_text())
        finally:
            if p.poll() is None:
                p.terminate()
                try:
                    p.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    p.kill()
                    p.wait()


def daemon(exe, tmp, mode, sig):
    ready = tmp / "ready"
    ready.unlink(missing_ok=True)
    proc = subprocess.Popen([exe, mode], cwd=tmp, start_new_session=True)
    try:
        for _ in range(500):
            if ready.exists() or proc.poll() is not None:
                break
            time.sleep(0.01)
        assert ready.exists(), (mode, proc.poll())
        if mode == "supervise":
            # Capture the exact process before killing its parent. A pidfd
            # becomes readable on exit even when PID 1 is slow to reap.
            children = Path(f"/proc/{proc.pid}/task/{proc.pid}/children")
            child, = children.read_text().split()
            fd = os.pidfd_open(int(child))
            try:
                poll = select.poll()
                poll.register(fd, select.POLLIN)
                assert not poll.poll(0)
                proc.kill()
                assert proc.wait(timeout=5) == -signal.SIGKILL
                assert poll.poll(5000), "orphaned supervised worker"
            finally:
                os.close(fd)
        else:
            proc.send_signal(sig)
            assert proc.wait(timeout=5) == 0, mode
    finally:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        proc.wait()


def local(exe, tmp):
    def run(*args):
        proc = subprocess.Popen([exe, *args], cwd=tmp, start_new_session=True,
                                env={k: v for k, v in os.environ.items() if not k.startswith("PG")})
        try:
            if proc.wait(timeout=20):
                raise subprocess.CalledProcessError(proc.returncode, proc.args)
        except BaseException:
            # A producer failure must not leave a reader spinning on an empty ring.
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.wait()
            raise

    run("local", exe)
    assert (tmp / "state").stat().st_mode & 0o777 == 0o700
    assert not (tmp / "state/item").exists()
    daemon(exe, tmp, "watch-term", signal.SIGTERM)
    daemon(exe, tmp, "watch-int", signal.SIGINT)
    daemon(exe, tmp, "supervise", signal.SIGKILL)
    assert subprocess.run([exe, "crash"], cwd=tmp, timeout=10).returncode == 81
    run("restart")
    assert (tmp / "settings").read_bytes() == b"snapshot"
    log = tmp / "journal"
    original = log.read_bytes()
    # Every possible short final header/body, including a complete header.
    for size in range(30, len(original)):
        log.write_bytes(original[:size])
        run("repair")
        assert log.read_bytes()[:29] == original[:29]
    for offset in (0, 8, 12, 16, 20, 24, len(original)-1):
        damaged = bytearray(original)
        damaged[offset] ^= 1
        log.write_bytes(damaged)
        run("corrupt")
        assert log.read_bytes() == damaged

    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        sock.listen()
        sock.settimeout(10)

        def echo():
            with sock.accept()[0] as conn:
                conn.settimeout(5)
                assert conn.recv(4, socket.MSG_WAITALL) == b"PING"
                conn.sendall(b"PONG")

        t = threading.Thread(target=echo, daemon=True)
        t.start()
        run("socket", str(sock.getsockname()[1]))
        t.join(timeout=5)
        assert not t.is_alive()

    path = tmp / "redis.sock"
    with service(["redis-server", "--port", "0", "--unixsocket", path,
                  "--save", "", "--appendonly", "no"], tmp, path.exists):
        run("redis", path)

    pg = postgres_path()
    data = tmp / "pg"
    subprocess.run([pg / "initdb", "-D", data, "-U", "tester", "--auth-local=trust",
                    "--auth-host=reject", "--no-locale", "--no-sync"], check=True, cwd=tmp,
                   stdout=subprocess.DEVNULL)
    def ready():
        return (tmp / ".s.PGSQL.5432").exists() and subprocess.run(
            [shutil.which("pg_isready") or pg / "pg_isready", "-q", "-h", tmp, "-p", "5432", "-U", "tester",
             "-d", "postgres"], cwd=tmp).returncode == 0

    with service([pg / "postgres", "-D", data, "-h", "", "-k", tmp, "-p", "5432"], tmp, ready):
        run("pg", f"host={tmp} port=5432 user=tester dbname=postgres connect_timeout=3 "
                  "options='-c statement_timeout=5000'")


if __name__ == "__main__":
    test_adapter_selection()
    for level in ("-O0", "-O2"):
        with tempfile.TemporaryDirectory(prefix="fhs-native-") as tmp:
            exe = Path(tmp) / "native-test"
            cache = Path(tmp) / "cache-test"
            subprocess.run([os.environ.get("CLANG", "clang"), level, "-Wall", "-Wextra", "-Werror",
                            TESTS / "sqlite_cache.c", NATIVE / "sqlite.c", "-lsqlite3",
                            "-Wl,--wrap=sqlite3_prepare_v2", "-o", cache], check=True)
            subprocess.run([cache], cwd=tmp, check=True, timeout=10)
            build(exe, level)
            local(exe, Path(tmp))
            print(level, "Linux, worker, log, IPC, TCP, SQLite, Redis, PostgreSQL OK")
