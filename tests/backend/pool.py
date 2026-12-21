import json
import socket
from support import HERE, Path, build, postgres_path, service, subprocess, tempfile


def request_trace(exe, info, level):
    build(HERE / "RequestTrace.hs", exe, ["postgres.c", "worker.c"],
          ["-l:libpq.so.5", "-lpthread"], level)
    sender, reader = socket.socketpair(type=socket.SOCK_DGRAM)
    with sender, reader:
        fd = sender.fileno()
        reader.settimeout(2)
        subprocess.run([exe, info, str(fd)], pass_fds=[fd], timeout=10, check=True)
        received = {"a": [], "b": []}
        for _ in range(8):
            raw = reader.recv(1024)
            for forbidden in (b"Authorization", b"private-value", b"select", b"host=", b"tester"):
                assert forbidden not in raw
            event = json.loads(raw)["resourceSpans"][0]["scopeSpans"][0]["spans"][0]
            key = event["traceId"][0]
            assert event["traceId"] == key * 32 and event["parentSpanId"] == key * 16
            assert int(event["endTimeUnixNano"]) >= int(event["startTimeUnixNano"])
            received[key].append(event["name"])
        for stages in received.values():
            assert stages == ["task.dispatch", "db.acquire", "db.query", "db.commit"]


def test():
    pg = postgres_path()
    with tempfile.TemporaryDirectory(prefix="fhs-pool-") as directory:
        tmp = Path(directory)
        data = tmp / "pg"
        exe = tmp / "test"
        subprocess.run([pg / "initdb", "-D", data, "-U", "tester", "--auth-local=trust",
                        "--auth-host=reject", "--no-locale", "--no-sync"], check=True,
                       cwd=tmp, stdout=subprocess.DEVNULL)
        with service([pg / "postgres", "-D", data, "-h", "", "-k", tmp, "-p", "5432"], tmp,
                     lambda: (tmp / ".s.PGSQL.5432").exists()):
            for i, level in enumerate(("-O0", "-O2")):
                build(HERE / "PoolTest.hs", exe, ["postgres.c", "reactor.c"], ["-l:libpq.so.5"], level)
                db = "template1" if i else "postgres"
                info = f"host={tmp} port=5432 user=tester dbname={db} connect_timeout=2"
                subprocess.run([exe, info], cwd=tmp, check=True, timeout=20)
                request_trace(exe, info, level)
                print(level, "private PostgreSQL pool and two request traces OK", flush=True)


if __name__ == "__main__":
    test()
