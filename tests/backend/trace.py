import socket
from support import HERE, Path, build, json, subprocess, tempfile


def test():
    with tempfile.TemporaryDirectory() as tmp:
        exe = Path(tmp) / "trace"
        for level in ("-O0", "-O2"):
            build(HERE / "TraceTest.hs", exe, ["worker.c"], ["-lpthread"], level)
            closed, endpoint = socket.socketpair(type=socket.SOCK_DGRAM)
            endpoint.close()
            with closed:
                fd = closed.fileno()
                subprocess.run([exe, str(fd), "down"], pass_fds=[fd], timeout=3, check=True)
            sender, reader = socket.socketpair(type=socket.SOCK_DGRAM)
            with sender, reader:
                reader.settimeout(1)
                fd = sender.fileno()
                subprocess.run([exe, str(fd)], pass_fds=[fd], timeout=3, check=True)
                def read():
                    data = reader.recv(512)
                    assert b"Authorization" not in data
                    return json.loads(data)["resourceSpans"][0]["scopeSpans"][0]["spans"][0]
                a, b = read(), read()
                assert a["parentSpanId"] == "1234567812345678" and a["endTimeUnixNano"] == "1007"
                assert a["traceId"] != b["traceId"] and "parentSpanId" not in b
                assert a["name"] == "db.query" and b["name"] == "db.commit"
                assert b["events"][0]["name"] == "rejected"
            print(level, "OTLP and exporter failures OK")


if __name__ == "__main__":
    test()
