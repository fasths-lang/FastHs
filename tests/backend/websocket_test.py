import socket
from contextlib import ExitStack
from websockets.sync.client import connect
from reactor import clients, launch
from support import HERE, Path, build, tempfile


def test():
    with tempfile.TemporaryDirectory() as tmp:
        exe = Path(tmp) / "server"
        for level in ("-O0", "-O2"):
            build(HERE / "WebTest.hs", exe, ["linux.c", "websocket.c"], ["-l:libcrypto.so.3"], level)
            for n in (1, 3):
                with ExitStack() as stack:
                    client, peer = clients(stack, n)
                    if n == 3:
                        peer[1].setsockopt(socket.SOL_SOCKET, socket.SO_SNDBUF, 4096)
                        client[1].setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
                        client[1].sendall(b"GET /updates HTTP/1.1\r\nHost: localhost\r\n"
                                          b"Upgrade: websocket\r\nConnection: Upgrade\r\n"
                                          b"Sec-WebSocket-Version: 13\r\n"
                                          b"Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n")
                        client[2].sendall(b"GET /health HTTP/1.1\r\nHost: localhost\r\n\r\n")
                    with launch(exe, peer) as p:
                        try:
                            with connect("ws://127.0.0.1/updates", sock=client[0], proxy=None,
                                         open_timeout=2, close_timeout=2, compression=None) as ws:
                                if n == 3:
                                    response = b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"
                                    with client[2].makefile("rb") as f:
                                        assert f.read(len(response)) == response
                                ws.send(["refresh", "世界"])
                                assert ws.recv(2) == "refresh世界"
                                assert ws.ping(b"test").wait(2)
                                data = bytes(range(256)) * 8
                                ws.send(data)
                                assert ws.recv(2) == data
                            assert p.wait(timeout=3) == 0
                        finally:
                            if p.poll() is None:
                                p.kill()
            print(level, "WebSocket loopback OK", flush=True)


if __name__ == "__main__":
    test()
