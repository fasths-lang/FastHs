from support import HERE, Path, build, service, subprocess, tempfile
import socket


def test():
    with tempfile.TemporaryDirectory() as directory:
        tmp = Path(directory)
        exe = tmp / "subscription"
        with socket.socket() as reserve:
            reserve.bind(("127.0.0.1", 0))
            port = str(reserve.getsockname()[1])
        path = tmp / "private.sock"
        with service(["redis-server", "--bind", "127.0.0.1", "--port", port, "--unixsocket", path,
                      "--save", "", "--appendonly", "no"], tmp, path.exists):
            for level in ("-O0", "-O2"):
                build(HERE / "SubscriptionTest.hs", exe, ["subscription.c", "linux.c", "redis.c"],
                      ["-lhiredis"], level)
                subprocess.run([exe, port], check=True, timeout=6)
                with socket.socket() as peer:
                    peer.bind(("127.0.0.1", 0))
                    peer.listen()
                    peer.settimeout(3)
                    subscribe = b"*3\r\n$9\r\nSUBSCRIBE\r\n$1\r\na\r\n$1\r\nb\r\n"
                    ack = (b"*3\r\n$9\r\nsubscribe\r\n$1\r\na\r\n:1\r\n"
                           b"*3\r\n$9\r\nsubscribe\r\n$1\r\nb\r\n:2\r\n")
                    with subprocess.Popen([exe, str(peer.getsockname()[1]), "disconnect"]) as child:
                        try:
                            for send_message in (False, True):
                                with peer.accept()[0] as sock:
                                    sock.settimeout(3)
                                    with sock.makefile("rb") as f:
                                        assert f.read(len(subscribe)) == subscribe
                                    sock.sendall(ack)
                                    if send_message:
                                        sock.sendall(b"*3\r\n$7\r\nmessage\r\n$1\r\nb\r\n$5\r\nfresh\r\n")
                                        assert child.wait(timeout=3) == 0
                        finally:
                            if child.poll() is None:
                                child.kill()
                    with subprocess.Popen([exe, str(peer.getsockname()[1]), "binary"]) as child:
                        try:
                            with peer.accept()[0] as sock:
                                sock.settimeout(3)
                                with sock.makefile("rb") as f:
                                    assert f.read(len(subscribe)) == subscribe
                                for chunk in (b"*3\r\n$7\r\nmessage\r\n$1\r\na\r\n$2\r\n",
                                              b"\x00\xff\r\n*3\r\n$-1\r\n"):
                                    sock.sendall(chunk)
                                assert child.wait(timeout=3) == 0
                        finally:
                            if child.poll() is None:
                                child.kill()
                print(level, "private Redis Pub/Sub OK", flush=True)


if __name__ == "__main__":
    test()
