import resource
import socket
from contextlib import ExitStack
from support import HERE, ROOT, Path, build, check, subprocess, tempfile


def clients(stack, count):
    bind = stack.enter_context(socket.socket())
    bind.bind(("127.0.0.1", 0))
    bind.listen(count)
    conn, peers = [], []
    for _ in range(count):
        client = stack.enter_context(socket.create_connection(bind.getsockname(), timeout=3))
        conn.append(client)
        peers.append(stack.enter_context(bind.accept()[0]))
    return conn, peers


def launch(exe, peers):
    fds = [p.fileno() for p in peers]
    child = subprocess.Popen([exe, *map(str, fds)], pass_fds=fds)
    for p in peers:
        p.close()
    return child


def test():
    check("Reactor", ["reactor.c"])
    with tempfile.TemporaryDirectory() as tmp, ExitStack() as stack:
        exe = Path(tmp) / "echo"
        subprocess.run(["clang", "-Wall", "-Wextra", "-Werror", "-O2", HERE / "reactor.c",
                        ROOT / "native/reactor.c", ROOT / "native/linux.c", "-o", exe], check=True)
        def cap():
            resource.setrlimit(resource.RLIMIT_NOFILE, (48, 48))
        subprocess.run([exe], check=True, preexec_fn=cap, timeout=5)
        for level in ("-O0", "-O2"):
            build(ROOT / "examples/backend/Echo.hs", exe, ["reactor.c", "linux.c"], level=level)
            c, peers = clients(stack, 6)
            with launch(exe, peers) as child:
                try:
                    c[1].sendall(b"x" * 4096)
                    for i in range(100):
                        for s in c[2:]:
                            s.sendall(bytes([i]))
                            assert s.recv(1) == bytes([i])
                    with c[1].makefile("rb") as stream:
                        assert stream.read(4096) == b"x" * 4096
                    for s in c:
                        s.close()
                    assert child.wait(timeout=3) == 0
                finally:
                    if child.poll() is None:
                        child.kill()


if __name__ == "__main__":
    test()
