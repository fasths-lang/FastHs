#include <assert.h>
#include <errno.h>
#include <signal.h>
#include <stdint.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <time.h>
#include <unistd.h>

typedef int64_t I;
I fhs_loop_open(I), fhs_loop_close(I), fhs_loop_ctl(I, I, I, I), fhs_loop_next(I, I);
I fhs_loop_fd(I, I), fhs_socket_io(I, I, I, I);
static volatile sig_atomic_t interrupted;
static void tick(int sig) { interrupted = sig; }

int main(void) {
    int a[2], b[2];
    assert(socketpair(AF_UNIX, SOCK_STREAM, 0, a) == 0);
    assert(socketpair(AF_UNIX, SOCK_STREAM, 0, b) == 0);
    for (int i = 0; i < 300; ++i) {
        I l = fhs_loop_open(2);
        assert(l > 0 && fhs_loop_ctl(l, -1, 1, 1) == -EINVAL);
        I x = fhs_loop_ctl(l, a[0], 1, 1), y = fhs_loop_ctl(l, b[0], 1, 1);
        assert(x > 0 && y > 0 && fhs_loop_ctl(l, b[1], 1, 1) == -ENOSPC);
        assert(fhs_loop_next(l, 0) == 0);
        assert(write(a[1], "a", 1) == 1 && write(b[1], "b", 1) == 1);
        I ready = fhs_loop_next(l, 5) >> 3;
        assert(ready == x || ready == y);
        I old = ready == x ? y : x;
        int fd = fhs_loop_fd(l, old);
        assert(fhs_loop_ctl(l, old, 0, 0) == 0);
        I num = fhs_loop_ctl(l, fd, 2, 1);
        assert(num > 0 && num != old && fhs_loop_ctl(l, old, 1, 0) == -ESTALE);
        char ch;
        assert(read(a[0], &ch, 1) == 1 && read(b[0], &ch, 1) == 1);
        assert(fhs_loop_next(l, 10) == (num << 3 | 2));
        assert(fhs_loop_ctl(l, num, 1, 0) == 0);
        assert(fhs_loop_close(l) == 0);
    }
    I l = fhs_loop_open(1);
    signal(SIGALRM, tick);
    ualarm(5000, 0);
    assert(fhs_loop_next(l, 25) == 0 && interrupted == SIGALRM);
    char bytes[524288] = {0};
    assert(fhs_socket_io(a[1], 0, (I)bytes, sizeof bytes) == -EAGAIN);
    int size = 4096;
    assert(setsockopt(a[0], SOL_SOCKET, SO_SNDBUF, &size, sizeof size) == 0);
    I n = fhs_socket_io(a[0], 1, (I)bytes, sizeof bytes);
    assert(n > 0 && n < (I)sizeof bytes);
    assert(fhs_socket_io(a[1], 0, (I)bytes, sizeof bytes) == n);
    I k = fhs_loop_ctl(l, a[1], 1, 1);
    close(a[0]);
    I event = fhs_loop_next(l, 25);
    assert((event >> 3) == k && (event & 4));
    assert(fhs_socket_io(a[1], 0, (I)bytes, sizeof bytes) == 0);
    assert(fhs_loop_close(l) == 0);
    close(a[1]);
    close(b[0]);
    close(b[1]);
}
