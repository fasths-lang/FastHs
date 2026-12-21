#include <cerrno>
#include <cstdlib>
#include <sys/epoll.h>
#include <sys/socket.h>
#include <unistd.h>

static int serve(int fd, int flags) {
    unsigned char byte;
    auto n = recv(fd, &byte, 1, flags);
    if (n == 0) return 0;
    if (n == -1 && errno == EAGAIN) return 1;
    return n == 1 && send(fd, &byte, 1, flags | MSG_NOSIGNAL) == 1 ? 1 : -1;
}

int main(int argc, char** argv) {
    int active = argc - 1;
#ifdef SERIAL
    // Blocking round robin. An inactive peer will stall everyone behind it.
    while (active > 0) {
        for (int i = 1; i < argc; ++i) {
            if (!argv[i]) continue;
            int fd = atoi(argv[i]);
            int result = serve(fd, 0);
            if (result < 0) return 1;
            if (result == 0) {
                close(fd);
                argv[i] = nullptr;
                --active;
            }
        }
    }
#else
    int ep = epoll_create1(EPOLL_CLOEXEC);
    if (ep < 0) return 1;
    for (int i = 1; i < argc; ++i) {
        epoll_event ev{};
        ev.data.fd = atoi(argv[i]);
        ev.events = EPOLLIN | EPOLLRDHUP;
        if (epoll_ctl(ep, EPOLL_CTL_ADD, ev.data.fd, &ev)) return 2;
    }
    epoll_event batch[128];
    while (active > 0) {
        int n = epoll_wait(ep, batch, 128, 5000);
        if (n <= 0) return 3;
        for (int i = 0; i < n; ++i) {
            int fd = batch[i].data.fd;
            int result = serve(fd, MSG_DONTWAIT);
            if (result < 0) return 4;
            if (result == 0) {
                close(fd);
                --active;
            }
        }
    }
    close(ep);
#endif
}
