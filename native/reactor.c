// Single owner except for wake. The caller owns every registered descriptor.
#include <errno.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/epoll.h>
#include <sys/eventfd.h>
#include <time.h>
#include <unistd.h>

typedef int64_t I;
enum { slot_bits = 20, slot_mask = (1 << slot_bits) - 1, batch = 128 };
typedef struct {
    I token;
    int fd, next, mask;
} Slot;
typedef struct {
    int ep, bell, capacity, head, pos, len;
    I serial;
    struct epoll_event events[batch];
    Slot slots[];
} Loop;

I fhs_loop_open(I n) {
    if (n <= 0 || n > slot_mask + 1) return -EINVAL;
    Loop *l = calloc(1, sizeof *l + n * sizeof(Slot));
    if (!l) return -ENOMEM;
    l->capacity = n;
    for (int i = 0; i < n; i++) l->slots[i].next = i + 1;
    l->ep = epoll_create1(EPOLL_CLOEXEC);
    l->bell = -1;
    if (l->ep < 0) goto fail;
    l->bell = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (l->bell < 0) goto fail;
    struct epoll_event e = {.events = EPOLLIN, .data.u64 = 0};
    if (epoll_ctl(l->ep, EPOLL_CTL_ADD, l->bell, &e) == 0) return (I)l;
fail: {
        int error = errno;
        if (l->bell >= 0) close(l->bell);
        if (l->ep >= 0) close(l->ep);
        free(l);
        return -error;
    }
}

static Slot *loop_slot(Loop *l, I token) {
    int i = token & slot_mask;
    if (token <= 0 || i >= l->capacity || l->slots[i].token != token) return NULL;
    return &l->slots[i];
}

// ADD takes an fd. MOD and DEL take a generation-tagged registration.
I fhs_loop_ctl(I h, I key, I mask, I add) {
    Loop *l = (Loop *)h;
    if (!l) return -EBADF;
    if (mask < 0 || mask > 3 || (add && (!mask || key < 0 || key > INT_MAX))) return -EINVAL;
    if (add && l->head == l->capacity) return -ENOSPC;
    if (add && l->serial == (INT64_MAX >> (slot_bits + 3))) return -EOVERFLOW;
    Slot *s = add ? l->slots + l->head : loop_slot(l, key);
    if (!s) return -ESTALE;
    I token = add ? ((l->serial + 1) << slot_bits) | l->head : key;
    int fd = add ? key : s->fd;
    struct epoll_event e = {.data.u64 = token, .events = EPOLLRDHUP |
        ((mask & 1) ? EPOLLIN : 0) | ((mask & 2) ? EPOLLOUT : 0)};
    int op = add ? EPOLL_CTL_ADD : (mask ? EPOLL_CTL_MOD : EPOLL_CTL_DEL);
    if (epoll_ctl(l->ep, op, fd, &e)) return -errno;
    if (add) {
        l->head = s->next;
        s->fd = fd;
        s->token = token;
        l->serial++;
    } else if (!mask) {
        s->token = 0;
        s->next = l->head;
        l->head = token & slot_mask;
    }
    s->mask = mask;
    return add ? token : 0;
}

I fhs_loop_fd(I h, I token) {
    if (!h) return -EBADF;
    Slot *s = loop_slot((Loop *)h, token);
    return s ? s->fd : -ESTALE;
}

I fhs_loop_wake(I h) {
    Loop *l = (Loop *)h;
    if (!l) return -EBADF;
    uint64_t one = 1;
    while (write(l->bell, &one, sizeof one) < 0) {
        if (errno != EINTR) return errno == EAGAIN ? 0 : -errno;
    }
    return 0;
}

static I loop_ns(void) {
    struct timespec t;
    if (clock_gettime(CLOCK_MONOTONIC, &t)) return -errno;
    return (I)t.tv_sec * 1000000000 + t.tv_nsec;
}

// One event per call, round-robin across kernel batches. Zero means timeout.
I fhs_loop_next(I h, I ms) {
    Loop *l = (Loop *)h;
    if (!l) return -EBADF;
    if (ms < 0 || ms > INT_MAX) return -EINVAL;
    I end = 0;
    for (;;) {
        while (l->pos < l->len) {
            struct epoll_event e = l->events[l->pos++];
            I token = e.data.u64;
            if (!token) {
                uint64_t n;
                if (read(l->bell, &n, sizeof n) < 0 && errno != EAGAIN) return -errno;
                return 1;
            }
            Slot *s = loop_slot(l, token);
            if (!s) continue;
            int ready = ((e.events & EPOLLIN) ? 1 : 0) | ((e.events & EPOLLOUT) ? 2 : 0);
            ready &= s->mask;
            if (e.events & (EPOLLRDHUP | EPOLLERR | EPOLLHUP)) ready |= 4;
            if (ready) return (token << 3) | ready;
        }
        if (ms) {
            I now = loop_ns();
            if (now < 0) return now;
            if (!end) end = now + ms * 1000000;
            if (now >= end) return 0;
            ms = (end - now + 999999) / 1000000;
        }
        int n = epoll_wait(l->ep, l->events, batch, ms);
        if (n < 0 && errno == EINTR && ms) continue;
        if (n <= 0) return n ? -errno : 0;
        l->len = n;
        l->pos = 0;
    }
}

I fhs_loop_close(I h) {
    Loop *l = (Loop *)h;
    if (!l) return -EBADF;
    int err = close(l->bell) ? -errno : 0;
    if (close(l->ep) && !err) err = -errno;
    free(l);
    return err;
}
