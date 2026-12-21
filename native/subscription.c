// Bounded RESP2 subscriptions. This connection never executes ordinary commands.
#include <stdint.h>
#include <stdlib.h>
#include <errno.h>
#include <string.h>
#include <sys/socket.h>

typedef int64_t I;
typedef struct {
    int fd, cap, begin, end;
    unsigned char data[];
} Sub;

I fhs_sub_new(I fd, I cap) {
    if (fd < 0 || fd > INT32_MAX || cap < 64 || cap > 16777216) return -EINVAL;
    Sub *s = calloc(1, sizeof *s + cap);
    if (!s) return -ENOMEM;
    s->fd = fd;
    s->cap = cap;
    return (I)s;
}
I fhs_sub_free(I h) {
    free((void *)h);
    return 0;
}

static int sub_number(const unsigned char *p, int end, int *off, int tag, int max) {
    int pos = *off, value = 0;
    if (pos >= end) return -EAGAIN;
    if (p[pos++] != tag) return -EPROTO;
    int start = pos;
    for (; pos < end && p[pos] != '\r'; ++pos) {
        int digit = p[pos] - '0';
        if (digit < 0 || digit > 9 || (pos > start && p[start] == '0')) return -EPROTO;
        if (value > (max - digit) / 10) return -EMSGSIZE;
        value = value * 10 + digit;
    }
    if (pos + 1 >= end) return -EAGAIN;
    if (pos == start || p[pos+1] != '\n') return -EPROTO;
    *off = pos + 2;
    return value;
}
static int sub_parse(Sub *s, unsigned char *dst, I cap) {
    unsigned char *p = s->data + s->begin;
    int end = s->end - s->begin;
    if (end < 4) return -EAGAIN;
    if (memcmp(p, "*3\r\n", 4)) return -EPROTO;
    int off = 4, sizes[3], pos[3], op = 0, count = 0;
    for (int k = 0; k < 3; ++k) {
        if (k == 2 && op != 1) {
            count = sub_number(p, end, &off, ':', 65535);
            if (count < 0) return count;
            sizes[k] = pos[k] = 0;
            break;
        }
        int n = sub_number(p, end, &off, '$', s->cap);
        if (n < 0) return n;
        if (off + n + 2 > s->cap) return -EMSGSIZE;
        if (off + n + 2 > end) return -EAGAIN;
        if (p[off+n] != '\r' || p[off+n+1] != '\n') return -EPROTO;
        if (!k) {
            if (n == 7 && !memcmp(p+off, "message", 7)) op = 1;
            else if (n == 9 && !memcmp(p+off, "subscribe", 9)) op = 2;
            else if (n == 11 && !memcmp(p+off, "unsubscribe", 11)) op = 3;
            else return -EPROTO;
        }
        pos[k] = off;
        sizes[k] = n;
        off += n+2;
    }
    int n = sizes[1], total = 7 + n + sizes[2];
    if (total > cap) return -EMSGSIZE;
    dst[0] = op;
    dst[1] = count >> 8;
    dst[2] = count;
    for (int i = 0; i < 4; ++i) dst[3+i] = n >> (8*i);
    memcpy(dst+7, p+pos[1], n);
    memcpy(dst+7+n, p+pos[2], sizes[2]);
    s->begin += off;
    return total;
}
I fhs_sub_next(I h, I dst, I cap) {
    Sub *s = (Sub *)h;
    if (!s) return -EBADF;
    int result = sub_parse(s, (void *)dst, cap);
    if (result != -EAGAIN) return result;
    if (s->begin) {
        memmove(s->data, s->data+s->begin, s->end-s->begin);
        s->end -= s->begin;
        s->begin = 0;
    }
    if (s->end == s->cap) return -EMSGSIZE;
    ssize_t n = recv(s->fd, s->data + s->end, s->cap - s->end, MSG_DONTWAIT);
    if (n < 0) return errno == EINTR ? -EAGAIN : -errno;
    if (n == 0) return -ECONNRESET;
    s->end += n;
    return sub_parse(s, (void *)dst, cap);
}
