// Linux WebSocket v13 framing. Storage is fixed at creation. The caller
// validates text, close codes, deadlines and the HTTP switch in FastHs.
#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>

typedef int64_t I;
// libcrypto's one-shot digest is used only for the RFC 6455 handshake.
extern unsigned char *SHA1(const unsigned char *, size_t, unsigned char *);
I fhs_ws_digest(I key, I len, I dst, I cap) {
    if (len != 60 || cap != 20) return -EINVAL;
    return SHA1((void *)key, 60, (void *)dst) ? 20 : -EIO;
}

typedef struct {
    size_t frame, message, tx, begin, end, have, head, used;
    int fragment, closing, received, failed;
    unsigned char *in, *data, *out;
} WS;
I fhs_ws_new(I frame, I message, I tx) {
    if (frame < 125 || message < frame || message > 16777215 || tx < 127 || tx > 16777216)
        return -EINVAL;
    WS *s = calloc(1, sizeof *s + frame + 14 + message + tx);
    if (!s) return -ENOMEM;
    s->frame = frame;
    s->message = message;
    s->tx = tx;
    s->in = (unsigned char *)(s + 1);
    s->data = s->in + frame + 14;
    s->out = s->data + message;
    return (I)s;
}
I fhs_ws_free(I h) {
    free((void *)h);
    return 0;
}
I fhs_ws_feed(I h, I src, I len) {
    WS *s = (WS *)h;
    if (!s || s->received || s->failed) return -EPIPE;
    size_t cap = s->frame + 14;
    if (len < 0 || (size_t)len > cap - (s->end - s->begin)) return -ENOBUFS;
    if (s->end + len > cap) {
        memmove(s->in, s->in + s->begin, s->end - s->begin);
        s->end -= s->begin;
        s->begin = 0;
    }
    memcpy(s->in + s->end, (void *)src, len);
    s->end += len;
    return 0;
}

static I ws_fail(WS *s, I e) {
    s->failed = 1;
    return -e;
}

// Return one message or control frame with an opcode prefix. A partial
// fragment consumes input but yields EINPROGRESS to bound each dispatch.
I fhs_ws_read(I h, I dst, I cap) {
    WS *s = (WS *)h;
    if (!s || s->received || s->failed) return -EPIPE;
    size_t avail = s->end - s->begin;
    if (avail < 2) return -EAGAIN;
    unsigned char *p = s->in + s->begin;
    int fin = p[0] & 128, op = p[0] & 15;
    if ((p[0] & 112) || !(p[1] & 128) || (op > 2 && op < 8) || op > 10)
        return ws_fail(s, EPROTO);
    size_t n = p[1] & 127, hdr = 2;
    if (op >= 8 && (!fin || n > 125 || (op == 8 && n == 1))) return ws_fail(s, EPROTO);
    if (n >= 126) {
        hdr += n == 126 ? 2 : 8;
        if (avail < hdr) return -EAGAIN;
        if (hdr == 10 && (p[2] & 128)) return ws_fail(s, EPROTO);
        n = 0;
        for (size_t i = 2; i < hdr; i++) n = (n << 8) | p[i];
        if (n < 126 || (hdr == 10 && n <= 65535)) return ws_fail(s, EPROTO);
    }
    if (op < 8 && ((op == 0) != (s->fragment != 0))) return ws_fail(s, EPROTO);
    if (n > s->frame || (op < 8 && n > s->message - s->have)) return ws_fail(s, EMSGSIZE);
    if (avail < hdr + 4 + n) return -EAGAIN;
    size_t prefix = op < 8 ? s->have : 0;
    if (fin && (cap <= 0 || (size_t)cap <= n + prefix)) return -ENOBUFS;
    unsigned char *out = (unsigned char *)dst, *mask = p + hdr;
    unsigned char *target = fin ? out + 1 : s->data;
    if (fin && prefix) memcpy(target, s->data, prefix);
    for (size_t i = 0; i < n; i++) target[prefix+i] = mask[4+i] ^ mask[i & 3];
    s->begin += hdr + 4 + n;
    if (!fin) {
        if (op) s->fragment = op;
        s->have += n;
        return -EINPROGRESS;
    }
    out[0] = op ? op : s->fragment;
    if (op < 8) s->fragment = s->have = 0;
    if (op == 8) s->received = 1;
    return n + prefix + 1;
}

static void ws_append(WS *s, const unsigned char *p, size_t n) {
    size_t tail = (s->head + s->used) % s->tx;
    size_t part = n < s->tx - tail ? n : s->tx - tail;
    memcpy(s->out + tail, p, part);
    memcpy(s->out, p + part, n - part);
    s->used += n;
}
I fhs_ws_queue(I h, I op, I src, I len) {
    WS *s = (WS *)h;
    if (!s || s->closing || ((s->received || s->failed) && op != 8)) return -EPIPE;
    if (len < 0 || (size_t)len > s->frame || (op >= 8 && len > 125)) return -EMSGSIZE;
    if (op != 1 && op != 2 && op != 8 && op != 9 && op != 10) return -EINVAL;
    unsigned char hdr[10] = {128 | op, 0};
    size_t count = len < 126 ? 2 : len <= 65535 ? 4 : 10;
    if (count + len > s->tx - s->used) return -ENOBUFS;
    hdr[1] = count == 2 ? len : count == 4 ? 126 : 127;
    for (size_t i = 2; i < count; ++i) hdr[i] = len >> (8 * (count - i - 1));
    ws_append(s, hdr, count);
    ws_append(s, (void *)src, len);
    if (op == 8) s->closing = 1;
    return 0;
}

I fhs_ws_flush(I h, I fd) {
    WS *s = (WS *)h;
    if (!s || fd < 0 || fd > INT32_MAX) return -EBADF;
    if (!s->used) return 0;
    size_t n = s->tx - s->head;
    if (s->used < n) n = s->used;
    ssize_t sent = send(fd, s->out + s->head, n, MSG_DONTWAIT | MSG_NOSIGNAL);
    if (sent < 0) return -errno;
    if (!sent) return -EPIPE;
    s->used -= sent;
    s->head = (s->head + sent) % s->tx;
    return s->used;
}
