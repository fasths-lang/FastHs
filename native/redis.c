// Bound both the connect and command IO timeouts. Never retry mutations.
#include <errno.h>
#include <hiredis/hiredis.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef int64_t I;
I fhs_redis_connect(const char *host, I port, I ms) {
    if (ms <= 0 || ms > INT32_MAX || port < 0 || port > 65535)
        return -EINVAL;
    struct timeval timeout = {ms / 1000, (ms % 1000) * 1000};
    redisContext *c = port ? redisConnectWithTimeout(host, port, timeout)
                           : redisConnectUnixWithTimeout(host, timeout);
    if (!c)
        return -ENOMEM;
    if (c->err || redisSetTimeout(c, timeout) != REDIS_OK) {
        redisFree(c);
        return -ECONNREFUSED;
    }
    return (I)c;
}
// Private frame format: one RESP tag, one little-endian 64-bit word
// (length, integer, or child count), then payload or child frames.
// An iterative pre-order walk bounds our own stack independently of input.
static I encode_reply(const redisReply *r, unsigned char *dst, I cap) {
    struct {
        const redisReply *array;
        size_t next;
    } path[64];
    size_t depth = 0;
    I used = 0;
    for (;;) {
        if (cap - used < 9)
            return -EMSGSIZE;
        unsigned char tag;
        uint64_t value = 0;
        size_t len = 0;
        switch (r->type) {
        case REDIS_REPLY_ARRAY:
            tag = '*';
            value = r->elements;
            break;
        case REDIS_REPLY_INTEGER:
            tag = ':';
            value = (uint64_t)r->integer;
            break;
        case REDIS_REPLY_NIL:
            tag = '_';
            break;
        case REDIS_REPLY_STRING:
        case REDIS_REPLY_STATUS:
        case REDIS_REPLY_ERROR:
            tag = r->type == REDIS_REPLY_STRING ? '$' : r->type == REDIS_REPLY_STATUS ? '+' : '-';
            value = len = r->len;
            break;
        default:
            return -EPROTO;
        }
        dst[used++] = tag;
        for (int i = 0; i < 8; ++i)
            dst[used++] = (unsigned char)(value >> (8 * i));
        if (len > (size_t)(cap - used))
            return -EMSGSIZE;
        if (len) {
            memcpy(dst + used, r->str, len);
            used += len;
        }
        if (tag == '*' && value) {
            if (depth == sizeof path / sizeof *path)
                return -EOVERFLOW;
            path[depth].array = r;
            path[depth++].next = 0;
        }
        while (depth && path[depth - 1].next == path[depth - 1].array->elements)
            depth--;
        if (!depth)
            return used;
        r = path[depth - 1].array->element[path[depth - 1].next++];
    }
}

I fhs_redis_command(I h, I n, I args, I addr, I cap, I framed) {
    redisContext *c = (redisContext *)h;
    if (!c)
        return -EBADF;
    if (n < 1 || n > 65535 || cap < 0)
        return -EINVAL;
    const char **argv = (const char **)args;
    const size_t *lengths = (const size_t *)(argv + n);
    redisReply *r = redisCommandArgv(c, n, argv, lengths);
    if (!r)
        return -EIO;
    I rc = -EPROTO;
    if (framed)
        rc = encode_reply(r, (unsigned char *)addr, cap);
    else {
        // Preserve the scalar API's exact output capacity and error codes.
        char num[32];
        const char *s = r->str;
        if (r->type == REDIS_REPLY_NIL)
            rc = -ENODATA;
        else if (r->type == REDIS_REPLY_ERROR)
            rc = -EREMOTEIO;
        else if (r->type == REDIS_REPLY_INTEGER) {
            rc = snprintf(num, sizeof num, "%lld", r->integer);
            s = num;
        } else if (r->type == REDIS_REPLY_STRING || r->type == REDIS_REPLY_STATUS)
            rc = r->len;
        if (rc > cap)
            rc = -EMSGSIZE;
        if (rc > 0)
            memcpy((void *)addr, s, rc);
    }
    freeReplyObject(r);
    return rc;
}
I fhs_redis_close(I h) {
    if (!h)
        return -EBADF;
    redisFree((redisContext *)h);
    return 0;
}
