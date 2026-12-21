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
I fhs_redis_command(I h, I n, I args, I addr, I cap) {
    redisContext *c = (redisContext *)h;
    if (!c)
        return -EBADF;
    if (n < 1 || n > 65535)
        return -EINVAL;
    redisReply *r = redisCommandArgv(c, n, (const char **)args, NULL);
    if (!r)
        return -EIO;
    I rc = -EPROTO;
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
    freeReplyObject(r);
    return rc;
}
I fhs_redis_close(I h) {
    if (!h)
        return -EBADF;
    redisFree((redisContext *)h);
    return 0;
}
