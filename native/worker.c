// One persistent pthread, bounded request and response storage allocated
// at creation. The native callback must not reenter the FastHs runtime.
#include <errno.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>

typedef int64_t I;
typedef I (*Work)(const void *, I, void *, I);
typedef struct {
    pthread_t thread;
    pthread_mutex_t lock;
    pthread_cond_t pending;
    Work work;
    size_t n, width, write, read, run, used, ready;
    int stopping;
    I *size;
    unsigned char *data, *scratch;
} Worker;

static void *loop(void *arg) {
    Worker *w = arg;
    pthread_mutex_lock(&w->lock);
    for (;;) {
        while (w->ready == w->used && !w->stopping)
            pthread_cond_wait(&w->pending, &w->lock);
        if (w->ready == w->used)
            break;
        size_t i = w->run;
        unsigned char *slot = w->data + i * w->width;
        I n = w->size[i];
        pthread_mutex_unlock(&w->lock);
        I rc = w->work(slot, n, w->scratch, w->width);
        if (rc > (I)w->width)
            rc = -EOVERFLOW;
        if (rc > 0)
            memcpy(slot, w->scratch, rc);
        pthread_mutex_lock(&w->lock);
        w->size[i] = rc;
        w->run = (i + 1) % w->n;
        w->ready++;
    }
    pthread_mutex_unlock(&w->lock);
    return NULL;
}

static void release(Worker *w) {
    free(w->data);
    free(w->size);
    free(w);
}
I fhs_worker_open(Work work, I n, I width) {
    if (!work || n < 1 || width < 1 || n > 1048576 || width > 16777216 || n * width > 1073741824)
        return -EINVAL;
    Worker *w = calloc(1, sizeof *w);
    if (!w)
        return -ENOMEM;
    w->work = work;
    w->n = n;
    w->width = width;
    w->data = malloc((n + 1) * width);
    w->size = calloc(n, sizeof(I));
    if (!w->data || !w->size) {
        release(w);
        return -ENOMEM;
    }
    w->scratch = w->data + n * width;
    int err = pthread_mutex_init(&w->lock, NULL);
    if (!err) {
        err = pthread_cond_init(&w->pending, NULL);
        if (!err) {
            err = pthread_create(&w->thread, NULL, loop, w);
            if (!err)
                return (I)w;
            pthread_cond_destroy(&w->pending);
        }
        pthread_mutex_destroy(&w->lock);
    }
    release(w);
    return -err;
}
I fhs_worker_submit(I h, I addr, I n) {
    Worker *w = (Worker *)h;
    if (!w)
        return -EBADF;
    if (n < 0 || n > (I)w->width)
        return -EMSGSIZE;
    pthread_mutex_lock(&w->lock);
    int rc = -EAGAIN;
    if (w->used < w->n && !w->stopping) {
        memcpy(w->data + w->write * w->width, (void *)addr, n);
        w->size[w->write] = n;
        w->write = (w->write + 1) % w->n;
        w->used++;
        pthread_cond_signal(&w->pending);
        rc = 0;
    }
    pthread_mutex_unlock(&w->lock);
    return rc;
}
// The result is always a status word plus a payload. Callback errors
// consume one result and are distinct from a transient empty queue.
I fhs_worker_result(I h, I addr, I cap) {
    Worker *w = (Worker *)h;
    if (!w)
        return -EBADF;
    pthread_mutex_lock(&w->lock);
    I rc = -EAGAIN;
    if (w->ready) {
        I n = w->size[w->read];
        I bytes = n > 0 ? n : 0;
        rc = -EMSGSIZE;
        if (cap >= 8 + bytes) {
            uint64_t code = (uint64_t)n;
            for (int i = 0; i < 8; i++)
                ((unsigned char *)addr)[i] = code >> (i * 8);
            memcpy((char *)addr + 8, w->data + w->read * w->width, bytes);
            w->read = (w->read + 1) % w->n;
            w->ready--;
            w->used--;
            rc = 8 + bytes;
        }
    }
    pthread_mutex_unlock(&w->lock);
    return rc;
}
I fhs_worker_stop(I h) {
    Worker *w = (Worker *)h;
    if (!w)
        return -EBADF;
    pthread_mutex_lock(&w->lock);
    w->stopping = 1;
    pthread_cond_signal(&w->pending);
    pthread_mutex_unlock(&w->lock);
    int err = pthread_join(w->thread, NULL);
    if (err)
        return -err;
    I discarded = w->ready;
    pthread_cond_destroy(&w->pending);
    pthread_mutex_destroy(&w->lock);
    release(w);
    return discarded;
}

// Async trace sink. A connected datagram socket is borrowed until join.
// The worker sees copied bytes only. A full socket drops one complete event.
I fhs_trace_send(const void *src, I n, void *dst, I cap) {
    (void)dst;
    (void)cap;
    if (n <= 8) return -EINVAL;
    const unsigned char *data = src;
    uint64_t fd = 0;
    for (int i = 0; i < 8; ++i) fd |= (uint64_t)data[i] << (8*i);
    if (fd > INT32_MAX) return -EBADF;
    ssize_t out = send((int)fd, data + 8, n - 8, MSG_DONTWAIT | MSG_NOSIGNAL);
    if (out < 0) return -errno;
    return out == n - 8 ? 0 : -EIO;
}
