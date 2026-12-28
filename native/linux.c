// Optional Linux facilities. All functions return negative errno on failure.
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <libgen.h>
#include <linux/mempolicy.h>
#include <poll.h>
#include <sched.h>
#include <signal.h>
#include <spawn.h>
#include <stdatomic.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/mman.h>
#include <sys/prctl.h>
#include <sys/signalfd.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <unistd.h>

typedef int64_t I;
_Static_assert(sizeof(void *) == sizeof(I), "FastHs requires 64-bit pointers");

I fhs_cpu_current(void) {
    int id = sched_getcpu();
    return id < 0 ? -errno : id;
}
I fhs_cpu_set(I cpu, I pin) {
    if (cpu < 0 || cpu >= CPU_SETSIZE)
        return -EINVAL;
    cpu_set_t set;
    if (!pin) {
        if (sched_getaffinity(0, sizeof set, &set))
            return -errno;
        return CPU_ISSET(cpu, &set);
    }
    CPU_ZERO(&set);
    CPU_SET(cpu, &set);
    return sched_setaffinity(0, sizeof set, &set) ? -errno : 0;
}
I fhs_numa(I node) {
    unsigned long mask[16] = {0};
    if (node < 0 || node >= 1024)
        return -EINVAL;
    mask[node / 64] = 1UL << (node % 64);
    return syscall(SYS_set_mempolicy, MPOL_PREFERRED, mask, 1024UL) ? -errno : 0;
}
I fhs_mlock(I on) { return (on ? mlockall(MCL_CURRENT | MCL_FUTURE) : munlockall()) ? -errno : 0; }

// One owner per thread. Start the watcher before creating other threads so
// they inherit the block. Track only the bits this watcher added to the mask.
static _Thread_local int shutdown_fd = -1;
static _Thread_local sigset_t added;

I fhs_shutdown_watch(void) {
    if (shutdown_fd >= 0)
        return -EBUSY;
    sigset_t set, old;
    sigemptyset(&set);
    sigaddset(&set, SIGINT);
    sigaddset(&set, SIGTERM);
    if (sigprocmask(SIG_BLOCK, &set, &old))
        return -errno;
    shutdown_fd = signalfd(-1, &set, SFD_CLOEXEC | SFD_NONBLOCK);
    if (shutdown_fd < 0) {
        int error = errno;
        sigprocmask(SIG_SETMASK, &old, NULL);
        return -error;
    }
    added = set;
    if (sigismember(&old, SIGINT))
        sigdelset(&added, SIGINT);
    if (sigismember(&old, SIGTERM))
        sigdelset(&added, SIGTERM);
    return (I)shutdown_fd + 1;
}

I fhs_shutdown_poll(I token) {
    if (shutdown_fd < 0 || token != (I)shutdown_fd + 1)
        return -EBADF;
    struct signalfd_siginfo info;
    ssize_t n;
    do {
        n = read(shutdown_fd, &info, sizeof info);
    } while (n < 0 && errno == EINTR);
    if (n < 0)
        return errno == EAGAIN ? 0 : -errno;
    return n == sizeof info ? (I)info.ssi_signo : -EIO;
}

I fhs_shutdown_close(I token) {
    if (shutdown_fd < 0 || token != (I)shutdown_fd + 1)
        return -EBADF;
    int rc = close(shutdown_fd) ? -errno : 0;
    shutdown_fd = -1;
    return sigprocmask(SIG_UNBLOCK, &added, NULL) ? -errno : rc;
}

I fhs_spawn(I argc, I addr) {
    char **args = (char **)addr;
    if (argc < 1 || !*args[0])
        return -EINVAL;
    pid_t pid;
    // Do not let a parent's watcher disable termination in an ordinary child.
    posix_spawnattr_t attr;
    int e = posix_spawnattr_init(&attr);
    if (e)
        return -e;
    if (shutdown_fd >= 0) {
        sigset_t mask;
        if (sigprocmask(SIG_BLOCK, NULL, &mask))
            e = errno;
        else {
            if (sigismember(&added, SIGINT))
                sigdelset(&mask, SIGINT);
            if (sigismember(&added, SIGTERM))
                sigdelset(&mask, SIGTERM);
            e = posix_spawnattr_setsigmask(&attr, &mask);
            if (!e)
                e = posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETSIGMASK);
        }
    }
    if (!e)
        e = posix_spawnp(&pid, args[0], NULL, &attr, args, environ);
    posix_spawnattr_destroy(&attr);
    return e ? -e : pid;
}

// The write end closes on successful exec. Keep the child path allocation
// free and report setup/exec errno to the parent before returning a handle.
I fhs_spawn_supervised(I argc, I addr) {
    char **args = (char **)addr;
    if (argc < 1 || !*args[0])
        return -EINVAL;
    int pipefd[2];
    if (pipe2(pipefd, O_CLOEXEC))
        return -errno;
    pid_t parent = getpid();
    pid_t pid = fork();
    int error = errno;
    if (!pid) {
        close(pipefd[0]);
        struct sigaction action = {.sa_handler = SIG_DFL};
        sigemptyset(&action.sa_mask);
        sigset_t set;
        sigemptyset(&set);
        sigaddset(&set, SIGTERM);
        sigaddset(&set, SIGINT);
        if (sigaction(SIGTERM, &action, NULL) || sigaction(SIGINT, &action, NULL) ||
            sigprocmask(SIG_UNBLOCK, &set, NULL) ||
            prctl(PR_SET_PDEATHSIG, SIGTERM, 0, 0, 0))
            error = errno;
        else if (getppid() != parent)
            _exit(127); // Parent died before the kernel was armed.
        else {
            execve(args[0], args, environ);
            error = errno;
        }
        while (write(pipefd[1], &error, sizeof error) < 0 && errno == EINTR) {
        }
        _exit(127);
    }
    close(pipefd[1]);
    if (pid < 0) {
        close(pipefd[0]);
        return -error;
    }
    ssize_t n;
    do {
        n = read(pipefd[0], &error, sizeof error);
    } while (n < 0 && errno == EINTR);
    if (n < 0 || (n > 0 && n != sizeof error)) {
        error = n < 0 ? errno : EIO;
        kill(pid, SIGKILL);
    }
    close(pipefd[0]);
    if (n == 0)
        return pid;
    while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {
    }
    return -error;
}

I fhs_mkdir(const char *path, I mode) {
    if (mode < 0 || mode > 0777)
        return -EINVAL;
    return mkdir(path, mode) ? -errno : 0;
}
I fhs_unlink(const char *path) { return unlink(path) ? -errno : 0; }

I fhs_signal(I pid, I sig) {
    if (pid <= 0 || pid > INT32_MAX || sig < 1 || sig > 64)
        return -EINVAL;
    return kill(pid, sig) ? -errno : 0;
}
// -1 blocks, 0 polls and positive deadlines use a pidfd to avoid
// confusing child exit with signal delivery or PID reuse.
I fhs_wait(I pid, I ms) {
    if (pid <= 0 || pid > INT32_MAX)
        return -ECHILD;
    if (ms < -1 || ms > INT32_MAX)
        return -EINVAL;
    if (ms > 0) {
#ifdef SYS_pidfd_open
        int fd = syscall(SYS_pidfd_open, pid, 0);
        if (fd < 0)
            return -errno;
        struct pollfd p = {.fd = fd, .events = POLLIN};
        int n = poll(&p, 1, ms);
        int err = errno;
        close(fd);
        if (n <= 0)
            return n < 0 ? -err : -EAGAIN;
#else
        return -ENOSYS;
#endif
    }
    int status;
    pid_t r;
    do {
        r = waitpid(pid, &status, ms < 0 ? 0 : WNOHANG);
    } while (r < 0 && errno == EINTR);
    if (r < 0)
        return -errno;
    if (!r)
        return -EAGAIN;
    if (WIFSIGNALED(status))
        return 256 + WTERMSIG(status);
    return WIFEXITED(status) ? WEXITSTATUS(status) : -EAGAIN;
}

// Keep poll timeouts bounded even on interruption: propagate EINTR.
I fhs_socket_connect(const char *ip, I port, I ms) {
    struct sockaddr_in address = {.sin_family = AF_INET, .sin_port = htons(port)};
    if (port < 1 || port > 65535 || ms < 0 || ms > INT32_MAX ||
        inet_pton(AF_INET, ip, &address.sin_addr) != 1)
        return -EINVAL;
    int fd = socket(AF_INET, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0)
        return -errno;
    if (!connect(fd, (struct sockaddr *)&address, sizeof address))
        return fd;
    int err = errno;
    if (err == EINPROGRESS) {
        struct pollfd p = {.fd = fd, .events = POLLOUT};
        int n = poll(&p, 1, ms);
        socklen_t len = sizeof err;
        if (n <= 0)
            err = n == 0 ? ETIMEDOUT : errno;
        else if (getsockopt(fd, SOL_SOCKET, SO_ERROR, &err, &len))
            err = errno;
        else if (!err)
            return fd;
    }
    close(fd);
    return -err;
}
I fhs_socket_nonblock(I fd, I on) {
    int flags = fcntl(fd, F_GETFL);
    if (flags < 0)
        return -errno;
    return fcntl(fd, F_SETFL, on ? flags | O_NONBLOCK : flags & ~O_NONBLOCK) ? -errno : 0;
}
I fhs_socket_poll(I fd, I writing, I ms) {
    if (fd < 0 || ms < 0 || ms > INT32_MAX)
        return -EINVAL;
    struct pollfd p = {.fd = fd, .events = writing ? POLLOUT : POLLIN};
    int r = poll(&p, 1, ms);
    if (r <= 0)
        return r < 0 ? -errno : 0;
    if (p.revents & POLLNVAL)
        return -EBADF;
    if (p.revents & (p.events | POLLHUP))
        return 1;
    return -EIO;
}
I fhs_socket_io(I fd, I writing, I buf, I n) {
    ssize_t r = writing ? send(fd, (const void *)buf, n, MSG_DONTWAIT | MSG_NOSIGNAL)
                        : recv(fd, (void *)buf, n, MSG_DONTWAIT);
    return r < 0 ? -errno : r;
}

static int sync_parent(const char *path) {
    char *copy = strdup(path);
    if (!copy)
        return -ENOMEM;
    int fd = open(dirname(copy), O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    int rc = fd < 0 || fsync(fd) ? -errno : 0;
    if (fd >= 0)
        close(fd);
    free(copy);
    return rc;
}
static int log_write_all(int fd, const void *buf, size_t n) {
    const char *p = buf;
    while (n) {
        ssize_t r = write(fd, p, n);
        if (r < 0 && errno == EINTR)
            continue;
        if (r <= 0)
            return r < 0 ? -errno : -EIO;
        p += r;
        n -= r;
    }
    return 0;
}
I fhs_lock(const char *path) {
    int fd = open(path, O_RDWR | O_CREAT | O_NOFOLLOW | O_CLOEXEC, 0600);
    if (fd < 0)
        return -errno;
    if (flock(fd, LOCK_EX | LOCK_NB)) {
        int rc = -errno;
        close(fd);
        return rc;
    }
    return (I)fd + 1;
}
I fhs_unlock(I token) { return token <= 0 ? -EBADF : close(token - 1) ? -errno : 0; }
I fhs_replace(const char *path, I mode, I addr, I n) {
    if (mode < 0 || mode > 0777 || n < 0)
        return -EINVAL;
    char *tmp;
    if (asprintf(&tmp, "%s.XXXXXX", path) < 0)
        return -ENOMEM;
    int fd = mkostemp(tmp, O_CLOEXEC);
    int rc = fd < 0 ? -errno : 0;
    if (!rc) {
        rc = log_write_all(fd, (void *)addr, n);
        if (!rc && (fchmod(fd, mode) || fsync(fd)))
            rc = -errno;
        if (close(fd) && !rc)
            rc = -errno;
        if (!rc && rename(tmp, path))
            rc = -errno;
        if (rc)
            unlink(tmp);
        else
            rc = sync_parent(path);
    }
    free(tmp);
    return rc;
}

// Shared ABI v1. Cache-line separated cursors, one spare slot.
// Only attach to trusted local files whose size and identity are stable.
typedef struct {
    uint64_t magic, schema, n, width;
    _Alignas(64) _Atomic uint64_t write;
    _Alignas(64) _Atomic uint64_t read;
    _Alignas(64) unsigned char data[];
} Ring;
_Static_assert(offsetof(Ring, data) == 192 && ATOMIC_LONG_LOCK_FREE == 2, "unsupported ring ABI");
typedef struct {
    Ring *p;
    size_t len, n, width;
} Mapping;
#define RING_MAGIC UINT64_C(0x3143505353484646)
#define MAX_BYTES 16777216
I fhs_ring_open(const char *path, I schema, I n, I width, I fresh) {
    if (n <= 0 || n > MAX_BYTES || width <= 0 || width > MAX_BYTES)
        return -EINVAL;
    size_t len = sizeof(Ring) + (n + 1) * width;
    int fd = open(path, O_CLOEXEC | O_NOFOLLOW | O_RDWR | (fresh ? O_CREAT | O_EXCL : 0), 0600);
    if (fd < 0)
        return -errno;
    struct stat st;
    int rc = 0;
    Ring *p = MAP_FAILED;
    Mapping *m = NULL;
    if (flock(fd, LOCK_EX | LOCK_NB) || (fresh && ftruncate(fd, len)) || fstat(fd, &st))
        rc = -errno;
    else if (!S_ISREG(st.st_mode) || st.st_size != (off_t)len)
        rc = -EINVAL;
    else if ((p = mmap(NULL, len, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0)) == MAP_FAILED)
        rc = -errno;
    else {
        if (fresh) {
            p->schema = schema;
            p->n = n;
            p->width = width;
            atomic_init(&p->write, 0);
            atomic_init(&p->read, 0);
            p->magic = RING_MAGIC;
        }
        if (p->magic != RING_MAGIC || p->schema != (uint64_t)schema || p->n != (uint64_t)n ||
            p->width != (uint64_t)width)
            rc = -EPROTO;
        else if (!(m = malloc(sizeof *m)))
            rc = -ENOMEM;
        else
            *m = (Mapping){p, len, n, width};
    }
    // mmap retains the open file description even after close.
    if (!rc && flock(fd, LOCK_UN)) {
        rc = -errno;
        free(m);
    }
    if (rc && p != MAP_FAILED)
        munmap(p, len);
    if (rc && fresh)
        unlink(path);
    close(fd);
    return rc ? rc : (I)m;
}
I fhs_ring_send(I h, I addr, I n) {
    Mapping *m = (Mapping *)h;
    if (!m)
        return -EBADF;
    if (n != (I)m->width)
        return -EMSGSIZE;
    Ring *p = m->p;
    size_t w = atomic_load_explicit(&p->write, memory_order_relaxed);
    size_t r = atomic_load_explicit(&p->read, memory_order_acquire);
    if (w > m->n || r > m->n)
        return -EPROTO;
    size_t next = w == m->n ? 0 : w + 1;
    if (next == r)
        return -EAGAIN;
    memcpy(p->data + w * m->width, (void *)addr, n);
    atomic_store_explicit(&p->write, next, memory_order_release);
    return 0;
}
I fhs_ring_recv(I h, I addr, I cap) {
    Mapping *m = (Mapping *)h;
    if (!m)
        return -EBADF;
    if (cap < (I)m->width)
        return -EMSGSIZE;
    Ring *p = m->p;
    size_t r = atomic_load_explicit(&p->read, memory_order_relaxed);
    size_t w = atomic_load_explicit(&p->write, memory_order_acquire);
    if (w > m->n || r > m->n)
        return -EPROTO;
    if (r == w)
        return -EAGAIN;
    memcpy((void *)addr, p->data + r * m->width, m->width);
    atomic_store_explicit(&p->read, r == m->n ? 0 : r + 1, memory_order_release);
    return m->width;
}
I fhs_ring_close(I h) {
    Mapping *m = (Mapping *)h;
    if (!m)
        return -EBADF;
    int rc = munmap(m->p, m->len) ? -errno : 0;
    free(m);
    return rc;
}

// Append-only format v1, little-endian. Sequence, size and checksum
// are protected by a separate header CRC before trusting a tail size.
#include <endian.h>
typedef struct {
    uint64_t sequence;
    uint32_t magic, size, crc, header_crc;
} Header;
_Static_assert(sizeof(Header) == 24 && offsetof(Header, header_crc) == 20, "bad log layout");
typedef struct {
    int fd;
    int failed;
    I end, count, pos, consumed;
} Log;
static uint32_t crc32(const void *data, size_t n) {
    const unsigned char *p = data;
    uint32_t crc = UINT32_MAX;
    while (n--) {
        crc ^= *p++;
        for (int i = 0; i < 8; i++)
            crc = (crc >> 1) ^ ((0u - (crc & 1u)) & 0xedb88320u);
    }
    return ~crc;
}
static int read_at(int fd, void *dst, size_t n, I pos) {
    while (n) {
        ssize_t r = pread(fd, dst, n, pos);
        if (r < 0 && errno == EINTR)
            continue;
        if (r <= 0)
            return r < 0 ? -errno : -EIO;
        n -= r;
        pos += r;
        dst = (char *)dst + r;
    }
    return 0;
}
static int frame(Log *l, void *buf, size_t cap) {
    Header a;
    I left = l->end - l->pos;
    if (!left)
        return 0;
    if (left < 24)
        return -ENODATA;
    int rc = read_at(l->fd, &a, 24, l->pos);
    if (rc)
        return rc;
    uint32_t n = le32toh(a.size);
    if (le32toh(a.magic) != 0x314c4846 || le64toh(a.sequence) != (uint64_t)l->consumed + 1 || !n ||
        n > MAX_BYTES || le32toh(a.header_crc) != crc32(&a, 20))
        return -EBADMSG;
    if (left - 24 < n)
        return -ENODATA;
    if (cap < n)
        return -EMSGSIZE;
    void *p = buf ? buf : malloc(n);
    if (!p)
        return -ENOMEM;
    rc = read_at(l->fd, p, n, l->pos + 24);
    if (!rc && le32toh(a.crc) != crc32(p, n))
        rc = -EBADMSG;
    if (!buf)
        free(p);
    if (rc)
        return rc;
    l->pos += 24 + n;
    l->consumed++;
    return n;
}
I fhs_log_open(const char *path, I repair) {
    I token = fhs_lock(path);
    if (token < 0)
        return token;
    int fd = token - 1;
    struct stat st;
    Log l = {.fd = fd};
    int rc = 0;
    if (fstat(fd, &st))
        rc = -errno;
    else if (!S_ISREG(st.st_mode))
        rc = -EINVAL;
    else {
        l.end = st.st_size;
        while ((rc = frame(&l, NULL, MAX_BYTES)) > 0) {
        }
        if (rc == -ENODATA && repair) {
            l.end = l.pos;
            rc = ftruncate(fd, l.end) ? -errno : 0;
        }
        if (!rc && (lseek(fd, l.end, SEEK_SET) < 0 || fsync(fd)))
            rc = -errno;
        if (!rc)
            rc = sync_parent(path);
    }
    Log *p = NULL;
    if (!rc && !(p = malloc(sizeof *p)))
        rc = -ENOMEM;
    if (rc) {
        close(fd);
        return rc;
    }
    l.count = l.consumed;
    l.pos = l.consumed = 0;
    *p = l;
    return (I)p;
}
I fhs_log_append(I h, I addr, I n) {
    Log *l = (Log *)h;
    if (!l)
        return -EBADF;
    if (l->failed)
        return -EIO;
    if (n < 1 || n > MAX_BYTES || l->end > INT64_MAX - 24 - n)
        return -EINVAL;
    Header a = {htole64(l->count + 1), htole32(0x314c4846), htole32(n),
                htole32(crc32((void *)addr, n)), 0};
    a.header_crc = htole32(crc32(&a, 20));
    int rc = log_write_all(l->fd, &a, 24);
    if (!rc)
        rc = log_write_all(l->fd, (void *)addr, n);
    if (!rc && fdatasync(l->fd))
        rc = -errno;
    if (rc) {
        l->failed = 1;
        return rc;
    }
    l->end += n + 24;
    return ++l->count;
}
I fhs_log_next(I h, I addr, I cap) { return h ? frame((Log *)h, (void *)addr, cap) : -EBADF; }
I fhs_log_rewind(I h) {
    Log *p = (Log *)h;
    if (!p)
        return -EBADF;
    p->pos = p->consumed = 0;
    return 0;
}
I fhs_log_count(I h) { return h ? ((Log *)h)->count : -EBADF; }
I fhs_log_close(I h) {
    Log *p = (Log *)h;
    if (!p)
        return -EBADF;
    int rc = close(p->fd) ? -errno : 0;
    free(p);
    return rc;
}
