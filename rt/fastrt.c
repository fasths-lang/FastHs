#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdatomic.h>
#include <stddef.h>
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <io.h>
#include <process.h>
#include <stdio.h>   /* SEEK_SET and SEEK_END */
#include <sys/stat.h>
#else
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>
#ifdef __APPLE__
#include <crt_externs.h>
#include <sys/mman.h>
#define environ (*_NSGetEnviron())
#else
extern char **environ;
#endif
#endif

#ifndef FAST_POOL_SIZE
#define FAST_POOL_SIZE (1024ULL * 1024ULL * 1024ULL)
#endif

/* Pool offsets, differences, and the extra bytes for rounding must fit
   the 64-bit target ABI. Neither a zero pool nor a wrapped -D is valid. */
_Static_assert(sizeof(size_t) == 8 && sizeof(void *) == 8, "64-bit target required");
_Static_assert(FAST_POOL_SIZE > 0 && FAST_POOL_SIZE <= PTRDIFF_MAX, "invalid FAST_POOL_SIZE");

#define MAX_REGION_DEPTH 256
#define MAX_FD_SLOTS     64
#define FD_BUF_SIZE      65536
#define IN_BUF_SIZE      8192
#define PATH_BUF_SIZE    4096
#define PROC_MAX_ARGS    256
#define PROC_BUF_SIZE    65536

typedef struct {
    const char *ptr;
    int64_t len;
} FastStr;

typedef struct {
    size_t start;
    size_t pos;
    size_t limit;
} FastRegion;

typedef struct FdSlot {
    int used;
    int fd;
    int mode;
    int buf_mode;
    int buf_size;
    int unget_ch;
    int eof_flag;
    /* Installed only by open_mode for a seekable reader. Keep the OS
       seek dependency out of programs that only use standard streams. */
    int (*restore_position)(struct FdSlot *);
    /* Reads and writes share a payload, never both at the same time. */
    size_t pos;                 /* pending output */
    size_t read_pos, read_end;  /* unread input [read_pos, read_end) */
} FdSlot;

/* Closed resource contracts must not enter VirtualAlloc. The verifier
   selects a fixed PE pool for those builds and checks the linked size. */
#if defined(_WIN32) && !defined(FAST_STATIC_POOL)
#define FAST_WIN_DYNAMIC_POOL
#endif
#if defined(FAST_WIN_DYNAMIC_POOL) || (defined(__APPLE__) && FAST_POOL_SIZE >= 2147483648ULL)
static unsigned char *fast_pool;
#else
/* Align the static pool itself for vector workloads. Suballocations and
   borrowed slices retain their existing alignment requirements. */
_Alignas(64) static unsigned char fast_pool[FAST_POOL_SIZE];
#endif
static FastRegion reg_stack[MAX_REGION_DEPTH];
int64_t fast_rt_region_depth = 0;
unsigned char *fast_rt_cur_ptr = 0;
unsigned char *fast_rt_cur_end = 0;

/* Initializing or flushing the slot table should not fault in a page
   from each of the 64 payload buffers. */
static FdSlot fd_slots[MAX_FD_SLOTS];
static char fd_buffers[MAX_FD_SLOTS][FD_BUF_SIZE];
static FdSlot *last_fd_slot = 0;

static char in_buf[IN_BUF_SIZE];
static size_t in_pos = 0;
static size_t in_len = 0;

#ifndef _WIN32
static char path_buf[PATH_BUF_SIZE];
static char exec_path_buf[PATH_BUF_SIZE];
#endif

static int32_t g_argc = 0;
static char **g_argv = 0;

static char proc_buf[PROC_BUF_SIZE];
static size_t proc_buf_pos = 0;
static char *proc_argv[PROC_MAX_ARGS + 1];
static int proc_argc = 0;

static size_t cstr_len(const char *s) {
    size_t n = 0;
    while (s[n] != '\0') n++;
    return n;
}

typedef struct __attribute__((packed, may_alias)) { uint64_t v; } FastU64U;
#if defined(__clang__)
typedef unsigned char FastV16 __attribute__((vector_size(16), aligned(1), may_alias));
#endif

static void copy_bytes(char *dst, const char *src, size_t n) {
    size_t i = 0;
#if defined(__clang__)
    for (; i + 16u <= n; i += 16u) {
        *(FastV16 *)(dst + i) = *(const FastV16 *)(src + i);
    }
#endif
    for (; i + 8u <= n; i += 8u) {
        ((FastU64U *)(dst + i))->v = ((const FastU64U *)(src + i))->v;
    }
    for (; i < n; i++) {
        dst[i] = src[i];
    }
}

static void move_bytes(char *dst, const char *src, size_t n) {
    if (dst == src || !n) return;
    if ((uintptr_t)dst > (uintptr_t)src && (uintptr_t)dst - (uintptr_t)src < n) {
        if ((uintptr_t)dst - (uintptr_t)src >= 8u) {
            while (n >= 8u) {
                n -= 8u;
                ((FastU64U *)(dst + n))->v = ((const FastU64U *)(src + n))->v;
            }
        }
        while (n) { n--; dst[n] = src[n]; }
    } else if ((uintptr_t)src > (uintptr_t)dst && (uintptr_t)src - (uintptr_t)dst < n) {
        size_t i = 0;
        if ((uintptr_t)src - (uintptr_t)dst >= 8u) {
            for (; i + 8u <= n; i += 8u) {
                ((FastU64U *)(dst + i))->v = ((const FastU64U *)(src + i))->v;
            }
        }
        for (; i < n; i++) dst[i] = src[i];
    } else {
        copy_bytes(dst, src, n);
    }
}

extern int fast_main(int32_t argc, char **argv);
__attribute__((noreturn)) void fast_rt_panic(const char *msg);

#ifdef FAST_RT_TRACK
/* Diagnostic builds pair this C runtime with qa/runtime/instrument.py.
   No allocator, I/O hook, sanitizer runtime or counter in normal builds. */
static void tracked_finish(int error);
#else
#define tracked_finish(error) ((void)0)
#endif

static int run_main(int32_t argc, char **argv) {
    int result = fast_main(argc, argv);
    tracked_finish(0);
    return result;
}

#ifdef _WIN32
/* Win64 Clang can lift repeated imports into indirect register calls.
   Leave the OS boundaries visible to the PE stack checker while allowing
   the numerical, media and packed list loops to be optimized. */
#ifdef FASTHS_WIN_KERNELS
#pragma clang optimize off
#endif
#include "windows.inc"
#else
#define os_read  read
#define os_write write
#define os_close close
#define os_seek  lseek
typedef char PathChar;

int main(int argc, char **argv) {
    return run_main(argc, argv);
}
#endif

int64_t fast_rt_host_platform(void) {
#if defined(_WIN32)
    return 2;
#elif defined(__APPLE__)
    return 1;
#elif defined(__x86_64__)
    return 0;
#else
    return 3;
#endif
}

static void write_all(int fd, const char *p, size_t n) {
    size_t off = 0;
    while (off < n) {
        int64_t r = os_write(fd, p + off, n - off);
        if (r < 0) {
            if (errno == EINTR) continue;
            break;
        }
        if (r == 0) break;
        off += (size_t)r;
    }
}

#ifdef FASTHS_WIN_KERNELS
#pragma clang optimize on
#endif
static FdSlot *find_or_alloc_slot(int fd) {
    if (__builtin_expect(fd >= 0 && fd <= 2 && fd_slots[fd].used && fd_slots[fd].fd == fd, 1)) {
        return &fd_slots[fd];
    }
    if (__builtin_expect(last_fd_slot && last_fd_slot->used && last_fd_slot->fd == fd, 1)) {
        return last_fd_slot;
    }
    int free_idx = -1;
    for (int i = 0; i < MAX_FD_SLOTS; i++) {
        if (fd_slots[i].used && fd_slots[i].fd == fd) {
            last_fd_slot = &fd_slots[i];
            return &fd_slots[i];
        }
        if (!fd_slots[i].used && free_idx < 0) {
            free_idx = i;
        }
    }
    if (free_idx >= 0) {
        fd_slots[free_idx].used = 1;
        fd_slots[free_idx].fd = fd;
        fd_slots[free_idx].mode = (fd == 0) ? 0 : 1;
        fd_slots[free_idx].buf_mode = (fd == 2) ? 0 : 2;
        fd_slots[free_idx].buf_size = 0;
        fd_slots[free_idx].unget_ch = -1;
        fd_slots[free_idx].eof_flag = 0;
        fd_slots[free_idx].restore_position = 0;
        fd_slots[free_idx].read_pos = fd_slots[free_idx].read_end = 0;
        fd_slots[free_idx].pos = 0;
        last_fd_slot = &fd_slots[free_idx];
        return &fd_slots[free_idx];
    }
    return 0;
}

static void flush_slot(FdSlot *s) {
    if (s && s->used && s->pos > 0) {
        write_all(s->fd, fd_buffers[s - fd_slots], s->pos);
        s->pos = 0;
    }
}

static int64_t unread_bytes(const FdSlot *s) {
    return (int64_t)(s->read_end - s->read_pos) + (s->unget_ch >= 0);
}

static void clear_input(FdSlot *s) {
    s->read_pos = s->read_end = 0;
    s->unget_ch = -1;
    s->eof_flag = 0;
}

static int rewind_input(FdSlot *s) {
    int64_t unread = unread_bytes(s);
    if (unread && os_seek(s->fd, -unread, SEEK_CUR) < 0) return 0;
    clear_input(s);
    return 1;
}

void fast_rt_flush(void) {
    for (int i = 0; i < MAX_FD_SLOTS; i++) {
        if (fd_slots[i].used && fd_slots[i].pos > 0) {
            flush_slot(&fd_slots[i]);
        }
    }
}

/* A worker trap is process-fatal. Only the first failing thread can
   flush the owner's buffers and report the error before _exit. */
static void begin_panic(void) {
    static atomic_flag reporting = ATOMIC_FLAG_INIT;
    while (atomic_flag_test_and_set_explicit(&reporting, memory_order_relaxed)) {}
    fast_rt_flush();
    tracked_finish(1);
}

__attribute__((noreturn))
void fast_rt_panic(const char *msg) {
    begin_panic();
    write_all(2, msg, cstr_len(msg));
    write_all(2, "\n", 1);
    _exit(1);
}

__attribute__((noreturn))
void fast_rt_panic_str(const char *p, int64_t len) {
    begin_panic();
    if (len > 0) {
        write_all(2, p, (size_t)len);
    }
    write_all(2, "\n", 1);
    _exit(1);
}

__attribute__((noreturn))
void fast_rt_exit(int64_t code) {
    fast_rt_flush();
    tracked_finish(0);
    _exit((int)code);
}

#ifdef FAST_RT_TRACK
#if defined(FAST_RT_ASAN)
#include <sanitizer/asan_interface.h>
_Static_assert(FAST_POOL_SIZE % 8 == 0, "ASan tracking needs whole shadow granules");
#elif defined(FAST_RT_MSAN)
#include <sanitizer/msan_interface.h>
#endif

static struct {
    int64_t allocations, inline_allocations, peak, depth, stack_sample;
    uintptr_t initial_sp;
} stats;

/* Owner-thread samples at region and allocator boundaries only. No claim
   about unsampled calls, worker stacks, or native stack upper bounds. */
static __attribute__((noinline)) void sample_stack(void) {
    uintptr_t sp = (uintptr_t)__builtin_frame_address(0);
    uintptr_t delta = sp > stats.initial_sp ? sp - stats.initial_sp : stats.initial_sp - sp;
    if (delta > (uintptr_t)stats.stack_sample) stats.stack_sample = (int64_t)delta;
}

static void track_alloc(void *base, int64_t size) {
    sample_stack();
    if (stats.allocations == INT64_MAX) fast_rt_panic("allocation counter overflow");
    stats.allocations++;
    int64_t pos = fast_rt_cur_ptr - fast_pool;
    if (pos > stats.peak) stats.peak = pos;
#if defined(FAST_RT_ASAN)
    __asan_unpoison_memory_region(base, size ? (size_t)size : 8u);
#elif defined(FAST_RT_MSAN)
    __msan_allocated_memory(base, size ? (size_t)size : 8u);
#else
    (void)base; (void)size;
#endif
}

/* Called only on the successful LLVM fast path. The fallback is already
   counted in fast_rt_alloc. Reconcile both paths against the active region. */
void fast_rt_track_inline(void *base, int64_t size) {
    if (!fast_rt_region_depth || size < 0) fast_rt_panic("invalid tracked allocation");
    FastRegion *r = &reg_stack[fast_rt_region_depth - 1];
    uintptr_t pos = (uintptr_t)base - (uintptr_t)fast_pool;
    size_t req = size ? ((size_t)size + 7u) & ~(size_t)7u : 8u;
    if ((pos & 7u) || pos < r->start || pos > r->limit || req > r->limit - pos ||
        fast_rt_cur_ptr != fast_pool + pos + req)
        fast_rt_panic("invalid tracked allocation");
    track_alloc(base, size);
    stats.inline_allocations++;
}
#else
#define track_alloc(base, size) ((void)0)
#endif

void fast_rt_init(int32_t argc, char **argv) {
#ifdef FAST_RT_TRACK
    stats.allocations = stats.inline_allocations = stats.peak = stats.depth = stats.stack_sample = 0;
    stats.initial_sp = (uintptr_t)__builtin_frame_address(0);
#endif
    g_argc = argc;
    g_argv = argv;
    fast_rt_region_depth = 0;
    fast_rt_cur_ptr = 0;
    fast_rt_cur_end = 0;
    for (int i = 0; i < MAX_FD_SLOTS; i++) {
        fd_slots[i].used = 0;
        fd_slots[i].fd = -1;
        fd_slots[i].mode = 0;
        fd_slots[i].buf_mode = 2;
        fd_slots[i].buf_size = 0;
        fd_slots[i].unget_ch = -1;
        fd_slots[i].eof_flag = 0;
        fd_slots[i].restore_position = 0;
        fd_slots[i].read_pos = fd_slots[i].read_end = 0;
        fd_slots[i].pos = 0;
    }
    fd_slots[0].used = 1; fd_slots[0].fd = 0; fd_slots[0].mode = 0; fd_slots[0].buf_mode = 1;
    fd_slots[1].used = 1; fd_slots[1].fd = 1; fd_slots[1].mode = 1; fd_slots[1].buf_mode = 1;
    fd_slots[2].used = 1; fd_slots[2].fd = 2; fd_slots[2].mode = 1; fd_slots[2].buf_mode = 0;
    last_fd_slot = 0;
}

static void sync_region_ptrs(void) {
    if (fast_rt_region_depth <= 0) {
        fast_rt_cur_ptr = 0;
        fast_rt_cur_end = 0;
        return;
    }
#ifdef FAST_WIN_DYNAMIC_POOL
    win_reserve_pool();
#elif defined(__APPLE__) && FAST_POOL_SIZE >= 2147483648ULL
    if (!fast_pool) {
        void *base = mmap(0, FAST_POOL_SIZE, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
        if (base == MAP_FAILED) fast_rt_panic("cannot reserve region pool");
        fast_pool = base;
    }
#endif
    FastRegion *r = &reg_stack[fast_rt_region_depth - 1];
    size_t aligned = (r->pos + 7u) & ~(size_t)7u;
    if (aligned > r->limit) aligned = r->limit;
    fast_rt_cur_ptr = fast_pool + aligned;
#ifdef FAST_WIN_DYNAMIC_POOL
    size_t avail = r->limit < win_committed ? r->limit : win_committed;
    if (avail < aligned) avail = aligned;
    fast_rt_cur_end = fast_pool + avail;
#else
    fast_rt_cur_end = fast_pool + r->limit;
#endif
}

/* Regions and bump allocator */
/* The logical limit may exceed committed memory on Windows. Read the live
   cursor because inlined allocations can advance it ahead of r->pos. */
int64_t fast_rt_region_available(void) {
    if (fast_rt_region_depth <= 0) return 0;
    FastRegion *r = &reg_stack[fast_rt_region_depth - 1];
    size_t next = ((size_t)(fast_rt_cur_ptr - fast_pool) + 7u) & ~(size_t)7u;
    return next < r->limit ? (int64_t)(r->limit - next) : 0;
}

/* System.Region uses the ordinary sequenced FFI path. Keep fast_rt_ names
   reserved and export only a scalar under the public binding. */
int64_t fhs_remaining_region_bytes(void) {
    return fast_rt_region_available();
}

/* Keep this guard inside the two region operations even in the production
   stack profile, which disables discretionary inlining in the C runtime. */
static inline __attribute__((always_inline)) size_t checked_region_start(int64_t cap) {
    if (cap < 0) {
        fast_rt_panic("region capacity must be non-negative");
    }
    if (fast_rt_region_depth >= MAX_REGION_DEPTH) {
        fast_rt_panic("region nesting depth exceeded");
    }
    size_t parent_pos = 0;
    size_t parent_lim = (size_t)FAST_POOL_SIZE;
    if (fast_rt_region_depth > 0) {
        FastRegion *pr = &reg_stack[fast_rt_region_depth - 1];
        size_t cur_pos = (size_t)(fast_rt_cur_ptr - fast_pool);
        if (cur_pos > pr->pos) pr->pos = cur_pos;
        parent_pos = pr->pos;
        parent_lim = pr->limit;
    }
    size_t start = (parent_pos + 7u) & ~(size_t)7u;
    if (start > parent_lim || (uint64_t)cap > (uint64_t)(parent_lim - start)) {
        fast_rt_panic("region capacity exceeded");
    }
    return start;
}

void fast_rt_region_enter(int64_t cap) {
    size_t start = checked_region_start(cap);
    reg_stack[fast_rt_region_depth].start = start;
    reg_stack[fast_rt_region_depth].pos = start;
    reg_stack[fast_rt_region_depth].limit = start + (size_t)cap;
    fast_rt_region_depth++;
    sync_region_ptrs();
#ifdef FAST_RT_TRACK
    sample_stack();
    if (fast_rt_region_depth > stats.depth) stats.depth = fast_rt_region_depth;
#ifdef FAST_RT_ASAN
    /* Unallocated bytes (including alignment padding) stay inaccessible.
       Only the allocations below and the LLVM hook unpoison live payloads. */
    if (fast_rt_region_depth == 1 && !stats.allocations)
        __asan_poison_memory_region(fast_pool, FAST_POOL_SIZE);
#endif
#endif
}

#if defined(FAST_FILE_VIEWS) && !defined(_WIN32)
static void release_file_views(void);
#endif

void fast_rt_region_exit(void) {
    if (fast_rt_region_depth <= 0) {
        fast_rt_panic("region stack underflow");
    }
#if defined(FAST_FILE_VIEWS) && !defined(_WIN32)
    release_file_views();
#endif
#if defined(FAST_RT_TRACK) && defined(FAST_RT_ASAN)
    size_t start = reg_stack[fast_rt_region_depth - 1].start;
    size_t end = ((size_t)(fast_rt_cur_ptr - fast_pool) + 7u) & ~(size_t)7u;
    __asan_poison_memory_region(fast_pool + start, end - start);
#endif
    fast_rt_region_depth--;
    sync_region_ptrs();
}

/* Empty scopes still have observable failure modes. Instrumented builds
   keep the markers, too, so stack and region-depth statistics are exact. */
void fast_rt_region_check(int64_t cap) {
#ifdef FAST_RT_TRACK
    fast_rt_region_enter(cap);
    fast_rt_region_exit();
#else
    (void)checked_region_start(cap);
#endif
}

void *fast_rt_alloc(int64_t size) {
    if (fast_rt_region_depth <= 0) {
        fast_rt_panic("allocation outside of any region");
    }
    if (size < 0) {
        fast_rt_panic("negative allocation size");
    }
    FastRegion *r = &reg_stack[fast_rt_region_depth - 1];
    size_t cur_pos = (size_t)(fast_rt_cur_ptr - fast_pool);
    if (cur_pos > r->pos) r->pos = cur_pos;
    size_t aligned = (r->pos + 7u) & ~(size_t)7u;
    size_t req = (size == 0) ? 8u : (size_t)size;
    if (aligned > r->limit || req > r->limit - aligned) {
        fast_rt_panic("region capacity exceeded");
    }
#ifdef FAST_WIN_DYNAMIC_POOL
    win_commit_pool(aligned + req);
#endif
    void *ptr = (void *)(fast_pool + aligned);
    r->pos = aligned + req;
    size_t next_aligned = (r->pos + 7u) & ~(size_t)7u;
    if (next_aligned > r->limit) next_aligned = r->limit;
    fast_rt_cur_ptr = fast_pool + next_aligned;
#ifdef FAST_WIN_DYNAMIC_POOL
    size_t avail = r->limit < win_committed ? r->limit : win_committed;
    if (avail < next_aligned) avail = next_aligned;
    fast_rt_cur_end = fast_pool + avail;
#endif
    track_alloc(ptr, size);
    return ptr;
}

static inline __attribute__((always_inline)) void *fast_alloc_inline(int64_t size) {
    if (__builtin_expect(size >= 0, 1)) {
        size_t req = (size == 0) ? 8u : (((size_t)size + 7u) & ~(size_t)7u);
        unsigned char *p = fast_rt_cur_ptr;
        unsigned char *end = fast_rt_cur_end;
        if (__builtin_expect(p && (size_t)(end - p) >= req, 1)) {
            fast_rt_cur_ptr = p + req;
            track_alloc(p, size);
            return (void *)p;
        }
    }
    return fast_rt_alloc(size);
}

#include "list.inc"
#include "sha2.inc"

/* Buffered output */
static void fd_write_buf(int fd, const char *p, size_t n) {
    if (n == 0) return;
    FdSlot *s = find_or_alloc_slot(fd);
    if (!s) {
        write_all(fd, p, n);
        return;
    }
    if (s->restore_position && !s->restore_position(s))
        fast_rt_panic("cannot restore file position before writing");
    if (n >= FD_BUF_SIZE) {
        flush_slot(s);
        write_all(fd, p, n);
        return;
    }
    if (s->pos + n > FD_BUF_SIZE) {
        flush_slot(s);
    }
    copy_bytes(fd_buffers[s - fd_slots] + s->pos, p, n);
    s->pos += n;
    if (fd == 2 || s->buf_mode == 0) {
        flush_slot(s);
    } else if (s->buf_mode == 1) {
        for (size_t i = 0; i < n; i++) {
            if (p[i] == '\n') { flush_slot(s); break; }
        }
    }
}

static const char dec_pairs[201] =
    "0001020304050607080910111213141516171819"
    "2021222324252627282930313233343536373839"
    "4041424344454647484950515253545556575859"
    "6061626364656667686970717273747576777879"
    "8081828384858687888990919293949596979899";

static size_t format_int(int64_t x, char *out) {
    char tmp[32];
    char *p = tmp + 32;
    int neg = 0;
    uint64_t u;
    if (x < 0) {
        neg = 1;
        u = (uint64_t)(-(x + 1)) + 1ULL;
    } else {
        u = (uint64_t)x;
    }
    while (u >= 100ULL) {
        uint64_t q = u / 100ULL;
        uint64_t r = (u - q * 100ULL) * 2ULL;
        u = q;
        p -= 2;
        p[0] = dec_pairs[r];
        p[1] = dec_pairs[r + 1];
    }
    if (u >= 10ULL) {
        uint64_t r = u * 2ULL;
        p -= 2;
        p[0] = dec_pairs[r];
        p[1] = dec_pairs[r + 1];
    } else {
        *--p = (char)('0' + u);
    }
    if (neg) {
        *--p = '-';
    }
    size_t len = (size_t)((tmp + 32) - p);
    copy_bytes(out, p, len);
    return len;
}

#ifdef FAST_RT_TRACK
static void tracked_finish(int error) {
    char line[384];
    size_t len = 0;
#define FIELD(key, val) do { \
    copy_bytes(line + len, key, sizeof(key) - 1); \
    len += sizeof(key) - 1; \
    len += format_int(val, line + len); \
} while (0)
    FIELD("FASTHS_METRICS {\"allocations\":", stats.allocations);
    FIELD(",\"inline_allocations\":", stats.inline_allocations);
    FIELD(",\"region_peak_bytes\":", stats.peak);
    FIELD(",\"region_max_depth\":", stats.depth);
    FIELD(",\"stack_sample_bytes\":", stats.stack_sample);
    FIELD(",\"errors\":", error);
#undef FIELD
    line[len++] = '}';
    line[len++] = '\n';
    write_all(2, line, len);
}
#endif

void fast_rt_put_str(int64_t fd, const char *p, int64_t len) {
    if (len > 0) {
        fd_write_buf((int)fd, p, (size_t)len);
    }
}

void fast_rt_put_char(int64_t fd, int64_t c) {
    uint64_t u = (uint64_t)c;
    if (__builtin_expect(u < 0x80u, 1)) {
        char ch = (char)u;
        fd_write_buf((int)fd, &ch, 1);
        return;
    }
    char buf[4];
    size_t n = 0;
    if (u < 0x800u) {
        buf[0] = (char)(0xC0u | (u >> 6));
        buf[1] = (char)(0x80u | (u & 0x3Fu));
        n = 2;
    } else if (u < 0x10000u) {
        buf[0] = (char)(0xE0u | (u >> 12));
        buf[1] = (char)(0x80u | ((u >> 6) & 0x3Fu));
        buf[2] = (char)(0x80u | (u & 0x3Fu));
        n = 3;
    } else if (u <= 0x10FFFFu) {
        buf[0] = (char)(0xF0u | (u >> 18));
        buf[1] = (char)(0x80u | ((u >> 12) & 0x3Fu));
        buf[2] = (char)(0x80u | ((u >> 6) & 0x3Fu));
        buf[3] = (char)(0x80u | (u & 0x3Fu));
        n = 4;
    } else {
        buf[0] = (char)0xEF; buf[1] = (char)0xBF; buf[2] = (char)0xBD;
        n = 3;
    }
    fd_write_buf((int)fd, buf, n);
}

void fast_rt_put_int(int64_t fd, int64_t x) {
    char buf[32];
    size_t len = format_int(x, buf);
    fd_write_buf((int)fd, buf, len);
}

void fast_rt_print_int(int64_t x) {
    char buf[33];
    size_t len = format_int(x, buf);
    buf[len++] = '\n';
    fd_write_buf(1, buf, len);
}

/* Stdin integer reader */
#ifdef FASTHS_WIN_KERNELS
__attribute__((optnone))
#endif
static int next_char(void) {
    if (in_pos >= in_len) {
        int64_t r;
        do {
            r = os_read(0, in_buf, IN_BUF_SIZE);
        } while (r < 0 && errno == EINTR);
        if (r <= 0) {
            return -1;
        }
        in_pos = 0;
        in_len = (size_t)r;
    }
    return (unsigned char)in_buf[in_pos++];
}

static int is_space_ch(int c) {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f';
}

int64_t fast_rt_read_int(void) {
    int c = next_char();
    while (c != -1 && is_space_ch(c)) {
        c = next_char();
    }
    int neg = 0;
    if (c == '-') {
        neg = 1;
        c = next_char();
    } else if (c == '+') {
        c = next_char();
    }
    uint64_t acc = 0;
    int digits = 0;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
    /* next_char already consumed c. Only use whole words from this
       buffer and leave any delimiter for the ordinary scalar loop. */
    while (c >= '0' && c <= '9' && in_len - in_pos >= 7) {
        uint64_t x;
        __builtin_memcpy(&x, in_buf + (in_pos - 1), sizeof x);
        if (((x + UINT64_C(0x4646464646464646)) |
             (x - UINT64_C(0x3030303030303030))) & UINT64_C(0x8080808080808080)) break;
        x -= UINT64_C(0x3030303030303030);
        x = (10*x + (x >> 8)) & UINT64_C(0x00ff00ff00ff00ff);
        x = (100*x + (x >> 16)) & UINT64_C(0x0000ffff0000ffff);
        acc = acc * UINT64_C(100000000) + (x & 0xffff) * 10000 + (x >> 32);
        digits = 1;
        in_pos += 7;
        c = next_char();
    }
#endif
    while (c >= '0' && c <= '9') {
        acc = acc * 10ULL + (uint64_t)(c - '0');
        digits = 1;
        c = next_char();
    }
    if (!digits) {
        fast_rt_panic("readInt: no integer on stdin");
    }
    if (c != -1 && in_pos > 0) {
        in_pos--;
    }
    if (neg) {
        return (int64_t)(0ULL - acc);
    }
    return (int64_t)acc;
}

#include "float.inc"

/* File I/O */
#ifndef _WIN32
static const PathChar *copy_path(const char *p, int64_t len) {
    if (len < 0 || (size_t)len >= PATH_BUF_SIZE) {
        fast_rt_panic("path too long");
    }
    copy_bytes(path_buf, p, (size_t)len);
    path_buf[len] = '\0';
    return path_buf;
}

#define os_open_out(p) open((p), O_WRONLY | O_CREAT | O_TRUNC, 0644)
#define os_open_in(p)  open((p), O_RDONLY)
static int os_open_mode(const PathChar *p, int mode) {
    if (mode == 0) return open(p, O_RDONLY);
    if (mode == 1) return open(p, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (mode == 2) return open(p, O_WRONLY | O_CREAT | O_APPEND, 0644);
    return open(p, O_RDWR | O_CREAT, 0644);
}
#endif

#ifdef FASTHS_WIN_KERNELS
#pragma clang optimize off
#endif
#include "io.inc"

int64_t fast_rt_open_out(const char *p, int64_t len) {
    const PathChar *path = copy_path(p, len);
    int fd = os_open_out(path);
    if (fd < 0) {
        fast_rt_panic("openOut: cannot open file for writing");
    }
    if (!find_or_alloc_slot(fd)) {
        os_close(fd);
        fast_rt_panic("openOut: handle capacity exceeded");
    }
    return (int64_t)fd;
}

void fast_rt_close(int64_t fd64) {
    int fd = (int)fd64;
    for (int i = 0; i < MAX_FD_SLOTS; i++) {
        if (fd_slots[i].used && fd_slots[i].fd == fd) {
            flush_slot(&fd_slots[i]);
            if (fd != 1 && fd != 2) {
                if (last_fd_slot == &fd_slots[i]) last_fd_slot = 0;
                fd_slots[i].used = 0;
                fd_slots[i].fd = -1;
            }
            break;
        }
    }
    if (fd != 1 && fd != 2) {
        os_close(fd);
    }
}

int8_t fast_rt_file_exists(const char *p, int64_t len) {
    const PathChar *path = copy_path(p, len);
    int fd = os_open_in(path);
    if (fd >= 0) {
        os_close(fd);
        return 1;
    }
    return 0;
}

void fast_rt_read_file(FastStr *out, const char *p, int64_t len) {
    const PathChar *path = copy_path(p, len);
    int fd = os_open_in(path);
    if (fd < 0) {
        fast_rt_panic("readFile: cannot open file");
    }
    int64_t sz = os_seek(fd, 0, SEEK_END);
    if (sz < 0) {
        os_close(fd);
        fast_rt_panic("readFile: lseek failed");
    }
    if (os_seek(fd, 0, SEEK_SET) < 0) {
        os_close(fd);
        fast_rt_panic("readFile: lseek rewind failed");
    }
    char *buf = (char *)fast_rt_alloc((int64_t)sz);
    size_t got = 0;
    while (got < (size_t)sz) {
        int64_t r = os_read(fd, buf + got, (size_t)sz - got);
        if (r < 0) {
            if (errno == EINTR) continue;
            os_close(fd);
            fast_rt_panic("readFile: read failed");
        }
        if (r == 0) break;
        got += (size_t)r;
    }
    os_close(fd);
    out->ptr = buf;
    out->len = (int64_t)got;
}

#ifdef FAST_FILE_VIEWS
#include "fileview.inc"
#endif
#ifdef FASTHS_WIN_KERNELS
#pragma clang optimize on
#endif

/* Strings */
int64_t fast_rt_str_at(const char *p, int64_t len, int64_t idx) {
    if (idx < 0 || idx >= len) {
        fast_rt_panic("strAt: index out of bounds");
    }
    return (int64_t)(unsigned char)p[idx];
}

void fast_rt_str_slice(FastStr *out, const char *p, int64_t len, int64_t off, int64_t slen) {
    if (off < 0 || slen < 0 || off > len || slen > len - off) {
        fast_rt_panic("strSlice: bounds out of range");
    }
    out->ptr = p + off;
    out->len = slen;
}

int8_t fast_rt_str_eq(const char *p1, int64_t l1, const char *p2, int64_t l2) {
    if (l1 < 0 || l2 < 0) fast_rt_panic("strEq: invalid length");
    if (l1 != l2) return 0;
    if (p1 == p2) return 1;
    size_t n = (size_t)l1, i = 0;
    for (; i + 8u <= n; i += 8u) {
        if (((const FastU64U *)(p1 + i))->v != ((const FastU64U *)(p2 + i))->v) return 0;
    }
    for (; i < n; i++) {
        if (p1[i] != p2[i]) return 0;
    }
    return 1;
}

int64_t fast_rt_str_cmp(const char *p1, int64_t l1, const char *p2, int64_t l2) {
    if (l1 < 0 || l2 < 0) fast_rt_panic("strCmp: invalid length");
    if (p1 == p2) return (l1 < l2) ? -1 : (l1 > l2 ? 1 : 0);
    size_t n = (size_t)((l1 < l2) ? l1 : l2), i = 0;
    for (; i + 8u <= n; i += 8u) {
        uint64_t a = ((const FastU64U *)(p1 + i))->v;
        uint64_t b = ((const FastU64U *)(p2 + i))->v;
        if (a != b) {
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
            return (__builtin_bswap64(a) < __builtin_bswap64(b)) ? -1 : 1;
#else
            break;
#endif
        }
    }
    for (; i < n; i++) {
        unsigned char a = (unsigned char)p1[i];
        unsigned char b = (unsigned char)p2[i];
        if (a != b) return (a < b) ? -1 : 1;
    }
    if (l1 < l2) return -1;
    if (l1 > l2) return 1;
    return 0;
}

void fast_rt_str_append(FastStr *out, const char *p1, int64_t l1, const char *p2, int64_t l2) {
    if (l1 < 0 || l2 < 0) fast_rt_panic("strAppend: invalid length");
    if (l2 > INT64_MAX - l1) fast_rt_panic("strAppend: length overflow");
    int64_t tot = l1 + l2;
    char *buf = (char *)fast_alloc_inline(tot);
    if (l1 > 0) copy_bytes(buf, p1, (size_t)l1);
    if (l2 > 0) copy_bytes(buf + l1, p2, (size_t)l2);
    out->ptr = buf;
    out->len = tot;
}

void fast_rt_show_int(FastStr *out, int64_t x) {
    char tmp[32];
    size_t len = format_int(x, tmp);
    char *buf = (char *)fast_alloc_inline((int64_t)len);
    copy_bytes(buf, tmp, len);
    out->ptr = buf;
    out->len = (int64_t)len;
}

void fast_rt_str_alloc(FastStr *out, int64_t len) {
    if (len < 0) fast_rt_panic("strAlloc: negative length");
    char *buf = (char *)fast_alloc_inline(len);
    out->ptr = buf;
    out->len = len;
}

/* A checked Str can be a slice of a live outer-region allocation. Bounds
   come from the Str itself. Raw external addresses are not Str builders. */
static inline __attribute__((always_inline)) void check_writable_str(const char *p, int64_t len) {
    uintptr_t offset = (uintptr_t)p - (uintptr_t)fast_pool;
    if (!fast_rt_region_depth || offset > (uintptr_t)(fast_rt_cur_ptr - fast_pool) ||
        (uint64_t)len > (uintptr_t)(fast_rt_cur_ptr - fast_pool) - offset)
        fast_rt_panic("Str destination outside active regions");
}

void fast_rt_str_poke(const char *p, int64_t len, int64_t idx, int64_t ch) {
    if (idx < 0 || idx >= len) {
        fast_rt_panic("strPoke: index out of bounds");
    }
    check_writable_str(p, len);
    ((char *)p)[idx] = (char)(ch & 0xFF);
}

void fast_rt_str_copy(const char *dp, int64_t dlen, int64_t off, const char *sp, int64_t slen) {
    if (off < 0 || slen < 0 || off > dlen || slen > dlen - off) {
        fast_rt_panic("strCopy: bounds out of range");
    }
    if (slen > 0) {
        check_writable_str(dp, dlen);
        move_bytes((char *)dp + off, sp, (size_t)slen);
    }
}

#include "binary.inc"
#include "simd.inc"
#include "linear.inc"
#include "media.inc"
#include "columns.inc"
#if defined(__clang__) && defined(_MSC_VER) && defined(_M_X64)
#include "wide.inc"
#endif

/* Immutable length, then n eight-byte words. No concurrent access is
   possible before publication. LLVM emits all subsequent accesses as
   aligned atomics. No separate heap or finalizer is needed. */
int64_t *fast_rt_atomic_new(int64_t n, int64_t initial) {
    if (n <= 0 || n > INT64_MAX / 8 - 1) fast_rt_panic("invalid atomic array length");
    int64_t *p = fast_alloc_inline((n + 1) * 8);
    p[0] = n;
    for (int64_t i = 1; i <= n; ++i) p[i] = initial;
    return p;
}

/* Args and environment */
int64_t fast_rt_arg_count(void) {
    return (int64_t)g_argc;
}

void fast_rt_arg_at(FastStr *out, int64_t idx) {
    if (idx < 0 || idx >= (int64_t)g_argc) {
        fast_rt_panic("argAt: index out of bounds");
    }
#ifdef _WIN32
    win_load_args();
#endif
    const char *s = g_argv[idx];
    out->ptr = s;
    out->len = (int64_t)cstr_len(s);
}

#ifndef _WIN32
static const char *lookup_env(const char *name, int64_t len) {
    if (!environ || len < 0) return 0;
    for (char **e = environ; *e; e++) {
        const char *entry = *e;
        int64_t i = 0;
        while (i < len && entry[i] != '\0' && entry[i] == name[i]) {
            i++;
        }
        if (i == len && entry[len] == '=') {
            return entry + len + 1;
        }
    }
    return 0;
}

#endif

int8_t fast_rt_env_has(const char *p, int64_t len) {
    return lookup_env(p, len) ? 1 : 0;
}

void fast_rt_env_get(FastStr *out, const char *p, int64_t len) {
    const char *v = lookup_env(p, len);
    if (!v) {
        out->ptr = "";
        out->len = 0;
        return;
    }
    out->ptr = v;
    out->len = (int64_t)cstr_len(v);
}

/* Collect subprocess arguments without invoking a shell. */
void fast_rt_proc_reset(void) {
    proc_buf_pos = 0;
    proc_argc = 0;
    proc_argv[0] = 0;
}

void fast_rt_proc_arg(const char *p, int64_t len) {
    if (len < 0) fast_rt_panic("procArg: negative length");
    if (proc_argc >= PROC_MAX_ARGS) {
        fast_rt_panic("procArg: too many arguments");
    }
    if ((size_t)len + 1u > PROC_BUF_SIZE - proc_buf_pos) {
        fast_rt_panic("procArg: argument buffer overflow");
    }
    char *dst = proc_buf + proc_buf_pos;
    if (len > 0) copy_bytes(dst, p, (size_t)len);
    dst[len] = '\0';
    proc_buf_pos += (size_t)len + 1u;
    proc_argv[proc_argc++] = dst;
    proc_argv[proc_argc] = 0;
}

#ifndef _WIN32
static int has_slash(const char *s) {
    for (size_t i = 0; s[i] != '\0'; i++) {
        if (s[i] == '/') return 1;
    }
    return 0;
}

#endif

int64_t fast_rt_proc_run(void) {
    if (proc_argc <= 0) {
        fast_rt_panic("system: empty command");
    }
    fast_rt_flush();
#ifdef _WIN32
    return win_run_process();
#else
    pid_t pid = fork();
    if (pid < 0) {
        fast_rt_panic("system: fork failed");
    }
    if (pid == 0) {
        const char *prog = proc_argv[0];
        if (has_slash(prog)) {
            execve(prog, proc_argv, environ);
            _exit(127);
        }
        const char *path_env = lookup_env("PATH", 4);
        if (!path_env) path_env = "/usr/bin:/bin";
        size_t prog_len = cstr_len(prog);
        size_t i = 0;
        while (1) {
            size_t start = i;
            while (path_env[i] != '\0' && path_env[i] != ':') i++;
            size_t dir_len = i - start;
            if (dir_len == 0) {
                if (prog_len + 2u < PATH_BUF_SIZE) {
                    exec_path_buf[0] = '.';
                    exec_path_buf[1] = '/';
                    copy_bytes(exec_path_buf + 2, prog, prog_len);
                    exec_path_buf[2 + prog_len] = '\0';
                    execve(exec_path_buf, proc_argv, environ);
                }
            } else if (dir_len + 1u + prog_len + 1u < PATH_BUF_SIZE) {
                copy_bytes(exec_path_buf, path_env + start, dir_len);
                exec_path_buf[dir_len] = '/';
                copy_bytes(exec_path_buf + dir_len + 1, prog, prog_len);
                exec_path_buf[dir_len + 1 + prog_len] = '\0';
                execve(exec_path_buf, proc_argv, environ);
            }
            if (path_env[i] == '\0') break;
            i++;
        }
        _exit(127);
    }
    int status = 0;
    pid_t w;
    do {
        w = waitpid(pid, &status, 0);
    } while (w < 0 && errno == EINTR);
    if (w < 0) {
        fast_rt_panic("system: waitpid failed");
    }
    if (WIFEXITED(status)) {
        return (int64_t)WEXITSTATUS(status);
    }
    if (WIFSIGNALED(status)) {
        return (int64_t)(128 + WTERMSIG(status));
    }
    return 1;
#endif
}
