/* Linux runtime microbenchmark. Count read(2) via --wrap, no runtime hooks. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

typedef struct { const char *ptr; int64_t len; } FastStr;
extern unsigned char *fast_rt_cur_ptr;
extern void fast_rt_init(int32_t, char **);
extern void fast_rt_region_enter(int64_t);
extern void fast_rt_region_exit(void);
extern int64_t fast_rt_open_mode(const char *, int64_t, int64_t);
extern void fast_rt_close(int64_t);
extern void fast_rt_h_get_line(FastStr *, int64_t);
extern void fast_rt_h_get_contents(FastStr *, int64_t);
extern int64_t fast_rt_h_get_char(int64_t);
extern void fast_rt_h_set_buf(int64_t, int64_t, int64_t);

static uint64_t reads;
extern ssize_t __real_read(int, void *, size_t);
ssize_t __wrap_read(int fd, void *buf, size_t len) {
    reads++;
    return __real_read(fd, buf, len);
}

static uint64_t nanos(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts)) abort();
    return (uint64_t)ts.tv_sec * 1000000000 + ts.tv_nsec;
}

static uint64_t mix(uint64_t h, uint64_t v) {
    return (h ^ v) * UINT64_C(1099511628211);
}

int fast_main(int32_t argc, char **argv) {
    if (argc != 4) return 2;
    fast_rt_init(argc, argv);
    fast_rt_region_enter(64 << 20);
    unsigned char *start = fast_rt_cur_ptr;
    int64_t fd = fast_rt_open_mode(argv[1], (int64_t)strlen(argv[1]), 0);
    if (fd < 0) return 3;
    int block = atoi(argv[3]);
    if (block >= 0) fast_rt_h_set_buf(fd, block ? 2 : 0, block);
    uint64_t hash = 0, count = 0, t = nanos();
    if (argv[2][0] == 'c') {
        int64_t ch;
        while ((ch = fast_rt_h_get_char(fd)) >= 0) {
            hash = mix(hash, (uint64_t)ch);
            count++;
        }
        if (ch != -1) return 4;
    } else {
        int lines = argv[2][0] == 'l';
        for (;;) {
            FastStr s;
            if (lines) fast_rt_h_get_line(&s, fd);
            else fast_rt_h_get_contents(&s, fd);
            if (s.len < 0) break;
            count++;
            hash = mix(hash, (uint64_t)s.len);
            for (int64_t i = 0; i < s.len; i++) hash = mix(hash, (unsigned char)s.ptr[i]);
            if (!lines) break;
        }
    }
    uint64_t elapsed = nanos() - t;
    printf("%"PRIu64" %"PRIu64" %td %"PRIu64" %"PRIu64"\n",
           count, hash, fast_rt_cur_ptr - start, reads, elapsed);
    fast_rt_close(fd);
    fast_rt_region_exit();
    return 0;
}
