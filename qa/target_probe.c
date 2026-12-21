/* Link with the actual FastHs runtime. Only the test image wraps read/write. */
#include <errno.h>
#include <fenv.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#if defined(__x86_64__)
#include <xmmintrin.h>
#endif

extern void fast_rt_init(int32_t, char **);
extern int64_t fast_rt_read_int(void);
extern void fast_rt_print_int(int64_t);
extern void fast_rt_panic_str(const char *, int64_t);
extern void fast_rt_exit(int64_t);
extern ssize_t __real_read(int, void *, size_t);
extern ssize_t __real_write(int, const void *, size_t);

static char *rd, *wr;

static ssize_t step(char **plan, size_t len) {
    if (!*plan || !**plan) return (ssize_t)len;
    char *end = NULL;
    long n = strtol(*plan, &end, 10);
    if (end == *plan || (*end && *end != ',') || n < -2) _exit(123);
    *plan = *end ? end+1 : end;
    if (n < 0) {
        errno = n == -1 ? EINTR : EIO;
        return -1;
    }
    return (size_t)n > len ? (ssize_t)len : n;
}

ssize_t __wrap_read(int fd, void *buf, size_t len) {
    ssize_t n = step(&rd,len);
    return n <= 0 ? n : __real_read(fd,buf,(size_t)n);
}

ssize_t __wrap_write(int fd, const void *buf, size_t len) {
    ssize_t n = step(&wr,len);
    return n <= 0 ? n : __real_write(fd,buf,(size_t)n);
}

static int environment(const char *mode) {
    if (!strcmp(mode,"down") && fesetround(FE_DOWNWARD)) return 79;
    int gradual, masked;
#if defined(__x86_64__)
    if (!strcmp(mode,"flush")) _mm_setcsr(_mm_getcsr() | (1u<<15));
    unsigned mxcsr = _mm_getcsr();
    unsigned short control;
    __asm__ volatile("fnstcw %0" : "=m"(control));
    gradual = !(mxcsr & ((1u<<15)|(1u<<6)));
    masked = (mxcsr & 0x1f80u) == 0x1f80u && (control & 63u)==63u;
    int nearest = fegetround() == FE_TONEAREST && !(mxcsr & 0x6000u);
#elif defined(__aarch64__)
    unsigned long fpcr;
    __asm__ volatile("mrs %0, fpcr" : "=r"(fpcr));
    if (!strcmp(mode,"flush")) {
        fpcr |= (1ul<<24);
        __asm__ volatile("msr fpcr, %0" : : "r"(fpcr));
        __asm__ volatile("mrs %0, fpcr" : "=r"(fpcr));
    }
    gradual = !(fpcr & (1ul<<24));
    masked = !(fpcr & 0x9f00ul);
    int nearest = fegetround() == FE_TONEAREST && !(fpcr & (3ul<<22));
#else
#error unsupported probe ISA
#endif
    volatile double x = 0x1p-1022, h = 0.5;
    volatile double tiny = x*h;
    printf("%d %d %d %d\n", nearest, gradual, masked, tiny != 0.0);
    return 0;
}

int fast_main(int argc, char **argv) {
    fast_rt_init(argc,argv);
    if (argc == 2) return environment(argv[1]);
    if (argc != 5) return 80;
    rd = argv[1];
    wr = argv[2];
    int n = atoi(argv[3]);
    for (int i = 0; i < n; ++i) fast_rt_print_int(fast_rt_read_int());
    if (!strcmp(argv[4],"panic")) fast_rt_panic_str("failed",6);
    fast_rt_exit(strtoll(argv[4],NULL,10));
    return 81;
}
