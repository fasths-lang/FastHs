/* Read on the submitting thread before publishing a job. The OS must
   save the vector registers as well as the processor supporting them. */
#include <stdlib.h>
#include <string.h>
#if defined(__x86_64__) || defined(_M_X64)
#include <cpuid.h>
#define FH_X86 1
#else
#define FH_X86 0
#endif

enum Affinity { PIN_OFF, PIN_COMPACT, PIN_SPREAD };
typedef struct {
    int lanes, monitor, rtm;
    enum Affinity pin;
    int fixed, local;
} Features;
static Features features;

static int option_is(const char *s, const char *value) {
    return s && strcmp(s, value) == 0;
}

static int disabled(const char *s) {
    return option_is(s, "off") || option_is(s, "0") || option_is(s, "false");
}

/* Factored out so masks from CPUs and restricted VMs can be tested
   without ever executing a feature-specific instruction. */
static int lane_count(unsigned leaf1, unsigned leaf7, uint64_t xcr0) {
    const unsigned pre = (1u<<0)|(1u<<9)|(1u<<19)|(1u<<20)|(1u<<27)|(1u<<28);
    if ((leaf1 & pre) != pre || (xcr0 & 6) != 6 || !(leaf7 & (1u<<5))) return 2;
    const unsigned wide = (1u<<16)|(1u<<17)|(1u<<28)|(1u<<30)|(1u<<31);
    if ((leaf7 & wide) == wide && (leaf1 & (1u<<12)) && (xcr0 & 224) == 224) return 8;
    return 4;
}

/* Options can only narrow the capabilities advertised by the host.
   Keep policy separate from probing so tests can simulate CPUID masks. */
static Features runtime_features(unsigned basic, unsigned b, unsigned c,
                                 unsigned d, uint64_t state) {
    Features f = {2, 0, 0, PIN_OFF, 0, 0};
    f.fixed = option_is(getenv("FASTHS_SCHED"), "fixed");
    if (disabled(getenv("FASTHS_HW"))) return f;
    f.local = option_is(getenv("FASTHS_NUMA"), "local");
    const char *policy = getenv("FASTHS_AFFINITY");
    if (!disabled(policy)) f.pin = option_is(policy, "compact") ? PIN_COMPACT : PIN_SPREAD;
    const char *cap = getenv("FASTHS_SIMD");
    f.lanes = lane_count(basic, b, state);
    if (option_is(cap, "baseline")) f.lanes = 2;
    if (option_is(cap, "avx2") && f.lanes > 4) f.lanes = 4;
    f.rtm = (b & (1u<<11)) && !(d & (1u<<11)) && !disabled(getenv("FASTHS_STEAL"));
    f.monitor = (c & (1u<<5)) && !disabled(getenv("FASTHS_WAIT"));
    return f;
}

static void detect_features(void) {
    if (features.lanes) return;
    unsigned basic = 0, b = 0, c = 0, d = 0;
    uint64_t state = 0;
#if FH_X86
    if (__get_cpuid_max(0, 0) >= 7) {
        unsigned a;
        __cpuid_count(1,0,a,b,c,d);
        basic = c;
        if (basic & (1u<<27)) {
            __asm__ volatile("xgetbv" : "=a"(a), "=d"(d) : "c"(0));
            state = ((uint64_t)d << 32) | a;
        }
        __cpuid_count(7,0,a,b,c,d);
    }
#endif
    features = runtime_features(basic, b, c, d, state);
}

Range fast_rt_select(Range base, Range avx2, Range wide) {
    detect_features();
    return features.lanes == 8 ? wide : features.lanes == 4 ? avx2 : base;
}

#if FH_X86
/* Only a deque-end claim is transactional.
   No callbacks, publication, waits or system calls inside the transaction.
   An abort (including an always-aborting VM) falls straight through to CAS. */
__attribute__((target("rtm"),noinline))
static unsigned try_rtm_steal(_Atomic unsigned *ends) {
    if ((unsigned)__builtin_ia32_xbegin() != ~0u) return ~0u;
    unsigned old = atomic_load_explicit(ends, memory_order_relaxed);
    unsigned lo = old & 255, hi = old >> 8;
    if (hi != lo) atomic_store_explicit(ends, old - 256, memory_order_relaxed);
    __builtin_ia32_xend();
    return hi == lo ? 0 : hi-1;
}

__attribute__((target("waitpkg"),noinline))
static void monitor_slot(_Atomic uint64_t *flag, uint64_t seen) {
    /* Arm before checking again. A timeout or spurious wakeup simply
       returns to the acquire load in send/receive. No user-adjustable TSC. */
    __builtin_ia32_umonitor((void *)flag);
    if (atomic_load_explicit(flag, memory_order_acquire) == seen) {
        uint64_t end = __builtin_ia32_rdtsc() + 4096;
        __builtin_ia32_umwait(0, (unsigned)(end >> 32), (unsigned)end);
    }
}
#endif

/* Place only helpers and never widen the inherited affinity mask. Prefer
   the caller's other CPUs. Spread traverses the mask with a coprime stride. */
static unsigned placement_index(unsigned id, unsigned count, enum Affinity policy) {
    unsigned step = 1;
    if (policy == PIN_SPREAD && count > 2)
        step = (count & 1) ? count / 2 : (count / 2 + ((count / 2 & 1) ? 2 : 1));
    return id * step % count;
}

#ifdef __linux__
#include <unistd.h>
#include <sys/syscall.h>
#endif
static int current_node(void) {
#ifdef __linux__
#ifdef SYS_getcpu
    unsigned node;
    if (syscall(SYS_getcpu, 0, &node, 0) == 0) return (int)node;
#endif
#elif defined(_WIN32)
    UCHAR node;
    if (GetNumaProcessorNode((UCHAR)GetCurrentProcessorNumber(), &node) && node != 0xff)
        return (int)node;
#endif
    return -1;
}

static int caller_cpu;
static void remember_caller(void) {
    if (features.pin == PIN_OFF) return;
#ifdef __linux__
    caller_cpu = sched_getcpu();
#elif defined(_WIN32)
    caller_cpu = (int)GetCurrentProcessorNumber();
#endif
}

static void place_helper(unsigned id) {
    if (features.pin == PIN_OFF) return;
#ifdef __linux__
    cpu_set_t mask;
    if (sched_getaffinity(0, sizeof mask, &mask)) return;
    if (caller_cpu >= 0 && caller_cpu < CPU_SETSIZE) CPU_CLR(caller_cpu, &mask);
    unsigned count = CPU_COUNT(&mask);
    if (id >= count) return;
    unsigned pick = placement_index(id, count, features.pin);
    for (int cpu = 0; cpu < CPU_SETSIZE; ++cpu) {
        if (!CPU_ISSET(cpu, &mask) || pick-- != 0) continue;
        CPU_ZERO(&mask);
        CPU_SET(cpu, &mask);
        (void)sched_setaffinity(0, sizeof mask, &mask);
        return;
    }
#elif defined(_WIN32)
    DWORD_PTR mask, system;
    if (GetActiveProcessorGroupCount() != 1 ||
        !GetProcessAffinityMask(GetCurrentProcess(), &mask, &system)) return;
    mask &= ~((DWORD_PTR)1 << caller_cpu);
    unsigned count = 0;
    for (DWORD_PTR bits = mask; bits; bits &= bits - 1) ++count;
    if (id >= count) return;
    for (unsigned i = placement_index(id, count, features.pin); i; --i) mask &= mask - 1;
    SetThreadAffinityMask(GetCurrentThread(), mask & (0 - mask));
#else
    (void)id;
#endif
}
