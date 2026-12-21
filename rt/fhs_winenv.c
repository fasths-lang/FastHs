#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif

/* Compiler-only helper for zero-config Windows MSVC / Windows SDK discovery.
   Linked only into bin/fhs (never into user programs or rt/fastrt.o).
   When LIB or INCLUDE is unset (e.g. a fresh PowerShell or cmd.exe without
   vcvars64.bat), discovers the latest installed MSVC toolset and Windows 10/11
   SDK using Win32 FindFirstFileW and populates LIB / INCLUDE for child clang. */
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdint.h>

static int win_msvc_probed;

static size_t wstr_len(const wchar_t *s) {
    size_t n = 0;
    while (s[n]) n++;
    return n;
}

static int wstr_append(wchar_t *dst, size_t cap, const wchar_t *src) {
    size_t d = wstr_len(dst), s = wstr_len(src);
    if (d + s + 1 > cap) return 0;
    for (size_t i = 0; i <= s; i++) dst[d + i] = src[i];
    return 1;
}

static int win_path_exists(const wchar_t *p) {
    return GetFileAttributesW(p) != INVALID_FILE_ATTRIBUTES;
}

static int win_ver_cmp(const wchar_t *a, const wchar_t *b) {
    while (*a || *b) {
        if (*a >= L'0' && *a <= L'9' && *b >= L'0' && *b <= L'9') {
            uint64_t va = 0, vb = 0;
            while (*a >= L'0' && *a <= L'9') va = va * 10 + (uint64_t)(*a++ - L'0');
            while (*b >= L'0' && *b <= L'9') vb = vb * 10 + (uint64_t)(*b++ - L'0');
            if (va != vb) return va < vb ? -1 : 1;
        } else {
            if (*a != *b) return *a < *b ? -1 : 1;
            if (*a) { a++; b++; }
        }
    }
    return 0;
}

static int win_find_latest_msvc_dir(const wchar_t *msvc_tools, wchar_t *best_ver, size_t vcap,
                                    wchar_t *best_root, size_t rcap) {
    wchar_t pat[MAX_PATH];
    pat[0] = 0;
    if (!wstr_append(pat, MAX_PATH, msvc_tools) || !wstr_append(pat, MAX_PATH, L"\\*")) return 0;
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(pat, &fd);
    if (h == INVALID_HANDLE_VALUE) return 0;
    int found = 0;
    do {
        if (!(fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)) continue;
        if (fd.cFileName[0] == L'.') continue;
        wchar_t cand[MAX_PATH], check[MAX_PATH];
        cand[0] = 0;
        if (!wstr_append(cand, MAX_PATH, msvc_tools) || !wstr_append(cand, MAX_PATH, L"\\") ||
            !wstr_append(cand, MAX_PATH, fd.cFileName)) continue;
        check[0] = 0;
        if (!wstr_append(check, MAX_PATH, cand) ||
            !wstr_append(check, MAX_PATH, L"\\lib\\x64\\msvcrt.lib")) continue;
        if (!win_path_exists(check)) continue;
        if (!best_ver[0] || win_ver_cmp(fd.cFileName, best_ver) > 0) {
            best_ver[0] = 0;
            best_root[0] = 0;
            wstr_append(best_ver, vcap, fd.cFileName);
            wstr_append(best_root, rcap, cand);
            found = 1;
        }
    } while (FindNextFileW(h, &fd));
    FindClose(h);
    return found;
}

static void win_scan_vs_root(const wchar_t *vs_root, wchar_t *best_ver, size_t vcap,
                             wchar_t *best_root, size_t rcap) {
    wchar_t pat1[MAX_PATH];
    pat1[0] = 0;
    if (!wstr_append(pat1, MAX_PATH, vs_root) || !wstr_append(pat1, MAX_PATH, L"\\*")) return;
    WIN32_FIND_DATAW fd1;
    HANDLE h1 = FindFirstFileW(pat1, &fd1);
    if (h1 == INVALID_HANDLE_VALUE) return;
    do {
        if (!(fd1.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) || fd1.cFileName[0] == L'.') continue;
        wchar_t pat2[MAX_PATH];
        pat2[0] = 0;
        if (!wstr_append(pat2, MAX_PATH, vs_root) || !wstr_append(pat2, MAX_PATH, L"\\") ||
            !wstr_append(pat2, MAX_PATH, fd1.cFileName) || !wstr_append(pat2, MAX_PATH, L"\\*")) continue;
        WIN32_FIND_DATAW fd2;
        HANDLE h2 = FindFirstFileW(pat2, &fd2);
        if (h2 == INVALID_HANDLE_VALUE) continue;
        do {
            if (!(fd2.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) || fd2.cFileName[0] == L'.') continue;
            wchar_t msvc[MAX_PATH];
            msvc[0] = 0;
            if (!wstr_append(msvc, MAX_PATH, vs_root) || !wstr_append(msvc, MAX_PATH, L"\\") ||
                !wstr_append(msvc, MAX_PATH, fd1.cFileName) || !wstr_append(msvc, MAX_PATH, L"\\") ||
                !wstr_append(msvc, MAX_PATH, fd2.cFileName) ||
                !wstr_append(msvc, MAX_PATH, L"\\VC\\Tools\\MSVC")) continue;
            win_find_latest_msvc_dir(msvc, best_ver, vcap, best_root, rcap);
        } while (FindNextFileW(h2, &fd2));
        FindClose(h2);
    } while (FindNextFileW(h1, &fd1));
    FindClose(h1);
}

static void win_scan_sdk_root(const wchar_t *kit_root, wchar_t *best_ver, size_t vcap,
                              wchar_t *best_kit, size_t kcap) {
    wchar_t pat[MAX_PATH];
    pat[0] = 0;
    if (!wstr_append(pat, MAX_PATH, kit_root) || !wstr_append(pat, MAX_PATH, L"\\Lib\\*")) return;
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(pat, &fd);
    if (h == INVALID_HANDLE_VALUE) return;
    do {
        if (!(fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) || fd.cFileName[0] == L'.') continue;
        wchar_t chk1[MAX_PATH], chk2[MAX_PATH];
        chk1[0] = 0; chk2[0] = 0;
        if (!wstr_append(chk1, MAX_PATH, kit_root) || !wstr_append(chk1, MAX_PATH, L"\\Lib\\") ||
            !wstr_append(chk1, MAX_PATH, fd.cFileName) || !wstr_append(chk1, MAX_PATH, L"\\ucrt\\x64\\ucrt.lib")) continue;
        if (!wstr_append(chk2, MAX_PATH, kit_root) || !wstr_append(chk2, MAX_PATH, L"\\Lib\\") ||
            !wstr_append(chk2, MAX_PATH, fd.cFileName) || !wstr_append(chk2, MAX_PATH, L"\\um\\x64\\kernel32.lib")) continue;
        if (!win_path_exists(chk1) || !win_path_exists(chk2)) continue;
        if (!best_ver[0] || win_ver_cmp(fd.cFileName, best_ver) > 0) {
            best_ver[0] = 0;
            best_kit[0] = 0;
            wstr_append(best_ver, vcap, fd.cFileName);
            wstr_append(best_kit, kcap, kit_root);
        }
    } while (FindNextFileW(h, &fd));
    FindClose(h);
}

void fhs_ensure_msvc_env(void) {
    if (win_msvc_probed) return;
    win_msvc_probed = 1;
    wchar_t probe[4];
    int has_lib = GetEnvironmentVariableW(L"LIB", probe, 4) > 0;
    int has_inc = GetEnvironmentVariableW(L"INCLUDE", probe, 4) > 0;
    if (has_lib && has_inc) return;

    const wchar_t *pf_vars[2] = { L"ProgramFiles", L"ProgramFiles(x86)" };
    wchar_t msvc_ver[64] = {0}, msvc_root[MAX_PATH] = {0};
    wchar_t sdk_ver[64] = {0}, sdk_kit[MAX_PATH] = {0};

    for (int i = 0; i < 2; i++) {
        wchar_t pf[MAX_PATH];
        DWORD n = GetEnvironmentVariableW(pf_vars[i], pf, MAX_PATH);
        if (n == 0 || n >= MAX_PATH) continue;
        wchar_t vs_dir[MAX_PATH], kit_dir[MAX_PATH];
        vs_dir[0] = 0;
        if (wstr_append(vs_dir, MAX_PATH, pf) && wstr_append(vs_dir, MAX_PATH, L"\\Microsoft Visual Studio")) {
            win_scan_vs_root(vs_dir, msvc_ver, 64, msvc_root, MAX_PATH);
        }
        kit_dir[0] = 0;
        if (wstr_append(kit_dir, MAX_PATH, pf) && wstr_append(kit_dir, MAX_PATH, L"\\Windows Kits\\10")) {
            win_scan_sdk_root(kit_dir, sdk_ver, 64, sdk_kit, MAX_PATH);
        }
    }

    if (!msvc_root[0] || !sdk_kit[0]) return;
    if (!has_lib) {
        wchar_t lib_val[MAX_PATH * 4];
        lib_val[0] = 0;
        if (wstr_append(lib_val, MAX_PATH * 4, msvc_root) &&
            wstr_append(lib_val, MAX_PATH * 4, L"\\lib\\x64;") &&
            wstr_append(lib_val, MAX_PATH * 4, sdk_kit) &&
            wstr_append(lib_val, MAX_PATH * 4, L"\\Lib\\") &&
            wstr_append(lib_val, MAX_PATH * 4, sdk_ver) &&
            wstr_append(lib_val, MAX_PATH * 4, L"\\ucrt\\x64;") &&
            wstr_append(lib_val, MAX_PATH * 4, sdk_kit) &&
            wstr_append(lib_val, MAX_PATH * 4, L"\\Lib\\") &&
            wstr_append(lib_val, MAX_PATH * 4, sdk_ver) &&
            wstr_append(lib_val, MAX_PATH * 4, L"\\um\\x64")) {
            SetEnvironmentVariableW(L"LIB", lib_val);
        }
    }
    if (!has_inc) {
        wchar_t inc_val[MAX_PATH * 5];
        inc_val[0] = 0;
        if (wstr_append(inc_val, MAX_PATH * 5, msvc_root) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\include;") &&
            wstr_append(inc_val, MAX_PATH * 5, sdk_kit) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\Include\\") &&
            wstr_append(inc_val, MAX_PATH * 5, sdk_ver) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\ucrt;") &&
            wstr_append(inc_val, MAX_PATH * 5, sdk_kit) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\Include\\") &&
            wstr_append(inc_val, MAX_PATH * 5, sdk_ver) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\um;") &&
            wstr_append(inc_val, MAX_PATH * 5, sdk_kit) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\Include\\") &&
            wstr_append(inc_val, MAX_PATH * 5, sdk_ver) &&
            wstr_append(inc_val, MAX_PATH * 5, L"\\shared")) {
            SetEnvironmentVariableW(L"INCLUDE", inc_val);
        }
    }
}
#else
void fhs_ensure_msvc_env(void) {}
#endif

#ifdef __linux__
#include <sys/resource.h>

#if defined(__x86_64__) || defined(__aarch64__)
#include <signal.h>
#include <stdint.h>
#include <sys/auxv.h>
#include <ucontext.h>
#include <unistd.h>

/* The self-hosted compiler runs on the original, downward-growing Linux
   process stack. Keep its emergency stack and handler out of applications.
   Only a synchronous, unmapped fault just across the finite stack limit
   with the saved SP there as well can be reported as exhaustion. */
_Alignas(16) static unsigned char fhs_emergency_stack[64u * 1024u];
static uintptr_t fhs_stack_bottom;

static void fhs_stack_fault(int sig, siginfo_t *info, void *context) {
    const ucontext_t *uc = context;
#if defined(__x86_64__)
    uintptr_t sp = (uintptr_t)uc->uc_mcontext.gregs[REG_RSP];
#else
    uintptr_t sp = (uintptr_t)uc->uc_mcontext.sp;
#endif
    uintptr_t address = (uintptr_t)info->si_addr;
    const uintptr_t frame = 65536u; /* compiler MIR per-frame limit */
    if (info->si_code == SEGV_MAPERR &&
        address < fhs_stack_bottom && fhs_stack_bottom - address <= frame &&
        (sp < address ? address - sp : sp - address) <= frame) {
        static const char msg[] = "fhs: compiler stack exhausted\n";
        (void)write(STDERR_FILENO, msg, sizeof(msg) - 1);
        _exit(1);
    }
    /* SA_RESETHAND has restored SIG_DFL. Preserve unrelated failures as
       signals, including an explicitly raised SIGSEGV. */
    (void)raise(sig);
}

static void fhs_install_stack_guard(rlim_t limit) {
    if (limit == RLIM_INFINITY) return;
    /* Linux puts the terminating byte of AT_EXECFN in the top stack page.
       Using it avoids guessing the size of argv, the environment and auxv. */
    uintptr_t end = (uintptr_t)getauxval(AT_EXECFN);
    uintptr_t page = (uintptr_t)getauxval(AT_PAGESZ);
    if (!end || !page) return;
    while (*(const char *)end) end++;
    uintptr_t top = (end + page) & ~(page - 1);
    if (limit >= top) return;
    fhs_stack_bottom = top - limit;

    struct sigaction previous;
    stack_t current;
    if (sigaction(SIGSEGV, NULL, &previous) != 0 || previous.sa_handler != SIG_DFL ||
        sigaltstack(NULL, &current) != 0 || !(current.ss_flags & SS_DISABLE)) return;
    stack_t emergency = {.ss_sp = fhs_emergency_stack, .ss_size = sizeof(fhs_emergency_stack)};
    struct sigaction action = {.sa_sigaction = fhs_stack_fault,
                               .sa_flags = SA_SIGINFO | SA_ONSTACK | SA_RESETHAND};
    sigemptyset(&action.sa_mask);
    if (sigaltstack(&emergency, NULL) != 0 || sigaction(SIGSEGV, &action, NULL) != 0) {
        static const char msg[] = "fhs: cannot install compiler stack guard\n";
        (void)write(STDERR_FILENO, msg, sizeof(msg) - 1);
        _exit(1);
    }
}
#endif

/* The recursive lexer can exhaust the usual 8 MiB Linux stack when a
   standalone fhs invocation loads the FFI and tensor modules. Match the
   compiler stack on macOS and Windows, respecting the caller's hard limit.
   This helper is absent from the generated application. */
__attribute__((constructor)) static void fhs_compiler_stack(void) {
    struct rlimit lim;
    const rlim_t wanted = 256u * 1024u * 1024u;
    if (getrlimit(RLIMIT_STACK, &lim) == 0 && lim.rlim_cur < wanted) {
        lim.rlim_cur = lim.rlim_max < wanted ? lim.rlim_max : wanted;
        (void)setrlimit(RLIMIT_STACK, &lim);
    }
#if defined(__x86_64__) || defined(__aarch64__)
    if (getrlimit(RLIMIT_STACK, &lim) == 0) fhs_install_stack_guard(lim.rlim_cur);
#endif
}
#endif

/* Distinguish Intel and Apple Silicon without embedding the build host in
   the bootstrap seed. This helper is linked only into the compiler. */
#include <stdint.h>
extern int64_t fast_rt_region_available(void);
int64_t fhs_verifier_space(void) {
    return fast_rt_region_available();
}

int64_t fhs_target_x64(int64_t unused) {
    (void)unused;
#if defined(__x86_64__) || defined(_M_X64)
    return 1;
#else
    return 0;
#endif
}
