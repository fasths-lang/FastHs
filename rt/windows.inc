/* Windows x64, UTF-8 at the FastHs boundary and UTF-16 at the OS boundary. */
#include <share.h>

typedef wchar_t PathChar;
#define WIN_WCHARS 32768
static wchar_t win_wide[WIN_WCHARS];
static wchar_t **win_argv;
static wchar_t **win_env;
static char **win_env_utf8;

int wmain(int argc, wchar_t **argv, wchar_t **envp) {
    win_argv = argv;
    win_env = envp;
    /* Keep pipes, redirected files and LLVM output byte-exact. */
    for (int fd = 0; fd < 3; fd++) _setmode(fd, _O_BINARY);
    return run_main(argc, 0);
}

static size_t to_wide(const char *p, int64_t len) {
    if (len < 0 || len > INT32_MAX) fast_rt_panic("invalid UTF-8 length");
    int count = 0;
    if (len > 0) {
        count = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, p, (int)len, win_wide, WIN_WCHARS - 1);
        if (!count) fast_rt_panic("invalid or oversized UTF-8 path or argument");
    }
    win_wide[count] = 0;
    return (size_t)count;
}

static const PathChar *copy_path(const char *p, int64_t len) {
    to_wide(p, len);
    return win_wide;
}

static int win_open(const PathChar *path, int flags) {
    int fd;
    if (_wsopen_s(&fd, path, flags | _O_BINARY | _O_NOINHERIT, _SH_DENYNO, _S_IREAD | _S_IWRITE))
        return -1;
    return fd;
}
#define os_open_in(p)  win_open((p), _O_RDONLY)
#define os_open_out(p) win_open((p), _O_WRONLY | _O_CREAT | _O_TRUNC)
static int os_open_mode(const PathChar *p, int mode) {
    if (mode == 0) return win_open(p, _O_RDONLY);
    if (mode == 1) return win_open(p, _O_WRONLY | _O_CREAT | _O_TRUNC);
    if (mode == 2) return win_open(p, _O_WRONLY | _O_CREAT | _O_APPEND);
    return win_open(p, _O_RDWR | _O_CREAT);
}
#define os_close       _close
#define os_seek        _lseeki64
#define os_read(fd, p, n)  _read((fd), (p), (unsigned)((n) > INT32_MAX ? INT32_MAX : (n)))
#define os_write(fd, p, n) _write((fd), (p), (unsigned)((n) > INT32_MAX ? INT32_MAX : (n)))

#ifdef FAST_WIN_DYNAMIC_POOL
/* A PE image cannot contain the compiler's 4 GiB pool. Reserve once and
   commit only as its high-water mark grows; region reuse needs no OS call. */
static size_t win_committed;

static void win_reserve_pool(void) {
    if (!fast_pool) {
        fast_pool = VirtualAlloc(0, FAST_POOL_SIZE, MEM_RESERVE, PAGE_NOACCESS);
        if (!fast_pool) fast_rt_panic("cannot reserve region pool");
    }
}

static void win_commit_pool(size_t end) {
    if (end <= win_committed) return;
    win_reserve_pool();
    size_t limit = (end + 65535u) & ~(size_t)65535u;
    if (limit > FAST_POOL_SIZE) limit = FAST_POOL_SIZE;
    if (!VirtualAlloc(fast_pool + win_committed, limit - win_committed, MEM_COMMIT, PAGE_READWRITE))
        fast_rt_panic("cannot commit region pool");
    win_committed = limit;
}

#endif

/* Keep borrowed FastHs strings stable, including when called outside a
   region. Each OS-provided vector is converted at most once per process. */
static char **utf8_vector(wchar_t **wide) {
    size_t count = 0, bytes = 0;
    while (wide[count]) {
        int n = WideCharToMultiByte(CP_UTF8, 0, wide[count++], -1, 0, 0, 0, 0);
        if (!n) fast_rt_panic("cannot encode process strings");
        bytes += (size_t)n;
    }
    size_t table = (count + 1) * sizeof(char *);
    char **v = VirtualAlloc(0, table + bytes, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
    if (!v) fast_rt_panic("cannot store process strings");
    char *dst = (char *)v + table;
    for (size_t i = 0; i < count; i++) {
        v[i] = dst;
        int n = WideCharToMultiByte(CP_UTF8, 0, wide[i], -1, dst,
                                    bytes > INT32_MAX ? INT32_MAX : (int)bytes, 0, 0);
        if (!n) fast_rt_panic("cannot encode process strings");
        bytes -= (size_t)n;
        dst += n;
    }
    v[count] = 0;
    return v;
}

static void win_load_args(void) {
    if (!g_argv) g_argv = utf8_vector(win_argv);
}

static const char *lookup_env(const char *p, int64_t len) {
    size_t n = to_wide(p, len);
    if (!n) return 0;
    for (size_t i = 0; win_env[i]; i++) {
        const wchar_t *entry = win_env[i];
        size_t k = 0;
        while (entry[k] && entry[k] != L'=') k++;
        if (k != n || entry[k] != L'=' ||
            CompareStringOrdinal(entry, (int)k, win_wide, (int)n, TRUE) != CSTR_EQUAL) continue;
        if (!win_env_utf8) win_env_utf8 = utf8_vector(win_env);
        const char *value = win_env_utf8[i];
        while (*value != '=') value++;
        return value + 1;
    }
    return 0;
}

static wchar_t win_command[WIN_WCHARS];
static void command_char(size_t *pos, wchar_t c) {
    if (*pos >= 32766) fast_rt_panic("system: Windows command line too long");
    win_command[(*pos)++] = c;
}

static int64_t win_run_process(void) {
    size_t pos = 0;
    for (int i = 0; i < proc_argc; i++) {
        to_wide(proc_argv[i], (int64_t)cstr_len(proc_argv[i]));
        if (i) command_char(&pos, L' ');
        command_char(&pos, L'"');
        /* The CRT treats backslashes specially only before a quote. Double
           trailing backslashes too, since a closing quote follows them. */
        size_t slashes = 0;
        for (const wchar_t *s = win_wide; ; s++) {
            if (*s == L'\\') { slashes++; continue; }
            size_t copies = (*s == L'"' || !*s) ? slashes * 2 : slashes;
            for (size_t j = 0; j < copies; j++) command_char(&pos, L'\\');
            slashes = 0;
            if (!*s) break;
            if (*s == L'"') command_char(&pos, L'\\');
            command_char(&pos, *s);
        }
        command_char(&pos, L'"');
    }
    win_command[pos] = 0;
    static STARTUPINFOW startup = { .cb = sizeof(STARTUPINFOW) };
    PROCESS_INFORMATION child;
    if (!CreateProcessW(0, win_command, 0, 0, TRUE, 0, 0, 0, &startup, &child)) return 127;
    CloseHandle(child.hThread);
    DWORD code;
    if (WaitForSingleObject(child.hProcess, INFINITE) != WAIT_OBJECT_0 ||
        !GetExitCodeProcess(child.hProcess, &code)) fast_rt_panic("system: cannot wait for child");
    CloseHandle(child.hProcess);
    return (int64_t)code;
}
