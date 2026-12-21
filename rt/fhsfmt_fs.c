/*
 * fhsfmt_fs.c — Zero-malloc, cross-platform recursive .hs file discovery and
 * stdin reader for the FastHs built-in code formatter (fhsfmt).
 *
 * Linked ONLY into bin/fhsfmt via Haskell 2010 C FFI (rt/fastrt.o stays untouched).
 */

#include <stdint.h>
#include <stddef.h>

#ifdef _WIN32
#include <io.h>
#include <windows.h>
#else
#include <dirent.h>
#include <errno.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

#define FHSFMT_MAX_FILES   4096
#define FHSFMT_PATH_MAX    512
#define FHSFMT_MAX_IGNORES 128
#define FHSFMT_MAX_DEPTH   64

static char fhsfmt_files[FHSFMT_MAX_FILES][FHSFMT_PATH_MAX];
static int  fhsfmt_count = 0;

static char fhsfmt_ignores[FHSFMT_MAX_IGNORES][FHSFMT_PATH_MAX];
static int  fhsfmt_ignore_count = 0;

static void fs_memcpy(char *dst, const char *src, size_t n) {
    for (size_t i = 0; i < n; i++) dst[i] = src[i];
}

static size_t fs_strlen(const char *s) {
    size_t n = 0;
    while (s && s[n]) n++;
    return n;
}

static int fs_strcmp(const char *a, const char *b) {
    while (*a && *a == *b) { a++; b++; }
    return (int)(unsigned char)*a - (int)(unsigned char)*b;
}

static int fs_memeq(const char *a, const char *b, size_t n) {
    for (size_t i = 0; i < n; i++) {
        if (a[i] != b[i]) return 0;
    }
    return 1;
}

static void fs_copy_cstr(char *dst, size_t cap, const char *src, int32_t len) {
    if (len < 0) len = 0;
    if ((size_t)len >= cap) len = (int32_t)(cap - 1);
    fs_memcpy(dst, src, (size_t)len);
    dst[len] = '\0';
}

static void fs_normalize_slashes(char *p) {
    for (size_t i = 0; p[i]; i++) {
        if (p[i] == '\\') p[i] = '/';
    }
    size_t n = fs_strlen(p);
    while (n > 1 && p[n - 1] == '/') {
        p[n - 1] = '\0';
        n--;
    }
}

static int fs_ends_with_hs(const char *name) {
    size_t n = fs_strlen(name);
    return n > 3 && name[n - 3] == '.' && name[n - 2] == 'h' && name[n - 1] == 's';
}

static int fs_is_default_ignored_dir(const char *name) {
    if (name[0] == '.') return 1;
    static const char *ignored[] = {
        "bin", "build", "bootstrap", "dist", "dist-newstyle",
        "target", "node_modules", "_build", NULL
    };
    for (int i = 0; ignored[i]; i++) {
        if (fs_strcmp(name, ignored[i]) == 0) return 1;
    }
    return 0;
}

static const char *fs_strip_dot_slash(const char *p) {
    while (p[0] == '.' && p[1] == '/') p += 2;
    return p;
}

static int fs_is_user_ignored(const char *rel_path, const char *base_name) {
    const char *rp = fs_strip_dot_slash(rel_path);
    size_t rlen = fs_strlen(rp);
    size_t blen = fs_strlen(base_name);
    for (int i = 0; i < fhsfmt_ignore_count; i++) {
        const char *pat = fs_strip_dot_slash(fhsfmt_ignores[i]);
        size_t plen = fs_strlen(pat);
        if (plen == 0) continue;
        /* Match exact base name (e.g. "generated" or "Foo.hs") */
        if (blen == plen && fs_memeq(base_name, pat, plen)) return 1;
        /* Match exact relative path or directory prefix (e.g. "tests/err") */
        if (rlen == plen && fs_memeq(rp, pat, plen)) return 1;
        if (rlen > plen && fs_memeq(rp, pat, plen) && rp[plen] == '/') return 1;
    }
    return 0;
}

static void fs_add_file(const char *path) {
    if (fhsfmt_count >= FHSFMT_MAX_FILES) return;
    size_t n = fs_strlen(path);
    if (n == 0 || n >= FHSFMT_PATH_MAX) return;
    for (int i = 0; i < fhsfmt_count; i++) {
        if (fs_strcmp(fhsfmt_files[i], path) == 0) return;
    }
    fs_memcpy(fhsfmt_files[fhsfmt_count], path, n + 1);
    fhsfmt_count++;
}

static void fs_sort_files(void) {
    char tmp[FHSFMT_PATH_MAX];
    for (int i = 1; i < fhsfmt_count; i++) {
        size_t len = fs_strlen(fhsfmt_files[i]);
        fs_memcpy(tmp, fhsfmt_files[i], len + 1);
        int j = i - 1;
        while (j >= 0 && fs_strcmp(fhsfmt_files[j], tmp) > 0) {
            size_t jlen = fs_strlen(fhsfmt_files[j]);
            fs_memcpy(fhsfmt_files[j + 1], fhsfmt_files[j], jlen + 1);
            j--;
        }
        fs_memcpy(fhsfmt_files[j + 1], tmp, len + 1);
    }
}

void fhsfmt_scan_reset(void) {
    fhsfmt_count = 0;
}

void fhsfmt_clear_ignores(void) {
    fhsfmt_ignore_count = 0;
}

void fhsfmt_add_ignore(const char *pat, int32_t len) {
    if (!pat || len <= 0 || fhsfmt_ignore_count >= FHSFMT_MAX_IGNORES) return;
    char buf[FHSFMT_PATH_MAX];
    fs_copy_cstr(buf, sizeof(buf), pat, len);
    fs_normalize_slashes(buf);
    if (buf[0] == '\0') return;
    size_t n = fs_strlen(buf);
    fs_memcpy(fhsfmt_ignores[fhsfmt_ignore_count], buf, n + 1);
    fhsfmt_ignore_count++;
}

#ifdef _WIN32

static int utf8_to_wide(const char *s, wchar_t *out, int cap) {
    int n = MultiByteToWideChar(CP_UTF8, 0, s, -1, out, cap);
    return n > 0 ? n : 0;
}

static int wide_to_utf8(const wchar_t *w, char *out, int cap) {
    int n = WideCharToMultiByte(CP_UTF8, 0, w, -1, out, cap, NULL, NULL);
    return n > 0 ? n - 1 : 0;
}

int32_t fhsfmt_is_dir(const char *path, int32_t len) {
    char p[FHSFMT_PATH_MAX];
    wchar_t wp[FHSFMT_PATH_MAX];
    fs_copy_cstr(p, sizeof(p), path, len);
    if (!utf8_to_wide(p, wp, FHSFMT_PATH_MAX)) return -1;
    DWORD attr = GetFileAttributesW(wp);
    if (attr == INVALID_FILE_ATTRIBUTES) return -1;
    return (attr & FILE_ATTRIBUTE_DIRECTORY) ? 1 : 0;
}

static void scan_dir_rec(const char *dir_path, int depth) {
    if (depth >= FHSFMT_MAX_DEPTH || fhsfmt_count >= FHSFMT_MAX_FILES) return;
    char pattern[FHSFMT_PATH_MAX];
    size_t dlen = fs_strlen(dir_path);
    if (dlen + 3 >= FHSFMT_PATH_MAX) return;
    fs_memcpy(pattern, dir_path, dlen);
    if (dlen > 0 && pattern[dlen - 1] != '/') pattern[dlen++] = '/';
    pattern[dlen++] = '*';
    pattern[dlen] = '\0';

    wchar_t wpat[FHSFMT_PATH_MAX];
    if (!utf8_to_wide(pattern, wpat, FHSFMT_PATH_MAX)) return;
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(wpat, &fd);
    if (h == INVALID_HANDLE_VALUE) return;

    char name[FHSFMT_PATH_MAX];
    char child[FHSFMT_PATH_MAX];
    do {
        if (!wide_to_utf8(fd.cFileName, name, FHSFMT_PATH_MAX)) continue;
        if (fs_strcmp(name, ".") == 0 || fs_strcmp(name, "..") == 0) continue;
        size_t nlen = fs_strlen(name);
        size_t blen = fs_strlen(dir_path);
        int is_dot_root = (blen == 1 && dir_path[0] == '.');
        if (is_dot_root) {
            if (nlen >= FHSFMT_PATH_MAX) continue;
            fs_memcpy(child, name, nlen + 1);
        } else {
            if (blen + 1 + nlen + 1 >= FHSFMT_PATH_MAX) continue;
            fs_memcpy(child, dir_path, blen);
            size_t pos = blen;
            if (pos > 0 && child[pos - 1] != '/') child[pos++] = '/';
            fs_memcpy(child + pos, name, nlen + 1);
        }
        if (fs_is_user_ignored(child, name)) continue;
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) {
            if (fd.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) continue;
            if (fs_is_default_ignored_dir(name)) continue;
            scan_dir_rec(child, depth + 1);
        } else {
            if (fs_ends_with_hs(name)) fs_add_file(child);
        }
    } while (FindNextFileW(h, &fd));
    FindClose(h);
}

int32_t fhsfmt_read_stdin_chunk(char *buf, int32_t cap) {
    if (!buf || cap <= 0) return -1;
    int r = _read(0, buf, (unsigned int)cap);
    return (int32_t)r;
}

#else

int32_t fhsfmt_is_dir(const char *path, int32_t len) {
    char p[FHSFMT_PATH_MAX];
    fs_copy_cstr(p, sizeof(p), path, len);
    struct stat st;
    if (stat(p, &st) != 0) return -1;
    if (S_ISDIR(st.st_mode)) return 1;
    if (S_ISREG(st.st_mode)) return 0;
    return -1;
}

static void scan_dir_rec(const char *dir_path, int depth) {
    if (depth >= FHSFMT_MAX_DEPTH || fhsfmt_count >= FHSFMT_MAX_FILES) return;
    DIR *dp = opendir(dir_path);
    if (!dp) return;
    struct dirent *de;
    char child[FHSFMT_PATH_MAX];
    size_t blen = fs_strlen(dir_path);
    int is_dot_root = (blen == 1 && dir_path[0] == '.');
    while ((de = readdir(dp)) != NULL) {
        const char *name = de->d_name;
        if (fs_strcmp(name, ".") == 0 || fs_strcmp(name, "..") == 0) continue;
        size_t nlen = fs_strlen(name);
        if (is_dot_root) {
            if (nlen >= FHSFMT_PATH_MAX) continue;
            fs_memcpy(child, name, nlen + 1);
        } else {
            if (blen + 1 + nlen + 1 >= FHSFMT_PATH_MAX) continue;
            fs_memcpy(child, dir_path, blen);
            size_t pos = blen;
            if (pos > 0 && child[pos - 1] != '/') child[pos++] = '/';
            fs_memcpy(child + pos, name, nlen + 1);
        }
        if (fs_is_user_ignored(child, name)) continue;
        struct stat lst;
        if (lstat(child, &lst) != 0) continue;
        if (S_ISLNK(lst.st_mode)) continue;
        if (S_ISDIR(lst.st_mode)) {
            if (fs_is_default_ignored_dir(name)) continue;
            scan_dir_rec(child, depth + 1);
        } else if (S_ISREG(lst.st_mode)) {
            if (fs_ends_with_hs(name)) fs_add_file(child);
        }
    }
    closedir(dp);
}

int32_t fhsfmt_read_stdin_chunk(char *buf, int32_t cap) {
    if (!buf || cap <= 0) return -1;
    ssize_t r;
    do {
        r = read(0, buf, (size_t)cap);
    } while (r < 0 && errno == EINTR);
    return (int32_t)r;
}

#endif

int32_t fhsfmt_scan_path(const char *path, int32_t len) {
    char p[FHSFMT_PATH_MAX];
    fs_copy_cstr(p, sizeof(p), path, len);
    fs_normalize_slashes(p);
    int32_t kind = fhsfmt_is_dir(p, (int32_t)fs_strlen(p));
    if (kind < 0) return -1;
    if (kind == 0) {
        fs_add_file(p);
    } else {
        scan_dir_rec(p, 0);
    }
    fs_sort_files();
    return (int32_t)fhsfmt_count;
}

int32_t fhsfmt_file_count(void) {
    return (int32_t)fhsfmt_count;
}

int32_t fhsfmt_file_at(int32_t idx, char *out_buf, int32_t cap) {
    if (idx < 0 || idx >= fhsfmt_count || !out_buf || cap <= 0) return -1;
    size_t n = fs_strlen(fhsfmt_files[idx]);
    if ((int32_t)n >= cap) n = (size_t)(cap - 1);
    fs_memcpy(out_buf, fhsfmt_files[idx], n);
    out_buf[n] = '\0';
    return (int32_t)n;
}
