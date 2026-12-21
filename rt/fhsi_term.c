/*
 * fhsi_term.c — Zero-malloc, zero-external-dependency terminal line editor,
 * Tab completion (modules, files, commands, symbols), Ctrl+R reverse history
 * search, and persistent history for FastHs Interactive (fhsi).
 *
 * Works natively on Linux, macOS, and Windows (PowerShell, Windows Terminal,
 * cmd.exe, ConPTY — zero MSYS2 required).
 *
 * Linked ONLY into bin/fhsi via Haskell 2010 C FFI (rt/fastrt.o stays untouched).
 */

#include <stdint.h>
#include <stddef.h>

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#ifndef ENABLE_VIRTUAL_TERMINAL_PROCESSING
#define ENABLE_VIRTUAL_TERMINAL_PROCESSING 0x0004
#endif
#ifndef ENABLE_VIRTUAL_TERMINAL_INPUT
#define ENABLE_VIRTUAL_TERMINAL_INPUT 0x0200
#endif
#else
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <termios.h>
#include <unistd.h>
#endif

#define FHSI_HIST_MAX 512
#define FHSI_LINE_MAX 4096
#define FHSI_DIRS_MAX 32
#define FHSI_PATH_MAX 512
#define FHSI_SYMS_MAX 256
#define FHSI_SYM_LEN  128
#define FHSI_CAND_MAX 256
#define FHSI_CAND_LEN 160

static char hist_buf[FHSI_HIST_MAX][FHSI_LINE_MAX];
static int  hist_len[FHSI_HIST_MAX];
static int  hist_count = 0;

static char search_dirs[FHSI_DIRS_MAX][FHSI_PATH_MAX];
static int  search_dir_count = 0;

static char session_syms[FHSI_SYMS_MAX][FHSI_SYM_LEN];
static int  session_sym_count = 0;

static void t_memcpy(char *dst, const char *src, size_t n) {
    for (size_t i = 0; i < n; i++) dst[i] = src[i];
}

static void t_memmove(char *dst, const char *src, size_t n) {
    if (dst < src) {
        for (size_t i = 0; i < n; i++) dst[i] = src[i];
    } else if (dst > src) {
        for (size_t i = n; i > 0; i--) dst[i - 1] = src[i - 1];
    }
}

static size_t t_strlen(const char *s) {
    size_t n = 0;
    while (s && s[n]) n++;
    return n;
}

static int t_memeq(const char *a, const char *b, size_t n) {
    for (size_t i = 0; i < n; i++) {
        if (a[i] != b[i]) return 0;
    }
    return 1;
}

static int t_strcmp(const char *a, const char *b) {
    while (*a && *a == *b) { a++; b++; }
    return (int)(unsigned char)*a - (int)(unsigned char)*b;
}

static int t_substr_find(const char *hay, int hlen, const char *ndl, int nlen) {
    if (nlen <= 0) return 0;
    if (nlen > hlen) return -1;
    for (int i = 0; i <= hlen - nlen; i++) {
        if (t_memeq(hay + i, ndl, (size_t)nlen)) return i;
    }
    return -1;
}

static int is_utf8_cont(unsigned char c) {
    return (c & 0xC0u) == 0x80u;
}

static int utf8_display_cols(const char *s, int len) {
    int cols = 0;
    int i = 0;
    while (i < len) {
        unsigned char c = (unsigned char)s[i];
        uint32_t cp = c;
        int step = 1;
        if (c < 0x80u) {
            cp = c; step = 1;
        } else if ((c & 0xE0u) == 0xC0u && i + 1 < len) {
            cp = ((uint32_t)(c & 0x1Fu) << 6) | (uint32_t)((unsigned char)s[i + 1] & 0x3Fu);
            step = 2;
        } else if ((c & 0xF0u) == 0xE0u && i + 2 < len) {
            cp = ((uint32_t)(c & 0x0Fu) << 12) |
                 ((uint32_t)((unsigned char)s[i + 1] & 0x3Fu) << 6) |
                 (uint32_t)((unsigned char)s[i + 2] & 0x3Fu);
            step = 3;
        } else if ((c & 0xF8u) == 0xF0u && i + 3 < len) {
            cp = ((uint32_t)(c & 0x07u) << 18) |
                 ((uint32_t)((unsigned char)s[i + 1] & 0x3Fu) << 12) |
                 ((uint32_t)((unsigned char)s[i + 2] & 0x3Fu) << 6) |
                 (uint32_t)((unsigned char)s[i + 3] & 0x3Fu);
            step = 4;
        }
        if ((cp >= 0x1100u && cp <= 0x115Fu) ||
            (cp >= 0x2E80u && cp <= 0xA4CFu) ||
            (cp >= 0xAC00u && cp <= 0xD7A3u) ||
            (cp >= 0xF900u && cp <= 0xFAFFu) ||
            (cp >= 0xFE10u && cp <= 0xFE6Fu) ||
            (cp >= 0xFF00u && cp <= 0xFF60u) ||
            (cp >= 0xFFE0u && cp <= 0xFFE6u) ||
            (cp >= 0x20000u && cp <= 0x3FFFDu)) {
            cols += 2;
        } else {
            cols += 1;
        }
        i += step;
    }
    return cols;
}

static int utf8_prev_pos(const char *buf, int pos) {
    if (pos <= 0) return 0;
    pos--;
    while (pos > 0 && is_utf8_cont((unsigned char)buf[pos])) pos--;
    return pos;
}

static int utf8_next_pos(const char *buf, int len, int pos) {
    if (pos >= len) return len;
    pos++;
    while (pos < len && is_utf8_cont((unsigned char)buf[pos])) pos++;
    return pos;
}

static int fmt_uint(char *dst, int val) {
    char tmp[16];
    int k = 0;
    if (val <= 0) {
        dst[0] = '0';
        return 1;
    }
    while (val > 0) {
        tmp[k++] = (char)('0' + (val % 10));
        val /= 10;
    }
    for (int i = 0; i < k; i++) dst[i] = tmp[k - 1 - i];
    return k;
}

void fhsi_term_clear_search_dirs(void) {
    search_dir_count = 0;
}

void fhsi_term_add_search_dir(const char *dir, int32_t len) {
    if (!dir || len <= 0 || search_dir_count >= FHSI_DIRS_MAX) return;
    if (len >= FHSI_PATH_MAX) len = FHSI_PATH_MAX - 1;
    for (int i = 0; i < search_dir_count; i++) {
        if ((int)t_strlen(search_dirs[i]) == len && t_memeq(search_dirs[i], dir, (size_t)len)) return;
    }
    t_memcpy(search_dirs[search_dir_count], dir, (size_t)len);
    search_dirs[search_dir_count][len] = '\0';
    search_dir_count++;
}

void fhsi_term_clear_session_syms(void) {
    session_sym_count = 0;
}

void fhsi_term_add_session_sym(const char *sym, int32_t len) {
    if (!sym || len <= 0 || session_sym_count >= FHSI_SYMS_MAX) return;
    if (len >= FHSI_SYM_LEN) len = FHSI_SYM_LEN - 1;
    for (int i = 0; i < session_sym_count; i++) {
        if ((int)t_strlen(session_syms[i]) == len && t_memeq(session_syms[i], sym, (size_t)len)) return;
    }
    t_memcpy(session_syms[session_sym_count], sym, (size_t)len);
    session_syms[session_sym_count][len] = '\0';
    session_sym_count++;
}

void fhsi_term_add_history(const char *line, int32_t len) {
    if (!line || len <= 0) return;
    if (len >= FHSI_LINE_MAX) len = FHSI_LINE_MAX - 1;
    int nonspace = 0;
    for (int i = 0; i < len; i++) {
        if (line[i] != ' ' && line[i] != '\t' && line[i] != '\r' && line[i] != '\n') {
            nonspace = 1;
            break;
        }
    }
    if (!nonspace) return;
    if (hist_count > 0 && hist_len[hist_count - 1] == len &&
        t_memeq(hist_buf[hist_count - 1], line, (size_t)len)) {
        return;
    }
    if (hist_count >= FHSI_HIST_MAX) {
        for (int i = 1; i < FHSI_HIST_MAX; i++) {
            t_memcpy(hist_buf[i - 1], hist_buf[i], (size_t)hist_len[i]);
            hist_buf[i - 1][hist_len[i]] = '\0';
            hist_len[i - 1] = hist_len[i];
        }
        hist_count = FHSI_HIST_MAX - 1;
    }
    t_memcpy(hist_buf[hist_count], line, (size_t)len);
    hist_buf[hist_count][len] = '\0';
    hist_len[hist_count] = len;
    hist_count++;
}

/* =========================================================================
 * Platform Abstraction: Output, Screen Clear, History I/O, Directory Scan,
 * and Unified Key Event Reader
 * ========================================================================= */

enum {
    EV_EOF = 0,
    EV_CHAR,
    EV_ENTER,
    EV_TAB,
    EV_BACKSPACE,
    EV_DELETE,
    EV_LEFT,
    EV_RIGHT,
    EV_UP,
    EV_DOWN,
    EV_HOME,
    EV_END,
    EV_CTRL_LEFT,
    EV_CTRL_RIGHT,
    EV_CTRL_A,
    EV_CTRL_B,
    EV_CTRL_C,
    EV_CTRL_D,
    EV_CTRL_E,
    EV_CTRL_F,
    EV_CTRL_G,
    EV_CTRL_K,
    EV_CTRL_L,
    EV_CTRL_N,
    EV_CTRL_P,
    EV_CTRL_R,
    EV_CTRL_U,
    EV_CTRL_W,
    EV_ESC
};

typedef struct {
    int kind;
    int len;
    char bytes[4];
} KeyEvent;

static char cand_buf[FHSI_CAND_MAX][FHSI_CAND_LEN];
static int  cand_count = 0;

static void cand_reset(void) {
    cand_count = 0;
}

static void cand_add(const char *s, int slen) {
    if (!s || slen <= 0 || cand_count >= FHSI_CAND_MAX) return;
    if (slen >= FHSI_CAND_LEN) slen = FHSI_CAND_LEN - 1;
    for (int i = 0; i < cand_count; i++) {
        if ((int)t_strlen(cand_buf[i]) == slen && t_memeq(cand_buf[i], s, (size_t)slen)) return;
    }
    t_memcpy(cand_buf[cand_count], s, (size_t)slen);
    cand_buf[cand_count][slen] = '\0';
    cand_count++;
}

static void cand_add_prefix(const char *s, const char *pfx, int pfx_len) {
    int slen = (int)t_strlen(s);
    if (slen >= pfx_len && t_memeq(s, pfx, (size_t)pfx_len)) {
        cand_add(s, slen);
    }
}

static void cand_sort(void) {
    char tmp[FHSI_CAND_LEN];
    for (int i = 1; i < cand_count; i++) {
        t_memcpy(tmp, cand_buf[i], t_strlen(cand_buf[i]) + 1);
        int j = i - 1;
        while (j >= 0 && t_strcmp(cand_buf[j], tmp) > 0) {
            t_memcpy(cand_buf[j + 1], cand_buf[j], t_strlen(cand_buf[j]) + 1);
            j--;
        }
        t_memcpy(cand_buf[j + 1], tmp, t_strlen(tmp) + 1);
    }
}

static int is_mod_head_char(char c) {
    return c >= 'A' && c <= 'Z';
}

static int is_ident_char(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
           (c >= '0' && c <= '9') || c == '_' || c == '\'';
}

static int is_mod_char(char c) {
    return is_ident_char(c) || c == '.';
}

static int skip_ignored_dir(const char *name) {
    static const char *ignored[] = {
        ".", "..", ".git", "bin", "build", "bootstrap", "docs", "tests", "bench", "rt", NULL
    };
    for (int i = 0; ignored[i]; i++) {
        if (t_strcmp(name, ignored[i]) == 0) return 1;
    }
    return name[0] == '.';
}

#ifdef _WIN32

static HANDLE win_h_in = INVALID_HANDLE_VALUE;
static HANDLE win_h_out = INVALID_HANDLE_VALUE;
static int win_vt_enabled = 0;
static int win_last_cols = 0;

static void term_write(const char *p, size_t n) {
    if (n == 0) return;
    HANDLE ho = (win_h_out != INVALID_HANDLE_VALUE) ? win_h_out : GetStdHandle(STD_OUTPUT_HANDLE);
    DWORD written = 0;
    WriteFile(ho, p, (DWORD)n, &written, NULL);
}

static void term_clear_screen(void) {
    if (win_vt_enabled) {
        term_write("\x1b[H\x1b[2J", 7);
    } else {
        CONSOLE_SCREEN_BUFFER_INFO csbi;
        if (GetConsoleScreenBufferInfo(win_h_out, &csbi)) {
            DWORD cells = (DWORD)csbi.dwSize.X * (DWORD)csbi.dwSize.Y;
            COORD home = {0, 0};
            DWORD written = 0;
            FillConsoleOutputCharacterW(win_h_out, L' ', cells, home, &written);
            FillConsoleOutputAttribute(win_h_out, csbi.wAttributes, cells, home, &written);
            SetConsoleCursorPosition(win_h_out, home);
        }
    }
    win_last_cols = 0;
}

static void refresh_line(const char *prompt, int plen, const char *buf, int len, int pos) {
    static char out[FHSI_LINE_MAX + 512];
    int k = 0;
    if (plen > 256) plen = 256;
    if (win_vt_enabled) {
        out[k++] = '\r';
        t_memcpy(out + k, prompt, (size_t)plen);
        k += plen;
        int maxb = (int)sizeof(out) - k - 64;
        int blen = len < maxb ? len : maxb;
        t_memcpy(out + k, buf, (size_t)blen);
        k += blen;
        out[k++] = '\x1b'; out[k++] = '['; out[k++] = '0'; out[k++] = 'K';
        out[k++] = '\r';
        int col = utf8_display_cols(prompt, plen) + utf8_display_cols(buf, pos);
        if (col > 0) {
            out[k++] = '\x1b'; out[k++] = '[';
            k += fmt_uint(out + k, col);
            out[k++] = 'C';
        }
        term_write(out, (size_t)k);
    } else {
        /* Fallback for legacy consoles without Virtual Terminal processing */
        CONSOLE_SCREEN_BUFFER_INFO csbi;
        if (GetConsoleScreenBufferInfo(win_h_out, &csbi)) {
            COORD start = {0, csbi.dwCursorPosition.Y};
            SetConsoleCursorPosition(win_h_out, start);
            t_memcpy(out + k, prompt, (size_t)plen);
            k += plen;
            int maxb = (int)sizeof(out) - k - 256;
            int blen = len < maxb ? len : maxb;
            t_memcpy(out + k, buf, (size_t)blen);
            k += blen;
            int total_cols = utf8_display_cols(prompt, plen) + utf8_display_cols(buf, blen);
            int pad = win_last_cols - total_cols;
            if (pad > 0) {
                if (pad > 200) pad = 200;
                for (int i = 0; i < pad; i++) out[k++] = ' ';
            }
            win_last_cols = total_cols;
            term_write(out, (size_t)k);
            int target_col = utf8_display_cols(prompt, plen) + utf8_display_cols(buf, pos);
            if (target_col < csbi.dwSize.X) {
                COORD cpos = {(SHORT)target_col, start.Y};
                SetConsoleCursorPosition(win_h_out, cpos);
            }
        }
    }
}

static int win_utf8_to_wide(const char *src, wchar_t *dst, int cap) {
    int n = MultiByteToWideChar(CP_UTF8, 0, src, -1, dst, cap);
    return n > 0 ? n : 0;
}

static int win_wide_to_utf8(const wchar_t *src, char *dst, int cap) {
    int n = WideCharToMultiByte(CP_UTF8, 0, src, -1, dst, cap, NULL, NULL);
    return n > 0 ? (n - 1) : 0;
}

static int resolve_hist_path_w(wchar_t *out, int cap) {
    DWORD n = GetEnvironmentVariableW(L"FHSI_HISTFILE", out, (DWORD)cap);
    if (n > 0 && (int)n < cap) return 1;
    wchar_t home[512];
    n = GetEnvironmentVariableW(L"USERPROFILE", home, 512);
    if (n == 0 || n >= 512) return 0;
    const wchar_t *sfx = L"\\.fhsi_history";
    int slen = 0;
    while (sfx[slen]) slen++;
    if ((int)n + slen + 1 > cap) return 0;
    for (DWORD i = 0; i < n; i++) out[i] = home[i];
    for (int i = 0; i <= slen; i++) out[n + i] = sfx[i];
    return 1;
}

void fhsi_term_init(void) {
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);
    wchar_t path[1024];
    if (!resolve_hist_path_w(path, 1024)) return;
    HANDLE hf = CreateFileW(path, GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    if (hf == INVALID_HANDLE_VALUE) return;
    char rbuf[4096];
    char line[FHSI_LINE_MAX];
    int llen = 0;
    for (;;) {
        DWORD got = 0;
        if (!ReadFile(hf, rbuf, sizeof(rbuf), &got, NULL) || got == 0) break;
        for (DWORD i = 0; i < got; i++) {
            char c = rbuf[i];
            if (c == '\n') {
                if (llen > 0 && line[llen - 1] == '\r') llen--;
                fhsi_term_add_history(line, llen);
                llen = 0;
            } else if (llen < FHSI_LINE_MAX - 1) {
                line[llen++] = c;
            }
        }
    }
    if (llen > 0) fhsi_term_add_history(line, llen);
    CloseHandle(hf);
}

void fhsi_term_save_history(void) {
    wchar_t path[1024];
    if (!resolve_hist_path_w(path, 1024)) return;
    HANDLE hf = CreateFileW(path, GENERIC_WRITE, 0, NULL, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
    if (hf == INVALID_HANDLE_VALUE) return;
    for (int i = 0; i < hist_count; i++) {
        DWORD w = 0;
        WriteFile(hf, hist_buf[i], (DWORD)hist_len[i], &w, NULL);
        WriteFile(hf, "\n", 1, &w, NULL);
    }
    CloseHandle(hf);
}

int32_t fhsi_term_is_tty(void) {
    HANDLE hi = GetStdHandle(STD_INPUT_HANDLE);
    HANDLE ho = GetStdHandle(STD_OUTPUT_HANDLE);
    if (hi == INVALID_HANDLE_VALUE || ho == INVALID_HANDLE_VALUE) return 0;
    DWORD mi = 0, mo = 0;
    return (GetConsoleMode(hi, &mi) && GetConsoleMode(ho, &mo)) ? 1 : 0;
}

static void scan_modules_dir(const char *dir_path, const char *mod_pfx, int depth,
                             const char *want_pfx, int want_len) {
    if (depth > 4 || cand_count >= FHSI_CAND_MAX) return;
    char pat[FHSI_PATH_MAX + 4];
    int dlen = (int)t_strlen(dir_path);
    if (dlen + 3 >= FHSI_PATH_MAX) return;
    t_memcpy(pat, dir_path, (size_t)dlen);
    int ppos = dlen;
    if (ppos > 0 && pat[ppos - 1] != '/' && pat[ppos - 1] != '\\') pat[ppos++] = '\\';
    pat[ppos++] = '*';
    pat[ppos] = '\0';

    wchar_t wpat[FHSI_PATH_MAX + 8];
    if (!win_utf8_to_wide(pat, wpat, FHSI_PATH_MAX + 8)) return;
    WIN32_FIND_DATAW fd;
    HANDLE hf = FindFirstFileW(wpat, &fd);
    if (hf == INVALID_HANDLE_VALUE) return;

    char nm[FHSI_CAND_LEN];
    char child[FHSI_PATH_MAX];
    char mname[FHSI_CAND_LEN];
    int mplen = (int)t_strlen(mod_pfx);
    do {
        int nlen = win_wide_to_utf8(fd.cFileName, nm, FHSI_CAND_LEN);
        if (nlen <= 0 || nm[0] == '.') continue;
        if (depth == 0 && skip_ignored_dir(nm)) continue;
        if (dlen + 1 + nlen + 1 >= FHSI_PATH_MAX) continue;
        t_memcpy(child, dir_path, (size_t)dlen);
        int cpos = dlen;
        if (cpos > 0 && child[cpos - 1] != '/' && child[cpos - 1] != '\\') child[cpos++] = '/';
        t_memcpy(child + cpos, nm, (size_t)nlen + 1);

        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) {
            if (!is_mod_head_char(nm[0])) continue;
            if (mplen + nlen + 2 >= FHSI_CAND_LEN) continue;
            t_memcpy(mname, mod_pfx, (size_t)mplen);
            t_memcpy(mname + mplen, nm, (size_t)nlen);
            mname[mplen + nlen] = '.';
            mname[mplen + nlen + 1] = '\0';
            int ml = mplen + nlen + 1;
            int cmp_n = ml < want_len ? ml : want_len;
            if (cmp_n == 0 || t_memeq(mname, want_pfx, (size_t)cmp_n)) {
                scan_modules_dir(child, mname, depth + 1, want_pfx, want_len);
            }
        } else {
            int ext = 0;
            if (nlen > 3 && t_memeq(nm + nlen - 3, ".hs", 3)) ext = 3;
            else if (nlen > 4 && t_memeq(nm + nlen - 4, ".lhs", 4)) ext = 4;
            if (ext == 0 || !is_mod_head_char(nm[0])) continue;
            int stem = nlen - ext;
            if (mplen + stem + 1 >= FHSI_CAND_LEN) continue;
            t_memcpy(mname, mod_pfx, (size_t)mplen);
            t_memcpy(mname + mplen, nm, (size_t)stem);
            mname[mplen + stem] = '\0';
            cand_add_prefix(mname, want_pfx, want_len);
        }
    } while (FindNextFileW(hf, &fd));
    FindClose(hf);
}

static void collect_path_candidates(const char *pfx, int pfx_len) {
    int slash = -1;
    char sep = '/';
    for (int i = pfx_len - 1; i >= 0; i--) {
        if (pfx[i] == '/' || pfx[i] == '\\') { slash = i; sep = pfx[i]; break; }
    }
    char dir[FHSI_PATH_MAX];
    const char *base_pfx;
    int base_len;
    int dir_prefix_len;
    if (slash < 0) {
        dir[0] = '.'; dir[1] = '\0';
        base_pfx = pfx;
        base_len = pfx_len;
        dir_prefix_len = 0;
    } else {
        int dl = (slash == 0) ? 1 : slash;
        if (dl >= FHSI_PATH_MAX - 4) return;
        t_memcpy(dir, pfx, (size_t)dl);
        dir[dl] = '\0';
        base_pfx = pfx + slash + 1;
        base_len = pfx_len - (slash + 1);
        dir_prefix_len = slash + 1;
    }
    char pat[FHSI_PATH_MAX + 4];
    int dlen = (int)t_strlen(dir);
    t_memcpy(pat, dir, (size_t)dlen);
    int ppos = dlen;
    if (ppos > 0 && pat[ppos - 1] != '/' && pat[ppos - 1] != '\\') pat[ppos++] = '\\';
    pat[ppos++] = '*';
    pat[ppos] = '\0';

    wchar_t wpat[FHSI_PATH_MAX + 8];
    if (!win_utf8_to_wide(pat, wpat, FHSI_PATH_MAX + 8)) return;
    WIN32_FIND_DATAW fd;
    HANDLE hf = FindFirstFileW(wpat, &fd);
    if (hf == INVALID_HANDLE_VALUE) return;

    char nm[FHSI_CAND_LEN];
    char cand[FHSI_CAND_LEN];
    do {
        int nlen = win_wide_to_utf8(fd.cFileName, nm, FHSI_CAND_LEN);
        if (nlen <= 0) continue;
        if (nm[0] == '.' && (base_len == 0 || base_pfx[0] != '.')) continue;
        if (t_strcmp(nm, ".") == 0 || t_strcmp(nm, "..") == 0) continue;
        if (nlen < base_len || !t_memeq(nm, base_pfx, (size_t)base_len)) continue;
        int is_dir = (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) ? 1 : 0;
        int clen = dir_prefix_len + nlen + (is_dir ? 1 : 0);
        if (clen >= FHSI_CAND_LEN) continue;
        if (dir_prefix_len > 0) t_memcpy(cand, pfx, (size_t)dir_prefix_len);
        t_memcpy(cand + dir_prefix_len, nm, (size_t)nlen);
        if (is_dir) cand[dir_prefix_len + nlen] = sep;
        cand[clen] = '\0';
        cand_add(cand, clen);
    } while (FindNextFileW(hf, &fd));
    FindClose(hf);
}

static int encode_cp_utf8(uint32_t cp, char *out) {
    if (cp < 0x80u) {
        out[0] = (char)cp;
        return 1;
    } else if (cp < 0x800u) {
        out[0] = (char)(0xC0u | (cp >> 6));
        out[1] = (char)(0x80u | (cp & 0x3Fu));
        return 2;
    } else if (cp < 0x10000u) {
        out[0] = (char)(0xE0u | (cp >> 12));
        out[1] = (char)(0x80u | ((cp >> 6) & 0x3Fu));
        out[2] = (char)(0x80u | (cp & 0x3Fu));
        return 3;
    } else if (cp <= 0x10FFFFu) {
        out[0] = (char)(0xF0u | (cp >> 18));
        out[1] = (char)(0x80u | ((cp >> 12) & 0x3Fu));
        out[2] = (char)(0x80u | ((cp >> 6) & 0x3Fu));
        out[3] = (char)(0x80u | (cp & 0x3Fu));
        return 4;
    }
    return 0;
}

static KeyEvent win_pending_ev;
static int win_pending_rep = 0;
static uint32_t win_high_surr = 0;

static KeyEvent read_key_event(void) {
    if (win_pending_rep > 0) {
        win_pending_rep--;
        return win_pending_ev;
    }
    for (;;) {
        INPUT_RECORD rec;
        DWORD got = 0;
        if (!ReadConsoleInputW(win_h_in, &rec, 1, &got) || got == 0) {
            KeyEvent ev = { EV_EOF, 0, {0, 0, 0, 0} };
            return ev;
        }
        if (rec.EventType != KEY_EVENT || !rec.Event.KeyEvent.bKeyDown) continue;
        KEY_EVENT_RECORD ke = rec.Event.KeyEvent;
        DWORD ctrl_st = ke.dwControlKeyState;
        int has_ctrl = (ctrl_st & (LEFT_CTRL_PRESSED | RIGHT_CTRL_PRESSED)) != 0;
        int has_alt  = (ctrl_st & (LEFT_ALT_PRESSED | RIGHT_ALT_PRESSED)) != 0;
        int pure_ctrl = has_ctrl && !has_alt;
        WORD vk = ke.wVirtualKeyCode;
        wchar_t wc = ke.uChar.UnicodeChar;
        KeyEvent ev = { EV_EOF, 0, {0, 0, 0, 0} };

        if (vk == VK_RETURN) { ev.kind = EV_ENTER; }
        else if (vk == VK_TAB) { ev.kind = EV_TAB; }
        else if (vk == VK_BACK) { ev.kind = EV_BACKSPACE; }
        else if (vk == VK_DELETE) { ev.kind = EV_DELETE; }
        else if (vk == VK_ESCAPE) { ev.kind = EV_ESC; }
        else if (vk == VK_UP) { ev.kind = EV_UP; }
        else if (vk == VK_DOWN) { ev.kind = EV_DOWN; }
        else if (vk == VK_LEFT) { ev.kind = pure_ctrl ? EV_CTRL_LEFT : EV_LEFT; }
        else if (vk == VK_RIGHT) { ev.kind = pure_ctrl ? EV_CTRL_RIGHT : EV_RIGHT; }
        else if (vk == VK_HOME) { ev.kind = EV_HOME; }
        else if (vk == VK_END) { ev.kind = EV_END; }
        else if (wc == 3 || (pure_ctrl && vk == 'C')) { ev.kind = EV_CTRL_C; }
        else if (wc == 4 || (pure_ctrl && vk == 'D')) { ev.kind = EV_CTRL_D; }
        else if (wc == 1 || (pure_ctrl && vk == 'A')) { ev.kind = EV_CTRL_A; }
        else if (wc == 2 || (pure_ctrl && vk == 'B')) { ev.kind = EV_CTRL_B; }
        else if (wc == 5 || (pure_ctrl && vk == 'E')) { ev.kind = EV_CTRL_E; }
        else if (wc == 6 || (pure_ctrl && vk == 'F')) { ev.kind = EV_CTRL_F; }
        else if (wc == 7 || (pure_ctrl && vk == 'G')) { ev.kind = EV_CTRL_G; }
        else if (wc == 11 || (pure_ctrl && vk == 'K')) { ev.kind = EV_CTRL_K; }
        else if (wc == 12 || (pure_ctrl && vk == 'L')) { ev.kind = EV_CTRL_L; }
        else if (wc == 14 || (pure_ctrl && vk == 'N')) { ev.kind = EV_CTRL_N; }
        else if (wc == 16 || (pure_ctrl && vk == 'P')) { ev.kind = EV_CTRL_P; }
        else if (wc == 18 || (pure_ctrl && vk == 'R')) { ev.kind = EV_CTRL_R; }
        else if (wc == 21 || (pure_ctrl && vk == 'U')) { ev.kind = EV_CTRL_U; }
        else if (wc == 23 || (pure_ctrl && vk == 'W')) { ev.kind = EV_CTRL_W; }
        else if (wc >= 0xD800u && wc <= 0xDBFFu) {
            win_high_surr = (uint32_t)wc;
            continue;
        } else if (wc >= 0xDC00u && wc <= 0xDFFFu && win_high_surr != 0) {
            uint32_t cp = 0x10000u + (((win_high_surr - 0xD800u) << 10) | ((uint32_t)wc - 0xDC00u));
            win_high_surr = 0;
            ev.kind = EV_CHAR;
            ev.len = encode_cp_utf8(cp, ev.bytes);
        } else if (wc == 127) {
            ev.kind = EV_BACKSPACE;
        } else if (wc >= 32) {
            win_high_surr = 0;
            ev.kind = EV_CHAR;
            ev.len = encode_cp_utf8((uint32_t)wc, ev.bytes);
        } else {
            continue;
        }

        if (ke.wRepeatCount > 1) {
            win_pending_ev = ev;
            win_pending_rep = (int)ke.wRepeatCount - 1;
        }
        return ev;
    }
}

typedef struct {
    DWORD in_mode;
    DWORD out_mode;
} TermSaved;

static int term_enter_raw(TermSaved *saved) {
    win_h_in = GetStdHandle(STD_INPUT_HANDLE);
    win_h_out = GetStdHandle(STD_OUTPUT_HANDLE);
    if (!GetConsoleMode(win_h_in, &saved->in_mode)) return 0;
    if (!GetConsoleMode(win_h_out, &saved->out_mode)) return 0;
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);
    DWORD raw_in = saved->in_mode & ~(DWORD)(ENABLE_LINE_INPUT | ENABLE_ECHO_INPUT | ENABLE_PROCESSED_INPUT | ENABLE_VIRTUAL_TERMINAL_INPUT);
    if (!SetConsoleMode(win_h_in, raw_in)) return 0;
    win_vt_enabled = SetConsoleMode(win_h_out, saved->out_mode | ENABLE_VIRTUAL_TERMINAL_PROCESSING) ? 1 : 0;
    win_last_cols = 0;
    win_pending_rep = 0;
    win_high_surr = 0;
    return 1;
}

static void term_leave_raw(const TermSaved *saved) {
    SetConsoleMode(win_h_in, saved->in_mode);
    SetConsoleMode(win_h_out, saved->out_mode);
}

#else /* POSIX */

static void write_all(int fd, const char *p, size_t n) {
    size_t off = 0;
    while (off < n) {
        ssize_t r = write(fd, p + off, n - off);
        if (r < 0) {
            if (errno == EINTR) continue;
            break;
        }
        off += (size_t)r;
    }
}

static void term_write(const char *p, size_t n) {
    write_all(1, p, n);
}

static void term_clear_screen(void) {
    write_all(1, "\x1b[H\x1b[2J", 7);
}

static void refresh_line(const char *prompt, int plen, const char *buf, int len, int pos) {
    static char out[FHSI_LINE_MAX + 512];
    int k = 0;
    out[k++] = '\r';
    if (plen > 256) plen = 256;
    t_memcpy(out + k, prompt, (size_t)plen);
    k += plen;
    int maxb = (int)sizeof(out) - k - 64;
    int blen = len < maxb ? len : maxb;
    t_memcpy(out + k, buf, (size_t)blen);
    k += blen;
    out[k++] = '\x1b'; out[k++] = '['; out[k++] = '0'; out[k++] = 'K';
    out[k++] = '\r';
    int col = utf8_display_cols(prompt, plen) + utf8_display_cols(buf, pos);
    if (col > 0) {
        out[k++] = '\x1b'; out[k++] = '[';
        k += fmt_uint(out + k, col);
        out[k++] = 'C';
    }
    write_all(1, out, (size_t)k);
}

static int resolve_hist_path(char *out, size_t cap) {
    const char *override = getenv("FHSI_HISTFILE");
    if (override && override[0]) {
        size_t n = t_strlen(override);
        if (n + 1 > cap) return 0;
        t_memcpy(out, override, n + 1);
        return 1;
    }
    const char *home = getenv("HOME");
    if (!home || !home[0]) return 0;
    const char *suffix = "/.fhsi_history";
    size_t hn = t_strlen(home);
    size_t sn = t_strlen(suffix);
    if (hn + sn + 1 > cap) return 0;
    t_memcpy(out, home, hn);
    t_memcpy(out + hn, suffix, sn + 1);
    return 1;
}

void fhsi_term_init(void) {
    char path[1024];
    if (!resolve_hist_path(path, sizeof(path))) return;
    int fd = open(path, O_RDONLY);
    if (fd < 0) return;
    char rbuf[4096];
    char line[FHSI_LINE_MAX];
    int llen = 0;
    for (;;) {
        ssize_t n = read(fd, rbuf, sizeof(rbuf));
        if (n < 0) {
            if (errno == EINTR) continue;
            break;
        }
        if (n == 0) break;
        for (ssize_t i = 0; i < n; i++) {
            char c = rbuf[i];
            if (c == '\n') {
                if (llen > 0 && line[llen - 1] == '\r') llen--;
                fhsi_term_add_history(line, llen);
                llen = 0;
            } else if (llen < FHSI_LINE_MAX - 1) {
                line[llen++] = c;
            }
        }
    }
    if (llen > 0) fhsi_term_add_history(line, llen);
    close(fd);
}

void fhsi_term_save_history(void) {
    char path[1024];
    if (!resolve_hist_path(path, sizeof(path))) return;
    int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0600);
    if (fd < 0) return;
    for (int i = 0; i < hist_count; i++) {
        write_all(fd, hist_buf[i], (size_t)hist_len[i]);
        write_all(fd, "\n", 1);
    }
    close(fd);
}

int32_t fhsi_term_is_tty(void) {
    return (isatty(0) && isatty(1)) ? 1 : 0;
}

static int read_byte(unsigned char *out) {
    for (;;) {
        ssize_t r = read(0, out, 1);
        if (r == 1) return 1;
        if (r == 0) return 0;
        if (errno == EINTR) continue;
        return 0;
    }
}

static void scan_modules_dir(const char *dir_path, const char *mod_pfx, int depth,
                             const char *want_pfx, int want_len) {
    if (depth > 4 || cand_count >= FHSI_CAND_MAX) return;
    DIR *dp = opendir(dir_path);
    if (!dp) return;
    struct dirent *de;
    char child[FHSI_PATH_MAX];
    char mname[FHSI_CAND_LEN];
    int dlen = (int)t_strlen(dir_path);
    int mplen = (int)t_strlen(mod_pfx);
    while ((de = readdir(dp)) != NULL) {
        const char *nm = de->d_name;
        if (nm[0] == '.') continue;
        if (depth == 0 && skip_ignored_dir(nm)) continue;
        int nlen = (int)t_strlen(nm);
        if (dlen + 1 + nlen + 1 >= FHSI_PATH_MAX) continue;
        t_memcpy(child, dir_path, (size_t)dlen);
        int cpos = dlen;
        if (cpos > 0 && child[cpos - 1] != '/') child[cpos++] = '/';
        t_memcpy(child + cpos, nm, (size_t)nlen + 1);

        struct stat st;
        if (stat(child, &st) != 0) continue;
        if (S_ISDIR(st.st_mode)) {
            if (!is_mod_head_char(nm[0])) continue;
            if (mplen + nlen + 2 >= FHSI_CAND_LEN) continue;
            t_memcpy(mname, mod_pfx, (size_t)mplen);
            t_memcpy(mname + mplen, nm, (size_t)nlen);
            mname[mplen + nlen] = '.';
            mname[mplen + nlen + 1] = '\0';
            int ml = mplen + nlen + 1;
            int cmp_n = ml < want_len ? ml : want_len;
            if (cmp_n == 0 || t_memeq(mname, want_pfx, (size_t)cmp_n)) {
                scan_modules_dir(child, mname, depth + 1, want_pfx, want_len);
            }
        } else if (S_ISREG(st.st_mode)) {
            int ext = 0;
            if (nlen > 3 && t_memeq(nm + nlen - 3, ".hs", 3)) ext = 3;
            else if (nlen > 4 && t_memeq(nm + nlen - 4, ".lhs", 4)) ext = 4;
            if (ext == 0 || !is_mod_head_char(nm[0])) continue;
            int stem = nlen - ext;
            if (mplen + stem + 1 >= FHSI_CAND_LEN) continue;
            t_memcpy(mname, mod_pfx, (size_t)mplen);
            t_memcpy(mname + mplen, nm, (size_t)stem);
            mname[mplen + stem] = '\0';
            cand_add_prefix(mname, want_pfx, want_len);
        }
    }
    closedir(dp);
}

static void collect_path_candidates(const char *pfx, int pfx_len) {
    int slash = -1;
    for (int i = pfx_len - 1; i >= 0; i--) {
        if (pfx[i] == '/') { slash = i; break; }
    }
    char dir[FHSI_PATH_MAX];
    const char *base_pfx;
    int base_len;
    int dir_prefix_len;
    if (slash < 0) {
        dir[0] = '.'; dir[1] = '\0';
        base_pfx = pfx;
        base_len = pfx_len;
        dir_prefix_len = 0;
    } else {
        int dl = (slash == 0) ? 1 : slash;
        if (dl >= FHSI_PATH_MAX) return;
        t_memcpy(dir, pfx, (size_t)dl);
        dir[dl] = '\0';
        base_pfx = pfx + slash + 1;
        base_len = pfx_len - (slash + 1);
        dir_prefix_len = slash + 1;
    }
    DIR *dp = opendir(dir);
    if (!dp) return;
    struct dirent *de;
    char full[FHSI_PATH_MAX];
    char cand[FHSI_CAND_LEN];
    int dlen = (int)t_strlen(dir);
    while ((de = readdir(dp)) != NULL) {
        const char *nm = de->d_name;
        if (nm[0] == '.' && (base_len == 0 || base_pfx[0] != '.')) continue;
        if (t_strcmp(nm, ".") == 0 || t_strcmp(nm, "..") == 0) continue;
        int nlen = (int)t_strlen(nm);
        if (nlen < base_len || !t_memeq(nm, base_pfx, (size_t)base_len)) continue;
        if (dlen + 1 + nlen + 1 >= FHSI_PATH_MAX) continue;
        t_memcpy(full, dir, (size_t)dlen);
        int fp = dlen;
        if (fp > 0 && full[fp - 1] != '/') full[fp++] = '/';
        t_memcpy(full + fp, nm, (size_t)nlen + 1);
        struct stat st;
        int is_dir = (stat(full, &st) == 0 && S_ISDIR(st.st_mode));
        int clen = dir_prefix_len + nlen + (is_dir ? 1 : 0);
        if (clen >= FHSI_CAND_LEN) continue;
        if (dir_prefix_len > 0) t_memcpy(cand, pfx, (size_t)dir_prefix_len);
        t_memcpy(cand + dir_prefix_len, nm, (size_t)nlen);
        if (is_dir) cand[dir_prefix_len + nlen] = '/';
        cand[clen] = '\0';
        cand_add(cand, clen);
    }
    closedir(dp);
}

static KeyEvent read_key_event(void) {
    for (;;) {
        unsigned char c = 0;
        KeyEvent ev = { EV_EOF, 0, {0, 0, 0, 0} };
        if (!read_byte(&c)) return ev;
        if (c == '\r' || c == '\n') { ev.kind = EV_ENTER; return ev; }
        if (c == 9) { ev.kind = EV_TAB; return ev; }
        if (c == 127 || c == 8) { ev.kind = EV_BACKSPACE; return ev; }
        if (c == 1) { ev.kind = EV_CTRL_A; return ev; }
        if (c == 2) { ev.kind = EV_CTRL_B; return ev; }
        if (c == 3) { ev.kind = EV_CTRL_C; return ev; }
        if (c == 4) { ev.kind = EV_CTRL_D; return ev; }
        if (c == 5) { ev.kind = EV_CTRL_E; return ev; }
        if (c == 6) { ev.kind = EV_CTRL_F; return ev; }
        if (c == 7) { ev.kind = EV_CTRL_G; return ev; }
        if (c == 11) { ev.kind = EV_CTRL_K; return ev; }
        if (c == 12) { ev.kind = EV_CTRL_L; return ev; }
        if (c == 14) { ev.kind = EV_CTRL_N; return ev; }
        if (c == 16) { ev.kind = EV_CTRL_P; return ev; }
        if (c == 18) { ev.kind = EV_CTRL_R; return ev; }
        if (c == 21) { ev.kind = EV_CTRL_U; return ev; }
        if (c == 23) { ev.kind = EV_CTRL_W; return ev; }
        if (c == 27) {
            unsigned char s0 = 0, s1 = 0;
            if (!read_byte(&s0)) { ev.kind = EV_ESC; return ev; }
            if (s0 != '[' && s0 != 'O') { ev.kind = EV_ESC; return ev; }
            if (!read_byte(&s1)) { ev.kind = EV_ESC; return ev; }
            if (s1 >= '0' && s1 <= '9') {
                unsigned char s2 = 0;
                if (!read_byte(&s2)) continue;
                while (s2 != '~' && !(s2 >= 'A' && s2 <= 'Z') && !(s2 >= 'a' && s2 <= 'z')) {
                    if (!read_byte(&s2)) break;
                }
                if (s2 == '~') {
                    if (s1 == '3') { ev.kind = EV_DELETE; return ev; }
                    if (s1 == '1' || s1 == '7') { ev.kind = EV_HOME; return ev; }
                    if (s1 == '4' || s1 == '8') { ev.kind = EV_END; return ev; }
                } else if (s2 == 'C') { ev.kind = EV_CTRL_RIGHT; return ev; }
                else if (s2 == 'D') { ev.kind = EV_CTRL_LEFT; return ev; }
                continue;
            }
            if (s1 == 'A') { ev.kind = EV_UP; return ev; }
            if (s1 == 'B') { ev.kind = EV_DOWN; return ev; }
            if (s1 == 'C') { ev.kind = EV_RIGHT; return ev; }
            if (s1 == 'D') { ev.kind = EV_LEFT; return ev; }
            if (s1 == 'H') { ev.kind = EV_HOME; return ev; }
            if (s1 == 'F') { ev.kind = EV_END; return ev; }
            continue;
        }
        if (c >= 32) {
            int seq_len = 1;
            ev.kind = EV_CHAR;
            ev.bytes[0] = (char)c;
            if (c >= 0xC0u) {
                if ((c & 0xE0u) == 0xC0u) seq_len = 2;
                else if ((c & 0xF0u) == 0xE0u) seq_len = 3;
                else if ((c & 0xF8u) == 0xF0u) seq_len = 4;
                for (int i = 1; i < seq_len; i++) {
                    unsigned char b = 0;
                    if (!read_byte(&b)) { seq_len = i; break; }
                    ev.bytes[i] = (char)b;
                }
            }
            ev.len = seq_len;
            return ev;
        }
    }
}

typedef struct {
    struct termios orig;
} TermSaved;

static int term_enter_raw(TermSaved *saved) {
    if (tcgetattr(0, &saved->orig) < 0) return 0;
    struct termios raw = saved->orig;
    raw.c_iflag &= (tcflag_t)~(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
    raw.c_oflag &= (tcflag_t)~(OPOST);
    raw.c_cflag |= (tcflag_t)(CS8);
    raw.c_lflag &= (tcflag_t)~(ECHO | ICANON | IEXTEN | ISIG);
    raw.c_cc[VMIN] = 1;
    raw.c_cc[VTIME] = 0;
    return tcsetattr(0, TCSANOW, &raw) == 0;
}

static void term_leave_raw(const TermSaved *saved) {
    tcsetattr(0, TCSANOW, &saved->orig);
}

#endif /* _WIN32 / POSIX */

/* =========================================================================
 * Shared Tab Completion Engine (modules, files, commands, subcommands, symbols)
 * ========================================================================= */

static void collect_module_candidates(const char *pfx, int pfx_len) {
    for (int i = 0; i < search_dir_count; i++) {
        scan_modules_dir(search_dirs[i], "", 0, pfx, pfx_len);
    }
}

static void collect_ident_candidates(const char *pfx, int pfx_len) {
    static const char *builtins[] = {
        "Alternative", "Applicative", "Bool", "Bounded", "Char", "Double", "Either",
        "Enum", "Eq", "False", "Float", "Floating", "Foldable", "Fractional", "Functor",
        "IO", "Int", "Integer", "Integral", "Just", "Left", "Maybe", "Monad", "MonadFail",
        "MonadPlus", "Monoid", "Nothing", "Num", "Ord", "Ordering", "Read", "Right",
        "Semigroup", "Show", "Str", "String", "Traversable", "True",
        "abs", "all", "and", "any", "break", "compare", "concat", "concatMap", "const",
        "curry", "div", "divMod", "drop", "dropWhile", "elem", "enumFromTo", "error",
        "even", "filter", "flip", "fmap", "foldMap", "foldl", "foldl'", "foldl1",
        "foldr", "foldr'", "foldr1", "fromEnum", "fromInteger", "fromIntegral", "fst",
        "getLine", "head", "id", "init", "iterate", "last", "length", "lines", "lookup",
        "map", "mapM", "mapM_", "max", "maxBound", "maximum", "mappend", "mconcat",
        "mempty", "min", "minBound", "minimum", "mod", "negate", "newRef", "not",
        "notElem", "null", "odd", "or", "otherwise", "pred", "print", "printInt",
        "product", "pure", "putStr", "putStrLn", "quot", "quotRem", "read", "readFile",
        "readInt", "readRef", "rem", "repeat", "replicate", "return", "reverse",
        "scanl", "scanr", "seq", "sequence", "sequence_", "show", "showInt", "snd",
        "span", "splitAt", "strAppend", "strConcat", "strEq", "strLen", "strSlice",
        "succ", "sum", "tail", "take", "takeWhile", "toEnum", "traverse", "uncurry",
        "undefined", "unlines", "until", "unwords", "unzip", "withRegion", "words",
        "writeFile", "writeRef", "zip", "zipWith", NULL
    };
    for (int i = 0; i < session_sym_count; i++) {
        cand_add_prefix(session_syms[i], pfx, pfx_len);
    }
    for (int i = 0; builtins[i]; i++) {
        cand_add_prefix(builtins[i], pfx, pfx_len);
    }
}

static void print_candidates(void) {
    if (cand_count <= 0) return;
    int maxw = 0;
    for (int i = 0; i < cand_count; i++) {
        int l = (int)t_strlen(cand_buf[i]);
        if (l > maxw) maxw = l;
    }
    int colw = maxw + 2;
    if (colw < 8) colw = 8;
    int ncols = 80 / colw;
    if (ncols < 1) ncols = 1;
    term_write("\r\n", 2);
    char pad[160];
    for (int i = 0; i < (int)sizeof(pad); i++) pad[i] = ' ';
    int shown = cand_count > 60 ? 60 : cand_count;
    for (int i = 0; i < shown; i++) {
        int l = (int)t_strlen(cand_buf[i]);
        term_write(cand_buf[i], (size_t)l);
        if ((i + 1) % ncols == 0 || i + 1 == shown) {
            term_write("\r\n", 2);
        } else {
            int sp = colw - l;
            if (sp < 1) sp = 1;
            if (sp > (int)sizeof(pad)) sp = (int)sizeof(pad);
            term_write(pad, (size_t)sp);
        }
    }
    if (cand_count > shown) {
        term_write("... (", 5);
        char nb[16];
        int nl = fmt_uint(nb, cand_count - shown);
        term_write(nb, (size_t)nl);
        term_write(" more)\r\n", 8);
    }
}

static int skip_ws(const char *buf, int len, int i) {
    while (i < len && (buf[i] == ' ' || buf[i] == '\t')) i++;
    return i;
}

static int match_kw_at(const char *buf, int len, int i, const char *kw) {
    int kl = (int)t_strlen(kw);
    if (i + kl > len || !t_memeq(buf + i, kw, (size_t)kl)) return -1;
    if (i + kl < len && buf[i + kl] != ' ' && buf[i + kl] != '\t') return -1;
    return i + kl;
}

static void handle_tab(const char *prompt, int plen, char *buf, int *len, int *pos, int cap) {
    static const char *colon_cmds[] = {
        ":type ", ":kind ", ":info ", ":browse ", ":load ", ":reload",
        ":module ", ":show ", ":set ", ":unset ", ":clear", ":reset",
        ":help", ":quit", NULL
    };
    static const char *show_opts[] = { "bindings", "imports", "modules", "options", NULL };
    static const char *set_opts[]  = { "-O0", "-O1", "-O2", "-Wall", "-Wno-all", "+region ", "prompt ", NULL };

    int cur = *pos;
    int s0 = skip_ws(buf, cur, 0);
    int tok_start = cur;
    int kw_end;

    cand_reset();

    if (s0 < cur && buf[s0] == ':') {
        int has_sp = 0;
        for (int i = s0; i < cur; i++) {
            if (buf[i] == ' ' || buf[i] == '\t') { has_sp = 1; break; }
        }
        if (!has_sp) {
            tok_start = s0;
            for (int i = 0; colon_cmds[i]; i++) {
                cand_add_prefix(colon_cmds[i], buf + tok_start, cur - tok_start);
            }
        } else if ((kw_end = match_kw_at(buf, cur, s0, ":l")) >= 0 ||
                   (kw_end = match_kw_at(buf, cur, s0, ":load")) >= 0) {
            tok_start = skip_ws(buf, cur, kw_end);
            collect_path_candidates(buf + tok_start, cur - tok_start);
        } else if ((kw_end = match_kw_at(buf, cur, s0, ":b")) >= 0 ||
                   (kw_end = match_kw_at(buf, cur, s0, ":browse")) >= 0) {
            tok_start = skip_ws(buf, cur, kw_end);
            collect_module_candidates(buf + tok_start, cur - tok_start);
        } else if ((kw_end = match_kw_at(buf, cur, s0, ":m")) >= 0 ||
                   (kw_end = match_kw_at(buf, cur, s0, ":module")) >= 0) {
            tok_start = cur;
            while (tok_start > kw_end && is_mod_char(buf[tok_start - 1])) tok_start--;
            collect_module_candidates(buf + tok_start, cur - tok_start);
        } else if ((kw_end = match_kw_at(buf, cur, s0, ":show")) >= 0) {
            tok_start = skip_ws(buf, cur, kw_end);
            for (int i = 0; show_opts[i]; i++) {
                cand_add_prefix(show_opts[i], buf + tok_start, cur - tok_start);
            }
        } else if ((kw_end = match_kw_at(buf, cur, s0, ":set")) >= 0) {
            tok_start = skip_ws(buf, cur, kw_end);
            for (int i = 0; set_opts[i]; i++) {
                cand_add_prefix(set_opts[i], buf + tok_start, cur - tok_start);
            }
        } else {
            tok_start = cur;
            while (tok_start > 0 && is_ident_char(buf[tok_start - 1])) tok_start--;
            if (cur > tok_start) collect_ident_candidates(buf + tok_start, cur - tok_start);
        }
    } else if ((kw_end = match_kw_at(buf, cur, s0, "import")) >= 0 && kw_end < cur) {
        int p1 = skip_ws(buf, cur, kw_end);
        int q_end = match_kw_at(buf, cur, p1, "qualified");
        int p2 = (q_end >= 0 && q_end < cur) ? skip_ws(buf, cur, q_end) : p1;
        int ok_mod = 1;
        for (int i = p2; i < cur; i++) {
            if (!is_mod_char(buf[i])) { ok_mod = 0; break; }
        }
        if (ok_mod) {
            tok_start = p2;
            collect_module_candidates(buf + tok_start, cur - tok_start);
        }
    } else {
        tok_start = cur;
        while (tok_start > 0 && is_ident_char(buf[tok_start - 1])) tok_start--;
        if (cur > tok_start) collect_ident_candidates(buf + tok_start, cur - tok_start);
    }

    if (cand_count == 0) return;
    cand_sort();

    int lcp = (int)t_strlen(cand_buf[0]);
    for (int i = 1; i < cand_count; i++) {
        int j = 0;
        while (j < lcp && cand_buf[i][j] && cand_buf[0][j] == cand_buf[i][j]) j++;
        lcp = j;
    }

    int pfx_len = cur - tok_start;
    if (lcp > pfx_len) {
        int delta = lcp - pfx_len;
        if (*len + delta <= cap) {
            t_memmove(buf + cur + delta, buf + cur, (size_t)(*len - cur));
            t_memcpy(buf + tok_start, cand_buf[0], (size_t)lcp);
            *len += delta;
            *pos += delta;
        }
    }

    if (cand_count > 1) {
        refresh_line(prompt, plen, buf, *len, *len);
        print_candidates();
    }
    refresh_line(prompt, plen, buf, *len, *pos);
}

/* =========================================================================
 * Ctrl+R Incremental Reverse History Search (Shared POSIX & Windows)
 * Returns: 1 if accepted and should submit immediately, 0 if returned to edit.
 * ========================================================================= */

static int find_history_match(const char *q, int qlen, int start_idx) {
    if (start_idx >= hist_count) start_idx = hist_count - 1;
    for (int i = start_idx; i >= 0; i--) {
        if (t_substr_find(hist_buf[i], hist_len[i], q, qlen) >= 0) return i;
    }
    return -1;
}

static void refresh_rsearch(const char *q, int qlen, int match_idx) {
    static char rprompt[300];
    const char *pfx = (match_idx >= 0 || qlen == 0) ? "(reverse-i-search)`" : "(failed reverse-i-search)`";
    int k = (int)t_strlen(pfx);
    t_memcpy(rprompt, pfx, (size_t)k);
    int qshow = qlen > 120 ? 120 : qlen;
    t_memcpy(rprompt + k, q, (size_t)qshow);
    k += qshow;
    rprompt[k++] = '\'';
    rprompt[k++] = ':';
    rprompt[k++] = ' ';
    const char *m = (match_idx >= 0) ? hist_buf[match_idx] : "";
    int mlen = (match_idx >= 0) ? hist_len[match_idx] : 0;
    refresh_line(rprompt, k, m, mlen, mlen);
}

static int run_reverse_search(const char *prompt, int plen, char *buf, int *len, int *pos, int max_len) {
    char query[256];
    int qlen = 0;
    int search_from = hist_count - 1;
    int match_idx = (hist_count > 0) ? (hist_count - 1) : -1;
    refresh_rsearch(query, qlen, match_idx);

    for (;;) {
        KeyEvent ev = read_key_event();
        if (ev.kind == EV_EOF || ev.kind == EV_CTRL_C || ev.kind == EV_CTRL_G) {
            refresh_line(prompt, plen, buf, *len, *pos);
            return 0;
        } else if (ev.kind == EV_ENTER) {
            if (match_idx >= 0) {
                int mlen = hist_len[match_idx] < max_len ? hist_len[match_idx] : max_len;
                t_memcpy(buf, hist_buf[match_idx], (size_t)mlen);
                *len = mlen;
                *pos = mlen;
            }
            refresh_line(prompt, plen, buf, *len, *len);
            return 1;
        } else if (ev.kind == EV_CTRL_R) {
            if (match_idx > 0) {
                int next = find_history_match(query, qlen, match_idx - 1);
                if (next >= 0) {
                    match_idx = next;
                    search_from = next;
                }
            }
            refresh_rsearch(query, qlen, match_idx);
        } else if (ev.kind == EV_BACKSPACE) {
            if (qlen > 0) {
                qlen = utf8_prev_pos(query, qlen);
                search_from = hist_count - 1;
                match_idx = (qlen == 0) ? (hist_count - 1) : find_history_match(query, qlen, search_from);
            }
            refresh_rsearch(query, qlen, match_idx);
        } else if (ev.kind == EV_CHAR) {
            if (qlen + ev.len < (int)sizeof(query) - 1) {
                t_memcpy(query + qlen, ev.bytes, (size_t)ev.len);
                qlen += ev.len;
                int m = find_history_match(query, qlen, search_from);
                if (m < 0) m = find_history_match(query, qlen, hist_count - 1);
                match_idx = m;
            }
            refresh_rsearch(query, qlen, match_idx);
        } else {
            /* ESC, arrows, Tab, Ctrl-A/E, etc.: accept match into edit buffer */
            if (match_idx >= 0) {
                int mlen = hist_len[match_idx] < max_len ? hist_len[match_idx] : max_len;
                t_memcpy(buf, hist_buf[match_idx], (size_t)mlen);
                *len = mlen;
                *pos = (ev.kind == EV_HOME || ev.kind == EV_CTRL_A) ? 0 : mlen;
            }
            refresh_line(prompt, plen, buf, *len, *pos);
            return 0;
        }
    }
}

/* =========================================================================
 * Unified Interactive Line Editor Entry Point
 * Returns:
 *   >= 0 : line length copied into out_buf (without trailing newline)
 *   -1   : EOF (Ctrl-D on empty line or closed stdin)
 *   -2   : cancelled via Ctrl-C
 * ========================================================================= */

int32_t fhsi_term_readline(const char *prompt, int32_t plen, char *out_buf, int32_t out_cap) {
    TermSaved saved;
    if (!term_enter_raw(&saved)) return -1;

    static char buf[FHSI_LINE_MAX];
    static char draft[FHSI_LINE_MAX];
    int max_len = FHSI_LINE_MAX - 1;
    if (out_cap - 1 < max_len) max_len = out_cap - 1;
    if (max_len < 1) max_len = 1;

    int len = 0;
    int pos = 0;
    int draft_len = 0;
    int hist_idx = hist_count;

    refresh_line(prompt, plen, buf, len, pos);

    int32_t result = -1;
    for (;;) {
        KeyEvent ev = read_key_event();
        if (ev.kind == EV_EOF) {
            result = (len > 0) ? len : -1;
            break;
        } else if (ev.kind == EV_ENTER) {
            refresh_line(prompt, plen, buf, len, len);
            term_write("\r\n", 2);
            result = len;
            break;
        } else if (ev.kind == EV_CTRL_C) {
            term_write("^C\r\n", 4);
            result = -2;
            break;
        } else if (ev.kind == EV_CTRL_D) {
            if (len == 0) {
                term_write("\r\n", 2);
                result = -1;
                break;
            } else if (pos < len) {
                int nxt = utf8_next_pos(buf, len, pos);
                t_memmove(buf + pos, buf + nxt, (size_t)(len - nxt));
                len -= (nxt - pos);
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_BACKSPACE) {
            if (pos > 0) {
                int prev = utf8_prev_pos(buf, pos);
                t_memmove(buf + prev, buf + pos, (size_t)(len - pos));
                len -= (pos - prev);
                pos = prev;
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_DELETE) {
            if (pos < len) {
                int nxt = utf8_next_pos(buf, len, pos);
                t_memmove(buf + pos, buf + nxt, (size_t)(len - nxt));
                len -= (nxt - pos);
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_HOME || ev.kind == EV_CTRL_A) {
            pos = 0;
            refresh_line(prompt, plen, buf, len, pos);
        } else if (ev.kind == EV_END || ev.kind == EV_CTRL_E) {
            pos = len;
            refresh_line(prompt, plen, buf, len, pos);
        } else if (ev.kind == EV_LEFT || ev.kind == EV_CTRL_B) {
            if (pos > 0) { pos = utf8_prev_pos(buf, pos); refresh_line(prompt, plen, buf, len, pos); }
        } else if (ev.kind == EV_RIGHT || ev.kind == EV_CTRL_F) {
            if (pos < len) { pos = utf8_next_pos(buf, len, pos); refresh_line(prompt, plen, buf, len, pos); }
        } else if (ev.kind == EV_CTRL_LEFT) {
            while (pos > 0 && buf[pos - 1] == ' ') pos--;
            while (pos > 0 && buf[pos - 1] != ' ') pos = utf8_prev_pos(buf, pos);
            refresh_line(prompt, plen, buf, len, pos);
        } else if (ev.kind == EV_CTRL_RIGHT) {
            while (pos < len && buf[pos] == ' ') pos++;
            while (pos < len && buf[pos] != ' ') pos = utf8_next_pos(buf, len, pos);
            refresh_line(prompt, plen, buf, len, pos);
        } else if (ev.kind == EV_UP || ev.kind == EV_CTRL_P) {
            if (hist_idx > 0) {
                if (hist_idx == hist_count) {
                    t_memcpy(draft, buf, (size_t)len);
                    draft_len = len;
                }
                hist_idx--;
                len = hist_len[hist_idx] < max_len ? hist_len[hist_idx] : max_len;
                t_memcpy(buf, hist_buf[hist_idx], (size_t)len);
                pos = len;
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_DOWN || ev.kind == EV_CTRL_N) {
            if (hist_idx < hist_count) {
                hist_idx++;
                if (hist_idx == hist_count) {
                    len = draft_len;
                    t_memcpy(buf, draft, (size_t)len);
                } else {
                    len = hist_len[hist_idx] < max_len ? hist_len[hist_idx] : max_len;
                    t_memcpy(buf, hist_buf[hist_idx], (size_t)len);
                }
                pos = len;
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_CTRL_R) {
            if (run_reverse_search(prompt, plen, buf, &len, &pos, max_len)) {
                term_write("\r\n", 2);
                result = len;
                break;
            }
        } else if (ev.kind == EV_CTRL_U) {
            if (pos > 0) {
                t_memmove(buf, buf + pos, (size_t)(len - pos));
                len -= pos;
                pos = 0;
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_CTRL_K) {
            len = pos;
            refresh_line(prompt, plen, buf, len, pos);
        } else if (ev.kind == EV_CTRL_W) {
            if (pos > 0) {
                int p = pos;
                while (p > 0 && buf[p - 1] == ' ') p--;
                while (p > 0 && buf[p - 1] != ' ') p = utf8_prev_pos(buf, p);
                t_memmove(buf + p, buf + pos, (size_t)(len - pos));
                len -= (pos - p);
                pos = p;
                refresh_line(prompt, plen, buf, len, pos);
            }
        } else if (ev.kind == EV_CTRL_L) {
            term_clear_screen();
            refresh_line(prompt, plen, buf, len, pos);
        } else if (ev.kind == EV_TAB) {
            handle_tab(prompt, plen, buf, &len, &pos, max_len);
        } else if (ev.kind == EV_CHAR) {
            if (ev.len > 0 && len + ev.len <= max_len) {
                t_memmove(buf + pos + ev.len, buf + pos, (size_t)(len - pos));
                t_memcpy(buf + pos, ev.bytes, (size_t)ev.len);
                len += ev.len;
                pos += ev.len;
                refresh_line(prompt, plen, buf, len, pos);
            }
        }
    }

    term_leave_raw(&saved);
    if (result > 0 && out_buf) {
        t_memcpy(out_buf, buf, (size_t)result);
    }
    return result;
}
