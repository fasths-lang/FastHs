/*
 * fhsls_io.c — Zero-malloc, cross-platform exact-byte LSP stdio framing
 * (Content-Length header I/O) and cwd helper for FastHs Language Server (fhsls).
 *
 * Linked ONLY into bin/fhsls via Haskell 2010 C FFI (rt/fastrt.o stays untouched).
 */

#include <stdint.h>
#include <stddef.h>

#ifdef _WIN32
#include <direct.h>
#include <fcntl.h>
#include <io.h>
#include <windows.h>
#else
#include <errno.h>
#include <unistd.h>
#endif

static int io_initialized = 0;

void fhsls_io_init(void) {
    if (io_initialized) return;
    io_initialized = 1;
#ifdef _WIN32
    _setmode(0, _O_BINARY);
    _setmode(1, _O_BINARY);
#endif
}

static int64_t raw_read_bytes(int fd, char *buf, size_t n) {
    size_t got = 0;
    while (got < n) {
#ifdef _WIN32
        int r = _read(fd, buf + got, (unsigned int)(n - got));
        if (r < 0) return -1;
        if (r == 0) return (int64_t)got;
        got += (size_t)r;
#else
        ssize_t r = read(fd, buf + got, n - got);
        if (r < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        if (r == 0) return (int64_t)got;
        got += (size_t)r;
#endif
    }
    return (int64_t)got;
}

static int raw_write_all(int fd, const char *buf, size_t n) {
    size_t sent = 0;
    while (sent < n) {
#ifdef _WIN32
        int r = _write(fd, buf + sent, (unsigned int)(n - sent));
        if (r <= 0) return -1;
        sent += (size_t)r;
#else
        ssize_t r = write(fd, buf + sent, n - sent);
        if (r < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        if (r == 0) return -1;
        sent += (size_t)r;
#endif
    }
    return 0;
}

static char to_lower_ascii(char c) {
    if (c >= 'A' && c <= 'Z') return (char)(c + ('a' - 'A'));
    return c;
}

static int starts_with_ci(const char *line, int len, const char *pfx) {
    int i = 0;
    while (pfx[i]) {
        if (i >= len) return 0;
        if (to_lower_ascii(line[i]) != to_lower_ascii(pfx[i])) return 0;
        i++;
    }
    return 1;
}

/*
 * Read one LSP JSON-RPC message framed by `Content-Length: N\r\n\r\n`.
 * Returns:
 *   > 0  : exact byte length of message written into out_buf
 *     0  : clean EOF on stdin
 *    -1  : malformed header or I/O error
 *    -2  : message exceeds cap (body drained so stream stays aligned)
 */
int32_t fhsls_read_message(char *out_buf, int32_t cap) {
    fhsls_io_init();
    if (!out_buf || cap <= 0) return -1;

    char hline[512];
    int content_len = -1;
    int saw_any_header = 0;

    for (;;) {
        int hpos = 0;
        for (;;) {
            char ch = 0;
            int64_t r = raw_read_bytes(0, &ch, 1);
            if (r < 0) return -1;
            if (r == 0) {
                return saw_any_header ? -1 : 0;
            }
            saw_any_header = 1;
            if (ch == '\n') break;
            if (ch != '\r' && hpos + 1 < (int)sizeof(hline)) {
                hline[hpos++] = ch;
            }
        }
        hline[hpos] = '\0';
        if (hpos == 0) {
            /* Blank line terminates header block */
            if (content_len >= 0) break;
            /* Ignore stray blank lines before headers */
            saw_any_header = 0;
            continue;
        }
        if (starts_with_ci(hline, hpos, "content-length:")) {
            int i = 15;
            while (i < hpos && (hline[i] == ' ' || hline[i] == '\t')) i++;
            int val = 0;
            int digits = 0;
            while (i < hpos && hline[i] >= '0' && hline[i] <= '9') {
                val = val * 10 + (hline[i] - '0');
                digits++;
                i++;
            }
            if (digits > 0) content_len = val;
        }
    }

    if (content_len < 0) return -1;
    if (content_len == 0) return 0;

    if (content_len > cap) {
        /* Drain oversized payload so future messages remain aligned */
        char sink[1024];
        int rem = content_len;
        while (rem > 0) {
            int chunk = rem > (int)sizeof(sink) ? (int)sizeof(sink) : rem;
            if (raw_read_bytes(0, sink, (size_t)chunk) != chunk) return -1;
            rem -= chunk;
        }
        return -2;
    }

    int64_t got = raw_read_bytes(0, out_buf, (size_t)content_len);
    if (got != (int64_t)content_len) return -1;
    return (int32_t)content_len;
}

static int format_uint(int32_t n, char *out) {
    char rev[32];
    int len = 0;
    if (n <= 0) {
        out[0] = '0';
        return 1;
    }
    int32_t v = n;
    while (v > 0 && len < 30) {
        rev[len++] = (char)('0' + (v % 10));
        v /= 10;
    }
    for (int i = 0; i < len; i++) {
        out[i] = rev[len - 1 - i];
    }
    return len;
}

int32_t fhsls_write_message(const char *buf, int32_t len) {
    fhsls_io_init();
    if (!buf || len < 0) return -1;
    char hdr[64];
    const char *pfx = "Content-Length: ";
    int pos = 0;
    while (pfx[pos]) { hdr[pos] = pfx[pos]; pos++; }
    pos += format_uint(len, hdr + pos);
    hdr[pos++] = '\r';
    hdr[pos++] = '\n';
    hdr[pos++] = '\r';
    hdr[pos++] = '\n';
    if (raw_write_all(1, hdr, (size_t)pos) != 0) return -1;
    if (len > 0 && raw_write_all(1, buf, (size_t)len) != 0) return -1;
    return 0;
}

int32_t fhsls_getcwd(char *out_buf, int32_t cap) {
    if (!out_buf || cap <= 1) return -1;
#ifdef _WIN32
    wchar_t wbuf[512];
    DWORD wn = GetCurrentDirectoryW(512, wbuf);
    if (wn == 0 || wn >= 512) return -1;
    int n = WideCharToMultiByte(CP_UTF8, 0, wbuf, -1, out_buf, cap, NULL, NULL);
    if (n <= 1) return -1;
    for (int i = 0; i < n - 1; i++) {
        if (out_buf[i] == '\\') out_buf[i] = '/';
    }
    return (int32_t)(n - 1);
#else
    if (!getcwd(out_buf, (size_t)cap)) return -1;
    int32_t n = 0;
    while (out_buf[n]) n++;
    return n;
#endif
}
