/* Extended Haskell 2010 Handle I/O, structured IOError state, errno, and FFI raw memory ops.
   Uses ONLY existing allowlisted OS syscalls (open/read/write/close/lseek/errno), zero malloc. */

static int64_t io_try_depth = 0;
int8_t         fast_rt_io_err_flag = 0;
static int64_t io_err_kind = 0;
static int64_t io_err_handle = -1;
static char    io_err_loc[128];
static int64_t io_err_loc_len = 0;
static char    io_err_msg[512];
static int64_t io_err_msg_len = 0;
static char    io_err_file[512];
static int64_t io_err_file_len = 0;

static FdSlot *find_slot_slow(int fd) {
    for (int i = 0; i < MAX_FD_SLOTS; i++) {
        if (fd_slots[i].used && fd_slots[i].fd == fd) {
            last_fd_slot = &fd_slots[i];
            return last_fd_slot;
        }
    }
    return 0;
}

static inline __attribute__((always_inline)) FdSlot *find_slot(int fd) {
    if (last_fd_slot && last_fd_slot->used && last_fd_slot->fd == fd)
        return last_fd_slot;
    return find_slot_slow(fd);
}

/* Only registered seekable files may read ahead. In particular a pipe
   must not lose bytes to a buffer invisible to its other consumers. */
static int refill_input(FdSlot *s) {
    if (s->pos) flush_slot(s);
    size_t n = s->buf_size > 0 && s->buf_size < FD_BUF_SIZE
        ? (size_t)s->buf_size : FD_BUF_SIZE;
    int64_t r;
    do {
        r = os_read(s->fd, fd_buffers[s - fd_slots], n);
    } while (r < 0 && errno == EINTR);
    s->read_pos = 0;
    s->read_end = r > 0 ? (size_t)r : 0;
    s->eof_flag = r == 0;
    return r > 0 ? 0 : (r == 0 ? -1 : -2);
}

static int read_raw_byte(int fd) {
    if (fd == 0) {
        return next_char();
    }
    FdSlot *s = find_slot(fd);
    if (s && s->unget_ch >= 0) {
        int ch = s->unget_ch;
        s->unget_ch = -1;
        return ch;
    }
    if (s && s->restore_position && s->buf_mode) {
        if (s->read_pos == s->read_end) {
            int rc = refill_input(s);
            if (rc) return rc;
        }
        return (unsigned char)fd_buffers[s - fd_slots][s->read_pos++];
    }
    if (s && s->pos) flush_slot(s);
    unsigned char b = 0;
    int64_t r;
    do {
        r = os_read(fd, (char *)&b, 1);
    } while (r < 0 && errno == EINTR);
    if (r <= 0) {
        if (s && r == 0) s->eof_flag = 1;
        return r == 0 ? -1 : -2;
    }
    if (s) s->eof_flag = 0;
    return (int)b;
}

static void unget_raw_byte(int fd, int b) {
    if (b < 0) return;
    if (fd == 0) {
        if (in_pos > 0) {
            in_pos--;
            in_buf[in_pos] = (char)b;
        }
        return;
    }
    FdSlot *s = find_or_alloc_slot(fd);
    if (s) {
        if (s->read_pos) s->read_pos--;
        else s->unget_ch = b;
        s->eof_flag = 0;
    }
}

int64_t fast_rt_open_mode(const char *p, int64_t len, int64_t mode) {
    const PathChar *path = copy_path(p, len);
    int fd = os_open_mode(path, (int)mode);
    if (fd < 0) return -1;
    FdSlot *s = find_or_alloc_slot(fd);
    if (!s) {
        os_close(fd);
        errno = EMFILE;
        return -1;
    }
    s->mode = (int)mode;
    s->buf_mode = 2; /* BlockBuffering */
    s->buf_size = 0;
    clear_input(s);
    int saved_errno = errno;
    int readable = fd != 0 && (mode == 0 || mode == 3);
    s->restore_position = readable && os_seek(fd, 0, SEEK_CUR) >= 0 ? rewind_input : 0;
    errno = saved_errno;
    return (int64_t)fd;
}

void fast_rt_h_flush(int64_t fd64) {
    FdSlot *s = find_slot((int)fd64);
    if (s) flush_slot(s);
}

int64_t fast_rt_h_get_char(int64_t fd64) {
    int fd = (int)fd64;
    int b0 = read_raw_byte(fd);
    if (b0 < 0) return (int64_t)b0;
    if (b0 < 0x80) return (int64_t)b0;
    if ((b0 & 0xE0) == 0xC0) {
        int b1 = read_raw_byte(fd);
        if (b1 < 0) return (int64_t)b0;
        return (int64_t)(((b0 & 0x1F) << 6) | (b1 & 0x3F));
    }
    if ((b0 & 0xF0) == 0xE0) {
        int b1 = read_raw_byte(fd);
        int b2 = read_raw_byte(fd);
        if (b1 < 0 || b2 < 0) return (int64_t)b0;
        return (int64_t)(((b0 & 0x0F) << 12) | ((b1 & 0x3F) << 6) | (b2 & 0x3F));
    }
    if ((b0 & 0xF8) == 0xF0) {
        int b1 = read_raw_byte(fd);
        int b2 = read_raw_byte(fd);
        int b3 = read_raw_byte(fd);
        if (b1 < 0 || b2 < 0 || b3 < 0) return (int64_t)b0;
        return (int64_t)(((b0 & 0x07) << 18) | ((b1 & 0x3F) << 12) | ((b2 & 0x3F) << 6) | (b3 & 0x3F));
    }
    return (int64_t)b0;
}

int64_t fast_rt_h_lookahead(int64_t fd64) {
    int fd = (int)fd64;
    int b = read_raw_byte(fd);
    if (b >= 0) unget_raw_byte(fd, b);
    return (int64_t)b;
}

int8_t fast_rt_h_is_eof(int64_t fd64) {
    int fd = (int)fd64;
    FdSlot *s = find_slot(fd);
    if (s) {
        if (s->eof_flag) return 1;
        if (s->unget_ch >= 0 || s->read_pos < s->read_end) return 0;
    }
    int b = read_raw_byte(fd);
    if (b == -1) return 1;
    if (b >= 0) unget_raw_byte(fd, b);
    return 0;
}

/* Aligned slices allocated consecutively from one region are contiguous.
   Keep at most seven bytes back so no alignment padding ends up in a Str.
   No other region allocation may intervene between append and finish. */
typedef struct {
    char *base;
    size_t used, pending;
    char tail[8];
} InputBytes;

static void input_copy(InputBytes *in, const char *src, size_t n) {
    if (!n) return;
    char *dst = fast_alloc_inline((int64_t)n);
    if (!in->used) in->base = dst;
    copy_bytes(dst, src, n);
    in->used += n;
}

static void input_append(InputBytes *in, const char *src, size_t n) {
    /* A Str length must fit signed i64, including the uncommitted tail. */
    size_t remaining = (size_t)INT64_MAX - in->pending;
    if (__builtin_expect(in->used > remaining || n > remaining - in->used, 0))
        fast_rt_panic("input buffer capacity exceeded");
    if (in->pending) {
        while (n && in->pending < 8) {
            in->tail[in->pending++] = *src++;
            n--;
        }
        if (in->pending < 8) return;
        input_copy(in, in->tail, 8);
        in->pending = 0;
    }
    size_t whole = n & ~(size_t)7;
    input_copy(in, src, whole);
    in->pending = n - whole;
    copy_bytes(in->tail, src + whole, in->pending);
}

static void input_finish(InputBytes *in, FastStr *out) {
    input_copy(in, in->tail, in->pending);
    out->ptr = in->used ? in->base : "";
    out->len = (int64_t)in->used;
}

static inline __attribute__((always_inline)) size_t line_bytes(const char *p, size_t n) {
    size_t i = 0;
#if defined(__clang__) && defined(__x86_64__)
    const FastV16 nl = {
        '\n','\n','\n','\n','\n','\n','\n','\n',
        '\n','\n','\n','\n','\n','\n','\n','\n'
    };
    while (n - i >= 16) {
        unsigned mask = (unsigned)__builtin_ia32_pmovmskb128(*(const FastV16 *)(p + i) == nl);
        /* Keep the first-match calculation off the common no-LF path. */
        if (__builtin_expect(mask != 0, 0)) return i + (size_t)__builtin_ctz(mask);
        i += 16;
    }
#endif
    while (n - i >= 8) {
        uint64_t x = ((const FastU64U *)(p + i))->v ^ UINT64_C(0x0a0a0a0a0a0a0a0a);
        uint64_t m = (x - UINT64_C(0x0101010101010101)) & ~x & UINT64_C(0x8080808080808080);
        if (m) {
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
            /* Borrow can mark later lanes too. The first mark is exact. */
            return i + (size_t)(__builtin_ctzll(m) >> 3);
#else
            break;
#endif
        }
        i += 8;
    }
    while (i < n && p[i] != '\n') i++;
    return i;
}

void fast_rt_h_get_line(FastStr *out, int64_t fd64) {
    int fd = (int)fd64;
    FdSlot *s = find_slot(fd);
    InputBytes line = {0};
    int terminated = 0;
    if (s && s->restore_position && s->buf_mode) {
        for (;;) {
            if (s->read_pos == s->read_end && refill_input(s)) break;
            const char *p = fd_buffers[s - fd_slots] + s->read_pos;
            size_t avail = s->read_end - s->read_pos;
            size_t n = line_bytes(p, avail);
            s->read_pos += n;
            if (n < avail) {
                s->read_pos++;
                if (!line.used && !line.pending) {
                    if (n && p[n - 1] == '\r') n--;
                    if (n) {
                        char *dst = (char *)fast_alloc_inline((int64_t)n);
                        copy_bytes(dst, p, n);
                        out->ptr = dst;
                        out->len = (int64_t)n;
                    } else {
                        out->ptr = "";
                        out->len = 0;
                    }
                    return;
                }
                terminated = 1;
            }
            input_append(&line, p, n);
            if (terminated) break;
        }
    } else {
        for (;;) {
            int b = read_raw_byte(fd);
            if (b < 0) break;
            if (b == '\n') { terminated = 1; break; }
            char c = (char)b;
            input_append(&line, &c, 1);
        }
    }
    if (line.pending && line.tail[line.pending - 1] == '\r') {
        line.pending--;
        terminated = 1;
    } else if (!line.pending && line.used && line.base[line.used - 1] == '\r') {
        line.used--;
    }
    input_finish(&line, out);
    if (!terminated && !out->len) out->len = -1; /* EOF sentinel */
}

void fast_rt_h_get_contents(FastStr *out, int64_t fd64) {
    int fd = (int)fd64;
    FdSlot *s = find_slot(fd);
    InputBytes input = {0};
    /* Unregistered descriptors only. Keep this fallback frame below the
       page-probe threshold on Darwin and Win64. */
    char scratch[2048];
    char *buf = scratch;
    size_t size = sizeof(scratch);
    if (fd == 0) {
        input_append(&input, in_buf + in_pos, in_len - in_pos);
        in_pos = in_len;
        buf = in_buf;
        size = IN_BUF_SIZE;
    } else if (s) {
        flush_slot(s);
        buf = fd_buffers[s - fd_slots];
        size = FD_BUF_SIZE;
        if (s->unget_ch >= 0) {
            char c = (char)s->unget_ch;
            input_append(&input, &c, 1);
        }
        input_append(&input, buf + s->read_pos, s->read_end - s->read_pos);
        clear_input(s);
    }
    for (;;) {
        int64_t r = os_read(fd, buf, size);
        if (r < 0 && errno == EINTR) continue;
        if (r <= 0) {
            if (s) s->eof_flag = r == 0;
            break;
        }
        input_append(&input, buf, (size_t)r);
    }
    input_finish(&input, out);
}

int64_t fast_rt_h_seek(int64_t fd64, int64_t whence, int64_t off) {
    int fd = (int)fd64;
    FdSlot *s = find_slot(fd);
    if (s) flush_slot(s);
    int w = (whence == 0) ? SEEK_SET : ((whence == 1) ? SEEK_CUR : SEEK_END);
    if (s && w == SEEK_CUR) {
        int64_t unread = unread_bytes(s);
        if (off < INT64_MIN + unread) { errno = EINVAL; return -1; }
        off -= unread;
    }
    int64_t pos = (int64_t)os_seek(fd, off, w);
    if (pos >= 0 && s) clear_input(s);
    return pos;
}

int64_t fast_rt_h_tell(int64_t fd64) {
    int fd = (int)fd64;
    FdSlot *s = find_slot(fd);
    if (s) flush_slot(s);
    int64_t pos = (int64_t)os_seek(fd, 0, SEEK_CUR);
    if (pos >= 0 && s) pos -= unread_bytes(s);
    return pos;
}

int64_t fast_rt_h_file_size(int64_t fd64) {
    int fd = (int)fd64;
    FdSlot *s = find_slot(fd);
    if (s) flush_slot(s);
    int64_t cur = (int64_t)os_seek(fd, 0, SEEK_CUR);
    if (cur < 0) return -1;
    int64_t end = (int64_t)os_seek(fd, 0, SEEK_END);
    os_seek(fd, cur, SEEK_SET);
    return end;
}

int8_t fast_rt_h_is_seekable(int64_t fd64) {
    int fd = (int)fd64;
    return (os_seek(fd, 0, SEEK_CUR) >= 0) ? 1 : 0;
}

int8_t fast_rt_h_is_open(int64_t fd64) {
    int fd = (int)fd64;
    if (fd == 0 || fd == 1 || fd == 2) return 1;
    return find_slot(fd) ? 1 : 0;
}

int8_t fast_rt_h_is_readable(int64_t fd64) {
    int fd = (int)fd64;
    if (fd == 0) return 1;
    FdSlot *s = find_slot(fd);
    if (!s) return 0;
    return (s->mode == 0 || s->mode == 3) ? 1 : 0;
}

int8_t fast_rt_h_is_writable(int64_t fd64) {
    int fd = (int)fd64;
    if (fd == 1 || fd == 2) return 1;
    FdSlot *s = find_slot(fd);
    if (!s) return 0;
    return (s->mode == 1 || s->mode == 2 || s->mode == 3) ? 1 : 0;
}

void fast_rt_h_set_buf(int64_t fd64, int64_t mode, int64_t sz) {
    FdSlot *s = find_or_alloc_slot((int)fd64);
    if (!s) return;
    flush_slot(s);
    if (s->restore_position && !s->restore_position(s)) return;
    s->buf_mode = (int)mode;
    s->buf_size = sz > 0 && sz < FD_BUF_SIZE ? (int)sz : 0;
}

int64_t fast_rt_h_get_buf(int64_t fd64) {
    FdSlot *s = find_slot((int)fd64);
    if (!s) return ((int)fd64 == 2) ? 0 : 2;
    return (int64_t)s->buf_mode;
}

int64_t fast_rt_get_errno(void) {
    return (int64_t)errno;
}

void fast_rt_set_errno(int64_t e) {
    errno = (int)e;
}

/* Structured catchable IOError state */
void fast_rt_io_try_enter(void) { io_try_depth++; }
void fast_rt_io_try_exit(void)  { if (io_try_depth > 0) io_try_depth--; }
int8_t fast_rt_io_has_err(void) { return fast_rt_io_err_flag; }
void fast_rt_io_clear_err(void) { fast_rt_io_err_flag = 0; }

static int64_t copy_trunc(char *dst, size_t cap, const char *src, int64_t len) {
    if (len <= 0) return 0;
    size_t n = (size_t)len;
    if (n >= cap) n = cap - 1;
    copy_bytes(dst, src, n);
    dst[n] = '\0';
    return (int64_t)n;
}

void fast_rt_io_raise(int64_t kind, int64_t h,
                      const char *loc, int64_t lLen,
                      const char *msg, int64_t mLen,
                      const char *file, int64_t fLen) {
    if (io_try_depth <= 0) {
        fast_rt_flush();
        tracked_finish(1);
        if (lLen > 0) { write_all(2, loc, (size_t)lLen); write_all(2, ": ", 2); }
        if (fLen > 0) { write_all(2, file, (size_t)fLen); write_all(2, ": ", 2); }
        if (mLen > 0) write_all(2, msg, (size_t)mLen);
        else write_all(2, "IOError", 7);
        write_all(2, "\n", 1);
        _exit(1);
    }
    io_err_kind = kind;
    io_err_handle = h;
    io_err_loc_len = copy_trunc(io_err_loc, sizeof(io_err_loc), loc, lLen);
    io_err_msg_len = copy_trunc(io_err_msg, sizeof(io_err_msg), msg, mLen);
    io_err_file_len = copy_trunc(io_err_file, sizeof(io_err_file), file, fLen);
    fast_rt_io_err_flag = 1;
}

int64_t fast_rt_io_err_kind(void)   { return io_err_kind; }
int64_t fast_rt_io_err_handle(void) { return io_err_handle; }
void fast_rt_io_err_loc(FastStr *out)  { out->ptr = io_err_loc;  out->len = io_err_loc_len; }
void fast_rt_io_err_msg(FastStr *out)  { out->ptr = io_err_msg;  out->len = io_err_msg_len; }
void fast_rt_io_err_file(FastStr *out) { out->ptr = io_err_file; out->len = io_err_file_len; }

/* Raw FFI memory helpers (zero libc dependencies) */
static void check_memory_range(int64_t addr, int64_t n) {
    /* Raw pointers require a trusted live object and extent. Reject cases
       that cannot denote any valid range, even on that assumption. */
    if (n < 0 || (n && (!addr || (uint64_t)n > UINTPTR_MAX - (uintptr_t)addr)))
        fast_rt_panic("invalid FFI memory range");
}

void fast_rt_copy_mem(int64_t dst, int64_t src, int64_t n) {
    check_memory_range(dst, n);
    check_memory_range(src, n);
    move_bytes((char *)(uintptr_t)dst, (const char *)(uintptr_t)src, (size_t)n);
}

void fast_rt_move_mem(int64_t dst, int64_t src, int64_t n) {
    fast_rt_copy_mem(dst, src, n);
}

void fast_rt_copy_ptr_to_str(FastStr *out, int64_t src, int64_t n) {
    check_memory_range(src, n);
    char *dst = fast_alloc_inline(n);
    if (n) copy_bytes(dst, (const char *)(uintptr_t)src, (size_t)n);
    out->ptr = dst;
    out->len = n;
}

void fast_rt_fill_mem(int64_t dst, int64_t byte_val, int64_t n) {
    check_memory_range(dst, n);
    unsigned char *d = (unsigned char *)(uintptr_t)dst;
    unsigned char v = (unsigned char)(byte_val & 0xFF);
    for (int64_t i = 0; i < n; i++) d[i] = v;
}

int64_t fast_rt_cstr_len(int64_t addr) {
    const char *s = (const char *)(uintptr_t)addr;
    if (!s) return 0;
    return (int64_t)cstr_len(s);
}
