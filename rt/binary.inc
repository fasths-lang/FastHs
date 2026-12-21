/* Positive widths select little endian, negative widths big endian.
   Constant-size memcpy permits unaligned loads on every target. */
static inline __attribute__((always_inline)) int binary_width(int64_t code, int64_t len, int64_t off) {
    if (code != 1 && code != 2 && code != -2 && code != 4 && code != -4 &&
        code != 8 && code != -8) fast_rt_panic("invalid binary width");
    int n = code < 0 ? -(int)code : (int)code;
    if (off < 0 || off > len || len - off < n) fast_rt_panic("binary field out of bounds");
    return n;
}

static inline __attribute__((always_inline)) int binary_swap(int64_t code) {
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
    return code > 0;
#else
    return code < 0;
#endif
}

int64_t fast_rt_binary_read(const char *p, int64_t len, int64_t off, int64_t code) {
    int n = binary_width(code, len, off);
    const char *src = p + off;
    if (n == 1) return (unsigned char)*src;
    if (n == 2) {
        uint16_t x;
        __builtin_memcpy(&x, src, 2);
        return binary_swap(code) ? __builtin_bswap16(x) : x;
    }
    if (n == 4) {
        uint32_t x;
        __builtin_memcpy(&x, src, 4);
        return binary_swap(code) ? __builtin_bswap32(x) : x;
    }
    uint64_t x;
    __builtin_memcpy(&x, src, 8);
    return (int64_t)(binary_swap(code) ? __builtin_bswap64(x) : x);
}

void fast_rt_binary_write(const char *p, int64_t len, int64_t off, int64_t code, int64_t value) {
    int n = binary_width(code, len, off);
    check_writable_str(p, len);
    char *dst = (char *)p + off;
    if (n == 1) {
        *(unsigned char *)dst = (unsigned char)value;
    } else if (n == 2) {
        uint16_t x = binary_swap(code) ? __builtin_bswap16((uint16_t)value) : (uint16_t)value;
        __builtin_memcpy(dst, &x, 2);
    } else if (n == 4) {
        uint32_t x = binary_swap(code) ? __builtin_bswap32((uint32_t)value) : (uint32_t)value;
        __builtin_memcpy(dst, &x, 4);
    } else {
        uint64_t x = binary_swap(code) ? __builtin_bswap64((uint64_t)value) : (uint64_t)value;
        __builtin_memcpy(dst, &x, 8);
    }
}
