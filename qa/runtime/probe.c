/* Compare the actual C allocation paths and region cursors against an
   independent extent model. Only the test driver uses libc formatting. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "../../rt/fastrt.c"

#define REQUIRE(cond) do { if (!(cond)) { \
    fprintf(stderr, "runtime invariant failed at %d: %s\n", __LINE__, #cond); \
    _exit(2); \
} } while (0)

static uint64_t rng;
static uint64_t draw(void) {
    rng ^= rng << 13;
    rng ^= rng >> 7;
    rng ^= rng << 17;
    return rng;
}

typedef struct {
    size_t at, end;
    unsigned char *marker;
    unsigned char value;
} Extent;

static void verify_random(uint64_t operations, uint64_t seed) {
    rng = seed;
    REQUIRE(rng && operations);
    Extent frames[32] = {0};
    size_t depth = 0, peak = 0, max_depth = 0;
    uint64_t enter = 0, leave = 0, plain = 0, bump = 0, lists = 0, strings = 0;
    for (uint64_t done = 0; done < operations; ++done) {
        uint64_t word = draw();
        Extent *parent = depth ? &frames[depth - 1] : NULL;
        size_t available = parent ? parent->end - parent->at : 4096;
        if (parent && parent->marker) REQUIRE(*parent->marker == parent->value);
        if (parent && (available < 80 || word % 8 == 0)) {
            fast_rt_region_exit();
            depth--;
            leave++;
        } else if (!parent || (depth < 32 && word % 8 == 1)) {
            size_t start = parent ? parent->at : 0;
            size_t limit = parent ? draw() % (available + 1) : available;
            fast_rt_region_enter((int64_t)limit);
            frames[depth++] = (Extent){start, start + limit, NULL, 0};
            if (depth > max_depth) max_depth = depth;
            enter++;
        } else {
            size_t n = draw() % 66;
            unsigned char *base;
            switch (draw() % 4) {
            case 0:
                base = fast_rt_alloc((int64_t)n);
                plain++;
                break;
            case 1:
                base = fast_alloc_inline((int64_t)n);
                bump++;
                break;
            case 2: {
                FastList xs;
                int64_t count = (int64_t)(n % 7 + 1);
                fast_rt_list_alloc(&xs, count, 8);
                REQUIRE(xs.span == 2 * count + 1);
                REQUIRE((unsigned char *)xs.data == fast_pool + parent->at + 24);
                const ListArray *header = (const ListArray *)xs.data - 1;
                REQUIRE(header->used == count && header->capacity == count &&
                        header->owner == (int64_t)depth);
                n = 24 + (size_t)count * 8;
                base = fast_pool + parent->at;
                lists++;
                break;
            }
            default: {
                FastStr str;
                fast_rt_str_alloc(&str, (int64_t)n);
                REQUIRE(str.len == (int64_t)n);
                base = (unsigned char *)str.ptr;
                strings++;
                break;
            }
            }
            REQUIRE(base == fast_pool + parent->at && (uintptr_t)base % 8 == 0);
            size_t used = n ? n : 8;
            parent->marker = base + used - 1;
            parent->value = (unsigned char)word;
            *parent->marker = parent->value;
            parent->at += 8 * ((used + 7) / 8);
            if (parent->at > peak) peak = parent->at;
        }
        REQUIRE(fast_rt_region_depth == (int64_t)depth);
        if (depth) {
            Extent top = frames[depth - 1];
            REQUIRE(fast_rt_cur_ptr == fast_pool + top.at);
            REQUIRE(fast_rt_cur_end == fast_pool + top.end);
            if (top.marker) REQUIRE(*top.marker == top.value);
        } else {
            REQUIRE(!fast_rt_cur_ptr && !fast_rt_cur_end);
        }
    }
    while (depth) {
        fast_rt_region_exit();
        depth--;
    }
    REQUIRE(stats.allocations == (int64_t)(plain + bump + lists + strings));
    REQUIRE(stats.peak == (int64_t)peak && stats.depth == (int64_t)max_depth);
    printf("{\"enter\":%" PRIu64 ",\"exit\":%" PRIu64 ",\"plain\":%" PRIu64
           ",\"inline\":%" PRIu64 ",\"list\":%" PRIu64 ",\"string\":%" PRIu64 "}\n",
           enter, leave, plain, bump, lists, strings);
}

static void exact(void) {
    fast_rt_region_enter(25);
    unsigned char *p = fast_alloc_inline(0);
    REQUIRE(p == fast_pool);
    *p = 97;
    fast_rt_region_enter(17);
    REQUIRE(fast_rt_alloc(1) == p + 8);
    REQUIRE(fast_alloc_inline(9) == p + 16);
    REQUIRE(fast_rt_cur_ptr == fast_rt_cur_end && *p == 97);
    fast_rt_region_exit();
    REQUIRE(fast_rt_cur_ptr == p + 8);
    unsigned char *q = fast_alloc_inline(17);
    REQUIRE(q == p + 8);
    q[16] = 42;
    REQUIRE(*p == 97 && q[16] == 42);
    fast_rt_region_exit();
    REQUIRE(!fast_rt_cur_ptr && !fast_rt_cur_end);
}

static void overlap(void) {
    /* Compare every offset around the 8- and 16-byte cutovers in both
       directions, including identical and adjacent spans. */
    char expected[96], actual[96];
    for (size_t n = 0; n <= 64; ++n) {
        for (size_t src = 0; src <= 24; ++src) {
            for (size_t dst = 0; dst <= 24; ++dst) {
                for (size_t i = 0; i < sizeof actual; ++i)
                    expected[i] = actual[i] = (char)(i * 173 + 5);
                memmove(expected + dst, expected + src, n);
                move_bytes(actual + dst, actual + src, n);
                REQUIRE(!memcmp(actual, expected, sizeof actual));
            }
        }
        /* 0x0b next to 0x0a exercises borrow across byte lanes in
           the eight-byte zero detector. Use unaligned starts too. */
        for (size_t offset = 0; offset < 16; ++offset) {
            for (size_t at = 0; at <= n; ++at) {
                memset(actual, 0x0b, sizeof actual);
                actual[offset + at] = '\n';
                REQUIRE(line_bytes(actual + offset, n) == at);
            }
        }
    }

    fast_rt_region_enter(32);
    FastStr text;
    fast_rt_str_append(&text, "abcdefgh", 8, "ijklmnop", 8);
    fast_rt_str_copy(text.ptr, 16, 1, text.ptr, 15);
    REQUIRE(!memcmp(text.ptr, "aabcdefghijklmno", 16));
    fast_rt_str_copy(text.ptr, 16, 0, text.ptr + 1, 15);
    REQUIRE(!memcmp(text.ptr, "abcdefghijklmnoo", 16));
    fast_rt_str_poke(text.ptr, 16, 15, 'p');
    int64_t addr = (int64_t)(uintptr_t)text.ptr;
    fast_rt_copy_mem(addr + 3, addr, 13);
    REQUIRE(!memcmp(text.ptr, "abcabcdefghijklm", 16));
    fast_rt_move_mem(addr, addr + 3, 13);
    fast_rt_fill_mem(addr + 13, 'x', 3);
    REQUIRE(!memcmp(text.ptr, "abcdefghijklmxxx", 16));
    fast_rt_move_mem(0, 0, 0);
    fast_rt_region_exit();
}

static void lists(void) {
    fast_rt_region_enter(512);
    FastList a, b, c, rev;
    int64_t *slot = fast_rt_list_grow(&a, &(FastList){0, 0}, 8, 8);
    *slot = 19;
    fast_rt_list_append(&b, &a, &a, 8);
    REQUIRE(a.data == b.data && a.span == 3 && b.span == 5);
    /* A branch cannot overwrite the second element of b. */
    fast_rt_list_append(&c, &a, &b, 8);
    REQUIRE(c.data != a.data && c.span == 7);
    ((int64_t *)c.data)[2] = 42;
    fast_rt_list_reverse(&rev, &c, 8);
    REQUIRE(rev.span == -6 && *(int64_t *)rev.data == 42);
    fast_rt_region_enter(128);
    FastList inner;
    fast_rt_list_append(&inner, &b, &rev, 8);
    REQUIRE(inner.data != b.data && inner.span == 11);
    REQUIRE(((int64_t *)inner.data)[2] == 42);
    fast_rt_region_exit();
    REQUIRE(((ListArray *)b.data - 1)->used == 2);
    REQUIRE(((int64_t *)b.data)[1] == 19);
    fast_rt_region_exit();
}

static void handles(int fatal) {
    int64_t opened[MAX_FD_SLOTS - 3];
    for (int i = 0; i < MAX_FD_SLOTS - 3; i++) {
        opened[i] = fast_rt_open_mode("/dev/null", 9, 0);
        REQUIRE(opened[i] >= 0 && fast_rt_h_is_open(opened[i]));
    }
    if (fatal) fast_rt_open_out("/dev/null", 9);
    REQUIRE(fast_rt_open_mode("/dev/null", 9, 0) == -1 && errno == EMFILE);
    fast_rt_close(opened[0]);
    int64_t replacement = fast_rt_open_mode("/dev/null", 9, 0);
    REQUIRE(replacement == opened[0]);
    for (int i = 0; i < MAX_FD_SLOTS - 3; i++) fast_rt_close(opened[i]);
}

int fast_main(int32_t argc, char **argv) {
    REQUIRE(argc >= 2);
    fast_rt_init(argc, argv);
    FastStr s;
    FastList xs;
#define CASE(name) (!strcmp(argv[1], name))
    if (CASE("random")) {
        REQUIRE(argc == 4);
        verify_random(strtoull(argv[2], NULL, 10), strtoull(argv[3], NULL, 10));
    } else if (CASE("exact")) exact();
    else if (CASE("overlap")) overlap();
    else if (CASE("lists")) lists();
    else if (CASE("handles") || CASE("handles_fatal")) handles(CASE("handles_fatal"));
    else if (CASE("depth") || CASE("depth_max")) {
        for (int i = 0; i < 256; i++) fast_rt_region_enter(0);
        if (CASE("depth")) fast_rt_region_enter(0);
        for (int i = 0; i < 256; i++) fast_rt_region_exit();
    } else if (CASE("outside")) fast_alloc_inline(1);
    else if (CASE("underflow")) fast_rt_region_exit();
    else if (CASE("negative_cap")) fast_rt_region_enter(-1);
    else if (CASE("pool")) fast_rt_region_enter(FAST_POOL_SIZE + 1);
    else if (CASE("buffer")) {
        fast_rt_region_enter(65536);
        fast_rt_h_get_line(&s, 0);
        REQUIRE(s.len == 257 && s.ptr[0] == 'a' && s.ptr[256] == 'b');
        fast_rt_h_get_contents(&s, 0);
        REQUIRE(s.len == 10001 && s.ptr[0] == 'c' && s.ptr[10000] == 'd');
        fast_rt_region_exit();
    } else {
        fast_rt_region_enter(64);
        if (CASE("negative_size")) fast_alloc_inline(-1);
        else if (CASE("huge")) fast_alloc_inline(INT64_MAX);
        else if (CASE("exhaust")) { fast_alloc_inline(64); fast_alloc_inline(1); }
        else if (CASE("nested")) { fast_alloc_inline(1); fast_rt_region_enter(57); }
        else if (CASE("grow")) {
            InputBytes input = {.used = (size_t)INT64_MAX - 7, .pending = 7};
            input_append(&input, "x", 1);
        }
        else if (CASE("list_zero_stride")) fast_rt_list_alloc(&xs, 1, 0);
        else if (CASE("list_negative_stride")) fast_rt_list_alloc(&xs, 1, -1);
        else if (CASE("list_multiply")) fast_rt_list_alloc(&xs, INT64_MAX / 3, 16);
        else if (CASE("append")) fast_rt_str_append(&s, "", INT64_MAX, "", 1);
        else if (CASE("str_eq")) fast_rt_str_eq("a", -1, "b", -1);
        else if (CASE("str_cmp")) fast_rt_str_cmp("", -1, "b", 1);
        else if (CASE("str_copy")) fast_rt_str_copy("a", 1, 0, "b", 1);
        else if (CASE("str_poke")) fast_rt_str_poke("a", 1, 0, 'x');
        else if (CASE("str_bounds")) fast_rt_str_copy("x", 1, 1, "a", 1);
        else if (CASE("copy_null")) fast_rt_copy_mem(0, 0, 1);
        else if (CASE("move_negative")) fast_rt_move_mem(0, 0, -1);
        else if (CASE("fill_wrap")) fast_rt_fill_mem(-1, 0, 1);
        else if (CASE("hook")) fast_rt_track_inline(fast_pool, 16);
        /* Isolated positive controls, only run under the corresponding tool. */
        else if (CASE("asan_scope")) {
            volatile unsigned char *p = fast_alloc_inline(8);
            *p = 3;
            fast_rt_region_exit();
            return *p;
        } else if (CASE("asan_padding")) {
            volatile unsigned char *p = fast_alloc_inline(1);
            return p[1];
        } else if (CASE("ubsan")) {
            volatile int64_t high = INT64_MAX;
            return (int)(high + 1);
        } else if (CASE("msan")) {
            volatile unsigned char *p = fast_alloc_inline(1);
            return *p ? 1 : 2;
        } else REQUIRE(0);
        REQUIRE(0);  /* controlled failures above must not return */
    }
    REQUIRE(!fast_rt_region_depth);
    return 0;
}
