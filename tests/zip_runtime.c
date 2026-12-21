/* Exercise the actual C dispatch, including cache geometries absent on a CI host. */
#include "../rt/fastrt.c"

static uint64_t reference(int mode, uint64_t a, uint64_t b) {
    switch (mode) {
        case 0: return a;
        case 1: return a + b;
        case 2: return a - b;
        case 3: return a ^ b;
        case 4: return a & b;
        case 5: return a | b;
        default: return a * b;
    }
}

/* Integer addresses only. No allocation or reads are needed to check
 * the dependence decision for a row of billions of elements. */
static struct zip_range progression(int64_t first, int64_t stride, int64_t count) {
    uintptr_t start = (UINT64_C(1)<<59) + first*8;
    uintptr_t last = start + (count-1)*stride*8;
    return (struct zip_range){start, start < last ? start : last, start < last ? last : start, 0, stride};
}

static int check_progressions(void) {
    int64_t pitches[] = {INT32_MIN, -113, -23, -9, -6, -2, -1, 0, 1, 2, 3, 4, 7, 15, 121, INT32_MAX};
    for (unsigned a = 0; a < sizeof(pitches)/sizeof(*pitches); ++a)
    for (unsigned b = 0; b < sizeof(pitches)/sizeof(*pitches); ++b) {
        int64_t s = pitches[a], t = pitches[b];
        if (!t) continue;
        for (int64_t n = 65; n <= 257; n = 2*n-1) {
            for (int64_t gap = -17; gap <= 17; ++gap) {
                int64_t offset = (t-s)*(n/2)+gap;
                struct zip_range r = progression(offset,s,n), w = progression(0,t,n);
                int legal = 1;
                for (int64_t i = 0; i < n; ++i) {
                    int64_t pos = offset+s*i, j = pos/t;
                    if (pos%t == 0 && j >= 0 && j < n && j != i) legal = 0;
                }
                if (zip_separate(&r,&w,n) != legal) return 0;
            }
        }
    }
    int64_t n = INT32_MAX;
    struct zip_range r = progression(0,2,n);
    for (int gap = 0; gap <= 2; ++gap) {
        struct zip_range w = progression(5*(n-1)-gap,-3,n);
        if (zip_separate(&r,&w,n) != (gap != 2)) return 0;
    }
    return 1;
}

int fast_main(int32_t argc, char **argv) {
    if (!check_progressions()) return 18;
    (void)argc;
    (void)argv;
    if (strip_rows(512,64,64,8) != 4 || strip_rows(512,64,64,12) != 6 ||
        strip_rows(512,64,128,12) != 12 || strip_rows(1024,128,64,16) != 8 ||
        strip_rows(641,64,64,8) != 32 || strip_rows(512,0,0,0) != 4) return 1;
    if (fast_rt_block_rows(512) < 1 || fast_rt_block_rows(512) > 32) return 2;
    if (argc > 1 && fast_rt_block_rows(512) != 4) return 3;

    uint64_t data[256], expected[256];
    /* Allow the read views to overlap one another and either read
       to be identical to the output. Test partial overlap both ways. */
    int views[][3] = {{0,80,160}, {0,1,160}, {0,80,0}, {0,80,80}, {1,1,1},
                       {0,80,1}, {1,80,0}, {80,0,1}, {80,1,0}, {0,80,32}};
    for (unsigned v = 0; v < sizeof(views)/sizeof(views[0]); v++) {
        int x = views[v][0], y = views[v][1], z = views[v][2];
        for (int mode = 0; mode <= 6; mode++) {
            for (int len = 0; len <= 70; len++) {
                for (int i = 0; i < 256; i++) {
                    data[i] = expected[i] = UINT64_C(0x865374beaedc5467) * (uint64_t)(i+len+1);
                }
                int allow = len > 0 && (x == z || x+len <= z || z+len <= x)
                                    && (y == z || y+len <= z || z+len <= y);
                if (allow) {
                    for (int i = 3; i < 3+len; i++) {
                        expected[z+i] = reference(mode,expected[x+i],expected[y+i]);
                    }
                }
                if (fast_rt_try_zip_int(data+x,75,data+y,75,data+z,75,1,len+1,2,mode) != allow) return 4;
                for (int i = 0; i < 256; i++) if (data[i] != expected[i]) return 5;
            }
        }
    }
    if (fast_rt_try_zip_int(data,-1,data,8,data,8,0,1,0,1) ||
        fast_rt_try_zip_int(data,8,data,7,data,8,0,8,0,1) ||
        fast_rt_try_zip_int(data,8,data,8,data,7,0,8,0,1) ||
        fast_rt_try_zip_int(data,8,data,8,data,8,-1,7,0,1) ||
        fast_rt_try_zip_int(data,8,data,8,data,8,0,7,INT64_MAX,1) ||
        fast_rt_try_zip_int(data,8,data,8,data,8,0,7,-1,1) ||
        fast_rt_try_zip_int(data,8,data,8,data,8,0,7,0,7) ||
        fast_rt_try_zip_int(data,INT64_MAX,data,8,data,8,0,7,0,1)) return 6;
    for (int i = 0; i < 256; i++) if (data[i] != expected[i]) return 7;
    if (zip_profitable(12, 6, 0, 0, 0, 64) || !zip_profitable(16, 6, 0, 0, 0, 64) ||
        zip_profitable(8, 2, 8, 8, 8, 64) || !zip_profitable(8, 2, 0, 0, 0, 64) ||
        zip_profitable(16, 2, 8, 8, 8, 32) || !zip_profitable(16, 2, 8, 8, 8, 128)) return 8;
    /* The oracle enumerates actual read/write pairs. Each successful
       dispatch must have no carried dependence. A refusal may not write. */
    int accepted = 0, rejected = 0;
    for (int sx = -4; sx <= 4; sx++) for (int sy = -4; sy <= 4; sy++)
    for (int sz = -4; sz <= 4; sz++) for (int shift = -3; shift <= 3; shift++) {
        int ox = 68+shift, oy = 88-shift, oz = 68;
        int mode = shift+3;
        for (int i = 0; i < 256; i++) data[i] = expected[i] = UINT64_C(0xa6bb147ca5b3fdbc) * (i+3u);
        int ok = fast_rt_try_affine_int(data,256,data,256,data,256,2,16,sx,ox,sy,oy,sz,oz,mode);
        int legal = sz != 0;
        for (int i = 2; i < 16; i++) {
            for (int j = 2; j < 16; j++) if (i != j &&
                (sz*i+oz == sx*j+ox || sz*i+oz == sy*j+oy || sz*i+oz == sz*j+oz)) legal = 0;
        }
        if (ok != legal) return 9;
        if (ok) {
            accepted++;
            for (int i = 2; i < 16; i++) {
                expected[sz*i+oz] = reference(mode,expected[sx*i+ox],expected[sy*i+oy]);
            }
        } else rejected++;
        for (int i = 0; i < 256; i++) if (data[i] != expected[i]) return 10;
    }
    /* Opposite unit strides take the reverse-copy specialization only
       when disjoint. Use nonzero starts and unaligned group boundaries. */
    for (int len = 1; len <= 95; len++) for (int sign = -1; sign <= 1; sign += 2) {
        for (int gap = 0; gap <= 2; gap++) {
            int start = gap == 0 ? 7 : (gap == 1 ? 7+len-1 : 135);
            int ox = sign > 0 ? 5 : len+8;
            int oz = sign > 0 ? start+len+1 : start-2;
            for (int i = 0; i < 256; i++) data[i] = expected[i] = (uint64_t)(i*i+17);
            int ok = fast_rt_try_affine_int(data,256,data,256,data,256,2,len+2,sign,ox,sign,ox,-sign,oz,0);
            /* A one-cell overlap is at the same lane, so the generic
               congruence test must discharge it even on long rows. */
            int legal = len == 1 || gap != 0;
            if (ok != legal) return 14;
            if (legal) for (int i = 2; i < len+2; i++) expected[oz-sign*i] = expected[ox+sign*i];
            for (int i = 0; i < 256; i++) if (data[i] != expected[i]) return 15;
        }
    }
    if (fast_rt_try_affine_int(data,256,data,256,data,256,1,24,-1,22,-1,22,1,100,0) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,1,24,1,0,1,0,-1,INT64_MAX,0) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,1,24,-1,32,-1,32,1,233,0)) return 16;
    for (int i = 0; i < 256; i++) if (data[i] != expected[i]) return 17;
    if (!accepted || !rejected ||
        !fast_rt_try_affine_int(data,256,data,256,data,256,0,40,3,0,3,2,3,1,1) ||
        !fast_rt_try_affine_int(data,256,data,256,data,256,0,70,-1,69,-1,149,-1,229,2)) return 11;
    for (int i = 0; i < 256; i++) expected[i] = data[i];
    if (fast_rt_try_affine_int(data,256,data,256,data,256,0,4,INT64_MIN,0,1,0,1,0,1) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,0,4,1,0,1,INT64_MAX,1,0,1) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,0,INT64_MAX,1,0,1,0,1,0,1) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,0,4,1,0,1,0,-1,2,1) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,0,4,1,1,1,0,1,0,1) ||
        fast_rt_try_affine_int(data,256,data,256,data,256,0,4,1,0,1,1,1,0,1)) return 12;
    for (int i = 0; i < 256; i++) if (data[i] != expected[i]) return 13;
    return 0;
}
