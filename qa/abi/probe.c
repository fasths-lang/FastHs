#include <stdint.h>

/* Clang compiles each probe as ordinary C, independently of FastHs lowering.
   On x86-64 SysV, passing -128 as i8 without signext returns +128 at -O2. */
int64_t abi_i8(int8_t x) { return x; }
int64_t abi_i16(int16_t x) { return x; }
int64_t abi_u8(uint8_t x) { return x; }
int64_t abi_u16(uint16_t x) { return x; }
uint8_t abi_invert(uint8_t x) { return (uint8_t)~x; }
int16_t abi_neg(int16_t x) { return (int16_t)-x; }

int16_t abi_wrapped_neg(int16_t x) { return (int16_t)-x; }
int64_t abi_wrapped_ptr(const int64_t *p) { return p == 0; }

int64_t *abi_mixed(int8_t a, float b, uint16_t c, double d, int32_t e,
                   uint32_t f, int64_t g, int64_t h, int64_t i, int64_t *p) {
    if (a != -7 || b != 1.5f || c != 65280 || d != -2.125 ||
        e != INT32_MIN || f != UINT32_MAX || g != INT64_C(4294967297) ||
        h != 8 || i != 9 || !p || ((uintptr_t)p & 7u)) return 0;
    p[1] = p[0] + h + i;
    return p + 1;
}

extern int16_t abi_wrapped_plus(int16_t);
extern int16_t abi_sub16(int16_t, int16_t);
extern uint8_t abi_byte8(uint8_t);
extern double abi_affine(float, double);
int64_t abi_exports(void) {
    if (abi_sub16(-128, 256) != -384) return 1;
    if (abi_byte8(8) != 247) return 2;
    if (abi_affine(1.5f, -2.0) != -2.75) return 3;
    if (abi_wrapped_plus(-258) != -257) return 4;
    return 0;
}
