/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Streaming flat numeric static array initialisers (+ca-rawinit+) and AST fallback:
 * exercises >= 64-element signed/unsigned/64-bit/float/double arrays (negative, hex, octal, binary,
 * digit separators, u/ul/ull/l/ll suffixes, -0.0f/-0.0, unsized [], partial zero-padded tail,
 * trailing comma) plus fallback to AST for designated initialisers, constant expressions, and &sym. */

#include <stdint.h>

/* 1. 72-element static uint32_t array (hex, unsigned suffix, binary, digit separator, trailing comma) */
static const uint32_t u32_tab[72] = {
    0u, 0xFFFFFFFFu, 0x12345678U, 0b1010'0101u, 0777u, 42ul, 100ull, 0xDEADBEEFu,
    8u, 9u, 10u, 11u, 12u, 13u, 14u, 15u,
    16u, 17u, 18u, 19u, 20u, 21u, 22u, 23u,
    24u, 25u, 26u, 27u, 28u, 29u, 30u, 31u,
    32u, 33u, 34u, 35u, 36u, 37u, 38u, 39u,
    40u, 41u, 42u, 43u, 44u, 45u, 46u, 47u,
    48u, 49u, 50u, 51u, 52u, 53u, 54u, 55u,
    56u, 57u, 58u, 59u, 60u, 61u, 62u, 63u,
    64u, 65u, 66u, 67u, 68u, 69u, 70u, 71u,
};

/* 2. Unsized 68-element static int64_t array with unary -/+, 64-bit values, and trailing comma */
static const int64_t s64_unsized[] = {
    -1ll, +2ll, -0x123456789ABCll, 0x7FFFFFFFFFFFFFFFll, -9223372036854775807ll, 0, -42l, 1000000000000ll,
    -8, -9, -10, -11, -12, -13, -14, -15,
    16, 17, 18, 19, 20, 21, 22, 23,
    24, 25, 26, 27, 28, 29, 30, 31,
    32, 33, 34, 35, 36, 37, 38, 39,
    40, 41, 42, 43, 44, 45, 46, 47,
    48, 49, 50, 51, 52, 53, 54, 55,
    56, 57, 58, 59, 60, 61, 62, 63,
    -64, -65, -66, -67,
};
_Static_assert(sizeof(s64_unsized) == 68 * sizeof(int64_t), "unsized rawinit count");

/* 3. Partially initialised 80-element int8_t array (64 explicit + 16 zero-padded tail) */
static const int8_t s8_partial[80] = {
    -128, -1, 0, 1, 127, -42, +42, 7,
    8, 9, 10, 11, 12, 13, 14, 15,
    16, 17, 18, 19, 20, 21, 22, 23,
    24, 25, 26, 27, 28, 29, 30, 31,
    32, 33, 34, 35, 36, 37, 38, 39,
    40, 41, 42, 43, 44, 45, 46, 47,
    48, 49, 50, 51, 52, 53, 54, 55,
    56, 57, 58, 59, 60, 61, 62, 63
};

/* 4. 64-element float array including -0.0f, +0.0f, integer -0 (+0.0f), -1.5f, hex float, integer literals */
static const float f32_tab[64] = {
    -0.0f, 0.0f, -1.5f, 2.25f, 0x1.8p+2f, -3, -0, 0.5,
    8.0f, 9.0f, 10.0f, 11.0f, 12.0f, 13.0f, 14.0f, 15.0f,
    16.0f, 17.0f, 18.0f, 19.0f, 20.0f, 21.0f, 22.0f, 23.0f,
    24.0f, 25.0f, 26.0f, 27.0f, 28.0f, 29.0f, 30.0f, 31.0f,
    32.0f, 33.0f, 34.0f, 35.0f, 36.0f, 37.0f, 38.0f, 39.0f,
    40.0f, 41.0f, 42.0f, 43.0f, 44.0f, 45.0f, 46.0f, 47.0f,
    48.0f, 49.0f, 50.0f, 51.0f, 52.0f, 53.0f, 54.0f, 55.0f,
    56.0f, 57.0f, 58.0f, 59.0f, 60.0f, 61.0f, 62.0f, -63.5f,
};

/* 5. 64-element double array including -0.0, integer -0 (+0.0), and -123.75 */
static const double f64_tab[64] = {
    -0.0, 0.0, -123.75, 0x1.4p+3, -5, -0, 7.25, 8.0,
    8.0, 9.0, 10.0, 11.0, 12.0, 13.0, 14.0, 15.0,
    16.0, 17.0, 18.0, 19.0, 20.0, 21.0, 22.0, 23.0,
    24.0, 25.0, 26.0, 27.0, 28.0, 29.0, 30.0, 31.0,
    32.0, 33.0, 34.0, 35.0, 36.0, 37.0, 38.0, 39.0,
    40.0, 41.0, 42.0, 43.0, 44.0, 45.0, 46.0, 47.0,
    48.0, 49.0, 50.0, 51.0, 52.0, 53.0, 54.0, 55.0,
    56.0, 57.0, 58.0, 59.0, 60.0, 61.0, 62.0, -63.25
};

/* 6. Fallback to AST: >= 64 elements with designated initialiser and constant expression */
static const uint32_t ast_fallback[70] = {
    1u, 2u, 3u + 4u, [10] = 0xCAFEu, [69] = 99u
};

/* 7. Fallback to AST: pointer array with symbol address */
static int target_sym = 777;
static const int *ptr_fallback[64] = {
    &target_sym, 0
};

/* 8. Nested file-scope 2D array and struct with 64-element inner array (tests a-item not clobbering rawinit esz) */
static const uint32_t mat2d[2][64] = {
    {
        0u, 1u, 2u, 3u, 4u, 5u, 6u, 7u, 8u, 9u, 10u, 11u, 12u, 13u, 14u, 15u,
        16u, 17u, 18u, 19u, 20u, 21u, 22u, 23u, 24u, 25u, 26u, 27u, 28u, 29u, 30u, 31u,
        32u, 33u, 34u, 35u, 36u, 37u, 38u, 39u, 40u, 41u, 42u, 43u, 44u, 45u, 46u, 47u,
        48u, 49u, 50u, 51u, 52u, 53u, 54u, 55u, 56u, 57u, 58u, 59u, 60u, 61u, 62u, 63u
    },
    {
        100u, 101u, 102u, 103u, 104u, 105u, 106u, 107u, 108u, 109u, 110u, 111u, 112u, 113u, 114u, 115u,
        116u, 117u, 118u, 119u, 120u, 121u, 122u, 123u, 124u, 125u, 126u, 127u, 128u, 129u, 130u, 131u,
        132u, 133u, 134u, 135u, 136u, 137u, 138u, 139u, 140u, 141u, 142u, 143u, 144u, 145u, 146u, 147u,
        148u, 149u, 150u, 151u, 152u, 153u, 154u, 155u, 156u, 157u, 158u, 159u, 160u, 161u, 162u, 163u
    }
};

struct nested_s {
    uint32_t tag;
    uint32_t vals[64];
};
static const struct nested_s st_nested = {
    0xABCDu,
    {
        200u, 201u, 202u, 203u, 204u, 205u, 206u, 207u, 208u, 209u, 210u, 211u, 212u, 213u, 214u, 215u,
        216u, 217u, 218u, 219u, 220u, 221u, 222u, 223u, 224u, 225u, 226u, 227u, 228u, 229u, 230u, 231u,
        232u, 233u, 234u, 235u, 236u, 237u, 238u, 239u, 240u, 241u, 242u, 243u, 244u, 245u, 246u, 247u,
        248u, 249u, 250u, 251u, 252u, 253u, 254u, 255u, 256u, 257u, 258u, 259u, 260u, 261u, 262u, 263u
    }
};

/* 9. Negated 32-bit unsigned literals in 64-bit integer and double arrays (must bail out to AST for C semantics) */
static const uint64_t u64_neg_u[64] = {
    -1u, -0x80000000, -1, 3, 4, 5, 6, 7,
    8, 9, 10, 11, 12, 13, 14, 15,
    16, 17, 18, 19, 20, 21, 22, 23,
    24, 25, 26, 27, 28, 29, 30, 31,
    32, 33, 34, 35, 36, 37, 38, 39,
    40, 41, 42, 43, 44, 45, 46, 47,
    48, 49, 50, 51, 52, 53, 54, 55,
    56, 57, 58, 59, 60, 61, 62, 63
};

static const double f64_neg_u[64] = {
    -1u, -0x80000000, -2, 3, 4, 5, 6, 7,
    8, 9, 10, 11, 12, 13, 14, 15,
    16, 17, 18, 19, 20, 21, 22, 23,
    24, 25, 26, 27, 28, 29, 30, 31,
    32, 33, 34, 35, 36, 37, 38, 39,
    40, 41, 42, 43, 44, 45, 46, 47,
    48, 49, 50, 51, 52, 53, 54, 55,
    56, 57, 58, 59, 60, 61, 62, 63
};

static uint32_t f32_to_u32(float x) {
    union { float f; uint32_t u; } u;
    u.f = x;
    return u.u;
}

static uint64_t f64_to_u64(double x) {
    union { double d; uint64_t u; } u;
    u.d = x;
    return u.u;
}

int check(int k) {
    if (k == 0) {
        if (u32_tab[0] != 0u) return 1;
        if (u32_tab[1] != 0xFFFFFFFFu) return 2;
        if (u32_tab[2] != 0x12345678u) return 3;
        if (u32_tab[3] != 0xA5u) return 4;
        if (u32_tab[4] != 0777u) return 5;
        if (u32_tab[5] != 42u) return 6;
        if (u32_tab[6] != 100u) return 7;
        if (u32_tab[7] != 0xDEADBEEFu) return 8;
        if (u32_tab[71] != 71u) return 9;
        return 0;
    }
    if (k == 1) {
        if (s64_unsized[0] != -1ll) return 10;
        if (s64_unsized[1] != 2ll) return 11;
        if (s64_unsized[2] != -0x123456789ABCll) return 12;
        if (s64_unsized[3] != 0x7FFFFFFFFFFFFFFFll) return 13;
        if (s64_unsized[4] != -9223372036854775807ll) return 14;
        if (s64_unsized[67] != -67ll) return 15;
        if (s8_partial[0] != -128) return 16;
        if (s8_partial[4] != 127) return 17;
        if (s8_partial[63] != 63) return 18;
        if (s8_partial[64] != 0 || s8_partial[79] != 0) return 19;
        return 0;
    }
    if (k == 2) {
        if (f32_to_u32(f32_tab[0]) != 0x80000000u) return 20; /* -0.0f */
        if (f32_to_u32(f32_tab[1]) != 0x00000000u) return 21; /* +0.0f */
        if (f32_tab[2] != -1.5f) return 22;
        if (f32_tab[4] != 6.0f) return 23;
        if (f32_tab[5] != -3.0f) return 24;
        if (f32_to_u32(f32_tab[6]) != 0x00000000u) return 241; /* integer -0 -> +0.0f */
        if (f32_tab[63] != -63.5f) return 25;
        if (f64_to_u64(f64_tab[0]) != 0x8000000000000000ull) return 26; /* -0.0 */
        if (f64_to_u64(f64_tab[1]) != 0x0000000000000000ull) return 27; /* +0.0 */
        if (f64_tab[2] != -123.75) return 28;
        if (f64_tab[3] != 10.0) return 29;
        if (f64_tab[4] != -5.0) return 30;
        if (f64_to_u64(f64_tab[5]) != 0x0000000000000000ull) return 301; /* integer -0 -> +0.0 */
        if (f64_tab[63] != -63.25) return 31;
        return 0;
    }
    if (k == 3) {
        if (ast_fallback[0] != 1u || ast_fallback[2] != 7u) return 32;
        if (ast_fallback[10] != 0xCAFEu || ast_fallback[69] != 99u) return 33;
        if (ast_fallback[11] != 0u) return 34;
        if (ptr_fallback[0] != &target_sym || *ptr_fallback[0] != 777) return 35;
        if (ptr_fallback[1] != 0) return 36;
        if (mat2d[0][0] != 0u || mat2d[0][63] != 63u) return 37;
        if (mat2d[1][0] != 100u || mat2d[1][63] != 163u) return 38;
        if (st_nested.tag != 0xABCDu || st_nested.vals[0] != 200u || st_nested.vals[63] != 263u) return 39;
        if (u64_neg_u[0] != 0x00000000FFFFFFFFull) return 40;
        if (u64_neg_u[1] != 0x0000000080000000ull) return 41;
        if (u64_neg_u[2] != 0xFFFFFFFFFFFFFFFFull) return 42;
        if (f64_neg_u[0] != 4294967295.0) return 43;
        if (f64_neg_u[1] != 2147483648.0) return 44;
        if (f64_neg_u[2] != -2.0) return 45;
        return 0;
    }
    return 99;
}

#ifdef RAWINIT_MAIN
int main(void) {
    for (int k = 0; k < 4; k++) {
        int r = check(k);
        if (r != 0) return r;
    }
    return 0;
}
#endif
