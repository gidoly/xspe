/* step.h - a kernel's steps in C: words into 128 bits and out of them, and the host's instructions that the build found.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The C of src/core/step.lisp's DEFHOSTs. The build writes the instructions, one inline function each, into stepgen.h
 * (cmake/stepsc.lisp, from the host's DEFINSNs): the C compiler places their registers. Lanes are vector elements to
 * it, so a lane taken out of one step's result and put into the next one's operand is a shuffle, or nothing.
 *
 * A compiler that cannot take an instruction (tools/xcc) has CTIL_STEP_ASM 0: it compiles a kernel's form with
 * instructions like any other code and never runs it (HOST-STEP-ASM). */
#ifndef CTIL_STEP_H
#define CTIL_STEP_H

#include "ctilrt.h"

#if defined(__GNUC__) && !defined(__xspe_cc__) && (defined(__x86_64__) || defined(__aarch64__)) && !defined(__AARCH64EB__)
#define CTIL_STEP_ASM 1
typedef uint64_t CTIL_N(stepv) __attribute__((vector_size(16)));
typedef uint8_t CTIL_N(stepv8) __attribute__((vector_size(16)));
typedef uint16_t CTIL_N(stepv16) __attribute__((vector_size(16)));
typedef uint32_t CTIL_N(stepv32) __attribute__((vector_size(16)));
typedef uint64_t CTIL_N(stepv64) __attribute__((vector_size(16)));

CTIL_INLINE CTIL_N(stepv) CTIL_N(step_in)(CTIL_N(u128) a) { return (CTIL_N(stepv)){ a.lo, a.hi }; }
CTIL_INLINE CTIL_N(u128) CTIL_N(step_out)(CTIL_N(stepv) a) { return CTIL_N(mk128)(a[1], a[0]); }

/* 256 and 512 bits, where the build found instructions for them */
#define CTIL_STEP_WIDE(w, ...)                                                                                        \
	typedef uint64_t CTIL_N(stepv##w) __attribute__((vector_size(w / 8)));                                        \
	CTIL_INLINE CTIL_N(stepv##w) CTIL_N(step_in##w)(CTIL_N(u##w) a) { return (CTIL_N(stepv##w)){ __VA_ARGS__ }; }
CTIL_STEP_WIDE(256, a.lo.lo, a.lo.hi, a.hi.lo, a.hi.hi)
CTIL_STEP_WIDE(512, a.lo.lo.lo, a.lo.lo.hi, a.lo.hi.lo, a.lo.hi.hi, a.hi.lo.lo, a.hi.lo.hi, a.hi.hi.lo, a.hi.hi.hi)
CTIL_INLINE CTIL_N(u256) CTIL_N(step_out256)(CTIL_N(stepv256) a) { return CTIL_N(mk256)(a[3], a[2], a[1], a[0]); }
CTIL_INLINE CTIL_N(u512) CTIL_N(step_out512)(CTIL_N(stepv512) a)
{
	return CTIL_N(mk512)(a[7], a[6], a[5], a[4], a[3], a[2], a[1], a[0]);
}
typedef uint32_t CTIL_N(stepw256) __attribute__((vector_size(32)));
typedef uint32_t CTIL_N(stepw512) __attribute__((vector_size(64)));

/* the C compiler's letter for a register of 128 bits (256 too; for 512 the one that has all 32), and how a word of code that
 * it names registers in is written: %N prints vK or xK, whose number the assembler looks up */
#if defined(__x86_64__)
#define CTIL_STEP_R "x"
#define CTIL_STEP_R512 "v"
#else
#define CTIL_STEP_R "w"
#define CTIL_STEP_WORD(w)                                                                                             \
	".ifndef .Lstep_v31\n.irp n,0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31\n" \
	".set .Lstep_v\\n, \\n\n.set .Lstep_x\\n, \\n\n.endr\n.endif\n.inst " w
#endif

#define CTIL_STEP_LANE(w) return ((CTIL_N(stepv##w))CTIL_N(step_in)(v))[i]
#define CTIL_STEP_LANES(w, n, ...) return CTIL_N(step_out)((CTIL_N(stepv))(CTIL_N(stepv##w)){ __VA_ARGS__ })
#else
#define CTIL_STEP_ASM 0
#define CTIL_STEP_LANE(w) return (uint##w##_t)((i * w < 64U ? v.lo : v.hi) >> (i * w & 63U))
#define CTIL_STEP_LANES(w, n, ...)                                                                                    \
	const uint##w##_t l[n] = { __VA_ARGS__ };                                                                     \
	uint64_t half[2] = { 0, 0 };                                                                                  \
	uint32_t i;                                                                                                   \
	for (i = 0; i < n; i++)                                                                                       \
		half[i * w / 64U] |= (uint64_t)l[i] << (i * w & 63U);                                                 \
	return CTIL_N(mk128)(half[1], half[0])
#endif

CTIL_INLINE uint8_t CTIL_N(host_step_lane8)(CTIL_N(u128) v, uint32_t i) { CTIL_STEP_LANE(8); }
CTIL_INLINE uint16_t CTIL_N(host_step_lane16)(CTIL_N(u128) v, uint32_t i) { CTIL_STEP_LANE(16); }
CTIL_INLINE uint32_t CTIL_N(host_step_lane32)(CTIL_N(u128) v, uint32_t i) { CTIL_STEP_LANE(32); }
CTIL_INLINE uint64_t CTIL_N(host_step_lane64)(CTIL_N(u128) v, uint32_t i) { CTIL_STEP_LANE(64); }
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_lanes64)(uint64_t a, uint64_t b) { CTIL_STEP_LANES(64, 2, a, b); }
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_lanes32)(uint32_t a, uint32_t b, uint32_t c, uint32_t d)
{
	CTIL_STEP_LANES(32, 4, a, b, c, d);
}
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_lanes16)(uint16_t a, uint16_t b, uint16_t c, uint16_t d, uint16_t e, uint16_t f,
	uint16_t g, uint16_t h)
{
	CTIL_STEP_LANES(16, 8, a, b, c, d, e, f, g, h);
}
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_lanes8)(uint8_t a, uint8_t b, uint8_t c, uint8_t d, uint8_t e, uint8_t f, uint8_t g,
	uint8_t h, uint8_t i0, uint8_t j, uint8_t k, uint8_t l0, uint8_t m, uint8_t n0, uint8_t o, uint8_t p)
{
	CTIL_STEP_LANES(8, 16, a, b, c, d, e, f, g, h, i0, j, k, l0, m, n0, o, p);
}

/* 16 bytes of guest memory, the first the lowest (HOST-STEP-READ), or 32 or 64. Where they are not one span they are read by
 * words into WORDS, so that it is one load of a whole vector either way: two ways of making one would leave it in pieces */
#if CTIL_STEP_ASM
CTIL_SPLIT const uint8_t *CTIL_N(step_split)(uint32_t ea, uint32_t n, uint64_t *words)
{
	uint32_t i;
	for (i = 0; i < n / 8; i++)
		words[i] = __builtin_bswap64(CTIL_N(host_mem_read64)((uint32_t)(ea + 8 * i)));
	return (const uint8_t *)words;
}
CTIL_INLINE const uint8_t *CTIL_N(step_span)(uint32_t ea, uint32_t n, uint64_t *words)
{
	if (CTIL_MEM_FITS(ea, n)) {
		const uint8_t *p = CTIL_N(mem_span)(ea, n);
		if (__builtin_expect(CTIL_MEM_SPAN_OK(p), 1))
			return p;
	}
	return CTIL_N(step_split)(ea, n, words);
}
#define CTIL_STEP_READ(n, vec, out)                                                                                   \
	uint64_t words[n / 8];                                                                                        \
	CTIL_N(vec) v;                                                                                                \
	memcpy(&v, CTIL_N(step_span)(ea, n, words), n);                                                               \
	return CTIL_N(out)(v)
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_read)(uint32_t ea) { CTIL_STEP_READ(16, stepv, step_out); }
CTIL_INLINE CTIL_N(u256) CTIL_N(host_step_read2)(uint32_t ea) { CTIL_STEP_READ(32, stepv256, step_out256); }
CTIL_INLINE CTIL_N(u512) CTIL_N(host_step_read4)(uint32_t ea) { CTIL_STEP_READ(64, stepv512, step_out512); }
#else
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_read)(uint32_t ea)
{
	return CTIL_N(mk128)(__builtin_bswap64(CTIL_N(host_mem_read64)((uint32_t)(ea + 8))), __builtin_bswap64(CTIL_N(host_mem_read64)(ea)));
}
CTIL_INLINE CTIL_N(u256) CTIL_N(host_step_read2)(uint32_t ea)
{
	return CTIL_N(mk256h)(CTIL_N(host_step_read)((uint32_t)(ea + 16)), CTIL_N(host_step_read)(ea));
}
CTIL_INLINE CTIL_N(u512) CTIL_N(host_step_read4)(uint32_t ea)
{
	return CTIL_N(mk512h)(CTIL_N(host_step_read2)((uint32_t)(ea + 32)), CTIL_N(host_step_read2)(ea));
}
#endif

/* 128 bits side by side, the first the lowest, and one of them again */
CTIL_INLINE CTIL_N(u256) CTIL_N(host_step_join2)(CTIL_N(u128) a, CTIL_N(u128) b) { return CTIL_N(mk256h)(b, a); }
CTIL_INLINE CTIL_N(u512) CTIL_N(host_step_join4)(CTIL_N(u128) a, CTIL_N(u128) b, CTIL_N(u128) c, CTIL_N(u128) d)
{
	return CTIL_N(mk512h)(CTIL_N(mk256h)(d, c), CTIL_N(mk256h)(b, a));
}
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_part2)(CTIL_N(u256) v, uint32_t i) { return i ? v.hi : v.lo; }
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_part4)(CTIL_N(u512) v, uint32_t i)
{
	return i & 2 ? (i & 1 ? v.hi.hi : v.hi.lo) : (i & 1 ? v.lo.hi : v.lo.lo);
}

/* words of 32 bits into 256 or 512 bits and out of them: as elements of the whole vector, which a loop then keeps whole */
#if CTIL_STEP_ASM
#define CTIL_STEP_LANES32(bits, half, ...)                                                                            \
	return CTIL_N(step_out##bits)((CTIL_N(stepv##bits))(CTIL_N(stepw##bits)){ __VA_ARGS__ })
#define CTIL_STEP_LANE32(bits, half) return ((CTIL_N(stepw##bits))CTIL_N(step_in##bits)(v))[i]
#else
#define CTIL_STEP_LANES32(bits, half, ...)                                                                            \
	const uint32_t l[bits / 32] = { __VA_ARGS__ };                                                                \
	CTIL_N(u128) v[bits / 128];                                                                                   \
	uint32_t i;                                                                                                   \
	for (i = 0; i < bits / 128; i++)                                                                              \
		v[i] = CTIL_N(host_step_lanes32)(l[4 * i], l[4 * i + 1], l[4 * i + 2], l[4 * i + 3]);                 \
	return CTIL_N(host_step_join##half)(CTIL_STEP_PARTS##half)
#define CTIL_STEP_PARTS2 v[0], v[1]
#define CTIL_STEP_PARTS4 v[0], v[1], v[2], v[3]
#define CTIL_STEP_LANE32(bits, half) return CTIL_N(host_step_lane32)(CTIL_N(host_step_part##half)(v, i / 4), i % 4)
#endif
CTIL_INLINE CTIL_N(u256) CTIL_N(host_step_lanes32x2)(uint32_t a, uint32_t b, uint32_t c, uint32_t d, uint32_t e, uint32_t f,
	uint32_t g, uint32_t h)
{
	CTIL_STEP_LANES32(256, 2, a, b, c, d, e, f, g, h);
}
CTIL_INLINE CTIL_N(u512) CTIL_N(host_step_lanes32x4)(uint32_t a, uint32_t b, uint32_t c, uint32_t d, uint32_t e, uint32_t f,
	uint32_t g, uint32_t h, uint32_t i0, uint32_t j, uint32_t k, uint32_t l0, uint32_t m, uint32_t n0, uint32_t o, uint32_t p)
{
	CTIL_STEP_LANES32(512, 4, a, b, c, d, e, f, g, h, i0, j, k, l0, m, n0, o, p);
}
CTIL_INLINE uint32_t CTIL_N(host_step_lane32x2)(CTIL_N(u256) v, uint32_t i) { CTIL_STEP_LANE32(256, 2); }
CTIL_INLINE uint32_t CTIL_N(host_step_lane32x4)(CTIL_N(u512) v, uint32_t i) { CTIL_STEP_LANE32(512, 4); }

#include "stepgen.h"

CTIL_INLINE uint32_t CTIL_N(host_step_asm)(void) { return CTIL_STEP_ASM; }

/* a feature of the CPU that the program runs on (HOST-STEP-HAS): how 1 a bit of CPUID, 2 a bit of host_a64_features */
CTIL_INLINE uint32_t CTIL_N(host_step_has)(uint32_t how, uint32_t leaf, uint32_t sub, uint32_t reg, uint32_t bit)
{
#if defined(__x86_64__) || defined(__i386__) || defined(_M_X64)
	return how == 1U && CTIL_N(host_cpuid_ok)() && CTIL_N(host_cpuid)(leaf & 0x80000000U, 0, 0) >= leaf
		&& ((CTIL_N(host_cpuid)(leaf, sub, reg) >> bit) & 1U);
#else
	(void)leaf, (void)sub, (void)reg;
	return how == 2U && ((CTIL_N(host_a64_features)() >> bit) & 1U);
#endif
}
#endif
