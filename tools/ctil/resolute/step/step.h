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

/* the C compiler's letter for a register of 128 bits, and how a word of code that it names registers in is written:
 * %N prints vK or xK, whose number the assembler looks up */
#if defined(__x86_64__)
#define CTIL_STEP_R "x"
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

/* 16 bytes of guest memory, the first the lowest (HOST-STEP-READ); where they are not one span, as two words */
CTIL_SPLIT CTIL_N(u128) CTIL_N(host_step_read_split)(uint32_t ea)
{
	return CTIL_N(mk128)(__builtin_bswap64(CTIL_N(host_mem_read64)((uint32_t)(ea + 8))), __builtin_bswap64(CTIL_N(host_mem_read64)(ea)));
}
CTIL_INLINE CTIL_N(u128) CTIL_N(host_step_read)(uint32_t ea)
{
#if CTIL_STEP_ASM
	if (CTIL_MEM_FITS(ea, 16)) {
		const uint8_t *p = CTIL_N(mem_span)(ea, 16);
		if (__builtin_expect(CTIL_MEM_SPAN_OK(p), 1)) {
			CTIL_N(stepv) v;
			memcpy(&v, p, 16);
			return CTIL_N(step_out)(v);
		}
	}
#endif
	return CTIL_N(host_step_read_split)(ea);
}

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
