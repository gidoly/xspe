/* defhost_widths_c.c - C implementations for native-width, fixed -32/-64, and DEFHOST-ABI host calls.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "defhost_widths_c.h"

_Static_assert(sizeof(CTIL_N(uword)) == sizeof(uintptr_t),
	       "CTIL_N(uword) must match native uintptr_t");
_Static_assert(sizeof(CTIL_N(sword)) == sizeof(intptr_t),
	       "CTIL_N(sword) must match native intptr_t");
#if defined(__i386__)
_Static_assert(CTIL_HOST_WORD_BITS == 32 && sizeof(void *) == 4,
	       "i486 build must lower with 32-bit native host word width");
#elif defined(__x86_64__) || defined(__aarch64__)
_Static_assert(CTIL_HOST_WORD_BITS == 64 && sizeof(void *) == 8,
	       "64-bit build must lower with 64-bit native host word width");
#endif

#if CTIL_HOST_WORD_BITS == 64
uint64_t CTIL_N(host_wnative_add)(uint64_t addr, uint64_t cnt, int64_t delta)
{
	return (uint64_t)((int64_t)(addr + cnt) + delta);
}

int64_t CTIL_N(host_wnative_diff)(uint64_t a, uint64_t b)
{
	return (int64_t)a - (int64_t)b;
}
#elif CTIL_HOST_WORD_BITS == 32
uint32_t CTIL_N(host_wnative_add)(uint32_t addr, uint32_t cnt, int32_t delta)
{
	return (uint32_t)((int32_t)(addr + cnt) + delta);
}

int32_t CTIL_N(host_wnative_diff)(uint32_t a, uint32_t b)
{
	return (int32_t)a - (int32_t)b;
}
#endif

int32_t CTIL_N(host_wfixed_32)(uint32_t a, int32_t b)
{
	return (int32_t)a + b;
}

uint64_t CTIL_N(host_wfixed_64)(uint64_t a, uint64_t b)
{
	return a + b;
}

int32_t CTIL_N(host_wmold_read_32)(uint32_t ea, uint32_t n)
{
	return (int32_t)(ea + n);
}
