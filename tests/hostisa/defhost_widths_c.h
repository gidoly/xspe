/* defhost_widths_c.h - C declarations verifying native, fixed -32/-64, and molded DEFHOST ABI widths.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef TEST_DEFHOST_WIDTHS_C_H
#define TEST_DEFHOST_WIDTHS_C_H

#include "ctilrt.h"
#ifdef CTIL_HOST_H
#include CTIL_HOST_H
#endif

#ifndef CTIL_HOST_WORD_BITS
#error "CTIL_HOST_H did not define CTIL_HOST_WORD_BITS"
#endif

#if CTIL_HOST_WORD_BITS == 64
uint64_t CTIL_N(host_wnative_add)(uint64_t addr, uint64_t cnt, int64_t delta);
int64_t CTIL_N(host_wnative_diff)(uint64_t a, uint64_t b);
#elif CTIL_HOST_WORD_BITS == 32
uint32_t CTIL_N(host_wnative_add)(uint32_t addr, uint32_t cnt, int32_t delta);
int32_t CTIL_N(host_wnative_diff)(uint32_t a, uint32_t b);
#else
#error "unexpected CTIL_HOST_WORD_BITS in defhost_widths_c.h"
#endif

int32_t CTIL_N(host_wfixed_32)(uint32_t a, int32_t b);
uint64_t CTIL_N(host_wfixed_64)(uint64_t a, uint64_t b);
int32_t CTIL_N(host_wmold_read_32)(uint32_t ea, uint32_t n);

#endif
