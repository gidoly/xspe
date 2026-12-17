/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mme2_sim: the bit packing of Mesa's util/bitpack_helpers.h that mme_bitpack_helpers.h uses: VALUE at bits START
   to END of a 64-bit word, and the mask of those bits. */
#ifndef XSPE_MME2_SHIM_BITPACK_HELPERS_H
#define XSPE_MME2_SHIM_BITPACK_HELPERS_H
#include <stdint.h>
static inline uint64_t util_bitpack_ones(uint32_t start, uint32_t end) {
    return (UINT64_MAX >> (64 - (end - start + 1))) << start;
}
static inline uint64_t util_bitpack_uint(uint64_t v, uint32_t start, uint32_t end) {
    return (v << start) & util_bitpack_ones(start, end);
}
static inline uint64_t util_bitpack_sint(int64_t v, uint32_t start, uint32_t end) {
    return ((uint64_t)v << start) & util_bitpack_ones(start, end);
}
#endif
