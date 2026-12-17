/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mme2_sim: the functions of Mesa's util/u_math.h that mme_tu104.c, mme_tu104_sim.c and mme_bitpack_helpers.h use:
   the low WIDTH bits of X as a signed number (util_mask_sign_extend), and X of WIDTH bits as one
   (util_sign_extend). */
#ifndef XSPE_MME2_SHIM_U_MATH_H
#define XSPE_MME2_SHIM_U_MATH_H
#include <stdint.h>
static inline int64_t util_mask_sign_extend(uint64_t x, unsigned width) {
    uint64_t sign = 1ull << (width - 1), low = x & ((sign << 1) - 1);
    return (int64_t)(low ^ sign) - (int64_t)sign;
}
static inline int64_t util_sign_extend(uint64_t x, unsigned width) { return util_mask_sign_extend(x, width); }
#endif
