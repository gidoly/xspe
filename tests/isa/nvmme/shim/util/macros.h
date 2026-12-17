/* SPDX-License-Identifier: GPL-3.0-or-later */
/* mme2_sim: what Mesa's mme_tu104.c and mme_tu104_sim.c take from Mesa's util/macros.h, written again for the test
   (simref.c). Only the names they use. */
#ifndef XSPE_MME2_SHIM_MACROS_H
#define XSPE_MME2_SHIM_MACROS_H
#include <assert.h>
#include <stdlib.h>
#include <string.h> /* mme_tu104_sim.c calls memcpy and has it through Mesa's headers */
#define ENUM_PACKED __attribute__((packed))
#define UNREACHABLE(msg) (assert(!(msg)), abort())
#define ARRAY_SIZE(a) (sizeof(a) / sizeof((a)[0]))
#define BITFIELD_BIT(b) (1u << (b))
#define BITFIELD_MASK(b) ((b) == 32 ? 0xffffffffu : (1u << (b)) - 1)
#define MAX2(a, b) ((a) > (b) ? (a) : (b))
#endif
