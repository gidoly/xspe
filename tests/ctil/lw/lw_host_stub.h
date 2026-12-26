/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Extern prototypes for lw_host_stub.c (used by btil reference compile; lower.lisp emits its own). */
#ifndef LW_HOST_STUB_H
#define LW_HOST_STUB_H
#include <stdint.h>

extern int64_t kit_host_test_add(int64_t a, int64_t b);
extern uint32_t kit_host_test_mix(uint32_t x, uint32_t y);
extern void kit_host_test_sink(int64_t v);
extern int64_t kit_host_test_get(void);
#endif
