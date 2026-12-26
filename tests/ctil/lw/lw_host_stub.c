/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Tiny C99 extern host helpers linked into both lower.lisp and btil ctil --emit in ctil_lower. */
#include <stdint.h>

static int64_t g_lw_host_acc = 0;

int64_t kit_host_test_add(int64_t a, int64_t b);
uint32_t kit_host_test_mix(uint32_t x, uint32_t y);
void kit_host_test_sink(int64_t v);
int64_t kit_host_test_get(void);

int64_t kit_host_test_add(int64_t a, int64_t b)
{
	return a * 3 + b;
}

uint32_t kit_host_test_mix(uint32_t x, uint32_t y)
{
	return (x ^ (y << 3)) + 17u;
}

void kit_host_test_sink(int64_t v)
{
	g_lw_host_acc = g_lw_host_acc * 10 + v;
}

int64_t kit_host_test_get(void)
{
	return g_lw_host_acc;
}
