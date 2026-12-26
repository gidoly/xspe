/* SPDX-License-Identifier: GPL-3.0-or-later */
/* C99 driver for lw13_engine_store (multi-entry engine module lowered by lw-lower-engine). */
#include <stdint.h>
#include <stdio.h>

extern int64_t eng_reset(void);
extern int64_t eng_push(int64_t v);
extern int64_t eng_dot(int64_t scale);

int main(void)
{
	(void)eng_reset();
	printf("%lld\n", (long long)eng_push(10));
	printf("%lld\n", (long long)eng_push(-3));
	printf("%lld\n", (long long)eng_push(25));
	printf("%lld\n", (long long)eng_dot(4));
	(void)eng_reset();
	printf("%lld\n", (long long)eng_dot(9));
	return 0;
}
