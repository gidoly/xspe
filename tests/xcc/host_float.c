/* SPDX-License-Identifier: GPL-3.0-or-later */
/* A float worked out right before a call of the host, in functions so small that the register the call passes it in has a
 * host integer register of its own (tools/cbcaot): the host reads it from the bitcode's state. */
#include <stdio.h>

#define NOINLINE __attribute__((noinline))

/* functions of the host's libm that no C standard names: xcc's library, which has <math.h>'s own, leaves them to it */
float significandf(float);
double significand(double);
float dremf(float, float);

NOINLINE float below(float x, float y) { return significandf(x * y); }
NOINLINE double below_wide(double x, double y) { return significand(x * y); }
NOINLINE float rest(float x, float y) { return dremf(x + y, x - y); }
NOINLINE float twice(float x, float y) { return significandf(x * y) + significandf(x / y); }

/* the row of a texture at row P of the picture */
NOINLINE long
row(int p, float v0, float v1, int y0, float dy)
{
	return (long)dremf(v0 + (v1 - v0) * ((float)(p * 16 - y0) / dy), 4096.0f) >> 4;
}

int
main(void)
{
	printf("%g %g %g %g\n", below(3.5f, 2.5f), below_wide(3.5, 2.5), rest(7.5f, 2.0f), twice(3.5f, 1.5f));
	for (int p = 0; p < 448; p += 63)
		printf("%ld ", row(p, 0, 7168, 0, 7168));
	printf("\n");
	return 0;
}
