/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Old-style (K&R) definitions and declarations without a prototype. Lowered
 * by xcc (interpreter and cbcaot) and built by the build's C compiler in
 * gnu17 with -fpermissive (driver.c): one golden file for all. */
#include <stdint.h>

static int later();

/* -fpermissive: implicit int, and a call that declares its function */
static
implied(x)
{
	return undeclared(x) + 1;
}

int
undeclared(x)
{
	return x * 7;
}

/* a library function declared without a prototype takes its built-in one, as with GCC */
extern int abs();
extern __SIZE_TYPE__ strlen();

/* GNU's other spellings, and __alignof__ of an expression */
__const__ int fixed = 30;
static _Alignas(32) char wide[3];
static __volatile__ int live = 2;

static int
narrow(c, uc, s, f, p, n)
	char c;
	unsigned char uc;
	short s;
	float f;
	int *p, n[];
{
	return c * 1000000 + uc * 1000 + s * 100 + (int)(f * 4) * 10 + *p + n[1] + (int)sizeof c + (int)sizeof f * 100;
}

static int
spread(a, b, c, d, e, f, g, h, i, j)
	int a, b, c, d, e, f, g, h;
	float i;
	char j;
{
	return a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * g + 8 * h + (int)(i * 100) + j * 1000;
}

/* a prototype before the old-style definition: the caller converts to it */
static int typed(float, char);
static int
typed(f, c)
	float f;
	char c;
{
	return (int)(f * 8) + c;
}

static int
calls_before()
{
	return later(20, 3);
}

uint64_t
check(int k)
{
	int x = 5, a[2] = {0, 7};
	float g = 2.5f;
	char h = -3;

	switch (k) {
	case 0:
		return (uint64_t)narrow('A', 200, -7, g, &x, a);
	case 1:
		return (uint64_t)narrow(65 + 256, 456, 65536 + 9, 1.25, &x, a);
	case 2:
		return (uint64_t)spread(1, 2, 3, 4, 5, 6, 7, 8, g, h);
	case 3:
		return (uint64_t)typed(3, 70) + strlen("old") * 1000 + abs(-7) * 100000 + __alignof__(wide) * 1000000 +
			(__alignof wide[0] + __alignof__ fixed + live + fixed) * 100000000ull;
	default:
		return (uint64_t)calls_before() + implied(2) * 1000;
	}
}

static int
later(a, b)
	int a, b;
{
	return a * 10 + b;
}

const int ncheck = 5;
