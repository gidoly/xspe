/* SPDX-License-Identifier: GPL-3.0-or-later */
/* GCC's built-in forms of library functions, those that take a type or
 * choose by a constant, and the macros of <float.h>'s values. Lowered by xcc
 * (interpreter and cbcaot) and built by the build's C compiler (driver.c):
 * one golden file for all. */
#include <stddef.h>
#include <stdint.h>

static double infinity = __builtin_inf();
static int hits;

__attribute__((noipa, noclone, no_reorder, externally_visible)) static double
once(double x)
{
	hits++;
	return x;
}

static uint64_t
strings(void)
{
	char a[32], b[32];

	__builtin_memset(a, 0, sizeof a);
	__builtin_memcpy(a, "builtin", 8);
	__builtin_strcpy(b, a);
	__builtin_strncat(b, "-forms", 3);
	return __builtin_strlen(b) * 1000 + (__builtin_strcmp(a, b) < 0) * 100 +
	       (__builtin_memcmp(a, b, 7) == 0) * 10 + (__builtin_strchr(b, '-') - b == 7);
}

static uint64_t
constants(void)
{
	volatile int v = 7;

	return __builtin_constant_p(3 * 4) * 1000 + __builtin_constant_p(v) * 100 + __builtin_constant_p("a") * 10 +
	       __builtin_constant_p(v++) + (uint64_t)v * 10000;
}

static uint64_t
types(void)
{
	return __builtin_types_compatible_p(int, const int) * 1u + __builtin_types_compatible_p(int *, char *) * 2u +
	       __builtin_types_compatible_p(int[], int[5]) * 4u + __builtin_types_compatible_p(long, long long) * 8u +
	       __builtin_types_compatible_p(char, signed char) * 16u +
	       __builtin_types_compatible_p(int (*)(int), int (*)(int)) * 32u +
	       __builtin_types_compatible_p(const int *, int *) * 64u + __builtin_choose_expr(1, 128, "no") +
	       sizeof __builtin_choose_expr(0, 1, 2.0) * 256u;
}

static uint64_t
classes(void)
{
	uint64_t r = 0;

	r = r * 2 + !!__builtin_isinf(once(infinity));
	r = r * 2 + !!__builtin_isinf(once(-infinity));
	r = r * 2 + !!__builtin_isinf(once(1.0));
	r = r * 2 + !!__builtin_isnan(once(__builtin_nanf("")));
	r = r * 2 + !!__builtin_isnan(once(infinity));
	r = r * 2 + !!__builtin_isfinite(once(1.0f));
	r = r * 2 + !!__builtin_isfinite(once(infinity));
	r = r * 2 + !!__builtin_signbit(once(-0.0));
	r = r * 2 + !!__builtin_signbit(once(0.0));
	return r * 100 + (uint64_t)hits;
}

static uint64_t
floats(void)
{
	return (__FLT_MAX__ > 3.4e38f) + (__FLT_MIN__ < 1.2e-38f) * 2 + (__DBL_MAX__ > 1.79e308) * 4 +
	       (__DBL_EPSILON__ + 1.0 > 1.0) * 8 + (uint64_t)__DBL_MANT_DIG__ * 100 + (uint64_t)-__DBL_MIN_EXP__ * 100000;
}

uint64_t
check(int k)
{
	static char buf[16];
	char *volatile unknown = buf;

	switch (k) {
	case 0:
		return strings();
	case 1:
		return constants();
	case 2:
		return types();
	case 3:
		return classes();
	case 4:
		return floats();
	default:
		return (__builtin_object_size(unknown, 0) == (size_t)-1) * 10 + __builtin_object_size(unknown, 2);
	}
}

const int ncheck = 6;
