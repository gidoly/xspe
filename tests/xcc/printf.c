/* SPDX-License-Identifier: GPL-3.0-or-later */
/* xcc's printf family (src/lib/libc/printf.lisp) against the host's: each
 * check prints its lines with printf and gives back what snprintf counted.
 * Lowered with the library it runs on the bitcode's sys call; built by the C
 * compiler of the build it runs on the host's C library (driver.c); the
 * same text both ways. The floating conversions are the exact, correctly
 * rounded ones glibc gives. */
#include <float.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

static const double values[] = {
	0.0, -0.0, 1.0, -1.5, 0.1, 0.5, 1.5, 2.5, 0.05, 0.25, 123456.789, 1e21, 1e-7, 9.999999,
	0.3, 2.0 / 3.0, 1e300, 5e-324, 2.2250738585072014e-308, DBL_MAX, 1e22, 1234567890123456789.0,
	0.000123456789, 99.5, 0.95, 9.5,
};

static const char *const ffmts[] = {
	"%f", "%.0f", "%.1f", "%.3f", "%.17g", "%.9g", "%g", "%e", "%.0e", "%.2E", "%G", "%a",
	"%.3a", "%A", "%10.4f|", "%-12.3e|", "%+g", "% .2f", "%#.0f", "%#g", "%08.2f", "%.20f",
};

const int ncheck = 6;

uint64_t
check(int k)
{
	char buf[512];
	unsigned i, j;
	int n = 0, m, counted = 0;
	long long total = 0;

	switch (k) {
	case 0:
		n = printf("[%d] [%5d] [%-5d] [%05d] [%+d] [% d] [%.3d] [%i]\n", 42, -42, 42, -42, 42, 42, 7, INT_MIN);
		n += printf("[%u] [%x] [%X] [%#x] [%o] [%#o] [%#o] [%lld] [%llu]\n", 3000000000u, 255u, 255u, 255u, 8u, 8u,
		    0u, LLONG_MIN, ULLONG_MAX);
		n += printf("[%hhd] [%hu] [%ld] [%zu] [%.0d] [%5.3x] [%-#8x]\n", (signed char)-1, (unsigned short)65535,
		    -1234567890123L, (size_t)99, 0, 10u, 26u);
		break;
	case 1:
		n = printf("[%s] [%10s] [%-10s] [%.3s] [%c] [%3c] [%%] [%*d] [%-*d] [%.*s]\n", "text", "right", "left",
		    "cut here", 'x', 'y', 6, 1, 6, 2, 2, "abc");
		break;
	case 2:
		for (i = 0; i < sizeof values / sizeof values[0]; i++)
			for (j = 0; j < 8; j++)
				total += printf(ffmts[j], values[i]), total += printf("\n");
		n = (int)total;
		break;
	case 3:
		for (i = 0; i < sizeof values / sizeof values[0]; i++)
			for (j = 8; j < sizeof ffmts / sizeof ffmts[0]; j++)
				total += printf(ffmts[j], values[i]), total += printf("\n");
		n = (int)total;
		break;
	case 4:
		/* what snprintf counts beyond the buffer, and its end */
		m = snprintf(buf, 8, "%s-%d", "abcdefgh", 12345);
		n = printf("%d [%s] %d\n", m, buf, snprintf(NULL, 0, "%.17g", 0.1));
		m = snprintf(buf, sizeof buf, "%d%n|%5.1f", 123, &counted, -0.04);
		n += printf("%d [%s] %d\n", m, buf, counted);
		break;
	case 5:
		n = printf("[%f] [%e] [%g] [%a] [%F] [%E] [%G] [%A]\n", 1.0 / 0.0 * 1, -1.0 / 0.0 * 1, 1.0 / 0.0, -1.0 / 0.0,
		    1.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0, 1.0 / 0.0);
		break;
	}
	fflush(stdout);
	return (uint64_t)n;
}
