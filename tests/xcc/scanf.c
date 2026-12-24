/* SPDX-License-Identifier: GPL-3.0-or-later */
/* xcc's sscanf (src/lib/libc/scanf.lisp) against the host's: each check scans
 * its input, prints what it assigned, and gives back sscanf's count (EOF as
 * its 64-bit two's complement). Lowered with the library it runs on the
 * bitcode's sys call; built by the C compiler of the build it runs on the
 * host's C library (driver.c); the same text both ways. Check 0 is ctil's
 * own use (tools/btil/src/runcache.c, a run's first line). */
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

const int ncheck = 8;

static uint64_t
run(int k)
{
	long long a = 0, b = 0, c = 0;
	int i1 = 0, i2 = 0, i3 = 0, i4 = 0, used = -1, r = 0;
	unsigned u1 = 0, u2 = 0, u3 = 0;
	signed char hh = 0;
	short h = 0;
	long l = 0;
	size_t z = 0;
	intmax_t j = 0;
	ptrdiff_t t = 0;
	unsigned long long ull = 0;
	char s1[32] = "", s2[32] = "", s3[32] = "", s4[32] = "", cs[8] = "....";
	float f1 = 0;
	double d1 = 0, d2 = 0, d3 = 0;

	switch (k) {
	case 0:
		r = sscanf("ctil run 1 12 -1 345\nrest", "ctil run 1 %lld %lld %lld%n", &a, &b, &c, &used);
		printf("%lld %lld %lld %d\n", a, b, c, used);
		break;
	case 1:
		r = sscanf(" -42 0x1F 017 9 4294967295 777 ff", "%d %i %i %i %u %o %x", &i1, &i2, &i3, &i4, &u1, &u2,
		    &u3);
		printf("%d %d %d %d %u %u %u\n", i1, i2, i3, i4, u1, u2, u3);
		break;
	case 2:
		r = sscanf("-128 -32768 -2147483648 -9223372036854775807 18446744073709551615 -7 -9 0XAbC",
		    "%hhd %hd %ld %lld %zu %jd %td %llx", &hh, &h, &l, &a, &z, &j, &t, &ull);
		printf("%d %d %ld %lld %zu %jd %td %llx\n", hh, h, l, a, z, j, t, ull);
		break;
	case 3:
		r = sscanf("word abcdefgh xyz123 tail,more 99% end", "%s %5s%n %3c %[a-z]%*d %[^,],%*s %d%%", s1, s2,
		    &used, cs, s3, s4, &i1);
		printf("[%s] [%s] %d [%.4s] [%s] [%s] %d\n", s1, s2, used, cs, s3, s4, i1);
		break;
	case 4:
		r = sscanf("3.25 -1e-3 0x1.8p1 1e308 2.5e-1", "%f %lf %lf %lf %lf", &f1, &d1, &d2, &d3, &d3);
		printf("%.9g %.17g %.17g %.17g\n", f1, d1, d2, d3);
		break;
	case 5:
		/* the input ends before the first conversion: EOF; a field that does not match: what was assigned */
		r = sscanf("", "%d", &i1);
		printf("%d", r);
		r = sscanf("   ", "%d", &i1);
		printf(" %d", r);
		r = sscanf("abc", "%d", &i1);
		printf(" %d", r);
		r = sscanf("12abc", "%d%s", &i1, s1);
		printf(" %d %d [%s]", r, i1, s1);
		r = sscanf("7 x 8", "%d y %d", &i1, &i2);
		printf(" %d %d\n", r, i1);
		break;
	case 6:
		/* widths cut the fields; '*' scans and assigns nothing */
		r = sscanf("123456 abcdef", "%3d%2d%*d %3s%n", &i1, &i2, s1, &used);
		printf("%d %d [%s] %d\n", i1, i2, s1, used);
		break;
	case 7:
		/* fields longer than any buffer: a double of 606 characters (1, 600 zeros, e-600) and an integer of
		 * 600 digits (598 zeros, 42); each is read whole, never cut (C11 7.21.6.2p9). FreeBSD's vfscanf.c
		 * cuts a number at 512 characters (BUF 513): golden/xcc_scanf.freebsd.out holds that bug */
		{
			static char text[1300];

			memset(text, '0', sizeof text);
			text[0] = '1';
			memcpy(text + 601, "e-600 ", 6);
			memcpy(text + 1205, "42", 3);
			r = sscanf(text, "%lf %d%n", &d1, &i1, &used);
			printf("%.17g %d %d\n", d1, i1, used);
		}
		break;
	}
	return (uint64_t)(int64_t)r;
}

/* what a check printed goes out before its line: lowered, the line is the host's and the library's stdout a
 * buffer */
uint64_t
check(int k)
{
	uint64_t r = run(k);

	fflush(stdout);
	return r;
}
