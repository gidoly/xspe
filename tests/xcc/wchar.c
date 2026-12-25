/* SPDX-License-Identifier: GPL-3.0-or-later */
/* xcc's <wchar.h>, <wctype.h>, <uchar.h> and the corners of <stdio.h>'s formats (src/lib/libc) against the
 * host's: each check prints what the functions gave. Lowered with the library it runs on the bitcode's sys
 * call; built by the C compiler of the build it runs on the host's C library (driver.c); the same text both
 * ways. Each call that changes something is a statement of its own: C leaves the order of arguments open. */
#include <errno.h>
#include <float.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <uchar.h>
#include <wchar.h>
#include <wctype.h>

const int ncheck = 6;

/* a matching failure, an input failure and what each leaves ([C23] 7.23.6.2) */
static uint64_t
scans(void)
{
	static const char *const in[] = { "100ergs", "1e+x", "0x", "infinit", "  ", "inf", "-nan(12_a)x", "0x1.8p1z",
		".5e1", ".", "", "+", "-5", "0b101", "ab", "999999999999999999999" };
	static const char *const fm[] = { "%f%n", "%d%n", "%i%n", "%u%n", "%3c%n", "%*c%d%n", "%5s%n", "%x%n" };
	uint64_t all = 0;
	int i, k;

	for (i = 0; i < 16; i++)
		for (k = 0; k < 8; k++) {
			union { float f; int d; unsigned u; char c[16]; } v;
			int n = -1, r;

			memset(&v, 0, sizeof v);
			r = sscanf(in[i], fm[k], (void *)&v, &n);
			printf("%d/%d %d %d %x;", i, k, r, n, v.u);
			all = all * 31 + (uint64_t)(r + 2) + (uint64_t)n;
		}
	printf("\n");
	return all;
}

/* C23's %b and %wN, and precisions longer than any buffer */
static uint64_t
formats(void)
{
	int n = printf("[%b %#b %#010B] [%w8d %w64x %w32d]\n", 5, 5, 5, 300, (uint64_t)-1, 7);

	n += printf("[%ls|%lc|%5.2ls|%-4ls|]\n", L"ab", (wint_t)L'c', L"xyz", L"q");
	n += printf("%.1500f|%.900e|%#.40a\n", 0.5, 4.9406564584124654e-324, 1.5);
	n += printf("%a %a %a %g %g\n", 4.9e-324, 0.0, -DBL_MAX, -0.0, 100000000.0);
	{
		char b[32];
		int8_t s8[4] = {0x55, 0x55, 0x55, 0x55};
		int16_t s16[2] = {0x5555, 0x5555};
		int32_t s32 = -1;
		int64_t s64 = -1;
		int_fast16_t sf16 = -1;
		snprintf(b, sizeof b, "ab%w8ncd%w16nef%w32ngh%w64nij%wf16n", &s8[0], &s16[0], &s32, &s64, &sf16);
		if (s8[0] != 2 || s8[1] != 0x55 || s8[2] != 0x55 || s8[3] != 0x55 ||
		    s16[0] != 4 || s16[1] != 0x5555 || s32 != 6 || s64 != 8 || sf16 != 10)
			return 0xDEAD;
	}
	return (uint64_t)n;
}

static uint64_t
strings(void)
{
	wchar_t w[64], x[64], *p, *save;
	int n;

	wcscpy(w, L"hello");
	wcscat(w, L", world");
	wcsncat(w, L"!!!!", 2);
	n = wcscmp(L"a", L"b");
	printf("%ls %zu %d %d %d\n", w, wcslen(w), n, wcsncmp(L"abc", L"abd", 2), wmemcmp(L"ab", L"aa", 2));
	wcsncpy(x, L"ab", 4);
	wmemmove(x + 1, x, 3);
	printf("<%ls> %td %td %td %td %zu %zu %d %d\n", x, wcschr(w, L'o') - w, wcsrchr(w, L'o') - w,
	    wcspbrk(w, L"wd") - w, wcsstr(w, L"wor") - w, wcsspn(w, L"hel"), wcscspn(w, L","), wcschr(w, L'Z') == 0,
	    wmemchr(w, L'z', 5) == 0);
	wcscpy(x, L" a,b,,c ");
	for (p = wcstok(x, L" ,", &save); p; p = wcstok(0, L" ,", &save))
		printf("(%ls)", p);
	printf("\n");
	n = swprintf(w, 64, L"%d|%s|%ls|%c|%lc|%5.2f|%-6x|%e|%*.*s|%-*d|%%", -42, "mb", L"wide", 'A', (wint_t)L'B',
	    3.14159, 255, 1234.5, 6, 2, "abcd", -5, 3);
	printf("%d %ls\n", n, w);
	n = swprintf(w, 3, L"hello");
	printf("%d %d\n", n, swprintf(x, 6, L"hello"));
	return (uint64_t)wcslen(w);
}

static uint64_t
numbers(void)
{
	const wchar_t *s = L"  -0x1fz";
	wchar_t *e;
	wchar_t x[32];
	double d = 0;
	float f = 0;
	int i = 0, n = 0, r;
	long v = wcstol(s, &e, 0);

	printf("%ld %td\n", v, e - s);
	s = L"zz";
	v = wcstol(s, &e, 10);
	printf("%ld %td\n", v, e - s);
	s = L"12.5e1q";
	d = wcstod(s, &e);
	printf("%g %td %llu %lu\n", d, e - s, wcstoull(L"18446744073709551615x", 0, 10), wcstoul(L"077", 0, 0));
	r = swscanf(L"  -17 0x1F word 2.5", L"%d %i %ls %lf%n", &i, &n, x, &d, &n);
	printf("%d %d %ls %g %d\n", r, i, x, d, n);
	r = swscanf(L"3.25 abc 12", L"%lf %l[a-c] %f", &d, x, &f);
	printf("%d %g %ls %g\n", r, d, x, f);
	r = swscanf(L"zz", L"%d", &i);
	printf("%d %d\n", r, swscanf(L"", L"%d", &i));
	return (uint64_t)v;
}

static uint64_t
classes(void)
{
	static const char *const names[] = { "alnum", "alpha", "blank", "cntrl", "digit", "graph", "lower", "print",
		"punct", "space", "upper", "xdigit" };
	uint64_t all = 0;
	int i, n;

	for (i = 0; i < 300; i++) {
		unsigned m = 0;

		for (n = 0; n < 12; n++)
			m |= (unsigned)!!iswctype((wint_t)i, wctype(names[n])) << n;
		m |= (unsigned)!!iswalpha((wint_t)i) << 12 | (unsigned)!!iswspace((wint_t)i) << 13;
		all = all * 31 + m + towlower((wint_t)i) * 3 + towupper((wint_t)i) * 5 +
		    towctrans((wint_t)i, wctrans("toupper"));
		all = all * 31 + btowc(i) + (uint64_t)wctob((wint_t)i);
	}
	printf("%d %d %d\n", (int)wctype("nope"), (int)wctrans("nope"), iswalpha(WEOF));
	return all;
}

static void
converted(size_t r)
{
	printf("%zd %d;", r, r == (size_t)-1 ? errno : 0);
}

static uint64_t
multibyte(void)
{
	mbstate_t st;
	wchar_t w[32];
	char16_t c16 = 0;
	char32_t c32 = 0;
	char b[32];
	const char *s = "abcdef";
	const wchar_t *ws = L"ghij";
	size_t z;

	memset(&st, 0, sizeof st);
	converted(mbrtowc(w, "\x80", 1, &st));
	converted(mbrtowc(0, "a", 0, &st));
	converted(mbrtowc(w, "", 1, &st));
	converted(mbrlen("ab", 2, &st));
	converted(wcrtomb(0, L'x', &st));
	converted(wcrtomb(b, 0x100, &st));
	converted(mbrtoc16(&c16, "q", 1, &st));
	converted(mbrtoc32(&c32, "r", 1, &st));
	converted(c8rtomb(b, 0xC3, &st));
	converted(c8rtomb(b, 0xA9, &st));
	converted(c8rtomb(b, 'k', &st));
	converted(c16rtomb(b, 0xD800, &st));
	converted(c16rtomb(b, 0xDC00, &st));
	converted(c32rtomb(b, 0x80, &st));
	z = mbsrtowcs(w, &s, 3, &st);
	printf("\n%zu %c %d %d %d\n", z, s[0], c16, (int)c32, mbsinit(&st));
	z = mbsrtowcs(w, &s, 30, &st);
	printf("%zu %d %ls\n", z, s == 0, w);
	z = wcsrtombs(b, &ws, 2, &st);
	printf("%zu %lc\n", z, (wint_t)ws[0]);
	z = wcsrtombs(b, &ws, 20, &st);
	printf("%zu %d %s\n", z, ws == 0, b);
	return (uint64_t)z;
}

uint64_t
check(int k)
{
	uint64_t r;

	switch (k) {
	case 0: r = scans(); break;
	case 1: r = formats(); break;
	case 2: r = strings(); break;
	case 3: r = numbers(); break;
	case 4: r = classes(); break;
	default: r = multibyte(); break;
	}
	fflush(stdout);
	return r;
}
