/* SPDX-License-Identifier: GPL-3.0-or-later */
/* GNU C90 (-std=gnu89): implicit int, implicit function declarations, names
 * that C99 and C23 made keywords, C90's decimal constants and gnu89's inline
 * ("An Inline Function is As Fast As a Macro" [GCC16]), with gnu89i.c as the
 * second file. Lowered by xcc (interpreter and cbcaot) and built by the
 * build's C compiler (driver.c): one golden file for all. */
#include <stdint.h>

/* gnu89: inline alone defines the function for other files too */
inline int
plain(x)
{
	return x + 1;
}

/* gnu89: only for this file's calls; gnu89i.c defines the symbol */
extern __inline__ int
both(int x)
{
	return x * 2;
}

/* gnu89: a definition that follows an extern inline one is the symbol */
extern __inline__ int
again(int x)
{
	return x + 100;
}

static helper();
int other_file();

static twice(x)
	short x;
{
	return x * 2;
}

static int
implicit_calls(void)
{
	char s[8];

	memset(s, 0, sizeof s);
	memcpy(s, "gnu89", 5);
	/* a library function keeps its built-in type (size_t strlen); the others are int() */
	return (int)sizeof strlen(s) * 1000 + s[4] * 100 + helper_later(3, 4);
}

int
helper_later(a, b)
{
	return a * 10 + b;
}

static
helper(restrict)
{
	int inline_ = 1, bool = 2, true = 3, typeof_unqual = 4;
	register n = 5;
	auto m = 6;

	return restrict + inline_ + bool * 10 + true * 100 + typeof_unqual * 1000 + n * 10000 + m * 100000;
}

uint64_t
check(int k)
{
	static big;
	const c = 40;

	switch (k) {
	case 0:
		return (uint64_t)helper(7);
	case 1:
		return (uint64_t)implicit_calls();
	case 2:
		return (uint64_t)(plain(1) * 10000 + both(21) * 100 + other_file(5));
	case 3:
		return (uint64_t)twice(65536 + 21) + c + big;
	default:
#ifdef __STDC_VERSION__
		return 1;
#else
		/* C90: a decimal that long does not hold is unsigned long */
		return (-9223372036854775808 > 0) * 10 + sizeof 4294967296;
#endif
	}
}

const int ncheck = 5;
