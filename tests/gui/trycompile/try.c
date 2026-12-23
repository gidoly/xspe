/* SPDX-License-Identifier: GPL-3.0-or-later
   try.c: WHAT 0 is a program, 1 one that does not link, 2 one that does not compile */
#include <stdio.h>
int gone(void);
#if WHAT == 2
#error said by try.c
#endif
int main(void)
{
	puts("TRYCOMPILE:" TEXT);
#if WHAT == 1
	return gone();
#else
	return 0;
#endif
}
