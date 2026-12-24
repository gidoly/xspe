/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The host's variadic functions in a dynamic link (c2host.cmake): each shape of call has its own entry of the
 * host table; -DVLIST calls one that takes a va_list, which is refused. */
#include <stdarg.h>
#include <stdio.h>

#ifdef VLIST
static void
say(const char *f, ...)
{
	va_list ap;

	va_start(ap, f);
	vprintf(f, ap);
	va_end(ap);
}
#endif

int
main(void)
{
	char b[32];
	int n = fprintf(stdout, "one\n");

	n += fprintf(stdout, "%s %d\n", "two", 2);
	n += printf("%d %d %d\n", 3, 4, 5);
	n += snprintf(b, sizeof b, "%c", 'x');
	n += printf("%s\n", b);
#ifdef VLIST
	say("%d\n", n);
#endif
	return n != 4 + 6 + 6 + 1 + 2;
}
