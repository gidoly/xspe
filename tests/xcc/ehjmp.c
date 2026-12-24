/* SPDX-License-Identifier: GPL-3.0-or-later */
/* setjmp, which xcc refuses with -fexceptions (eh.cmake): a longjmp would skip the frames' unwinding */
#include <setjmp.h>

int jumps(void)
{
	jmp_buf b;

	return setjmp(b);
}
