/* SPDX-License-Identifier: GPL-3.0-or-later */
/* the bitcode's sys call (src/isa/cbc/sys.lisp) through xcc's C library
 * (tools/xcc/libc/sys.c) and <xcc/sys.h>, answered by the unix resolute: run
 * lowered only, since a native build has no __xcc_sys. check(k) is one
 * answer each (tests/xcc/runfile.lisp); what write(1, ...) writes comes first. */
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <xcc/sys.h>

const int ncheck = 12;

uint64_t
check(int k)
{
	static const char hello[] = "sys says hello\n";
	unsigned char *a, *b;
	long long r;
	uint64_t ts[2];
	size_t i;
	int zero = 1;

	switch (k) {
	case 0: return (uint64_t)__xcc_sys(XCC_SYS_WRITE, 1, (long long)(uintptr_t)hello, (long long)strlen(hello), 0, 0, 0);
	case 1: return (uint64_t)(getpid() > 0);
	case 2:
		a = (unsigned char *)(uintptr_t)__xcc_sys(XCC_SYS_MAP, 100000, 0, 0, 0, 0, 0);
		b = (unsigned char *)(uintptr_t)__xcc_sys(XCC_SYS_MAP, 1, 0, 0, 0, 0, 0);
		for (i = 0; i < 100000; i += 997)
			zero &= a[i] == 0;
		return (uint64_t)((uintptr_t)a % 65536 == 0) + (uint64_t)((uintptr_t)b >= (uintptr_t)a + 100000) * 10 +
		    (uint64_t)zero * 100;
	case 3:
		r = __xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)"/nonexistent/xcc-sys-test", 0, 0, 0, 0, 0);
		return (uint64_t)r;
	case 4:
		r = __xcc_sys(XCC_SYS_CLOCK, 0, (long long)(uintptr_t)ts, 0, 0, 0, 0);
		return (uint64_t)(r == 0) + (uint64_t)(ts[0] > 1700000000u) * 10 + (uint64_t)(ts[1] < 1000000000u) * 100;
	case 5: {
		/* malloc on the pages map gives */
		uint64_t *p = malloc(100000 * sizeof *p), s = 0;

		for (i = 0; i < 100000; i++)
			p[i] = i;
		for (i = 0; i < 100000; i++)
			s += p[i];
		free(p);
		return s;
	}
	case 6: return (uint64_t)__xcc_sys(999, 0, 0, 0, 0, 0, 0);
	case 7: {
		/* getenv: none for a name nobody sets, PATH for a program run from a shell or ctest */
		char *path = getenv("PATH");

		return (uint64_t)(getenv("XCC_NO_SUCH_VARIABLE_SET") == NULL) + (uint64_t)(path != NULL && path[0] != 0) * 10;
	}
	case 8: {
		struct timespec t;

		return (uint64_t)(clock_gettime(CLOCK_REALTIME, &t) == 0) + (uint64_t)(t.tv_sec > 1700000000) * 10 +
		    (uint64_t)(t.tv_nsec >= 0 && t.tv_nsec < 1000000000) * 100;
	}
	case 9:
		/* an open flag the sys call does not carry, O_NONBLOCK (#x800), and access mode 3: refused by the host
		 * with EINVAL, never opened without it; the path would be made */
		r = __xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)"xcc-sys-excl.tmp", 0x41 | 0x800, 0644, 0, 0, 0);
		return (uint64_t)(r == -EINVAL) +
		    (uint64_t)(__xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)"xcc-sys-excl.tmp", 3, 0, 0, 0, 0) == -EINVAL) * 10;
	case 10:
		/* a seek origin past 2: EINVAL, not the end */
		return (uint64_t)(__xcc_sys(XCC_SYS_SEEK, 0, 0, 3, 0, 0, 0) == -EINVAL);
	case 11: {
		/* the library's open refuses O_NONBLOCK with EINVAL, and carries O_EXCL */
		int fd, dup, excl_ok;

		unlink("xcc-sys-excl.tmp");
		fd = open("xcc-sys-excl.tmp", O_WRONLY | O_CREAT | O_EXCL, 0644);
		errno = 0;
		dup = open("xcc-sys-excl.tmp", O_WRONLY | O_CREAT | O_EXCL, 0644);
		excl_ok = fd >= 0 && dup == -1 && errno == EEXIST;
		if (fd >= 0)
			close(fd);
		unlink("xcc-sys-excl.tmp");
		errno = 0;
		return (uint64_t)(excl_ok && open("xcc-sys-excl.tmp", O_WRONLY | O_CREAT | O_NONBLOCK, 0644) == -1) +
		    (uint64_t)(errno == EINVAL) * 10;
	}
	}
	return 0;
}
