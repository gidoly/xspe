/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * sys.c: what xcc's C library asks of the system, through the bitcode's sys
 * call (src/isa/cbc/sys.lisp, <xcc/sys.h>): memory pages for malloc, the end
 * of the program and its handlers ([C23] 7.24.4), the process's id, POSIX's
 * file calls and the clock.
 */
#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <xcc/sys.h>

/* malloc.c's page source: n bytes of zeros aligned to 64 KiB, or NULL */
void *__xcc_pages(size_t n);
void __xcc_unpages(void *p, size_t n);

void *
__xcc_pages(size_t n)
{
	long long a = __xcc_sys(XCC_SYS_MAP, (long long)n, 0, 0, 0, 0, 0);

	return a < 0 ? NULL : (void *)(uintptr_t)a;
}

void
__xcc_unpages(void *p, size_t n)
{
	(void)__xcc_sys(XCC_SYS_UNMAP, (long long)(uintptr_t)p, (long long)n, 0, 0, 0, 0);
}

pid_t
getpid(void)
{
	return (pid_t)__xcc_sys(XCC_SYS_GETPID, 0, 0, 0, 0, 0, 0);
}

/* the program ends here, at once */
void
_Exit(int s)
{
	(void)__xcc_sys(XCC_SYS_EXIT, s, 0, 0, 0, 0, 0);
	for (;;)
		;
}

#define ATEXIT_MAX 32	/* C asks for at least 32 */

static struct {
	void (*fn[ATEXIT_MAX])(void);
	int n;
} g_exit;

int
atexit(void (*f)(void))
{
	if (g_exit.n == ATEXIT_MAX)
		return -1;
	g_exit.fn[g_exit.n++] = f;
	return 0;
}

/* <stdio.h>'s (src/lib/libc/stdio.lisp), once a stream was written: what the streams hold, written */
void (*__xcc_at_exit_flush)(void);

/* the handlers, the last registered first, the streams flushed, then the end */
void
exit(int s)
{
	while (g_exit.n > 0)
		g_exit.fn[--g_exit.n]();
	if (__xcc_at_exit_flush)
		__xcc_at_exit_flush();
	_Exit(s);
}

/* the end without the handlers: a status of 134, as a host's SIGABRT gives */
void
abort(void)
{
	fputs("abort\n", stderr);
	_Exit(134);
}

/* assert's end ([C23] 7.2.1.1): the expression and its place, then abort */
void
__assert_fail(const char *e, const char *file, unsigned line, const char *func)
{
	fprintf(stderr, "%s:%u: %s: Assertion `%s' failed.\n", file, line, func, e);
	abort();
}

/* a sys call's answer as POSIX gives it: -1 with errno set for a negative one */
static long long
sys_ret(long long r)
{
	if (r < 0) {
		errno = (int)-r;
		return -1;
	}
	return r;
}

int
clock_gettime(clockid_t c, struct timespec *t)
{
	uint64_t ts[2];
	long long id = c == CLOCK_REALTIME ? 0 : c == CLOCK_PROCESS_CPUTIME_ID ? 2 : 1;

	if (sys_ret(__xcc_sys(XCC_SYS_CLOCK, id, (long long)(uintptr_t)ts, 0, 0, 0, 0)) < 0)
		return -1;
	t->tv_sec = (time_t)ts[0];
	t->tv_nsec = (long)ts[1];
	return 0;
}

clock_t
clock(void)
{
	struct timespec ts;

	if (clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &ts) < 0)
		return (clock_t)-1;
	return (clock_t)ts.tv_sec * CLOCKS_PER_SEC + ts.tv_nsec / 1000;
}

int
timespec_get(struct timespec *t, int base)
{
	return base == TIME_UTC && clock_gettime(CLOCK_REALTIME, t) == 0 ? base : 0;
}

time_t
time(time_t *t)
{
	struct timespec ts;

	if (clock_gettime(CLOCK_REALTIME, &ts) < 0)
		return (time_t)-1;
	if (t)
		*t = ts.tv_sec;
	return ts.tv_sec;
}

/* The sys call opens with the access mode, O_CREAT, O_EXCL, O_TRUNC and O_APPEND, close-on-exec where the host
 * has an exec; any other flag (O_NONBLOCK...) is refused with EINVAL rather than dropped. */
int
open(const char *p, int f, ...)
{
	int mode = 0;

	if (f & O_CREAT) {
		va_list a;

		va_start(a, f);
		mode = va_arg(a, int);
		va_end(a);
	}
	if ((f & O_ACCMODE) == O_ACCMODE || (f & ~(O_ACCMODE | O_CREAT | O_EXCL | O_TRUNC | O_APPEND | O_CLOEXEC))) {
		errno = EINVAL;
		return -1;
	}
	return (int)sys_ret(__xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)p, f & ~O_CLOEXEC, mode, 0, 0, 0));
}

ssize_t
read(int fd, void *b, size_t n)
{
	return (ssize_t)sys_ret(__xcc_sys(XCC_SYS_READ, fd, (long long)(uintptr_t)b, (long long)n, 0, 0, 0));
}

ssize_t
write(int fd, const void *b, size_t n)
{
	return (ssize_t)sys_ret(__xcc_sys(XCC_SYS_WRITE, fd, (long long)(uintptr_t)b, (long long)n, 0, 0, 0));
}

int
close(int fd)
{
	return (int)sys_ret(__xcc_sys(XCC_SYS_CLOSE, fd, 0, 0, 0, 0, 0));
}

off_t
lseek(int fd, off_t o, int w)
{
	return (off_t)sys_ret(__xcc_sys(XCC_SYS_SEEK, fd, (long long)o, w, 0, 0, 0));
}

int
unlink(const char *p)
{
	return (int)sys_ret(__xcc_sys(XCC_SYS_UNLINK, (long long)(uintptr_t)p, 0, 0, 0, 0, 0));
}

#define ENV_MAX 256

/* each name asked or set, its value kept (NULL value marks an unset name so getenv does not re-read the host) */
static struct {
	char *name[ENV_MAX], *value[ENV_MAX];
	int n;
} g_env;

static int
env_find(const char *name)
{
	int i;

	for (i = 0; i < g_env.n; i++)
		if (strcmp(g_env.name[i], name) == 0)
			return i;
	return -1;
}

char *
getenv(const char *name)
{
	long long len;
	char *v;
	int i;

	if (name == NULL)
		return NULL;
	i = env_find(name);
	if (i >= 0)
		return g_env.value[i];
	len = __xcc_sys(XCC_SYS_ENV, (long long)(uintptr_t)name, 0, 0, 0, 0, 0);
	if (len < 0)
		return NULL;
	v = malloc((size_t)len + 1);
	if (v == NULL || __xcc_sys(XCC_SYS_ENV, (long long)(uintptr_t)name, (long long)(uintptr_t)v, len + 1, 0, 0, 0) != len) {
		free(v);
		return NULL;
	}
	if (g_env.n < ENV_MAX) {
		g_env.name[g_env.n] = malloc(strlen(name) + 1);
		if (g_env.name[g_env.n]) {
			strcpy(g_env.name[g_env.n], name);
			g_env.value[g_env.n++] = v;
		}
	}
	return v;
}

int
setenv(const char *name, const char *v, int over)
{
	char *nv, *nn;
	int i;

	if (name == NULL || *name == 0 || strchr(name, '=') != NULL || v == NULL) {
		errno = EINVAL;
		return -1;
	}
	i = env_find(name);
	if (i < 0 && !over) {
		if (getenv(name) != NULL)
			return 0;
		i = env_find(name);
	}
	if (i >= 0) {
		if (!over && g_env.value[i] != NULL)
			return 0;
		nv = malloc(strlen(v) + 1);
		if (nv == NULL) {
			errno = ENOMEM;
			return -1;
		}
		strcpy(nv, v);
		free(g_env.value[i]);
		g_env.value[i] = nv;
		return 0;
	}
	if (g_env.n == ENV_MAX) {
		errno = ENOMEM;
		return -1;
	}
	nn = malloc(strlen(name) + 1);
	nv = malloc(strlen(v) + 1);
	if (nn == NULL || nv == NULL) {
		free(nn);
		free(nv);
		errno = ENOMEM;
		return -1;
	}
	strcpy(nn, name);
	strcpy(nv, v);
	g_env.name[g_env.n] = nn;
	g_env.value[g_env.n++] = nv;
	return 0;
}

int
unsetenv(const char *name)
{
	char *nn;
	int i;

	if (name == NULL || *name == 0 || strchr(name, '=') != NULL) {
		errno = EINVAL;
		return -1;
	}
	i = env_find(name);
	if (i >= 0) {
		free(g_env.value[i]);
		g_env.value[i] = NULL;
		return 0;
	}
	if (g_env.n == ENV_MAX) {
		errno = ENOMEM;
		return -1;
	}
	nn = malloc(strlen(name) + 1);
	if (nn == NULL) {
		errno = ENOMEM;
		return -1;
	}
	strcpy(nn, name);
	g_env.name[g_env.n] = nn;
	g_env.value[g_env.n++] = NULL;
	return 0;
}
