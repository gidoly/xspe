/* SPDX-License-Identifier: GPL-3.0-or-later
   proc.c: the children (proc.h). One code path for POSIX, one for Windows, chosen when it is compiled. */
#include "port.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "proc.h"

unsigned long proc_win_creation_flags(int flags, int has_console)
{
	unsigned long cf = (flags & PROC_GROUP) ? PROC_WIN_CREATE_SUSPENDED : 0UL;
	if (!has_console)
		cf |= PROC_WIN_CREATE_NO_WINDOW;
	return cf;
}

#if defined(__APPLE__)
#include <TargetConditionals.h>
#endif

#if defined(__APPLE__) && TARGET_OS_IPHONE

/* ---- iOS (no child processes: fork and exec are unavailable in the iOS SDK) ---- */

#include <poll.h>

Proc proc_start(char *const argv[], const char *dir, int flags, int *out, int *err, char *msg, size_t msgsize)
{
	(void)argv, (void)dir, (void)flags, (void)out, (void)err;
	snprintf(msg, msgsize, "iOS does not allow child processes");
	return 0;
}

int proc_wait(Proc p)
{
	(void)p;
	return -1;
}

Proc proc_wait_any(const Proc *ps, int n, int *st)
{
	(void)ps, (void)n, (void)st;
	return 0;
}

Proc proc_wait_any_timeout(const Proc *ps, int n, int timeout_ms, int *st, int *timed_out)
{
	(void)ps, (void)n, (void)timeout_ms, (void)st;
	if (timed_out)
		*timed_out = 0;
	return 0;
}

uint64_t proc_monotonic_ms(void)
{
	return 0;
}

void proc_kill(Proc p)
{
	(void)p;
}

int proc_poll(const int *fds, int n, int timeout_ms, int *ready)
{
	struct pollfd pf[16];
	if (n > 16)
		n = 16;
	for (int i = 0; i < n; i++)
		pf[i] = (struct pollfd){fds[i], POLLIN, 0};
	int r;
	while ((r = poll(pf, (nfds_t)n, timeout_ms)) < 0 && errno == EINTR)
		;
	if (r < 0)
		return -1;
	int k = 0;
	for (int i = 0; i < n; i++) {
		int on = (pf[i].revents & (POLLIN | POLLHUP | POLLERR)) != 0;
		if (ready)
			ready[i] = on;
		k += on;
	}
	return k;
}

int proc_exec(char *const argv[])
{
	fprintf(stderr, "%s: iOS does not allow child processes\n", argv[0]);
	return 127;
}

#elif defined(__DJGPP__)

/* ---- MS-DOS (DJGPP: no fork or poll; spawn.c runs a command to its end) ---- */

#include <sys/wait.h>
#include "spawn.h"

Proc proc_start(char *const argv[], const char *dir, int flags, int *out, int *err, char *msg, size_t msgsize)
{
	(void)argv, (void)dir, (void)flags, (void)out, (void)err;
	snprintf(msg, msgsize, "MS-DOS does not allow background child processes");
	return 0;
}

int proc_wait(Proc p)
{
	(void)p;
	return -1;
}

Proc proc_wait_any(const Proc *ps, int n, int *st)
{
	(void)ps, (void)n, (void)st;
	return 0;
}

Proc proc_wait_any_timeout(const Proc *ps, int n, int timeout_ms, int *st, int *timed_out)
{
	(void)ps, (void)n, (void)timeout_ms, (void)st;
	if (timed_out)
		*timed_out = 0;
	return 0;
}

uint64_t proc_monotonic_ms(void)
{
	return 0;
}

void proc_kill(Proc p)
{
	(void)p;
}

int proc_poll(const int *fds, int n, int timeout_ms, int *ready)
{
	(void)timeout_ms;
	int k = 0;
	for (int i = 0; i < n; i++) {
		int on = fds[i] >= 0;
		if (ready)
			ready[i] = on;
		k += on;
	}
	return k;
}

int proc_exec(char *const argv[])
{
	int st = dos_run(argv, NULL, NULL);
	return WIFEXITED(st) ? WEXITSTATUS(st) : 127;
}

#elif !defined(_WIN32)

/* ---- POSIX ---- */

#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

Proc proc_start(char *const argv[], const char *dir, int flags, int *out, int *err, char *msg, size_t msgsize)
{
	int po[2] = {-1, -1}, pe[2] = {-1, -1};
	if ((out && pipe(po)) || (err && pipe(pe))) {
		snprintf(msg, msgsize, "pipe: %s", strerror(errno));
		if (po[0] >= 0)
			close(po[0]), close(po[1]);
		return 0;
	}
	fflush(stdout);
	fflush(stderr);
	pid_t pid = fork();
	if (pid < 0) {
		snprintf(msg, msgsize, "fork: %s", strerror(errno));
		if (po[0] >= 0)
			close(po[0]), close(po[1]);
		if (pe[0] >= 0)
			close(pe[0]), close(pe[1]);
		return 0;
	}
	if (pid == 0) {
		if (flags & PROC_GROUP)
			setpgid(0, 0);
		int nul = open("/dev/null", O_RDWR);
		if (nul >= 0)
			dup2(nul, 0);
		if (out)
			dup2(po[1], 1);
		else if (flags & PROC_QUIET)
			dup2(nul, 1);
		if (err)
			dup2(pe[1], 2);
		else if (out && (flags & PROC_MERGE))
			dup2(po[1], 2);
		else if (flags & PROC_QUIET)
			dup2(nul, 2);
		if (po[0] >= 0)
			close(po[0]), close(po[1]);
		if (pe[0] >= 0)
			close(pe[0]), close(pe[1]);
		if (nul > 2)
			close(nul);
		if (dir && *dir && chdir(dir)) {
			fprintf(stderr, "%s: %s\n", dir, strerror(errno));
			_exit(127);
		}
		if (flags & PROC_SEARCH)
			execvp(argv[0], argv);
		else
			execv(argv[0], argv);
		fprintf(stderr, "%s: %s\n", argv[0], strerror(errno));
		_exit(127);
	}
	if (flags & PROC_GROUP)
		setpgid(pid, pid);
	if (out)
		close(po[1]), *out = po[0];
	if (err)
		close(pe[1]), *err = pe[0];
	return (Proc)pid;
}

static int status_of(int st)
{
	if (WIFEXITED(st))
		return WEXITSTATUS(st);
	return WIFSIGNALED(st) ? 128 + WTERMSIG(st) : -1;
}

int proc_wait(Proc p)
{
	int st;
	while (waitpid((pid_t)p, &st, 0) < 0)
		if (errno != EINTR)
			return -1;
	return status_of(st);
}

uint64_t proc_monotonic_ms(void)
{
	struct timespec ts;
	if (clock_gettime(CLOCK_MONOTONIC, &ts) == 0)
		return (uint64_t)ts.tv_sec * 1000u + (uint64_t)(ts.tv_nsec / 1000000);
	return (uint64_t)time(NULL) * 1000u;
}

Proc proc_wait_any(const Proc *ps, int n, int *st)
{
	(void)ps, (void)n;
	for (;;) {
		int s;
		pid_t pid = waitpid(-1, &s, 0);
		if (pid > 0) {
			*st = status_of(s);
			return (Proc)pid;
		}
		if (errno != EINTR)
			return 0;
	}
}

Proc proc_wait_any_timeout(const Proc *ps, int n, int timeout_ms, int *st, int *timed_out)
{
	if (timed_out)
		*timed_out = 0;
	if (timeout_ms < 0)
		return proc_wait_any(ps, n, st);
	(void)ps, (void)n;
	uint64_t deadline = proc_monotonic_ms() + (uint64_t)timeout_ms;
	for (;;) {
		int s;
		pid_t pid = waitpid(-1, &s, WNOHANG);
		if (pid > 0) {
			*st = status_of(s);
			return (Proc)pid;
		}
		if (pid < 0) {
			if (errno == EINTR)
				continue;
			return 0;
		}
		uint64_t now = proc_monotonic_ms();
		if (now >= deadline) {
			if (timed_out)
				*timed_out = 1;
			return 0;
		}
		uint64_t rem = deadline - now;
		struct timespec ts;
		ts.tv_sec = 0;
		ts.tv_nsec = (long)((rem < 50u ? rem : 50u) * 1000000u);
		nanosleep(&ts, NULL);
	}
}

void proc_kill(Proc p)
{
	if (kill(-(pid_t)p, SIGTERM))
		kill((pid_t)p, SIGTERM);
}

int proc_poll(const int *fds, int n, int timeout_ms, int *ready)
{
	struct pollfd pf[16];
	if (n > 16)
		n = 16;
	for (int i = 0; i < n; i++)
		pf[i] = (struct pollfd){fds[i], POLLIN, 0};
	int r;
	while ((r = poll(pf, (nfds_t)n, timeout_ms)) < 0 && errno == EINTR)
		;
	if (r < 0)
		return -1;
	int k = 0;
	for (int i = 0; i < n; i++) {
		int on = (pf[i].revents & (POLLIN | POLLHUP | POLLERR)) != 0;
		if (ready)
			ready[i] = on;
		k += on;
	}
	return k;
}

int proc_exec(char *const argv[])
{
	execvp(argv[0], argv);
	fprintf(stderr, "%s: %s\n", argv[0], strerror(errno));
	return 127;
}

#else

/* ---- Windows ---- */

#include <fcntl.h>
#include <io.h>
#include <windows.h>

typedef char proc_check_suspended[PROC_WIN_CREATE_SUSPENDED == CREATE_SUSPENDED ? 1 : -1];
typedef char proc_check_no_window[PROC_WIN_CREATE_NO_WINDOW == CREATE_NO_WINDOW ? 1 : -1];

/* the job of each child started with PROC_GROUP, to stop what it started too */
static struct {
	HANDLE proc, job;
} jobs[64];

/* ARGV as one command line, quoted so that the C runtime's parser gives ARGV back: an argument with a space, a
   tab or a quote (or none) in quotes, a quote as \", and the backslashes before a quote doubled (Microsoft's
   rules for C command-line arguments, *(unverified)*: from memory) */
static char *command_line(char *const argv[])
{
	size_t size = 1;
	for (int i = 0; argv[i]; i++)
		size += 2 * strlen(argv[i]) + 3;
	char *s = malloc(size), *o = s;
	for (int i = 0; argv[i]; i++) {
		const char *a = argv[i];
		if (i)
			*o++ = ' ';
		int q = !*a || strpbrk(a, " \t\"") != NULL;
		if (q)
			*o++ = '"';
		for (const char *p = a;; p++) {
			size_t bs = 0;
			while (*p == '\\')
				p++, bs++;
			if (!*p) {
				for (size_t k = 0; k < (q ? 2 * bs : bs); k++)
					*o++ = '\\';
				break;
			}
			if (*p == '"') {
				for (size_t k = 0; k < 2 * bs + 1; k++)
					*o++ = '\\';
			} else {
				for (size_t k = 0; k < bs; k++)
					*o++ = '\\';
			}
			*o++ = *p;
		}
		if (q)
			*o++ = '"';
	}
	*o = 0;
	return s;
}

static void say_error(char *msg, size_t msgsize, const char *what)
{
	char t[256] = "";
	FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL, GetLastError(), 0, t, sizeof t,
		       NULL);
	t[strcspn(t, "\r\n")] = 0;
	snprintf(msg, msgsize, "%s: %s", what, t);
}

/* a pipe whose write end the child inherits: the read end as a C runtime descriptor in *FD */
static int child_pipe(HANDLE *w, int *fd)
{
	SECURITY_ATTRIBUTES sa = {sizeof sa, NULL, TRUE};
	HANDLE r;
	if (!CreatePipe(&r, w, &sa, 0))
		return -1;
	SetHandleInformation(r, HANDLE_FLAG_INHERIT, 0);
	*fd = _open_osfhandle((intptr_t)r, _O_RDONLY | _O_BINARY);
	return *fd < 0 ? -1 : 0;
}

Proc proc_start(char *const argv[], const char *dir, int flags, int *out, int *err, char *msg, size_t msgsize)
{
	SECURITY_ATTRIBUTES sa = {sizeof sa, NULL, TRUE};
	HANDLE nul = CreateFileA("NUL", GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, &sa,
				 OPEN_EXISTING, 0, NULL);
	HANDLE wo = NULL, we = NULL;
	if ((out && child_pipe(&wo, out)) || (err && child_pipe(&we, err))) {
		say_error(msg, msgsize, "CreatePipe");
		return 0;
	}
	STARTUPINFOA si;
	memset(&si, 0, sizeof si);
	si.cb = sizeof si;
	si.dwFlags = STARTF_USESTDHANDLES;
	si.hStdInput = nul;
	HANDLE own_out = GetStdHandle(STD_OUTPUT_HANDLE), own_err = GetStdHandle(STD_ERROR_HANDLE);
	int quiet = (flags & PROC_QUIET) != 0;
	si.hStdOutput = wo ? wo : quiet ? nul : own_out;
	si.hStdError = we ? we : wo && (flags & PROC_MERGE) ? wo : quiet ? nul : own_err;
	PROCESS_INFORMATION pi;
	char *cl = command_line(argv);
	fflush(stdout);
	fflush(stderr);
	DWORD cf = (DWORD)proc_win_creation_flags(flags, GetConsoleWindow() != NULL);
	/* CreateProcess searches PATH for the first word of the command line when it is given no program name; a
	   program given by its path is that file */
	BOOL ok = CreateProcessA(flags & PROC_SEARCH ? NULL : argv[0], cl, NULL, NULL, TRUE, cf, NULL,
				 dir && *dir ? dir : NULL, &si, &pi);
	free(cl);
	if (wo)
		CloseHandle(wo);
	if (we)
		CloseHandle(we);
	CloseHandle(nul);
	if (!ok) {
		say_error(msg, msgsize, argv[0]);
		if (out)
			_close(*out);
		if (err)
			_close(*err);
		return 0;
	}
	if (flags & PROC_GROUP) {
		HANDLE job = CreateJobObjectA(NULL, NULL);
		if (job && AssignProcessToJobObject(job, pi.hProcess)) {
			for (int i = 0; i < 64; i++)
				if (!jobs[i].proc) {
					jobs[i].proc = pi.hProcess, jobs[i].job = job;
					break;
				}
		} else if (job) {
			CloseHandle(job);
		}
		ResumeThread(pi.hThread);
	}
	CloseHandle(pi.hThread);
	return (Proc)pi.hProcess;
}

static void forget(HANDLE h)
{
	for (int i = 0; i < 64; i++)
		if (jobs[i].proc == h) {
			CloseHandle(jobs[i].job);
			jobs[i].proc = jobs[i].job = NULL;
		}
	CloseHandle(h);
}

static int status_of(HANDLE h)
{
	DWORD code;
	if (!GetExitCodeProcess(h, &code))
		return -1;
	return code > 255 ? (int)(code & 0xff) : (int)code;
}

int proc_wait(Proc p)
{
	HANDLE h = (HANDLE)p;
	if (WaitForSingleObject(h, INFINITE) != WAIT_OBJECT_0)
		return -1;
	int st = status_of(h);
	forget(h);
	return st;
}

uint64_t proc_monotonic_ms(void)
{
	LARGE_INTEGER freq, cnt;
	if (QueryPerformanceFrequency(&freq) && freq.QuadPart > 0 && QueryPerformanceCounter(&cnt))
		return (uint64_t)((cnt.QuadPart / freq.QuadPart) * 1000LL +
				  ((cnt.QuadPart % freq.QuadPart) * 1000LL) / freq.QuadPart);
	return (uint64_t)GetTickCount();
}

Proc proc_wait_any_timeout(const Proc *ps, int n, int timeout_ms, int *st, int *timed_out)
{
	if (timed_out)
		*timed_out = 0;
	HANDLE hs[MAXIMUM_WAIT_OBJECTS];
	int k = 0;
	for (int i = 0; i < n && k < MAXIMUM_WAIT_OBJECTS; i++)
		if (ps[i])
			hs[k++] = (HANDLE)ps[i];
	if (!k)
		return 0;
	DWORD wait = timeout_ms < 0 ? INFINITE : (DWORD)timeout_ms;
	DWORD r = WaitForMultipleObjects((DWORD)k, hs, FALSE, wait);
	if (r == WAIT_TIMEOUT) {
		if (timed_out)
			*timed_out = 1;
		return 0;
	}
	if (r >= WAIT_OBJECT_0 + (DWORD)k)
		return 0;
	HANDLE h = hs[r - WAIT_OBJECT_0];
	*st = status_of(h);
	forget(h);
	return (Proc)h;
}

Proc proc_wait_any(const Proc *ps, int n, int *st)
{
	return proc_wait_any_timeout(ps, n, -1, st, NULL);
}

void proc_kill(Proc p)
{
	HANDLE h = (HANDLE)p;
	for (int i = 0; i < 64; i++)
		if (jobs[i].proc == h) {
			TerminateJobObject(jobs[i].job, PROC_STOPPED);
			return;
		}
	TerminateProcess(h, PROC_STOPPED);
}

/* an anonymous pipe has no event to wait on: its bytes are looked at (PeekNamedPipe), every millisecond or two
   until the time is out */
int proc_poll(const int *fds, int n, int timeout_ms, int *ready)
{
	DWORD start = GetTickCount();
	for (;;) {
		int k = 0;
		for (int i = 0; i < n; i++) {
			DWORD avail = 0;
			HANDLE h = (HANDLE)_get_osfhandle(fds[i]);
			int on = h == INVALID_HANDLE_VALUE || !PeekNamedPipe(h, NULL, 0, NULL, &avail, NULL) || avail > 0;
			if (ready)
				ready[i] = on;
			k += on;
		}
		if (k || (timeout_ms >= 0 && GetTickCount() - start >= (DWORD)timeout_ms))
			return k;
		Sleep(1);
	}
}

int proc_exec(char *const argv[])
{
	char msg[512];
	Proc p = proc_start(argv, NULL, PROC_SEARCH, NULL, NULL, msg, sizeof msg);
	if (!p) {
		fprintf(stderr, "%s\n", msg);
		return 127;
	}
	return proc_wait(p);
}

#endif
