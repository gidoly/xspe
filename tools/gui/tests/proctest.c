/* SPDX-License-Identifier: GPL-3.0-or-later
   tests/proctest.c: proc.c's Windows CreateProcess creation flags (CREATE_NO_WINDOW when the caller has no
   console window, preserving CREATE_SUSPENDED for PROC_GROUP and leaving terminal-attached runs unchanged)
   and live Win32 child pipe / no-console / PROC_GROUP job termination regression checks. */
#include "../port.h"
#include "../proc.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <io.h>
#include <windows.h>
#endif

static int check_creation_flags(void)
{
	static const struct {
		int flags;
		int has_console;
		unsigned long want;
		const char *label;
	} cases[] = {
		{0, 0, PROC_WIN_CREATE_NO_WINDOW, "no-console default"},
		{0, 1, 0UL, "console default"},
		{PROC_GROUP, 0, PROC_WIN_CREATE_SUSPENDED | PROC_WIN_CREATE_NO_WINDOW, "no-console group"},
		{PROC_GROUP, 1, PROC_WIN_CREATE_SUSPENDED, "console group"},
		{PROC_SEARCH | PROC_MERGE | PROC_QUIET, 0, PROC_WIN_CREATE_NO_WINDOW, "no-console search+merge+quiet"},
		{PROC_SEARCH | PROC_MERGE | PROC_QUIET, 1, 0UL, "console search+merge+quiet"},
		{PROC_SEARCH | PROC_GROUP | PROC_MERGE | PROC_QUIET, 0,
		 PROC_WIN_CREATE_SUSPENDED | PROC_WIN_CREATE_NO_WINDOW, "no-console all flags"},
		{PROC_SEARCH | PROC_GROUP | PROC_MERGE | PROC_QUIET, 1, PROC_WIN_CREATE_SUSPENDED, "console all flags"},
	};
	int bad = 0;
	size_t n = sizeof cases / sizeof cases[0];
#ifdef _WIN32
	if (PROC_WIN_CREATE_SUSPENDED != CREATE_SUSPENDED || PROC_WIN_CREATE_NO_WINDOW != CREATE_NO_WINDOW) {
		fprintf(stderr, "FAIL win32 flag constant mismatch\n");
		return 1;
	}
#endif
	for (size_t i = 0; i < n; i++) {
		unsigned long got = proc_win_creation_flags(cases[i].flags, cases[i].has_console);
		if (got != cases[i].want) {
			fprintf(stderr, "FAIL %s: got 0x%08lx, want 0x%08lx\n", cases[i].label, got, cases[i].want);
			bad++;
		}
	}
	if (!bad)
		printf("proc flags: %zu creation-flag cases passed\n", n);
	return bad;
}

#ifdef _WIN32
static int read_all(int fd, char *buf, size_t cap)
{
	size_t len = 0;
	while (len + 1 < cap) {
		int ready = 0;
		if (proc_poll(&fd, 1, 5000, &ready) <= 0 || !ready)
			break;
		int r = _read(fd, buf + len, (unsigned int)(cap - 1 - len));
		if (r <= 0)
			break;
		len += (size_t)r;
	}
	buf[len] = 0;
	_close(fd);
	return (int)len;
}

static int run_no_console_suite(const char *self)
{
	char msg[256] = "";
	char buf[512] = "";
	int fd = -1;

	/* Detach from any inherited console so GetConsoleWindow() == NULL, mirroring a GUI process. */
	FreeConsole();
	if (GetConsoleWindow() != NULL) {
		fprintf(stderr, "FAIL FreeConsole left a console window\n");
		return 1;
	}

	/* 1. Spawn a child with merged stdout+stderr pipe and verify output, exit code, and hidden console. */
	char *argv_echo[] = {(char *)self, "--child-echo", NULL};
	Proc p = proc_start(argv_echo, NULL, PROC_MERGE, &fd, NULL, msg, sizeof msg);
	if (!p) {
		fprintf(stderr, "FAIL no-console proc_start(echo): %s\n", msg);
		return 1;
	}
	read_all(fd, buf, sizeof buf);
	int st = proc_wait(p);
	if (st != 7) {
		fprintf(stderr, "FAIL no-console echo exit status %d, want 7 (out: %s)\n", st, buf);
		return 1;
	}
	if (!strstr(buf, "child-out") || !strstr(buf, "child-err") || !strstr(buf, "visible=0")) {
		fprintf(stderr, "FAIL no-console echo output mismatch: [%s]\n", buf);
		return 1;
	}

	/* 2. Spawn a PROC_GROUP child (CREATE_SUSPENDED | CREATE_NO_WINDOW) and verify proc_kill stops it. */
	char *argv_sleep[] = {(char *)self, "--child-sleep", NULL};
	fd = -1;
	p = proc_start(argv_sleep, NULL, PROC_GROUP | PROC_MERGE, &fd, NULL, msg, sizeof msg);
	if (!p) {
		fprintf(stderr, "FAIL no-console proc_start(sleep): %s\n", msg);
		return 1;
	}
	/* Wait for child readiness line so we know ResumeThread succeeded and the child is running. */
	int ready = 0;
	if (proc_poll(&fd, 1, 5000, &ready) <= 0 || !ready) {
		proc_kill(p);
		proc_wait(p);
		_close(fd);
		fprintf(stderr, "FAIL no-console sleep child did not emit ready line\n");
		return 1;
	}
	int r = _read(fd, buf, sizeof buf - 1);
	if (r < 0)
		r = 0;
	buf[r] = 0;
	if (!strstr(buf, "ready")) {
		proc_kill(p);
		proc_wait(p);
		_close(fd);
		fprintf(stderr, "FAIL no-console sleep child output: [%s]\n", buf);
		return 1;
	}
	proc_kill(p);
	st = proc_wait(p);
	_close(fd);
	if (st != PROC_STOPPED) {
		fprintf(stderr, "FAIL no-console PROC_GROUP proc_kill status %d, want %d\n", st, PROC_STOPPED);
		return 1;
	}
	printf("no-console-suite-ok\n");
	fflush(stdout);
	return 0;
}

static int check_win32_live(const char *self)
{
	char exe[MAX_PATH];
	DWORD n = GetModuleFileNameA(NULL, exe, sizeof exe);
	const char *prog = (n > 0 && n < sizeof exe) ? exe : self;
	char msg[256] = "";
	char buf[512] = "";
	int fd = -1;

	/* Run the no-console test in a dedicated child so our own console (if any) stays intact. */
	char *argv[] = {(char *)prog, "--no-console-parent", NULL};
	Proc p = proc_start(argv, NULL, PROC_GROUP | PROC_MERGE, &fd, NULL, msg, sizeof msg);
	if (!p) {
		fprintf(stderr, "FAIL win32 live proc_start: %s\n", msg);
		return 1;
	}
	read_all(fd, buf, sizeof buf);
	int st = proc_wait(p);
	if (st != 0 || !strstr(buf, "no-console-suite-ok")) {
		fprintf(stderr, "FAIL win32 live no-console suite (status %d): %s\n", st, buf);
		return 1;
	}
	printf("proc win32: live no-console pipe, hidden console, and PROC_GROUP kill passed\n");
	return 0;
}
#endif

int main(int argc, char **argv)
{
#ifdef _WIN32
	if (argc >= 2 && strcmp(argv[1], "--child-echo") == 0) {
		HWND cw = GetConsoleWindow();
		int visible = (cw != NULL && IsWindowVisible(cw)) ? 1 : 0;
		printf("child-out visible=%d\n", visible);
		fflush(stdout);
		fprintf(stderr, "child-err\n");
		fflush(stderr);
		return 7;
	}
	if (argc >= 2 && strcmp(argv[1], "--child-sleep") == 0) {
		printf("ready\n");
		fflush(stdout);
		Sleep(30000);
		return 0;
	}
	if (argc >= 2 && strcmp(argv[1], "--no-console-parent") == 0)
		return run_no_console_suite(argv[0]);
#else
	(void)argc;
	(void)argv;
#endif
	int bad = check_creation_flags();
#ifdef _WIN32
	if (!bad)
		bad += check_win32_live(argv[0]);
#endif
	return bad ? 1 : 0;
}
