/* SPDX-License-Identifier: GPL-3.0-or-later
   proc.h: the children of the GUIs, one interface with one code path for each system, chosen when the program
   is compiled: POSIX (fork, execv, pipe, poll, waitpid, a process group) in proc.c's first half, Windows
   (CreateProcess, anonymous pipes, PeekNamedPipe, a job object) in its second. MS-DOS has no children: spawn.h
   runs a command to its end. */
#ifndef GUI_PROC_H
#define GUI_PROC_H

#include <stddef.h>
#include <stdint.h>

typedef intptr_t Proc; /* a child: its pid (POSIX) or its process handle (Windows); 0 none */

enum {
	PROC_SEARCH = 1, /* ARGV[0] searched in PATH (execvp); else the path given (execv) */
	PROC_GROUP = 2,  /* in its own process group (POSIX) or job (Windows): proc_kill stops what it started too */
	PROC_MERGE = 4,  /* its stderr into the pipe of its stdout */
	PROC_QUIET = 8   /* an output with no pipe goes to the null device, not to this program's */
};

/* the status of a child that proc_kill stopped: 128 + SIGTERM, as a shell says it */
#define PROC_STOPPED (128 + 15)

/* ARGV started in DIR (NULL: here), its stdin the null device. OUT, ERR not NULL: the read end of a pipe of its
   stdout, its stderr (a descriptor that read() and proc_poll take). -> the child, or 0 with the reason in MSG */
Proc proc_start(char *const argv[], const char *dir, int flags, int *out, int *err, char *msg, size_t msgsize);
/* the child's status once it ended: its exit code, 128 + the signal that ended it, or -1 */
int proc_wait(Proc p);
/* the first of the N children that ends, with its status in *ST; 0 on an error */
Proc proc_wait_any(const Proc *ps, int n, int *st);
/* the first of the N children that ends within TIMEOUT_MS (-1: no limit), with its status in *ST;
   0 with *TIMED_OUT = 1 when the timeout expires, or 0 with *TIMED_OUT = 0 on an error */
Proc proc_wait_any_timeout(const Proc *ps, int n, int timeout_ms, int *st, int *timed_out);
/* monotonic clock in milliseconds, for build step elapsed time */
uint64_t proc_monotonic_ms(void);
/* the child stopped, with what it started (PROC_GROUP) */
void proc_kill(Proc p);
/* up to TIMEOUT ms (-1: no limit) for one of the N descriptors to have bytes or to end: their number, READY[i]
   1 for each such one (READY may be NULL); -1 on an error */
int proc_poll(const int *fds, int n, int timeout_ms, int *ready);
/* `cmake -E env ... COMMAND`: COMMAND in place of this program (POSIX), or run to its end (Windows) -> the
   status, when it returns */
int proc_exec(char *const argv[]);

/* Windows CreateProcess creation flags for FLAGS, given whether the caller has a console window */
#define PROC_WIN_CREATE_SUSPENDED 0x00000004UL
#define PROC_WIN_CREATE_NO_WINDOW 0x08000000UL
unsigned long proc_win_creation_flags(int flags, int has_console);

#endif
