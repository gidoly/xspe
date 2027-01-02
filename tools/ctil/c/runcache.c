/* ctil: a whole run kept in a cache outside the tree, as ccache keeps a compilation.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   ctil --eval --cache DIR [--cache-max MIB] ...
 *   ctil --emit OUT.c --cache DIR [--cache-max MIB] ...
 *
 * What a run gives (what it prints on both streams, and the file --emit writes) follows from ctil
 * itself, the mode and its options, the bytes of the files it was started with, the environment values
 * ctil's own C reads (ctil --gc-stats, ctil --gc-stress), and whatever the Lisp reads besides: an environment
 * value, a file it opens, loads or probes. All but the last are known before anything is evaluated, and
 * their digest is the run's key. DIR holds:
 *
 *   <key>.inputs     for each run kept under the key, what that run read besides (a line for each: its
 *                    kind, how it read, its name) and the name of its result
 *   <key>.lock       advisory lock file serializing read-modify-rename updates to <key>.inputs
 *   <result>.run     a result: the file --emit wrote, then what the run printed on stdout and on stderr
 *
 * A run whose key has a kept run that read besides what reads the same now takes its result: it writes the
 * file, prints both streams, says on stderr where they came from, and evaluates nothing. Any other run goes
 * on as without a cache, its streams copied on their way out, and is kept once it ended well. Not kept: a
 * run that failed, one whose Lisp opened a file for writing (the cache would not write it again), one
 * that read something two ways, one whose files changed while it ran; each says so on stderr, with why.
 * Two runs with the same inputs give the same bytes: a result that differs from the one kept under its
 * name (the file, or stdout) is an error that names both.
 *
 * The options in the key are those main.c's take_options keeps (ctil_opt.keyed: each with its last value, in one
 * order): every option but the ones whose values the output does not show, so an option added there is in the
 * key by itself. Each
 * run of a list ends with how it was started, to run it again: "cmd TAB us TAB N" (its microseconds), "cmd TAB
 * search TAB N" (the plan searches it took from their cache, %CACHE-READ), "cmd TAB cwd TAB PATH" and a "cmd TAB
 * arg TAB A" line for each argument, @FILEs read (none when one holds a newline). They are no input.
 *
 * --cache-verify: a run whose key has a kept run that reads the same now is run again all the same, with no plan
 * search taken from its cache, and what it gives is held to the kept result: the emitted file and stdout byte
 * for byte (stderr is not held, as between two kept runs), and what it read besides line for line. Either one that
 * differs is an error that names both (this run's bytes in <result>.differs): an input the run reads is not in its
 * key. A run with no kept run to hold it to exits 3 before it evaluates anything, and one whose inputs changed
 * while it ran (another tree's checkout) exits 3 at its end. Such a run keeps nothing.
 *
 * Of the path of a file ctil was started with, only the name after the last '/' or '\' is an input (the
 * emitted C says "name:line" where a check may fail), with its bytes: a tree elsewhere whose files hold the
 * same bytes takes the same result. A run that names a folder of its files in what it gives (a warning's
 * "path:line") is kept for the runs started with the same paths alone. ctil --workers is no input, nor what
 * %CACHE-READ reads.
 *
 * --cache-max: the most DIR's results may take, in MiB (0: no limit), counted in what they take on the disk
 * (their blocks, a fraction of their size where the file system compresses); a file written in the last minute
 * counts its size. Past it, a run that keeps a result removes the ones taken or kept longest ago, and stale
 * rename-staging *.run.tmp and *.inputs.tmp files older than one hour (also pruned when --cache-max is 0).
 * Needs fork or Win32 threads (the copy of the streams): where there is neither (MS-DOS) --cache is refused.
 *
 * Capture scratch files (stdout, stderr, notes) are reclaimed by the OS on exit, crash or kill (unlinked
 * immediately on POSIX; FILE_FLAG_DELETE_ON_CLOSE on Win32). Stream capture is capped at 256 MiB combined
 * (clamped to --cache-max when smaller) and notes capture at 64 MiB (likewise clamped); exceeding a cap fails
 * open, truncating and dropping the capture while forwarding every byte to the caller, and marks the run unkept.
 * Emitted files (--emit) stay outside the stream cap and are bounded only by --cache-max.
 */
#define _XOPEN_SOURCE 700 /* POSIX.1-2008 + XSI (fork, pipe, poll, dup2, opendir, futimens, SIGXFSZ): ctil is C99 */
#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif
#include "lisp.h"

#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if (defined(__unix__) || defined(__APPLE__)) && !defined(__DJGPP__) && !defined(__MSDOS__)
#define CTIL_HAVE_FORK 1 /* as worker.c */
#define CTIL_HAVE_RUNCACHE 1
#include <dirent.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#elif defined(_WIN32) && (!defined(__xspe_cc__) || defined(CTIL_XCC_WIN32))
#define CTIL_HAVE_WIN32 1
#define CTIL_HAVE_RUNCACHE 1
#define WIN32_LEAN_AND_MEAN
#include <fcntl.h>
#include <io.h>
#include <direct.h>
#include <process.h>
#include <sys/stat.h>
#include <windows.h>
#endif

#define RUN_MAGIC "ctil run 2"
#define INPUTS_MAGIC "ctil runs 1\n"
#define RUNCACHE_STREAM_MAX_MIB 256L     /* combined stdout + stderr capture ceiling */
#define RUNCACHE_NOTES_MAX_MIB 64L       /* notes capture ceiling */
#define RUNCACHE_STALE_TMP_SEC (60 * 60) /* 1 hour for rename-staging .tmp files */
#define TEE_EXIT_CAPPED  5               /* POSIX tee_run exit code when stream capture cap is exceeded */
#define TEE_EXIT_OUT_ERR 6               /* POSIX tee_run exit code when writing caller's stdout failed (!= EPIPE) */
#define TEE_EXIT_ERR_ERR 7               /* POSIX tee_run exit code when writing caller's stderr failed (!= EPIPE) */

#ifndef CTIL_HAVE_RUNCACHE

int runcache_take(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
		  const char *prefix, int nfiles, char **files)
{
	(void)max_mib, (void)mode, (void)out, (void)resolutes, (void)prefix, (void)nfiles, (void)files;
	fprintf(stderr, "ctil: --cache %s: this ctil keeps no runs (it has no fork: MS-DOS); run it without --cache\n",
		dir);
	exit(2);
}
void runcache_keep(void) {}
void runcache_abort(void) {}
void runcache_static_load(void) {}
int runcache_notes(void) { return 0; }
void runcache_note_load(const char *path, const void *bytes, size_t n)
{
	(void)path, (void)bytes, (void)n;
}
void runcache_note(const char *kind, const char *name, const char *state) { (void)kind, (void)name, (void)state; }
void runcache_wrote(const char *path) { (void)path; }
void runcache_command(int argc, char **argv) { (void)argc, (void)argv; }
void runcache_search_hit(const char *path) { (void)path; }
const char *runcache_notes_path(void) { return NULL; }
uint64_t runcache_notes_cap(void) { return 0; }
void runcache_attach_notes(const char *path, uint64_t notes_cap) { (void)path, (void)notes_cap; }
void runcache_mux_record_start(void) {}
void runcache_mux_record_stop(void) {}
int runcache_mux_try_take(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
			  const char *prefix, int nshared, char **shared_files, unsigned char **shared_bytes,
			  size_t *shared_lens, int njob, char **job_files, char **cap_out, size_t *cap_out_n,
			  char **cap_err, size_t *cap_err_n)
{
	(void)max_mib, (void)mode, (void)out, (void)resolutes, (void)prefix, (void)nshared, (void)shared_files,
	    (void)shared_bytes, (void)shared_lens, (void)njob, (void)job_files, (void)cap_out, (void)cap_out_n,
	    (void)cap_err, (void)cap_err_n;
	fprintf(stderr, "ctil: --cache %s: this ctil keeps no runs (it has no fork: MS-DOS); run it without --cache\n",
		dir);
	exit(2);
}
void runcache_mux_begin_child(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
			      const char *prefix, int nshared, char **shared_files, unsigned char **shared_bytes,
			      size_t *shared_lens, int njob, char **job_files, int cmd_argc, char **cmd_argv,
			      const char *shared_out, size_t shared_out_n, const char *shared_err, size_t shared_err_n)
{
	(void)dir, (void)max_mib, (void)mode, (void)out, (void)resolutes, (void)prefix, (void)nshared,
	    (void)shared_files, (void)shared_bytes, (void)shared_lens, (void)njob, (void)job_files, (void)cmd_argc,
	    (void)cmd_argv, (void)shared_out, (void)shared_out_n, (void)shared_err, (void)shared_err_n;
}

#else

#ifdef CTIL_HAVE_WIN32
typedef struct {
	HANDLE in_h, orig_h;
	int file_fd, bad, orig_bad;
	CRITICAL_SECTION *cs;
	uint64_t *bytes;
	uint64_t cap;
	int *capped;
} tee_arg;
#endif

static struct {
	int on;                 /* this run's inputs are noted, to keep it */
	long owner;             /* the ctil that keeps it (a forked worker only notes) */
	const char *dir, *out;  /* the cache's folder; --emit's file (NULL: --eval) */
	int emit_text;          /* 1 when rc.out is text (--emit), 0 for binary (--cbc / --cbc-native) */
	long max_mib;
	uint64_t stream_cap;    /* combined stdout + stderr capture limit in bytes */
	uint64_t notes_cap;     /* notes capture limit in bytes */
	uint64_t notes_bytes;   /* bytes written by this process to notes_fd */
	uint64_t notes_checked; /* notes_bytes at last fd_size check */
	int notes_capped;       /* 1 once notes capture exceeded notes_cap */
	int stream_capped;      /* 1 once shared_out/shared_err exceeded stream_cap */
	unsigned char key[32];  /* the run's key, from the files as they read before the run */
	char key_hex[65];
	ctil_sha256 loaded;     /* the same digest over the files as the run loaded them */
	int static_next;        /* the next load is of a file ctil was started with */
	int notes_fd;           /* what the Lisp read besides, a line each: shared with workers */
	int stdout_fd, stderr_fd; /* OS-reclaimed stream capture descriptors */
	int out_fd, err_fd;     /* the streams ctil was started with */
#ifdef CTIL_HAVE_FORK
	pid_t tee;              /* the copy of the streams */
#else
	int tee_on;
	HANDLE tee_th[2];
	tee_arg tee_out, tee_err;
	CRITICAL_SECTION tee_cs;
	uint64_t tee_bytes;
	int tee_capped;
#endif
	char *notes_path, *stdout_path, *stderr_path;
	char **files;           /* the files ctil was started with */
	int nfiles;
	char paths_hex[65];     /* the digest of their canonical paths ($BIN/$SRC) */
	char raw_paths_hex[65]; /* the digest of their raw paths (when unnormalised paths survive) */
	uint64_t t0;            /* when the run began (ctil_now_us), for its "cmd" lines */
	char verify_name[65];   /* --cache-verify: the kept result this run is held to */
	char *verify_notes;     /* ... and its list of what it read besides ("kind TAB state TAB name" lines) */
	int cmd_argc;           /* the command line (runcache_command), for its "cmd" lines */
	char **cmd_argv;
	long searches;          /* the plan searches this run took from their cache */
} rc;

static uint64_t cap_bytes(long def_mib, long max_mib)
{
	long mib = (max_mib > 0 && max_mib < def_mib) ? max_mib : def_mib;
	return (uint64_t)mib << 20;
}

static void die(const char *fmt, const char *a, const char *b)
{
	fputs("ctil: ", stderr);
	fprintf(stderr, fmt, a, b);
	fputc('\n', stderr);
	exit(1);
}

static long ctil_pid(void)
{
#ifdef CTIL_HAVE_FORK
	return (long)getpid();
#else
	return (long)_getpid();
#endif
}

static int close_fd(int fd)
{
#ifdef CTIL_HAVE_FORK
	return close(fd);
#else
	return _close(fd);
#endif
}

static void unlink_file(const char *path)
{
#ifdef CTIL_HAVE_FORK
	unlink(path);
#else
	_unlink(path);
#endif
}

static int replace_file(const char *tmp, const char *dst)
{
#ifdef CTIL_HAVE_FORK
	return rename(tmp, dst);
#else
	int i;
	for (i = 0; i < 50; i++) {
		DWORD err;
		if (MoveFileExA(tmp, dst, MOVEFILE_REPLACE_EXISTING))
			return 0;
		err = GetLastError();
		if (err != ERROR_ACCESS_DENIED && err != ERROR_SHARING_VIOLATION)
			return -1;
		Sleep(5);
	}
	return -1;
#endif
}

#ifdef CTIL_HAVE_FORK
typedef int inputs_lock_t;
#define INPUTS_LOCK_NONE (-1)

static inputs_lock_t lock_inputs(const char *path)
{
#ifdef O_CLOEXEC
	int fd = open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0666);
#else
	int fd = open(path, O_RDWR | O_CREAT, 0666);
#endif
	struct flock fl;
	if (fd < 0)
		return INPUTS_LOCK_NONE;
	memset(&fl, 0, sizeof fl);
	fl.l_type = F_WRLCK;
	fl.l_whence = SEEK_SET;
	while (fcntl(fd, F_SETLKW, &fl) < 0) {
		if (errno == EINTR)
			continue;
		close(fd);
		return INPUTS_LOCK_NONE;
	}
	return fd;
}

static void unlock_inputs(inputs_lock_t lk)
{
	if (lk >= 0) {
		struct flock fl;
		memset(&fl, 0, sizeof fl);
		fl.l_type = F_UNLCK;
		fl.l_whence = SEEK_SET;
		(void)fcntl(lk, F_SETLK, &fl);
		close(lk);
	}
}
#else
typedef HANDLE inputs_lock_t;
#define INPUTS_LOCK_NONE INVALID_HANDLE_VALUE

static inputs_lock_t lock_inputs(const char *path)
{
	HANDLE h = CreateFileA(path, GENERIC_READ | GENERIC_WRITE,
			       FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, OPEN_ALWAYS,
			       FILE_ATTRIBUTE_NORMAL, NULL);
	OVERLAPPED ov;
	if (h == INVALID_HANDLE_VALUE)
		return INPUTS_LOCK_NONE;
	memset(&ov, 0, sizeof ov);
	if (!LockFileEx(h, LOCKFILE_EXCLUSIVE_LOCK, 0, 1, 0, &ov)) {
		CloseHandle(h);
		return INPUTS_LOCK_NONE;
	}
	return h;
}

static void unlock_inputs(inputs_lock_t lk)
{
	if (lk != INVALID_HANDLE_VALUE) {
		OVERLAPPED ov;
		memset(&ov, 0, sizeof ov);
		UnlockFileEx(lk, 0, 1, 0, &ov);
		CloseHandle(lk);
	}
}
#endif

static void truncate_fd_zero(int fd)
{
	if (fd < 0)
		return;
#ifdef CTIL_HAVE_FORK
	while (ftruncate(fd, 0) < 0 && errno == EINTR) {}
#else
	{
		HANDLE h = (HANDLE)(intptr_t)_get_osfhandle(fd);
		if (h != INVALID_HANDLE_VALUE) {
			LARGE_INTEGER zero;
			zero.QuadPart = 0;
			if (SetFilePointerEx(h, zero, NULL, FILE_BEGIN))
				SetEndOfFile(h);
		}
	}
#endif
}

static int fd_size(int fd, uint64_t *out_sz)
{
	if (fd < 0)
		return -1;
#ifdef CTIL_HAVE_FORK
	{
		struct stat st;
		if (fstat(fd, &st) != 0)
			return -1;
		*out_sz = st.st_size > 0 ? (uint64_t)st.st_size : 0;
		return 0;
	}
#else
	{
		HANDLE h = (HANDLE)(intptr_t)_get_osfhandle(fd);
		LARGE_INTEGER li;
		if (h == INVALID_HANDLE_VALUE || !GetFileSizeEx(h, &li))
			return -1;
		*out_sz = li.QuadPart > 0 ? (uint64_t)li.QuadPart : 0;
		return 0;
	}
#endif
}

/* Read an open scratch file from offset 0 into a NUL-terminated buffer. */
static unsigned char *read_whole_fd(int fd, size_t *out_len)
{
	uint64_t sz = 0;
	size_t cap, total = 0;
	unsigned char *buf;
	if (fd < 0 || fd_size(fd, &sz) != 0)
		return NULL;
#ifdef CTIL_HAVE_FORK
	if (lseek(fd, 0, SEEK_SET) == (off_t)-1)
		return NULL;
#else
	{
		HANDLE h = (HANDLE)(intptr_t)_get_osfhandle(fd);
		LARGE_INTEGER zero;
		zero.QuadPart = 0;
		if (h == INVALID_HANDLE_VALUE || !SetFilePointerEx(h, zero, NULL, FILE_BEGIN))
			return NULL;
	}
#endif
	if (sz > (uint64_t)((size_t)-3))
		return NULL;
	cap = (size_t)sz + 1;
	buf = malloc(cap + 1);
	if (!buf)
		return NULL;
	for (;;) {
		if (total == cap) {
			size_t ncap = cap > ((size_t)-2) / 2 ? (size_t)-2 : cap * 2;
			unsigned char *nb;
			if (ncap <= cap) {
				free(buf);
				return NULL;
			}
			nb = realloc(buf, ncap + 1);
			if (!nb) {
				free(buf);
				return NULL;
			}
			buf = nb;
			cap = ncap;
		}
#ifdef CTIL_HAVE_FORK
		{
			ssize_t got = read(fd, buf + total, cap - total);
			if (got < 0) {
				if (errno == EINTR)
					continue;
				free(buf);
				return NULL;
			}
			if (got == 0)
				break;
			total += (size_t)got;
		}
#else
		{
			HANDLE h = (HANDLE)(intptr_t)_get_osfhandle(fd);
			size_t avail = cap - total;
			DWORD want = avail > 0x40000000U ? 0x40000000U : (DWORD)avail;
			DWORD got = 0;
			if (h == INVALID_HANDLE_VALUE || !ReadFile(h, buf + total, want, &got, NULL)) {
				free(buf);
				return NULL;
			}
			if (got == 0)
				break;
			total += (size_t)got;
		}
#endif
	}
	buf[total] = 0;
	*out_len = total;
	return buf;
}

static int write_all_fd(int fd, const void *data, size_t n)
{
	const char *p = data;
	while (n) {
#ifdef CTIL_HAVE_FORK
		ssize_t k = write(fd, p, n);
		if (k < 0) {
			if (errno == EINTR)
				continue;
			return -1;
		}
		if (k == 0) {
			errno = EIO;
			return -1;
		}
#else
		unsigned chunk = n > 0x40000000U ? 0x40000000U : (unsigned)n;
		int k = _write(fd, p, chunk);
		if (k < 0)
			return -1;
		if (k == 0) {
			errno = EIO;
			return -1;
		}
#endif
		p += k;
		n -= (size_t)k;
	}
	return 0;
}

#ifdef CTIL_HAVE_WIN32
static int write_all_handle(HANDLE h, const void *data, size_t n)
{
	const unsigned char *p = data;
	while (n) {
		DWORD chunk = n > 0x40000000U ? 0x40000000U : (DWORD)n, wrote = 0;
		if (!WriteFile(h, p, chunk, &wrote, NULL))
			return -1;
		if (wrote == 0) {
			SetLastError(ERROR_WRITE_FAULT);
			return -1;
		}
		p += wrote;
		n -= wrote;
	}
	return 0;
}
#endif

/* a line about the cache on the stream ctil was started with: never in a kept result */
static void say(const char *what, const char *a, const char *b)
{
	char line[8192];
	int n = snprintf(line, sizeof line, what, a, b);
	if (n < 0)
		return;
	if ((size_t)n >= sizeof line)
		n = (int)sizeof line - 1;
	fflush(stderr);
#ifdef CTIL_HAVE_FORK
	if (write(rc.on ? rc.err_fd : 2, line, (size_t)n) < 0)
		return; /* stderr is gone: nobody to tell */
#else
	{
		HANDLE h = (HANDLE)(intptr_t)_get_osfhandle((rc.on && rc.tee_on) ? rc.err_fd : 2);
		if (h != INVALID_HANDLE_VALUE)
			(void)write_all_handle(h, line, (size_t)n);
	}
#endif
}

static char *path_of(const char *dir, const char *name, const char *ext)
{
	char *p = malloc(strlen(dir) + strlen(name) + strlen(ext) + 2);
	if (!p)
		die("--cache %s: no memory for the name of %s", dir, name);
	sprintf(p, "%s/%s%s", dir, name, ext);
	return p;
}

static char *tmp_of(const char *dir, const char *name, const char *ext)
{
	char pid[64];
	snprintf(pid, sizeof pid, ".%ld%s.tmp", ctil_pid(), ext);
	return path_of(dir, name, pid);
}

static void hex_of(const void *p, size_t n, char hex[65])
{
	ctil_sha256 s;
	unsigned char d[32];
	ctil_sha_init(&s);
	ctil_sha_add(&s, p, n);
	ctil_sha_end(&s, d);
	ctil_sha_hex(d, hex);
}

static void add_bytes(ctil_sha256 *s, const void *p, size_t n)
{
	uint64_t len = n;
	ctil_sha_add(s, &len, sizeof len);
	ctil_sha_add(s, p, n);
}

static const char *last_sep(const char *path)
{
	const char *a = strrchr(path, '/'), *b = strrchr(path, '\\');
	if (!a)
		return b;
	if (!b)
		return a;
	return a > b ? a : b;
}

/* a file ctil was started with, as the key has it: its name without the folders, then its bytes */
static void add_file(ctil_sha256 *s, const char *path, const void *bytes, size_t n)
{
	const char *name = last_sep(path);
	name = name ? name + 1 : path;
	add_bytes(s, name, strlen(name));
	add_bytes(s, bytes, n);
}

/* whether the N bytes at P hold WHAT */
static int holds(const unsigned char *p, size_t n, const char *what, size_t m)
{
	const unsigned char *q = p, *end = p + n;
	if (!m || m > n)
		return 0;
	while ((q = memchr(q, what[0], (size_t)(end - q) - (m - 1)))) {
		if (!memcmp(q, what, m))
			return 1;
		if ((size_t)(end - ++q) < m)
			break;
	}
	return 0;
}

/* whether the N bytes at P name a folder of a file ctil was started with: what the run gave then follows
 * from where its files are */
static int names_a_folder(const unsigned char *p, size_t n)
{
	int i, j;
	for (i = 0; i < rc.nfiles; i++) {
		const char *path = rc.files[i], *cut = last_sep(path);
		size_t m = cut ? (size_t)(cut - path) + 1 : 0;
		if (!m)
			continue;
		for (j = 0; j < i; j++) /* a folder looked for already */
			if (!strncmp(rc.files[j], path, m) && !last_sep(rc.files[j] + m))
				break;
		if (j == i && holds(p, n, path, m))
			return 1;
	}
	return 0;
}

/* ---- what the Lisp read besides the files ctil was started with ---- */

typedef struct {
	char *kind, *state, *name; /* into the text they were read from */
} note;

static int mode_is_text_emit(const char *mode)
{
	return mode && (!strcmp(mode, "emit") || !strncmp(mode, "emit ", 5));
}

static int is_canon_token_path(const char *p)
{
	return !strcmp(p, "$BIN") || !strncmp(p, "$BIN/", 5) || !strcmp(p, "$SRC") || !strncmp(p, "$SRC/", 5);
}

/* how NAME reads now, as runcache_note's callers say it */
static void state_now(const char *kind, const char *name, char state[65])
{
	if (!strcmp(kind, "set")) {
		const char *v = ctil_setting(name);
		if (!strcmp(name, "search-cache")) {
			const char *mode = (v && *v) ? "on" : "off";
			hex_of(mode, strlen(mode), state);
		} else if (v) {
			char cbuf[CTIL_LISP_PATH_MAX];
			const char *canon = ctil_canon_path(v, cbuf, sizeof cbuf);
			hex_of(canon, strlen(canon), state);
		} else
			strcpy(state, "none");
	} else if (!strcmp(kind, "file")) {
		char pbuf[CTIL_LISP_PATH_MAX];
		const char *real = ctil_uncanon_path(name, pbuf, sizeof pbuf);
		if (real == name && is_canon_token_path(name)) {
			strcpy(state, "?");
		} else {
			size_t n;
			unsigned char *p = ctil_read_whole(real, &n);
			if (p)
				hex_of(p, n, state);
			else
				strcpy(state, "none");
			free(p);
		}
	} else if (!strcmp(kind, "paths")) {
		strcpy(state, rc.paths_hex);
	} else if (!strcmp(kind, "rawpaths")) {
		strcpy(state, rc.raw_paths_hex);
	} else if (!strcmp(kind, "root")) {
		if (!strcmp(name, "bin"))
			strcpy(state, ctil_bin_root() ? "there" : "missing");
		else if (!strcmp(name, "src"))
			strcpy(state, ctil_src_root() ? "there" : "missing");
		else
			strcpy(state, "?");
	} else if (!strcmp(kind, "probe")) {
		char pbuf[CTIL_LISP_PATH_MAX];
		const char *real = ctil_uncanon_path(name, pbuf, sizeof pbuf);
		if (real == name && is_canon_token_path(name)) {
			strcpy(state, "?");
		} else {
			FILE *f = fopen(real, "rb");
			strcpy(state, f ? "there" : "missing");
			if (f)
				fclose(f);
		}
	} else
		strcpy(state, "?"); /* a kind this ctil does not know reads as no kept state */
}

/* TEXT's lines "kind TAB state TAB name" up to END (not included) as notes, in place; -1: a line that is none */
static long notes_of(char *text, char *end, note **out)
{
	long n = 0, cap = 0;
	note *v = NULL;
	char *p = text;
	while (p < end) {
		char *nl = memchr(p, '\n', (size_t)(end - p)), *t1, *t2;
		if (!nl)
			break;
		*nl = 0;
		t1 = strchr(p, '\t');
		t2 = t1 ? strchr(t1 + 1, '\t') : NULL;
		if (!t2) {
			free(v);
			return -1;
		}
		*t1 = *t2 = 0;
		if (n == cap) {
			note *w = realloc(v, (size_t)(cap = cap ? 2 * cap : 64) * sizeof *v);
			if (!w) {
				free(v);
				return -1;
			}
			v = w;
		}
		v[n].kind = p, v[n].state = t1 + 1, v[n].name = t2 + 1;
		n++;
		p = nl + 1;
	}
	*out = v;
	return n;
}

static int note_cmp(const void *a, const void *b)
{
	const note *x = a, *y = b;
	int c = strcmp(x->kind, y->kind);
	if (!c)
		c = strcmp(x->name, y->name);
	if (!c)
		c = strcmp(x->state, y->state);
	return c;
}

static int mux_rec;
static char *mux_notes_buf;
static size_t mux_notes_len, mux_notes_cap;
struct mux_loaded_file {
	char *path;
	unsigned char *bytes;
	size_t n;
};
static struct mux_loaded_file *mux_loaded;
static size_t mux_loaded_n, mux_loaded_cap;
static void noted_clear(void);

void runcache_mux_record_start(void)
{
	size_t i;
	for (i = 0; i < mux_loaded_n; i++) {
		free(mux_loaded[i].path);
		free(mux_loaded[i].bytes);
	}
	mux_loaded_n = 0;
	mux_notes_len = 0;
	noted_clear();
	mux_rec = 1;
}

void runcache_mux_record_stop(void) { mux_rec = 0; }

static void mux_notes_append(const char *line, size_t n)
{
	if (mux_notes_len + n + 1 > mux_notes_cap) {
		size_t ncap = mux_notes_cap ? mux_notes_cap * 2 : 1024;
		char *nb;
		while (ncap < mux_notes_len + n + 1)
			ncap *= 2;
		nb = realloc(mux_notes_buf, ncap);
		if (!nb)
			die("--mux: out of memory recording shared notes%s%s", "", "");
		mux_notes_buf = nb;
		mux_notes_cap = ncap;
	}
	memcpy(mux_notes_buf + mux_notes_len, line, n);
	mux_notes_len += n;
	mux_notes_buf[mux_notes_len] = 0;
}

int runcache_notes(void) { return rc.on || mux_rec; }

/* The lines that this process has noted, in an open-addressed table: a plan search reads the setting of its cache at
 * each question to the solver, hundreds of thousands of times, and runcache_keep takes each line once. A forked worker
 * goes on with what ctil had noted before the fork */
static char **noted;
static size_t noted_cap, noted_n;

static void noted_clear(void)
{
	size_t i;
	for (i = 0; i < noted_cap; i++)
		free(noted[i]);
	free(noted);
	noted = NULL;
	noted_cap = noted_n = 0;
}

static size_t noted_at(char *const *t, size_t cap, const char *line)
{
	uint64_t h = 14695981039346656037ULL;
	const char *p;
	size_t i;
	for (p = line; *p; p++)
		h = (h ^ (unsigned char)*p) * 1099511628211ULL;
	for (i = (size_t)(h ^ (h >> 32)) & (cap - 1); t[i] && strcmp(t[i], line); i = (i + 1) & (cap - 1))
		;
	return i;
}

static int noted_before(const char *line) { return noted_cap && noted[noted_at(noted, noted_cap, line)]; }

/* LINE, malloc'd, into the table that keeps it. With no memory for the table it is dropped, and may be noted again */
static void noted_add(char *line)
{
	if (2 * noted_n >= noted_cap) {
		size_t cap = noted_cap ? 2 * noted_cap : 1024, i;
		char **t = calloc(cap, sizeof *t);
		if (!t) {
			free(line);
			return;
		}
		for (i = 0; i < noted_cap; i++)
			if (noted[i])
				t[noted_at(t, cap, noted[i])] = noted[i];
		free(noted);
		noted = t;
		noted_cap = cap;
	}
	noted[noted_at(noted, noted_cap, line)] = line;
	noted_n++;
}

static void note_cap_hit(void)
{
	rc.notes_capped = 1;
	if (ctil_pid() == rc.owner) {
		truncate_fd_zero(rc.notes_fd);
	} else {
		/* A worker cannot set the parent's rc.notes_capped; append one sentinel line so
		 * runcache_keep still marks the run unkept even when notes_fd stays <= notes_cap. */
		char sentinel[160];
		int sn = snprintf(sentinel, sizeof sentinel,
				  "unkept\t-\tits recorded inputs exceeded the %llu MiB notes limit\n",
				  (unsigned long long)(rc.notes_cap >> 20));
		if (sn > 0 && (size_t)sn < sizeof sentinel && write_all_fd(rc.notes_fd, sentinel, (size_t)sn) < 0)
			die("--cache %s: cannot write %s", rc.dir, rc.notes_path);
	}
}

void runcache_note(const char *kind, const char *name, const char *state)
{
	size_t n;
	char *line;
	int once;
	if (!rc.on && !mux_rec)
		return;
	if (rc.on && rc.notes_capped)
		return;
	if (strchr(name, '\n')) { /* a name that is no line: the run reads something the cache cannot ask again */
		kind = "unkept", state = "-", name = "it read a name with a newline in it";
	}
	n = strlen(kind) + strlen(state) + strlen(name) + 3;
	line = malloc(n + 1);
	if (!line)
		die("--cache %s: out of memory recording note %s", rc.dir ? rc.dir : "(mux)", name);
	snprintf(line, n + 1, "%s\t%s\t%s\n", kind, state, name);
	once = strcmp(kind, "search") != 0; /* the kept searches are counted, each time */
	if (once && noted_before(line)) {
		free(line);
		return;
	}
	if (rc.on) {
		if ((uint64_t)n > rc.notes_cap || rc.notes_bytes > rc.notes_cap - (uint64_t)n) {
			note_cap_hit();
			free(line);
			return;
		}
		if (rc.notes_bytes - rc.notes_checked >= 65536) {
			uint64_t sz = 0;
			rc.notes_checked = rc.notes_bytes;
			if (fd_size(rc.notes_fd, &sz) == 0 && (sz > rc.notes_cap || (uint64_t)n > rc.notes_cap - sz)) {
				note_cap_hit();
				free(line);
				return;
			}
		}
	}
	if (mux_rec && !rc.on) {
		mux_notes_append(line, n);
	} else {
		if (write_all_fd(rc.notes_fd, line, n) < 0)
			die("--cache %s: cannot write %s", rc.dir, rc.notes_path);
		rc.notes_bytes += (uint64_t)n;
	}
	if (once)
		noted_add(line);
	else
		free(line);
}

void runcache_static_load(void) { rc.static_next = 1; }

void runcache_note_load(const char *path, const void *bytes, size_t n)
{
	if (!rc.on && !mux_rec)
		return;
	if (rc.static_next) {
		rc.static_next = 0;
		if (rc.on)
			add_file(&rc.loaded, path, bytes, n);
		else if (mux_rec) {
			if (mux_loaded_n == mux_loaded_cap) {
				size_t ncap = mux_loaded_cap ? mux_loaded_cap * 2 : 16;
				struct mux_loaded_file *nv = realloc(mux_loaded, ncap * sizeof *nv);
				if (!nv)
					die("--mux: out of memory recording loaded shared files%s%s", "", "");
				mux_loaded = nv;
				mux_loaded_cap = ncap;
			}
			mux_loaded[mux_loaded_n].path = malloc(strlen(path) + 1);
			mux_loaded[mux_loaded_n].bytes = n ? malloc(n) : NULL;
			if (!mux_loaded[mux_loaded_n].path || (n && !mux_loaded[mux_loaded_n].bytes))
				die("--mux: out of memory recording loaded shared files%s%s", "", "");
			strcpy(mux_loaded[mux_loaded_n].path, path);
			if (n)
				memcpy(mux_loaded[mux_loaded_n].bytes, bytes, n);
			mux_loaded[mux_loaded_n].n = n;
			mux_loaded_n++;
		}
	} else {
		char cbuf[CTIL_LISP_PATH_MAX], hex[65];
		hex_of(bytes, n, hex);
		runcache_note("file", ctil_canon_file_path(path, cbuf, sizeof cbuf), hex); /* a LOAD of the Lisp's own */
	}
}

void runcache_wrote(const char *path) { runcache_note("wrote", path, "-"); }

/* a plan search taken from its cache: no input, counted in the run's "cmd" lines (a check of it searches again) */
void runcache_search_hit(const char *path) { runcache_note("search", path, "-"); }

void runcache_command(int argc, char **argv)
{
	rc.cmd_argv = malloc((size_t)argc * sizeof *rc.cmd_argv);
	if (rc.cmd_argv) {
		memcpy(rc.cmd_argv, argv, (size_t)argc * sizeof *rc.cmd_argv);
		rc.cmd_argc = argc;
	}
}

const char *runcache_notes_path(void) { return (rc.on && !rc.notes_capped) ? rc.notes_path : NULL; }

uint64_t runcache_notes_cap(void) { return rc.on ? rc.notes_cap : 0; }

void runcache_attach_notes(const char *path, uint64_t notes_cap)
{
#ifdef CTIL_HAVE_WIN32
	HANDLE h;
	int fd;
	size_t n;
	char *copy;
	if (!path || !*path || rc.on)
		return;
	n = strlen(path) + 1;
	copy = malloc(n);
	if (!copy)
		return;
	memcpy(copy, path, n);
	h = CreateFileA(path, FILE_APPEND_DATA | FILE_READ_ATTRIBUTES | SYNCHRONIZE,
			FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, OPEN_EXISTING,
			FILE_ATTRIBUTE_NORMAL, NULL);
	if (h == INVALID_HANDLE_VALUE) {
		free(copy);
		return;
	}
	fd = _open_osfhandle((intptr_t)h, _O_WRONLY | _O_BINARY);
	if (fd < 0) {
		CloseHandle(h);
		free(copy);
		return;
	}
	rc.dir = "(worker)";
	rc.notes_path = copy;
	rc.notes_fd = fd;
	rc.stdout_fd = -1;
	rc.stderr_fd = -1;
	rc.notes_cap = notes_cap > 0 ? notes_cap : cap_bytes(RUNCACHE_NOTES_MAX_MIB, 0);
	rc.notes_bytes = 0;
	rc.notes_checked = 0;
	rc.notes_capped = 0;
	rc.owner = 0;
	rc.tee_on = 0;
	rc.on = 1;
#else
	(void)path, (void)notes_cap;
#endif
}

/* ---- a kept result ---- */

static void touch(const char *path)
{
#ifdef CTIL_HAVE_FORK
	int fd = open(path, O_RDONLY);
	if (fd >= 0) {
		futimens(fd, NULL); /* taken now: the last to go when the cache is over its limit */
		close(fd);
	}
#else
	HANDLE h = CreateFileA(path, FILE_WRITE_ATTRIBUTES,
			       FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, OPEN_EXISTING,
			       FILE_ATTRIBUTE_NORMAL, NULL);
	if (h != INVALID_HANDLE_VALUE) {
		FILETIME ft;
		GetSystemTimeAsFileTime(&ft);
		SetFileTime(h, NULL, NULL, &ft);
		CloseHandle(h);
	}
#endif
}

/* the three parts of the result file P of N bytes (PATH, for the error): the emitted file (*no: -1 when
 * the run emitted none), stdout, stderr */
static void run_parts(const char *path, unsigned char *p, size_t n, long long *no, size_t *at, size_t *ns, size_t *ne)
{
	long long a = 0, b = 0, c = 0; /* die does not come back, which the compiler cannot know */
	int used = 0;
	unsigned char *nl = memchr(p, '\n', n < 128 ? n : 128);
	char head[129], num[128];
	if (nl) {
		memcpy(head, p, (size_t)(nl - p));
		head[nl - p] = 0;
	}
	if (!nl || sscanf(head, RUN_MAGIC " %lld %lld %lld%n", &a, &b, &c, &used) != 3 || head[used] || a < -1 || b < 0 ||
	    c < 0)
		die("the run cache's %s does not start as a result of this ctil's cache (\"" RUN_MAGIC
		    " N N N\"): remove it%s", path, "");
	*at = (size_t)(nl - p) + 1;
	if ((unsigned long long)(a < 0 ? 0 : a) + (unsigned long long)b + (unsigned long long)c != n - *at) {
		snprintf(num, sizeof num, "%llu bytes, where its first line promises %lld", (unsigned long long)n,
			 (a < 0 ? 0 : a) + b + c + (long long)*at);
		die("the run cache's %s is not whole (%s): remove it", path, num);
	}
	*no = a, *ns = (size_t)b, *ne = (size_t)c;
}

static void write_stream(int std_fd, FILE *f, const unsigned char *p, size_t n, const char *what, const char *path)
{
#ifdef CTIL_HAVE_FORK
	(void)std_fd;
	if (fwrite(p, 1, n, f) != n || fflush(f) != 0)
		die("cannot write %s as the run cache's %s has it", what, path);
#else
	HANDLE h;
	fflush(f);
	if (!n)
		return;
	h = (HANDLE)(intptr_t)_get_osfhandle(std_fd);
	if (h == INVALID_HANDLE_VALUE || write_all_handle(h, p, n) < 0)
		die("cannot write %s as the run cache's %s has it", what, path);
#endif
}

/* whether the cache still has the result NAME (the limit, or a hand, may have removed it since its list) */
static int result_there(const char *dir, const char *name)
{
	char *path = path_of(dir, name, ".run");
	FILE *f = fopen(path, "rb");
	free(path);
	if (!f)
		return 0;
	fclose(f);
	return 1;
}

static void put_le64(unsigned char *d, uint64_t v)
{
	int i;
	for (i = 0; i < 8; i++)
		d[i] = (unsigned char)((v >> (i * 8)) & 0xffu);
}

static uint64_t get_le64(const unsigned char *s)
{
	uint64_t v = 0;
	int i;
	for (i = 0; i < 8; i++)
		v |= (uint64_t)s[i] << (i * 8);
	return v;
}

static int file_size_path(const char *path, uint64_t *out_sz)
{
#ifdef CTIL_HAVE_FORK
	struct stat st;
	if (stat(path, &st) != 0 || !S_ISREG(st.st_mode))
		return -1;
	*out_sz = st.st_size > 0 ? (uint64_t)st.st_size : 0;
	return 0;
#else
	WIN32_FILE_ATTRIBUTE_DATA fad;
	if (!GetFileAttributesExA(path, GetFileExInfoStandard, &fad) ||
	    (fad.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY))
		return -1;
	*out_sz = ((uint64_t)fad.nFileSizeHigh << 32) | fad.nFileSizeLow;
	return 0;
#endif
}

/* Total packed size of the --emit output(s) without reading them into memory; -1 on stat error. */
static int emitted_packed_size(const char *out, uint64_t *out_sz)
{
	int nparts = (int)ctil_opt.emit_parts;
	int has_host_h = ctil_opt.emit_host_h != NULL;
	uint64_t sz = 0, total = 8;
	char pbuf[4096];
	int i;
	if (nparts <= 1 && !has_host_h)
		return file_size_path(out, out_sz);
	if (has_host_h) {
		if (file_size_path(ctil_opt.emit_host_h, &sz) != 0)
			return -1;
		total += 8 + sz;
	}
	if (nparts <= 1) {
		if (file_size_path(out, &sz) != 0)
			return -1;
		total += 8 + sz;
	} else {
		for (i = 0; i < nparts + 1; i++) {
			ctil_part_path(out, i - 1, pbuf, sizeof pbuf);
			if (file_size_path(pbuf, &sz) != 0)
				return -1;
			total += 8 + sz;
		}
	}
	*out_sz = total;
	return 0;
}

static int is_path_word(unsigned char c)
{
	return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' || c == '-';
}

/* whether P[I..I+RLEN-1] matches ROOT byte-for-byte at a path boundary */
static int match_root_at(const unsigned char *p, size_t n, size_t i, const char *root, size_t rlen)
{
	if (!root || !rlen || n - i < rlen)
		return 0;
	if (i > 0) {
		unsigned char prev = p[i - 1];
		if (is_path_word(prev) || prev == '/' || prev == '\\' || prev == '.')
			return 0;
	}
	if (memcmp(p + i, root, rlen) != 0)
		return 0;
	if (i + rlen < n) {
		unsigned char next = p[i + rlen];
		if (is_path_word(next))
			return 0;
		if (next == '.' && i + rlen + 1 < n && is_path_word(p[i + rlen + 1]))
			return 0;
	}
	return 1;
}

typedef struct {
	unsigned char *p;
	size_t len, cap;
} rc_buf;

static void rc_buf_put(rc_buf *b, const void *src, size_t m, const char *dir)
{
	if (!m)
		return;
	if (m > ((size_t)-1) - 1 - b->len)
		die("--cache %s: out of memory normalizing cache output%s", dir ? dir : "", "");
	if (b->len + m + 1 > b->cap) {
		size_t need = b->len + m + 1;
		size_t ncap = b->cap ? b->cap : 256;
		unsigned char *np;
		while (ncap < need) {
			if (ncap > ((size_t)-1) / 2) {
				ncap = need;
				break;
			}
			ncap *= 2;
		}
		np = realloc(b->p, ncap);
		if (!np)
			die("--cache %s: out of memory normalizing cache output%s", dir ? dir : "", "");
		b->p = np;
		b->cap = ncap;
	}
	memcpy(b->p + b->len, src, m);
	b->len += m;
	b->p[b->len] = 0;
}

/* Normalise build and source roots to <bin> and <src> (longer root first so nested build-in-src or src-in-bin
 * never partially mangles), escaping pre-existing literal <bin>, <src>, and <> with a <> prefix so round-tripping
 * is lossless for every byte sequence. */
static unsigned char *runcache_norm_bytes(const unsigned char *p, size_t n, size_t *out_len, int *used_bin,
					  int *used_src, const char *dir)
{
	const char *bin = ctil_bin_root(), *src = ctil_src_root();
	size_t blen = bin ? strlen(bin) : 0, slen = src ? strlen(src) : 0;
	const char *r1 = NULL, *r2 = NULL, *tok1 = NULL, *tok2 = NULL;
	size_t l1 = 0, l2 = 0;
	int *f1 = NULL, *f2 = NULL;
	rc_buf b = {NULL, 0, 0};
	size_t i = 0, lit = 0;
	if (blen && slen && slen > blen) {
		r1 = src, l1 = slen, tok1 = "<src>", f1 = used_src;
		r2 = bin, l2 = blen, tok2 = "<bin>", f2 = used_bin;
	} else {
		if (blen)
			r1 = bin, l1 = blen, tok1 = "<bin>", f1 = used_bin;
		if (slen) {
			if (!r1)
				r1 = src, l1 = slen, tok1 = "<src>", f1 = used_src;
			else
				r2 = src, l2 = slen, tok2 = "<src>", f2 = used_src;
		}
	}
	if (n == (size_t)-1)
		die("--cache %s: out of memory normalizing cache output%s", dir ? dir : "", "");
	b.cap = n + 1;
	b.p = malloc(b.cap);
	if (!b.p)
		die("--cache %s: out of memory normalizing cache output%s", dir ? dir : "", "");
	b.p[0] = 0;
	while (i < n) {
		unsigned char c = p[i];
		if (r1 && c == (unsigned char)r1[0] && match_root_at(p, n, i, r1, l1)) {
			rc_buf_put(&b, p + lit, i - lit, dir);
			rc_buf_put(&b, tok1, 5, dir);
			if (f1)
				*f1 = 1;
			i += l1;
			lit = i;
		} else if (r2 && c == (unsigned char)r2[0] && match_root_at(p, n, i, r2, l2)) {
			rc_buf_put(&b, p + lit, i - lit, dir);
			rc_buf_put(&b, tok2, 5, dir);
			if (f2)
				*f2 = 1;
			i += l2;
			lit = i;
		} else if (c == '<') {
			if (n - i >= 2 && p[i + 1] == '>') {
				rc_buf_put(&b, p + lit, i - lit, dir);
				rc_buf_put(&b, "<><>", 4, dir);
				i += 2;
				lit = i;
			} else if (n - i >= 5 && (!memcmp(p + i, "<bin>", 5) || !memcmp(p + i, "<src>", 5))) {
				rc_buf_put(&b, p + lit, i - lit, dir);
				rc_buf_put(&b, "<>", 2, dir);
				rc_buf_put(&b, p + i, 5, dir);
				i += 5;
				lit = i;
			} else {
				i++;
			}
		} else {
			i++;
		}
	}
	rc_buf_put(&b, p + lit, n - lit, dir);
	*out_len = b.len;
	return b.p;
}

/* Restore <bin> and <src> tokens to this tree's roots and unescape <><bin>, <><src>, <><>. */
static unsigned char *runcache_denorm_bytes(const unsigned char *p, size_t n, size_t *out_len, const char *dir)
{
	const char *bin = ctil_bin_root(), *src = ctil_src_root();
	size_t blen = bin ? strlen(bin) : 0, slen = src ? strlen(src) : 0;
	rc_buf b = {NULL, 0, 0};
	size_t i = 0, lit = 0;
	if (n == (size_t)-1)
		die("--cache %s: out of memory restoring cache output%s", dir ? dir : "", "");
	b.cap = n + 1;
	b.p = malloc(b.cap);
	if (!b.p)
		die("--cache %s: out of memory restoring cache output%s", dir ? dir : "", "");
	b.p[0] = 0;
	while (i < n) {
		const unsigned char *lt = memchr(p + i, '<', n - i);
		if (!lt)
			break;
		i = (size_t)(lt - p);
		if (n - i >= 4 && !memcmp(p + i, "<><>", 4)) {
			rc_buf_put(&b, p + lit, i - lit, dir);
			rc_buf_put(&b, "<>", 2, dir);
			i += 4;
			lit = i;
		} else if (n - i >= 7 && (!memcmp(p + i, "<><bin>", 7) || !memcmp(p + i, "<><src>", 7))) {
			rc_buf_put(&b, p + lit, i - lit, dir);
			rc_buf_put(&b, p + i + 2, 5, dir);
			i += 7;
			lit = i;
		} else if (blen && n - i >= 5 && !memcmp(p + i, "<bin>", 5)) {
			rc_buf_put(&b, p + lit, i - lit, dir);
			rc_buf_put(&b, bin, blen, dir);
			i += 5;
			lit = i;
		} else if (slen && n - i >= 5 && !memcmp(p + i, "<src>", 5)) {
			rc_buf_put(&b, p + lit, i - lit, dir);
			rc_buf_put(&b, src, slen, dir);
			i += 5;
			lit = i;
		} else {
			i++;
		}
	}
	rc_buf_put(&b, p + lit, n - lit, dir);
	*out_len = b.len;
	return b.p;
}

static unsigned char *pack_emitted(const char *out, size_t *out_len, int norm_emit, int *named_folder,
				   int *raw_named_folder, int *used_bin, int *used_src)
{
	int nparts = (int)ctil_opt.emit_parts;
	int has_host_h = ctil_opt.emit_host_h != NULL;
	int nfiles, i, base;
	unsigned char **bufs, *res, *w;
	size_t *lens, total = 8;
	char pbuf[4096];
	if (nparts <= 1 && !has_host_h) {
		size_t rlen = 0;
		unsigned char *raw = ctil_read_whole(out, &rlen);
		if (!raw)
			return NULL;
		if (!norm_emit) {
			if (names_a_folder(raw, rlen)) {
				if (named_folder)
					*named_folder = 1;
				if (raw_named_folder)
					*raw_named_folder = 1;
			}
			*out_len = rlen;
			return raw;
		}
		if (named_folder && names_a_folder(raw, rlen))
			*named_folder = 1;
		res = runcache_norm_bytes(raw, rlen, out_len, used_bin, used_src, rc.dir);
		free(raw);
		if (raw_named_folder && names_a_folder(res, *out_len))
			*raw_named_folder = 1;
		return res;
	}
	nfiles = (nparts > 1 ? nparts + 1 : 1) + (has_host_h ? 1 : 0);
	bufs = calloc((size_t)nfiles, sizeof *bufs);
	lens = calloc((size_t)nfiles, sizeof *lens);
	if (!bufs || !lens)
		die("--cache %s: no memory to pack %s", rc.dir, out);
	base = 0;
	if (has_host_h) {
		size_t rlen = 0;
		unsigned char *raw = ctil_read_whole(ctil_opt.emit_host_h, &rlen);
		if (!raw)
			die("--cache %s: cannot read %s back to keep it", rc.dir, ctil_opt.emit_host_h);
		if (!norm_emit) {
			if (names_a_folder(raw, rlen)) {
				if (named_folder)
					*named_folder = 1;
				if (raw_named_folder)
					*raw_named_folder = 1;
			}
			bufs[0] = raw;
			lens[0] = rlen;
		} else {
			if (named_folder && names_a_folder(raw, rlen))
				*named_folder = 1;
			bufs[0] = runcache_norm_bytes(raw, rlen, &lens[0], used_bin, used_src, rc.dir);
			free(raw);
			if (raw_named_folder && names_a_folder(bufs[0], lens[0]))
				*raw_named_folder = 1;
		}
		total += 8 + lens[0];
		base = 1;
	}
	if (nparts <= 1) {
		size_t rlen = 0;
		unsigned char *raw = ctil_read_whole(out, &rlen);
		if (!raw)
			die("--cache %s: cannot read %s back to keep it", rc.dir, out);
		if (!norm_emit) {
			if (names_a_folder(raw, rlen)) {
				if (named_folder)
					*named_folder = 1;
				if (raw_named_folder)
					*raw_named_folder = 1;
			}
			bufs[base] = raw;
			lens[base] = rlen;
		} else {
			if (named_folder && names_a_folder(raw, rlen))
				*named_folder = 1;
			bufs[base] = runcache_norm_bytes(raw, rlen, &lens[base], used_bin, used_src, rc.dir);
			free(raw);
			if (raw_named_folder && names_a_folder(bufs[base], lens[base]))
				*raw_named_folder = 1;
		}
		total += 8 + lens[base];
	} else {
		for (i = 0; i < nparts + 1; i++) {
			int part = i - 1;
			size_t rlen = 0;
			unsigned char *raw;
			ctil_part_path(out, part, pbuf, sizeof pbuf);
			raw = ctil_read_whole(pbuf, &rlen);
			if (!raw)
				die("--cache %s: cannot read %s back to keep it", rc.dir, pbuf);
			if (!norm_emit) {
				if (names_a_folder(raw, rlen)) {
					if (named_folder)
						*named_folder = 1;
					if (raw_named_folder)
						*raw_named_folder = 1;
				}
				bufs[base + i] = raw;
				lens[base + i] = rlen;
			} else {
				if (named_folder && names_a_folder(raw, rlen))
					*named_folder = 1;
				bufs[base + i] = runcache_norm_bytes(raw, rlen, &lens[base + i], used_bin, used_src, rc.dir);
				free(raw);
				if (raw_named_folder && names_a_folder(bufs[base + i], lens[base + i]))
					*raw_named_folder = 1;
			}
			total += 8 + lens[base + i];
		}
	}
	res = malloc(total);
	if (!res)
		die("--cache %s: no memory to pack %s", rc.dir, out);
	put_le64(res, (uint64_t)nfiles);
	w = res + 8;
	for (i = 0; i < nfiles; i++) {
		put_le64(w, (uint64_t)lens[i]);
		w += 8;
		if (lens[i])
			memcpy(w, bufs[i], lens[i]);
		w += lens[i];
		free(bufs[i]);
	}
	free(bufs);
	free(lens);
	*out_len = total;
	return res;
}

static void unpack_emitted(const char *out, const unsigned char *p, size_t n, const char *run_path, int norm_emit)
{
	int nparts = (int)ctil_opt.emit_parts;
	int has_host_h = ctil_opt.emit_host_h != NULL;
	if (nparts <= 1 && !has_host_h) {
		int wrc;
		if (!norm_emit) {
			wrc = ctil_write_if_changed(out, p, n);
		} else {
			size_t dlen = 0;
			unsigned char *dp = runcache_denorm_bytes(p, n, &dlen, run_path);
			wrc = ctil_write_if_changed(out, dp, dlen);
			free(dp);
		}
		if (wrc != 0)
			die("cannot write %s as the run cache's %s has it", out, run_path);
		return;
	}
	{
		int nfiles = (nparts > 1 ? nparts + 1 : 1) + (has_host_h ? 1 : 0), i;
		size_t off = 8;
		char pbuf[4096];
		if (n < 8 || get_le64(p) != (uint64_t)nfiles)
			die("the run cache's %s does not match --emit-parts/--emit-host-h: remove it%s", run_path, "");
		for (i = 0; i < nfiles; i++) {
			uint64_t flen;
			const char *dst;
			int wrc;
			if (off + 8 > n)
				die("the run cache's %s is truncated: remove it%s", run_path, "");
			flen = get_le64(p + off);
			off += 8;
			if (flen > (uint64_t)(n - off))
				die("the run cache's %s is truncated: remove it%s", run_path, "");
			if (has_host_h && i == 0) {
				dst = ctil_opt.emit_host_h;
			} else if (nparts <= 1) {
				dst = out;
			} else {
				ctil_part_path(out, i - (has_host_h ? 1 : 0) - 1, pbuf, sizeof pbuf);
				dst = pbuf;
			}
			if (!norm_emit) {
				wrc = ctil_write_if_changed(dst, p + off, (size_t)flen);
			} else {
				size_t dlen = 0;
				unsigned char *dp = runcache_denorm_bytes(p + off, (size_t)flen, &dlen, run_path);
				wrc = ctil_write_if_changed(dst, dp, dlen);
				free(dp);
			}
			if (wrc != 0)
				die("cannot write %s as the run cache's %s has it", dst, run_path);
			off += (size_t)flen;
		}
		if (off != n)
			die("the run cache's %s has trailing bytes: remove it%s", run_path, "");
	}
}

/* the kept result NAME, when the cache still has it, as this run's: 1, else 0 */
static int take_result(const char *dir, const char *name, const char *mode, const char *out, const char *inputs)
{
	char *path = path_of(dir, name, ".run");
	size_t n, at, ns, ne, dns = 0, dne = 0;
	long long no;
	unsigned char *p = ctil_read_whole(path, &n), *dout, *derr;
	if (!p) {
		free(path);
		return 0; /* removed since (the cache's limit, or by hand) */
	}
	run_parts(path, p, n, &no, &at, &ns, &ne);
	if ((no >= 0) != (out != NULL))
		die("the run cache's %s is not the result of a run of --%s: remove it", path, mode);
	if (out) {
		unpack_emitted(out, p + at, (size_t)no, path, mode_is_text_emit(mode));
		at += (size_t)no;
	}
	dout = runcache_denorm_bytes(p + at, ns, &dns, dir);
	derr = runcache_denorm_bytes(p + at + ns, ne, &dne, dir);
	write_stream(1, stdout, dout, dns, "stdout", path);
	write_stream(2, stderr, derr, dne, "stderr", path);
	free(dout);
	free(derr);
	touch(path);
	touch(inputs);
	say("ctil: the run cache had this run: %s%s\n", path, "");
	free(p);
	free(path);
	return 1;
}

/* Over the limit, the cache loses the results and the inputs' lists touched longest ago; on every kept run
 * (including --cache-max 0), stale rename-staging *.run.tmp and *.inputs.tmp files older than one hour are
 * also removed. Another run may remove the same files at once: one that is gone is gone.
 *
 * A file counts what it takes on the disk, its blocks, not its size: a result is C text, which a file system
 * that compresses (ZFS, btrfs, NTFS) keeps in a fraction of it (ZFS's zstd: an eighth), and a sparse file's
 * holes take nothing. One written less than FRESH_SECONDS ago counts its size: such a file system gives a
 * file's blocks once they reach the disk (ZFS: at its next transaction group, seconds after the write), and
 * until then says it takes next to none. */
#define FRESH_SECONDS 60

typedef struct {
	char *name;
	unsigned long long size;
	uint64_t at;
} kept_file;

static int kept_cmp(const void *a, const void *b)
{
	const kept_file *x = a, *y = b;
	if (x->at != y->at)
		return x->at < y->at ? -1 : 1;
	return strcmp(x->name, y->name);
}

static int ends_with(const char *s, const char *end)
{
	size_t n = strlen(s), m = strlen(end);
	return n >= m && !strcmp(s + n - m, end);
}

static int is_staging_tmp(const char *s)
{
	return ends_with(s, ".run.tmp") || ends_with(s, ".inputs.tmp");
}

/* a name the cache gave: 64 hex digits, then .run, .inputs or a rename-staging .<pid>.(run|inputs).tmp */
static int cache_name(const char *s)
{
	int i;
	for (i = 0; i < 64; i++)
		if (!((s[i] >= '0' && s[i] <= '9') || (s[i] >= 'a' && s[i] <= 'f')))
			return 0;
	return !strcmp(s + 64, ".run") || !strcmp(s + 64, ".inputs") || (s[64] == '.' && is_staging_tmp(s + 64));
}

static void sweep_push(const char *dir, kept_file **vp, long *np, long *cap, char *path, unsigned long long sz,
		       uint64_t at, unsigned long long *total)
{
	if (*np == *cap) {
		long ncap = *cap ? 2 * *cap : 256;
		kept_file *w = realloc(*vp, (size_t)ncap * sizeof *w);
		if (!w)
			die("--cache %s: no memory to list the folder%s", dir, "");
		*vp = w;
		*cap = ncap;
	}
	(*vp)[*np].name = path, (*vp)[*np].size = sz, (*vp)[*np].at = at;
	*total += sz;
	(*np)++;
}

/* -> 1 when the result MINE went too (the limit is under its own size).
 * When max_mib <= 0, only stale rename-staging *.tmp files are pruned. */
static int sweep(const char *dir, long max_mib, const char *mine)
{
	kept_file *v = NULL;
	long n = 0, cap = 0, i;
	unsigned long long total = 0, max = max_mib > 0 ? ((unsigned long long)max_mib << 20) : 0;
	int gone = 0;
#ifdef CTIL_HAVE_FORK
	DIR *d = opendir(dir);
	struct dirent *e;
	time_t now = time(NULL);
	if (!d)
		die("--cache %s: cannot list the folder (%s)", dir, strerror(errno));
	while ((e = readdir(d))) {
		struct stat st;
		char *path;
		long ns;
		int is_tmp;
		if (!cache_name(e->d_name))
			continue;
		is_tmp = is_staging_tmp(e->d_name);
		if (max_mib <= 0 && !is_tmp)
			continue;
		path = path_of(dir, e->d_name, "");
		if (stat(path, &st) != 0 || !S_ISREG(st.st_mode)) {
			free(path);
			continue;
		}
		if (is_tmp) {
			if (now - st.st_mtime >= RUNCACHE_STALE_TMP_SEC)
				unlink(path);
			free(path);
			continue;
		}
#ifdef __APPLE__
		ns = st.st_mtimespec.tv_nsec;
#else
		ns = st.st_mtim.tv_nsec;
#endif
		/* st_blocks: in 512 bytes on Linux, the BSDs and macOS */
		sweep_push(dir, &v, &n, &cap, path,
			   now - st.st_mtime < FRESH_SECONDS ? (unsigned long long)st.st_size
							      : (unsigned long long)st.st_blocks * 512ULL,
			   (uint64_t)st.st_mtime * 1000000000ULL + (uint64_t)ns, &total);
	}
	closedir(d);
#else
	char *pat = path_of(dir, "*", "");
	WIN32_FIND_DATAA fd;
	HANDLE h = FindFirstFileA(pat, &fd);
	FILETIME now_ft;
	uint64_t now_100ns;
	free(pat);
	if (h == INVALID_HANDLE_VALUE) {
		if (GetLastError() != ERROR_FILE_NOT_FOUND)
			die("--cache %s: cannot list the folder%s", dir, "");
	} else {
		GetSystemTimeAsFileTime(&now_ft);
		now_100ns = ((uint64_t)now_ft.dwHighDateTime << 32) | now_ft.dwLowDateTime;
		do {
			char *path;
			uint64_t at;
			unsigned long long sz;
			int is_tmp;
			if ((fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) || !cache_name(fd.cFileName))
				continue;
			is_tmp = is_staging_tmp(fd.cFileName);
			if (max_mib <= 0 && !is_tmp)
				continue;
			path = path_of(dir, fd.cFileName, "");
			at = ((uint64_t)fd.ftLastWriteTime.dwHighDateTime << 32) | fd.ftLastWriteTime.dwLowDateTime;
			sz = ((unsigned long long)fd.nFileSizeHigh << 32) | fd.nFileSizeLow;
			if (is_tmp) {
				if (now_100ns > at &&
				    (now_100ns - at) >= (uint64_t)RUNCACHE_STALE_TMP_SEC * 10000000ULL)
					_unlink(path);
				free(path);
				continue;
			}
			if (now_100ns > at && now_100ns - at >= FRESH_SECONDS * 10000000ULL) {
				/* what it takes on the disk, compressed or sparse */
				DWORD hi = 0, lo = GetCompressedFileSizeA(path, &hi);
				if (lo == INVALID_FILE_SIZE && GetLastError() != NO_ERROR) {
					free(path); /* gone since the listing */
					continue;
				}
				sz = ((unsigned long long)hi << 32) | lo;
			}
			sweep_push(dir, &v, &n, &cap, path, sz, at, &total);
		} while (FindNextFileA(h, &fd));
		FindClose(h);
	}
#endif
	if (max_mib <= 0) {
		free(v);
		return 0;
	}
	qsort(v, (size_t)n, sizeof *v, kept_cmp);
	for (i = 0; i < n; i++) {
		if (total > max) {
			unlink_file(v[i].name);
			total -= v[i].size;
			if (!strcmp(v[i].name, mine))
				gone = 1;
		}
		free(v[i].name);
	}
	free(v);
	return gone;
}

/* ---- a run that goes on: its streams copied, its end ---- */

#ifdef CTIL_HAVE_FORK
/* the copy: what comes down each pipe goes to the stream ctil was started with and to a file,
 * up to stream_cap bytes combined; past stream_cap, both capture files are truncated at once and dropped
 * while every byte keeps going to the caller's streams. */
static void tee_run(int in_out, int in_err, int file_out, int file_err, uint64_t stream_cap, uint64_t initial_bytes,
		    int initial_capped)
{
	struct pollfd fds[2];
	int to[2], file[2], open_n = 2, bad = 0, orig_bad = 0, capped = initial_capped, k;
	uint64_t captured = initial_bytes;
	char buf[65536];
	signal(SIGPIPE, SIG_IGN); /* a reader that left takes no more; the file still does */
#ifdef SIGXFSZ
	signal(SIGXFSZ, SIG_IGN); /* get EFBIG so caller stdout/stderr vs cache scratch stay distinct */
#endif
	fds[0].fd = in_out, fds[1].fd = in_err;
	to[0] = 1, to[1] = 2;
	file[0] = file_out, file[1] = file_err;
	fds[0].events = fds[1].events = POLLIN;
	if (capped) {
		truncate_fd_zero(file[0]);
		truncate_fd_zero(file[1]);
		close(file[0]);
		close(file[1]);
		file[0] = file[1] = -1;
	}
	while (open_n) {
		if (poll(fds, 2, -1) < 0) {
			if (errno == EINTR)
				continue;
			_exit(3);
		}
		for (k = 0; k < 2; k++) {
			ssize_t got;
			if (fds[k].fd < 0 || !(fds[k].revents & (POLLIN | POLLHUP | POLLERR)))
				continue;
			got = read(fds[k].fd, buf, sizeof buf);
			if (got < 0 && errno == EINTR)
				continue;
			if (got <= 0) {
				close(fds[k].fd);
				fds[k].fd = -1; /* poll skips it */
				open_n--;
				continue;
			}
			if (to[k] >= 0 && write_all_fd(to[k], buf, (size_t)got) < 0) {
				if (errno != EPIPE)
					orig_bad |= (1 << k);
				to[k] = -1;
			}
			if (!capped) {
				if ((uint64_t)got > stream_cap || captured > stream_cap - (uint64_t)got) {
					capped = 1;
					truncate_fd_zero(file[0]);
					truncate_fd_zero(file[1]);
					close(file[0]);
					close(file[1]);
					file[0] = file[1] = -1;
				} else if (write_all_fd(file[k], buf, (size_t)got) < 0) {
					bad = 1;
				} else {
					captured += (uint64_t)got;
				}
			}
		}
	}
	if (file[0] >= 0 && close(file[0]) != 0)
		bad = 1;
	if (file[1] >= 0 && close(file[1]) != 0)
		bad = 1;
	if (orig_bad & 1)
		_exit(TEE_EXIT_OUT_ERR);
	if (orig_bad & 2)
		_exit(TEE_EXIT_ERR_ERR);
	_exit(capped ? TEE_EXIT_CAPPED : (bad ? 4 : 0));
}
#else
static DWORD WINAPI tee_thread(LPVOID arg)
{
	tee_arg *t = arg;
	char buf[65536];
	for (;;) {
		DWORD got = 0;
		if (!ReadFile(t->in_h, buf, sizeof buf, &got, NULL) || got == 0)
			break;
		if (t->orig_h != INVALID_HANDLE_VALUE && write_all_handle(t->orig_h, buf, got) < 0) {
			DWORD err = GetLastError();
			if (err != ERROR_BROKEN_PIPE && err != ERROR_NO_DATA)
				t->orig_bad = 1;
			t->orig_h = INVALID_HANDLE_VALUE;
		}
		EnterCriticalSection(t->cs);
		if (!*t->capped) {
			if ((uint64_t)got > t->cap || *t->bytes > t->cap - (uint64_t)got) {
				*t->capped = 1;
				truncate_fd_zero(rc.stdout_fd);
				truncate_fd_zero(rc.stderr_fd);
			} else if (write_all_fd(t->file_fd, buf, got) < 0) {
				t->bad = 1;
			} else {
				*t->bytes += (uint64_t)got;
			}
		}
		LeaveCriticalSection(t->cs);
	}
	CloseHandle(t->in_h);
	return 0;
}
#endif

/* the streams back as ctil was started with them, and the copy at its end:
 * 0 when it copied all, 1 when the stream capture cap was exceeded,
 * -2/-3 when writing the caller's stdout/stderr failed (!= EPIPE), -1 on capture error */
static int streams_back(void)
{
#ifdef CTIL_HAVE_FORK
	int st = 0;
	if (rc.tee <= 0)
		return 0;
	fflush(stdout);
	fflush(stderr);
	dup2(rc.out_fd, 1);
	dup2(rc.err_fd, 2);
	while (waitpid(rc.tee, &st, 0) < 0)
		if (errno != EINTR) {
			st = -1;
			break;
		}
	rc.tee = 0;
	if (!WIFEXITED(st))
		return -1;
	if (WEXITSTATUS(st) == 0)
		return 0;
	if (WEXITSTATUS(st) == TEE_EXIT_CAPPED)
		return 1;
	if (WEXITSTATUS(st) == TEE_EXIT_OUT_ERR)
		return -2;
	if (WEXITSTATUS(st) == TEE_EXIT_ERR_ERR)
		return -3;
	return -1;
#else
	int res;
	if (!rc.tee_on)
		return 0;
	fflush(stdout);
	fflush(stderr);
	_dup2(rc.out_fd, 1);
	_dup2(rc.err_fd, 2);
	WaitForMultipleObjects(2, rc.tee_th, TRUE, INFINITE);
	CloseHandle(rc.tee_th[0]);
	CloseHandle(rc.tee_th[1]);
	DeleteCriticalSection(&rc.tee_cs);
	rc.tee_on = 0;
	if (rc.tee_out.orig_bad)
		res = -2;
	else if (rc.tee_err.orig_bad)
		res = -3;
	else if (rc.tee_capped)
		res = 1;
	else if (rc.tee_out.bad || rc.tee_err.bad)
		res = -1;
	else
		res = 0;
	return res;
#endif
}

static void close_notes_fd(void)
{
	if (rc.notes_fd >= 0) {
		close_fd(rc.notes_fd);
		rc.notes_fd = -1;
	}
}

static void close_saved_fds(void)
{
	if (rc.out_fd >= 0) {
		close_fd(rc.out_fd);
		rc.out_fd = -1;
	}
	if (rc.err_fd >= 0) {
		close_fd(rc.err_fd);
		rc.err_fd = -1;
	}
}

static void drop_tmp(void)
{
	close_notes_fd();
	if (rc.stdout_fd >= 0) {
		close_fd(rc.stdout_fd);
		rc.stdout_fd = -1;
	}
	if (rc.stderr_fd >= 0) {
		close_fd(rc.stderr_fd);
		rc.stderr_fd = -1;
	}
	free(rc.notes_path);
	rc.notes_path = NULL;
	free(rc.stdout_path);
	rc.stdout_path = NULL;
	free(rc.stderr_path);
	rc.stderr_path = NULL;
}

/* any way out of a run that was not kept (an error, exit): the streams whole, nothing left behind */
static void at_exit(void)
{
	if (!rc.on || ctil_pid() != rc.owner)
		return;
	streams_back();
	close_saved_fds();
	drop_tmp();
	rc.on = 0;
}

void runcache_abort(void) { at_exit(); }

static int open_tmp(const char *path, int append)
{
#ifdef CTIL_HAVE_FORK
	int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC | (append ? O_APPEND : 0), 0666);
#else
	int fd = _open(path, _O_WRONLY | _O_CREAT | _O_TRUNC | _O_BINARY | (append ? _O_APPEND : 0), _S_IREAD | _S_IWRITE);
#endif
	if (fd < 0)
		die("--cache %s: cannot write %s", rc.dir, path);
	return fd;
}

/* Open an OS-reclaimed scratch file for capture (stdout, stderr, notes).
 * POSIX: O_RDWR | O_CREAT | O_EXCL, unlinked immediately so the kernel reclaims blocks on any exit or SIGKILL.
 * Win32: FILE_ATTRIBUTE_TEMPORARY | FILE_FLAG_DELETE_ON_CLOSE with FILE_SHARE_DELETE so Windows deletes it on
 *        last handle close (including TerminateProcess) while workers can still attach to notes_path. */
static int open_scratch(const char *dir, const char *key_hex, const char *ext, int append, char **path_out)
{
#ifdef CTIL_HAVE_FORK
	int seq, fd = -1;
	char *path = NULL;
	for (seq = 0; seq < 64; seq++) {
		char tag[96];
		if (seq == 0)
			snprintf(tag, sizeof tag, ".%ld%s.tmp", ctil_pid(), ext);
		else
			snprintf(tag, sizeof tag, ".%ld.%d%s.tmp", ctil_pid(), seq, ext);
		path = path_of(dir, key_hex, tag);
		fd = open(path, O_RDWR | O_CREAT | O_EXCL | (append ? O_APPEND : 0), 0666);
		if (fd >= 0) {
			unlink(path);
			*path_out = path;
			return fd;
		}
		if (errno != EEXIST)
			die("--cache %s: cannot write %s", dir, path);
		free(path);
	}
	path = tmp_of(dir, key_hex, ext);
	die("--cache %s: cannot create scratch file %s", dir, path);
	return -1;
#else
	int seq;
	char *path = NULL;
	for (seq = 0; seq < 64; seq++) {
		char tag[96];
		HANDLE h;
		int fd;
		DWORD err;
		if (seq == 0)
			snprintf(tag, sizeof tag, ".%ld%s.tmp", ctil_pid(), ext);
		else
			snprintf(tag, sizeof tag, ".%ld.%d%s.tmp", ctil_pid(), seq, ext);
		path = path_of(dir, key_hex, tag);
		h = CreateFileA(path, GENERIC_READ | GENERIC_WRITE,
				FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, CREATE_NEW,
				FILE_ATTRIBUTE_TEMPORARY | FILE_FLAG_DELETE_ON_CLOSE, NULL);
		if (h != INVALID_HANDLE_VALUE) {
			fd = _open_osfhandle((intptr_t)h, _O_RDWR | _O_BINARY | (append ? _O_APPEND : 0));
			if (fd < 0) {
				CloseHandle(h);
				die("--cache %s: cannot write %s", dir, path);
			}
			*path_out = path;
			return fd;
		}
		err = GetLastError();
		if (err != ERROR_FILE_EXISTS && err != ERROR_ALREADY_EXISTS && err != ERROR_ACCESS_DENIED)
			die("--cache %s: cannot write %s", dir, path);
		free(path);
	}
	path = tmp_of(dir, key_hex, ext);
	die("--cache %s: cannot create scratch file %s", dir, path);
	return -1;
#endif
}

/* Start OS-reclaimed scratch capture and stream teeing for a run (shared by runcache_take and mux). */
static void start_capture(const char *dir, long max_mib, const char *shared_notes, size_t shared_notes_n,
			  const char *shared_out, size_t shared_out_n, const char *shared_err, size_t shared_err_n)
{
	uint64_t initial_stream = 0;
#ifdef CTIL_HAVE_FORK
	int pout[2], perr[2];
#else
	HANDLE h_out_r = NULL, h_out_w = NULL, h_err_r = NULL, h_err_w = NULL;
	int wout, werr;
#endif
	rc.stream_cap = cap_bytes(RUNCACHE_STREAM_MAX_MIB, max_mib);
	rc.notes_cap = cap_bytes(RUNCACHE_NOTES_MAX_MIB, max_mib);
	noted_clear();
	rc.notes_bytes = 0;
	rc.notes_checked = 0;
	rc.notes_capped = 0;
	rc.stream_capped = 0;
	rc.notes_fd = -1;
	rc.stdout_fd = -1;
	rc.stderr_fd = -1;
	rc.out_fd = -1;
	rc.err_fd = -1;

	rc.notes_fd = open_scratch(dir, rc.key_hex, ".notes", 1, &rc.notes_path);
	if (shared_notes_n > 0) {
		if ((uint64_t)shared_notes_n > rc.notes_cap) {
			rc.notes_capped = 1;
		} else {
			if (write_all_fd(rc.notes_fd, shared_notes, shared_notes_n) < 0)
				die("--cache %s: cannot write %s", dir, rc.notes_path);
			rc.notes_bytes = (uint64_t)shared_notes_n;
			rc.notes_checked = rc.notes_bytes;
		}
	}
	rc.stdout_fd = open_scratch(dir, rc.key_hex, ".stdout", 0, &rc.stdout_path);
	rc.stderr_fd = open_scratch(dir, rc.key_hex, ".stderr", 0, &rc.stderr_path);
	if (shared_out_n > 0 || shared_err_n > 0) {
		if ((uint64_t)shared_out_n > rc.stream_cap ||
		    (uint64_t)shared_err_n > rc.stream_cap - (uint64_t)shared_out_n) {
			rc.stream_capped = 1;
		} else {
			if (shared_out_n > 0 && write_all_fd(rc.stdout_fd, shared_out, shared_out_n) < 0)
				die("--cache %s: cannot write %s", dir, rc.stdout_path);
			if (shared_err_n > 0 && write_all_fd(rc.stderr_fd, shared_err, shared_err_n) < 0)
				die("--cache %s: cannot write %s", dir, rc.stderr_path);
			initial_stream = (uint64_t)shared_out_n + (uint64_t)shared_err_n;
		}
	}
	fflush(stdout);
	fflush(stderr);
#ifdef CTIL_HAVE_FORK
	rc.out_fd = dup(1);
	rc.err_fd = dup(2);
	if (rc.out_fd < 0 || rc.err_fd < 0 || pipe(pout) != 0 || pipe(perr) != 0)
		die("--cache %s: no pipes for the copy of the streams (%s)", dir, strerror(errno));
	rc.tee = fork();
	if (rc.tee < 0)
		die("--cache %s: no process for the copy of the streams (%s)", dir, strerror(errno));
	if (rc.tee == 0) {
		close(pout[1]);
		close(perr[1]);
		close(rc.notes_fd);
		close(rc.out_fd);
		close(rc.err_fd);
		tee_run(pout[0], perr[0], rc.stdout_fd, rc.stderr_fd, rc.stream_cap, initial_stream, rc.stream_capped);
	}
	close(pout[0]);
	close(perr[0]);
	dup2(pout[1], 1);
	dup2(perr[1], 2);
	close(pout[1]);
	close(perr[1]);
#else
	rc.out_fd = _dup(1);
	rc.err_fd = _dup(2);
	if (rc.out_fd < 0 || rc.err_fd < 0 || !CreatePipe(&h_out_r, &h_out_w, NULL, 65536) ||
	    !CreatePipe(&h_err_r, &h_err_w, NULL, 65536))
		die("--cache %s: no pipes for the copy of the streams%s", dir, "");
	wout = _open_osfhandle((intptr_t)h_out_w, _O_WRONLY | _O_TEXT);
	werr = _open_osfhandle((intptr_t)h_err_w, _O_WRONLY | _O_TEXT);
	if (wout < 0 || werr < 0)
		die("--cache %s: no pipes for the copy of the streams%s", dir, "");
	_dup2(wout, 1);
	_dup2(werr, 2);
	_close(wout);
	_close(werr);
	InitializeCriticalSection(&rc.tee_cs);
	rc.tee_bytes = initial_stream;
	rc.tee_capped = rc.stream_capped;
	rc.tee_out.in_h = h_out_r;
	rc.tee_out.orig_h = (HANDLE)(intptr_t)_get_osfhandle(rc.out_fd);
	rc.tee_out.file_fd = rc.stdout_fd;
	rc.tee_out.bad = 0;
	rc.tee_out.orig_bad = 0;
	rc.tee_out.cs = &rc.tee_cs;
	rc.tee_out.bytes = &rc.tee_bytes;
	rc.tee_out.cap = rc.stream_cap;
	rc.tee_out.capped = &rc.tee_capped;
	rc.tee_err.in_h = h_err_r;
	rc.tee_err.orig_h = (HANDLE)(intptr_t)_get_osfhandle(rc.err_fd);
	rc.tee_err.file_fd = rc.stderr_fd;
	rc.tee_err.bad = 0;
	rc.tee_err.orig_bad = 0;
	rc.tee_err.cs = &rc.tee_cs;
	rc.tee_err.bytes = &rc.tee_bytes;
	rc.tee_err.cap = rc.stream_cap;
	rc.tee_err.capped = &rc.tee_capped;
	rc.tee_th[0] = CreateThread(NULL, 0, tee_thread, &rc.tee_out, 0, NULL);
	rc.tee_th[1] = CreateThread(NULL, 0, tee_thread, &rc.tee_err, 0, NULL);
	if (!rc.tee_th[0] || !rc.tee_th[1]) {
		_dup2(rc.out_fd, 1);
		_dup2(rc.err_fd, 2);
		if (rc.tee_th[0]) {
			WaitForSingleObject(rc.tee_th[0], INFINITE);
			CloseHandle(rc.tee_th[0]);
			rc.tee_th[0] = NULL;
		} else {
			CloseHandle(h_out_r);
		}
		if (rc.tee_th[1]) {
			WaitForSingleObject(rc.tee_th[1], INFINITE);
			CloseHandle(rc.tee_th[1]);
			rc.tee_th[1] = NULL;
		} else {
			CloseHandle(h_err_r);
		}
		DeleteCriticalSection(&rc.tee_cs);
		die("--cache %s: no thread for the copy of the streams%s", dir, "");
	}
	rc.tee_on = 1;
#endif
	rc.owner = ctil_pid();
	rc.on = 1;
	atexit(at_exit);
}

int runcache_take(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
		  const char *prefix, int nfiles, char **files)
{
	ctil_sha256 s, paths, raw_paths;
	unsigned char self[32];
	char *inputs, *text, *p, *end;
	size_t n;
	int i;
#ifdef CTIL_HAVE_FORK
	DIR *d = opendir(dir);
	if (!d)
		die("--cache %s: cannot list the folder (%s)", dir, strerror(errno));
	closedir(d);
#else
	DWORD attr = GetFileAttributesA(dir);
	if (attr == INVALID_FILE_ATTRIBUTES || !(attr & FILE_ATTRIBUTE_DIRECTORY))
		die("--cache %s: cannot list the folder (%s)", dir,
		    attr == INVALID_FILE_ATTRIBUTES ? "no such folder" : "not a folder");
#endif
	rc.t0 = ctil_now_us();
	if (!ctil_self_digest(self))
		die("--cache %s: ctil cannot read its own binary (/proc/self/exe, nor %s): no key for this run", dir,
		    ctil_argv0 ? ctil_argv0 : "a path it was started by");
	ctil_sha_init(&s);
	add_bytes(&s, RUN_MAGIC, sizeof RUN_MAGIC);
	add_bytes(&s, self, sizeof self);
	add_bytes(&s, mode, strlen(mode));
	add_bytes(&s, resolutes, strlen(resolutes));
	add_bytes(&s, prefix, strlen(prefix));
	/* the options a run's output may show, with their last values (main.c's key_option: --gc-stats, --gc-stress,
	 * --independent, --indep-debug, --plan-debug and any option added later); --workers is none, the output is the
	 * same with any count. The --set values are keyed by the Lisp's reads of them (%SETTING: ctil_note_setting) */
	add_bytes(&s, ctil_opt.keyed ? ctil_opt.keyed : "", ctil_opt.keyed ? strlen(ctil_opt.keyed) : 0);
	if (out && ctil_opt.emit_parts > 1) {
		char sh[4096];
		const char *base = sh;
		size_t j;
		ctil_part_path(out, -1, sh, sizeof sh);
		for (j = 0; sh[j]; j++)
			if (sh[j] == '/' || sh[j] == '\\')
				base = sh + j + 1;
		add_bytes(&s, base, strlen(base));
	}
	rc.loaded = s;
	ctil_sha_init(&paths);
	ctil_sha_init(&raw_paths);
	rc.files = malloc((size_t)nfiles * sizeof *rc.files);
	if (!rc.files)
		die("--cache %s: no memory for the list of the files ctil was started with%s", dir, "");
	for (i = 0; i < nfiles; i++) {
		char cbuf[CTIL_LISP_PATH_MAX];
		const char *cp;
		unsigned char *bytes = ctil_read_whole(files[i], &n);
		if (!bytes && ctil_cache_verify) {
			say("ctil: --cache-verify: cannot read %s: nothing to verify\n", files[i], "");
			exit(3);
		}
		if (!bytes)
			return 0; /* the load says what it cannot read: a run that fails, not kept */
		add_file(&s, files[i], bytes, n);
		cp = ctil_canon_file_path(files[i], cbuf, sizeof cbuf);
		add_bytes(&paths, cp, strlen(cp));
		add_bytes(&raw_paths, files[i], strlen(files[i]));
		rc.files[i] = files[i];
		free(bytes);
	}
	rc.nfiles = nfiles;
	ctil_sha_end(&s, rc.key);
	ctil_sha_hex(rc.key, rc.key_hex);
	ctil_sha_end(&paths, self);
	ctil_sha_hex(self, rc.paths_hex);
	ctil_sha_end(&raw_paths, self);
	ctil_sha_hex(self, rc.raw_paths_hex);
	rc.dir = dir, rc.out = out, rc.emit_text = mode_is_text_emit(mode), rc.max_mib = max_mib;

	/* a kept run of this key whose every other input reads now as it read then */
	inputs = path_of(dir, rc.key_hex, ".inputs");
	text = (char *)ctil_read_whole(inputs, &n);
	if (text) {
		const size_t magic = strlen(INPUTS_MAGIC);
		if (n < magic || memcmp(text, INPUTS_MAGIC, magic))
			die("the run cache's %s does not start as a list of this ctil's cache (\"ctil runs 1\"): remove it%s",
			    inputs, "");
		for (p = text + magic, end = text + n; p < end;) {
			char *stop, name[65], state[65];
			note *v = NULL;
			long k, count = 0;
			int same = 1;
			if (end - p < 4 + 64 + 1 || memcmp(p, "run ", 4) || p[4 + 64] != '\n')
				die("the run cache's %s holds a line that is none of a list's (\"run\" and a result's name): "
				    "remove it%s", inputs, "");
			memcpy(name, p + 4, 64);
			name[64] = 0;
			p += 4 + 64 + 1;
			for (stop = p; stop < end && (stop + 4 > end || memcmp(stop, "end\n", 4));) {
				char *nl = memchr(stop, '\n', (size_t)(end - stop));
				stop = nl ? nl + 1 : end;
			}
			if (ctil_cache_verify && !rc.verify_name[0]) { /* the lines, before notes_of cuts them */
				free(rc.verify_notes);
				rc.verify_notes = malloc((size_t)(stop - p) + 1);
				if (!rc.verify_notes)
					die("--cache %s: no memory for the list of %s", dir, name);
				memcpy(rc.verify_notes, p, (size_t)(stop - p));
				rc.verify_notes[stop - p] = 0;
			}
			if (stop >= end || (count = notes_of(p, stop, &v)) < 0)
				die("the run cache's %s holds a run's inputs that do not end, or a line that is none of "
				    "\"kind TAB state TAB name\": remove it%s", inputs, "");
			for (k = 0; k < count && same; k++) {
				if (!strcmp(v[k].kind, "cmd"))
					continue; /* how the run was started: no input */
				state_now(v[k].kind, v[k].name, state);
				same = !strcmp(state, v[k].state);
			}
			free(v);
			if (same && ctil_cache_verify && !rc.verify_name[0] && result_there(dir, name))
				memcpy(rc.verify_name, name, 65); /* the result this run is held to */
			else if (same && !ctil_cache_verify && take_result(dir, name, mode, out, inputs))
				return 1;
			p = stop + 4;
		}
		free(text);
	}
	free(inputs);
	if (ctil_cache_verify && !rc.verify_name[0]) {
		say("ctil: --cache-verify: %s keeps no run of these inputs that reads as it read then: "
		    "nothing to verify%s\n", dir, "");
		exit(3);
	}

	/* none: this run goes on, noted and copied */
	start_capture(dir, max_mib, NULL, 0, NULL, 0, NULL, 0);
	return 0;
}

static void unkept(const char *why, const char *a)
{
	if (ctil_cache_verify) { /* the kept run was kept: this one would not be */
		char text[1200];
		snprintf(text, sizeof text, why, a);
		close_saved_fds();
		drop_tmp();
		rc.on = 0;
		die("--cache-verify: the run cache keeps %s for these inputs, and this run would not be kept: %s",
		    rc.verify_name, text);
	}
	say("ctil: this run is not kept in the run cache: ", "", "");
	say(why, a, "");
	say("\n", "", "");
	close_saved_fds();
	drop_tmp();
	rc.on = 0;
}

/* how this run was started, as the lines that end its run in the key's list (F): its time, the searches it took
 * from their cache, the folder and each argument. None when ctil has no command line, or an argument or the
 * folder holds a newline: a line could not say it */
static void cmd_lines(FILE *f)
{
	char cwd[CTIL_LISP_PATH_MAX];
	int i;
#ifdef CTIL_HAVE_FORK
	if (!getcwd(cwd, sizeof cwd))
#else
	if (!_getcwd(cwd, (int)sizeof cwd))
#endif
		return;
	if (!rc.cmd_argv || strchr(cwd, '\n'))
		return;
	for (i = 0; i < rc.cmd_argc; i++)
		if (strchr(rc.cmd_argv[i], '\n'))
			return;
	fprintf(f, "cmd\tus\t%llu\ncmd\tsearch\t%ld\ncmd\tcwd\t%s\n", (unsigned long long)(ctil_now_us() - rc.t0),
		rc.searches, cwd);
	for (i = 0; i < rc.cmd_argc; i++)
		fprintf(f, "cmd\targ\t%s\n", rc.cmd_argv[i]);
}

/* the first line of A that B has not (each a text of whole lines; a "cmd" line of either is none), into OUT with
 * its tabs as spaces: 1, else 0 */
static int line_not_in(const char *a, const char *b, char *out, size_t cap)
{
	size_t nb = strlen(b);
	while (*a) {
		const char *nl = strchr(a, '\n'), *q = b;
		size_t m = nl ? (size_t)(nl - a) + 1 : strlen(a);
		int found = !strncmp(a, "cmd\t", 4);
		while (!found && q && (size_t)(q - b) + m <= nb) {
			found = !memcmp(q, a, m);
			q = strchr(q, '\n');
			q = q ? q + 1 : NULL;
		}
		if (!found && m > 1) {
			snprintf(out, cap, "%.*s", (int)(nl ? m - 1 : m), a);
			for (; *out; out++)
				if (*out == '\t')
					*out = ' ';
			return 1;
		}
		a += m;
	}
	return 0;
}

/* V's N notes (sorted) as the key's list has them: each kind and name once */
static char *notes_text(const note *v, long n)
{
	size_t len = 1;
	long i;
	char *t, *p;
	for (i = 0; i < n; i++)
		len += strlen(v[i].kind) + strlen(v[i].state) + strlen(v[i].name) + 3;
	p = t = malloc(len);
	if (!t)
		die("--cache %s: no memory for the notes of %s", rc.dir, rc.notes_path);
	*p = 0;
	for (i = 0; i < n; i++)
		if (!i || strcmp(v[i].kind, v[i - 1].kind) || strcmp(v[i].name, v[i - 1].name))
			p += sprintf(p, "%s\t%s\t%s\n", v[i].kind, v[i].state, v[i].name);
	return t;
}

/* --cache-verify: the first input of the kept run's list (LIST) that reads another way now than the list says, into
 * OUT: 1, else 0. The run began when each read as the list says (runcache_take): one that reads otherwise now
 * changed while the run ran */
static int input_moved(const char *list, char *out, size_t cap)
{
	const char *p = list;
	while (*p) {
		const char *nl = strchr(p, '\n'), *e = nl ? nl : p + strlen(p), *t1 = memchr(p, '\t', (size_t)(e - p)),
			   *t2 = t1 ? memchr(t1 + 1, '\t', (size_t)(e - t1 - 1)) : NULL;
		if (t2 && strncmp(p, "cmd\t", 4)) {
			char kind[64], state[65], name[CTIL_LISP_PATH_MAX];
			if ((size_t)(t1 - p) < sizeof kind && (size_t)(t2 - t1 - 1) < sizeof state &&
			    (size_t)(e - t2 - 1) < sizeof name) {
				memcpy(kind, p, (size_t)(t1 - p));
				kind[t1 - p] = 0;
				memcpy(state, t1 + 1, (size_t)(t2 - t1 - 1));
				state[t2 - t1 - 1] = 0;
				memcpy(name, t2 + 1, (size_t)(e - t2 - 1));
				name[e - t2 - 1] = 0;
				{
					char now[65];
					state_now(kind, name, now);
					if (strcmp(now, state)) {
						snprintf(out, cap, "%s %s", kind, name);
						return 1;
					}
				}
			}
		}
		p = nl ? nl + 1 : e;
	}
	return 0;
}

/* --cache-verify: this run (its result NAME: EMITTED, NO bytes of the file, SOUT, NS of stdout; V, N what it
 * read besides) held to the kept result rc.verify_name. An input of the kept run that changed while this run ran
 * (another tree's checkout) leaves nothing to verify (exit 3). The same: said on stderr. Another: an error that names
 * the kept result and this run's bytes (<kept>.differs), or an input one read and the other did not */
static void verify_end(const char *name, const unsigned char *emitted, size_t no, const unsigned char *sout,
		       size_t ns, const note *v, long n)
{
	char *kept = path_of(rc.dir, rc.verify_name, ".run"), line[600], what[700];
	size_t nk, at, ks, ke;
	long long ko;
	unsigned char *k = ctil_read_whole(kept, &nk);
	close_saved_fds();
	drop_tmp();
	rc.on = 0;
	if (!k) {
		say("ctil: --cache-verify: %s went while this run ran: nothing to verify\n", kept, "");
		exit(3);
	}
	run_parts(kept, k, nk, &ko, &at, &ks, &ke);
	if (rc.verify_notes && input_moved(rc.verify_notes, line, sizeof line)) {
		say("ctil: --cache-verify: %s reads another way than when this run began: it changed while the run ran, "
		    "nothing to verify%s\n", line, "");
		exit(3);
	}
	if ((ko >= 0) != (rc.out != NULL) || (ko >= 0 && ((size_t)ko != no || memcmp(k + at, emitted, no))) ||
	    ks != ns || memcmp(k + at + (ko < 0 ? 0 : (size_t)ko), sout, ns)) {
		char *mine = path_of(rc.dir, rc.verify_name, ".differs");
		FILE *f = fopen(mine, "wb");
		if (f) {
			if (emitted)
				fwrite(emitted, 1, no, f);
			fwrite(sout, 1, ns, f);
			fclose(f);
		}
		die("--cache-verify: this run gave other bytes than the run cache keeps for its inputs: %s has the "
		    "kept result, %s this run's (the emitted file, then stdout); an input of the run is not in its key",
		    kept, mine);
	}
	if (strcmp(name, rc.verify_name)) {
		char *mine = notes_text(v, n);
		const char *theirs = rc.verify_notes ? rc.verify_notes : "";
		if (line_not_in(theirs, mine, line, sizeof line))
			snprintf(what, sizeof what, "the kept run read \"%s\", this run did not", line);
		else if (line_not_in(mine, theirs, line, sizeof line))
			snprintf(what, sizeof what, "this run read \"%s\", the kept run did not", line);
		else
			snprintf(what, sizeof what, "the paths of the files ctil was started with");
		die("--cache-verify: this run gave the bytes of %s but read other inputs: %s; what a run reads must "
		    "follow from its key", kept, what);
	}
	say("ctil: --cache-verify: this run gave the bytes the run cache keeps: %s\n", kept, "");
	free(k);
	free(kept);
}

void runcache_keep(void)
{
	unsigned char now[32], *emitted = NULL, *sout = NULL, *serr = NULL, *old;
	char *text, *result, *tmp, *inputs, name[65], head[160];
	size_t ntext, no = 0, ns, ne, nold;
	ctil_sha256 s;
	note *v = NULL;
	long count, k, j, searches = 0;
	int fd, copied;
	if (!rc.on || ctil_pid() != rc.owner)
		return;
	copied = streams_back();
	if (copied == -2 || copied == -3) {
		close_saved_fds();
		drop_tmp();
		rc.on = 0;
		die("cannot write %s%s", copied == -2 ? "stdout" : "stderr", "");
	}
	if (copied > 0 || rc.stream_capped) {
		char lim[64];
		snprintf(lim, sizeof lim, "%llu", (unsigned long long)(rc.stream_cap >> 20));
		unkept("its stdout and stderr exceeded the %s MiB capture limit", lim);
		return;
	}
	if (copied < 0) {
		unkept("the copy of its streams did not end well (%s)", rc.stdout_path);
		return;
	}
	{
		uint64_t nsz = 0, osz = 0, esz = 0;
		if (rc.notes_capped || (fd_size(rc.notes_fd, &nsz) == 0 && nsz > rc.notes_cap)) {
			char lim[64];
			snprintf(lim, sizeof lim, "%llu", (unsigned long long)(rc.notes_cap >> 20));
			unkept("its recorded inputs exceeded the %s MiB notes limit", lim);
			return;
		}
		if (fd_size(rc.stdout_fd, &osz) == 0 && fd_size(rc.stderr_fd, &esz) == 0 &&
		    (osz > rc.stream_cap || esz > rc.stream_cap - osz)) {
			char lim[64];
			snprintf(lim, sizeof lim, "%llu", (unsigned long long)(rc.stream_cap >> 20));
			unkept("its stdout and stderr exceeded the %s MiB capture limit", lim);
			return;
		}
	}
	ctil_sha_end(&rc.loaded, now);
	if (memcmp(now, rc.key, 32)) {
		if (ctil_cache_verify) { /* another tree's checkout, say: no fault of the kept run's */
			close_saved_fds();
			drop_tmp();
			rc.on = 0;
			say("ctil: --cache-verify: a file ctil was started with changed while it ran: nothing to verify%s%s\n",
			    "", "");
			exit(3);
		}
		unkept("a file ctil was started with changed while it ran, or was loaded another number of times%s", "");
		return;
	}
	if (!ctil_cache_verify && rc.out && rc.max_mib > 0) {
		uint64_t esize = 0, max_bytes = (uint64_t)rc.max_mib << 20;
		if (emitted_packed_size(rc.out, &esize) == 0 && esize > max_bytes) {
			char lim[64];
			snprintf(lim, sizeof lim, "%ld", rc.max_mib);
			unkept("its result alone is over --cache-max %s MiB", lim);
			return;
		}
	}
	{
		int emit_named = 0, emit_raw_named = 0, used_bin = 0, used_src = 0, named, raw_named;
		unsigned char *raw_out, *raw_err;
		size_t rns = 0, rne = 0;
		if (rc.out && !(emitted = pack_emitted(rc.out, &no, rc.emit_text, &emit_named, &emit_raw_named,
						       &used_bin, &used_src)))
			die("--cache %s: cannot read %s back to keep it", rc.dir, rc.out);
		raw_out = read_whole_fd(rc.stdout_fd, &rns);
		raw_err = read_whole_fd(rc.stderr_fd, &rne);
		if (!raw_out || !raw_err)
			die("--cache %s: cannot read the copy of the streams (%s)", rc.dir, rc.stdout_path);
		named = emit_named || names_a_folder(raw_out, rns) || names_a_folder(raw_err, rne);
		sout = runcache_norm_bytes(raw_out, rns, &ns, &used_bin, &used_src, rc.dir);
		serr = runcache_norm_bytes(raw_err, rne, &ne, &used_bin, &used_src, rc.dir);
		free(raw_out);
		free(raw_err);
		raw_named = emit_raw_named || names_a_folder(sout, ns) || names_a_folder(serr, ne);
		text = (char *)read_whole_fd(rc.notes_fd, &ntext);
		if (!text)
			die("--cache %s: cannot read %s", rc.dir, rc.notes_path);
		if (named || raw_named || used_bin || used_src) {
			static const char pline[] = "paths\t%s\tthe paths of the files ctil was started with\n";
			static const char rline[] =
				"rawpaths\t%s\tthe unnormalised paths of the files ctil was started with\n";
			char *more = realloc(text, ntext + sizeof pline + sizeof rline + 192);
			if (!more)
				die("--cache %s: no memory for the notes of %s", rc.dir, rc.notes_path);
			text = more;
			if (named)
				ntext += (size_t)sprintf(text + ntext, pline, rc.paths_hex);
			if (raw_named)
				ntext += (size_t)sprintf(text + ntext, rline, rc.raw_paths_hex);
			if (used_bin)
				ntext += (size_t)sprintf(text + ntext, "root\tthere\tbin\n");
			if (used_src)
				ntext += (size_t)sprintf(text + ntext, "root\tthere\tsrc\n");
		}
	}
	count = notes_of(text, text + ntext, &v);
	if (count < 0)
		die("--cache %s: %s holds a line that is no note", rc.dir, rc.notes_path);
	for (k = j = 0; k < count; k++) /* the searches taken from their cache: counted, no input */
		if (!strcmp(v[k].kind, "search"))
			searches++;
		else
			v[j++] = v[k];
	count = j;
	rc.searches = searches;
	qsort(v, (size_t)count, sizeof *v, note_cmp);
	ctil_sha_init(&s);
	add_bytes(&s, rc.key, sizeof rc.key);
	for (k = 0; k < count; k++) {
		if (!strcmp(v[k].kind, "wrote")) {
			unkept("its Lisp opened %s for writing, which a run taken from the cache would not write", v[k].name);
			return;
		}
		if (!strcmp(v[k].kind, "unkept")) {
			unkept("%s", v[k].name);
			return;
		}
		if (k && !strcmp(v[k].kind, v[k - 1].kind) && !strcmp(v[k].name, v[k - 1].name)) {
			if (strcmp(v[k].state, v[k - 1].state)) {
				unkept("%s read two ways in the one run", v[k].name);
				return;
			}
			continue; /* read again, the same */
		}
		add_bytes(&s, v[k].kind, strlen(v[k].kind));
		add_bytes(&s, v[k].state, strlen(v[k].state));
		add_bytes(&s, v[k].name, strlen(v[k].name));
	}
	ctil_sha_end(&s, now);
	ctil_sha_hex(now, name);
	if (ctil_cache_verify) {
		verify_end(name, emitted, no, sout, ns, v, count);
		free(emitted);
		free(sout);
		free(serr);
		free(v);
		free(text);
		return;
	}

	result = path_of(rc.dir, name, ".run");
	old = ctil_read_whole(result, &nold);
	if (old) {
		/* another run with the same inputs got here first: the same bytes, or one of the two is wrong */
		size_t at, os, oe;
		long long oo;
		run_parts(result, old, nold, &oo, &at, &os, &oe);
		if ((oo >= 0) != (rc.out != NULL) || (oo >= 0 && ((size_t)oo != no || memcmp(old + at, emitted, no))) ||
		    os != ns || memcmp(old + at + (oo < 0 ? 0 : (size_t)oo), sout, ns)) {
			char *mine = path_of(rc.dir, name, ".differs");
			FILE *f = fopen(mine, "wb");
			if (f) {
				if (emitted)
					fwrite(emitted, 1, no, f);
				fwrite(sout, 1, ns, f);
				fclose(f);
			}
			close_saved_fds();
			drop_tmp();
			rc.on = 0;
			die("two runs with the same inputs gave different results: the run cache's %s has one, %s holds "
			    "this run's (the emitted file, then stdout); ctil's result must follow from its inputs alone",
			    result, mine);
		}
		free(old);
	} else {
		size_t head_len;
		snprintf(head, sizeof head, RUN_MAGIC " %lld %llu %llu\n", rc.out ? (long long)no : -1LL,
			 (unsigned long long)ns, (unsigned long long)ne);
		head_len = strlen(head);
		if (rc.max_mib > 0 &&
		    (uint64_t)head_len + (uint64_t)no + (uint64_t)ns + (uint64_t)ne > ((uint64_t)rc.max_mib << 20)) {
			char lim[64];
			snprintf(lim, sizeof lim, "%ld", rc.max_mib);
			free(emitted);
			free(sout);
			free(serr);
			free(v);
			free(text);
			free(result);
			unkept("its result alone is over --cache-max %s MiB", lim);
			return;
		}
		tmp = tmp_of(rc.dir, name, ".run");
		fd = open_tmp(tmp, 0);
		if (write_all_fd(fd, head, head_len) < 0 || (emitted && write_all_fd(fd, emitted, no) < 0) ||
		    write_all_fd(fd, sout, ns) < 0 || write_all_fd(fd, serr, ne) < 0 || close_fd(fd) != 0 ||
		    replace_file(tmp, result) != 0) {
			unlink_file(tmp);
			die("--cache %s: cannot write %s", rc.dir, result);
		}
		free(tmp);
	}
	free(emitted);
	free(sout);
	free(serr);

	/* the key's list: the runs it had, without this result's older line, then this run */
	inputs = path_of(rc.dir, rc.key_hex, ".inputs");
	tmp = tmp_of(rc.dir, rc.key_hex, ".inputs");
	{
		char *lock_path = path_of(rc.dir, rc.key_hex, ".lock");
		inputs_lock_t lk = lock_inputs(lock_path);
		size_t nin;
		char *had = (char *)ctil_read_whole(inputs, &nin), *p, *end;
		FILE *f = fopen(tmp, "wb");
		const size_t magic = strlen(INPUTS_MAGIC);
		int werr;
		free(lock_path);
		if (!f) {
			free(had);
			unlock_inputs(lk);
			die("--cache %s: cannot write %s", rc.dir, tmp);
		}
		fputs(INPUTS_MAGIC, f);
		if (had && nin >= magic && !memcmp(had, INPUTS_MAGIC, magic))
			for (p = had + magic, end = had + nin; p < end;) {
				char *stop = p;
				while (stop < end && (stop + 4 > end || memcmp(stop, "end\n", 4) || (stop > p && stop[-1] != '\n'))) {
					char *nl = memchr(stop, '\n', (size_t)(end - stop));
					stop = nl ? nl + 1 : end;
				}
				if (stop >= end)
					break; /* a list cut short keeps the runs that are whole */
				stop += 4;
				if (!((size_t)(stop - p) > 4 + 64 && !memcmp(p, "run ", 4) && !memcmp(p + 4, name, 64)))
					fwrite(p, 1, (size_t)(stop - p), f);
				p = stop;
			}
		free(had);
		fprintf(f, "run %s\n", name);
		for (k = 0; k < count; k++)
			if (!k || strcmp(v[k].kind, v[k - 1].kind) || strcmp(v[k].name, v[k - 1].name))
				fprintf(f, "%s\t%s\t%s\n", v[k].kind, v[k].state, v[k].name);
		cmd_lines(f);
		fputs("end\n", f);
		werr = ferror(f);
		if (fclose(f) != 0 || werr || replace_file(tmp, inputs) != 0) {
			unlink_file(tmp);
			unlock_inputs(lk);
			die("--cache %s: cannot write %s", rc.dir, inputs);
		}
		unlock_inputs(lk);
	}
	free(tmp);
	free(v);
	free(text);
	drop_tmp();
	if (sweep(rc.dir, rc.max_mib, result)) {
		char lim[64];
		snprintf(lim, sizeof lim, "%ld", rc.max_mib);
		say("ctil: this run is not kept in the run cache: %s alone is over --cache-max %s MiB\n", result, lim);
	} else
		say("ctil: this run is kept in the run cache: %s\n", result, "");
	close_saved_fds();
	rc.on = 0;
	free(result);
	free(inputs);
}

/* ---- multiplexer cache helpers (mux.c) ---- */

static void check_cache_dir(const char *dir)
{
#ifdef CTIL_HAVE_FORK
	DIR *d = opendir(dir);
	if (!d)
		die("--cache %s: cannot list the folder (%s)", dir, strerror(errno));
	closedir(d);
#else
	DWORD attr = GetFileAttributesA(dir);
	if (attr == INVALID_FILE_ATTRIBUTES || !(attr & FILE_ATTRIBUTE_DIRECTORY))
		die("--cache %s: cannot list the folder (%s)", dir,
		    attr == INVALID_FILE_ATTRIBUTES ? "no such folder" : "not a folder");
#endif
}

static void mux_init_key_header(ctil_sha256 *s, const char *dir, const char *mode, const char *out,
				const char *resolutes, const char *prefix)
{
	unsigned char self[32];
	if (!ctil_self_digest(self))
		die("--cache %s: ctil cannot read its own binary (/proc/self/exe, nor %s): no key for this run", dir,
		    ctil_argv0 ? ctil_argv0 : "a path it was started by");
	ctil_sha_init(s);
	add_bytes(s, RUN_MAGIC, sizeof RUN_MAGIC);
	add_bytes(s, self, sizeof self);
	add_bytes(s, mode, strlen(mode));
	add_bytes(s, resolutes, strlen(resolutes));
	add_bytes(s, prefix, strlen(prefix));
	add_bytes(s, ctil_opt.keyed ? ctil_opt.keyed : "", ctil_opt.keyed ? strlen(ctil_opt.keyed) : 0);
	if (out && ctil_opt.emit_parts > 1) {
		char sh[4096];
		const char *base = sh;
		size_t j;
		ctil_part_path(out, -1, sh, sizeof sh);
		for (j = 0; sh[j]; j++)
			if (sh[j] == '/' || sh[j] == '\\')
				base = sh + j + 1;
		add_bytes(s, base, strlen(base));
	}
}

/* Non-mutating run cache probe for a mux job, using preloaded shared_bytes to avoid re-reading shared files.
 * Returns 1 on hit (unpacks emitted file(s) and returns captured stdout/stderr), 0 on miss. */
int runcache_mux_try_take(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
			  const char *prefix, int nshared, char **shared_files, unsigned char **shared_bytes,
			  size_t *shared_lens, int njob, char **job_files, char **cap_out, size_t *cap_out_n,
			  char **cap_err, size_t *cap_err_n)
{
	ctil_sha256 s, paths, raw_paths;
	unsigned char key[32], phex_d[32], rhex_d[32];
	char key_hex[65], saved_paths_hex[65], saved_raw_paths_hex[65];
	char *inputs, *text, *p, *end;
	size_t n;
	int i, hit = 0;
	(void)max_mib;
	*cap_out = NULL, *cap_out_n = 0;
	*cap_err = NULL, *cap_err_n = 0;
	check_cache_dir(dir);
	mux_init_key_header(&s, dir, mode, out, resolutes, prefix);
	ctil_sha_init(&paths);
	ctil_sha_init(&raw_paths);
	for (i = 0; i < nshared; i++) {
		char cbuf[CTIL_LISP_PATH_MAX];
		const char *cp;
		if (!shared_bytes[i])
			return 0;
		add_file(&s, shared_files[i], shared_bytes[i], shared_lens[i]);
		cp = ctil_canon_file_path(shared_files[i], cbuf, sizeof cbuf);
		add_bytes(&paths, cp, strlen(cp));
		add_bytes(&raw_paths, shared_files[i], strlen(shared_files[i]));
	}
	for (i = 0; i < njob; i++) {
		char cbuf[CTIL_LISP_PATH_MAX];
		const char *cp;
		unsigned char *bytes = ctil_read_whole(job_files[i], &n);
		if (!bytes)
			return 0;
		add_file(&s, job_files[i], bytes, n);
		cp = ctil_canon_file_path(job_files[i], cbuf, sizeof cbuf);
		add_bytes(&paths, cp, strlen(cp));
		add_bytes(&raw_paths, job_files[i], strlen(job_files[i]));
		free(bytes);
	}
	ctil_sha_end(&s, key);
	ctil_sha_hex(key, key_hex);
	ctil_sha_end(&paths, phex_d);
	ctil_sha_end(&raw_paths, rhex_d);
	memcpy(saved_paths_hex, rc.paths_hex, sizeof saved_paths_hex);
	memcpy(saved_raw_paths_hex, rc.raw_paths_hex, sizeof saved_raw_paths_hex);
	ctil_sha_hex(phex_d, rc.paths_hex);
	ctil_sha_hex(rhex_d, rc.raw_paths_hex);

	inputs = path_of(dir, key_hex, ".inputs");
	text = (char *)ctil_read_whole(inputs, &n);
	if (text) {
		const size_t magic = strlen(INPUTS_MAGIC);
		if (n < magic || memcmp(text, INPUTS_MAGIC, magic))
			die("the run cache's %s does not start as a list of this ctil's cache (\"ctil runs 1\"): remove it%s",
			    inputs, "");
		for (p = text + magic, end = text + n; p < end && !hit;) {
			char *stop, name[65], state[65];
			note *v = NULL;
			long k, count = 0;
			int same = 1;
			if (end - p < 4 + 64 + 1 || memcmp(p, "run ", 4) || p[4 + 64] != '\n')
				die("the run cache's %s holds a line that is none of a list's (\"run\" and a result's name): "
				    "remove it%s", inputs, "");
			memcpy(name, p + 4, 64);
			name[64] = 0;
			p += 4 + 64 + 1;
			for (stop = p; stop < end && (stop + 4 > end || memcmp(stop, "end\n", 4));) {
				char *nl = memchr(stop, '\n', (size_t)(end - stop));
				stop = nl ? nl + 1 : end;
			}
			if (stop >= end || (count = notes_of(p, stop, &v)) < 0)
				die("the run cache's %s holds a run's inputs that do not end, or a line that is none of "
				    "\"kind TAB state TAB name\": remove it%s", inputs, "");
			for (k = 0; k < count && same; k++) {
				if (!strcmp(v[k].kind, "cmd"))
					continue;
				state_now(v[k].kind, v[k].name, state);
				same = !strcmp(state, v[k].state);
			}
			free(v);
			if (same) {
				char *rpath = path_of(dir, name, ".run");
				size_t rn, at, ns, ne;
				long long no;
				unsigned char *rp = ctil_read_whole(rpath, &rn);
				if (rp) {
					char msg[4096];
					int mn;
					run_parts(rpath, rp, rn, &no, &at, &ns, &ne);
					if ((no >= 0) != (out != NULL))
						die("the run cache's %s is not the result of a run of --%s: remove it",
						    rpath, mode);
					if (out) {
						unpack_emitted(out, rp + at, (size_t)no, rpath, mode_is_text_emit(mode));
						at += (size_t)no;
					}
					{
						size_t dns = 0, dne = 0;
						unsigned char *dout = runcache_denorm_bytes(rp + at, ns, &dns, dir);
						unsigned char *derr = runcache_denorm_bytes(rp + at + ns, ne, &dne, dir);
						if (dns) {
							*cap_out = (char *)dout;
							*cap_out_n = dns;
						} else {
							free(dout);
						}
						mn = snprintf(msg, sizeof msg, "ctil: the run cache had this run: %s\n", rpath);
						if (mn < 0)
							mn = 0;
						if ((size_t)mn >= sizeof msg)
							mn = (int)sizeof msg - 1;
						*cap_err = malloc(dne + (size_t)mn + 1);
						if (*cap_err) {
							if (dne)
								memcpy(*cap_err, derr, dne);
							memcpy(*cap_err + dne, msg, (size_t)mn);
							(*cap_err)[dne + (size_t)mn] = 0;
							*cap_err_n = dne + (size_t)mn;
						}
						free(derr);
					}
					touch(rpath);
					touch(inputs);
					free(rp);
					hit = 1;
				}
				free(rpath);
			}
			p = stop + 4;
		}
		free(text);
	}
	free(inputs);
	memcpy(rc.paths_hex, saved_paths_hex, sizeof rc.paths_hex);
	memcpy(rc.raw_paths_hex, saved_raw_paths_hex, sizeof rc.raw_paths_hex);
	return hit;
}

/* Activate run cache recording in a forked mux child after shared files have already been loaded. */
void runcache_mux_begin_child(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
			      const char *prefix, int nshared, char **shared_files, unsigned char **shared_bytes,
			      size_t *shared_lens, int njob, char **job_files, int cmd_argc, char **cmd_argv,
			      const char *shared_out, size_t shared_out_n, const char *shared_err, size_t shared_err_n)
{
	ctil_sha256 s, paths, raw_paths;
	unsigned char phex_d[32], rhex_d[32];
	size_t n;
	int i;
	check_cache_dir(dir);
	runcache_command(cmd_argc, cmd_argv);
	rc.t0 = ctil_now_us();
	mux_init_key_header(&s, dir, mode, out, resolutes, prefix);
	rc.loaded = s;
	ctil_sha_init(&paths);
	ctil_sha_init(&raw_paths);
	rc.nfiles = nshared + njob;
	rc.files = malloc((size_t)(rc.nfiles ? rc.nfiles : 1) * sizeof *rc.files);
	if (!rc.files)
		die("--cache %s: no memory for the list of the files ctil was started with%s", dir, "");
	for (i = 0; i < nshared; i++) {
		char cbuf[CTIL_LISP_PATH_MAX];
		const char *cp;
		if (!shared_bytes[i]) {
			if (ctil_cache_verify) {
				say("ctil: --cache-verify: cannot read %s: nothing to verify\n", shared_files[i], "");
				exit(3);
			}
			return;
		}
		add_file(&s, shared_files[i], shared_bytes[i], shared_lens[i]);
		if (mux_loaded_n == 0)
			add_file(&rc.loaded, shared_files[i], shared_bytes[i], shared_lens[i]);
		cp = ctil_canon_file_path(shared_files[i], cbuf, sizeof cbuf);
		add_bytes(&paths, cp, strlen(cp));
		add_bytes(&raw_paths, shared_files[i], strlen(shared_files[i]));
		rc.files[i] = shared_files[i];
	}
	for (n = 0; n < mux_loaded_n; n++)
		add_file(&rc.loaded, mux_loaded[n].path, mux_loaded[n].bytes, mux_loaded[n].n);
	for (i = 0; i < njob; i++) {
		char cbuf[CTIL_LISP_PATH_MAX];
		const char *cp;
		unsigned char *bytes = ctil_read_whole(job_files[i], &n);
		if (!bytes) {
			if (ctil_cache_verify) {
				say("ctil: --cache-verify: cannot read %s: nothing to verify\n", job_files[i], "");
				exit(3);
			}
			return;
		}
		add_file(&s, job_files[i], bytes, n);
		cp = ctil_canon_file_path(job_files[i], cbuf, sizeof cbuf);
		add_bytes(&paths, cp, strlen(cp));
		add_bytes(&raw_paths, job_files[i], strlen(job_files[i]));
		rc.files[nshared + i] = job_files[i];
		free(bytes);
	}
	ctil_sha_end(&s, rc.key);
	ctil_sha_hex(rc.key, rc.key_hex);
	ctil_sha_end(&paths, phex_d);
	ctil_sha_hex(phex_d, rc.paths_hex);
	ctil_sha_end(&raw_paths, rhex_d);
	ctil_sha_hex(rhex_d, rc.raw_paths_hex);
	rc.dir = dir, rc.out = out, rc.emit_text = mode_is_text_emit(mode), rc.max_mib = max_mib;
	rc.verify_name[0] = 0;
	free(rc.verify_notes);
	rc.verify_notes = NULL;

	if (ctil_cache_verify) {
		char *inputs = path_of(dir, rc.key_hex, ".inputs");
		char *text = (char *)ctil_read_whole(inputs, &n), *p, *end;
		if (text) {
			const size_t magic = strlen(INPUTS_MAGIC);
			if (n < magic || memcmp(text, INPUTS_MAGIC, magic))
				die("the run cache's %s does not start as a list of this ctil's cache (\"ctil runs 1\"): remove it%s",
				    inputs, "");
			for (p = text + magic, end = text + n; p < end;) {
				char *stop, name[65], state[65];
				note *v = NULL;
				long k, count = 0;
				int same = 1;
				if (end - p < 4 + 64 + 1 || memcmp(p, "run ", 4) || p[4 + 64] != '\n')
					die("the run cache's %s holds a line that is none of a list's (\"run\" and a result's name): "
					    "remove it%s", inputs, "");
				memcpy(name, p + 4, 64);
				name[64] = 0;
				p += 4 + 64 + 1;
				for (stop = p; stop < end && (stop + 4 > end || memcmp(stop, "end\n", 4));) {
					char *nl = memchr(stop, '\n', (size_t)(end - stop));
					stop = nl ? nl + 1 : end;
				}
				if (!rc.verify_name[0]) {
					free(rc.verify_notes);
					rc.verify_notes = malloc((size_t)(stop - p) + 1);
					if (!rc.verify_notes)
						die("--cache %s: no memory for the list of %s", dir, name);
					memcpy(rc.verify_notes, p, (size_t)(stop - p));
					rc.verify_notes[stop - p] = 0;
				}
				if (stop >= end || (count = notes_of(p, stop, &v)) < 0)
					die("the run cache's %s holds a run's inputs that do not end, or a line that is none of "
					    "\"kind TAB state TAB name\": remove it%s", inputs, "");
				for (k = 0; k < count && same; k++) {
					if (!strcmp(v[k].kind, "cmd"))
						continue;
					state_now(v[k].kind, v[k].name, state);
					same = !strcmp(state, v[k].state);
				}
				free(v);
				if (same && !rc.verify_name[0] && result_there(dir, name))
					memcpy(rc.verify_name, name, 65);
				p = stop + 4;
			}
			free(text);
		}
		free(inputs);
		if (!rc.verify_name[0]) {
			say("ctil: --cache-verify: %s keeps no run of these inputs that reads as it read then: "
			    "nothing to verify%s\n", dir, "");
			exit(3);
		}
	}

	start_capture(dir, max_mib, mux_notes_buf, mux_notes_len, shared_out, shared_out_n, shared_err, shared_err_n);
}

#endif
