/* lv2.c - the lv2 resolute's core: the PS3's own operating system as a kit's host, by LV2's syscalls alone.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * What the console cannot give is refused, said once by name, and answers as "not there", as dos.c does.
 *
 * The program's folder (argv[0]'s: /dev_hdd0/game/<id>/USRDIR for one installed) holds what is the user's:
 *   xspe.txt      options, for the XMB passes none: each line one option, its value after the first blank
 *                 ("--scale 2"), or a file's name; a line that starts with # is a comment. The options that LV2
 *                 gives come after them
 *   xspe.start.txt   the phases about to start, through entry to the machine (no TTY or clock needed)
 *   xspe.log      the run's text, line by line as it is said, each with the seconds since the start before it; the run
 *                 before is xspe.old.log. Its last line is "exit status N", or "starts PATH" where another program
 *                 came in its place: a log without either is of a program that LV2 ended (an exception of the CPU)
 *   fs/           the guest's files (saves), unless --fs-root names another folder
 *
 * A folder can have more programs than EBOOT.BIN, which is the one that the system starts: a menu, bar.self, and the
 * programs that it starts. Each has options and a log of its own name (kit.gba: kit.gba.txt, kit.gba.log). When one that
 * the menu started ends, the menu is started again, but where the system asked for the end. L3 and R3 held for a second
 * end it. Such a program is a plain signed one, not a store's (NPDRM) as EBOOT.BIN is: a console of 4.92 starts the
 * first from a running program and not the second, so nobody comes back to EBOOT.BIN (tests/lv2/spawn.c).
 *
 * Guest memory is one area of CTIL_MEM_WINDOW bytes of addresses. LV2 has no pages that come when touched, so only
 * the parts that the build names have memory behind them: CTIL_LV2_PARTS, a list of { offset, MiB }. An access
 * anywhere else in the window ends the run with its offset (mem_watch).
 */
#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include "ctilrt.h"
#include "lv2.h"
#include "lv2sc.h"
#include "lv2prx.h"
#include "lv2core.h"
#include "concodes.h"
#include "prof.h"
#include "standstill.h"
#include "lv2parts.h" /* CTIL_LV2_PARTS, the build's (cmake/lv2plat.cmake) */

uint8_t *CTIL_N(mem);
uint8_t *CTIL_N(wmem);
uint64_t CTIL_N(wmem_mask) = UINT64_MAX;
#ifndef CTIL_HAVE_HOST_VAR_STOP_SIGNAL
volatile int32_t lv2_stop;
#endif

#define SELF_BYTES 512u  /* the program's folder */
#define PATH_BYTES 1024u /* a path LV2 takes, its 0 included (CELL_FS_MAX_FS_PATH_LENGTH) */

static char self_dir[SELF_BYTES];

/* the program is one that the folder's menu starts */
int32_t lv2_second;

/* ---- LV2's files: the calls the rest is made of. Each answers 0 or more, or LV2's error, negative ---- */

/* CellFsStat (src/sys/ps3/lv2/fs.lisp, cell-fs-stat): 52 bytes, its 64-bit words on 4 */
struct __attribute__((packed, aligned(4))) lv2_stat {
	uint32_t mode;
	int32_t uid, gid;
	int64_t atime, mtime, ctime;
	uint64_t size, blksize;
};
#define S_FMT 0170000u
#define S_DIR 0040000u

/* ---- conhost.h's files over LV2's ---- */

static uint32_t fs_said; /* LV2's own number behind the last code of fs_error, for log_open */

/* LV2's error as host_fs_*'s code */
static int32_t fs_error(int64_t r)
{
	fs_said = (uint32_t)r;
	switch ((uint32_t)r) {
	case LV2_ENOENT: return CON_FS_ENOENT;
	case LV2_EEXIST: return CON_FS_EEXIST;
	case LV2_EISDIR: return CON_FS_EISDIR;
	case LV2_EBADF: return CON_FS_EBADF;
	case LV2_ENFILE:
	case LV2_EMFILE: return CON_FS_EMFILE;
	case LV2_EINVAL: return CON_FS_EINVAL;
	case LV2_ENOTDIR: return CON_FS_ENOTDIR;
	case LV2_ENOTEMPTY: return CON_FS_ENOTEMPTY;
	}
	return CON_FS_EIO;
}

/* the error of LV2's that stands for the code QUIET, 0 for none */
static uint32_t quiet_error(int32_t quiet)
{
	return quiet == CON_FS_ENOENT ? LV2_ENOENT : quiet == CON_FS_EEXIST ? LV2_EEXIST : 0;
}

static int64_t fs_answer(int64_t r) { return r < 0 ? fs_error(r) : r; }

static int64_t gfs_open(const char *path, uint32_t flags)
{
	int32_t fd = -1;
	/* that a file is not there is for the caller to say */
	int64_t r = LV2_CALL(LV2_ENOENT, path, sys_fs_open, lv2_ptr(path), flags, lv2_ptr(&fd),
			     flags & CON_O_CREATE ? 0666 : 0, 0, 0);
	if (r)
		return fs_error(r);
	/* a new file is everybody's to read (the FTP server's): the mode given to the open is not enough for LV2
	   [PSL1GHT] (ppu/librt/open.c). A FAT drive has no modes, so what this answers does not matter */
	if (flags & CON_O_CREATE)
		LV2_SC(sys_fs_chmod, lv2_ptr(path), 0666);
	return fd;
}

static int64_t gfs_seek(int32_t fd, int64_t off, uint32_t whence)
{
	uint64_t pos = 0;
	int64_t r = LV2_CALL(0, "a file's position", sys_fs_lseek, fd, off, whence, lv2_ptr(&pos));
	return r ? fs_error(r) : (int64_t)pos;
}

static int64_t gfs_size(int32_t fd)
{
	struct lv2_stat st = { 0 };
	int64_t r = LV2_CALL(0, "a file's size", sys_fs_fstat, fd, lv2_ptr(&st));
	return r ? fs_error(r) : (int64_t)st.size;
}

/* up to N bytes -> the bytes read, fewer at the file's end only */
static void prof_io_enter(const void *p, uint64_t n);
static void prof_io_leave(void);

static int64_t gfs_read(int32_t fd, void *p, uint64_t n)
{
	uint64_t done = 0;
	while (done < n) {
		uint64_t k = 0;
		int64_t r;
		prof_io_enter((const uint8_t *)p + done, n - done);
		r = LV2_CALL(0, "a file's bytes", sys_fs_read, fd, lv2_ptr((uint8_t *)p + done), n - done,
			     lv2_ptr(&k));
		prof_io_leave();
		if (r)
			return fs_error(r);
		if (k == 0)
			break;
		done += k;
		lv2_heartbeat();
	}
	return (int64_t)done;
}

/* all N bytes -> N; a call that takes none and gives no error is CON_FS_EINVAL here */
static int64_t gfs_write(int32_t fd, const void *p, uint64_t n)
{
	uint64_t done = 0;
	while (done < n) {
		uint64_t k = 0;
		int64_t r;
		prof_io_enter((const uint8_t *)p + done, n - done);
		r = LV2_CALL(0, "a file's bytes", sys_fs_write, fd, lv2_ptr((const uint8_t *)p + done), n - done,
			     lv2_ptr(&k));
		prof_io_leave();
		if (r)
			return fs_error(r);
		if (k == 0)
			return CON_FS_EINVAL;
		done += k;
	}
	return (int64_t)done;
}

static int64_t gfs_close(int32_t fd) { return fs_answer(LV2_CALL(0, "a file", sys_fs_close, fd)); }
static int64_t gfs_sync(int32_t fd, const char *what) { return fs_answer(LV2_CALL(0, what, sys_fs_fsync, fd)); }

static int64_t gfs_stat(const char *path, int *is_dir, uint64_t *size, int32_t quiet)
{
	struct lv2_stat st = { 0 };
	int64_t r = LV2_CALL(quiet_error(quiet), path, sys_fs_stat, lv2_ptr(path), lv2_ptr(&st));
	if (r)
		return fs_error(r);
	*is_dir = (st.mode & S_FMT) == S_DIR;
	*size = st.size;
	return 0;
}

static int64_t gfs_mkdir(const char *path, int32_t quiet)
{
	return fs_answer(LV2_CALL(quiet_error(quiet), path, sys_fs_mkdir, lv2_ptr(path), 0777));
}

static int64_t gfs_unlink(const char *path, int32_t quiet)
{
	return fs_answer(LV2_CALL(quiet_error(quiet), path, sys_fs_unlink, lv2_ptr(path)));
}

/* LV2 renames onto no file that is there [RPCS3] (lv2/sys_fs.cpp, facts only) */
static int64_t gfs_rename(const char *from, const char *to, int32_t quiet)
{
	return fs_answer(LV2_CALL(quiet_error(quiet), from, sys_fs_rename, lv2_ptr(from), lv2_ptr(to)));
}

static int64_t gfs_opendir(const char *path, uint64_t *dir, int32_t quiet)
{
	int32_t fd = -1;
	int64_t r = LV2_CALL(quiet_error(quiet), path, sys_fs_opendir, lv2_ptr(path), lv2_ptr(&fd));
	*dir = (uint64_t)fd;
	return fs_answer(r);
}

static int64_t gfs_readdir(uint64_t dir, char name[256], int *is_dir)
{
	/* CellFsDirent (src/sys/ps3/lv2/fsdir.lisp, cell-fs-dirent): type 1 is a folder */
	struct {
		uint8_t type, len;
		char name[256];
	} e = { 0, 0, { 0 } };
	uint64_t got = 0;
	int64_t r = LV2_CALL(0, "a folder", sys_fs_readdir, (int32_t)dir, lv2_ptr(&e), lv2_ptr(&got));
	if (r)
		return fs_error(r);
	if (got == 0)
		return 0;
	memcpy(name, e.name, 256);
	*is_dir = e.type == 1;
	return 1;
}

static void gfs_closedir(uint64_t dir) { LV2_CALL(0, "a folder", sys_fs_closedir, (int32_t)dir); }

#ifdef CTIL_LV2_LISP_HOST
#define CON_NO_HOST_FILES
#endif
#define CON_SYSTEM "LV2"
#define CON_PATH_BYTES PATH_BYTES
#define CON_PATH_DRIVE 1
static void con_fatal(const char *what, const char *where) { lv2_fatal(what, where); }
static void con_tty(int err, const char *buf, unsigned n)
{
	uint32_t done = 0;
	LV2_SC(sys_tty_write, err ? 1 : 0, lv2_ptr(buf), n, lv2_ptr(&done));
}
static uint64_t con_usec(void) { return lv2_usec(); }
static const char *con_dir(void) { return self_dir; }

static uint64_t thread_storage(void)
{
	uint64_t r13;
	__asm__ __volatile__("mr %0, 13" : "=r"(r13));
	return r13;
}

#ifndef CTIL_ONE_THREAD
/* one thread at a time in conhost.h's console buffer; re-entrant for the owner so a log write failure or lv2_fatal
 * from inside con_flush never deadlocks */
static uint64_t con_owner;
static uint32_t con_depth;
static void lv2_con_lock(void)
{
	uint64_t me = thread_storage();
	if (__atomic_load_n(&con_owner, __ATOMIC_RELAXED) == me) {
		con_depth++;
		return;
	}
	for (;;) {
		uint64_t zero = 0;
		if (__atomic_compare_exchange_n(&con_owner, &zero, me, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)) {
			con_depth = 1;
			return;
		}
		LV2_SC(sys_timer_usleep, 100u);
	}
}
static void lv2_con_unlock(void)
{
	if (con_depth && --con_depth == 0)
		__atomic_store_n(&con_owner, 0u, __ATOMIC_RELEASE);
}
#define CON_LOCK() lv2_con_lock()
#define CON_UNLOCK() lv2_con_unlock()
#endif

#include "conhost.h"
#include "cputoport.h"

/* ---- the console, under the names the resolute's other files use ---- */

void lv2_flush(void) { con_flush(); }
void lv2_putc(int c) { con_putc(c); }
void lv2_puts(const char *s) { text_puts(s); }

#define REFUSE(what)                                                                                                   \
	do {                                                                                                           \
		static unsigned said_;                                                                                 \
		text_refuse("LV2", what, &said_);                                                                      \
	} while (0)

int64_t lv2_answer(const char *call, uint32_t nr, const char *what, uint32_t expected, int64_t r)
{
	if ((int32_t)r >= 0 || (uint32_t)r == expected)
		return r;
	CTIL_N(host_fresh_line)();
	lv2_puts(CTIL_NAME ": ");
	lv2_puts(call);
	if (nr) {
		lv2_puts(" (");
		put_num(nr, 10, 1);
		lv2_putc(')');
	}
	lv2_puts(" answered ");
	put_num((uint32_t)r, 16, 8);
	lv2_puts(": ");
	lv2_puts(what);
	lv2_putc('\n');
	return r;
}

#define DIR_TMP "/dev_hdd0/tmp"
/* The clock, the TTY and even the rotation of the log are among the steps we want to diagnose.
 * Use raw calls: LV2_CALL can print on failure. Stop recording on the first error so there are no
 * gaps that look like completed steps. Only a complete line names a phase. */
static int32_t start_fd = -1;

static void start_open(void)
{
	char path[PATH_BYTES];
	int32_t fd = -1;
	if (!path_own(path, self_dir, ".start.txt") &&
	    !LV2_SC(sys_fs_open, lv2_ptr(path), CON_O_WRONLY | CON_O_CREATE | CON_O_EMPTY, lv2_ptr(&fd), 0666, 0, 0)) {
		LV2_SC(sys_fs_chmod, lv2_ptr(path), 0666); /* readable over FTP, as in gfs_open */
		start_fd = fd;
	}
}

static void start_close(void)
{
	if (start_fd >= 0) {
		LV2_SC(sys_fs_close, start_fd);
		start_fd = -1;
	}
}

static void start_step(const char *line)
{
	uint64_t n, written = 0;
	if (start_fd < 0)
		return;
	n = strlen(line);
	if (LV2_SC(sys_fs_write, start_fd, lv2_ptr(line), n, lv2_ptr(&written)) || written != n ||
	    LV2_SC(sys_fs_fsync, start_fd))
		start_close();
}

static void log_open(void)
{
	uint32_t said;
	fs_said = LV2_EINVAL; /* a folder whose name leaves no room for the log's: no call is made */
	if (!log_open_in(self_dir))
		return;
	said = fs_said;
	LV2_CALL(LV2_EEXIST, DIR_TMP, sys_fs_mkdir, lv2_ptr(DIR_TMP), 0777);
	if (log_open_in(DIR_TMP) == 0) {
		lv2_puts(CTIL_NAME ": the log is in " DIR_TMP ", for ");
		lv2_puts(self_dir);
		lv2_puts(" takes none: ");
		put_num(said, 16, 8);
		lv2_putc('\n');
	}
}

/* ---- the clock: the time base ---- */

uint64_t lv2_tick_hz;

uint64_t lv2_ticks(void)
{
	uint64_t t;
	/* a time base whose low half reads 0 is read again [PSL1GHT] (ppu/include/ppu-asm.h, __gettime) */
	do
		__asm__ __volatile__("mftb %0" : "=r"(t));
	while ((uint32_t)t == 0);
	return t;
}

/* ticks * 10^6 / Hz in two parts: no overflow for 2^64 / 10^6 ticks */
uint64_t lv2_usec(void)
{
	uint64_t t = lv2_ticks();
	return t / lv2_tick_hz * 1000000u + t % lv2_tick_hz * 1000000u / lv2_tick_hz;
}

/* the clock of a device's waits: any origin (12.5 ns resolution from mftb on PS3) */
uint64_t CTIL_N(host_dev_now_ns)(void)
{
	uint64_t t = lv2_ticks();
	if (lv2_tick_hz == 0)
		return 0;
	if (lv2_tick_hz <= 10000000000ull)
		return (t / lv2_tick_hz) * 1000000000ull + ((t % lv2_tick_hz) * 1000000000ull) / lv2_tick_hz;
	return lv2_usec() * 1000ull;
}

uint64_t CTIL_N(host_real_usec)(void) { return lv2_usec() - usec_start + 1; }

uint64_t CTIL_N(host_time_usec)(uint32_t clock)
{
	uint64_t sec = 0, nsec = 0;
	if (clock == 0)
		return lv2_usec() - usec_start;
	if (LV2_CALL(0, "the date", sys_time_get_current_time, lv2_ptr(&sec), lv2_ptr(&nsec)))
		lv2_fatal("the date: sys_time_get_current_time failed", "host_time_usec");
	return sec * 1000000u + nsec / 1000u;
}

uint64_t CTIL_N(host_universal_time)(void)
{
	return (CTIL_N(host_time_usec)(1) / UINT64_C(1000000)) + UINT64_C(2208988800);
}

const char *CTIL_N(host_homedir)(void) { return "/dev_hdd0"; }

void CTIL_N(host_sleep_usec)(uint64_t us)
{
	lv2_flush();
	/* 32 bits of microseconds a call, about 71 minutes */
	while (us > 0) {
		uint64_t step = us > 0xFFFFFFFFu ? 0xFFFFFFFFu : us;
		if (LV2_CALL(0, "a sleep", sys_timer_usleep, step))
			return;
		us -= step;
	}
}

/* ---- the end ---- */

static int32_t exit_status;

void CTIL_N(host_exit_status)(int32_t status) { exit_status = status; }
#ifndef CTIL_HOST_BODY_HOST_STOP_REQUESTED
int32_t CTIL_N(host_stop_requested)(void) { return lv2_stop; }
#endif

/* ---- another program in the place of this one ---- */

/* sysPrxForUser's: ARGV and ENVP are arrays of 32-bit addresses with a 0 at their end; the new program has PATH before
 * ARGV's. Only an error comes back, and it does not say which. The priority and the stack (1 MiB) are what the
 * console's homebrew gives [PSL1GHT] (samples/network/ps3load/source/main.c) */
LV2_PRX(void, sys_game_process_exitspawn2, uint32_t path, uint32_t argv, uint32_t envp, uint32_t data, uint32_t size, int32_t priority, uint64_t flags);
enum { START_PRIORITY = 1001, START_STACK_1M = 0x70, LEAVE_US = 5000000 };

static const char menu_name[] = "bar.self";

static void (*closers[8])(void);
static uint32_t closers_n;
static uint32_t closing;
static int step_verbose = 1;
static volatile uint32_t leaving; /* the number of the exit/start guard that goes on, 0 for none */
static uint32_t leave_seq;
static int leave_dying;
static volatile uint32_t watchdog_beat;
static volatile uint32_t beat_from; /* the code that beat last */
static uint64_t main_storage;       /* r13 of the thread that runs the machine */
static volatile uint32_t watchdog_stop_req;
static uint32_t watchdog_secs;
/* --hang-guard: a run with no sign of life for so long ends. The slowest that worked on a console took 2.5 s a frame
 * (an interpreted N64), and a start 2 s before its first one */
enum { GUARD_SECS = 60 };
static uint32_t guard_secs = GUARD_SECS;
static int guard_given;
static int watchdog_running;
static uint64_t watch_tid;
static struct still watched;

/* --profile: opt-in ~2 ms sampling profiler riding on the watch thread + mem_watch page-fault context (default OFF) */
enum { PROF_IDLE = 0, PROF_ARMING = 1, PROF_ARMED = 2, PROF_RECOVERING = 3 };
static uint32_t prof_period_us;
static volatile uint32_t prof_active;
static int mem_watched;
static volatile uint32_t prof_state;
static volatile uint32_t prof_io_busy;
static volatile uint32_t prof_stalled;
static volatile uint32_t prof_ticks;
static volatile uint32_t prof_evts;
static volatile uint32_t prof_arming_waits;
static volatile uint32_t prof_idle_remaps;
static volatile uint32_t prof_last_tid;
static volatile uint64_t prof_armed_since_us;
static volatile int64_t prof_last_unmap_rc;
static volatile int64_t prof_last_map_rc;
static volatile int64_t prof_last_ctx_rc;
static volatile int64_t prof_last_recover_rc;
static uint64_t main_stack_lo, main_stack_hi;
static struct lv2_prof prof_data;

extern uint8_t __lv2_text_start[], __lv2_text_end[], lv2_codecache[], lv2_codecache_end[];
extern uint32_t lv2_code_blocks_bytes(void) __attribute__((weak));
extern uint32_t lv2_code_prof_lookup(uint32_t off, uint32_t *blk_at, uint32_t *blk_len, uint64_t *guest_pc)
	__attribute__((weak));

/* when lv2rsx.c is linked, non-blocking atomic RSX context release for emergency/watchdog exits */
extern void lv2rsx_emergency_close(void) __attribute__((weak));

static uint32_t active_spu_group;

/* Tear down an active Cell SPU thread group (registered by src/os/lv2/sputhread.lisp) on exit/die/exitspawn so
 * _sys_process_exit never leaves an SPU thread group running on LV2. */
static void spu_group_close(void)
{
	uint32_t id = __atomic_exchange_n(&active_spu_group, 0u, __ATOMIC_ACQ_REL);
	int32_t cause = 0, status = 0;
	int64_t r;
	if (!id)
		return;
	lv2_step("ends the SPU thread group");
	r = LV2_SC(sys_spu_thread_group_terminate, id, 0);
	if (r == 0 || (uint32_t)r == LV2_ESTAT)
		LV2_SC(sys_spu_thread_group_join, id, lv2_ptr(&cause), lv2_ptr(&status));
	__asm__ __volatile__("sync" : : : "memory");
	LV2_SC(sys_spu_thread_group_destroy, id);
}

/* Non-blocking atomic SPU thread group terminate+destroy for emergency/watchdog/timeout exits (never blocks in join). */
static void spu_group_emergency_close(void)
{
	uint32_t id = __atomic_exchange_n(&active_spu_group, 0u, __ATOMIC_ACQ_REL);
	if (!id)
		return;
	LV2_SC(sys_spu_thread_group_terminate, id, 0);
	__asm__ __volatile__("sync" : : : "memory");
	LV2_SC(sys_spu_thread_group_destroy, id);
}

void lv2_spu_group_set(uint32_t id)
{
	__atomic_store_n(&active_spu_group, id, __ATOMIC_RELEASE);
	if (id)
		lv2_closer(spu_group_close);
}

static void leave_watch(void *start);
static void last_start(void);

void lv2_closer(void (*close)(void))
{
	uint32_t i;
	for (i = 0; i < closers_n; i++)
		if (closers[i] == close)
			return;
	if (closers_n == sizeof closers / sizeof closers[0])
		lv2_fatal("more than 8 parts of the host are to be closed", "lv2_closer");
	closers[closers_n++] = close;
}

void lv2_step(const char *what)
{
	if (!step_verbose)
		return;
	lv2_puts(CTIL_NAME ": ");
	lv2_puts(what);
	lv2_putc('\n');
	log_sync();
}

static void lv2_sched_shutdown(void);

/* the machine's thread alone: another one that goes on (a sound's, a pad's) says nothing of the run */
void lv2_heartbeat(void)
{
	if (thread_storage() != main_storage)
		return;
	beat_from = (uint32_t)(uintptr_t)__builtin_return_address(0);
	__atomic_fetch_add(&watchdog_beat, 1u, __ATOMIC_RELAXED);
}

/* what changes while the run gets on: the beats, and the run loop's own words, one of which changes with each of its
 * turns (src/run/machine.lisp, WATCHDOG-STEP) */
static uint64_t life_sign(void)
{
	uint64_t sign = __atomic_load_n(&watchdog_beat, __ATOMIC_RELAXED);
#ifdef CTIL_HAVE_HOST_VAR_RUN_FRAMES
	sign += __atomic_load_n(&CTIL_N(run_frames), __ATOMIC_RELAXED) << 40;
	sign += __atomic_load_n(&CTIL_N(run_still_us), __ATOMIC_RELAXED);
#endif
	return sign;
}

static void close_all(int verbose)
{
	if (__atomic_exchange_n(&closing, 1u, __ATOMIC_ACQ_REL))
		return;
	lv2_sched_shutdown();
	step_verbose = verbose;
	while (closers_n) {
		void (*fn)(void) = closers[--closers_n];
		fn();
	}
	step_verbose = 1;
	__atomic_store_n(&closing, 0u, __ATOMIC_RELEASE);
}

/* the menu's path in BUF -> 1 when this program's end starts it again */
static int menu_again(char *buf)
{
	int is_dir = 0;
	uint64_t size = 0;
	return lv2_second && lv2_stop != LV2_STOP_SYSTEM && path_join(buf, self_dir, menu_name) == 0 &&
	       gfs_stat(buf, &is_dir, &size, CON_FS_ENOENT) == 0;
}

/* the end of a run that cannot go on: tear down RSX/window/audio/pads under a bounded guard before _sys_process_exit(70)
 * so a fault never leaves the console hung with an active RSX context */
static __attribute__((noreturn)) void die(void)
{
	static uint32_t die_once;
	__atomic_store_n(&watchdog_stop_req, 1u, __ATOMIC_RELEASE);
	last_start();
	if (!__atomic_exchange_n(&die_once, 1u, __ATOMIC_ACQ_REL)) {
		if (closers_n) {
			uint64_t id = 0;
			uint32_t seq = __atomic_add_fetch(&leave_seq, 1u, __ATOMIC_ACQ_REL);
			leave_dying = 1;
			leaving = seq;
			lv2_thread_start(&id, leave_watch, (void *)(uintptr_t)seq, 500, 0x4000, "leave");
			close_all(0);
			leaving = 0;
		}
		log_end(70);
	} else {
		spu_group_emergency_close();
		if (lv2rsx_emergency_close)
			lv2rsx_emergency_close();
	}
	lv2_exit(70);
}

/* the return addresses from the frame at SP up: a frame's first word is the frame above, whose third is where the
 * code that made this one goes on (the ELFv2 ABI, "The Stack Frame"). llvm-symbolizer names them from the kit */
static void say_calls(uint64_t sp)
{
	unsigned n;
	lv2_puts(CTIL_NAME ": called from");
	for (n = 0; n < 24 && sp && !(sp & 15) && sp < 0xFFFFFFF0u; n++) {
		uint64_t up = *(const uint64_t *)(uintptr_t)sp;
		if (up <= sp || up >= 0xFFFFFFE0u)
			break;
		lv2_putc(' ');
		put_num(*(const uint64_t *)(uintptr_t)(up + 16), 16, 8);
		sp = up;
	}
	lv2_putc('\n');
}

static void say_when(void)
{
	lv2_puts(CTIL_NAME ": after ");
	put_num((lv2_usec() - usec_start) / 1000u, 10, 1);
	lv2_puts(" ms\n");
}

void lv2_fatal(const char *what, const char *where)
{
	static int dying;
	/* a fault while the last words are said: what is said by now is in the log */
	if (dying++)
		die();
	CTIL_N(host_console_error)(1);
	CTIL_N(host_fresh_line)();
	lv2_puts(CTIL_NAME ": ");
	lv2_puts(what);
	lv2_puts(" at ");
	lv2_puts(where);
	lv2_putc('\n');
	say_calls((uint64_t)(uintptr_t)__builtin_frame_address(0));
	say_when();
	/* the guest's files are left as they are: a save being replaced keeps its old contents (host_fs_close) */
	die();
}

#if CTIL_KIT_EBCDIC != CTIL_EXEC_EBCDIC
void CTIL_N(trap_host)(const char *what, const char *where)
{
	CTIL_N(host_fresh_line)();
	lv2_puts(CTIL_NAME ": trap:\n");
	lv2_fatal(what, where);
}
#endif

void CTIL_N(trap)(const char *what, const char *where)
{
	char wbuf[256], lbuf[256];
	CTIL_N(host_fresh_line)();
	lv2_puts(CTIL_NAME ": trap:\n");
	lv2_fatal(ctil_kit_str(what, wbuf, sizeof wbuf), ctil_kit_str(where, lbuf, sizeof lbuf));
}

void CTIL_N(host_mem_outside)(uint32_t ea)
{
	CTIL_N(host_fresh_line)();
	lv2_puts(CTIL_NAME ": guest memory offset ");
	put_num(ea, 16, 8);
	lv2_puts(" is past the window\n");
	lv2_fatal("an access outside guest memory", "host_mem_outside");
}

/* ---- threads and their locks ---- */

/* liblv2 makes a thread, starts it and ends it: a thread's storage has an area of the firmware's own in front (its
 * modules keep the thread's id and errno there), which it alone lays out. The rest is LV2's */
LV2_PRX(int32_t, sys_ppu_thread_create, uint32_t id, uint32_t entry, uint64_t arg, int32_t prio, uint64_t stack, uint64_t flags, uint32_t name);
LV2_PRX(void, sys_ppu_thread_exit, uint64_t status);

/* a thread's floating point as C has it: round to nearest, no exceptions, and denormals kept in the vector unit
 * too, whose NJ bit (VSCR) flushes them when it is set */
static void fp_init(void)
{
	double zero = 0.0;
	__asm__ __volatile__("mtfsf 0xFF, %0" : : "f"(zero));
	__asm__ __volatile__("vspltisw 0, 0\n\tmtvscr 0" : : : "v0");
}

/* what a thread's entry takes: one word, and the descriptor is the same for all */
struct thread_start {
	void (*fn)(void *);
	void *arg;
	uint32_t in_use;
};
#define THREADS_MAX 32u
static struct thread_start thread_starts[THREADS_MAX];

__attribute__((used)) static void thread_enter(uint64_t start)
{
	struct thread_start *s = (struct thread_start *)(uintptr_t)start;
	void (*fn)(void *) = s->fn;
	void *arg = s->arg;
	__atomic_store_n(&s->in_use, 0u, __ATOMIC_RELEASE);
	fp_init();
	fn(arg);
	sys_ppu_thread_exit(0);
}
LV2_OPD(lv2_thread_opd, thread_enter);

int64_t lv2_thread_start(uint64_t *id, void (*fn)(void *), void *arg, int32_t prio, uint32_t stack, const char *name)
{
	struct thread_start *s = NULL;
	uint32_t i;
	int64_t r;
	for (i = 0; i < THREADS_MAX; i++) {
		uint32_t zero = 0;
		if (__atomic_compare_exchange_n(&thread_starts[i].in_use, &zero, 1u, 0, __ATOMIC_ACQ_REL,
						__ATOMIC_RELAXED)) {
			s = &thread_starts[i];
			break;
		}
	}
	if (!s)
		return (int64_t)(int32_t)LV2_EBUSY;
	s->fn = fn;
	s->arg = arg;
	r = lv2_answer("sys_ppu_thread_create", 0, name, 0,
		       sys_ppu_thread_create(lv2_ptr(id), lv2_ptr(&lv2_thread_opd), lv2_ptr(s), prio, stack,
					     1 /* joinable */, lv2_ptr(name)));
	if (r < 0)
		__atomic_store_n(&s->in_use, 0u, __ATOMIC_RELEASE);
	return r;
}

int64_t lv2_thread_join(uint64_t id)
{
	uint64_t status = 0;
	return LV2_CALL(0, "a thread's end", sys_ppu_thread_join, id, lv2_ptr(&status));
}

/* the way out: a program that is still there LEAVE_US after it was to go ends, and the system's menu comes back */
static void leave_watch(void *start)
{
	LV2_SC(sys_timer_usleep, LEAVE_US);
	if (leaving != (uint32_t)(uintptr_t)start)
		return;
	spu_group_emergency_close();
	if (lv2rsx_emergency_close)
		lv2rsx_emergency_close();
	step_verbose = 1;
	lv2_step(leave_dying ? "teardown did not finish in 5 seconds: this one ends"
			     : "the next program did not come in 5 seconds: this one ends");
	last_start();
	lv2_exit(70);
}

/* the thread that looks for a sign of life every 50 ms, before the main thread in LV2's order. It has two limits
 * (standstill.h): --hang-guard's, on by default, ends the program, and the menu is back; --rsx-watchdog's, off by
 * default, starts the console again (sys_sm_shutdown, 379), for runs with nobody beside it */
enum { WATCHDOG_POLL_US = 50000u, LV2_SM_SOFT_REBOOT = 0x0200u };
#ifndef CTIL_LV2_LAST_US /* a test's is shorter */
#define CTIL_LV2_LAST_US 10000000u
#endif

/* a program that asked to end and is still there: on a console of 4.92 one of two runs with the same fault did not come
 * back from _sys_process_exit, and nothing but the button on the case ended that. Where LV2 stops this thread before it
 * hangs, this does not help either */
static void last_resort(void *arg)
{
	(void)arg;
	LV2_SC(sys_timer_usleep, CTIL_LV2_LAST_US);
	step_verbose = 1;
	lv2_step("the program was to end and did not: the console starts again");
	spu_group_emergency_close();
	if (lv2rsx_emergency_close)
		lv2rsx_emergency_close();
	LV2_CALL(0, "the last way out", sys_sm_shutdown, LV2_SM_SOFT_REBOOT, 0, 0);
	log_end(70);
	lv2_exit(70);
}

static void last_start(void)
{
	static uint32_t once;
	uint64_t id = 0;
	if (guard_secs && !__atomic_exchange_n(&once, 1u, __ATOMIC_ACQ_REL))
		lv2_thread_start(&id, last_resort, NULL, 0, 0x4000, "last");
}

static void stood_still(uint64_t us);
static void prof_say_armed(void);
static void prof_arm_tick(void);
static void prof_finish_and_dump(void);

static void watch(void *arg)
{
	(void)arg;
	still_begin(&watched, life_sign(), lv2_usec());
	for (;;) {
		LV2_SC(sys_timer_usleep, __atomic_load_n(&prof_active, __ATOMIC_ACQUIRE) ? prof_period_us : WATCHDOG_POLL_US);
		if (__atomic_load_n(&watchdog_stop_req, __ATOMIC_ACQUIRE))
			return;
		switch (still_step(&watched, life_sign(), lv2_usec(), guard_secs * 1000000ull, watchdog_secs * 1000000ull)) {
		case STILL_CLOSE:
			stood_still(watched.us);
			return;
		case STILL_RESET:
			CTIL_N(host_console_error)(1);
			CTIL_N(host_fresh_line)();
			lv2_puts(CTIL_NAME ": RSX watchdog: no heartbeat for ");
			put_num(watchdog_secs, 10, 1);
			lv2_puts(" s; rebooting\n");
			log_sync();
			spu_group_emergency_close();
			if (lv2rsx_emergency_close)
				lv2rsx_emergency_close();
			LV2_CALL(0, "RSX watchdog reboot", sys_sm_shutdown, LV2_SM_SOFT_REBOOT, 0, 0);
			log_end(70);
			lv2_exit(70);
		}
		if (__atomic_load_n(&prof_active, __ATOMIC_ACQUIRE))
			prof_arm_tick();
	}
}

static void watchdog_start(void)
{
	uint64_t id = 0;
	if ((!watchdog_secs && !guard_secs && !prof_period_us) || watchdog_running)
		return;
	__atomic_store_n(&watchdog_stop_req, 0u, __ATOMIC_RELEASE);
	if (watchdog_secs) {
		lv2_puts(CTIL_NAME ": RSX watchdog armed for ");
		put_num(watchdog_secs, 10, 1);
		lv2_puts(" s\n");
	}
	if (prof_period_us) {
		if (mem_watched) {
			uint64_t cc_lo = (uint64_t)(uintptr_t)lv2_codecache;
			uint64_t cc_hi = (uint64_t)(uintptr_t)lv2_codecache_end;
			uint64_t cc_blk_end = cc_lo + (lv2_code_blocks_bytes ? (uint64_t)lv2_code_blocks_bytes() : 0ull);
			if (cc_blk_end > cc_hi)
				cc_blk_end = cc_hi;
			prof_init(&prof_data, prof_period_us, (uint64_t)(uintptr_t)__lv2_text_start,
				  (uint64_t)(uintptr_t)__lv2_text_end, cc_lo, cc_hi, cc_blk_end, main_stack_lo,
				  main_stack_hi, lv2_usec());
			__atomic_store_n(&prof_stalled, 0u, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_ticks, 0u, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_evts, 0u, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_arming_waits, 0u, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_idle_remaps, 0u, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_last_tid, 0u, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_armed_since_us, 0ull, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_last_unmap_rc, 0, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_last_map_rc, 0, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_last_ctx_rc, 0, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_last_recover_rc, 0, __ATOMIC_RELAXED);
			__atomic_store_n(&prof_state, PROF_IDLE, __ATOMIC_SEQ_CST);
			__atomic_store_n(&prof_active, 1u, __ATOMIC_RELEASE);
			prof_say_armed();
		} else {
			lv2_puts(CTIL_NAME ": profile disabled: guest memory page-fault watch is not active\n");
		}
	}
	if (lv2_thread_start(&id, watch, NULL, 500, 0x4000, "watch") == 0) {
		watch_tid = id;
		watchdog_running = 1;
	} else {
		__atomic_store_n(&prof_active, 0u, __ATOMIC_RELEASE);
		lv2_puts(CTIL_NAME ": no watch: a run that stands still does not end by itself\n");
	}
}

/* the thread ends at its next look. Nobody waits for that: the sound's port, still open, would play its blocks again;
 * when --profile is on, the thread wakes every ~2 ms so joining it takes <= 2 ms and ensures clean remap + dump */
static void watchdog_stop(void)
{
	if (!watchdog_running)
		return;
	__atomic_store_n(&watchdog_stop_req, 1u, __ATOMIC_RELEASE);
	watchdog_running = 0;
	if (__atomic_load_n(&prof_active, __ATOMIC_ACQUIRE)) {
		lv2_thread_join(watch_tid);
		prof_finish_and_dump();
	}
	if (guard_given) { /* what a limit is chosen by */
		lv2_puts(CTIL_NAME ": the longest without a sign of life was ");
		put_num(__atomic_load_n(&watched.longest, __ATOMIC_RELAXED) / 1000u, 10, 1);
		lv2_puts(" ms\n");
	}
}

/* the program at PATH in the place of this one, with ARGV (sys_game_process_exitspawn2's); it comes back when that did
 * not start. A kit with a port of cellAudio open went into the call and never ended (a console of 4.92), so all that
 * the modules have open is closed first, each step with a line before it: the log's last one names what hangs */
static void start_other(const char *path, uint32_t argv)
{
	uint64_t id = 0;
	uint32_t seq;
	watchdog_stop();
	seq = __atomic_add_fetch(&leave_seq, 1u, __ATOMIC_ACQ_REL);
	leave_dying = 0;
	leaving = seq;
	lv2_thread_start(&id, leave_watch, (void *)(uintptr_t)seq, 500, 0x4000, "leave");
	close_all(1);
	lv2_puts(CTIL_NAME ": starts ");
	lv2_puts(path);
	lv2_putc('\n');
	log_sync();
	sys_game_process_exitspawn2(lv2_ptr(path), argv, 0, 0, 0, START_PRIORITY, START_STACK_1M);
	leaving = 0;
	lv2_puts(CTIL_NAME ": it did not start\n");
}

/* a name's letters in LV2's 8 bytes, the last one 0 */
static void name8(char out[8], const char *name)
{
	unsigned i;
	for (i = 0; i < 8; i++)
		out[i] = i < 7 && *name ? *name++ : 0;
}

/* the attributes (src/sys/ps3/lv2/sync.lisp, sys-mutex-attribute and sys-cond-attribute): the waiter of the highest
 * priority first (2), not recursive (20h), this process's own (200h), not adaptive (2000h) */
int64_t lv2_mutex_make(uint32_t *m, const char *name)
{
	struct {
		uint32_t protocol, recursive, pshared, adaptive;
		uint64_t key;
		uint32_t flags, pad;
		char name[8];
	} a = { .protocol = 2, .recursive = 0x20, .pshared = 0x200, .adaptive = 0x2000 };
	name8(a.name, name);
	return LV2_CALL(0, name, sys_mutex_create, lv2_ptr(m), lv2_ptr(&a));
}
int64_t lv2_mutex_lock(uint32_t m) { return LV2_CALL(0, "a mutex", sys_mutex_lock, m, 0); }
int64_t lv2_mutex_unlock(uint32_t m) { return LV2_CALL(0, "a mutex", sys_mutex_unlock, m); }
int64_t lv2_mutex_free(uint32_t m) { return LV2_CALL(0, "a mutex", sys_mutex_destroy, m); }

int64_t lv2_cond_make(uint32_t *c, uint32_t m, const char *name)
{
	struct {
		uint32_t pshared, flags;
		uint64_t key;
		char name[8];
	} a = { .pshared = 0x200 };
	name8(a.name, name);
	return LV2_CALL(0, name, sys_cond_create, lv2_ptr(c), m, lv2_ptr(&a));
}
int64_t lv2_cond_wait(uint32_t c, uint64_t usec) { return LV2_CALL(LV2_ETIMEDOUT, "a condition", sys_cond_wait, c, usec); }
int64_t lv2_cond_signal(uint32_t c) { return LV2_CALL(0, "a condition", sys_cond_signal, c); }
int64_t lv2_cond_free(uint32_t c) { return LV2_CALL(0, "a condition", sys_cond_destroy, c); }

/* ---- the thread machinery's host mode (src/core/sched/hosts.lisp, host.lisp) ---- */

#define SCHED_SLOTS 256u
#define SCHED_UNITS 24u
#define SCHED_WHO (SCHED_SLOTS + 1u + SCHED_UNITS)

#ifndef CTIL_ONE_THREAD

#define LV2_SCHED_WORKERS 16u
#define LV2_SCHED_STACK 0x20000u /* 128 KiB per PPU worker thread */
#define LV2_SCHED_PRIO 1001      /* same as the main thread (start.c) */

/* weak: a program without the scheduler has no sched_thread entry and starts no workers */
__attribute__((weak)) void CTIL_N(sched_thread)(uint32_t slot);
extern void con_counts_leave(void) __attribute__((weak));

struct sched_worker {
	uint64_t tid;
	uint32_t slot;
	uint32_t state; /* 0: free, 1: running, 2: exited (awaiting join), 3: reaping */
};

static uint32_t sched_init_state; /* 0: uninit, 1: initing, 2: ready, 3: failed */
static uint32_t sched_mutex, sched_pool_mutex;
static uint32_t sched_cond[SCHED_WHO];
static uint8_t sched_cond_ok[SCHED_WHO];
static uint16_t sched_cond_used[SCHED_WHO];
static uint32_t sched_cond_used_n;
static uint16_t sched_waiters[SCHED_WHO];
static volatile uint32_t sched_stopping;
static uint32_t sched_shutdown_done;
static uint32_t sched_live;
static struct sched_worker sched_workers[LV2_SCHED_WORKERS];

/* the who of this host thread: slot + 1, 0: the main / run loop thread */
static __thread uint32_t sched_self_1;
static __thread struct sched_worker *sched_worker_mine;

#if !defined(CTIL_ONE_THREAD) && defined(CTIL_HAVE_HOST_VAR_SCHED_HELD)
/* cmake/lv2plat.cmake defines CTIL_TLS= so ctil_tls stays outside liblv2's 256 KiB PT_TLS pool, which would make
 * any lowered define-tls variable (such as *host-sched-held*) shared across PPU threads. */
#error "lv2.c defines CTIL_TLS empty; CTIL_HAVE_HOST_VAR_SCHED_HELD would make *host-sched-held* shared across PPU threads"
#endif

#ifdef CTIL_HAVE_HOST_VAR_SCHED_HELD
#define sched_held CTIL_N(sched_held)
#else
static __thread uint8_t sched_held;
#endif

static int sched_init(void)
{
	uint32_t st = __atomic_load_n(&sched_init_state, __ATOMIC_ACQUIRE);
	if (st == 2u)
		return 0;
	if (st == 3u)
		return -1;
	st = 0u;
	if (__atomic_compare_exchange_n(&sched_init_state, &st, 1u, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
		if (lv2_mutex_make(&sched_mutex, "schedm") != 0) {
			__atomic_store_n(&sched_init_state, 3u, __ATOMIC_RELEASE);
			return -1;
		}
		if (lv2_mutex_make(&sched_pool_mutex, "schedp") != 0) {
			lv2_mutex_free(sched_mutex);
			sched_mutex = 0;
			__atomic_store_n(&sched_init_state, 3u, __ATOMIC_RELEASE);
			return -1;
		}
		__atomic_store_n(&sched_init_state, 2u, __ATOMIC_RELEASE);
		return 0;
	}
	while ((st = __atomic_load_n(&sched_init_state, __ATOMIC_ACQUIRE)) == 1u)
		LV2_SC(sys_timer_usleep, 100u);
	return st == 2u ? 0 : -1;
}

static void sched_worker_finish(void)
{
	struct sched_worker *w = sched_worker_mine;
	if (con_counts_leave)
		con_counts_leave();
	__atomic_sub_fetch(&sched_live, 1u, __ATOMIC_RELEASE);
	if (w) {
		sched_worker_mine = NULL;
		__atomic_store_n(&w->state, 2u, __ATOMIC_RELEASE);
	}
}

static __attribute__((noreturn)) void sched_worker_abort_on_stop(void)
{
	if (sched_held) {
		sched_held = 0;
		lv2_mutex_unlock(sched_mutex);
	}
	sched_worker_finish();
	sys_ppu_thread_exit(0);
	for (;;)
		;
}

static void sched_worker_entry(void *arg)
{
	struct sched_worker *w = (struct sched_worker *)arg;
	sched_self_1 = w->slot + 1u;
	sched_worker_mine = w;
	__atomic_add_fetch(&sched_live, 1u, __ATOMIC_ACQ_REL);
	if (!__atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
		CTIL_N(sched_thread)(w->slot);
	sched_worker_finish();
}

static void sched_reap_exited(void)
{
	uint64_t tids[LV2_SCHED_WORKERS];
	uint32_t idxs[LV2_SCHED_WORKERS];
	uint32_t n = 0, i;
	for (i = 0; i < LV2_SCHED_WORKERS; i++) {
		if (__atomic_load_n(&sched_workers[i].state, __ATOMIC_ACQUIRE) == 2u && sched_workers[i].tid != 0u) {
			tids[n] = sched_workers[i].tid;
			idxs[n] = i;
			sched_workers[i].tid = 0;
			__atomic_store_n(&sched_workers[i].state, 3u, __ATOMIC_RELEASE);
			n++;
		}
	}
	if (!n)
		return;
	lv2_mutex_unlock(sched_pool_mutex);
	for (i = 0; i < n; i++)
		lv2_thread_join(tids[i]);
	lv2_mutex_lock(sched_pool_mutex);
	for (i = 0; i < n; i++)
		__atomic_store_n(&sched_workers[idxs[i]].state, 0u, __ATOMIC_RELEASE);
}

/* Wake and join all spawned PPU worker threads BEFORE _sys_process_exit / exitspawn: leaving a live PPU thread
 * across sys_process_exit hangs a real PS3 console. */
static void lv2_sched_shutdown(void)
{
	uint32_t i, count;
	if (sched_self_1 != 0u)
		return;
	if (__atomic_load_n(&sched_init_state, __ATOMIC_ACQUIRE) != 2u)
		return;
	if (__atomic_exchange_n(&sched_shutdown_done, 1u, __ATOMIC_ACQ_REL))
		return;
	if (!sched_held) {
		lv2_mutex_lock(sched_mutex);
		sched_held = 1;
	}
	__atomic_store_n(&sched_stopping, 1u, __ATOMIC_RELEASE);
	count = __atomic_load_n(&sched_cond_used_n, __ATOMIC_ACQUIRE);
	for (i = 0; i < count; i++) {
		uint32_t who = sched_cond_used[i];
		uint32_t n = sched_waiters[who] ? sched_waiters[who] : 1u;
		if (__atomic_load_n(&sched_cond_ok[who], __ATOMIC_ACQUIRE))
			while (n--)
				lv2_cond_signal(sched_cond[who]);
	}
	sched_held = 0;
	lv2_mutex_unlock(sched_mutex);

	lv2_mutex_lock(sched_pool_mutex);
	for (i = 0; i < LV2_SCHED_WORKERS; i++) {
		uint32_t st = __atomic_load_n(&sched_workers[i].state, __ATOMIC_ACQUIRE);
		if ((st == 1u || st == 2u) && sched_workers[i].tid != 0u) {
			uint64_t tid = sched_workers[i].tid;
			sched_workers[i].tid = 0;
			__atomic_store_n(&sched_workers[i].state, 3u, __ATOMIC_RELEASE);
			lv2_mutex_unlock(sched_pool_mutex);
			lv2_thread_join(tid);
			lv2_mutex_lock(sched_pool_mutex);
			__atomic_store_n(&sched_workers[i].state, 0u, __ATOMIC_RELEASE);
		}
	}
	lv2_mutex_unlock(sched_pool_mutex);

	for (i = 0; i < count; i++) {
		uint32_t who = sched_cond_used[i];
		if (sched_cond_ok[who]) {
			lv2_cond_free(sched_cond[who]);
			sched_cond_ok[who] = 0;
			sched_cond[who] = 0;
		}
	}
	sched_cond_used_n = 0;
	if (sched_mutex) {
		lv2_mutex_free(sched_mutex);
		sched_mutex = 0;
	}
	if (sched_pool_mutex) {
		lv2_mutex_free(sched_pool_mutex);
		sched_pool_mutex = 0;
	}
	__atomic_store_n(&sched_init_state, 0u, __ATOMIC_RELEASE);
}

uint32_t CTIL_N(host_sched_self)(void) { return sched_self_1 ? sched_self_1 - 1u : SCHED_SLOTS; }

int32_t CTIL_N(host_sched_start)(uint32_t slot)
{
	struct sched_worker *w = NULL;
	uint32_t i;
	int64_t r;
	if (slot == SCHED_SLOTS || slot >= SCHED_WHO || !CTIL_N(sched_thread))
		return -1;
	if (sched_init() != 0)
		return -1;
	if (__atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
		return -1;
	lv2_mutex_lock(sched_pool_mutex);
	sched_reap_exited();
	for (i = 0; i < LV2_SCHED_WORKERS; i++) {
		if (__atomic_load_n(&sched_workers[i].state, __ATOMIC_ACQUIRE) == 0u) {
			w = &sched_workers[i];
			break;
		}
	}
	if (!w) {
		lv2_mutex_unlock(sched_pool_mutex);
		return -1;
	}
	w->slot = slot;
	w->tid = 0;
	__atomic_store_n(&w->state, 1u, __ATOMIC_RELEASE);
	r = lv2_thread_start(&w->tid, sched_worker_entry, w, LV2_SCHED_PRIO, LV2_SCHED_STACK, "schedw");
	if (r < 0) {
		w->tid = 0;
		__atomic_store_n(&w->state, 0u, __ATOMIC_RELEASE);
		lv2_mutex_unlock(sched_pool_mutex);
		return -1;
	}
	lv2_mutex_unlock(sched_pool_mutex);
	return 0;
}

void CTIL_N(host_sched_lock)(void)
{
	if (sched_self_1 && __atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
		sched_worker_abort_on_stop();
	if (sched_init() != 0)
		return;
	lv2_mutex_lock(sched_mutex);
	sched_held = 1;
	if (sched_self_1 && __atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
		sched_worker_abort_on_stop();
}

void CTIL_N(host_sched_unlock)(void)
{
	if (__atomic_load_n(&sched_init_state, __ATOMIC_ACQUIRE) != 2u)
		return;
	sched_held = 0;
	lv2_mutex_unlock(sched_mutex);
}

#ifndef CTIL_HOST_BODY_HOST_SCHED_HELD
uint8_t CTIL_N(host_sched_held)(void) { return sched_held; }
#endif

void CTIL_N(host_sched_wait)(uint32_t who, uint64_t usec)
{
	if (who >= SCHED_WHO || __atomic_load_n(&sched_init_state, __ATOMIC_ACQUIRE) != 2u)
		return;
	if (sched_self_1 && __atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
		sched_worker_abort_on_stop();
	if (!sched_cond_ok[who]) {
		uint32_t c = 0;
		if (lv2_cond_make(&c, sched_mutex, "schedc") != 0) {
			/* Fallback without leaking conds if LV2 is out of condvar handles */
			sched_held = 0;
			lv2_mutex_unlock(sched_mutex);
			LV2_SC(sys_timer_usleep, usec ? usec : 1000u);
			lv2_mutex_lock(sched_mutex);
			sched_held = 1;
			if (sched_self_1 && __atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
				sched_worker_abort_on_stop();
			return;
		}
		sched_cond[who] = c;
		sched_cond_used[sched_cond_used_n] = (uint16_t)who;
		__atomic_store_n(&sched_cond_used_n, sched_cond_used_n + 1u, __ATOMIC_RELEASE);
		__atomic_store_n(&sched_cond_ok[who], 1u, __ATOMIC_RELEASE);
	}
	sched_waiters[who]++;
	/* LV2 sys_cond_wait: timeout 0 = infinite wait, nonzero = relative microseconds (LV2_ETIMEDOUT on expiry) */
	lv2_cond_wait(sched_cond[who], usec);
	sched_waiters[who]--;
	if (sched_self_1 && __atomic_load_n(&sched_stopping, __ATOMIC_ACQUIRE))
		sched_worker_abort_on_stop();
}

void CTIL_N(host_sched_signal)(uint32_t who)
{
	if (who < SCHED_WHO && __atomic_load_n(&sched_cond_ok[who], __ATOMIC_ACQUIRE))
		lv2_cond_signal(sched_cond[who]);
}

void CTIL_N(host_sched_broadcast)(void)
{
	uint32_t i, count = __atomic_load_n(&sched_cond_used_n, __ATOMIC_ACQUIRE);
	for (i = 0; i < count; i++) {
		uint32_t who = sched_cond_used[i];
		if (__atomic_load_n(&sched_cond_ok[who], __ATOMIC_ACQUIRE)) {
			uint32_t n = sched_waiters[who] ? sched_waiters[who] : 1u;
			while (n--)
				lv2_cond_signal(sched_cond[who]);
		}
	}
}

/* Cell PPE exposes 2 hardware threads */
uint32_t CTIL_N(host_sched_threads)(void) { return 2u; }

#else /* CTIL_ONE_THREAD */

static void lv2_sched_shutdown(void) {}
int32_t CTIL_N(host_sched_start)(uint32_t slot) { (void)slot; return -1; }
void CTIL_N(host_sched_lock)(void) {}
void CTIL_N(host_sched_unlock)(void) {}
void CTIL_N(host_sched_wait)(uint32_t who, uint64_t usec)
{
	(void)who;
	if (usec)
		CTIL_N(host_sleep_usec)(usec);
}
void CTIL_N(host_sched_signal)(uint32_t who) { (void)who; }
void CTIL_N(host_sched_broadcast)(void) {}
uint32_t CTIL_N(host_sched_self)(void) { return SCHED_SLOTS; }
#ifndef CTIL_HOST_BODY_HOST_SCHED_HELD
uint8_t CTIL_N(host_sched_held)(void) { return 1; }
#endif
uint32_t CTIL_N(host_sched_threads)(void) { return 1u; }

#endif /* CTIL_ONE_THREAD */

uint32_t CTIL_N(sched_wait_bucket_cnt)[64];
uint64_t CTIL_N(sched_epoch);

uint64_t CTIL_N(host_sched_usec)(void) { return lv2_usec(); }
int32_t CTIL_N(host_sched_affinity)(uint64_t lo, uint64_t hi)
{
	(void)lo;
	(void)hi;
	return 0;
}

/* ---- 128-byte line stripe locks & generation counters (src/core/mem.lisp, host_line_*) ---- */

#ifndef CTIL_ONE_THREAD
#define CTIL_LINE_YIELD() LV2_SC(sys_timer_usleep, 50u)
#endif
#include "../common/linestripe.h"
#include "../common/waitword.h"

/* ---- wait lateness & spin/sleep waits (src/core/wait.lisp) ---- */

static uint64_t lv2_wait_late_ns;
static uint32_t lv2_wait_late_done;

uint64_t CTIL_N(host_wait_late)(void)
{
	uint32_t st = __atomic_load_n(&lv2_wait_late_done, __ATOMIC_ACQUIRE);
	if (st == 2u)
		return lv2_wait_late_ns;
	st = 0u;
	if (__atomic_compare_exchange_n(&lv2_wait_late_done, &st, 1u, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
		uint64_t late[7];
		int i, j;
		for (i = 0; i < 7; i++) {
			uint64_t t0 = CTIL_N(host_dev_now_ns)();
			LV2_SC(sys_timer_usleep, 100u);
			uint64_t dt = CTIL_N(host_dev_now_ns)() - t0;
			late[i] = dt > 100000u ? dt - 100000u : 0u;
		}
		for (i = 1; i < 7; i++) {
			uint64_t v = late[i];
			for (j = i; j > 0 && late[j - 1] > v; j--)
				late[j] = late[j - 1];
			late[j] = v;
		}
		lv2_wait_late_ns = late[3];
		__atomic_store_n(&lv2_wait_late_done, 2u, __ATOMIC_RELEASE);
		return lv2_wait_late_ns;
	}
	while (__atomic_load_n(&lv2_wait_late_done, __ATOMIC_ACQUIRE) == 1u)
		LV2_SC(sys_timer_usleep, 100u);
	return lv2_wait_late_ns;
}

static uint8_t never_changed(const void *what, uint32_t was)
{
	(void)what;
	(void)was;
	return 0u;
}

void CTIL_N(host_wait_run)(uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end;
	(void)mhz;
	if (way == 1 || way < 1 || way > 5) {
		CTIL_N(host_sleep_usec)((ns + 999u) / 1000u);
		return;
	}
	end = ctil_wait_end(lv2_ticks(), ns, lv2_tick_hz);
	if (way == 4 || way == 5) {
		uint64_t late = CTIL_N(host_wait_late)();
		if (ns > late)
			CTIL_N(host_sleep_usec)((ns - late) / 1000u);
	}
	ctil_wait_loop(never_changed, NULL, 0, end, lv2_ticks);
}

/* a word of guest memory that no host address has as a whole */
static uint8_t guest_word_changed(const void *ea, uint32_t was)
{
	return CTIL_N(host_mem_read32)(*(const uint32_t *)ea) != was;
}

uint8_t CTIL_N(host_wait_word)(uint32_t ea, uint32_t expected, uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end;
	if (CTIL_N(host_mem_read32)(ea) != expected)
		return 1u;
	if (ns == 0u)
		return 0u;
	if (way == 1u || way < 1u || way > 5u || mhz == 0u) {
		CTIL_N(host_sleep_usec)((ns + 999u) / 1000u);
		return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
	}
	end = ctil_wait_end(lv2_ticks(), ns, lv2_tick_hz);
	if ((ea & 3u) == 0u && CTIL_MEM_FITS(ea, 4u)) {
		uint8_t *sp = CTIL_N(mem_span)(ea, 4u);
		if (CTIL_MEM_SPAN_OK(sp))
			return ctil_wait_loop(ctil_wait_word_changed, sp, CTIL_MEM_BE32(expected), end, lv2_ticks);
	}
	return ctil_wait_loop(guest_word_changed, &ea, expected, end, lv2_ticks);
}

/* ---- /dev/ntsync multi-object syncpoints: none on LV2 ---- */

uint8_t CTIL_N(host_ntsync_avail)(void) { return 0; }
int32_t CTIL_N(host_ntsync_event_create)(uint8_t manual, uint8_t signaled)
{
	(void)manual;
	(void)signaled;
	return -1;
}
int32_t CTIL_N(host_ntsync_sem_create)(uint32_t count, uint32_t max_count)
{
	(void)count;
	(void)max_count;
	return -1;
}
int32_t CTIL_N(host_ntsync_close)(int32_t handle) { (void)handle; return -1; }
int32_t CTIL_N(host_ntsync_event_set)(int32_t handle) { (void)handle; return -1; }
int32_t CTIL_N(host_ntsync_event_reset)(int32_t handle) { (void)handle; return -1; }
int32_t CTIL_N(host_ntsync_sem_release)(int32_t handle, uint32_t count)
{
	(void)handle;
	(void)count;
	return -1;
}
int32_t CTIL_N(host_ntsync_wait)(uint8_t wait_all, int32_t h0, int32_t h1, int32_t h2, int32_t h3, uint32_t count,
				 uint64_t timeout_us)
{
	(void)wait_all;
	(void)h0;
	(void)h1;
	(void)h2;
	(void)h3;
	(void)count;
	(void)timeout_us;
	return -2;
}

/* ---- memory ---- */

#define PAGE_1M 0x400u  /* SYS_MEMORY_PAGE_SIZE_1M and _64K (src/sys/ps3/lv2/lv2.lisp) */
#define PAGE_64K 0x200u
static uint64_t guest_page_bytes = 1u << 20;
uint64_t CTIL_N(host_page_size)(void) { return guest_page_bytes; }
#define ACCESS_ANY 0xFu /* SYS_MEMORY_ACCESS_RIGHT_ANY */
/* SPU threads may cause page faults too: LV2 watches no area that they may enter and that does not say so (a PS3 of 4.92,
 * tests/lv2/fault.c). They may enter this one, so that a kit's SPU programs can read guest memory */
#define FAULTS_SPU 0x10000u
#define PROT_RW 0x40000u
#define NO_SHM_KEY 0xFFFF000000000000ull
#define AREA_UNIT 0x10000000u /* an area's size and place are whole 256 MiB */
#define MIB 0x100000u

void *lv2_alloc(uint32_t bytes, int64_t *error)
{
	uint32_t at = 0;
	*error = LV2_CALL(0, "the resolute's own memory", sys_memory_allocate,
			  ((uint64_t)bytes + 0xFFFFu) & ~(uint64_t)0xFFFFu, PAGE_64K, lv2_ptr(&at));
	if (*error)
		return NULL;
	return memset((void *)(uintptr_t)at, 0, bytes);
}

static const struct mem_part {
	uint32_t at, mib;
} mem_parts[] = { CTIL_LV2_PARTS };
#define MEM_PARTS (sizeof mem_parts / sizeof mem_parts[0])
static uint32_t mem_area;
static uint32_t mem_part_ids[MEM_PARTS];

static void say_free(void)
{
	struct {
		uint32_t total, free;
	} info = { 0, 0 };
	if (LV2_CALL(0, "how much memory is free", sys_memory_get_user_memory_size, lv2_ptr(&info)))
		return;
	lv2_puts(CTIL_NAME ": LV2 has ");
	put_num(info.free >> 10, 10, 1);
	lv2_puts(" KiB free of ");
	put_num(info.total >> 10, 10, 1);
	lv2_putc('\n');
}

/* the window's area, in pages of PAGE, and memory behind each part -> its address, or 0 with all of it given back.
 * The memory is mapped with 334, which takes the address: 337, PSL1GHT's, looks for a free one itself */
static uint32_t mem_map(uint32_t page)
{
	uint32_t area = 0, id[MEM_PARTS], got, i;
	uint64_t size = (CTIL_MEM_SIZE + AREA_UNIT - 1) / AREA_UNIT * AREA_UNIT;
	if (LV2_CALL(0, "guest memory's addresses", sys_mmapper_allocate_address, size,
		     page | ACCESS_ANY | FAULTS_SPU, AREA_UNIT, lv2_ptr(&area)))
		return 0;
	for (got = 0; got < MEM_PARTS; got++) {
		const struct mem_part *p = &mem_parts[got];
		if (LV2_CALL(0, "a part of guest memory", sys_mmapper_allocate_shared_memory, NO_SHM_KEY,
			     (uint64_t)p->mib * MIB, page, lv2_ptr(&id[got])))
			break;
		if (LV2_CALL(0, "a part of guest memory", sys_mmapper_map_shared_memory, area + p->at, id[got],
			     PROT_RW)) {
			LV2_CALL(0, "a part of guest memory", sys_mmapper_free_shared_memory, id[got]);
			break;
		}
	}
	if (got == MEM_PARTS) {
		for (i = 0; i < MEM_PARTS; i++)
			mem_part_ids[i] = id[i];
		return area;
	}
	lv2_puts(CTIL_NAME ": that is the part of ");
	put_num(mem_parts[got].mib, 10, 1);
	lv2_puts(" MiB at offset ");
	put_num(mem_parts[got].at, 16, 8);
	lv2_putc('\n');
	say_free();
	for (i = 0; i < got; i++) {
		uint32_t gone = 0;
		LV2_CALL(0, "a part of guest memory", sys_mmapper_unmap_shared_memory, area + mem_parts[i].at,
			 lv2_ptr(&gone));
		LV2_CALL(0, "a part of guest memory", sys_mmapper_free_shared_memory, id[i]);
	}
	LV2_CALL(0, "guest memory's addresses", sys_mmapper_free_address, area);
	return 0;
}

static void mem_watch_start(uint32_t area);

static void mem_wait_room(void)
{
	uint64_t need = 0, want;
	uint32_t i, waited = 0;
	struct {
		uint32_t total, free;
	} info = { 0, 0 };
	for (i = 0; i < MEM_PARTS; i++)
		need += (uint64_t)mem_parts[i].mib * MIB;
	want = need + 8u * MIB;
	/* On back-to-back title transitions, VSH/webMAN may still be reclaiming pages from the previous process.
	 * Wait briefly (up to 2 s in 100 ms steps) if free user RAM is transiently below guest parts + 8 MiB headroom. */
	while (waited < 20u) {
		if (LV2_SC(sys_memory_get_user_memory_size, lv2_ptr(&info)) != 0 || (uint64_t)info.free >= want)
			break;
		LV2_SC(sys_timer_usleep, 100000u);
		waited++;
	}
	if (waited) {
		lv2_puts(CTIL_NAME ": waited ");
		put_num((uint64_t)waited * 100u, 10, 1);
		lv2_puts(" ms for LV2 memory (");
		put_num(info.free >> 10, 10, 1);
		lv2_puts(" KiB free, want ");
		put_num(want >> 10, 10, 1);
		lv2_puts(" KiB)\n");
		log_sync();
	}
}

static void mem_init(void)
{
	const char *page = " in pages of 1 MiB";
	uint32_t area, i;
	start_step("wait for guest memory\n");
	mem_wait_room();
	guest_page_bytes = 1u << 20;
	start_step("map 1 MiB pages\n");
	area = mem_map(PAGE_1M);
	if (!area) {
		page = " in pages of 64 KiB, for LV2 gave none of 1 MiB";
		guest_page_bytes = 64u << 10;
		start_step("map 64 KiB pages\n");
		area = mem_map(PAGE_64K);
		if (!area)
			lv2_fatal("LV2 gives no guest memory, neither in pages of 1 MiB nor of 64 KiB", "mem_init");
	}
	lv2_puts(CTIL_NAME ": guest memory is at ");
	put_num(area, 16, 8);
	lv2_puts(page);
	lv2_putc('\n');
	say_free();
	mem_area = area;
	CTIL_N(mem) = (uint8_t *)(uintptr_t)area;
	start_step("clear guest memory\n");
	for (i = 0; i < MEM_PARTS; i++)
		memset(CTIL_N(mem) + mem_parts[i].at, 0, (size_t)mem_parts[i].mib * MIB);
	start_step("page fault watch\n");
	mem_watch_start(area);
}

/* -- the watch: LV2 stops a thread that touches an address of the area with no memory behind it and sends an event;
 * the watching thread takes it and says the last words. The event (its key, the address, the thread, the cause) and
 * a stopped thread's registers are [RPCS3]'s, lv2/sys_mmapper.h and lv2/sys_ppu_thread.h (facts only) -- */

#define FAULT_KEY 0xFFFE000000000000ull
static uint32_t watch_queue;
/* what STOOD-STILL asks of this thread: where is the main one? */
enum { ASK_NONE, ASK_OPEN, ASK_TAKEN, ASK_OVER };
static uint32_t where_asked;

struct fault_context { /* sys_ppu_thread_icontext_t */
	uint64_t gpr[32];
	uint32_t cr, pad;
	uint64_t xer, lr, ctr, pc;
};

static uint64_t lv2_prof_read_u64(void *ctx, uint64_t addr)
{
	(void)ctx;
	return *(const uint64_t *)(uintptr_t)addr;
}

static void prof_io_enter(const void *p, uint64_t n)
{
	uint32_t st;
	if (!__atomic_load_n(&prof_active, __ATOMIC_ACQUIRE) || thread_storage() != main_storage)
		return;
	__atomic_fetch_add(&prof_io_busy, 1u, __ATOMIC_SEQ_CST);
	/* Wait for any in-flight unmap (PROF_ARMING) or remap (PROF_RECOVERING) to settle before touching guest RAM */
	for (;;) {
		st = __atomic_load_n(&prof_state, __ATOMIC_SEQ_CST);
		if (st != PROF_ARMING && st != PROF_RECOVERING)
			break;
		LV2_SC(sys_timer_usleep, 100u);
	}
	if (n && mem_area && st == PROF_ARMED) {
		uint64_t a = (uint64_t)(uintptr_t)p;
		uint64_t lo = (uint64_t)mem_area + mem_parts[0].at;
		uint64_t hi = lo + (uint64_t)mem_parts[0].mib * MIB;
		if (a < hi && a + n > lo)
			(void)*(const volatile uint8_t *)(uintptr_t)(a >= lo ? a : lo);
	}
}

static void prof_io_leave(void)
{
	if (__atomic_load_n(&prof_active, __ATOMIC_ACQUIRE) && thread_storage() == main_storage)
		__atomic_fetch_sub(&prof_io_busy, 1u, __ATOMIC_SEQ_CST);
}

static void prof_say_armed(void)
{
	lv2_puts(CTIL_NAME ": profile armed at ");
	put_num(prof_period_us, 10, 1);
	lv2_puts(" us (stack=[");
	put_num(main_stack_lo, 16, 8);
	lv2_putc(',');
	put_num(main_stack_hi, 16, 8);
	lv2_puts(") part0=[");
	put_num(mem_area + mem_parts[0].at, 16, 8);
	lv2_putc(',');
	put_num(mem_area + mem_parts[0].at + mem_parts[0].mib * MIB, 16, 8);
	lv2_puts(") id=");
	put_num(mem_part_ids[0], 16, 8);
	lv2_puts(")\n");
	log_sync();
}

static void prof_arm_tick(void)
{
	uint32_t expected = PROF_IDLE;
	uint64_t now;
	if (!mem_area || __atomic_load_n(&prof_stalled, __ATOMIC_ACQUIRE))
		return;
	now = lv2_usec();
	if (__atomic_compare_exchange_n(&prof_state, &expected, PROF_ARMING, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) {
		uint32_t gone = 0;
		int64_t rc;
		if (__atomic_load_n(&prof_io_busy, __ATOMIC_SEQ_CST) != 0) {
			__atomic_store_n(&prof_state, PROF_IDLE, __ATOMIC_SEQ_CST);
			return;
		}
		__atomic_store_n(&prof_armed_since_us, now, __ATOMIC_RELEASE);
		__atomic_fetch_add(&prof_ticks, 1u, __ATOMIC_RELAXED);
		rc = LV2_SC(sys_mmapper_unmap_shared_memory, mem_area + mem_parts[0].at, lv2_ptr(&gone));
		__atomic_store_n(&prof_last_unmap_rc, rc, __ATOMIC_RELAXED);
		/* mem_watch always waits for PROF_ARMING to finish before mapping, so this store never collides */
		__atomic_store_n(&prof_state, rc == 0 ? PROF_ARMED : PROF_IDLE, __ATOMIC_SEQ_CST);
	} else if (expected == PROF_ARMED) {
		uint64_t since = __atomic_load_n(&prof_armed_since_us, __ATOMIC_ACQUIRE);
		__atomic_fetch_add(&prof_data.non_gmem_ticks, 1u, __ATOMIC_RELAXED);
		/* Periodic safety remap if main has not touched guest RAM for >= 1 s (e.g. RSX window open):
		 * remap cleanly back to PROF_IDLE and let the next tick arm again; only disable if remap fails. */
		if (since && now > since && now - since >= 1000000ull) {
			uint32_t cur = PROF_ARMED;
			if (__atomic_compare_exchange_n(&prof_state, &cur, PROF_RECOVERING, 0, __ATOMIC_SEQ_CST,
							__ATOMIC_SEQ_CST)) {
				int64_t hmap = LV2_SC(sys_mmapper_map_shared_memory, mem_area + mem_parts[0].at,
						      mem_part_ids[0], PROT_RW);
				__atomic_store_n(&prof_last_map_rc, hmap, __ATOMIC_RELAXED);
				__atomic_store_n(&prof_armed_since_us, 0ull, __ATOMIC_RELEASE);
				if (hmap != 0) {
					__atomic_store_n(&prof_stalled, 1u, __ATOMIC_SEQ_CST);
					lv2_puts(CTIL_NAME ": profile: idle remap failed: rc=");
					put_num((uint64_t)hmap, 16, 16);
					lv2_putc('\n');
					log_sync();
				} else {
					__atomic_fetch_add(&prof_idle_remaps, 1u, __ATOMIC_RELAXED);
					__atomic_store_n(&prof_state, PROF_IDLE, __ATOMIC_SEQ_CST);
				}
			}
		}
	}
}

static void put_pct(uint32_t count, uint32_t total)
{
	uint32_t t = prof_pct_tenths(count, total);
	put_num(t / 10u, 10, 1);
	lv2_putc('.');
	put_num(t % 10u, 10, 1);
	lv2_putc('%');
}

static void prof_say_pc_where(uint64_t pc)
{
	if (prof_in_cc(&prof_data, pc)) {
		uint32_t off = (uint32_t)(pc - prof_data.cc_lo);
		uint32_t blk_at = 0, blk_len = 0, kind = 0;
		uint64_t gpc = 0;
		if (lv2_code_prof_lookup)
			kind = lv2_code_prof_lookup(off, &blk_at, &blk_len, &gpc);
		if (kind == 2u) {
			uint32_t stub_off = (uint32_t)(pc - prof_data.cc_blocks_end);
			lv2_puts("cc stub+");
			put_num(stub_off, 16, 4);
		} else {
			lv2_puts("cc+");
			put_num(off, 16, 8);
			if (kind == 1u) {
				lv2_puts(" blk ");
				put_num(blk_at, 16, 8);
				lv2_putc('+');
				put_num(off - blk_at, 16, 4);
				lv2_putc('/');
				put_num(blk_len, 16, 4);
				if (gpc) {
					lv2_puts(" guest=");
					put_num(gpc, 16, 8);
				}
			}
		}
	} else {
		lv2_puts("host");
	}
}

static void prof_finish_and_dump(void)
{
	static struct prof_entry top[PROF_TOP_N];
	uint32_t expected = PROF_ARMED;
	uint32_t n, i, outside = 0, total = 0;
	uint64_t el_us = 0, us_per_s = 0, us_per_t = 0;
	__atomic_store_n(&prof_active, 0u, __ATOMIC_RELEASE);
	if (__atomic_compare_exchange_n(&prof_state, &expected, PROF_RECOVERING, 0, __ATOMIC_SEQ_CST,
					__ATOMIC_SEQ_CST)) {
		int64_t mrc = LV2_SC(sys_mmapper_map_shared_memory, mem_area + mem_parts[0].at, mem_part_ids[0], PROT_RW);
		__atomic_store_n(&prof_last_map_rc, mrc, __ATOMIC_RELAXED);
		__atomic_store_n(&prof_state, PROF_IDLE, __ATOMIC_SEQ_CST);
	}
	prof_data.end_us = lv2_usec();
	prof_cadence(&prof_data, &el_us, &us_per_s, &us_per_t);
	total = prof_data.samples;

	lv2_puts(CTIL_NAME ": profile: cadence requested=");
	put_num(prof_data.period_us, 10, 1);
	lv2_puts(" us, elapsed=");
	put_num(el_us / 1000u, 10, 1);
	lv2_puts(" ms, samples=");
	put_num(total, 10, 1);
	lv2_puts(", non_gmem_ticks=");
	put_num(prof_data.non_gmem_ticks, 10, 1);
	lv2_puts(", actual_us_per_sample=");
	put_num(us_per_s, 10, 1);
	lv2_puts(", actual_us_per_tick=");
	put_num(us_per_t, 10, 1);
	lv2_puts(", arming_waits=");
	put_num(__atomic_load_n(&prof_arming_waits, __ATOMIC_RELAXED), 10, 1);
	lv2_puts(", idle_remaps=");
	put_num(__atomic_load_n(&prof_idle_remaps, __ATOMIC_RELAXED), 10, 1);
	lv2_puts(", ctx_errors=");
	put_num(prof_data.ctx_errors, 10, 1);
	lv2_putc('\n');

	lv2_puts(CTIL_NAME ": profile: regions total=");
	put_num(total, 10, 1);
	lv2_puts(" (");
	put_pct(total, total);
	lv2_puts("): host=");
	put_num(prof_data.host_samples, 10, 1);
	lv2_puts(" (");
	put_pct(prof_data.host_samples, total);
	lv2_puts("), codecache=");
	put_num(prof_data.cc_samples, 10, 1);
	lv2_puts(" (");
	put_pct(prof_data.cc_samples, total);
	lv2_puts(": blocks=");
	put_num(prof_data.cc_samples - prof_data.cc_stub_samples, 10, 1);
	lv2_puts(", stubs=");
	put_num(prof_data.cc_stub_samples, 10, 1);
	lv2_puts(")\n");

	n = prof_top(&prof_data.self_pc, top, PROF_TOP_N, &outside);
	lv2_puts(CTIL_NAME ": profile: self-pc top ");
	put_num(n, 10, 1);
	lv2_puts(" of ");
	put_num(prof_data.self_pc.total, 10, 1);
	lv2_puts(" samples (unique=");
	put_num(prof_data.self_pc.used, 10, 1);
	lv2_puts(", overflow=");
	put_num(prof_data.self_pc.overflow, 10, 1);
	lv2_puts("):\n");
	for (i = 0; i < n; i++) {
		lv2_puts("  ");
		put_num(top[i].key, 16, 8);
		lv2_puts("  ");
		put_num(top[i].count, 10, 1);
		lv2_puts("  ");
		put_pct(top[i].count, prof_data.self_pc.total);
		lv2_puts("  ");
		prof_say_pc_where(top[i].key);
		lv2_putc('\n');
	}
	lv2_puts("  other     ");
	put_num(outside, 10, 1);
	lv2_puts("  ");
	put_pct(outside, prof_data.self_pc.total);
	lv2_puts("  (outside top ");
	put_num(PROF_TOP_N, 10, 1);
	lv2_puts(", overflow=");
	put_num(prof_data.self_pc.overflow, 10, 1);
	lv2_puts(")\n");
	lv2_puts("  TOTAL     ");
	put_num(prof_data.self_pc.total, 10, 1);
	lv2_puts("  ");
	put_pct(prof_data.self_pc.total, prof_data.self_pc.total);
	lv2_putc('\n');

	n = prof_top(&prof_data.caller_pc, top, PROF_TOP_N, &outside);
	lv2_puts(CTIL_NAME ": profile: caller-pc top ");
	put_num(n, 10, 1);
	lv2_puts(" of ");
	put_num(total, 10, 1);
	lv2_puts(" samples (chained=");
	put_num(prof_data.caller_pc.total, 10, 1);
	lv2_puts(", no_chain=");
	put_num(prof_data.no_chain, 10, 1);
	lv2_puts(", chain_frames=");
	put_num(prof_data.chain_frames, 10, 1);
	lv2_puts(", unique=");
	put_num(prof_data.caller_pc.used, 10, 1);
	lv2_puts(", overflow=");
	put_num(prof_data.caller_pc.overflow, 10, 1);
	lv2_puts("):\n");
	for (i = 0; i < n; i++) {
		lv2_puts("  ");
		put_num(top[i].key, 16, 8);
		lv2_puts("  ");
		put_num(top[i].count, 10, 1);
		lv2_puts("  ");
		put_pct(top[i].count, total);
		lv2_puts("  ");
		prof_say_pc_where(top[i].key);
		lv2_putc('\n');
	}
	lv2_puts("  other     ");
	put_num(outside, 10, 1);
	lv2_puts("  ");
	put_pct(outside, total);
	lv2_puts("  (outside top ");
	put_num(PROF_TOP_N, 10, 1);
	lv2_puts(", overflow=");
	put_num(prof_data.caller_pc.overflow, 10, 1);
	lv2_puts(")\n");
	lv2_puts("  no_chain  ");
	put_num(prof_data.no_chain, 10, 1);
	lv2_puts("  ");
	put_pct(prof_data.no_chain, total);
	lv2_puts("  (invalid or mid-prologue backchain)\n");
	lv2_puts("  TOTAL     ");
	put_num(total, 10, 1);
	lv2_puts("  ");
	put_pct(total, total);
	lv2_putc('\n');
}

static void mem_watch(void *arg)
{
	static struct fault_context ctx;
	struct lv2_regs e;
	(void)arg;
	for (;;) {
		do {
			e = (struct lv2_regs){ .r3 = watch_queue };
			lv2_sc_regs(LV2_NR_sys_event_queue_receive, &e);
			if (e.r3)
				return; /* the queue is gone: the process ends */
		} while (e.r4 != FAULT_KEY);
		if (__atomic_load_n(&where_asked, __ATOMIC_ACQUIRE) != ASK_NONE) {
			uint32_t open = ASK_OPEN;
			if (!__atomic_compare_exchange_n(&where_asked, &open, ASK_TAKEN, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE))
				return; /* too late: STOOD-STILL is at the end already */
			lv2_puts(CTIL_NAME ": it still touches guest memory, now offset ");
			put_num((uint32_t)e.r5 - lv2_ptr(CTIL_N(mem)), 16, 8);
			lv2_putc('\n');
			break;
		}
		if (__atomic_load_n(&prof_active, __ATOMIC_ACQUIRE) && (e.r6 >> 32) == 0) {
			uint32_t addr = (uint32_t)e.r5;
			uint32_t lo = mem_area + mem_parts[0].at;
			uint32_t hi = lo + mem_parts[0].mib * MIB;
			if (addr >= lo && addr < hi) {
				uint32_t st = __atomic_load_n(&prof_state, __ATOMIC_SEQ_CST);
				__atomic_fetch_add(&prof_evts, 1u, __ATOMIC_RELAXED);
				/* On real Cell LV2, sys_mmapper_unmap_shared_memory unmaps pages non-atomically, so
				 * main can fault while watch is still inside unmap (PROF_ARMING). Yield until watch
				 * finishes unmap and publishes PROF_ARMED (or PROF_IDLE on unmap error) so map never
				 * collides with an in-flight unmap. */
				if (st == PROF_ARMING) {
					int w;
					__atomic_fetch_add(&prof_arming_waits, 1u, __ATOMIC_RELAXED);
					for (w = 0; w < 10000 && st == PROF_ARMING; w++) {
						LV2_SC(sys_timer_usleep, 50u);
						st = __atomic_load_n(&prof_state, __ATOMIC_SEQ_CST);
					}
					if (st == PROF_ARMING)
						lv2_puts(CTIL_NAME ": profile: timed out waiting for ARMING -> ARMED\n");
				}
				if (st == PROF_ARMED &&
				    __atomic_compare_exchange_n(&prof_state, &st, PROF_RECOVERING, 0, __ATOMIC_SEQ_CST,
								__ATOMIC_SEQ_CST)) {
					int64_t crc, mrc, rrc;
					uint32_t tid = (uint32_t)e.r6;
					__atomic_store_n(&prof_last_tid, tid, __ATOMIC_RELEASE);
					crc = LV2_SC(sys_ppu_thread_get_page_fault_context, tid, lv2_ptr(&ctx));
					__atomic_store_n(&prof_last_ctx_rc, crc, __ATOMIC_RELAXED);
					if (crc == 0)
						prof_record(&prof_data, ctx.pc, ctx.gpr[1], lv2_prof_read_u64, NULL);
					else
						prof_data.ctx_errors++;
					mrc = LV2_SC(sys_mmapper_map_shared_memory, lo, mem_part_ids[0], PROT_RW);
					__atomic_store_n(&prof_last_map_rc, mrc, __ATOMIC_RELAXED);
					if (mrc != 0) {
						lv2_puts(CTIL_NAME ": profile: remap failed: rc=");
						put_num((uint64_t)mrc, 16, 16);
						lv2_putc('\n');
					} else {
						__atomic_store_n(&prof_armed_since_us, 0ull, __ATOMIC_RELEASE);
						__atomic_store_n(&prof_state, PROF_IDLE, __ATOMIC_SEQ_CST);
						rrc = LV2_SC(sys_ppu_thread_recover_page_fault, tid);
						__atomic_store_n(&prof_last_recover_rc, rrc, __ATOMIC_RELAXED);
						if (rrc == 0)
							continue;
						lv2_puts(CTIL_NAME ": profile: recover failed: rc=");
						put_num((uint64_t)rrc, 16, 16);
						lv2_putc('\n');
					}
				}
			}
		}
		/* genuine unmapped guest memory fault: the thread is stopped, so the console is this one's */
		CTIL_N(host_console_error)(1);
		CTIL_N(host_fresh_line)();
		lv2_puts(CTIL_NAME ": guest memory offset ");
		put_num((uint32_t)e.r5 - lv2_ptr(CTIL_N(mem)), 16, 8);
		lv2_puts(" has no memory behind it (address ");
		put_num((uint32_t)e.r5, 16, 8);
		lv2_puts(")\n");
		if (__atomic_load_n(&prof_active, __ATOMIC_ACQUIRE)) {
			lv2_puts(CTIL_NAME ": profile diag: r4=");
			put_num(e.r4, 16, 16);
			lv2_puts(" r5=");
			put_num(e.r5, 16, 16);
			lv2_puts(" r6=");
			put_num(e.r6, 16, 16);
			lv2_puts(" r7=");
			put_num(e.r7, 16, 16);
			lv2_putc('\n');
			lv2_puts(CTIL_NAME ": profile diag: state=");
			put_num(__atomic_load_n(&prof_state, __ATOMIC_SEQ_CST), 10, 1);
			lv2_puts(" samples=");
			put_num(prof_data.samples, 10, 1);
			lv2_puts(" ctx_errors=");
			put_num(prof_data.ctx_errors, 10, 1);
			lv2_puts(" part0=[");
			put_num(mem_area + mem_parts[0].at, 16, 8);
			lv2_putc(',');
			put_num(mem_area + mem_parts[0].at + mem_parts[0].mib * MIB, 16, 8);
			lv2_puts(")\n");
			lv2_puts(CTIL_NAME ": profile diag: unmap_rc=");
			put_num((uint64_t)__atomic_load_n(&prof_last_unmap_rc, __ATOMIC_RELAXED), 16, 16);
			lv2_puts(" map_rc=");
			put_num((uint64_t)__atomic_load_n(&prof_last_map_rc, __ATOMIC_RELAXED), 16, 16);
			lv2_puts(" ctx_rc=");
			put_num((uint64_t)__atomic_load_n(&prof_last_ctx_rc, __ATOMIC_RELAXED), 16, 16);
			lv2_puts(" rec_rc=");
			put_num((uint64_t)__atomic_load_n(&prof_last_recover_rc, __ATOMIC_RELAXED), 16, 16);
			lv2_putc('\n');
		}
		break;
	}
	if (!LV2_CALL(0, "the stopped thread's registers", sys_ppu_thread_get_page_fault_context, (uint32_t)e.r6,
		      lv2_ptr(&ctx))) {
		lv2_puts(CTIL_NAME ": the access is at ");
		put_num(ctx.pc, 16, 8);
		lv2_puts(", its return address ");
		put_num(ctx.lr, 16, 8);
		lv2_putc('\n');
		say_calls(ctx.gpr[1]);
	}
	say_when();
	die();
}

static void mem_watch_start(uint32_t area)
{
	struct {
		uint32_t protocol;
		int32_t type;
		char name[8];
	} a = { .protocol = 2, .type = 1 /* a PPU thread receives */, .name = "memhole" };
	uint64_t id = 0;
	/* LV2 may refuse it: the run goes on without */
	if (LV2_CALL(0, "the watch on guest memory", sys_event_queue_create, lv2_ptr(&watch_queue), lv2_ptr(&a), 0, 4) ||
	    LV2_CALL(0, "the watch on guest memory", sys_mmapper_enable_page_fault_notification, area, watch_queue) ||
	    lv2_thread_start(&id, mem_watch, NULL, 0, 0x4000, "memhole"))
		lv2_puts(CTIL_NAME ": no watch: an access where guest memory has no part ends the run with no word\n");
	else
		mem_watched = 1;
}

/* the end of a run with no sign of life for US. LV2 tells nobody another thread's registers but for one that a page fault
 * stopped, so guest memory is taken away: a main thread that still touches it stops there, and MEM_WATCH says where and
 * ends the program. One that touches none in 200 ms waits in a call or goes round in code of the host's own */
static void stood_still(uint64_t us)
{
	uint32_t i;
	last_start(); /* first: what comes now may hang as the run does */
	CTIL_N(host_console_error)(1);
	CTIL_N(host_fresh_line)();
	lv2_puts(CTIL_NAME ": the run stood still for ");
	put_num(us / 1000000u, 10, 1);
	lv2_puts(" s, so it ends here (--hang-guard); its last sign of life came from ");
	put_num(beat_from, 16, 8);
#ifdef CTIL_HAVE_HOST_VAR_RUN_FRAMES
	lv2_puts(", its last frame was ");
	put_num(CTIL_N(run_frames), 10, 1);
#endif
	lv2_putc('\n');
	log_sync();
	if (mem_watched) {
		uint32_t open = ASK_OPEN;
		__atomic_store_n(&where_asked, ASK_OPEN, __ATOMIC_RELEASE);
		for (i = 0; i < MEM_PARTS; i++) {
			uint32_t gone = 0;
			LV2_CALL(i == 0 && __atomic_load_n(&prof_active, __ATOMIC_ACQUIRE) ? LV2_EINVAL : 0,
				 "guest memory, to see who touches it",
				 sys_mmapper_unmap_shared_memory, lv2_ptr(CTIL_N(mem)) + mem_parts[i].at, lv2_ptr(&gone));
		}
		LV2_SC(sys_timer_usleep, 200000u);
		if (!__atomic_compare_exchange_n(&where_asked, &open, ASK_OVER, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE))
			return; /* MEM_WATCH has it */
		lv2_puts(CTIL_NAME ": it touches no guest memory: it waits in a call, or goes round in the host's own code\n");
	}
	say_when();
	die();
}

/* ---- the command line: xspe.txt's options, then LV2's (conhost.h) ---- */

static const char *program = "";

static int parse_u32(const char *s, uint32_t *out)
{
	uint64_t v = 0;
	if (!s || !*s)
		return -1;
	for (; *s; s++) {
		if (*s < '0' || *s > '9')
			return -1;
		v = v * 10u + (uint64_t)(*s - '0');
		if (v > 0xFFFFFFFFu)
			return -1;
	}
	*out = (uint32_t)v;
	return 0;
}

/* the watching thread's options, N or =N, taken out of args[] (xspe.txt's and the system's) before the machine sees them */
static void args_watch(void)
{
	static const struct {
		const char *name;
		uint32_t *val;
		int is_profile;
	} opts[] = {
		{ "--rsx-watchdog", &watchdog_secs, 0 },
		{ "--hang-guard", &guard_secs, 0 },
		{ "--profile", &prof_period_us, 1 },
	};
	uint32_t i = 0, out = 0, k;
	while (i < args_n && strcmp(args[i], "--")) {
		const char *a = args[i++], *val = NULL;
		size_t n = 0;
		for (k = 0; k < sizeof opts / sizeof opts[0]; k++) {
			n = strlen(opts[k].name);
			if (!strncmp(a, opts[k].name, n) && (a[n] == 0 || a[n] == '='))
				break;
		}
		if (k == sizeof opts / sizeof opts[0]) {
			args[out++] = a;
			continue;
		}
		if (a[n] == '=')
			val = a + n + 1;
		else if (i < args_n)
			val = args[i++];
		if (opts[k].is_profile) {
			uint32_t v = 0;
			if (parse_u32(val, &v) != 0 || (v > 1u && (v < PROF_MIN_PERIOD_US || v > PROF_MAX_PERIOD_US))) {
				lv2_puts(CTIL_NAME ": --profile takes 0 (off), 1 (2000 us), or 100..1000000 us, not \"");
				lv2_puts(val ? val : "");
				lv2_puts("\": it is ");
				put_num(prof_period_us, 10, 1);
				lv2_putc('\n');
			} else {
				prof_period_us = v == 1u ? PROF_DEFAULT_PERIOD_US : v;
			}
		} else if (parse_u32(val, opts[k].val) != 0) {
			lv2_puts(CTIL_NAME ": ");
			lv2_puts(opts[k].name);
			lv2_puts(" takes seconds (0: off), not \"");
			lv2_puts(val ? val : "");
			lv2_puts("\": it is ");
			put_num(*opts[k].val, 10, 1);
			lv2_putc('\n');
		} else if (opts[k].val == &guard_secs) {
			guard_given = 1;
		}
	}
	while (i < args_n)
		args[out++] = args[i++];
	args_n = out;
}

/* a kit that recompiles (codelv2.c is in it) on a system that keeps its code from being written: it interprets, and says why */
extern int lv2_code_kept(void) __attribute__((weak));
static void args_interpret(void)
{
	uint32_t i;
	for (i = 0; i < args_n; i++)
		if (!strcmp(args[i], "--interp"))
			return;
	if (!lv2_code_kept || !lv2_code_kept())
		return;
	lv2_puts(CTIL_NAME ": this system lets no program write code (with PS3HEN a console does), so the recompiler cannot run: "
			   "--interp, the guest's program is interpreted\n");
	arg_add("--interp");
}

static int self_unknown;
static void self_find(int argc, char **argv)
{
	const char *slash = NULL;
	if (argc > 0 && argv[0]) {
#ifdef LV2_PROGRAM
		program = LV2_PROGRAM; /* a test's: the PS3's kit calls every program EBOOT.BIN */
#else
		program = argv[0];
#endif
		slash = strrchr(program, '/');
	}
	if (slash && slash != program && (size_t)(slash - program) < sizeof self_dir) {
		size_t n = strlen(slash + 1);
		memcpy(self_dir, program, (size_t)(slash - program));
		self_dir[slash - program] = 0;
		if (strcmp(slash + 1, "EBOOT.BIN") && n && n < sizeof con_name) {
			lv2_second = strcmp(slash + 1, menu_name) != 0;
			strcpy(con_name, slash + 1);
			if (n > 5 && !strcmp(con_name + n - 5, ".self"))
				con_name[n - 5] = 0;
		}
		return;
	}
	strcpy(self_dir, DIR_TMP);
	self_unknown = 1;
}

#ifdef CTIL_LV2_LISP_HOST
/* what src/os/lv2/host.lisp, which has these functions in Lisp, calls */

/* the argument block (src/core/kmd.lisp): an argument that LV2 writes through points into it */
static _Alignas(16) uint8_t arg_block[4096];

static uint8_t *arg_at(uint32_t off, uint32_t bytes)
{
	if (off > sizeof arg_block || bytes > sizeof arg_block - off)
		lv2_fatal("an argument block access past its end", "arg_at");
	return arg_block + off;
}

void CTIL_N(host_dev_arg_set64)(uint32_t off, uint64_t v) { memcpy(arg_at(off, 8), &v, 8); }

uint32_t CTIL_N(host_dev_arg_get32)(uint32_t off)
{
	uint32_t v;
	memcpy(&v, arg_at(off, 4), 4);
	return v;
}

uint64_t CTIL_N(host_dev_arg_get64)(uint32_t off)
{
	uint64_t v;
	memcpy(&v, arg_at(off, 8), 8);
	return v;
}

uint64_t CTIL_N(host_dev_arg_addr)(uint32_t off) { return lv2_ptr(arg_at(off, 0)); }

uint64_t CTIL_N(host_dev_guest_addr)(uint32_t ea, uint32_t n)
{
	if (n > CTIL_N(mem_room)(ea))
		CTIL_N(host_mem_outside)(ea);
	return lv2_ptr(CTIL_MEM_PTR(ea));
}

int64_t CTIL_N(host_lv2_answer)(const char *call, uint32_t nr, const char *what, uint32_t expected, int64_t r)
{
	return lv2_answer(call, nr, what, expected, r);
}

static char file_path[PATH_BYTES];

uint32_t CTIL_N(host_lv2_file_path)(uint32_t name, uint32_t len)
{
	char given[PATH_BYTES];
	if (guest_string(name, len, given))
		return 0;
	if (given[0] == '/')
		memcpy(file_path, given, sizeof file_path);
	else if (path_join(file_path, self_dir, given))
		return 0;
	return lv2_ptr(file_path);
}

int32_t CTIL_N(host_lv2_start)(uint32_t path, uint64_t argv)
{
	static char to[PATH_BYTES];
	(void)path; /* FILE_PATH's address */
	memcpy(to, file_path, sizeof to);
	start_other(to, (uint32_t)argv);
	return -1;
}

void CTIL_N(host_lv2_spu_group)(uint32_t id)
{
	lv2_spu_group_set(id);
}

int32_t CTIL_N(host_self_dir)(uint32_t ea, uint32_t max)
{
	size_t n = strlen(self_dir);
	if (n > max || n > CTIL_N(mem_room)(ea))
		return -1;
	CTIL_N(host_mem_put)((const uint8_t *)self_dir, ea, (uint32_t)n);
	return (int32_t)n;
}

int64_t CTIL_N(host_lv2_file_answer)(const char *call, uint32_t nr, uint32_t expected, int64_t r)
{
	return lv2_answer(call, nr, file_path, expected, r);
}
#endif

/* ---- the abstract HID and window states, and what a build with no back end of theirs answers ---- */

uint64_t CTIL_N(hid_clock_ns)(void) { return lv2_tick_hz ? lv2_usec() * 1000u : 0; }

#ifndef CTIL_INPUT_NONE
#define CTIL_INPUT_EXTERN /* padlv2.c's */
#endif
#include "../hid/hid.c"
#include "../window/window.c"
#include "framenone.h"

#define CON_REFUSE(what) REFUSE(what)
#include "connone.h"

/* ---- the start ---- */

/* the generated C's constructors, in their order (lv2.ld): liblv2 runs none */
extern void (*__init_array_start[])(void);
extern void (*__init_array_end[])(void);

int main(int argc, char **argv, char **envp)
{
	void (**f)(void);
	char menu[PATH_BYTES];
	int i;
	(void)envp;
	fp_init();
	main_storage = thread_storage();
	self_find(argc, argv);
	start_open();
	start_step("stack information\n");
	{
		struct {
			uint32_t addr, size;
		} st = { 0, 0 };
		if (LV2_SC(sys_ppu_thread_get_stack_information, lv2_ptr(&st)) == 0 && st.addr && st.size) {
			main_stack_lo = st.addr;
			main_stack_hi = (uint64_t)st.addr + st.size;
		} else {
			uint64_t sp = (uint64_t)(uintptr_t)__builtin_frame_address(0);
			main_stack_hi = (sp + 0xFFFFu) & ~UINT64_C(0xFFFF);
			main_stack_lo = main_stack_hi > 0x100000u ? main_stack_hi - 0x100000u : 0x10000u;
		}
	}
	/* Open and flush xspe.log (and initialise the timebase) BEFORE running __init_array constructors so
	 * any constructor trap or hang still leaves a diagnostic log and never divides by zero in lv2_usec(). */
	start_step("timebase\n");
	lv2_tick_hz = (uint64_t)LV2_SC(sys_time_get_timebase_frequency);
	usec_start = lv2_usec();
	start_step("log rotation and open\n");
	log_open();
	start_step("first TTY and log line\n");
	lv2_puts(CTIL_NAME ": the program is ");
	lv2_puts(program);
	lv2_putc('\n');
	if (self_unknown)
		lv2_puts(CTIL_NAME ": that is no path of LV2's: the options and the files are in " DIR_TMP "\n");
	start_step("free memory\n");
	say_free();
	log_sync();
	start_step("constructors\n");
	for (f = __init_array_start; f < __init_array_end; f++)
		(*f)();
	start_step("options\n");
	args_file();
	for (i = 1; i < argc; i++)
		arg_add(argv[i]);
	args_watch();
	start_step("code permissions\n");
	args_interpret();
	mem_init();
	start_step("watchdog\n");
	watchdog_start();
	start_step("machine entry\n");
	start_close();
	CTIL_N(main)();
	lv2_sched_shutdown();
	watchdog_stop();
	lv2_flush();
	fs_close_all();
	/* (a run that was asked to end has the status of a signal, and nothing is wrong with it) */
	if (lv2_stop && exit_status == 128 + lv2_stop)
		exit_status = 0;
	if (menu_again(menu)) {
		lv2_puts(CTIL_NAME ": the run is over, status ");
		CTIL_N(host_write_host_string)(CTIL_DEC(exit_status));
		lv2_putc('\n');
		start_other(menu, 0); /* back here, the end is the system's menu */
	}
	last_start();
	close_all(0);
	log_end(exit_status);
	return exit_status; /* the process's exit is liblv2's (start.c) */
}
