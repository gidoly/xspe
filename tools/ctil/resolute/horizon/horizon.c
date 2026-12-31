/* horizon.c - the Switch's Horizon under ../console/conhost.h: the console and the log, memory, time, the files of the
 * SD card through fsp-srv, the command line and the end. SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every SVC and every request is <build>/gen/hzsys.h's (tools/horizon/hzgen.lisp, from src/os/horizon): a line
 * HZ_SVC, HZ_IPC or HZ_CONST below asks for one, and no number or place in a message is written here.
 *
 * A console gives a program no options and no terminal. The options are <name>.txt beside the NRO, then the
 * loader's argv; what the run says goes to <name>.log there and to svcOutputDebugString.
 */
#include "horizon.h"

#include <stddef.h>
#include <string.h>

#include "concodes.h"
#include "hzstart.h"
#include "hzsys.h"

HZ_SVC(SetHeapSize);
HZ_SVC(ExitProcess);
HZ_SVC(ReturnFromException);
HZ_SVC(SleepThread);
HZ_SVC(ConnectToNamedPort);
HZ_SVC(OutputDebugString);

HZ_IPC(sm_register, "nn::sm::detail::IUserInterface", "RegisterClient");
HZ_IPC(sm_get_service, "nn::sm::detail::IUserInterface", "GetServiceHandle");
HZ_IPC(fsp_set_process, "nn::fssrv::sf::IFileSystemProxy", "SetCurrentProcess");
HZ_IPC(fsp_open_sd, "nn::fssrv::sf::IFileSystemProxy", "OpenSdCardFileSystem");
HZ_IPC(fs_create_file, "nn::fssrv::sf::IFileSystem", "CreateFile");
HZ_IPC(fs_delete_file, "nn::fssrv::sf::IFileSystem", "DeleteFile");
HZ_IPC(fs_create_dir, "nn::fssrv::sf::IFileSystem", "CreateDirectory");
HZ_IPC(fs_delete_dir, "nn::fssrv::sf::IFileSystem", "DeleteDirectory");
HZ_IPC(fs_rename_file, "nn::fssrv::sf::IFileSystem", "RenameFile");
HZ_IPC(fs_rename_dir, "nn::fssrv::sf::IFileSystem", "RenameDirectory");
HZ_IPC(fs_entry_type, "nn::fssrv::sf::IFileSystem", "GetEntryType");
HZ_IPC(fs_open_file, "nn::fssrv::sf::IFileSystem", "OpenFile");
HZ_IPC(fs_open_dir, "nn::fssrv::sf::IFileSystem", "OpenDirectory");
HZ_IPC(file_read, "nn::fssrv::sf::IFile", "Read");
HZ_IPC(file_write, "nn::fssrv::sf::IFile", "Write");
HZ_IPC(file_flush, "nn::fssrv::sf::IFile", "Flush");
HZ_IPC(file_set_size, "nn::fssrv::sf::IFile", "SetSize");
HZ_IPC(file_get_size, "nn::fssrv::sf::IFile", "GetSize");
HZ_IPC(dir_read, "nn::fssrv::sf::IDirectory", "Read");

HZ_CONST(rc-fs-path-not-found);
HZ_CONST(rc-fs-path-already-exists);
HZ_CONST(rc-fs-directory-not-empty);
HZ_CONST(dir-entry-size);
HZ_CONST(dir-entry-type-at);
HZ_CONST(fs-open-read);
HZ_CONST(fs-open-write);
HZ_CONST(fs-open-append);
HZ_CONST(fs-list-directories);
HZ_CONST(fs-list-files);
HZ_CONST(hbl-entry-size);
HZ_CONST(hbl-flag-mandatory);
HZ_CONST(hbl-rc-module);
HZ_CONST(hbl-rc-key-base);
HZ_CONST(hbl-key-end);
HZ_CONST(hbl-key-main-thread);
HZ_CONST(hbl-key-override-heap);
HZ_CONST(hbl-key-argv);
HZ_CONST(hbl-key-syscall-hint);
HZ_CONST(hbl-key-applet-type);
HZ_CONST(hbl-key-process-handle);
HZ_CONST(path-max);
HZ_CONST(+heap-unit+);
HZ_CONST(rc-not-handled);
HZ_CONST(exc-frame-lr);
HZ_CONST(exc-frame-pc);
HZ_CONST(exc-frame-far);

uint8_t *CTIL_N(mem);
uint8_t *hz_code_source;
uint64_t hz_svc_hint[2] = { UINT64_MAX, UINT64_MAX };

static uint32_t fsp;   /* fsp-srv, 0: none */
static uint32_t sd_fs; /* the SD card's IFileSystem, 0: none */
#define HZ_FILES 64u
static struct {
	uint32_t session;
	int64_t pos;
} hz_files[HZ_FILES];
static char self_dir[HZ_PATH_MAX] = "/switch";
static uint64_t tick_hz;
static int32_t exit_status;
static int has_return; /* the loader goes on when the program returns */

/* ---- the clock: the system counter ---- */

static uint64_t hz_ticks(void)
{
	uint64_t t;
	__asm__ __volatile__("isb\n\tmrs %0, cntpct_el0" : "=r"(t));
	return t;
}

/* ticks * 10^6 / Hz in two parts: no overflow for 2^64 / 10^6 ticks */
uint64_t hz_usec(void)
{
	uint64_t t = hz_ticks();
	return t / tick_hz * 1000000u + t % tick_hz * 1000000u / tick_hz;
}

/* ---- the end ---- */

/* the code's views given back to the heap. A loader cannot go on with a heap that is still lent: then the process ends */
static void code_back(void)
{
#ifndef CTIL_ONE_THREAD
	/* a thread that still runs holds the process: nothing under it is taken away */
	if (has_return && !hz_threads_end())
		has_return = 0;
#endif
#ifdef CTIL_HZ_CODE_MIB
	uint32_t rc = has_return ? hz_code_end() : 0;
	if (rc) {
		has_return = 0;
		hz_say_result("the heap under the code does not come back, so the process ends and not only the program", rc);
	}
#endif
}

/* The loader's process goes on, so what is open stays open there: a file for writing would be locked for the next
 * program. Each way out comes by here, a trap's too, whose guest's files nobody has closed. (The save that such a file
 * was to be is not put in its place: that is host_fs_close's) */
static void (*closers[4])(void);

void hz_closer(void (*close)(void))
{
	uint32_t i;
	for (i = 0; i < sizeof closers / sizeof closers[0]; i++)
		if (!closers[i] || closers[i] == close) {
			closers[i] = close;
			return;
		}
	CTIL_N(trap)("more files hold handles than there is room for", "horizon.c");
}

static void sessions_close(void)
{
	uint32_t h;
	for (h = 0; h < sizeof closers / sizeof closers[0]; h++)
		if (closers[h])
			closers[h]();
	for (h = 0; h < HZ_FILES; h++)
		if (hz_files[h].session)
			hz_session_close(hz_files[h].session);
	if (sd_fs)
		hz_session_close(sd_fs);
	if (fsp)
		hz_session_close(fsp);
}

static __attribute__((noreturn)) void hz_end(int status)
{
	code_back();
	if (has_return) {
		sessions_close();
		hz_return(status);
	}
	for (;;)
		hz_svc_ExitProcess();
}

static __attribute__((noreturn)) void log_end_and_go(int status);
static __attribute__((noreturn)) void hz_fatal(const char *what, const char *where);

/* ---- conhost.h's primitives: the console and the files ---- */

/* said once for each call that fails with a result nobody expects */
static int64_t hz_fs_result(uint32_t rc, const char *what, int32_t quiet);

static int64_t gfs_open(const char *path, uint32_t flags);
static int64_t gfs_close(int32_t fd);
static int64_t gfs_sync(int32_t fd, const char *what);
static int64_t gfs_read(int32_t fd, void *p, uint64_t n);
static int64_t gfs_write(int32_t fd, const void *p, uint64_t n);
static int64_t gfs_seek(int32_t fd, int64_t off, uint32_t whence);
static int64_t gfs_size(int32_t fd);
static int64_t gfs_stat(const char *path, int *is_dir, uint64_t *size, int32_t quiet);
static int64_t gfs_mkdir(const char *path, int32_t quiet);
static int64_t gfs_unlink(const char *path, int32_t quiet);
static int64_t gfs_rename(const char *from, const char *to, int32_t quiet);
static int64_t gfs_opendir(const char *path, uint64_t *dir, int32_t quiet);
static int64_t gfs_readdir(uint64_t dir, char name[256], int *is_dir);
static void gfs_closedir(uint64_t dir);

#define CON_SYSTEM "Horizon"
#define CON_PATH_BYTES HZ_PATH_MAX
#define CON_PATH_DRIVE 0 /* the SD card is the root */
static void con_fatal(const char *what, const char *where) { hz_fatal(what, where); }
static void con_tty(int err, const char *buf, unsigned n)
{
	(void)err;
	hz_svc_OutputDebugString((uintptr_t)buf, n);
}
static uint64_t con_usec(void) { return hz_usec(); }
static const char *con_dir(void) { return self_dir; }

#ifndef CTIL_ONE_THREAD
/* one thread at a time in the console's buffer; a failure of the log is said from inside, so the owner goes on */
static uint32_t con_mutex;
static unsigned con_depth;
#define CON_LOCK()                                                                                                     \
	do {                                                                                                           \
		if (!hz_locked(&con_mutex))                                                                            \
			hz_lock(&con_mutex);                                                                           \
		con_depth++;                                                                                           \
	} while (0)
#define CON_UNLOCK()                                                                                                   \
	do {                                                                                                           \
		if (!--con_depth)                                                                                      \
			hz_unlock(&con_mutex);                                                                         \
	} while (0)
#endif
#include "conhost.h"

#define CON_REFUSE(what)                                                                                               \
	do {                                                                                                           \
		static unsigned said_;                                                                                 \
		text_refuse("Horizon", what, &said_);                                                                  \
	} while (0)
#include "connone.h"

void hz_say_result(const char *what, uint32_t rc)
{
	text_puts(CTIL_NAME ": ");
	text_puts(what);
	text_puts(": Horizon answered ");
	put_num(rc, 16, 8);
	con_putc('\n');
}

static int dying;

static __attribute__((noreturn)) void hz_fatal(const char *what, const char *where)
{
	if (dying++)
		hz_end(70);
	CTIL_N(host_console_error)(1);
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": ");
	text_puts(what);
	text_puts(" at ");
	text_puts(where);
	con_putc('\n');
	log_end_and_go(70);
}

static __attribute__((noreturn)) void log_end_and_go(int status)
{
	code_back(); /* before the log's end, which can say what fails */
	log_end(status);
	hz_end(status);
}

static uint64_t frame_word(const uint8_t *frame, uint32_t at)
{
	uint64_t v;
	memcpy(&v, frame + at, sizeof v);
	return v;
}

/* (the kernel takes a fault in here for the process's end) */
void hz_exception(uint32_t type, const uint8_t *frame, const uint8_t *base)
{
	if (!dying++) {
		CTIL_N(host_console_error)(1);
		CTIL_N(host_fresh_line)();
		text_puts(CTIL_NAME ": the processor stopped the program: exception ");
		put_num(type, 16, 4);
		text_puts(" at ");
		put_num(frame_word(frame, HZ_EXC_FRAME_PC), 16, 10);
		text_puts(", called from ");
		put_num(frame_word(frame, HZ_EXC_FRAME_LR), 16, 10);
		text_puts(", address ");
		put_num(frame_word(frame, HZ_EXC_FRAME_FAR), 16, 10);
		text_puts("; the program lies at ");
		put_num((uintptr_t)base, 16, 10);
		con_putc('\n');
		log_end(70);
	}
	for (;;)
		hz_svc_ReturnFromException(HZ_RC_NOT_HANDLED);
}

static int64_t hz_fs_result(uint32_t rc, const char *what, int32_t quiet)
{
	int32_t e;
	if (rc == 0)
		return 0;
	e = rc == HZ_RC_FS_PATH_NOT_FOUND ? CON_FS_ENOENT
	    : rc == HZ_RC_FS_PATH_ALREADY_EXISTS ? CON_FS_EEXIST
	    : rc == HZ_RC_FS_DIRECTORY_NOT_EMPTY ? CON_FS_ENOTEMPTY
						 : CON_FS_EIO;
	if (e != quiet)
		hz_say_result(what, rc);
	return e;
}

/* a path as fsp-srv takes it: a whole buffer, the rest zeros */
struct fsp_path {
	char s[HZ_PATH_MAX];
};

static struct fsp_path fsp_path(const char *p)
{
	struct fsp_path out = { { 0 } };
	size_t n = strlen(p);
	if (n >= HZ_PATH_MAX)
		hz_fatal("a path is longer than Horizon takes (HZ_PATH_MAX):", p);
	memcpy(out.s, p, n);
	return out;
}

static int64_t gfs_open(const char *path, uint32_t flags)
{
	struct fsp_path p = fsp_path(path);
	uint32_t h, session = 0, mode, rc;
	for (h = 0; h < HZ_FILES && hz_files[h].session; h++)
		;
	if (h == HZ_FILES)
		return CON_FS_EMFILE;
	if (flags & CON_O_CREATE) {
		rc = hz_fs_create_file(sd_fs, 0, 0, p.s);
		if (rc && !(rc == HZ_RC_FS_PATH_ALREADY_EXISTS && !(flags & CON_O_EXCLUDE)))
			return hz_fs_result(rc, path, CON_FS_EEXIST);
	}
	mode = (flags & CON_O_ACC) == 0 ? HZ_FS_OPEN_READ
	       : ((flags & CON_O_ACC) == CON_O_WRONLY ? 0 : HZ_FS_OPEN_READ) | HZ_FS_OPEN_WRITE | HZ_FS_OPEN_APPEND;
	rc = hz_fs_open_file(sd_fs, mode, p.s, &session);
	if (rc)
		return hz_fs_result(rc, path, CON_FS_ENOENT);
	if (flags & CON_O_EMPTY) {
		rc = hz_file_set_size(session, 0);
		if (rc) {
			hz_session_close(session);
			return hz_fs_result(rc, path, 0);
		}
	}
	hz_files[h].session = session;
	hz_files[h].pos = 0;
	return h;
}

static int64_t gfs_close(int32_t fd)
{
	hz_session_close(hz_files[fd].session);
	hz_files[fd].session = 0;
	return 0;
}

static int64_t gfs_sync(int32_t fd, const char *what) { return hz_fs_result(hz_file_flush(hz_files[fd].session), what, 0); }

static int64_t gfs_read(int32_t fd, void *p, uint64_t n)
{
	uint64_t done = 0;
	while (done < n) {
		int64_t got = 0;
		uint32_t rc = hz_file_read(hz_files[fd].session, 0, hz_files[fd].pos, (int64_t)(n - done),
					   (uint8_t *)p + done, n - done, &got);
		if (rc)
			return hz_fs_result(rc, "a file's bytes", 0);
		if (got <= 0)
			break;
		done += (uint64_t)got;
		hz_files[fd].pos += got;
	}
	return (int64_t)done;
}

static int64_t gfs_write(int32_t fd, const void *p, uint64_t n)
{
	uint32_t rc;
	if (n == 0)
		return 0;
	rc = hz_file_write(hz_files[fd].session, 0, hz_files[fd].pos, (int64_t)n, p, n);
	if (rc)
		return hz_fs_result(rc, "a file's bytes", 0);
	hz_files[fd].pos += (int64_t)n;
	return (int64_t)n;
}

static int64_t gfs_size(int32_t fd)
{
	int64_t n = 0;
	uint32_t rc = hz_file_get_size(hz_files[fd].session, &n);
	return rc ? hz_fs_result(rc, "a file's size", 0) : n;
}

static int64_t gfs_seek(int32_t fd, int64_t off, uint32_t whence)
{
	int64_t base = 0;
	if (whence == 1)
		base = hz_files[fd].pos;
	else if (whence == 2) {
		base = gfs_size(fd);
		if (base < 0)
			return base;
	} else if (whence != 0)
		return CON_FS_EINVAL;
	if (off < -base)
		return CON_FS_EINVAL;
	return hz_files[fd].pos = base + off;
}

/* 0: a directory, 1: a file (the same values a directory's entry has) */
static int64_t entry_type(const char *path, int *is_dir, int32_t quiet)
{
	struct fsp_path p = fsp_path(path);
	uint32_t type = 0, rc = hz_fs_entry_type(sd_fs, p.s, &type);
	if (rc)
		return hz_fs_result(rc, path, quiet);
	*is_dir = type == 0;
	return 0;
}

static int64_t gfs_stat(const char *path, int *is_dir, uint64_t *size, int32_t quiet)
{
	int64_t r = entry_type(path, is_dir, quiet), fd;
	*size = 0;
	if (r || *is_dir)
		return r;
	fd = gfs_open(path, 0);
	if (fd < 0)
		return fd;
	r = gfs_size((int32_t)fd);
	gfs_close((int32_t)fd);
	if (r < 0)
		return r;
	*size = (uint64_t)r;
	return 0;
}

static int64_t gfs_mkdir(const char *path, int32_t quiet)
{
	struct fsp_path p = fsp_path(path);
	return hz_fs_result(hz_fs_create_dir(sd_fs, p.s), path, quiet);
}

/* a file or an empty directory */
static int64_t gfs_unlink(const char *path, int32_t quiet)
{
	struct fsp_path p = fsp_path(path);
	int is_dir = 0;
	int64_t r = entry_type(path, &is_dir, quiet);
	if (r)
		return r;
	return hz_fs_result(is_dir ? hz_fs_delete_dir(sd_fs, p.s) : hz_fs_delete_file(sd_fs, p.s), path, quiet);
}

/* fsp-srv renames onto nothing that is there (src/os/horizon/fs/files.lisp) */
static int64_t gfs_rename(const char *from, const char *to, int32_t quiet)
{
	struct fsp_path f = fsp_path(from), t = fsp_path(to);
	int is_dir = 0;
	int64_t r = entry_type(from, &is_dir, quiet);
	if (r)
		return r;
	return hz_fs_result(is_dir ? hz_fs_rename_dir(sd_fs, f.s, t.s) : hz_fs_rename_file(sd_fs, f.s, t.s), from,
			    quiet);
}

static int64_t gfs_opendir(const char *path, uint64_t *dir, int32_t quiet)
{
	struct fsp_path p = fsp_path(path);
	uint32_t session = 0, rc;
	rc = hz_fs_open_dir(sd_fs, HZ_FS_LIST_DIRECTORIES | HZ_FS_LIST_FILES, p.s, &session);
	*dir = session;
	return hz_fs_result(rc, path, quiet);
}

static int64_t gfs_readdir(uint64_t dir, char name[256], int *is_dir)
{
	static uint8_t e[HZ_DIR_ENTRY_SIZE];
	int64_t got = 0;
	uint32_t rc = hz_dir_read((uint32_t)dir, e, sizeof e, &got);
	if (rc)
		return hz_fs_result(rc, "a folder", 0);
	if (got <= 0)
		return 0;
	memcpy(name, e, 255);
	name[255] = 0;
	*is_dir = e[HZ_DIR_ENTRY_TYPE_AT] == 0;
	return 1;
}

static void gfs_closedir(uint64_t dir) { hz_session_close((uint32_t)dir); }

/* ---- the services ---- */

static void sd_init(void)
{
	static const char sm_name[] = "sm:";
	/* a service's name is its 8 bytes */
	static const char fsp_name[8] = "fsp-srv";
	uint32_t sm = 0, rc;
	rc = hz_svc_ConnectToNamedPort(&sm, (uintptr_t)sm_name);
	if (!rc)
		rc = hz_sm_register(sm);
	if (!rc)
		rc = hz_sm_get_service(sm, fsp_name, &fsp);
	if (!rc)
		rc = hz_fsp_set_process(fsp);
	if (!rc)
		rc = hz_fsp_open_sd(fsp, &sd_fs);
	if (rc) {
		sd_fs = 0;
		hz_say_result("the SD card (sm:, fsp-srv)", rc);
	}
	if (sm)
		hz_session_close(sm);
}

/* ---- the clock of the run ---- */

uint64_t CTIL_N(host_dev_now_ns)(void) { return hz_usec() * 1000u; }
uint64_t CTIL_N(host_real_usec)(void) { return hz_usec() - usec_start + 1; }

uint64_t CTIL_N(host_time_usec)(uint32_t clock)
{
	if (clock != 0)
		CON_REFUSE("the date (no time service is described yet: seconds count from the console's start)");
	return clock == 0 ? hz_usec() - usec_start : hz_usec();
}

uint64_t CTIL_N(host_universal_time)(void)
{
	CON_REFUSE("universal time (no time service is described yet)");
	return 0;
}

const char *CTIL_N(host_homedir)(void) { return "sdmc:/"; }

void CTIL_N(host_sleep_usec)(uint64_t us)
{
	con_flush();
	hz_svc_SleepThread((int64_t)(us * 1000u));
}

void CTIL_N(host_exit_status)(int32_t status) { exit_status = status; }
#ifndef CTIL_HOST_BODY_HOST_STOP_REQUESTED
int32_t CTIL_N(host_stop_requested)(void) { return 0; }
#endif

#if CTIL_KIT_EBCDIC != CTIL_EXEC_EBCDIC
void CTIL_N(trap_host)(const char *what, const char *where)
{
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": trap:\n");
	hz_fatal(what, where);
}
#endif

void CTIL_N(trap)(const char *what, const char *where)
{
	char wbuf[256], lbuf[256];
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": trap:\n");
	hz_fatal(ctil_kit_str(what, wbuf, sizeof wbuf), ctil_kit_str(where, lbuf, sizeof lbuf));
}

void CTIL_N(host_mem_outside)(uint32_t ea)
{
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": guest memory offset ");
	put_num(ea, 16, 8);
	text_puts(" is past the window of ");
	put_num(CTIL_MEM_SIZE, 10, 1);
	text_puts(" bytes (XSPE_HOST_MEM_WINDOW)\n");
	hz_fatal("an access outside guest memory", "host_mem_outside");
}

uint32_t CTIL_N(sched_wait_bucket_cnt)[64];
uint64_t CTIL_N(sched_epoch);

#ifdef CTIL_ONE_THREAD
/* XSPE_THREADS_HOST off: the guest's threads take turns on this one, so its lock keeps nobody out */
void CTIL_N(host_sched_lock)(void) {}
void CTIL_N(host_sched_unlock)(void) {}
void CTIL_N(host_sched_wait)(uint32_t who, uint64_t usec)
{
	(void)who;
	CTIL_N(host_sleep_usec)(usec);
}
void CTIL_N(host_sched_signal)(uint32_t who) { (void)who; }
uint32_t CTIL_N(host_sched_threads)(void) { return 1u; }
#endif

/* ---- the loader's config ---- */

/* the value pair of the entry KEY -> 1, or 0 when the loader gave none */
static int config_entry(const void *config, uint32_t key, uint64_t value[2])
{
	const uint8_t *e;
	if (!config)
		return 0;
	for (e = config;; e += HZ_HBL_ENTRY_SIZE) {
		uint32_t k;
		memcpy(&k, e, 4);
		if (k == HZ_HBL_KEY_END)
			return 0;
		if (k == key) {
			memcpy(value, e + 8, 16);
			return 1;
		}
	}
}

uint32_t hz_config_refused(const void *config)
{
	const uint8_t *e;
	if (!config)
		return 0;
	for (e = config;; e += HZ_HBL_ENTRY_SIZE) {
		uint32_t key, flags;
		memcpy(&key, e, 4);
		memcpy(&flags, e + 4, 4);
		switch (key) {
		case HZ_HBL_KEY_END:
			return 0;
		case HZ_HBL_KEY_MAIN_THREAD:
		case HZ_HBL_KEY_OVERRIDE_HEAP:
		case HZ_HBL_KEY_ARGV:
		case HZ_HBL_KEY_SYSCALL_HINT:
		case HZ_HBL_KEY_APPLET_TYPE:
		case HZ_HBL_KEY_PROCESS_HANDLE:
			break;
		default:
			if (flags & HZ_HBL_FLAG_MANDATORY)
				return HZ_RC(HZ_HBL_RC_MODULE, HZ_HBL_RC_KEY_BASE + key);
		}
	}
}

/* ---- memory: the guest's window is the heap ---- */

/* N bytes up to the units that svcSetHeapSize takes */
static uint64_t heap_whole(uint64_t n) { return (n + HZ_HEAP_UNIT - 1) / HZ_HEAP_UNIT * HZ_HEAP_UNIT; }

static void mem_init(const void *config)
{
	uint64_t window = heap_whole(CTIL_MEM_SIZE), want = window, v[2], at = 0;
	uint32_t rc;
#ifdef CTIL_HZ_CODE_MIB
	/* the SVCs the loader says the program may call */
	if (config_entry(config, HZ_HBL_KEY_SYSCALL_HINT, v))
		memcpy(hz_svc_hint, v, sizeof hz_svc_hint);
	want += heap_whole(HZ_CODE_HEAP);
#endif
#ifndef CTIL_ONE_THREAD
	want += heap_whole(HZ_THREADS * (uint64_t)hz_thread_area());
#endif
	/* a loader that gives the program its heap has set it itself */
	if (config_entry(config, HZ_HBL_KEY_OVERRIDE_HEAP, v)) {
		if (v[1] < want)
			hz_fatal("the loader's heap is smaller than guest memory's window, the code and the stacks",
				 "mem_init");
		at = v[0];
	} else {
		rc = hz_svc_SetHeapSize(&at, want);
		if (rc) {
			hz_say_result("the heap for guest memory", rc);
			hz_fatal("Horizon gives no guest memory", "mem_init");
		}
	}
	CTIL_N(mem) = (uint8_t *)(uintptr_t)at;
#ifdef CTIL_HZ_CODE_MIB
	hz_code_source = CTIL_N(mem) + window;
#endif
#ifndef CTIL_ONE_THREAD
	/* (the handle the mutexes name this thread by; with none no thread starts, and no lock is taken in vain) */
	if (!config_entry(config, HZ_HBL_KEY_MAIN_THREAD, v))
		hz_fatal("the loader gave no handle to the main thread, which a build with host threads needs", "mem_init");
	hz_threads_init((uint32_t)v[0], CTIL_N(mem) + want - HZ_THREADS * (uint64_t)hz_thread_area());
#endif
	memset(CTIL_N(mem), 0, (size_t)CTIL_MEM_SIZE);
}

/* ---- the command line ---- */

static char argv_text[ARGS_TEXT];

/* the loader's argv, one string: words apart by blanks, one in double quotes whole. The first is the program's
 * path, sdmc:/dir/name.nro */
static char *argv_word(char **p)
{
	char *s = *p, *word, end = ' ';
	while (blank(*s))
		s++;
	if (!*s)
		return NULL;
	if (*s == '"')
		end = *s++;
	word = s;
	while (*s && (end == ' ' ? !blank(*s) : *s != end))
		s++;
	if (*s)
		*s++ = 0;
	*p = s;
	return word;
}

static void self_find(const char *path)
{
	const char *p = path, *colon = strchr(path, ':'), *slash = NULL, *s;
	size_t n;
	if (colon)
		p = colon + 1;
	for (s = p; *s; s++)
		if (*s == '/')
			slash = s;
	if (!slash || (size_t)(slash - p) >= sizeof self_dir)
		return;
	n = (size_t)(slash - p);
	memcpy(self_dir, p, n);
	self_dir[n] = 0;
	if (!n)
		strcpy(self_dir, "/");
	n = strlen(slash + 1);
	if (n > 4 && n - 4 < sizeof con_name && !strcmp(slash + 1 + n - 4, ".nro")) {
		memcpy(con_name, slash + 1, n - 4);
		con_name[n - 4] = 0;
	}
}

/* ---- host files and the abstract HID and window states ---- */

uint64_t CTIL_N(hid_clock_ns)(void) { return tick_hz ? hz_usec() * 1000u : 0; }

#include "../hid/hid.c"
#include "../window/window.c"
#include "framenone.h"
#define CON_SCR_SAY(text) text_puts(text)
#include "conscrn.h"

/* ---- the start ---- */

/* the generated C's constructors, in their order (nro.ld) */
extern void (*__init_array_start[])(void);
extern void (*__init_array_end[])(void);

int hz_main(const void *config, uint64_t handle, const char *wrong)
{
	void (**f)(void);
	uint64_t v[2], freq;
	uint32_t refused;
	size_t argv_n = 0;
	char *rest = NULL, *word;
	(void)handle;
	has_return = config && hz_back[11];
	__asm__ __volatile__("mrs %0, cntfrq_el0" : "=r"(freq));
	tick_hz = freq;
	usec_start = hz_usec();
	if (config_entry(config, HZ_HBL_KEY_ARGV, v) && v[1]) {
		argv_n = strlen((const char *)(uintptr_t)v[1]);
		/* (one that does not fit is refused below, once the log is open in the folder that its first word names) */
		memcpy(argv_text, (const char *)(uintptr_t)v[1], argv_n < ARGS_TEXT ? argv_n : ARGS_TEXT - 1);
		rest = argv_text;
		word = argv_word(&rest);
		if (word)
			self_find(word);
	}
	if (wrong)
		hz_fatal(wrong, "start.c");
	for (f = __init_array_start; f < __init_array_end; f++)
		(*f)();
	sd_init();
	if (sd_fs && log_open_in(self_dir))
		text_puts(CTIL_NAME ": no log: the program's folder takes none\n");
	text_puts(CTIL_NAME ": the program's folder is ");
	text_puts(self_dir);
	con_putc('\n');
	refused = hz_config_refused(config);
	if (refused) {
		text_puts(CTIL_NAME ": the loader's config has an entry that a program must know, and this one does not: key ");
		put_num((refused >> 9) - HZ_HBL_RC_KEY_BASE, 10, 1);
		con_putc('\n');
		log_end_and_go((int)refused);
	}
	if (argv_n >= ARGS_TEXT)
		hz_fatal("the loader's command line has 4096 bytes or more, and 4095 fit", "hz_main");
	if (sd_fs)
		args_file();
	while (rest && (word = argv_word(&rest)))
		arg_add(word);
	mem_init(config);
	text_puts(CTIL_NAME ": guest memory is taken\n");
	log_sync(); /* what the program does next is in the log if it hangs */
	CTIL_N(main)();
	con_flush();
	fs_close_all();
	log_end_and_go(exit_status);
}
