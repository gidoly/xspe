/* conhost.h - the platform layer that a console's resolutes share: the console and the run's log, the options of a
 * program that nobody can give options to, the guest memory calls, and the guest's files with saves that survive a
 * power cut. It is over a few primitives that each system's own file has (../lv2/lv2.c, ../horizon/horizon.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by the system's own file, after ctilrt.h and its own header, with:
 *
 *   CON_SYSTEM                      the system's name in messages ("LV2")
 *   CON_PATH_BYTES                  a path the system takes, its 0 included
 *   CON_PATH_DRIVE                  1 when a path's first name is a drive's (/dev_hdd0), which nobody makes, or 0
 *   void con_fatal(what, where)     the run cannot go on
 *   void con_tty(err, buf, n)       the debugger's text (ERR: the error channel)
 *   uint64_t con_usec(void)         monotonic microseconds, any origin
 *   const char *con_dir(void)       the program's folder
 *
 * and the files. Each answers 0 or more, or a CON_FS_E* code, and says its own failures but the code QUIET:
 *
 *   gfs_open(path, flags)           -> a descriptor >= 0; flags are CON_O_*, a file that is not there is not said
 *   gfs_close(fd), gfs_sync(fd, what)
 *   gfs_read(fd, p, n)              -> the bytes read, fewer at the file's end only
 *   gfs_write(fd, p, n)             -> n
 *   gfs_seek(fd, off, whence)       -> the position
 *   gfs_size(fd)
 *   gfs_stat(path, &is_dir, &size, quiet)
 *   gfs_mkdir(path, quiet), gfs_unlink(path, quiet)
 *   gfs_rename(from, to, quiet)     one that renames onto no file that is there answers CON_FS_EEXIST
 *   gfs_opendir(path, &dir, quiet), gfs_closedir(dir)
 *   gfs_readdir(dir, name, &is_dir) -> 1 with a name (256 bytes, ended), 0 at the end
 *
 * The console's text is textout.h's, over con_putc.
 */
#ifndef CTIL_CONHOST_H
#define CTIL_CONHOST_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include "concodes.h"

/* DIR and NAME with one / between them, in BUF of CON_PATH_BYTES bytes -> 0, or -1 when they do not fit */
static int path_join(char *buf, const char *dir, const char *name)
{
	size_t d = strlen(dir), n = strlen(name);
	if (d + n + 2 > CON_PATH_BYTES)
		return -1;
	memcpy(buf, dir, d);
	if (d == 0 || buf[d - 1] != '/')
		buf[d++] = '/';
	memcpy(buf + d, name, n + 1);
	return 0;
}

/* what the program's own files are called: <con_name>.txt, .log */
static char con_name[64] = "xspe";

static int path_own(char *buf, const char *dir, const char *end)
{
	char name[sizeof con_name + 16];
	size_t n = strlen(con_name);
	memcpy(name, con_name, n);
	strcpy(name + n, end);
	return path_join(buf, dir, name);
}

/* ---- the console and the log ---- */

static char con_buf[1024];
static unsigned con_n;
static int con_mid, con_error;
static int32_t log_fd = -1;
/* the log's first lines go to the disk one by one: when the screen stays black and the power goes, they are all there
 * is to read */
#define LOG_SYNCED 256u
static uint32_t log_synced;
static int log_mid; /* its last line has not ended: what comes next goes on with it */
static uint64_t usec_start;

/* "[   75.312] ", the seconds since the start, before a line of the log alone */
static int64_t log_time(int32_t fd)
{
	char t[] = "[     .   ] ";
	uint32_t ms = (uint32_t)((con_usec() - usec_start) / 1000u), s = ms / 1000u;
	unsigned i;
	for (i = 9, ms %= 1000u; i > 6; i--, ms /= 10u)
		t[i] = (char)('0' + ms % 10u);
	/* (after 99999 s, more than a day, its first digits are left out) */
	for (i = 5; i > 0 && (s || i == 5); i--, s /= 10u)
		t[i] = (char)('0' + s % 10u);
	return gfs_write(fd, t, sizeof t - 1);
}

static void con_flush(void)
{
	unsigned n = con_n;
	con_n = 0;
	if (!n)
		return;
	con_tty(con_error, con_buf, n);
	if (log_fd >= 0) {
		int32_t fd = log_fd;
		/* (a failure is said with no log to say it in: the TTY has it) */
		log_fd = -1;
		if ((!log_mid && log_time(fd) < 0) || gfs_write(fd, con_buf, n) < 0) {
			gfs_close(fd);
			return;
		}
		log_mid = con_buf[n - 1] != '\n';
		if (log_synced < LOG_SYNCED) {
			log_synced++;
			gfs_sync(fd, "the log");
		}
		log_fd = fd;
	}
}

/* a system whose host threads print gives these */
#ifndef CON_LOCK
#define CON_LOCK() ((void)0)
#define CON_UNLOCK() ((void)0)
#endif

static void con_putc(int c)
{
	CON_LOCK();
	con_mid = c != '\n';
	con_buf[con_n++] = (char)c;
	if (c == '\n' || con_n == sizeof con_buf)
		con_flush();
	CON_UNLOCK();
}

#define TEXT_PUTC con_putc
#define text_mid con_mid
#include "textout.h"

/* the TTY has a channel for errors; the log takes both */
void CTIL_N(host_console_error)(uint8_t on)
{
	if (con_error == on)
		return;
	con_flush();
	con_error = on;
}

void CTIL_N(host_write_bytes)(uint32_t ea, uint32_t len)
{
	uint32_t i;
	for (i = 0; i < len; i++)
		con_putc((int)ctil_guest_to_host_byte(*CTIL_N(mem_at)((uint32_t)(ea + i))));
}

/* the log of this run in DIR, the one before kept: somebody who starts the program again to look has not lost it
 * -> 0 or a CON_FS_E* code */
static int64_t log_open_in(const char *dir)
{
	char now[CON_PATH_BYTES], old[CON_PATH_BYTES];
	int64_t fd;
	if (path_own(now, dir, ".log") || path_own(old, dir, ".old.log"))
		return CON_FS_EINVAL;
	/* neither system renames onto a file that is there */
	gfs_unlink(old, CON_FS_ENOENT);
	gfs_rename(now, old, CON_FS_ENOENT);
	fd = gfs_open(now, CON_O_WRONLY | CON_O_CREATE | CON_O_EMPTY);
	if (fd < 0)
		return fd;
	log_fd = (int32_t)fd;
	return 0;
}

/* a line of the log that is on the disk when this comes back */
static void log_sync(void)
{
	con_flush();
	if (log_fd >= 0)
		gfs_sync(log_fd, "the log");
}

/* the log's last line, and the log closed */
static void log_end(int32_t status)
{
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": exit status ");
	CTIL_N(host_write_dec)(status);
	con_putc('\n');
	if (log_fd >= 0) {
		int32_t fd = log_fd;
		log_fd = -1;
		gfs_sync(fd, "the log");
		gfs_close(fd);
	}
}

/* ---- the guest memory calls of src/core/mem.lisp ---- */

void CTIL_N(host_mem_zero)(uint32_t ea, uint32_t bytes)
{
	if (bytes == 0)
		return;
	if (bytes - 1u > CTIL_MEM_TOP || !CTIL_MEM_FITS(ea, bytes)) {
		while (bytes-- > 0)
			*CTIL_N(mem_at)(ea++) = 0;
		return;
	}
	memset(CTIL_MEM_PTR(ea), 0, bytes);
}

void CTIL_N(host_mem_move)(uint32_t dst, uint32_t src, uint32_t bytes)
{
	uint32_t i;
	if (bytes == 0 || dst == src)
		return;
	if (bytes - 1u <= CTIL_MEM_TOP && CTIL_MEM_FITS(dst, bytes) && CTIL_MEM_FITS(src, bytes)) {
		memmove(CTIL_MEM_PTR(dst), CTIL_MEM_PTR(src), bytes);
		return;
	}
	if (dst > src && (uint32_t)(dst - src) < bytes) {
		while (bytes-- > 0)
			*CTIL_N(mem_at)((uint32_t)(dst + bytes)) = *CTIL_N(mem_at)((uint32_t)(src + bytes));
	} else {
		for (i = 0; i < bytes; i++)
			*CTIL_N(mem_at)((uint32_t)(dst + i)) = *CTIL_N(mem_at)((uint32_t)(src + i));
	}
}

void CTIL_N(host_mem_get_wrapped)(uint8_t *dst, uint32_t ea, uint32_t n)
{
	uint32_t k;
	for (k = 0; k < n; k++)
		dst[k] = CTIL_N(host_mem_read8)((uint32_t)(ea + k));
}

void CTIL_N(host_mem_put_wrapped)(const uint8_t *src, uint32_t ea, uint32_t n)
{
	uint32_t k;
	for (k = 0; k < n; k++)
		CTIL_N(host_mem_write8)((uint32_t)(ea + k), src[k]);
}

/* ---- the command line: the options' file's, then the system's ---- */

#define ARGS_MAX 64u
#define ARGS_TEXT 4096
static const char *args[ARGS_MAX];
static uint32_t args_n;
static char args_text[ARGS_TEXT];

static void arg_add(const char *a)
{
	if (args_n == ARGS_MAX)
		con_fatal("more than 64 words of options: the next is", a);
	args[args_n++] = a;
}

static int blank(char c) { return c == ' ' || c == '\t'; }

/* the line P: an option and its value, or a file's name, blanks and all */
static void args_line(char *p)
{
	char *end = p + strlen(p);
	while (blank(*p))
		p++;
	while (end > p && (blank(end[-1]) || end[-1] == '\r'))
		*--end = 0;
	if (!*p || *p == '#')
		return;
	arg_add(p);
	if (*p != '-')
		return;
	while (*p && !blank(*p))
		p++;
	if (!*p)
		return;
	*p++ = 0;
	while (blank(*p))
		p++;
	arg_add(p);
}

static void args_file(void)
{
	char path[CON_PATH_BYTES];
	int64_t fd, n;
	char *p, *next;
	if (path_own(path, con_dir(), ".txt"))
		return;
	fd = gfs_open(path, 0);
	if (fd < 0)
		return; /* to have none is a choice */
	n = gfs_read((int32_t)fd, args_text, ARGS_TEXT);
	gfs_close((int32_t)fd);
	if (n < 0)
		return;
	if (n == ARGS_TEXT)
		con_fatal("the file of options has 4096 bytes or more, and 4095 fit:", path);
	args_text[n] = 0;
	for (p = args_text; *p; p = next) {
		next = strchr(p, '\n');
		if (next)
			*next++ = 0;
		else
			next = p + strlen(p);
		args_line(p);
	}
	text_puts(CTIL_NAME ": ");
	put_num(args_n, 10, 1);
	text_puts(" words of options from ");
	text_puts(path);
	con_putc('\n');
}

int32_t CTIL_N(host_arg_byte)(uint32_t i, uint32_t k)
{
	if (i >= args_n)
		return -2;
	return k < strlen(args[i]) ? (int32_t)ctil_host_to_guest_byte((uint8_t)args[i][k]) : -1;
}

int32_t CTIL_N(host_arg)(uint32_t i, uint32_t ea, uint32_t max)
{
	size_t n;
	if (i >= args_n)
		return -1;
	n = strlen(args[i]);
	if (n > max)
		n = max;
	if (n > CTIL_N(mem_room)(ea))
		n = (size_t)CTIL_N(mem_room)(ea);
	CTIL_N(host_mem_put)((const uint8_t *)args[i], ea, (uint32_t)n);
	return (int32_t)n;
}

#include "setstore.h"

int32_t CTIL_N(host_arg_setting)(const char *name, uint32_t i)
{
	char kname[SETTING_NAME_MAX];
	if (i >= args_n)
		return -1;
	return CTIL_N(setting_put)(ctil_kit_name(name, kname, sizeof kname), i ? args[i - 1] : NULL, args[i]);
}

/* the N bytes of guest memory at EA as a string in BUF of CON_PATH_BYTES bytes -> 0, or -1 when they do not fit */
static int guest_string(uint32_t ea, uint32_t n, char *buf)
{
	if (n >= CON_PATH_BYTES || n > CTIL_N(mem_room)(ea))
		return -1;
	CTIL_N(host_mem_get)((uint8_t *)buf, ea, n);
	buf[n] = 0;
	return 0;
}

/* ---- the guest's files, below --fs-root or fs/ in the program's folder ----
 *
 * A file opened to be made anew (created and emptied: a save) is written beside the old one, as <name>.part, and
 * takes its place at the close: written to the disk and renamed <name>.new, which is so always a whole file, then the
 * old one removed and the new one renamed (neither LV2 nor Horizon renames onto a file that is there). The power can
 * go at any point: until the old one is removed it is there, and from then on <name>.new is, which an open that finds
 * no <name> renames first. A write that failed (a full disk) leaves the old file. */

#define FS_PART ".part"
#define FS_NEW ".new"
#define FS_MAX 32u
static struct {
	int32_t fd;                /* the system's descriptor + 1, 0: not open */
	uint32_t anew;             /* written as PATH.part */
	int64_t failed;            /* the first write's error */
	char path[CON_PATH_BYTES]; /* of a file made anew */
} fs_files[FS_MAX];

static char fs_root[CON_PATH_BYTES];
static uint32_t fs_changes; /* a listing kept from before the last one is read again (fs_list) */

/* the folder PATH and each above it that is not there made; that one cannot be is the first use's to say */
static void make_folders(const char *path)
{
	char p[CON_PATH_BYTES];
	size_t i, n = strlen(path);
	memcpy(p, path, n + 1);
	i = 1;
	if (CON_PATH_DRIVE) {
		for (; i < n && p[i] != '/'; i++)
			;
		i++;
	}
	for (; i <= n; i++)
		if (i == n || p[i] == '/') {
			p[i] = 0;
			gfs_mkdir(p, CON_FS_EEXIST);
			p[i] = i == n ? 0 : '/';
		}
}

static int con_slash(char c) { return c == '/' || c == '\\'; }

/* the host's path of the guest's LEN bytes at EA, in BUF -> 0, or -1: too long, or one that climbs (..) */
static int fs_path(uint32_t ea, uint32_t len, char *buf)
{
	char g[CON_PATH_BYTES];
	const char *p;
	if (!fs_root[0]) {
		const char *given = CTIL_N(setting)("FS_ROOT");
		if (given && given[0] == '/' && strlen(given) < sizeof fs_root)
			strcpy(fs_root, given);
		else if (path_join(fs_root, con_dir(), given ? given : "fs"))
			con_fatal("the folder of the guest's files has too long a path:", given ? given : "fs");
		make_folders(fs_root);
	}
	if (guest_string(ea, len, g))
		return -1;
	/* (a backslash parts names too: a system's file service may take it for a slash) */
	for (p = g; *p; p++)
		if ((p == g || con_slash(p[-1])) && p[0] == '.' && p[1] == '.' && (!p[2] || con_slash(p[2])))
			return -1;
	for (p = g; *p == '/'; p++)
		;
	return path_join(buf, fs_root, p);
}

/* PATH with the ending END in BUF -> 0, or -1 when it does not fit */
static int fs_beside(char *buf, const char *path, const char *end)
{
	size_t n = strlen(path), k = strlen(end);
	if (n + k + 1 > CON_PATH_BYTES)
		return -1;
	memcpy(buf, path, n);
	memcpy(buf + n, end, k + 1);
	return 0;
}

/* no file PATH is there: PATH.new, when it is, is the one of a close that the power cut -> 1 when it took its
 * name now */
static int fs_recover(const char *path)
{
	char p[CON_PATH_BYTES];
	if (fs_beside(p, path, FS_NEW) || gfs_rename(p, path, CON_FS_ENOENT))
		return 0;
	text_puts(CTIL_NAME ": ");
	text_puts(path);
	text_puts(": taken from its " FS_NEW ", which the last run wrote whole and did not get to rename\n");
	fs_changes++;
	return 1;
}

int32_t CTIL_N(host_fs_open)(uint32_t path, uint32_t len, uint32_t flags)
{
	char p[CON_PATH_BYTES], part[CON_PATH_BYTES];
	uint32_t h, k, anew;
	int64_t fd;
	if (fs_path(path, len, p))
		return CON_FS_EINVAL;
	for (h = 0; h < FS_MAX && fs_files[h].fd; h++)
		;
	if (h == FS_MAX)
		return CON_FS_EMFILE;
	anew = (flags & (CON_O_CREATE | CON_O_EXCLUDE | CON_O_EMPTY)) == (CON_O_CREATE | CON_O_EMPTY) &&
	       (flags & CON_O_ACC) != 0;
	if (anew) {
		int is_dir = 0;
		uint64_t size = 0;
		for (k = 0; k < FS_MAX; k++)
			if (fs_files[k].fd && fs_files[k].anew && !strcmp(fs_files[k].path, p)) {
				text_puts(CTIL_NAME ": ");
				text_puts(p);
				text_puts(": being written already, and opened to be made anew once more: refused\n");
				return CON_FS_EIO;
			}
		if (gfs_stat(p, &is_dir, &size, CON_FS_ENOENT) == 0 && is_dir)
			return CON_FS_EISDIR;
		if (fs_beside(part, p, FS_PART))
			return CON_FS_EINVAL;
		fd = gfs_open(part, flags);
	} else {
		int must_be_new = (flags & CON_O_CREATE) && (flags & CON_O_EXCLUDE);
		fd = gfs_open(p, must_be_new ? 0 : flags & ~(CON_O_CREATE | CON_O_EXCLUDE));
		if (fd >= 0 && must_be_new) {
			gfs_close((int32_t)fd);
			return CON_FS_EEXIST;
		}
		if (fd == CON_FS_ENOENT && fs_recover(p)) {
			if (must_be_new)
				return CON_FS_EEXIST;
			fd = gfs_open(p, flags);
		} else if (fd == CON_FS_ENOENT && (flags & CON_O_CREATE))
			fd = gfs_open(p, flags);
	}
	if (fd < 0)
		return (int32_t)fd;
	if (flags & CON_O_CREATE)
		fs_changes++;
	fs_files[h].fd = (int32_t)fd + 1;
	fs_files[h].anew = anew;
	fs_files[h].failed = 0;
	if (anew)
		strcpy(fs_files[h].path, p);
	return (int32_t)h;
}

static int32_t fs_fd(uint32_t h) { return h < FS_MAX ? fs_files[h].fd - 1 : -1; }

int32_t CTIL_N(host_fs_close)(uint32_t h)
{
	int32_t fd = fs_fd(h);
	const char *path;
	char part[CON_PATH_BYTES], whole[CON_PATH_BYTES];
	int64_t r, c;
	if (fd < 0)
		return CON_FS_EBADF;
	fs_files[h].fd = 0;
	if (!fs_files[h].anew)
		return gfs_close(fd) ? CON_FS_EIO : 0;
	fs_changes++;
	path = fs_files[h].path;
	fs_beside(part, path, FS_PART); /* (these fitted at the open) */
	fs_beside(whole, path, FS_NEW);
	r = fs_files[h].failed;
	if (!r)
		r = gfs_sync(fd, part);
	c = gfs_close(fd);
	if (!r)
		r = c;
	if (!r) {
		/* (one is there when the power went before the old file was removed) */
		gfs_unlink(whole, CON_FS_ENOENT);
		r = gfs_rename(part, whole, 0);
	}
	if (r) {
		gfs_unlink(part, 0);
		text_puts(CTIL_NAME ": ");
		text_puts(path);
		text_puts(": not written, and as it was before\n");
		return CON_FS_EIO;
	}
	r = gfs_unlink(path, CON_FS_ENOENT);
	if (!r || r == CON_FS_ENOENT)
		r = gfs_rename(whole, path, 0);
	return r ? CON_FS_EIO : 0; /* (the new one is kept as PATH.new) */
}

static void fs_close_all(void)
{
	uint32_t h;
	for (h = 0; h < FS_MAX; h++)
		if (fs_files[h].fd)
			CTIL_N(host_fs_close)(h);
}

int64_t CTIL_N(host_fs_read)(uint32_t h, uint32_t ea, uint64_t n)
{
	int32_t fd = fs_fd(h);
	uint64_t room = CTIL_N(mem_room)(ea);
	if (fd < 0)
		return CON_FS_EBADF;
	return gfs_read(fd, CTIL_MEM_PTR(ea), n > room ? room : n);
}

int64_t CTIL_N(host_fs_write)(uint32_t h, uint32_t ea, uint64_t n)
{
	int32_t fd = fs_fd(h);
	uint64_t room = CTIL_N(mem_room)(ea);
	int64_t r;
	if (fd < 0)
		return CON_FS_EBADF;
	r = gfs_write(fd, CTIL_MEM_PTR(ea), n > room ? room : n);
	if (r < 0 && !fs_files[h].failed)
		fs_files[h].failed = r;
	return r;
}

int64_t CTIL_N(host_fs_seek)(uint32_t h, int64_t off, uint32_t whence)
{
	int32_t fd = fs_fd(h);
	return fd < 0 ? CON_FS_EBADF : gfs_seek(fd, off, whence);
}

int64_t CTIL_N(host_fs_size)(uint32_t h)
{
	int32_t fd = fs_fd(h);
	return fd < 0 ? CON_FS_EBADF : gfs_size(fd);
}

int64_t CTIL_N(host_fs_stat)(uint32_t path, uint32_t len)
{
	char p[CON_PATH_BYTES];
	int is_dir = 0;
	uint64_t size = 0;
	int64_t r;
	if (fs_path(path, len, p))
		return CON_FS_EINVAL;
	r = gfs_stat(p, &is_dir, &size, CON_FS_ENOENT);
	if (r == CON_FS_ENOENT && fs_recover(p))
		r = gfs_stat(p, &is_dir, &size, 0);
	if (r)
		return r;
	return is_dir ? CON_FS_EISDIR : (int64_t)size;
}

int32_t CTIL_N(host_fs_mkdir)(uint32_t path, uint32_t len)
{
	char p[CON_PATH_BYTES];
	int64_t r;
	if (fs_path(path, len, p))
		return CON_FS_EINVAL;
	r = gfs_mkdir(p, CON_FS_EEXIST);
	fs_changes++;
	return (int32_t)r;
}

int32_t CTIL_N(host_fs_unlink)(uint32_t path, uint32_t len)
{
	char p[CON_PATH_BYTES], whole[CON_PATH_BYTES];
	int64_t r;
	if (fs_path(path, len, p))
		return CON_FS_EINVAL;
	r = gfs_unlink(p, CON_FS_ENOENT);
	/* nor is it found again (fs_recover) */
	if (!fs_beside(whole, p, FS_NEW))
		gfs_unlink(whole, CON_FS_ENOENT);
	fs_changes++;
	return (int32_t)r;
}

/* FROM takes the name TO, and the place of a file that has it. A system that renames onto a file that is there has done
 * it all at the first call. Else by the steps of a close: FROM becomes TO.new, the old file is removed, TO.new takes
 * its name. The power can go at any point: TO is the old file, or the next open finds TO.new. A folder takes no other
 * folder's place */
int32_t CTIL_N(host_fs_rename)(uint32_t from, uint32_t flen, uint32_t to, uint32_t tlen)
{
	char f[CON_PATH_BYTES], t[CON_PATH_BYTES], whole[CON_PATH_BYTES], left[CON_PATH_BYTES];
	int f_dir = 0, t_dir = 0;
	uint64_t size = 0;
	int is_whole; /* FROM is TO.new already */
	int64_t r;
	if (fs_path(from, flen, f) || fs_path(to, tlen, t) || fs_beside(whole, t, FS_NEW) || fs_beside(left, f, FS_NEW))
		return CON_FS_EINVAL;
	is_whole = !strcmp(f, whole);
	r = gfs_stat(f, &f_dir, &size, CON_FS_ENOENT);
	if (r == CON_FS_ENOENT && fs_recover(f))
		r = gfs_stat(f, &f_dir, &size, 0);
	if (r)
		return (int32_t)r;
	if (!strcmp(f, t))
		return 0;
	fs_changes++;
	r = gfs_rename(f, t, CON_FS_EEXIST);
	if (r == CON_FS_EEXIST) {
		r = gfs_stat(t, &t_dir, &size, 0);
		if (r)
			return (int32_t)r;
		if (t_dir)
			return f_dir ? CON_FS_ENOTEMPTY : CON_FS_EISDIR;
		if (f_dir)
			return CON_FS_ENOTDIR;
		if (!is_whole) {
			gfs_unlink(whole, CON_FS_ENOENT);
			r = gfs_rename(f, whole, 0);
			if (r)
				return (int32_t)r;
		}
		r = gfs_unlink(t, 0);
		if (r) { /* the old one stays, and the new one under the name it had */
			if (!is_whole)
				gfs_rename(whole, f, 0);
			return (int32_t)r;
		}
		/* from here on TO.new is the only one, and whole: an open of TO finds it, so this went, whatever the system
		 * says. An error would have a caller remove the file it wrote, which may be that one (src/lib/savefile.lisp) */
		gfs_rename(whole, t, 0);
		r = 0;
	}
	if (r)
		return (int32_t)r;
	/* nor is a file FROM found again (fs_recover) */
	gfs_unlink(left, CON_FS_ENOENT);
	return 0;
}

/* a save's new file FROM over the save TO: the same, as neither system has links that a user makes and that would have
 * to stay */
int32_t CTIL_N(host_fs_replace)(uint32_t from, uint32_t flen, uint32_t to, uint32_t tlen)
{
	return CTIL_N(host_fs_rename)(from, flen, to, tlen);
}

/* -- listing: one folder's names kept, in order, so that a walk by index reads the folder once -- */

#define LIST_MAX 4096u
#define LIST_TEXT 65536u
static struct {
	char dir[CON_PATH_BYTES];
	uint32_t changes, n, used;
	uint32_t at[LIST_MAX]; /* a name's offset in TEXT; the byte before it is 1 for a folder */
	char text[LIST_TEXT];
} list;

static int list_below(uint32_t i, uint32_t k) { return strcmp(list.text + list.at[i], list.text + list.at[k]) < 0; }

static void list_swap(uint32_t i, uint32_t k)
{
	uint32_t t = list.at[i];
	list.at[i] = list.at[k];
	list.at[k] = t;
}

/* the heap of the first N names below I put right (the greatest first) */
static void list_sift(uint32_t i, uint32_t n)
{
	uint32_t k;
	for (; (k = 2 * i + 1) < n; i = k) {
		if (k + 1 < n && list_below(k, k + 1))
			k++;
		if (!list_below(i, k))
			return;
		list_swap(i, k);
	}
}

static int64_t fs_list(const char *dir)
{
	char name[256];
	uint64_t d = 0;
	uint32_t i;
	int64_t r;
	if (list.changes == fs_changes && !strcmp(list.dir, dir))
		return 0;
	list.dir[0] = 0;
	list.n = list.used = 0;
	r = gfs_opendir(dir, &d, CON_FS_ENOENT);
	if (r)
		return r;
	for (;;) {
		int is_dir = 0;
		size_t k;
		r = gfs_readdir(d, name, &is_dir);
		if (r <= 0)
			break;
		name[255] = 0;
		if (!strcmp(name, ".") || !strcmp(name, ".."))
			continue;
		k = strlen(name);
		if (list.n == LIST_MAX || list.used + k + 2 > LIST_TEXT) {
			text_puts(CTIL_NAME ": ");
			text_puts(dir);
			text_puts(": its names past the first ");
			put_num(list.n, 10, 1);
			text_puts(" are not listed\n");
			r = 0;
			break;
		}
		list.text[list.used++] = (char)is_dir;
		list.at[list.n++] = list.used;
		memcpy(list.text + list.used, name, k + 1);
		list.used += (uint32_t)k + 1;
	}
	gfs_closedir(d);
	if (r < 0)
		return r;
	/* by their bytes, since a system gives them in no order: a heap's sort */
	for (i = list.n / 2; i-- > 0;)
		list_sift(i, list.n);
	for (i = list.n; i-- > 1;) {
		list_swap(0, i);
		list_sift(0, i);
	}
	list.changes = fs_changes;
	strcpy(list.dir, dir);
	return 0;
}

static int32_t dir_entry_at(const char *p, uint32_t index, uint32_t name, uint32_t max)
{
	const char *e;
	uint32_t k;
	int64_t r = fs_list(p);
	if (r)
		return (int32_t)r;
	if (index >= list.n)
		return CON_FS_ENOENT;
	e = list.text + list.at[index];
	k = (uint32_t)strlen(e);
	if (k > max)
		k = max;
	CTIL_N(host_mem_put)((const uint8_t *)e, name, k);
	return (int32_t)k + (e[-1] ? 0x10000 : 0);
}

int32_t CTIL_N(host_fs_dirent)(uint32_t path, uint32_t len, uint32_t index, uint32_t name, uint32_t max)
{
	char p[CON_PATH_BYTES];
	if (fs_path(path, len, p))
		return CON_FS_EINVAL;
	return dir_entry_at(p, index, name, max);
}

/* ---- host files (src/lib/hosts.lisp): the cartridge, a disc's image. A name that does not start with / is one of
 * the program's folder. A system with these in Lisp (LV2's) sets CON_NO_HOST_FILES ---- */

#ifndef CON_NO_HOST_FILES
#define HOST_FILE_MAX 16u
static int32_t host_fd[HOST_FILE_MAX]; /* the system's descriptor + 1, 0: none */

int32_t CTIL_N(host_file_open)(uint32_t path, uint32_t len)
{
	char name[CON_PATH_BYTES], full[CON_PATH_BYTES];
	const char *p = name;
	uint32_t h;
	int64_t fd;
	if (guest_string(path, len, name))
		return -1;
	if (name[0] != '/') {
		if (path_join(full, con_dir(), name))
			return -1;
		p = full;
	}
	for (h = 0; h < HOST_FILE_MAX && host_fd[h]; h++)
		;
	if (h == HOST_FILE_MAX)
		return -6;
	fd = gfs_open(p, 0);
	if (fd < 0)
		return -1;
	host_fd[h] = (int32_t)fd + 1;
	return (int32_t)h;
}

static int32_t host_file_fd(uint32_t h) { return h < HOST_FILE_MAX ? host_fd[h] - 1 : -1; }

int64_t CTIL_N(host_file_size)(uint32_t h)
{
	int32_t fd = host_file_fd(h);
	int64_t n;
	if (fd < 0)
		return -4;
	n = gfs_size(fd);
	return n < 0 ? -5 : n;
}

int64_t CTIL_N(host_file_read)(uint32_t h, uint64_t off, uint32_t ea, uint32_t n)
{
	int32_t fd = host_file_fd(h);
	uint64_t room = CTIL_N(mem_room)(ea);
	int64_t r;
	if (fd < 0)
		return -4;
	if (n > room)
		n = (uint32_t)room;
	r = gfs_seek(fd, (int64_t)off, 0);
	if (r >= 0)
		r = gfs_read(fd, CTIL_MEM_PTR(ea), n);
	return r < 0 ? -5 : r;
}

int64_t CTIL_N(host_file_read_wide)(uint32_t h, uint64_t off, uint64_t ea, uint32_t n)
{
	(void)h; (void)off; (void)ea; (void)n;
	return -5;
}

int32_t CTIL_N(host_file_close)(uint32_t h)
{
	int32_t fd = host_file_fd(h);
	if (fd < 0)
		return -4;
	gfs_close(fd);
	host_fd[h] = 0;
	return 0;
}

uint32_t CTIL_N(host_file_confined_p)(uint32_t root, uint32_t rlen, uint32_t path, uint32_t plen)
{
	char r[CON_PATH_BYTES], p[CON_PATH_BYTES];
	size_t rl, pl;
	const char *s;
	if (rlen == 0 || plen < rlen || guest_string(root, rlen, r) || guest_string(path, plen, p))
		return 0u;
	if (memchr(r, '\0', rlen) != NULL || memchr(p, '\0', plen) != NULL)
		return 0u;
	for (s = r; *s; ) {
		const char *e = s;
		while (*e && !con_slash(*e))
			e++;
		if (e - s == 2 && s[0] == '.' && s[1] == '.')
			return 0u;
		s = *e ? e + 1 : e;
	}
	for (s = p; *s; ) {
		const char *e = s;
		while (*e && !con_slash(*e))
			e++;
		if (e - s == 2 && s[0] == '.' && s[1] == '.')
			return 0u;
		s = *e ? e + 1 : e;
	}
	rl = strlen(r);
	pl = strlen(p);
	if (rl == 0 || pl < rl || memcmp(r, p, rl) != 0)
		return 0u;
	return (pl == rl || con_slash(r[rl - 1]) || con_slash(p[rl])) ? 1u : 0u;
}

int32_t CTIL_N(host_file_dirent)(uint32_t path, uint32_t len, uint32_t index, uint32_t name, uint32_t max)
{
	char raw[CON_PATH_BYTES], full[CON_PATH_BYTES];
	const char *p = raw;
	if (guest_string(path, len, raw))
		return CON_FS_EINVAL;
	if (raw[0] != '/') {
		if (path_join(full, con_dir(), raw))
			return CON_FS_EINVAL;
		p = full;
	}
	return dir_entry_at(p, index, name, max);
}
#endif

/* ---- serial fallback for independent loops (unix.h: host_par_for / host_par_worker) ---- */

#ifndef CON_NO_HOST_PAR
void CTIL_N(host_par_for)(ctil_par_fn fn, void *ctx, uint32_t n)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		fn(ctx, i);
}

uint32_t CTIL_N(host_par_worker)(void) { return 0; }
#endif

#endif
