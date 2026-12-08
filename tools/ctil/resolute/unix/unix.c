/* unix.c - the unix resolute's out-of-line host functions and start-up.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if defined(__APPLE__)
#define _DARWIN_C_SOURCE  /* Darwin: mincore, MAP_ANON, mkdtemp, pthread_cond_timedwait_relative_np under -std=c99 */
#endif
#if defined(__FreeBSD__)
/* FreeBSD: _XOPEN_SOURCE leaves __BSD_VISIBLE 0 (sys/_visible.h), which hides mincore, MAP_ANON,
 * memfd_create and MFD_CLOEXEC; the program asks for the BSD environment as well */
#define __BSD_VISIBLE 1
#endif
#define _XOPEN_SOURCE 700 /* glibc: nftw / FTW_DEPTH / FTW_PHYS under -std=c99 */
#define _DEFAULT_SOURCE   /* glibc: mmap flags and clock_gettime under -std=c99 */
#define _FILE_OFFSET_BITS 64
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <ftw.h>
#include <inttypes.h>
#include <poll.h>
#include <pthread.h>
#include <sched.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/stat.h>
#if defined(__linux__)
#include <sys/prctl.h>
#include <sys/syscall.h>
#endif
#if defined(__FreeBSD__) || defined(__DragonFly__)
#include <sys/sysctl.h>
#endif
#if defined(__APPLE__)
#include <mach-o/dyld.h>
#endif
#include <time.h>
#include <unistd.h>
#if defined(__x86_64__) || defined(__i386__)
#include <cpuid.h>       /* the waits: MONITORX */
#include <x86intrin.h>   /* the waits: rdtsc, lfence, pause */
#endif

#include "ctilrt.h"
#include "unix.h"
#ifdef CTIL_HAVE_SDL3
#include "sdl3.h"
#endif

uint8_t *CTIL_N(mem);
#if CTIL_SOFT_ALIAS
uint8_t **CTIL_N(fmem_soft);
uint8_t ***CTIL_N(wmem_soft);
size_t CTIL_N(wmem_soft_n);
#endif

void CTIL_N(trap)(const char *what, const char *where)
{
	fflush(stdout);
	fprintf(stderr, CTIL_NAME ": trap: %s at %s\n", what, where);
	abort();
}

/* where the console text goes: stdout, or stderr while it is an error's (host_console_error) */
static int console_error;
#define CONSOLE (console_error ? stderr : stdout)
/* 1 while the text on stdout has not ended its line (a guest's console text that ends mid-line): host_fresh_line
   starts the next answer on a line of its own */
static int console_mid;

static void console_ends(int c)
{
	if (!console_error)
		console_mid = c != '\n';
}

void CTIL_N(host_write_string)(const char *s)
{
	fputs(s, CONSOLE);
	if (*s)
		console_ends((unsigned char)s[strlen(s) - 1]);
}
void CTIL_N(host_write_dec)(int64_t x) { fprintf(CONSOLE, "%" PRId64, x); console_ends(0); }
void CTIL_N(host_write_udec)(uint64_t x) { fprintf(CONSOLE, "%" PRIu64, x); console_ends(0); }
void CTIL_N(host_write_hex)(uint64_t x, uint8_t digits) { fprintf(CONSOLE, "%0*" PRIX64, (int)digits, x); console_ends(0); }
void CTIL_N(host_newline)(void) { putc('\n', CONSOLE); console_ends('\n'); }

void CTIL_N(host_fresh_line)(void)
{
	if (console_mid) {
		putc('\n', stdout);
		console_mid = 0;
	}
}

/* The file a setting names (KIT_<SETTING>=PATH), opened: one that does not open is said, with the setting, the
 * path, why, and what the run does WITHOUT it */
static FILE *setting_file(const char *setting, const char *path, const char *mode, const char *without)
{
	FILE *f = fopen(path, mode);
	if (!f)
		fprintf(stderr, CTIL_NAME ": " CTIL_ENV_PREFIX "%s=%s: cannot open it (%s): %s\n", setting, path,
			strerror(errno), without);
	return f;
}

/* A setting whose one word is WORD (VAR its variable, KIT_<SETTING>) -> 1 when it says WORD. Another word is said
 * once, with what the run does WITH it as it is */
static int setting_word(const char *var, const char *word, int *said, const char *with)
{
	const char *v = getenv(var);
	if (!v || !*v)
		return 0;
	if (!strcmp(v, word))
		return 1;
	if (!*said) {
		*said = 1;
		fprintf(stderr, CTIL_NAME ": %s=%s: the one value it takes is %s: %s\n", var, v, word, with);
	}
	return 0;
}

static int setting_none(const char *var, int *said, const char *with)
{
	return setting_word(var, "none", said, with);
}

/* what a save state's load adds to the host's monotonic clock, so the guest's clock goes on from the saved one
 * on another boot (where the host's starts again from 0) */
static int64_t guest_clock_shift_ns;

/* the guest's clock: the host's monotonic nanoseconds, shifted */
static uint64_t guest_clock_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec + (uint64_t)guest_clock_shift_ns;
}

uint64_t CTIL_N(host_timebase)(void)
{
	uint64_t ns = guest_clock_ns();
	/* 79 800 000 ticks per second */
	return ns / 1000000000u * 79800000u + ns % 1000000000u * 798u / 10000u;
}

uint64_t CTIL_N(host_a64_counter)(uint32_t hz)
{
	uint64_t ns = guest_clock_ns();
	/* whole seconds, then the rest: below 10^9 * 2^32, no overflow */
	return ns / 1000000000u * hz + ns % 1000000000u * hz / 1000000000u;
}

/* the a57 model's 19.2 MHz (src/isa/a32/model/a57.lisp) */
uint64_t CTIL_N(host_a32_counter)(void) { return CTIL_N(host_a64_counter)(19200000u); }

/* ---- host files (src/lib/hosts.lisp) ---- */

#define HOST_FILE_MAX 16
static int host_fd[HOST_FILE_MAX] = {-1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1};
static int CTIL_N(argc);
static char **CTIL_N(argv);
static char last_opened[4096]; /* the host file opened last: the image a disc key is for */

/* the LEN guest bytes at EA as a NUL-terminated string in BUF; 0 if too long */
static char *guest_string(uint32_t ea, uint32_t len, char *buf, size_t size)
{
	uint32_t i;
	if (len >= size)
		return NULL;
	for (i = 0; i < len; i++)
		buf[i] = (char)*CTIL_N(mem_at)((uint32_t)(ea + i));
	buf[len] = 0;
	return buf;
}

int32_t CTIL_N(host_file_open)(uint32_t path, uint32_t len)
{
	char name[4096];
	int h, fd;
	if (!guest_string(path, len, name, sizeof name))
		return -1;
	for (h = 0; h < HOST_FILE_MAX && host_fd[h] >= 0; h++)
		;
	if (h == HOST_FILE_MAX)
		return -6;
	fd = open(name, O_RDONLY);
	if (fd < 0)
		return -1;
	host_fd[h] = fd;
	snprintf(last_opened, sizeof last_opened, "%s", name);
	return h;
}

static int host_file_fd(uint32_t h) { return h < HOST_FILE_MAX ? host_fd[h] : -1; }

/* ---- the C bitcode's system calls (src/isa/cbc/sys.lisp) ----
 * Its own numbers, the same on every host; a result is a value, or minus one of the error numbers of
 * tools/xcc's <errno.h>, which are Linux's. A pointer is a guest address in the flat memory. */

/* the host's error number as the bitcode's: Linux's are the same; elsewhere those <errno.h> names */
static int64_t cbc_err(int e)
{
#ifdef __linux__
	return -(int64_t)e;
#else
	static const struct { int host, cbc; } t[] = {
		{ENOENT, 2}, {EINTR, 4}, {EIO, 5}, {EBADF, 9}, {EAGAIN, 11}, {ENOMEM, 12}, {EACCES, 13},
		{EFAULT, 14}, {EEXIST, 17}, {ENOTDIR, 20}, {EISDIR, 21}, {EINVAL, 22}, {EMFILE, 24}, {ENOSPC, 28},
		{ESPIPE, 29}, {EROFS, 30}, {EPIPE, 32}, {EDOM, 33}, {ERANGE, 34}, {ENAMETOOLONG, 36},
		{ENOSYS, 38},
	};
	size_t i;

	for (i = 0; i < sizeof t / sizeof t[0]; i++)
		if (t[i].host == e)
			return -(int64_t)t[i].cbc;
	fprintf(stderr, "cbc sys: host error %d has no number in the bitcode's <errno.h>: EIO (5) in its place\n", e);
	return -5;
#endif
}

#if CTIL_WMEM_NATIVE
/* map in the native memory mode: pages in order from one reservation, which the system gives memory when they
 * are touched, as the flat memory's map gives them from 1 GiB up (unix.h) */
#define CBC_MAP_ROOM ((uint64_t)1 << 36)
uint64_t CTIL_N(cbc_map)(uint64_t n)
{
	static uint64_t base, next;
	uint64_t size = (n + 0xFFFFu) & ~(uint64_t)0xFFFFu, at;
	void *m;

	if (base == 0) {
		m = mmap(NULL, (size_t)(CBC_MAP_ROOM + 0x10000u), PROT_READ | PROT_WRITE,
			 MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
		if (m == MAP_FAILED) {
			fprintf(stderr, "cbc sys map: the reservation of 0x%" PRIx64 " bytes for the pages map gives "
			    "failed: %s\n", CBC_MAP_ROOM, strerror(errno));
			return 0;
		}
		base = ((uint64_t)(uintptr_t)m + 0xFFFFu) & ~(uint64_t)0xFFFFu;
		next = base;
	}
	if (size < n || size > base + CBC_MAP_ROOM - next)
		return 0;
	at = next;
	next += size;
	return at;
}
#endif

int64_t CTIL_N(host_cbc_sys)(uint32_t k, uint64_t a0, uint64_t a1, uint64_t a2, uint64_t a3, uint64_t a4,
                             uint64_t a5)
{
	char p0[4096], p1[4096];
	uint8_t *p;
	uint32_t m;
	int flags;
	ssize_t n;
	off_t off;
	struct timespec ts;

	(void)a3;
	(void)a4;
	(void)a5;
	switch (k) {
	case 1: /* read */
		m = CTIL_N(cbc_span)(a1, a2, &p);
		n = read((int)a0, p, m);
		return n < 0 ? cbc_err(errno) : n;
	case 2: /* write: what the resolute's own streams hold on fd 1 and 2 first, in order */
		if (a0 == 1)
			fflush(stdout);
		else if (a0 == 2)
			fflush(stderr);
		m = CTIL_N(cbc_span)(a1, a2, &p);
		n = write((int)a0, p, m);
		return n < 0 ? cbc_err(errno) : n;
	case 3: /* open: the bitcode's flags are Linux's */
		if (!CTIL_N(cbc_path)(a0, p0, sizeof p0))
			return cbc_err(ENAMETOOLONG);
		flags = (a1 & 3) == 0 ? O_RDONLY : (a1 & 3) == 1 ? O_WRONLY : O_RDWR;
		flags |= (a1 & 0x40 ? O_CREAT : 0) | (a1 & 0x200 ? O_TRUNC : 0) | (a1 & 0x400 ? O_APPEND : 0);
		n = open(p0, flags | O_CLOEXEC, (mode_t)a2);
		return n < 0 ? cbc_err(errno) : n;
	case 4: /* close */
		return close((int)a0) < 0 ? cbc_err(errno) : 0;
	case 5: /* seek */
		off = lseek((int)a0, (off_t)(int64_t)a1, a2 == 0 ? SEEK_SET : a2 == 1 ? SEEK_CUR : SEEK_END);
		return off < 0 ? cbc_err(errno) : (int64_t)off;
	case 6: /* unlink */
		if (!CTIL_N(cbc_path)(a0, p0, sizeof p0))
			return cbc_err(ENAMETOOLONG);
		return unlink(p0) < 0 ? cbc_err(errno) : 0;
	case 7: /* rename */
		if (!CTIL_N(cbc_path)(a0, p0, sizeof p0) || !CTIL_N(cbc_path)(a1, p1, sizeof p1))
			return cbc_err(ENAMETOOLONG);
		return rename(p0, p1) < 0 ? cbc_err(errno) : 0;
	case 8: /* clock: two 64-bit words, seconds then nanoseconds */
		if (clock_gettime(a0 == 0 ? CLOCK_REALTIME : CLOCK_MONOTONIC, &ts) < 0)
			return cbc_err(errno);
		{
			uint64_t two[2] = {(uint64_t)ts.tv_sec, (uint64_t)ts.tv_nsec};

			if (!CTIL_N(cbc_put)(a1, two, 16))
				return cbc_err(EFAULT);
		}
		return 0;
	case 9: /* getpid */
		return (int64_t)getpid();
	case 10: { /* map */
		uint64_t at = CTIL_N(cbc_map)(a0);

		return at ? (int64_t)at : cbc_err(ENOMEM);
	}
	case 11: /* unmap: map never gives the pages again, so they stay as they are */
		return 0;
	case 12: /* arg: the command line's argument a0 after the kit's name (host_arg's; the bitcode's
		  * sys maps the program's index to it: src/isa/cbc/sys.lisp) */
	case 13: { /* env: the environment's a0 */
		const char *v;

		if (k == 12) {
			/* 0xFFFFFFFE (sys.lisp's +cbc-arg-self+): the binary's own name, an ahead-of-time
			 * program's argument 0 */
			v = a0 == 0xFFFFFFFEu ? CTIL_N(argv)[0]
			    : a0 + 1 < (uint64_t)CTIL_N(argc) ? CTIL_N(argv)[a0 + 1] : NULL;
		} else {
			if (!CTIL_N(cbc_path)(a0, p0, sizeof p0))
				return cbc_err(ENAMETOOLONG);
			v = getenv(p0);
		}
		return v == NULL ? cbc_err(ENOENT) : CTIL_N(cbc_string_out)(v, a1, a2);
	}
	}
	fprintf(stderr, "cbc sys %" PRIu32 ": no such call (src/isa/cbc/sys.lisp: 1 to 13 reach the host, 0 ends "
	    "the program in the bitcode): -ENOSYS\n", k);
	return -38;
}

int64_t CTIL_N(host_cbc_hcall)(uint32_t k)
{
	fprintf(stderr, "cbc hcall %" PRIu32 ": this machine calls no host function (an ahead-of-time object does): "
	    "-ENOSYS\n", k);
	return -38;
}

int64_t CTIL_N(host_file_size)(uint32_t h)
{
	struct stat st;
	int fd = host_file_fd(h);
	if (fd < 0)
		return -4;
	if (fstat(fd, &st) != 0)
		return -5;
	return (int64_t)st.st_size;
}

int64_t CTIL_N(host_file_read)(uint32_t h, uint64_t off, uint32_t ea, uint32_t n)
{
	int fd = host_file_fd(h);
	uint64_t done = 0, room = CTIL_N(mem_room)(ea);
	if (fd < 0)
		return -4;
	if (n > room)
		n = (uint32_t)room;
	while (done < n) {
		uint32_t at = (uint32_t)(ea + done);
		size_t step = (size_t)(n - done);
		uint8_t *dst;
		ssize_t k;
#if CTIL_SOFT_ALIAS
		if (__atomic_load_n(&CTIL_N(fmem_soft), __ATOMIC_ACQUIRE) != NULL) {
			size_t page_rem = 4096u - (at & 4095u);
			if (step > page_rem)
				step = page_rem;
			dst = CTIL_N(mem_at)(at);
		} else
#endif
			dst = CTIL_N(mem) + at;
		k = pread(fd, dst, step, (off_t)(off + done));
		if (k < 0)
			return -5;
		if (k == 0)
			break;
		done += (uint64_t)k;
	}
	return (int64_t)done;
}

int32_t CTIL_N(host_file_close)(uint32_t h)
{
	int fd = host_file_fd(h);
	if (fd < 0)
		return -4;
	close(fd);
	host_fd[h] = -1;
	return 0;
}

void CTIL_N(host_write_bytes)(uint32_t ea, uint32_t len)
{
	uint32_t i;
	for (i = 0; i < len; i++)
		putchar(*CTIL_N(mem_at)((uint32_t)(ea + i)));
	if (len)
		console_mid = *CTIL_N(mem_at)((uint32_t)(ea + len - 1)) != '\n';
}

int32_t CTIL_N(host_arg)(uint32_t i, uint32_t ea, uint32_t max)
{
	size_t n;
	if ((int64_t)i + 1 >= CTIL_N(argc))
		return -1;
	n = strlen(CTIL_N(argv)[i + 1]);
	if (n > max)
		n = max;
	if (n > CTIL_N(mem_room)(ea))
		n = (size_t)CTIL_N(mem_room)(ea);
	CTIL_N(mem_copy_to)(ea, (const uint8_t *)CTIL_N(argv)[i + 1], (uint32_t)n);
	return (int32_t)n;
}

/* 32 hex digits -> 16 bytes at guest EA; 0, or -1 when S is not that */
static int32_t put_hex_key(const char *s, uint32_t ea)
{
	int i;
	if (!s || strlen(s) != 32)
		return -1;
	for (i = 0; i < 16; i++) {
		unsigned v;
		if (sscanf(s + 2 * i, "%2x", &v) != 1)
			return -1;
		*CTIL_N(mem_at)((uint32_t)(ea + i)) = (uint8_t)v;
	}
	return 0;
}

/* ---- the PS3 loader's host interfaces (src/sys/ps3/loader/hosts.lisp) ---- */

/* the first 32 characters of the file PATH (a .dkey holds the key as hex) */
static int read_key_file(const char *path, char *hex)
{
	FILE *f = fopen(path, "rb");
	size_t k;
	if (!f)
		return -1;
	k = fread(hex, 1, 32, f);
	fclose(f);
	hex[k] = 0;
	return k == 32 ? 0 : -1;
}

/* the disc key, in this order: $KIT_DISC_KEY as 32 hex digits, or the name of
 * a .dkey file; else <dir>/<image name>.dkey, the image being the host file
 * opened last (the loader asks right after opening it), <dir> $KIT_KEYS_DIR
 * or else the directory "keys" beside the image. The key is never printed. */
int32_t CTIL_N(host_disc_key)(uint32_t ea)
{
	const char *k = getenv(CTIL_ENV("DISC_KEY")), *dir = getenv(CTIL_ENV("KEYS_DIR"));
	char hex[33], path[8192], image[4096], *base, *dot;
	int n;
	if (k && *k)
		return put_hex_key(k, ea) == 0 || (read_key_file(k, hex) == 0 && put_hex_key(hex, ea) == 0) ? 0 : -1;
	if (!last_opened[0])
		return -1;
	snprintf(image, sizeof image, "%s", last_opened);
	base = strrchr(image, '/');
	if (base)
		*base++ = 0;
	else
		base = image;
	dot = strrchr(base, '.');
	if (dot)
		*dot = 0;
	if (dir && *dir)
		n = snprintf(path, sizeof path, "%s/%s.dkey", dir, base);
	else
		n = snprintf(path, sizeof path, "%s/keys/%s.dkey", base == image ? "." : image, base);
	/* a path cut short would name another file: no key, not that file's */
	if (n < 0 || (size_t)n >= sizeof path)
		return -1;
	return read_key_file(path, hex) == 0 && put_hex_key(hex, ea) == 0 ? 0 : -1;
}

/* an NPDRM license: $KIT_RAP_DIR/<content id>.rap, else $KIT_KLICENSEE
 * (32 hex digits) */
int32_t CTIL_N(host_npdrm_license)(uint32_t cid, uint32_t ea)
{
	const char *dir = getenv(CTIL_ENV("RAP_DIR"));
	char id[49], path[4096];
	if (dir && guest_string(cid, 48, id, sizeof id)) {
		FILE *f;
		snprintf(path, sizeof path, "%s/%s.rap", dir, id);
		f = fopen(path, "rb");
		if (f) {
			uint8_t rap[16];
			size_t k = fread(rap, 1, 16, f);
			fclose(f);
			if (k == 16) {
				memcpy(CTIL_N(mem_at)(ea + 15) - 15, rap, 16);
				return 1;
			}
		}
	}
	return put_hex_key(getenv(CTIL_ENV("KLICENSEE")), ea) == 0 ? 2 : -1;
}

/* where ScarletNX reads the Switch's keys files ([SCARLETNX] setup.c, snx_keys_found, and common.c,
 * snx_user_data_dir): its data folder ($XDG_DATA_HOME/scarletnx when that is absolute, else
 * ~/.local/share/scarletnx; ~/Library/Application Support/scarletnx on macOS), then ~/.switch. WHICH 0 is
 * prod.keys, 1 title.keys -> the length of the first path that is a file, written at EA (at most MAX bytes), or
 * -1 (src/sys/horizon/loader/keys.lisp) */
int32_t CTIL_N(host_nx_keys_path)(uint32_t which, uint32_t ea, uint32_t max)
{
	const char *name = which == 0 ? "prod.keys" : "title.keys";
	const char *home = getenv("HOME"), *xdg = getenv("XDG_DATA_HOME");
	char path[4096];
	struct stat st;
	int k;
	for (k = 0; k < 2; k++) {
		int n = -1;
		if (k == 1) {
			if (home && *home)
				n = snprintf(path, sizeof path, "%s/.switch/%s", home, name);
		}
#if defined(__APPLE__)
		else if (home && *home)
			n = snprintf(path, sizeof path, "%s/Library/Application Support/scarletnx/%s", home, name);
#else
		else if (xdg && xdg[0] == '/')
			n = snprintf(path, sizeof path, "%s/scarletnx/%s", xdg, name);
		else if (home && *home)
			n = snprintf(path, sizeof path, "%s/.local/share/scarletnx/%s", home, name);
#endif
		/* a path cut short would name another file */
		if (n < 0 || (size_t)n >= sizeof path || (uint32_t)n > max || stat(path, &st) != 0 || !S_ISREG(st.st_mode))
			continue;
	CTIL_N(mem_copy_to)(ea, (const uint8_t *)path, (uint32_t)n);
		return n;
	}
	return -1;
}

static int asset_dir_from_self(char *out, size_t size)
{
	char exe[4096];
	const char *a0 = CTIL_N(argv) ? CTIL_N(argv)[0] : NULL;
	const char *slash;
	size_t dlen;
	exe[0] = 0;
#if defined(__FreeBSD__) || defined(__DragonFly__)
	{
		int mib[4] = {CTL_KERN, KERN_PROC, KERN_PROC_PATHNAME, -1};
		size_t n = sizeof exe;
		if (sysctl(mib, 4, exe, &n, NULL, 0) != 0)
			exe[0] = 0;
	}
#elif defined(__linux__)
	{
		ssize_t n = readlink("/proc/self/exe", exe, sizeof exe - 1);
		if (n > 0)
			exe[n] = 0;
	}
#elif defined(__APPLE__)
	{
		uint32_t n = (uint32_t)sizeof exe;
		char tmp[4096];
		if (_NSGetExecutablePath(tmp, &n) == 0 && !realpath(tmp, exe))
			snprintf(exe, sizeof exe, "%s", tmp);
	}
#endif
	if (!exe[0] && a0 && *a0) {
		if (strchr(a0, '/')) {
			snprintf(exe, sizeof exe, "%s", a0);
		} else {
			const char *path = getenv("PATH");
			if (path && *path) {
				const char *p = path;
				while (*p) {
					const char *colon = strchr(p, ':');
					size_t len = colon ? (size_t)(colon - p) : strlen(p);
					if (len > 0 && len + 1 + strlen(a0) + 1 <= sizeof exe) {
						char cand[4096];
						snprintf(cand, sizeof cand, "%.*s/%s", (int)len, p, a0);
						if (access(cand, X_OK) == 0) {
							snprintf(exe, sizeof exe, "%s", cand);
							break;
						}
					}
					if (!colon)
						break;
					p = colon + 1;
				}
			}
		}
	}
	slash = strrchr(exe, '/');
	if (!slash)
		return 0;
	dlen = (size_t)(slash - exe);
	if (dlen == 0) {
		if (size < 2)
			return 0;
		out[0] = '/';
		out[1] = 0;
		return 1;
	}
	if (dlen >= size)
		return 0;
	memcpy(out, exe, dlen);
	out[dlen] = 0;
	return 1;
}

/* a build-tree or installed asset named by RLEN bytes at REL -> the resolved host path written at EA (at most
 * MAX bytes) and its length, or -1 when no candidate exists. Checks next to the running binary, ScarletNX's data
 * folder ($XDG_DATA_HOME/scarletnx, else ~/.local/share/scarletnx; ~/Library/Application Support/scarletnx on
 * macOS), then REL itself against the current folder. */
int32_t CTIL_N(host_asset_path)(uint32_t rel, uint32_t rlen, uint32_t ea, uint32_t max)
{
	char name[4096], dir[4096], path[4096];
	const char *home = getenv("HOME"), *xdg = getenv("XDG_DATA_HOME");
	struct stat st;
	int has_dir, k;
	if (rlen == 0 || !guest_string(rel, rlen, name, sizeof name))
		return -1;
	has_dir = asset_dir_from_self(dir, sizeof dir);
	for (k = 0; k < 3; k++) {
		int n = -1;
		if (k == 0) {
			if (has_dir)
				n = snprintf(path, sizeof path, "%s%s%s", dir,
					     dir[0] == '/' && dir[1] == 0 ? "" : "/", name);
		} else if (k == 1) {
#if defined(__APPLE__)
			if (home && *home)
				n = snprintf(path, sizeof path, "%s/Library/Application Support/scarletnx/%s", home,
					     name);
#else
			if (xdg && xdg[0] == '/')
				n = snprintf(path, sizeof path, "%s/scarletnx/%s", xdg, name);
			else if (home && *home)
				n = snprintf(path, sizeof path, "%s/.local/share/scarletnx/%s", home, name);
#endif
		} else {
			n = snprintf(path, sizeof path, "%s", name);
		}
		/* a path cut short would name another file */
		if (n <= 0 || (size_t)n >= sizeof path || (uint32_t)n > max || stat(path, &st) != 0 ||
		    !S_ISREG(st.st_mode))
			continue;
		CTIL_N(mem_copy_to)(ea, (const uint8_t *)path, (uint32_t)n);
		return n;
	}
	return -1;
}

/* where ScarletNX reads the 3DS keys ([SCARLETNX] setup.c, snx_ctr_keys_path): ~/.3ds/aes_keys.txt (%USERPROFILE%
 * where there is no HOME, as on Windows), as the Switch's are in ~/.switch -> the length of the path written at EA (at most MAX bytes) when it is a file, or -1
 * (src/sys/ctr/loader/crypt.lisp) */
int32_t CTIL_N(host_ctr_keys_path)(uint32_t ea, uint32_t max)
{
	const char *home = getenv("HOME");
	char path[4096];
	struct stat st;
	int n;
	if (!home || !*home)
		home = getenv("USERPROFILE");
	if (!home || !*home)
		return -1;
	n = snprintf(path, sizeof path, "%s/.3ds/aes_keys.txt", home);
	/* a path cut short would name another file */
	if (n < 0 || (size_t)n >= sizeof path || (uint32_t)n > max || stat(path, &st) != 0 || !S_ISREG(st.st_mode))
		return -1;
	CTIL_N(mem_copy_to)(ea, (const uint8_t *)path, (uint32_t)n);
	return n;
}

/* the text the 3DS's software keyboard answers in the player's place, $KIT_SWKBD_TEXT (--swkbd-text): its bytes
 * (UTF-8, as given) at EA, MAX at most -> how many it has, more than MAX when it is longer, or -1 when it is not set
 * (src/sys/ctr/service/applets.lisp) */
int32_t CTIL_N(host_swkbd_text)(uint32_t ea, uint32_t max)
{
	const char *t = getenv(CTIL_ENV("SWKBD_TEXT"));
	size_t n;
	if (!t)
		return -1;
	n = strlen(t);
	if (n > 0x7FFFFFFF)
		n = 0x7FFFFFFF;
	CTIL_N(mem_copy_to)(ea, (const uint8_t *)t, (uint32_t)(n < max ? n : max));
	return (int32_t)n;
}

/* ---- the host interfaces of src/sys/ps3/lv2 (hosts.lisp, fsdir.lisp, audio.lisp) ---- */

void CTIL_N(host_hle_log)(uint32_t what, const char *module, const char *name, uint32_t id)
{
	switch (what) {
	case 0: printf("hle: unknown NID %s 0x%08" PRIX32 "\n", module, id); break;
	case 1: printf("hle: TODO %s::%s (0x%08" PRIX32 ")\n", module, name, id); break;
	case 2: printf("lv2: unknown syscall %" PRIu32 "\n", id); break;
	default: printf("lv2: TODO syscall %" PRIu32 " %s\n", id, name); break;
	}
}

/* the TTY on stdout, or appended to the file $KIT_TTY_OUT when it is set */
uint32_t CTIL_N(host_tty_write)(uint32_t ch, uint32_t ea, uint32_t len)
{
	static FILE *tty;
	static int opened;
	uint32_t i;
	(void)ch;
	if (!opened) {
		const char *path = getenv(CTIL_ENV("TTY_OUT"));
		opened = 1;
		tty = path && *path ? setting_file("TTY_OUT", path, "ab", "the guest's TTY goes to stdout") : NULL;
	}
	for (i = 0; i < len; i++)
		putc(*CTIL_N(mem_at)((uint32_t)(ea + i)), tty ? tty : stdout);
	if (tty)
		fflush(tty);
	return len;
}

/* clock 0: monotonic microseconds since the first query; 1: since the epoch */
uint64_t CTIL_N(host_time_usec)(uint32_t clock)
{
	static uint64_t start;
	static int started;
	struct timespec ts;
	uint64_t us;
	if (clock != 0) {
		clock_gettime(CLOCK_REALTIME, &ts);
		return (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
	}
	clock_gettime(CLOCK_MONOTONIC, &ts);
	us = (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
	if (!started) {
		start = us;
		started = 1;
	}
	return us - start;
}

/* the run loop stops on *hle-stop*; the line matches the reference */
void CTIL_N(host_process_exit)(int32_t status)
{
	printf("process exit %" PRId32 "\n", status);
	fflush(stdout);
}

/* -- scripted pad 0: a pad script, the control mode -- */

/* CellPadData's digital bytes: digital1 in bits 0-7, digital2 in bits 8-15
   (the sdl3 resolute's mapping) */
static const struct {
	const char *name;
	uint32_t bit;
} pad_names[] = {
	{"select", 0x01}, {"l3", 0x02}, {"r3", 0x04}, {"start", 0x08}, {"up", 0x10}, {"right", 0x20},
	{"down", 0x40}, {"left", 0x80}, {"l2", 0x100}, {"r2", 0x200}, {"l1", 0x400}, {"r1", 0x800},
	{"triangle", 0x1000}, {"circle", 0x2000}, {"cross", 0x4000}, {"square", 0x8000},
};

static int pad_scripted;                /* a script or the control mode drives pad 0 */
static uint32_t pad_digital, pad_axes = 0x80808080u;
static FILE *pad_script, *pad_log;
static char pad_line[512];
static int pad_pending;                 /* pad_line holds the next script line */
static uint64_t pad_line_frame;
static uint64_t pad_touch[2];           /* the touch panels: host_pointer's value, 0 when not touched */

static uint32_t pad_axis(const char *v)
{
	double x = atof(v);
	long b = (long)(128.0 + x * 127.5);
	return (uint32_t)(b < 0 ? 0 : b > 255 ? 255 : b);
}

/* a place 0..1 across the window as host_pointer's 0..65535 */
static uint64_t pad_place(const char *v)
{
	double x = atof(v);
	long b = (long)(x * 65535.0 + 0.5);
	return (uint64_t)(b < 0 ? 0 : b > 65535 ? 65535 : b);
}

/* one pad command onto a pad's state: press NAME, release NAME, stick L|R X Y
   (-1..1, y down positive), touch front|rear X Y (0..1 from the top left),
   untouch front|rear, neutral -> 0, or -1 when it is not a pad command */
static int pad_command_on(const char *line, uint32_t *digital, uint32_t *axes, uint64_t touch[2])
{
	char verb[32], a[32], b[32], c[32];
	size_t i;
	int n = sscanf(line, "%31s %31s %31s %31s", verb, a, b, c);
	if (n >= 2 && (!strcmp(verb, "press") || !strcmp(verb, "release"))) {
		for (i = 0; i < sizeof pad_names / sizeof pad_names[0]; i++)
			if (!strcmp(a, pad_names[i].name)) {
				if (verb[0] == 'p')
					*digital |= pad_names[i].bit;
				else
					*digital &= ~pad_names[i].bit;
				return 0;
			}
		return -1;
	}
	if (n == 4 && !strcmp(verb, "stick")) {
		uint32_t x = pad_axis(b), y = pad_axis(c);
		if (a[0] == 'L' || a[0] == 'l')
			*axes = (*axes & 0xFFFF0000u) | x << 8 | y;
		else
			*axes = (*axes & 0x0000FFFFu) | x << 24 | y << 16;
		return 0;
	}
	if (n == 4 && !strcmp(verb, "touch") && (!strcmp(a, "front") || !strcmp(a, "rear"))) {
		touch[a[0] == 'r'] = (uint64_t)1 << 32 | pad_place(b) << 16 | pad_place(c);
		return 0;
	}
	if (n == 2 && !strcmp(verb, "untouch") && (!strcmp(a, "front") || !strcmp(a, "rear"))) {
		touch[a[0] == 'r'] = 0;
		return 0;
	}
	if (n >= 1 && !strcmp(verb, "neutral")) {
		*digital = 0;
		*axes = 0x80808080u;
		touch[0] = touch[1] = 0;
		return 0;
	}
	return -1;
}

/* a command onto the script's state (the pad script's, the control mode's) */
static int pad_command(const char *line)
{
	return pad_command_on(line, &pad_digital, &pad_axes, pad_touch);
}

static void pad_logged(uint64_t frame, const char *line)
{
	if (!pad_log) {
		static int tried;
		const char *path = getenv(CTIL_ENV("CONTROL_LOG"));
		if (!path || !*path || tried)
			return;
		tried = 1;
		pad_log = setting_file("CONTROL_LOG", path, "w", "the pad commands are not logged");
		if (!pad_log)
			return;
	}
	fprintf(pad_log, "%" PRIu64 " %s\n", frame, line);
	fflush(pad_log);
}

/* the pad script ($KIT_PAD_SCRIPT): lines "FRAME COMMAND" in frame order, a
   pad command applied once FRAME flips have happened; # starts a comment */
static void pad_script_apply(uint64_t frame)
{
	if (!pad_script && !pad_pending) {
		const char *path = getenv(CTIL_ENV("PAD_SCRIPT"));
		if (!path || !*path || pad_scripted == 2)
			return;
		pad_script = fopen(path, "r");
		pad_scripted = 2;
		if (!pad_script) {
			fprintf(stderr, "pad script %s: cannot open it\n", path);
			return;
		}
	}
	for (;;) {
		if (!pad_pending) {
			char *s;
			if (!pad_script || !fgets(pad_line, sizeof pad_line, pad_script))
				return;
			s = strchr(pad_line, '#');
			if (s)
				*s = 0;
			s = pad_line + strspn(pad_line, " \t");
			if (!*s || *s == '\n')
				continue;
			pad_line_frame = strtoull(s, &s, 10);
			memmove(pad_line, s + strspn(s, " \t"), strlen(s + strspn(s, " \t")) + 1);
			pad_line[strcspn(pad_line, "\n")] = 0;
			pad_pending = 1;
		}
		if (pad_line_frame > frame)
			return;
		if (pad_command(pad_line))
			fprintf(stderr, "pad script: not a pad command: %s\n", pad_line);
		pad_logged(frame, pad_line);
		pad_pending = 0;
	}
}

/* -- the live keyboard and pad over a script --
   A scripted run (a pad script, the control mode) still reads the keyboard and
   the first gamepad, unless KIT_INPUT is none, and merges them over the script
   each frame: a live press holds its button whatever the script says, a live
   stick off its centre wins for that stick. Each live press is said on the
   error stream ("pad: live press NAME at frame N") and counted, and the run
   ends with "run: touched by hand: N presses". With KIT_PAD_ROUTE (the
   --pad-route option) the input as the guest got it, script and live merged,
   is written there as a pad script, so a route played by hand replays.
   KIT_PAD_LIVE, a pad script read as live input, is the tests' hand; its line "close" is the window's close
   button (host_hand_close). */
static uint32_t live_digital, live_axes = 0x80808080u;   /* the hand's input this frame */
static uint64_t live_touch[2];
static uint32_t merged_digital, merged_axes = 0x80808080u; /* what pad 0 gives the guest */
static uint32_t route_digital, route_axes = 0x80808080u;   /* the last state the route wrote */
static uint64_t live_presses;
static FILE *pad_route, *live_script;
static char live_line[512];
static int live_pending, live_tried, route_tried;
static uint64_t live_line_frame;
static int hand_closed;   /* the hand's "close" applied */

static void pad_touched_say(void)
{
	printf("run: touched by hand: %" PRIu64 " presses\n", live_presses);
	fflush(stdout);
}

/* the tests' hand: KIT_PAD_LIVE's lines due by FRAME onto the live state */
static void live_script_apply(uint64_t frame)
{
	if (!live_tried) {
		const char *path = getenv(CTIL_ENV("PAD_LIVE"));
		live_tried = 1;
		if (path && *path)
			live_script = setting_file("PAD_LIVE", path, "r", "no live input from a file");
	}
	while (live_script) {
		if (!live_pending) {
			char *s;
			if (!fgets(live_line, sizeof live_line, live_script))
				return;
			s = strchr(live_line, '#');
			if (s)
				*s = 0;
			s = live_line + strspn(live_line, " \t");
			if (!*s || *s == '\n')
				continue;
			live_line_frame = strtoull(s, &s, 10);
			memmove(live_line, s + strspn(s, " \t"), strlen(s + strspn(s, " \t")) + 1);
			live_line[strcspn(live_line, "\n")] = 0;
			live_pending = 1;
		}
		if (live_line_frame > frame)
			return;
		if (!strcmp(live_line, "close"))
			hand_closed = 1;
		else if (pad_command_on(live_line, &live_digital, &live_axes, live_touch))
			fprintf(stderr, "pad live: not a pad command: %s\n", live_line);
		live_pending = 0;
	}
}

#ifdef CTIL_HAVE_SDL3
static int input_none(void);
#endif

/* a stick (L: the low 16 bits, R: the high) off its centre by more than a
   pad's rest wobble */
static int stick_moved(uint32_t axes, int right)
{
	uint32_t x = (axes >> (right ? 24 : 8)) & 0xFF, y = (axes >> (right ? 16 : 0)) & 0xFF;
	return x + 24 < 0x80 || x > 0x80 + 24 || y + 24 < 0x80 || y > 0x80 + 24;
}

/* a stick's byte B as the -1..1 a pad script gives it: (B - 127.5) / 127.5 is what pad_axis turns back into B
   (128 + x * 127.5 = B + 0.5, truncated), with room for the four decimals */
static void route_stick(uint64_t frame, uint32_t axes, int right)
{
	uint32_t x = (axes >> (right ? 24 : 8)) & 0xFF, y = (axes >> (right ? 16 : 0)) & 0xFF;
	fprintf(pad_route, "%" PRIu64 " stick %c %.4f %.4f\n", frame, right ? 'R' : 'L', ((double)x - 127.5) / 127.5,
		((double)y - 127.5) / 127.5);
}

static void pad_merge(uint64_t frame)
{
	static uint32_t last_hand;
	uint32_t was, hand, hand_axes, now;
	size_t i;
	live_script_apply(frame);
	hand = live_digital;
	hand_axes = live_axes;
#ifdef CTIL_HAVE_SDL3
	if (!input_none()) {
		uint32_t d, a;
		if (CTIL_N(sdl3_pad)(0, &d, &a) == 0) {
			hand |= d;
			if (stick_moved(a, 0))
				hand_axes = (hand_axes & 0xFFFF0000u) | (a & 0xFFFFu);
			if (stick_moved(a, 1))
				hand_axes = (hand_axes & 0x0000FFFFu) | (a & 0xFFFF0000u);
		}
	}
#endif
	was = last_hand;
	last_hand = hand;
	for (i = 0; i < sizeof pad_names / sizeof pad_names[0]; i++)
		if ((hand & pad_names[i].bit) && !(was & pad_names[i].bit)) {
			fprintf(stderr, "pad: live press %s at frame %" PRIu64 "\n", pad_names[i].name, frame);
			live_presses++;
		}
	merged_digital = pad_digital | hand;
	merged_axes = pad_axes;
	if (stick_moved(hand_axes, 0))
		merged_axes = (merged_axes & 0xFFFF0000u) | (hand_axes & 0xFFFFu);
	if (stick_moved(hand_axes, 1))
		merged_axes = (merged_axes & 0x0000FFFFu) | (hand_axes & 0xFFFF0000u);
	if (!route_tried) {
		const char *path = getenv(CTIL_ENV("PAD_ROUTE"));
		route_tried = 1;
		if (path && *path)
			pad_route = setting_file("PAD_ROUTE", path, "w", "the route is not written");
	}
	if (!pad_route)
		return;
	now = merged_digital;
	for (i = 0; i < sizeof pad_names / sizeof pad_names[0]; i++)
		if ((now ^ route_digital) & pad_names[i].bit)
			fprintf(pad_route, "%" PRIu64 " %s %s\n", frame, now & pad_names[i].bit ? "press" : "release",
				pad_names[i].name);
	if ((merged_axes ^ route_axes) & 0xFFFFu)
		route_stick(frame, merged_axes, 0);
	if ((merged_axes ^ route_axes) & 0xFFFF0000u)
		route_stick(frame, merged_axes, 1);
	route_digital = now;
	route_axes = merged_axes;
	fflush(pad_route);
}

void CTIL_N(host_pad_script_step)(uint64_t frame)
{
	static int said;
	pad_script_apply(frame);
	if (!pad_scripted)
		return;
	if (!said) {
		said = 1;
		atexit(pad_touched_say);
	}
	pad_merge(frame);
}

/* the control mode's next command from stdin. Pad commands are applied here
   and logged with FRAME (the log, $KIT_CONTROL_LOG, is a pad script).
   -> 0 quit (or the end of input), 1 run ARG frames, 2 a pad command done,
   3 shot, 4 status, 5 not a command, 6 save, 7 load (a state: the file in
   control_path), 8 trace ARG frames' draws */
static uint64_t control_arg;
static char control_path[4096]; /* the last save or load command's file */

/* 1 once the next command can be read without waiting (a line, or the input's end or an error, which the read
   says), 0 after USEC microseconds with none or on a signal (the caller looks at the stop). stdin is read
   unbuffered from here on, so what poll says of its descriptor is all there is to read. The hand's lines due by
   FRAME apply meanwhile, its close among them. */
uint32_t CTIL_N(host_control_wait)(uint64_t frame, uint32_t usec)
{
	static int unbuffered;
	struct pollfd in;
	if (!unbuffered) {
		setvbuf(stdin, NULL, _IONBF, 0);
		unbuffered = 1;
	}
	pad_scripted = pad_scripted ? pad_scripted : 1;
	live_script_apply(frame);
	fflush(stdout);
	in.fd = 0;
	in.events = POLLIN;
	in.revents = 0;
	return poll(&in, 1, (int)(usec / 1000u)) > 0 ? 1u : 0u;
}

/* 1 once the tests' hand closed the window (KIT_PAD_LIVE's "close") */
uint8_t CTIL_N(host_hand_close)(void)
{
	return (uint8_t)hand_closed;
}

uint32_t CTIL_N(host_control_read)(uint64_t frame)
{
	char line[512];
	pad_scripted = pad_scripted ? pad_scripted : 1;
	if (!fgets(line, sizeof line, stdin))
		return 0;
	line[strcspn(line, "\r\n")] = 0;
	if (!strncmp(line, "run", 3)) {
		control_arg = strtoull(line + 3, NULL, 10);
		if (control_arg == 0)
			control_arg = 1;
		return 1;
	}
	if (!strncmp(line, "trace", 5)) {
		control_arg = strtoull(line + 5, NULL, 10);
		return 8;
	}
	if (!strcmp(line, "quit"))
		return 0;
	if (!strcmp(line, "shot"))
		return 3;
	if (!strcmp(line, "status"))
		return 4;
	if ((!strncmp(line, "save ", 5) || !strncmp(line, "load ", 5)) && line[5]) {
		snprintf(control_path, sizeof control_path, "%s", line + 5);
		return line[0] == 's' ? 6 : 7;
	}
	if (pad_command(line) == 0) {
		pad_logged(frame, line);
		return 2;
	}
	return 5;
}

uint64_t CTIL_N(host_control_arg)(void)
{
	return control_arg;
}

#ifdef CTIL_HAVE_SDL3
/* KIT_INPUT=none: no SDL input */
static int input_none(void)
{
	static int said;
	return setting_none(CTIL_ENV("INPUT"), &said, "the keyboard and the first gamepad are read");
}
#endif

/* pad 0 is connected; its buttons and sticks come from a pad script or the
 * control mode when one drives it, else from SDL 3 (the sdl3 resolute: a
 * gamepad, the window's keyboard) in a build with it, unless $KIT_INPUT is
 * "none"; otherwise nothing is pressed */
static int pad_read(uint32_t port, uint32_t *digital, uint32_t *axes)
{
	if (pad_scripted) {
		*digital = port == 0 ? merged_digital : 0;
		*axes = port == 0 ? merged_axes : 0x80808080u;
		return port == 0 ? 0 : -1;
	}
#ifdef CTIL_HAVE_SDL3
	if (!input_none() && CTIL_N(sdl3_pad)(port, digital, axes) == 0)
		return 0;
#endif
	*digital = 0;
	*axes = 0x80808080u;
	return port == 0 ? 0 : -1;
}

uint64_t CTIL_N(host_pad_state)(uint32_t port)
{
	uint32_t d, a;
	return pad_read(port, &d, &a) == 0 ? (uint64_t)1 << 32 | d : 0;
}

uint32_t CTIL_N(host_pad_axes)(uint32_t port)
{
	uint32_t d, a;
	pad_read(port, &d, &a);
	return a;
}

/* a touch panel: the pad script's or the control mode's touch commands when
 * one drives the pad, else the window's mouse (SDL 3), else none */
uint64_t CTIL_N(host_pointer)(uint32_t panel)
{
	if (panel > 1)
		return 0;
	if (pad_scripted)
		return pad_touch[panel];
#ifdef CTIL_HAVE_SDL3
	{
		uint32_t x, y;
		if (!input_none() && CTIL_N(sdl3_pointer)(panel, &x, &y) == 0)
			return (uint64_t)1 << 32 | (uint64_t)x << 16 | y;
	}
#endif
	return 0;
}

/* -- the guest file system -- */

enum { FS_ENOENT = -1, FS_EEXIST = -2, FS_EISDIR = -3, FS_EBADF = -4, FS_EIO = -5, FS_EMFILE = -6,
       FS_EINVAL = -7, FS_ENOTDIR = -8, FS_ENOTEMPTY = -9 };

static int fs_error(int e)
{
	switch (e) {
	case ENOENT: return FS_ENOENT;
	case EEXIST: return FS_EEXIST;
	case EISDIR: return FS_EISDIR;
	case EBADF: return FS_EBADF;
	case EMFILE: case ENFILE: return FS_EMFILE;
	case EINVAL: return FS_EINVAL;
	case ENOTDIR: return FS_ENOTDIR;
	case ENOTEMPTY: return FS_ENOTEMPTY;
	default: return FS_EIO;
	}
}

static const char *fs_root(void)
{
	static int made;
	const char *root = getenv(CTIL_ENV("FS_ROOT"));
	char p[4096];
	if (!root || !*root)
		root = CTIL_NAME "-fs";
	if (!made) {
		static const char *mounts[] = {"/dev_hdd0", "/dev_hdd1", "/dev_usb000", "/dev_bdvd", "/app_home"};
		unsigned i;
		made = 1;
		mkdir(root, 0777);
		for (i = 0; i < sizeof mounts / sizeof *mounts; i++) {
			snprintf(p, sizeof p, "%s%s", root, mounts[i]);
			mkdir(p, 0777);
		}
	}
	return root;
}

/* /dev_flash's host directory DIR, from FLASH (KIT_FLASH, --flash) or by default FS-ROOT/dev_flash: said
 * once, the first time the guest looks at the flash, with the setting in effect and whether DIR is a
 * firmware dump (a directory) */
static void fs_flash_said(const char *flash, const char *dir)
{
	static int said;
	struct stat st;
	int dump;
	if (said)
		return;
	said = 1;
	dump = !stat(dir, &st) && S_ISDIR(st.st_mode);
	if (flash && *flash)
		fprintf(stderr, CTIL_NAME ": " CTIL_ENV("FLASH") "=%s (--flash): %s\n", flash,
			dump ? "/dev_flash is this firmware dump, read-only"
			     : "not a directory, so /dev_flash has no firmware dump: only the HLE's own files of it open");
	else
		fprintf(stderr, CTIL_NAME ": /dev_flash: " CTIL_ENV("FLASH") " (--flash) is not set, so its default "
			"FS-ROOT/dev_flash, %s, is in effect: %s\n", dir,
			dump ? "a firmware dump, read-only"
			     : "not a directory, so no firmware dump: only the HLE's own files of it open");
}

/* the host path of guest path G in BUF: under the disc's, app_home's, the
 * flash's or the fs root, as they are now; NULL when it does not fit */
static char *fs_host_path(const char *g, char *buf, size_t size)
{
	const char *bdvd = getenv(CTIL_ENV("BDVD")), *home = getenv(CTIL_ENV("APP_HOME"));
	int n;
	if (bdvd && *bdvd && !strncmp(g, "/dev_bdvd", 9) && (g[9] == 0 || g[9] == '/'))
		n = snprintf(buf, size, "%s%s", bdvd, g + 9);
	else if (home && *home && !strncmp(g, "/app_home", 9) && (g[9] == 0 || g[9] == '/'))
		n = snprintf(buf, size, "%s%s", home, g + 9);
	else if (!strncmp(g, "/dev_flash", 10) && (g[10] == 0 || g[10] == '/')) {
		const char *flash = getenv(CTIL_ENV("FLASH"));
		char dir[4096];
		int d = flash && *flash ? snprintf(dir, sizeof dir, "%s", flash)
		                        : snprintf(dir, sizeof dir, "%s/dev_flash", fs_root());
		if (d < 0 || (size_t)d >= sizeof dir)
			return NULL;
		fs_flash_said(flash, dir);
		n = snprintf(buf, size, "%s%s", dir, g + 10);
	} else
		n = snprintf(buf, size, "%s%s", fs_root(), g);
	return n < 0 || (size_t)n >= size ? NULL : buf;
}

/* the host path of the LEN-byte guest path at EA (checked by fs.lisp) in
 * BUF; NULL when it does not fit */
static char *fs_path(uint32_t ea, uint32_t len, char *buf, size_t size)
{
	char g[1024];
	return guest_string(ea, len, g, sizeof g) ? fs_host_path(g, buf, size) : NULL;
}

#define FS_MAX 64
static int fs_fd[FS_MAX];
static int fs_fd_used[FS_MAX];
static uint32_t fs_fd_flags[FS_MAX];
static char *fs_fd_path[FS_MAX];  /* the host path */
static char *fs_fd_guest[FS_MAX]; /* the guest path it was opened by: a save state names the file by it */

static int fs_handle(uint32_t h) { return h < FS_MAX && fs_fd_used[h] ? fs_fd[h] : -1; }

/* The time of the files and directories the guest changes. A system whose clock is virtual (LV2 on the
 * deterministic scheduler) defines the entry fs_clock, which gives the guest's date through
 * host_fs_guest_time, so that a file's time reads the same in every run; with no entry, or a date below 0
 * (host threads), the host's own times stand. */
#if defined(__APPLE__)
__attribute__((weak)) void CTIL_N(fs_clock)(void) {}
#elif defined(__GNUC__)
__attribute__((weak))
void CTIL_N(fs_clock)(void);
#else
void CTIL_N(fs_clock)(void);
#endif
static int64_t fs_guest_seconds = -1;

void CTIL_N(host_fs_guest_time)(int64_t seconds) { fs_guest_seconds = seconds; }

static int fs_guest_now(struct timespec ts[2])
{
	if (!CTIL_N(fs_clock))
		return 0;
	fs_guest_seconds = -1;
	CTIL_N(fs_clock)();
	if (fs_guest_seconds < 0)
		return 0;
	ts[0].tv_sec = ts[1].tv_sec = (time_t)fs_guest_seconds;
	ts[0].tv_nsec = ts[1].tv_nsec = 0;
	return 1;
}

static void fs_stamp_fd(int fd)
{
	struct timespec ts[2];
	if (fs_guest_now(ts))
		futimens(fd, ts);
}

static void fs_stamp_path(const char *p)
{
	struct timespec ts[2];
	if (fs_guest_now(ts))
		utimensat(AT_FDCWD, p, ts, 0);
}

/* the directory that holds P, whose entries changed */
static void fs_stamp_parent(const char *p)
{
	char d[4096];
	char *slash;
	size_t n = strlen(p);
	if (n >= sizeof d)
		return;
	memcpy(d, p, n + 1);
	slash = strrchr(d, '/');
	if (!slash || slash == d)
		return;
	*slash = 0;
	fs_stamp_path(d);
}

int32_t CTIL_N(host_fs_open)(uint32_t path, uint32_t len, uint32_t flags)
{
	char g[1024], p[4096];
	struct stat st;
	int h, fd, of;
	if (!guest_string(path, len, g, sizeof g) || !fs_host_path(g, p, sizeof p))
		return FS_EINVAL;
	for (h = 0; h < FS_MAX && fs_fd_used[h]; h++)
		;
	if (h == FS_MAX)
		return FS_EMFILE;
	switch (flags & 3) {
	case 0: of = O_RDONLY; break;
	case 1: of = O_WRONLY; break;
	default: of = O_RDWR; break;
	}
	if (flags & 0100) of |= O_CREAT;
	if (flags & 0200) of |= O_EXCL;
	if (flags & 01000) of |= O_TRUNC;
	if (flags & 02000) of |= O_APPEND;
	{
		int existed = stat(p, &st) == 0;
		if (existed && S_ISDIR(st.st_mode))
			return FS_EISDIR;
		fd = open(p, of, 0666);
		if (fd < 0)
			return fs_error(errno);
		if (!existed)
			fs_stamp_parent(p);
		if (!existed || (of & O_TRUNC))
			fs_stamp_fd(fd);
	}
	fs_fd[h] = fd;
	fs_fd_used[h] = 1;
	fs_fd_flags[h] = flags;
	free(fs_fd_path[h]);
	fs_fd_path[h] = strdup(p);
	free(fs_fd_guest[h]);
	fs_fd_guest[h] = strdup(g);
	return h;
}

int32_t CTIL_N(host_fs_close)(uint32_t h)
{
	int fd = fs_handle(h);
	if (fd < 0)
		return FS_EBADF;
	close(fd);
	fs_fd_used[h] = 0;
	return 0;
}

int64_t CTIL_N(host_fs_read)(uint32_t h, uint32_t ea, uint64_t n)
{
	int fd = fs_handle(h);
	uint64_t done = 0, room = CTIL_N(mem_room)(ea);
	if (fd < 0)
		return FS_EBADF;
	if (n > room)
		n = room;
	while (done < n) {
		uint32_t at = (uint32_t)(ea + done);
		size_t step = (size_t)(n - done);
		uint8_t *dst;
		ssize_t k;
#if CTIL_SOFT_ALIAS
		if (__atomic_load_n(&CTIL_N(fmem_soft), __ATOMIC_ACQUIRE) != NULL) {
			size_t page_rem = 4096u - (at & 4095u);
			if (step > page_rem)
				step = page_rem;
			dst = CTIL_N(mem_at)(at);
		} else
#endif
			dst = CTIL_N(mem) + at;
		k = read(fd, dst, step);
		if (k < 0)
			return FS_EIO;
		if (k == 0)
			break;
		done += (uint64_t)k;
	}
	return (int64_t)done;
}

int64_t CTIL_N(host_fs_write)(uint32_t h, uint32_t ea, uint64_t n)
{
	int fd = fs_handle(h);
	uint64_t done = 0, room = CTIL_N(mem_room)(ea);
	if (fd < 0)
		return FS_EBADF;
	if (n > room)
		n = room;
	while (done < n) {
		uint32_t at = (uint32_t)(ea + done);
		size_t step = (size_t)(n - done);
		const uint8_t *src;
		ssize_t k;
#if CTIL_SOFT_ALIAS
		if (__atomic_load_n(&CTIL_N(fmem_soft), __ATOMIC_ACQUIRE) != NULL) {
			size_t page_rem = 4096u - (at & 4095u);
			if (step > page_rem)
				step = page_rem;
			src = CTIL_N(mem_at)(at);
		} else
#endif
			src = CTIL_N(mem) + at;
		k = write(fd, src, step);
		if (k <= 0)
			return FS_EIO;
		done += (uint64_t)k;
	}
	fs_stamp_fd(fd);
	return (int64_t)done;
}

int64_t CTIL_N(host_fs_seek)(uint32_t h, int64_t off, uint32_t whence)
{
	int fd = fs_handle(h);
	off_t r;
	if (fd < 0)
		return FS_EBADF;
	r = lseek(fd, (off_t)off, whence == 0 ? SEEK_SET : whence == 1 ? SEEK_CUR : SEEK_END);
	return r < 0 ? FS_EINVAL : (int64_t)r;
}

int64_t CTIL_N(host_fs_size)(uint32_t h)
{
	int fd = fs_handle(h);
	struct stat st;
	if (fd < 0)
		return FS_EBADF;
	return fstat(fd, &st) == 0 ? (int64_t)st.st_size : FS_EIO;
}

int64_t CTIL_N(host_fs_stat)(uint32_t path, uint32_t len)
{
	char p[4096];
	struct stat st;
	if (!fs_path(path, len, p, sizeof p))
		return FS_EINVAL;
	if (stat(p, &st) != 0)
		return fs_error(errno);
	return S_ISDIR(st.st_mode) ? FS_EISDIR : (int64_t)st.st_size;
}

int32_t CTIL_N(host_fs_mkdir)(uint32_t path, uint32_t len)
{
	char p[4096];
	if (!fs_path(path, len, p, sizeof p))
		return FS_EINVAL;
	if (mkdir(p, 0777) != 0)
		return fs_error(errno);
	fs_stamp_path(p);
	fs_stamp_parent(p);
	return 0;
}

int32_t CTIL_N(host_fs_unlink)(uint32_t path, uint32_t len)
{
	char p[4096];
	struct stat st;
	if (!fs_path(path, len, p, sizeof p))
		return FS_EINVAL;
	if (stat(p, &st) != 0)
		return fs_error(errno);
	if (S_ISDIR(st.st_mode))
		return FS_EISDIR;
	if (unlink(p) != 0)
		return fs_error(errno);
	fs_stamp_parent(p);
	return 0;
}

int32_t CTIL_N(host_fs_rmdir)(uint32_t path, uint32_t len)
{
	char p[4096];
	struct stat st;
	if (!fs_path(path, len, p, sizeof p))
		return FS_EINVAL;
	if (stat(p, &st) != 0)
		return fs_error(errno);
	if (!S_ISDIR(st.st_mode))
		return FS_ENOTDIR;
	if (rmdir(p) == 0) {
		fs_stamp_parent(p);
		return 0;
	}
	return errno == EEXIST ? FS_ENOTEMPTY : fs_error(errno);   /* POSIX allows either */
}

int32_t CTIL_N(host_fs_rename)(uint32_t from, uint32_t flen, uint32_t to, uint32_t tlen)
{
	char f[4096], t[4096];
	if (!fs_path(from, flen, f, sizeof f) || !fs_path(to, tlen, t, sizeof t))
		return FS_EINVAL;
	if (rename(f, t) == 0) {
		fs_stamp_parent(f);
		fs_stamp_parent(t);
		return 0;
	}
	return errno == EEXIST ? FS_ENOTEMPTY : fs_error(errno);
}

static int fs_name_cmp(const void *a, const void *b)
{
	return strcmp(*(char *const *)a, *(char *const *)b);
}

/* entry INDEX of the directory, sorted by name, without . and .. */
/* entry INDEX of the host directory P, by name in byte order: its name (at
   most MAX bytes) at guest NAME -> its length, | 0x10000 for a directory */
static int32_t dir_entry(const char *p, uint32_t index, uint32_t name, uint32_t max)
{
	char q[4096];
	char **names = NULL;
	size_t n = 0, cap = 0, i;
	struct dirent *e;
	struct stat st;
	int32_t r = FS_ENOENT;
	DIR *d;
	if (stat(p, &st) != 0)
		return fs_error(errno);
	if (!S_ISDIR(st.st_mode))
		return FS_ENOTDIR;
	d = opendir(p);
	if (!d)
		return fs_error(errno);
	while ((e = readdir(d)) != NULL) {
		if (!strcmp(e->d_name, ".") || !strcmp(e->d_name, ".."))
			continue;
		if (n == cap) {
			char **m = realloc(names, (cap = cap ? 2 * cap : 32) * sizeof *names);
			if (!m)
				break;
			names = m;
		}
		names[n] = strdup(e->d_name);
		if (names[n])
			n++;
	}
	closedir(d);
	qsort(names, n, sizeof *names, fs_name_cmp);
	if (index < n) {
		size_t k = strlen(names[index]);
		int m;
		if (k > max)
			k = max;
		if (k)
			memcpy(CTIL_N(mem_at)((uint32_t)(name + k - 1)) - (k - 1), names[index], k);
		/* a path cut short would name another entry: not asked about */
		m = snprintf(q, sizeof q, "%s/%s", p, names[index]);
		r = (int32_t)k + (m >= 0 && (size_t)m < sizeof q && stat(q, &st) == 0 && S_ISDIR(st.st_mode) ? 0x10000 : 0);
	}
	for (i = 0; i < n; i++)
		free(names[i]);
	free(names);
	return r;
}

int32_t CTIL_N(host_fs_dirent)(uint32_t path, uint32_t len, uint32_t index, uint32_t name, uint32_t max)
{
	char p[4096];
	if (!fs_path(path, len, p, sizeof p))
		return FS_EINVAL;
	return dir_entry(p, index, name, max);
}

/* the same, of a host directory named by its own path (a game's folder) */
int32_t CTIL_N(host_file_dirent)(uint32_t path, uint32_t len, uint32_t index, uint32_t name, uint32_t max)
{
	char p[4096];
	if (!guest_string(path, len, p, sizeof p))
		return FS_EINVAL;
	return dir_entry(p, index, name, max);
}

int64_t CTIL_N(host_fs_mtime)(uint32_t path, uint32_t len)
{
	char p[4096];
	struct stat st;
	if (!fs_path(path, len, p, sizeof p))
		return FS_EINVAL;
	return stat(p, &st) == 0 ? (int64_t)st.st_mtime : fs_error(errno);
}

/* the longest name that a folder of the guest file system takes: NAME_MAX
 * of its root (255 when the host does not say) */
uint32_t CTIL_N(host_fs_name_max)(void)
{
	long n = pathconf(fs_root(), _PC_NAME_MAX);
	return n > 0 && n < 65536 ? (uint32_t)n : 255;
}

int32_t CTIL_N(host_fs_ftruncate)(uint32_t h, uint64_t size)
{
	int fd = fs_handle(h);
	if (fd < 0 || (fs_fd_flags[h] & 3) == 0)
		return FS_EBADF;
	if (ftruncate(fd, (off_t)size) != 0)
		return fs_error(errno);
	fs_stamp_fd(fd);
	return 0;
}

/* -- audio: the ports' blocks are mixed to stereo 48 kHz s16le, then
 * written raw to $KIT_AUDIO_OUT when it is set; otherwise played through
 * SDL3 (built with CTIL_HAVE_SDL3, tools/ctil/resolute/sdl3), or dropped.
 * $KIT_AUDIO=none drops it even with SDL3. -- */

#ifdef CTIL_HAVE_SDL3
#define AUDIO_MAX_QUEUED_MS 200 /* the emulator may run ahead of real time */
#endif

static float audio_mix[256][2];
static FILE *audio_out;
static int audio_opened;
static int audio_sdl;

static void audio_open(void)
{
	static int said;
	const char *path = getenv(CTIL_ENV("AUDIO_OUT"));
	int none = setting_none(CTIL_ENV("AUDIO"), &said, "the audio plays");
	audio_opened = 1;
	if (path && *path) {
		audio_out = setting_file("AUDIO_OUT", path, "wb", "the audio is neither written nor played");
		return;
	}
#ifdef CTIL_HAVE_SDL3
	if (!none) {
		static int said_queue;
		int adaptive = setting_word(CTIL_ENV("AUDIO_QUEUE"), "adaptive", &said_queue,
		                            "the queue stays as deep as it filled while the device opened");
		audio_sdl = CTIL_N(sdl3_audio_open)(adaptive) == 0;
	}
#else
	(void)none;
#endif
}

static float audio_sample(uint32_t ea)
{
	uint32_t u = CTIL_N(host_mem_read32)(ea);
	float f;
	memcpy(&f, &u, sizeof f);
	return f;
}

void CTIL_N(host_audio_block)(uint32_t port, uint32_t ea, uint32_t channels, uint32_t level)
{
	float lv;
	uint32_t i;
	(void)port;
	if (!audio_opened)
		audio_open();
	if (!audio_out && !audio_sdl)
		return;
	memcpy(&lv, &level, sizeof lv);
	for (i = 0; i < 256; i++) {
		uint32_t s = ea + i * channels * 4;
		float l = audio_sample(s), r = channels > 1 ? audio_sample(s + 4) : l;
		if (channels >= 6) {
			/* L R C LFE Ls Rs (Lb Rb): fold the centre and surrounds in */
			float c = audio_sample(s + 8) * 0.7071f;
			l += c + audio_sample(s + 16) * 0.7071f;
			r += c + audio_sample(s + 20) * 0.7071f;
			if (channels >= 8) {
				l += audio_sample(s + 24) * 0.7071f;
				r += audio_sample(s + 28) * 0.7071f;
			}
		}
		audio_mix[i][0] += l * lv;
		audio_mix[i][1] += r * lv;
	}
}

void CTIL_N(host_audio_period)(uint64_t counter)
{
	unsigned char out[256 * 4];
	int i, c;
	(void)counter;
	if (!audio_out && !audio_sdl)
		return;
	for (i = 0; i < 256; i++)
		for (c = 0; c < 2; c++) {
			float x = audio_mix[i][c] * 32767.0f;
			long v = x > 32767.0f ? 32767 : x < -32768.0f ? -32768 : (long)x;
			out[4 * i + 2 * c] = (unsigned char)(v & 0xFF);
			out[4 * i + 2 * c + 1] = (unsigned char)((v >> 8) & 0xFF);
			audio_mix[i][c] = 0;
		}
	if (audio_out) {
		fwrite(out, 1, sizeof out, audio_out);
		fflush(audio_out);
	}
#ifdef CTIL_HAVE_SDL3
	if (audio_sdl)
		CTIL_N(sdl3_audio_push)(out, sizeof out, AUDIO_MAX_QUEUED_MS);
#endif
}

/* ---- save states (src/run/hosts.lisp; docs/run.md, "Save states") ----
 *
 * A state file holds the description's state globals (CTIL_N(state)[],
 * which ctil generates from core's define-state, empty without one), the
 * platform's share of the machine (pad 0, the guest's open host files) and
 * the guest memory's resident pages that are not all zero
 * (mincore: a page swapped out would be missed; the servers this runs on
 * have no swap, and a build for one that does should save every page the
 * guest mapped instead). Layout, host byte order (a state is for the
 * building system, like the binary):
 *
 *   "KITSTAT4" | pad digital u32, axes u32 | guest clock u64 | files u32, each:
 *   handle u32, flags u32, position s64, kind u32, path length u32, path |
 *   globals u32, each: name length u32, name, size u64, bytes | pages: index
 *   u32 and 4096 bytes each, then index 0xFFFFFFFF
 *
 * The guest clock is the nanoseconds the timebase and the counters read at
 * the save; loading shifts the host's monotonic clock so they go on from it,
 * on another boot too.
 *
 * A file's path is the guest's (kind 1), which loading maps again as an open
 * does, under the fs, disc, app_home and flash roots it runs with; kind 0, a host
 * path, is reopened as it is.
 *
 * A state of an earlier version is refused, naming both: before KITSTAT4 the
 * PS3's and the Switch's held none of the thread machinery's globals
 * (src/sched: the threads, their waits, the clock).
 *
 * Loading checks the globals first (a size that differs is an error: the
 * build's machine changed; a global missing on either side is reported and
 * keeps its value), then replaces guest memory with a fresh zero mapping
 * and the saved pages. */

#define STATE_PAGE 4096u

static const char *state_path(void)
{
	const char *p = getenv(CTIL_ENV("LOAD_STATE"));
	return control_path[0] ? control_path : p && *p ? p : NULL;
}

static int state_put(FILE *f, const void *p, size_t n) { return fwrite(p, 1, n, f) == n ? 0 : -1; }
static int state_get(FILE *f, void *p, size_t n) { return fread(p, 1, n, f) == n ? 0 : -1; }

extern const struct ctil_state_var CTIL_N(state)[];

/* MAP_FIXED that is refused where there is a mapping: FreeBSD's MAP_EXCL, Linux's MAP_FIXED_NOREPLACE */
#if defined(MAP_EXCL)
#define MAP_EXCL_IF_ANY MAP_EXCL
#elif defined(MAP_FIXED_NOREPLACE)
#define MAP_EXCL_IF_ANY MAP_FIXED_NOREPLACE
#else
#define MAP_EXCL_IF_ANY 0
#endif

/* the residency of each host page of guest memory (mincore's vector), a
   region not mapped (XSPE_HOST_MEM=regions) none */
static int mem_resident(char *resident)
{
#ifdef CTIL_MEM_REGIONS
	size_t host_page = (size_t)sysconf(_SC_PAGESIZE), per = ((size_t)1 << 28) / host_page;
	unsigned r;
	for (r = 0; r < 16; r++) {
		if (!(CTIL_MEM_REGIONS & (1u << r)))
			memset(resident + r * per, 0, per);
		else if (mincore(CTIL_N(mem) + ((size_t)r << 28), (size_t)1 << 28, (void *)(resident + r * per)) != 0)
			return -1;
	}
	return 0;
#else
	return mincore(CTIL_N(mem), (size_t)CTIL_MEM_SIZE, (void *)resident);
#endif
}

/* the flat memory's aliases are gone (a state load mapped guest memory again): defined with them, below */
static void fmem_forget(void);

/* (re)map guest memory, zero: the window or 4 GiB at CTIL_N(mem), or each region; FIXED: over the
   mapping there is (a state load) -> 0, or -1 */
static int mem_map(int fixed)
{
#ifdef CTIL_MEM_REGIONS
	unsigned r;
	for (r = 0; r < 16; r++) {
		void *at = (void *)((uintptr_t)r << 28), *m;
		if (!(CTIL_MEM_REGIONS & (1u << r)))
			continue;
		/* MAP_EXCL: refused where the host has a mapping, the first time */
		m = mmap(at, (size_t)1 << 28, PROT_READ | PROT_WRITE,
			 MAP_PRIVATE | MAP_ANON | MAP_FIXED | (fixed ? 0 : MAP_EXCL_IF_ANY), -1, 0);
		if (m != at) {
			fprintf(stderr, CTIL_NAME ": guest memory region %u (%08x..%08x) is not free in this process\n",
				r, r << 28, (r << 28) | 0x0FFFFFFFu);
			return -1;
		}
	}
	CTIL_N(mem) = NULL;
	return 0;
#else
	void *m = mmap(fixed ? CTIL_N(mem) : NULL, (size_t)CTIL_MEM_SIZE, PROT_READ | PROT_WRITE,
		       MAP_PRIVATE | MAP_ANON | (fixed ? MAP_FIXED : 0), -1, 0);
	if (m == MAP_FAILED)
		return -1;
	CTIL_N(mem) = m;
	return 0;
#endif
}

void CTIL_N(host_mem_outside)(uint32_t ea)
{
	fprintf(stderr, CTIL_NAME ": guest memory offset %08x is past the window of %llu bytes (XSPE_HOST_MEM)\n", ea,
		(unsigned long long)CTIL_MEM_SIZE);
	abort();
}

uint8_t CTIL_N(host_state_given)(void) { return state_path() ? 1 : 0; }

int32_t CTIL_N(host_state_save)(void)
{
	const char *path = state_path();
	const struct ctil_state_var *v;
	uint32_t n, h, page, end = 0xFFFFFFFFu;
	size_t host_page = (size_t)sysconf(_SC_PAGESIZE), i;
	char *resident;
	FILE *f;
	uint64_t clock_ns;
	int err = 0;
	if (!path || !CTIL_N(state)[0].name)
		return -1;
	f = fopen(path, "wb");
	if (!f)
		return -2;
	setvbuf(f, NULL, _IOFBF, (size_t)1 << 20);
	clock_ns = guest_clock_ns();
	err |= state_put(f, "KITSTAT4", 8);
	err |= state_put(f, &pad_digital, 4);
	err |= state_put(f, &pad_axes, 4);
	err |= state_put(f, &clock_ns, 8);
	for (n = 0, h = 0; h < FS_MAX; h++)
		n += (uint32_t)fs_fd_used[h];
	err |= state_put(f, &n, 4);
	for (h = 0; h < FS_MAX; h++)
		if (fs_fd_used[h]) {
			int64_t pos = (int64_t)lseek(fs_fd[h], 0, SEEK_CUR);
			uint32_t kind = fs_fd_guest[h] ? 1 : 0;
			const char *name = kind ? fs_fd_guest[h] : fs_fd_path[h];
			uint32_t len = (uint32_t)strlen(name);
			err |= state_put(f, &h, 4);
			err |= state_put(f, &fs_fd_flags[h], 4);
			err |= state_put(f, &pos, 8);
			err |= state_put(f, &kind, 4);
			err |= state_put(f, &len, 4);
			err |= state_put(f, name, len);
		}
	for (n = 0, v = CTIL_N(state); v->name; v++)
		n++;
	err |= state_put(f, &n, 4);
	for (v = CTIL_N(state); v->name; v++) {
		uint32_t len = (uint32_t)strlen(v->name);
		uint64_t size = v->size;
		err |= state_put(f, &len, 4);
		err |= state_put(f, v->name, len);
		err |= state_put(f, &size, 8);
		err |= state_put(f, v->at, v->size);
	}
	/* the resident pages that are not all zero */
	resident = malloc((size_t)(CTIL_MEM_SIZE / host_page));
	if (!resident || mem_resident(resident) != 0) {
		free(resident);
		fclose(f);
		return -3;
	}
	{
#if CTIL_SOFT_ALIAS
		uint8_t **soft = __atomic_load_n(&CTIL_N(fmem_soft), __ATOMIC_ACQUIRE);
#endif
		for (i = 0; i < (size_t)(CTIL_MEM_SIZE / host_page); i++) {
			int host_res = resident[i] & 1;
#if CTIL_SOFT_ALIAS
			if (!host_res && !soft)
				continue;
#else
			if (!host_res)
				continue;
#endif
			for (page = (uint32_t)(i * host_page / STATE_PAGE); page < (i + 1) * host_page / STATE_PAGE;
			     page++) {
				const uint64_t *w = NULL;
				size_t k;
#if CTIL_SOFT_ALIAS
				if (soft && soft[page])
					w = (const uint64_t *)(const void *)soft[page];
				else
#endif
				if (host_res)
					w = (const uint64_t *)(const void *)(CTIL_N(mem) + (size_t)page * STATE_PAGE);
				if (!w)
					continue;
				for (k = 0; k < STATE_PAGE / 8 && !w[k]; k++)
					;
				if (k == STATE_PAGE / 8)
					continue;
				err |= state_put(f, &page, 4);
				err |= state_put(f, w, STATE_PAGE);
			}
		}
	}
	free(resident);
	err |= state_put(f, &end, 4);
	if (fclose(f) != 0 || err)
		return -2;
	return 0;
}

int32_t CTIL_N(host_state_load)(void)
{
	const char *path = state_path();
	const struct ctil_state_var *v;
	char magic[8], name[256];
	uint32_t n, i, h, page;
	uint8_t *saved;
	size_t at, cap, k;
	FILE *f;
	uint64_t clock_ns = 0;
	struct timespec ts;
	if (!path)
		return 1;
	if (!CTIL_N(state)[0].name)
		return -1;
	f = fopen(path, "rb");
	if (!f)
		return -2;
	setvbuf(f, NULL, _IOFBF, (size_t)1 << 20);
	if (state_get(f, magic, 8) || memcmp(magic, "KITSTAT", 7))
		goto bad;
	if (magic[7] >= '1' && magic[7] <= '3') {
		fprintf(stderr, "state: %s is a KITSTAT%c state, and this kit loads KITSTAT4 only: before 4 a state held "
				"none of the thread machinery (its threads, their waits, the clock), so it is not loaded\n",
			path, magic[7]);
		goto bad;
	}
	if (magic[7] != '4' || state_get(f, &pad_digital, 4) || state_get(f, &pad_axes, 4) ||
	    state_get(f, &clock_ns, 8) || state_get(f, &n, 4))
		goto bad;
	for (h = 0; h < FS_MAX; h++)
		if (fs_fd_used[h]) {
			close(fs_fd[h]);
			fs_fd_used[h] = 0;
		}
	for (i = 0; i < n; i++) {
		uint32_t flags, len, kind = 0;
		int64_t pos;
		char saved_name[1024], p[4096];
		int of, fd;
		if (state_get(f, &h, 4) || state_get(f, &flags, 4) || state_get(f, &pos, 8) ||
		    state_get(f, &kind, 4) || state_get(f, &len, 4) || h >= FS_MAX || kind > 1 ||
		    len >= sizeof saved_name || state_get(f, saved_name, len))
			goto bad;
		saved_name[len] = 0;
		if (kind ? !fs_host_path(saved_name, p, sizeof p) : snprintf(p, sizeof p, "%s", saved_name) < 0) {
			fprintf(stderr, "state: cannot reopen %s: its host path does not fit in %zu bytes\n", saved_name,
				sizeof p);
			continue;
		}
		of = (flags & 3) == 0 ? O_RDONLY : (flags & 3) == 1 ? O_WRONLY : O_RDWR;
		fd = open(p, of | ((flags & 02000) ? O_APPEND : 0));
		if (fd < 0) {
			if (kind)
				fprintf(stderr, "state: cannot reopen %s, saved as the guest's %s: %s\n", p, saved_name,
					strerror(errno));
			else
				fprintf(stderr, "state: cannot reopen %s, saved as that host path: %s\n", p, strerror(errno));
			continue;
		}
		lseek(fd, (off_t)pos, SEEK_SET);
		fs_fd[h] = fd;
		fs_fd_used[h] = 1;
		fs_fd_flags[h] = flags;
		free(fs_fd_path[h]);
		fs_fd_path[h] = strdup(p);
		free(fs_fd_guest[h]);
		fs_fd_guest[h] = kind ? strdup(saved_name) : NULL;
	}
	/* the globals: read and checked before anything changes */
	if (state_get(f, &n, 4))
		goto bad;
	saved = NULL;
	at = cap = 0;
	for (i = 0; i < n; i++) {
		uint32_t len;
		uint64_t size;
		if (state_get(f, &len, 4) || len >= sizeof name || state_get(f, name, len) || state_get(f, &size, 8))
			goto bad_saved;
		name[len] = 0;
		if (cap < at + len + 1 + 8 + size) {
			cap = (at + len + 1 + 8 + size) * 2;
			uint8_t *grown = realloc(saved, cap);
			if (!grown)
				goto bad_saved;
			saved = grown;
		}
		memcpy(saved + at, name, len + 1);
		memcpy(saved + at + len + 1, &size, 8);
		if (state_get(f, saved + at + len + 1 + 8, size))
			goto bad_saved;
		for (v = CTIL_N(state); v->name && strcmp(v->name, name); v++)
			;
		if (v->name && v->size != size) {
			fprintf(stderr, "state: %s has %" PRIu64 " bytes, this build %zu: not this machine's\n", name, size,
				v->size);
			goto bad_saved;
		}
		at += len + 1 + 8 + size;
	}
	for (v = CTIL_N(state); v->name; v++) {
		for (k = 0; k < at; ) {
			size_t len = strlen((char *)saved + k);
			uint64_t size;
			memcpy(&size, saved + k + len + 1, 8);
			if (!strcmp((char *)saved + k, v->name))
				break;
			k += len + 1 + 8 + size;
		}
		if (k < at)
			memcpy(v->at, saved + k + strlen(v->name) + 1 + 8, v->size);
		else
			fprintf(stderr, "state: %s is not in the file: it keeps its value\n", v->name);
	}
	for (k = 0; k < at; ) {
		size_t len = strlen((char *)saved + k);
		uint64_t size;
		memcpy(&size, saved + k + len + 1, 8);
		for (v = CTIL_N(state); v->name && strcmp(v->name, (char *)saved + k); v++)
			;
		if (!v->name)
			fprintf(stderr, "state: %s is not in this build: dropped\n", (char *)saved + k);
		k += len + 1 + 8 + size;
	}
	free(saved);
	/* guest memory: a fresh zero mapping, with no alias (the machine makes its own again), then the saved
	   pages */
	if (mem_map(1) != 0)
		CTIL_N(trap)("mmap of guest memory failed", "CTIL_N(host_state_load)");
	fmem_forget();
	for (;;) {
		/* the globals are in: a short file now leaves a machine that cannot go on */
		if (state_get(f, &page, 4))
			CTIL_N(trap)("the state file ends early", "CTIL_N(host_state_load)");
		if (page == 0xFFFFFFFFu)
			break;
		if (page >= CTIL_MEM_SIZE / STATE_PAGE ||
		    state_get(f, CTIL_N(mem) + (size_t)page * STATE_PAGE, STATE_PAGE))
			CTIL_N(trap)("the state file ends early", "CTIL_N(host_state_load)");
	}
	fclose(f);
	clock_gettime(CLOCK_MONOTONIC, &ts);
	guest_clock_shift_ns = (int64_t)(clock_ns - ((uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec));
	control_path[0] = 0;
	return 0;
bad_saved:
	free(saved);
bad:
	fclose(f);
	return -3;
}

/* ---- the recompiler's code cache (src/rec/hosts.lisp) ---- */

#define CODE_SIZE ((size_t)256 << 20) /* +code-size+ */
#define CODE_FULL 0xFFFFFFFFu        /* +code-full+ */

static uint8_t *code_base; /* the region where code runs: read-execute */
static uint8_t *code_view; /* the same memory, where blocks are written: read-write */
static size_t code_used;

/* a reset fills the code it drops with a trap (int3 on x86-64; zeros are an undefined instruction on
 * AArch64 and RISC-V): a host thread still running there, with no stop around the reset, faults at once
 * rather than running the blocks written over it next */
void CTIL_N(host_code_reset)(void)
{
	if (code_view && code_used) {
#if defined(__x86_64__) || defined(__i386__)
		memset(code_view, 0xCC, code_used);
#else
		memset(code_view, 0, code_used);
#endif
		__builtin___clear_cache((char *)code_base, (char *)(code_base + code_used));
	}
	code_used = 0;
}

uint32_t CTIL_N(host_code_used)(void) { return (uint32_t)code_used; }

static int anon_fd(const char *tag)
{
#if defined(__linux__)
	return (int)syscall(SYS_memfd_create, tag, 1u /* MFD_CLOEXEC */);
#elif defined(__APPLE__)
	const char *tmp = getenv("TMPDIR");
	char path[512];
	int fd;
	if (!tmp || !tmp[0])
		tmp = "/tmp";
	snprintf(path, sizeof path, "%s/%s-XXXXXX", tmp, tag);
	fd = mkstemp(path);
	if (fd >= 0) {
		unlink(path);
		fcntl(fd, F_SETFD, FD_CLOEXEC);
	}
	return fd;
#else
	return memfd_create(tag, MFD_CLOEXEC);
#endif
}

/* one memory with no file behind it, mapped twice: a page of code is never
 * writable where it runs, and writing a block never takes the execute right
 * from a page another thread runs (as an mprotect of it would) */
static void code_map(void)
{
	int fd = anon_fd("xspe-code");
	void *rw, *rx;
	if (fd < 0)
		CTIL_N(trap)("memfd_create of the code cache failed", "code_map");
	if (ftruncate(fd, (off_t)CODE_SIZE) != 0)
		CTIL_N(trap)("ftruncate of the code cache failed", "code_map");
	rw = mmap(NULL, CODE_SIZE, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	rx = mmap(NULL, CODE_SIZE, PROT_READ | PROT_EXEC, MAP_SHARED, fd, 0);
	if (rw == MAP_FAILED || rx == MAP_FAILED)
		CTIL_N(trap)("mmap of the code cache failed", "code_map");
	close(fd);
	code_view = rw;
	code_base = rx;
}

/* copy LEN bytes into the region at a 16-byte boundary (the translation lock
 * held, src/rec/hosts.lisp) */
uint32_t CTIL_N(host_code_commit)(const uint8_t *buf, uint32_t len)
{
	size_t at = code_used;
	if (!code_base)
		code_map();
	if (at + len > CODE_SIZE)
		return CODE_FULL;
	memcpy(code_view + at, buf, len);
	/* hosts whose instruction cache does not snoop stores (AArch64, RISC-V)
	 * must see the new code: nothing on x86-64 (docs/isa.md, "The code cache") */
	__builtin___clear_cache((char *)(code_base + at), (char *)(code_base + at + len));
	code_used = (at + len + 15) & ~(size_t)15;
	return (uint32_t)at;
}

/* the host address of guest memory's offset 0, for an IA-32 host's blocks
 * (src/rec/hosts.lisp); a 64-bit host's is not 32 bits and is not used */
uint32_t CTIL_N(host_mem_base)(void) { return (uint32_t)(uintptr_t)CTIL_N(mem); }

/* ---- blocks run by several host threads (src/rec/hosts.lisp) ---- */

/* what several host threads read and write; a 32-bit host (IA-32) runs its blocks on one host thread,
 * and its uint64_t is only 4-aligned */
#if UINTPTR_MAX > 0xFFFFFFFFu
#define REC_ATOMIC_LOAD(p, o) __atomic_load_n((p), (o))
#define REC_ATOMIC_STORE(p, v, o) __atomic_store_n((p), (v), (o))
#else
#define REC_ATOMIC_LOAD(p, o) (*(p))
#define REC_ATOMIC_STORE(p, v, o) ((void)(*(p) = (v)))
#endif

static pthread_mutex_t rec_lock = PTHREAD_MUTEX_INITIALIZER;

uint8_t CTIL_N(host_rec_lock)(void)
{
	if (pthread_mutex_trylock(&rec_lock) == 0)
		return 0;
	pthread_mutex_lock(&rec_lock);
	return 1;
}

void CTIL_N(host_rec_unlock)(void) { pthread_mutex_unlock(&rec_lock); }

__thread struct CTIL_N(rec_counts) CTIL_N(rec_counts_mine);
__thread struct CTIL_N(lcode_thread) CTIL_N(lcode_mine);
static struct CTIL_N(rec_counts) *rec_counts_all; /* every thread's that counted and runs */
static uint64_t rec_counts_gone[REC_COUNTS];       /* those of the threads that ended */
static pthread_mutex_t rec_counts_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_key_t rec_counts_key;
static pthread_once_t rec_counts_once = PTHREAD_ONCE_INIT;

/* a thread that counted ends: its counts stay in the sum */
static void rec_counts_leave(void *p)
{
	struct CTIL_N(rec_counts) *c = p, **q;
	int k;
	pthread_mutex_lock(&rec_counts_lock);
	for (k = 0; k < REC_COUNTS; k++)
		rec_counts_gone[k] += c->n[k];
	for (q = &rec_counts_all; *q; q = &(*q)->next)
		if (*q == c) {
			*q = c->next;
			break;
		}
	pthread_mutex_unlock(&rec_counts_lock);
}

static void rec_counts_key_make(void)
{
	if (pthread_key_create(&rec_counts_key, rec_counts_leave) != 0)
		CTIL_N(trap)("pthread_key_create for the rec counters failed", "rec_counts_key_make");
}

void CTIL_N(rec_counts_join)(void)
{
	struct CTIL_N(rec_counts) *c = &CTIL_N(rec_counts_mine);
	pthread_once(&rec_counts_once, rec_counts_key_make);
	pthread_mutex_lock(&rec_counts_lock);
	c->next = rec_counts_all;
	rec_counts_all = c;
	c->joined = 1;
	pthread_mutex_unlock(&rec_counts_lock);
	if (pthread_setspecific(rec_counts_key, c) != 0)
		CTIL_N(trap)("pthread_setspecific for the rec counters failed", "CTIL_N(rec_counts_join)");
}

struct CTIL_N(rec_counts) *CTIL_N(rec_counts_here)(void)
{
	if (!CTIL_N(rec_counts_mine).joined)
		CTIL_N(rec_counts_join)();
	return &CTIL_N(rec_counts_mine);
}

uint64_t CTIL_N(host_rec_count)(uint32_t k)
{
	struct CTIL_N(rec_counts) *c;
	uint64_t n;
	CTIL_CHECK(k < REC_COUNTS, "rec counter out of range", "CTIL_N(host_rec_count)");
	pthread_mutex_lock(&rec_counts_lock);
	n = rec_counts_gone[k];
	for (c = rec_counts_all; c; c = c->next)
		n += REC_ATOMIC_LOAD(&c->n[k], __ATOMIC_RELAXED);
	pthread_mutex_unlock(&rec_counts_lock);
	return n;
}

/* a block: uint32_t block(state *cpu, uint8_t *mem) -> instructions run;
 * the same for every guest, whose state type its Lisp declaration gives */
uint32_t CTIL_N(host_code_run)(uint32_t entry, void *cpu)
{
	uint32_t (*fn)(void *, uint8_t *);
	void *p = code_base + entry;
	memcpy(&fn, &p, sizeof fn);
	return fn(cpu, CTIL_N(mem));
}

uint32_t CTIL_N(host_code_run_spu)(uint32_t entry, void *cpu)
{
	return CTIL_N(host_code_run)(entry, cpu);
}

/* the wide space's base for a block's membase (define-rec-wide-space, src/rec/space.lisp): a block reads the
 * space at [membase + address], so the space must be reserved and its pages the host's own (no 4 KiB
 * software page table of aliases, which only wmem_at reads) */
static uint8_t *code_wide_base(const char *who)
{
#if CTIL_SOFT_ALIAS
	CTIL_N(trap)("recompiled code reads the wide space at its base, which a host of soft aliases (CTIL_SOFT_ALIAS) cannot give", who);
#endif
	if (!CTIL_N(wmem))
		CTIL_N(trap)("a block of the wide space run before host_wmem_reserve", who);
	return CTIL_N(wmem);
}

uint32_t CTIL_N(host_code_run_wide)(uint32_t entry, void *cpu)
{
	uint32_t (*fn)(void *, uint8_t *);
	void *p = code_base + entry;
	uint8_t *base = code_wide_base("CTIL_N(host_code_run_wide)");
	memcpy(&fn, &p, sizeof fn);
	return fn(cpu, base);
}

/* the N64 RSP's blocks (src/rec/n64x86.lisp): its Lisp reference is its own, its blocks as any */
uint32_t CTIL_N(host_code_run_rsp)(uint32_t entry, void *cpu)
{
	return CTIL_N(host_code_run)(entry, cpu);
}

/* ---- links between blocks (src/rec/hosts.lisp): a block's normal exit jumps through its cell
 * straight to the next block's entry when the cell names it, the guest's pc is the cell's and
 * what is left of the budget covers the block; the chain record keeps the instructions run so
 * far (each block's exit adds its own; the exit sequence adds them all to what it returns), the
 * budget left, and the cell of the exit that returned ---- */

#define CODE_LINKS (1u << 20) /* +rec-slots+: a cell per block at most */

struct code_link {
	uint64_t entry; /* the next block's entry (an address in the region), 0 for none */
	uint64_t pc;    /* its guest address */
	uint32_t len;   /* its guest instructions */
	uint32_t taken; /* global table: 1 when filled; local table: target block's pages p0 | (p1 << 8) */
	uint64_t epoch; /* a local table's: the instance's epoch it was filled in (src/rec/lcode.lisp) */
};
/* a block's cells, one per instance, are 32 bytes apart (emit.lisp, rec-emit-link) */
typedef char code_link_is_32_bytes[sizeof(struct code_link) == 32 ? 1 : -1];
static struct code_link code_links[CODE_LINKS];
/* the host threads that ran blocks: with more than one, a filled cell names its block until it is emptied (a
 * thread could read an exit's new pc with its old entry); with one, an exit whose next pc varies is filled again
 * (code_link_lock: a thread counts itself under it, and a refill happens under it) */
static pthread_mutex_t code_link_lock = PTHREAD_MUTEX_INITIALIZER;
static uint32_t code_runners;
static __thread int code_runner;
/* each host thread's: its blocks get its address as their third argument */
static __thread struct {
	uint32_t total, left;
	uint64_t last;   /* the address of the cell the run returned from, 0 for an early exit */
	uint32_t native; /* of the instructions run, those run natively */
	uint32_t pending_cell; /* the exit to fill at the next lookup (src/rec/ppcx86.lisp), CODE_FULL: none */
	uint64_t pending_pc;
	uint32_t pending_gen;
	uint32_t unused;
	uint32_t inst;   /* a local table's run: its instance, whose cell of a block its exit takes (at 40) */
	uint32_t unused2;
	uint64_t stamps; /* &stamps[inst * 64]: this instance's 64 page-write epochs (at 48) */
} code_chain = {0, 0, 0, 0, CODE_FULL, 0, 0, 0, 0, 0, 0};

uint64_t CTIL_N(host_code_link_at)(uint32_t cell)
{
	CTIL_CHECK(cell < CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link_at)");
	return (uint64_t)(uintptr_t)&code_links[cell];
}

/* cell CELL names the block at ENTRY (CODE_FULL: none) for guest address PC, LEN instructions.
 * The exit reads the entry first: emptied, it goes first; filled, it goes last, after the pc and
 * length it vouches for. Once another host thread runs blocks, a filled cell keeps its block (code_runners). */
void CTIL_N(host_code_link)(uint32_t cell, uint32_t entry, uint64_t pc, uint32_t len)
{
	struct code_link *l;
	uint64_t e;
	CTIL_CHECK(cell < CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link)");
	l = &code_links[cell];
	if (entry == CODE_FULL) {
		/* a new block's cell (the translation lock held): no thread reads it yet */
		REC_ATOMIC_STORE(&l->entry, 0, __ATOMIC_RELEASE);
		REC_ATOMIC_STORE(&l->pc, pc, __ATOMIC_RELAXED);
		REC_ATOMIC_STORE(&l->len, len, __ATOMIC_RELAXED);
		REC_ATOMIC_STORE(&l->taken, 0, __ATOMIC_RELEASE);
		return;
	}
	e = (uint64_t)(uintptr_t)(code_base + entry);
	if (REC_ATOMIC_LOAD(&l->entry, __ATOMIC_ACQUIRE) == e)
		return;
	if (REC_ATOMIC_LOAD(&l->taken, __ATOMIC_ACQUIRE) && REC_ATOMIC_LOAD(&code_runners, __ATOMIC_ACQUIRE) > 1)
		return;
	pthread_mutex_lock(&code_link_lock);
	if (!(l->taken && code_runners > 1)) {
		REC_ATOMIC_STORE(&l->taken, 1, __ATOMIC_RELAXED);
		REC_ATOMIC_STORE(&l->pc, pc, __ATOMIC_RELAXED);
		REC_ATOMIC_STORE(&l->len, len, __ATOMIC_RELAXED);
		REC_ATOMIC_STORE(&l->entry, e, __ATOMIC_RELEASE);
	}
	pthread_mutex_unlock(&code_link_lock);
}

void CTIL_N(host_rec_pending_set)(uint32_t cell, uint64_t pc, uint32_t gen)
{
	code_chain.pending_cell = cell;
	code_chain.pending_pc = pc;
	code_chain.pending_gen = gen;
}
uint32_t CTIL_N(host_rec_pending_cell)(void) { return code_chain.pending_cell; }
uint64_t CTIL_N(host_rec_pending_pc)(void) { return code_chain.pending_pc; }
uint32_t CTIL_N(host_rec_pending_gen)(void) { return code_chain.pending_gen; }

/* the block at ENTRY and the blocks its exits link to, within LEFT instructions, MEM their membase -> those run */
static uint32_t code_run_chain(uint32_t entry, void *cpu, uint32_t left, uint8_t *mem)
{
	uint32_t (*fn)(void *, uint8_t *, void *);
	void *p = code_base + entry;
	if (!code_runner) {
		pthread_mutex_lock(&code_link_lock);
		REC_ATOMIC_STORE(&code_runners, code_runners + 1, __ATOMIC_RELEASE);
		pthread_mutex_unlock(&code_link_lock);
		code_runner = 1;
	}
	code_chain.total = 0;
	code_chain.left = left;
	code_chain.last = 0;
	code_chain.native = 0;
	memcpy(&fn, &p, sizeof fn);
	return fn(cpu, mem, &code_chain);
}

uint32_t CTIL_N(host_code_run_chain)(uint32_t entry, void *cpu, uint32_t left)
{
	return code_run_chain(entry, cpu, left, CTIL_N(mem));
}

uint32_t CTIL_N(host_code_run_chain_wide)(uint32_t entry, void *cpu, uint32_t left)
{
	return code_run_chain(entry, cpu, left, code_wide_base("CTIL_N(host_code_run_chain_wide)"));
}

/* a local table's run (src/rec/spux86.lisp): the instance it runs and its 64 page-write epochs */
void CTIL_N(host_code_chain_ctx)(uint32_t inst, const uint64_t *stamps)
{
	code_chain.inst = inst;
	code_chain.stamps = (uint64_t)(uintptr_t)(stamps + (size_t)inst * 64);
}

/* cell CELL of a local table's block names the block at ENTRY for address PC, LEN instructions,
 * filled in EPOCH on code pages PAGES (p0 | (p1 << 8)). The cell is one instance's, and only the
 * host thread that runs that instance reads or fills it, so it is filled again whenever it changes
 * (no code_runners rule); the entry goes last, after what it vouches for */
void CTIL_N(host_code_link_own)(uint32_t cell, uint32_t entry, uint64_t pc, uint32_t len, uint64_t epoch, uint32_t pages)
{
	struct code_link *l;
	CTIL_CHECK(cell < CODE_LINKS, "link cell out of range", "CTIL_N(host_code_link_own)");
	l = &code_links[cell];
	REC_ATOMIC_STORE(&l->entry, 0, __ATOMIC_RELEASE);
	REC_ATOMIC_STORE(&l->epoch, epoch, __ATOMIC_RELAXED);
	REC_ATOMIC_STORE(&l->taken, pages, __ATOMIC_RELAXED);
	REC_ATOMIC_STORE(&l->pc, pc, __ATOMIC_RELAXED);
	REC_ATOMIC_STORE(&l->len, len, __ATOMIC_RELAXED);
	if (entry != CODE_FULL)
		REC_ATOMIC_STORE(&l->entry, (uint64_t)(uintptr_t)(code_base + entry), __ATOMIC_RELEASE);
}

uint32_t CTIL_N(host_code_run_chain_spu)(uint32_t entry, void *cpu, uint32_t left)
{
	return CTIL_N(host_code_run_chain)(entry, cpu, left);
}

/* of the instructions the last run ran, those its blocks ran natively */
uint32_t CTIL_N(host_code_chain_native)(void) { return code_chain.native; }

/* the cell of the exit the last run returned from, or CODE_FULL when it left early */
uint32_t CTIL_N(host_code_last_cell)(void)
{
	return code_chain.last ? (uint32_t)((struct code_link *)(uintptr_t)code_chain.last - code_links) : CODE_FULL;
}

/* ---- dumping RSX programs (src/sys/ps3/present.lisp): $KIT_RSX_DUMP/vp-NNNN.txt, fp-NNNN.txt ---- */

static FILE *dump_file;
static unsigned dump_words, dump_count[4];

/* KIT_PS1_GPU_RECORD=FILE: every GPU port word as a Lisp form (w PORT WORD) */
static FILE *gpu_record;
static int gpu_record_state;            /* 0 not yet opened, 1 open, 2 off */

void CTIL_N(host_ps1_gpu_record)(uint32_t port, uint32_t w)
{
	if (gpu_record_state == 0) {
		const char *path = getenv(CTIL_ENV("PS1_GPU_RECORD"));
		gpu_record = path && *path ? setting_file("PS1_GPU_RECORD", path, "w", "the GPU's words are not recorded") : NULL;
		gpu_record_state = gpu_record ? 1 : 2;
	}
	if (gpu_record_state == 1) {
		fprintf(gpu_record, "(w %u %u)\n", (unsigned)port, (unsigned)w);
		if (port == 2)
			fflush(gpu_record);
	}
}

/* KIT_GB_SERIAL_OUT=FILE (the Game Boy's --serial): each byte its link port sends */
void CTIL_N(host_gb_serial_out)(uint32_t b)
{
	static FILE *out;
	static int state;               /* 0 not yet opened, 1 open, 2 off */
	if (state == 0) {
		const char *path = getenv(CTIL_ENV("GB_SERIAL_OUT"));
		out = path && *path ? setting_file("GB_SERIAL_OUT", path, "wb", "the link port's bytes are not written") : NULL;
		state = out ? 1 : 2;
	}
	if (state == 1) {
		putc((int)(b & 0xFF), out);
		fflush(out);
	}
}

static FILE *rdp_record;
static int rdp_record_state;            /* 0 not yet opened, 1 open, 2 off */
static uint32_t rdp_record_from, rdp_record_to;

/* the N64 RDP's lists for a replay (src/sys/n64/dp.lisp): KIT_N64_RDP_RECORD=FILE,
   KIT_N64_RDP_FRAMES=A-B the frames recorded (default 0-0) */
static void rdp_record_open(void)
{
	const char *path = getenv(CTIL_ENV("N64_RDP_RECORD"));
	const char *frames = getenv(CTIL_ENV("N64_RDP_FRAMES"));
	unsigned long from = 0, to = 0;
	if (frames && *frames) {
		int n = sscanf(frames, "%lu-%lu", &from, &to);
		if (n < 1) {
			from = to = 0;
			fprintf(stderr, CTIL_NAME ": " CTIL_ENV("N64_RDP_FRAMES") "=%s is not A-B or A (frame numbers): the "
				"frames recorded are 0-0\n", frames);
		} else if (n < 2)
			to = from;
	}
	rdp_record_from = (uint32_t)from;
	rdp_record_to = (uint32_t)to;
	rdp_record = path && *path ? setting_file("N64_RDP_RECORD", path, "w", "the RDP's lists are not recorded") : NULL;
	rdp_record_state = rdp_record ? 1 : 2;
}

uint32_t CTIL_N(host_n64_rdp_recorded)(uint32_t frame)
{
	if (rdp_record_state == 0)
		rdp_record_open();
	return rdp_record_state == 1 && frame >= rdp_record_from && frame <= rdp_record_to;
}

void CTIL_N(host_n64_rdp_record)(uint32_t kind, uint32_t a, uint32_t b)
{
	if (rdp_record_state == 0)
		rdp_record_open();
	if (rdp_record_state != 1)
		return;
	fprintf(rdp_record, "(r %u %u %u)\n", (unsigned)kind, (unsigned)a, (unsigned)b);
	if (kind == 3 || kind == 5)
		fflush(rdp_record);
}

int32_t CTIL_N(host_rsx_dump_open)(uint32_t kind, uint64_t id)
{
	const char *dir = getenv(CTIL_ENV("RSX_DUMP"));
	char path[4096];
	if (!dir || !*dir)
		return -1;
	if (kind == 2 || kind > 3)
		return 0;
	mkdir(dir, 0777);
	snprintf(path, sizeof path, "%s/%s-%04u.txt", dir, kind == 3 ? "tx" : kind ? "fp" : "vp", dump_count[kind]++);
	dump_file = fopen(path, "w");
	if (!dump_file)
		return -1;
	if (kind == 3)
		fprintf(dump_file, "tx unit %u address %08" PRIX64 "\n", (unsigned)(id >> 32), id & 0xFFFFFFFFu);
	else if (kind)
		fprintf(dump_file, "fp address %08" PRIX64 "\n", id);
	else
		fprintf(dump_file, "vp id %016" PRIX64 " start %u uploads %u\n", id, (unsigned)(id & 0xFFFF),
			(unsigned)(id >> 16));
	dump_words = 0;
	return 0;
}

void CTIL_N(host_rsx_dump_word)(uint32_t w)
{
	if (dump_file)
		fprintf(dump_file, "%08" PRIX32 "%c", w, ++dump_words % 4 ? ' ' : '\n');
}

void CTIL_N(host_rsx_dump_close)(void)
{
	if (dump_file)
		fclose(dump_file);
	dump_file = NULL;
}

/* ---- an emulator binary's host interfaces (src/run/hosts.lisp) ---- */

static int exit_status;

int32_t CTIL_N(host_arg_byte)(uint32_t i, uint32_t k)
{
	const char *a;
	if ((int64_t)i + 1 >= CTIL_N(argc))
		return -2;
	a = CTIL_N(argv)[i + 1];
	return k < strlen(a) ? (unsigned char)a[k] : -1;
}

/* the file named by argument I read into BUF, at most MAX bytes (--explore FILE, src/run/explore.lisp) ->
 * its length; -1 when it cannot be read, -2 when it is longer than MAX */
int32_t CTIL_N(host_arg_file_read)(uint32_t i, uint8_t *buf, uint32_t max)
{
	FILE *f;
	size_t n;
	if ((int64_t)i + 1 >= CTIL_N(argc))
		return -1;
	f = fopen(CTIL_N(argv)[i + 1], "rb");
	if (!f)
		return -1;
	n = fread(buf, 1, max, f);
	if (ferror(f) || (n == max && fgetc(f) != EOF)) {
		int longer = !ferror(f);
		fclose(f);
		return longer ? -2 : -1;
	}
	fclose(f);
	return (int32_t)n;
}

/* NAME becomes the environment variable <PREFIX>_NAME, which the resolutes read */
int32_t CTIL_N(host_arg_setting)(const char *name, uint32_t i)
{
	char var[256];
	if ((int64_t)i + 1 >= CTIL_N(argc))
		return -1;
	snprintf(var, sizeof var, CTIL_ENV("%s"), name);
	return setenv(var, CTIL_N(argv)[i + 1], 1) == 0 ? 0 : -1;
}

void CTIL_N(host_write_char)(uint32_t c) { putc((int)c, CONSOLE); console_ends((int)c); }

/* an error's text follows what stdout holds, so that a terminal and a file that takes both show it last */
void CTIL_N(host_console_error)(uint8_t on)
{
	fflush(console_error ? stderr : stdout);
	console_error = on != 0;
}

uint8_t CTIL_N(host_setting_given)(const char *name)
{
	char var[256];
	const char *v;
	snprintf(var, sizeof var, CTIL_ENV("%s"), name);
	v = getenv(var);
	return v != NULL && *v != 0;
}

/* the fresh directory host_setting_fresh_dir made, removed with what is in it at exit */
static char fresh_dir[512];

static int fresh_remove_one(const char *path, const struct stat *st, int flag, struct FTW *ftw)
{
	(void)st; (void)flag; (void)ftw;
	remove(path);
	return 0;
}

static void fresh_remove(void)
{
	if (fresh_dir[0])
		nftw(fresh_dir, fresh_remove_one, 16, FTW_DEPTH | FTW_PHYS);
}

int32_t CTIL_N(host_setting_fresh_dir)(const char *name)
{
	char var[256];
	const char *tmp = getenv("TMPDIR");
	if (fresh_dir[0])
		return -1;
	snprintf(fresh_dir, sizeof fresh_dir, "%s/%s-fs-XXXXXX", tmp && *tmp ? tmp : "/tmp", CTIL_NAME);
	if (!mkdtemp(fresh_dir)) {
		fresh_dir[0] = 0;
		return -1;
	}
	atexit(fresh_remove);
	snprintf(var, sizeof var, CTIL_ENV("%s"), name);
	return setenv(var, fresh_dir, 1) == 0 ? 0 : -1;
}

int32_t CTIL_N(host_setting_byte)(const char *name, uint32_t k)
{
	char var[256];
	const char *v;
	snprintf(var, sizeof var, CTIL_ENV("%s"), name);
	v = getenv(var);
	if (v == NULL || *v == 0)
		return -2;
	return k < strlen(v) ? (int32_t)(unsigned char)v[k] : -1;
}

uint64_t CTIL_N(host_real_usec)(void)
{
	static uint64_t start;
	struct timespec ts;
	uint64_t us;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	us = (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
	if (!start)
		start = us - 1;
	return us - start;
}

void CTIL_N(host_sleep_usec)(uint64_t us)
{
	struct timespec ts;
	fflush(stdout);
	ts.tv_sec = (time_t)(us / 1000000u);
	ts.tv_nsec = (long)(us % 1000000u) * 1000;
	nanosleep(&ts, NULL);
}

void CTIL_N(host_exit_status)(int32_t status) { exit_status = status; }

void CTIL_N(host_mem_alias)(uint64_t ea)
{
	fprintf(stderr, CTIL_NAME ": guest address %016llx: its bits 59:28 are dropped by the {4:28} host map\n",
	        (unsigned long long)ea);
	abort();
}

/* SIGTERM and SIGINT ask the run to stop (host_stop_requested), whatever
   SDL does with them (its handlers only queue an event, which nobody reads
   while the guest does not flip). If the run has not ended STOP_GRACE
   seconds later, the binary ends anyway, and a second signal ends it at once. */
#define STOP_GRACE 5
#define STOP_STR(x) #x
#define STOP_XSTR(x) STOP_STR(x)
static volatile sig_atomic_t stop_signal;

/* CTIL_NO_MAIN: a resolute linked into a program that has its own main (the ahead-of-time runtime's library,
 * tools/cbcaot) leaves out main and the stop signals' handlers it sets */
#ifndef CTIL_NO_MAIN
static void stop_late(int s)
{
	static const char m[] = CTIL_NAME ": still running " STOP_XSTR(STOP_GRACE) " s after the stop signal: ended\n";
	ssize_t r;
	(void)s;
	r = write(2, m, sizeof m - 1);
	(void)r;
	_exit(128 + stop_signal);
}

static void stop_asked(int s)
{
	stop_signal = s;
	alarm(STOP_GRACE);
}

static void stop_handlers(void)
{
	struct sigaction sa;
	memset(&sa, 0, sizeof sa);
	sigemptyset(&sa.sa_mask);
	sa.sa_handler = stop_late;
	sigaction(SIGALRM, &sa, NULL);
	sa.sa_handler = stop_asked;
	sa.sa_flags = SA_RESETHAND;     /* the second one is the default: the binary ends */
	sigaction(SIGTERM, &sa, NULL);
	sigaction(SIGINT, &sa, NULL);
}
#endif

int32_t CTIL_N(host_stop_requested)(void) { return stop_signal; }

/* the entry the description defines with (define-entry ... "main" ...) */
void CTIL_N(main)(void);

#ifndef CTIL_NO_MAIN
int main(int argc, char **argv)
{
	if (mem_map(0) != 0) {
		perror(CTIL_NAME ": mmap of guest memory");
		return 1;
	}
	CTIL_N(argc) = argc;
	CTIL_N(argv) = argv;
#if defined(__linux__)
	/* A timed wait of a Linux thread may end its timer slack late, 50 us unless set, and a guest asks for
	   its sleeps to the microsecond (a guest's nanosleep ended 58 us late, 9 on the console). 1 ns is the
	   least there is (0 asks for the default again); the threads started from here on inherit it. */
	prctl(PR_SET_TIMERSLACK, 1UL, 0UL, 0UL, 0UL);
#endif
	stop_handlers();
	CTIL_N(main)();
	fflush(stdout);
	return exit_status;
}
#endif

/* ---- the wide space (src/core/mem.lisp) ---- */

uint8_t *CTIL_N(wmem);
static uint64_t wmem_size;

/* FreeBSD has no MAP_NORESERVE (it removed the flag; its anonymous mappings take memory when touched anyway) */
#ifndef MAP_NORESERVE
#define MAP_NORESERVE 0
#endif

void CTIL_N(host_wmem_reserve)(uint8_t bits)
{
	void *m;
#if CTIL_WMEM_NATIVE
	/* the host's own memory whole: nothing to reserve */
	if (bits == 64)
		return;
	CTIL_N(trap)("a wide space narrower than 64 bits in the native memory mode, whose space is the host's whole",
		     "CTIL_N(host_wmem_reserve)");
#endif
	if (CTIL_N(wmem))
		return;
	if (bits >= 64)
		CTIL_N(trap)("wide guest space is too large", "CTIL_N(host_wmem_reserve)");
	wmem_size = (uint64_t)1 << bits;
	/* the space and a page past it, no memory until a page is touched */
	m = mmap(NULL, (size_t)wmem_size + 4096, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
	if (m == MAP_FAILED)
		CTIL_N(trap)("mmap of the wide guest space failed", "CTIL_N(host_wmem_reserve)");
	CTIL_N(wmem) = m;
}

/* ---- two views of the same pages: aliases (src/core/mem.lisp) ---- */

#if CTIL_SOFT_ALIAS
#define SOFT_SLAB_PAGES 64u

/* 64-byte-aligned 4 KiB page followed by slab free-list / refcount metadata */
struct soft_page {
	uint8_t data[4096];
	union {
		struct {
			struct soft_page *next_free;
			uint32_t refs;
		} m;
		uint8_t pad[64];
	} u;
};

struct soft_slab {
	struct soft_page pages[SOFT_SLAB_PAGES];
	struct soft_slab *next;
	size_t map_bytes;
};

struct soft_pool {
	struct soft_slab *slabs;
	struct soft_page *free_list;
};

static pthread_mutex_t alias_lock = PTHREAD_MUTEX_INITIALIZER;
static struct soft_pool fmem_pool;
static struct soft_pool wmem_pool;

static int alias_use_soft(void)
{
#if CTIL_FORCE_SOFT_ALIAS
	return 1;
#else
	static int cached = -1;
	int v = __atomic_load_n(&cached, __ATOMIC_RELAXED);
	if (v < 0) {
		v = sysconf(_SC_PAGESIZE) > 4096 ? 1 : 0;
		__atomic_store_n(&cached, v, __ATOMIC_RELAXED);
	}
	return v;
#endif
}

static int soft_page_is_zero(const uint8_t *p)
{
	const uint64_t *w = (const uint64_t *)(const void *)p;
	size_t k;
	for (k = 0; k < 4096 / sizeof(uint64_t); k++)
		if (w[k] != 0)
			return 0;
	return 1;
}

static uint8_t *soft_page_alloc(struct soft_pool *pool, const uint8_t *src, const char *who)
{
	struct soft_page *sp;
	int reused = 0;
	if (pool->free_list) {
		sp = pool->free_list;
		pool->free_list = sp->u.m.next_free;
		reused = 1;
	} else {
		size_t host_page = (size_t)sysconf(_SC_PAGESIZE);
		size_t bytes = (sizeof(struct soft_slab) + host_page - 1) & ~(host_page - 1);
		struct soft_slab *slab = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
		unsigned k;
		if (slab == MAP_FAILED)
			CTIL_N(trap)("mmap of a soft alias slab failed", who);
		slab->next = pool->slabs;
		slab->map_bytes = bytes;
		pool->slabs = slab;
		for (k = SOFT_SLAB_PAGES - 1; k >= 1; k--) {
			slab->pages[k].u.m.next_free = pool->free_list;
			pool->free_list = &slab->pages[k];
		}
		sp = &slab->pages[0];
	}
	if (!soft_page_is_zero(src))
		memcpy(sp->data, src, 4096);
	else if (reused)
		memset(sp->data, 0, 4096);
	sp->u.m.refs = 1;
	sp->u.m.next_free = NULL;
	return sp->data;
}

static void soft_page_release(struct soft_pool *pool, uint8_t *pg)
{
	struct soft_page *sp = (struct soft_page *)(void *)pg;
	if (--sp->u.m.refs == 0) {
		sp->u.m.next_free = pool->free_list;
		pool->free_list = sp;
	}
}

static void soft_pool_reset(struct soft_pool *pool)
{
	struct soft_slab *s = pool->slabs;
	while (s) {
		struct soft_slab *next = s->next;
		size_t bytes = s->map_bytes;
		munmap(s, bytes);
		s = next;
	}
	pool->slabs = NULL;
	pool->free_list = NULL;
}

static uint8_t **fmem_soft_ensure(const char *who)
{
	uint8_t **tab = CTIL_N(fmem_soft);
	if (!tab) {
		size_t host_page = (size_t)sysconf(_SC_PAGESIZE);
		size_t bytes = (((size_t)(CTIL_MEM_SIZE >> 12) * sizeof(uint8_t *)) + host_page - 1) & ~(host_page - 1);
		void *m = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
		if (m == MAP_FAILED)
			CTIL_N(trap)("mmap of the flat alias table failed", who);
		tab = m;
		__atomic_store_n(&CTIL_N(fmem_soft), tab, __ATOMIC_RELEASE);
	}
	return tab;
}

static void fmem_soft_alias(uint32_t to, uint32_t from, uint32_t size, const char *who)
{
	uint8_t **tab;
	uint64_t npages = (uint64_t)size >> 12, k;
	uint64_t tp0 = (uint64_t)to >> 12, fp0 = (uint64_t)from >> 12;
	pthread_mutex_lock(&alias_lock);
	tab = fmem_soft_ensure(who);
	for (k = 0; k < npages; k++) {
		uint64_t tp = tp0 + k, fp = fp0 + k;
		uint8_t *pg, *old_pg;
		if (tp == fp)
			continue;
		pg = tab[fp];
		if (!pg) {
			pg = soft_page_alloc(&fmem_pool, CTIL_N(mem) + (fp << 12), who);
			__atomic_store_n(&tab[fp], pg, __ATOMIC_RELEASE);
		}
		old_pg = tab[tp];
		if (old_pg == pg)
			continue;
		((struct soft_page *)(void *)pg)->u.m.refs++;
		__atomic_store_n(&tab[tp], pg, __ATOMIC_RELEASE);
		if (old_pg)
			soft_page_release(&fmem_pool, old_pg);
	}
	pthread_mutex_unlock(&alias_lock);
}

static void fmem_soft_unalias(uint32_t to, uint32_t size)
{
	uint8_t **tab;
	uint64_t npages = (uint64_t)size >> 12, k;
	uint64_t tp0 = (uint64_t)to >> 12;
	pthread_mutex_lock(&alias_lock);
	tab = CTIL_N(fmem_soft);
	for (k = 0; k < npages; k++) {
		uint64_t tp = tp0 + k;
		uint8_t *dst = CTIL_N(mem) + (tp << 12);
		uint8_t *old_pg = tab ? tab[tp] : NULL;
		if (!soft_page_is_zero(dst))
			memset(dst, 0, 4096);
		if (old_pg) {
			__atomic_store_n(&tab[tp], NULL, __ATOMIC_RELEASE);
			soft_page_release(&fmem_pool, old_pg);
		}
	}
	pthread_mutex_unlock(&alias_lock);
}

static uint8_t ***wmem_soft_ensure_l1(const char *who)
{
	uint8_t ***l1 = CTIL_N(wmem_soft);
	if (!l1) {
		size_t host_page = (size_t)sysconf(_SC_PAGESIZE);
		size_t n1 = (size_t)((wmem_size + ((1ull << 24) - 1)) >> 24);
		size_t bytes = ((n1 * sizeof(uint8_t **)) + host_page - 1) & ~(host_page - 1);
		void *m = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
		if (m == MAP_FAILED)
			CTIL_N(trap)("mmap of the wide alias directory failed", who);
		CTIL_N(wmem_soft_n) = n1;
		l1 = m;
		__atomic_store_n(&CTIL_N(wmem_soft), l1, __ATOMIC_RELEASE);
	}
	return l1;
}

static uint8_t **wmem_soft_slot_create(uint8_t ***l1, uint64_t pn, const char *who)
{
	size_t i1 = (size_t)(pn >> 12);
	uint8_t **l2 = l1[i1];
	if (!l2) {
		size_t host_page = (size_t)sysconf(_SC_PAGESIZE);
		size_t bytes = (4096u * sizeof(uint8_t *) + host_page - 1) & ~(host_page - 1);
		void *m = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
		if (m == MAP_FAILED)
			CTIL_N(trap)("mmap of a wide alias page table failed", who);
		l2 = m;
		__atomic_store_n(&l1[i1], l2, __ATOMIC_RELEASE);
	}
	return &l2[pn & 4095u];
}

static uint8_t **wmem_soft_slot_find(uint8_t ***l1, uint64_t pn)
{
	size_t i1 = (size_t)(pn >> 12);
	uint8_t **l2;
	if (!l1 || i1 >= CTIL_N(wmem_soft_n))
		return NULL;
	l2 = l1[i1];
	return l2 ? &l2[pn & 4095u] : NULL;
}

static void wmem_soft_alias(uint64_t to, uint64_t from, uint64_t size, const char *who)
{
	uint8_t ***l1;
	uint64_t npages = size >> 12, k;
	uint64_t tp0 = to >> 12, fp0 = from >> 12;
	pthread_mutex_lock(&alias_lock);
	l1 = wmem_soft_ensure_l1(who);
	for (k = 0; k < npages; k++) {
		uint64_t tp = tp0 + k, fp = fp0 + k;
		uint8_t **fslot, **tslot, *pg, *old_pg;
		if (tp == fp)
			continue;
		fslot = wmem_soft_slot_create(l1, fp, who);
		pg = *fslot;
		if (!pg) {
			pg = soft_page_alloc(&wmem_pool, CTIL_N(wmem) + (fp << 12), who);
			__atomic_store_n(fslot, pg, __ATOMIC_RELEASE);
		}
		tslot = wmem_soft_slot_create(l1, tp, who);
		old_pg = *tslot;
		if (old_pg == pg)
			continue;
		((struct soft_page *)(void *)pg)->u.m.refs++;
		__atomic_store_n(tslot, pg, __ATOMIC_RELEASE);
		if (old_pg)
			soft_page_release(&wmem_pool, old_pg);
	}
	pthread_mutex_unlock(&alias_lock);
}

static void wmem_soft_unalias(uint64_t to, uint64_t size)
{
	uint8_t ***l1;
	uint64_t npages = size >> 12, k;
	uint64_t tp0 = to >> 12;
	pthread_mutex_lock(&alias_lock);
	l1 = CTIL_N(wmem_soft);
	for (k = 0; k < npages; k++) {
		uint64_t tp = tp0 + k;
		uint8_t *dst = CTIL_N(wmem) + (tp << 12);
		uint8_t **tslot = wmem_soft_slot_find(l1, tp);
		uint8_t *old_pg = tslot ? *tslot : NULL;
		if (!soft_page_is_zero(dst))
			memset(dst, 0, 4096);
		if (old_pg) {
			__atomic_store_n(tslot, NULL, __ATOMIC_RELEASE);
			soft_page_release(&wmem_pool, old_pg);
		}
	}
	pthread_mutex_unlock(&alias_lock);
}
#endif

/* a range that is from of an alias (unix.h): one memory with no file behind it, mapped at from */
struct alias_range {
	uint64_t from, size;
	int fd;
};

/* the memory behind the SIZE bytes at FROM of the space at BASE: the part of a shared range that holds them (its
   offset in *OFF), else a new range of them, which takes the place of a smaller one at FROM. TABLE has MAX entries,
   *N of them used. -> its fd */
static int alias_share(struct alias_range *table, unsigned *n, unsigned max, uint8_t *base, uint64_t from,
		       uint64_t size, uint64_t *off, const char *who)
{
	unsigned i;
	int fd;
	uint8_t *view;
	uint64_t k;
	for (i = 0; i < *n; i++)
		if (table[i].from <= from && size <= table[i].size && from - table[i].from <= table[i].size - size) {
			*off = from - table[i].from;
			return table[i].fd;
		}
	for (i = 0; i < *n; i++)
		if (table[i].from == from)
			break;
	if (i == max)
		CTIL_N(trap)("more ranges are from of an alias than the resolute's table holds (unix.h)", who);
	fd = anon_fd("xspe-alias");
	if (fd < 0 || ftruncate(fd, (off_t)size) != 0)
		CTIL_N(trap)("memfd_create of an alias failed", who);
	/* the bytes at from now, then the memory in their place. A page of zeros is not copied: the memory has
	   zeros there already, and a page the guest never touched gets no memory */
	view = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	if (view == MAP_FAILED)
		CTIL_N(trap)("mmap of an alias failed", who);
	for (k = 0; k < size; k += 4096) {
		const uint8_t *p = base + from + k;
		unsigned j;
		for (j = 0; j < 4096 && p[j] == 0; j++)
			;
		if (j < 4096)
			memcpy(view + k, p, 4096);
	}
	munmap(view, size);
	if (mmap(base + from, size, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_FIXED, fd, 0) == MAP_FAILED)
		CTIL_N(trap)("mmap of an alias failed", who);
	if (i < *n)
		close(table[i].fd); /* a smaller memory at from before: its bytes are in the new one */
	else
		(*n)++;
	table[i].from = from;
	table[i].size = size;
	table[i].fd = fd;
	*off = 0;
	return fd;
}

/* the SIZE bytes at TO of the space at BASE show the memory FD from OFF */
static void alias_map(uint8_t *base, uint64_t to, uint64_t size, int fd, uint64_t off, const char *who)
{
	if (mmap(base + to, size, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_FIXED, fd, (off_t)off) == MAP_FAILED)
		CTIL_N(trap)("mmap of an alias failed", who);
}

static struct alias_range wmem_shared[CTIL_WMEM_ALIASES];
static unsigned wmem_nshared;

static void wmem_check(uint64_t ea, uint64_t size, const char *who)
{
	uint64_t host_page = (uint64_t)sysconf(_SC_PAGESIZE);
	if (CTIL_WMEM_NATIVE)
		CTIL_N(trap)("an alias in the native memory mode, whose space is the host's own", who);
	if (!CTIL_N(wmem))
		CTIL_N(trap)("an alias of the wide space before host_wmem_reserve", who);
	if ((ea | size) & 4095u || ea >= wmem_size || size > wmem_size - ea)
		CTIL_N(trap)("an alias of the wide space is not whole pages of it", who);
#if CTIL_SOFT_ALIAS
	if (!alias_use_soft() && ((ea | size) & (host_page - 1)))
		CTIL_N(trap)("an alias of the wide space is not on the host's pages, which are larger than 4 KiB", who);
#else
	if ((ea | size) & (host_page - 1))
		CTIL_N(trap)("an alias of the wide space is not on the host's pages, which are larger than 4 KiB", who);
#endif
}

void CTIL_N(host_wmem_alias)(uint64_t to, uint64_t from, uint64_t size)
{
	uint64_t off;
	int fd;
	if (size == 0)
		return;
	wmem_check(to, size, "CTIL_N(host_wmem_alias)");
	wmem_check(from, size, "CTIL_N(host_wmem_alias)");
#if CTIL_SOFT_ALIAS
	if (alias_use_soft()) {
		wmem_soft_alias(to, from, size, "CTIL_N(host_wmem_alias)");
		return;
	}
#endif
	fd = alias_share(wmem_shared, &wmem_nshared, CTIL_WMEM_ALIASES, CTIL_N(wmem), from, size, &off,
			 "CTIL_N(host_wmem_alias)");
	alias_map(CTIL_N(wmem), to, size, fd, off, "CTIL_N(host_wmem_alias)");
}

void CTIL_N(host_wmem_unalias)(uint64_t to, uint64_t size)
{
	if (size == 0)
		return;
	wmem_check(to, size, "CTIL_N(host_wmem_unalias)");
#if CTIL_SOFT_ALIAS
	if (alias_use_soft()) {
		wmem_soft_unalias(to, size);
		return;
	}
#endif
	if (mmap(CTIL_N(wmem) + to, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_FIXED | MAP_NORESERVE,
		 -1, 0) == MAP_FAILED)
		CTIL_N(trap)("mmap of an unalias failed", "CTIL_N(host_wmem_unalias)");
}

void CTIL_N(host_wmem_zero)(uint64_t to, uint64_t size)
{
	uint64_t host_page = (uint64_t)sysconf(_SC_PAGESIZE), first, end;
	char why[160];
	if (size == 0)
		return;
	/* as wmem_check, but any bytes: the range is in the reserved space, so MAP_FIXED maps over nothing else */
	if (CTIL_WMEM_NATIVE)
		CTIL_N(trap)("a zeroing in the native memory mode, whose space is the host's own", "CTIL_N(host_wmem_zero)");
	if (!CTIL_N(wmem))
		CTIL_N(trap)("a zeroing of the wide space before host_wmem_reserve", "CTIL_N(host_wmem_zero)");
	if (to >= wmem_size || size > wmem_size - to) {
		snprintf(why, sizeof why, "a zeroing of 0x%" PRIx64 " bytes at 0x%" PRIx64 " is outside the wide space", size,
			 to);
		CTIL_N(trap)(why, "CTIL_N(host_wmem_zero)");
	}
	first = (to + host_page - 1) & ~(host_page - 1);
	end = (to + size) & ~(host_page - 1);
	if (first >= end) {
		memset(CTIL_N(wmem) + to, 0, size);
		return;
	}
	memset(CTIL_N(wmem) + to, 0, first - to);
	if (mmap(CTIL_N(wmem) + first, end - first, PROT_READ | PROT_WRITE,
		 MAP_PRIVATE | MAP_ANON | MAP_FIXED | MAP_NORESERVE, -1, 0) == MAP_FAILED) {
		snprintf(why, sizeof why, "mmap of 0x%" PRIx64 " bytes of zero pages at 0x%" PRIx64 " failed: %s",
			 end - first, first, strerror(errno));
		CTIL_N(trap)(why, "CTIL_N(host_wmem_zero)");
	}
	memset(CTIL_N(wmem) + end, 0, to + size - end);
}

/* the flat memory's: the window or the regions bound each range (unix.h), and so does the host's page */
static struct alias_range fmem_shared[CTIL_FMEM_ALIASES];
static unsigned fmem_nshared;

static void fmem_check(uint32_t ea, uint32_t size, const char *who)
{
	uint64_t host_page = (uint64_t)sysconf(_SC_PAGESIZE);
	if ((ea | size) & 4095u || (uint64_t)ea + size - 1 > CTIL_MEM_TOP)
		CTIL_N(trap)("an alias of guest memory is not whole pages of it", who);
#if CTIL_SOFT_ALIAS
	if (!alias_use_soft() && ((ea | size) & (host_page - 1)))
		CTIL_N(trap)("an alias of guest memory is not on the host's pages, which are larger than 4 KiB", who);
#else
	if ((ea | size) & (host_page - 1))
		CTIL_N(trap)("an alias of guest memory is not on the host's pages, which are larger than 4 KiB", who);
#endif
#ifdef CTIL_MEM_REGIONS
	{
		uint32_t r;
		for (r = ea >> 28; r <= (uint32_t)(((uint64_t)ea + size - 1) >> 28); r++)
			if (!(CTIL_MEM_REGIONS & (1u << r)))
				CTIL_N(trap)("an alias of guest memory is in a region that is not mapped (XSPE_HOST_MEM)", who);
	}
#endif
}

void CTIL_N(host_fmem_share)(uint32_t from, uint32_t size)
{
	uint64_t off;
	if (size == 0)
		return;
	fmem_check(from, size, "CTIL_N(host_fmem_share)");
#if CTIL_SOFT_ALIAS
	if (alias_use_soft())
		return;
#endif
	(void)alias_share(fmem_shared, &fmem_nshared, CTIL_FMEM_ALIASES, CTIL_N(mem), from, size, &off,
			  "CTIL_N(host_fmem_share)");
}

void CTIL_N(host_fmem_alias)(uint32_t to, uint32_t from, uint32_t size)
{
	uint64_t off;
	int fd;
	if (size == 0)
		return;
	fmem_check(to, size, "CTIL_N(host_fmem_alias)");
	fmem_check(from, size, "CTIL_N(host_fmem_alias)");
#if CTIL_SOFT_ALIAS
	if (alias_use_soft()) {
		fmem_soft_alias(to, from, size, "CTIL_N(host_fmem_alias)");
		return;
	}
#endif
	fd = alias_share(fmem_shared, &fmem_nshared, CTIL_FMEM_ALIASES, CTIL_N(mem), from, size, &off,
			 "CTIL_N(host_fmem_alias)");
	alias_map(CTIL_N(mem), to, size, fd, off, "CTIL_N(host_fmem_alias)");
}

void CTIL_N(host_fmem_unalias)(uint32_t to, uint32_t size)
{
	if (size == 0)
		return;
	fmem_check(to, size, "CTIL_N(host_fmem_unalias)");
#if CTIL_SOFT_ALIAS
	if (alias_use_soft()) {
		fmem_soft_unalias(to, size);
		return;
	}
#endif
	/* the flags of guest memory's own mapping (mem_map) */
	if (mmap(CTIL_N(mem) + to, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_FIXED, -1, 0) ==
	    MAP_FAILED)
		CTIL_N(trap)("mmap of an unalias failed", "CTIL_N(host_fmem_unalias)");
}

/* guest memory is mapped again (a state load): no range is shared, and no alias is left */
static void fmem_forget(void)
{
	unsigned i;
#if CTIL_SOFT_ALIAS
	pthread_mutex_lock(&alias_lock);
	if (CTIL_N(fmem_soft)) {
		uint8_t **tab = CTIL_N(fmem_soft);
		size_t host_page = (size_t)sysconf(_SC_PAGESIZE);
		size_t bytes = (((size_t)(CTIL_MEM_SIZE >> 12) * sizeof(uint8_t *)) + host_page - 1) & ~(host_page - 1);
		__atomic_store_n(&CTIL_N(fmem_soft), (uint8_t **)NULL, __ATOMIC_RELEASE);
		munmap(tab, bytes);
	}
	soft_pool_reset(&fmem_pool);
	pthread_mutex_unlock(&alias_lock);
#endif
	for (i = 0; i < fmem_nshared; i++)
		close(fmem_shared[i].fd);
	fmem_nshared = 0;
}

/* the compare-and-swaps the host cannot do in one instruction (unix.h) */
static pthread_mutex_t cas_lock = PTHREAD_MUTEX_INITIALIZER;
void CTIL_N(host_cas_lock)(void) { pthread_mutex_lock(&cas_lock); }
void CTIL_N(host_cas_unlock)(void) { pthread_mutex_unlock(&cas_lock); }

/* the lines' stripes: a spin lock each, 4096 of them, by the line's
   address; two lines of one stripe only wait for each other */
#define LINE_STRIPES 4096
static unsigned char line_stripe[LINE_STRIPES];

void CTIL_N(host_line_lock)(uint64_t ea)
{
	unsigned char *l = &line_stripe[(ea >> 7) & (LINE_STRIPES - 1)];
	while (__atomic_test_and_set(l, __ATOMIC_ACQUIRE))
		while (__atomic_load_n(l, __ATOMIC_RELAXED))
			sched_yield();
}

void CTIL_N(host_line_unlock)(uint64_t ea)
{
	__atomic_clear(&line_stripe[(ea >> 7) & (LINE_STRIPES - 1)], __ATOMIC_RELEASE);
}

uint8_t CTIL_N(host_wmem_cas128)(uint64_t ea, uint64_t oldlo, uint64_t oldhi, uint64_t newlo, uint64_t newhi)
{
	uint8_t r;
#if defined(__x86_64__) && !(defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__)
	if (!(ea & 15)) {
		/* cmpxchg16b: RDX:RAX the old value, RCX:RBX the new, ZF on success */
		uint64_t lo = oldlo, hi = oldhi;
		__asm__ __volatile__("lock cmpxchg16b %1\n\tsete %0"
				     : "=q"(r), "+m"(*(volatile uint64_t(*)[2])(void *)CTIL_N(wmem_at)(ea)), "+a"(lo), "+d"(hi)
				     : "b"(newlo), "c"(newhi)
				     : "cc", "memory");
		return r;
	}
#endif
	CTIL_N(host_cas_lock)();
	r = CTIL_N(host_wmem_read64)(ea) == oldlo && CTIL_N(host_wmem_read64)(ea + 8) == oldhi;
	if (r) {
		CTIL_N(host_wmem_write64)(ea, newlo);
		CTIL_N(host_wmem_write64)(ea + 8, newhi);
	}
	CTIL_N(host_cas_unlock)();
	return r;
}

CTIL_N(u128) CTIL_N(host_wmem_cmpxchg128)(uint64_t ea, CTIL_N(u128) v, CTIL_N(u128) c)
{
	CTIL_N(u128) old;
#if defined(__x86_64__) && !(defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__)
	if (!(ea & 15)) {
		/* cmpxchg16b: RDX:RAX the compare value, RCX:RBX the new; RDX:RAX what the bytes held after it */
		uint64_t lo = c.lo, hi = c.hi;
		__asm__ __volatile__("lock cmpxchg16b %0"
				     : "+m"(*(volatile uint64_t(*)[2])(void *)CTIL_N(wmem_at)(ea)), "+a"(lo), "+d"(hi)
				     : "b"(v.lo), "c"(v.hi)
				     : "cc", "memory");
		return CTIL_N(mk128)(hi, lo);
	}
#endif
	CTIL_N(host_cas_lock)();
	old = CTIL_N(host_wmem_read128)(ea);
	if (old.lo == c.lo && old.hi == c.hi)
		CTIL_N(host_wmem_write128)(ea, v);
	CTIL_N(host_cas_unlock)();
	return old;
}

void CTIL_N(host_wmem_cmpxchg128_at)(uint64_t ea, const CTIL_N(u128) *v, const CTIL_N(u128) *c, CTIL_N(u128) *old)
{
	*old = CTIL_N(host_wmem_cmpxchg128)(ea, *v, *c);
}

/* N bytes at EA, a range that runs past the top: a byte at a time, as the reference does (past a window's
 * top the first byte stops the program; the whole 32-bit space wraps to offset 0) */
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

uint64_t CTIL_N(host_mem_hash)(uint32_t ea, uint32_t bytes)
{
	/* eight bytes a step (the first byte lowest), then the bytes past the last group (FNV-1a), as
	   the description's reference: one load a step where the range does not run past the top */
	uint64_t h = 0xCBF29CE484222325ull, w;
	uint32_t i = 0, k;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
	if (CTIL_MEM_RANGE_FITS(ea, bytes)) {
		const uint8_t *p = CTIL_N(mem_span)(ea, bytes);
		if (p) {
			for (; i + 8 <= bytes; i += 8) {
				memcpy(&w, p + i, 8);
				h = (h ^ w) * 0x9E3779B97F4A7C15ull;
				h ^= h >> 32;
			}
		}
	}
#endif
	for (; i + 8 <= bytes; i += 8) {
		w = 0;
		for (k = 0; k < 8; k++)
			w |= (uint64_t)*CTIL_N(mem_at)((uint32_t)(ea + i + k)) << (8 * k);
		h = (h ^ w) * 0x9E3779B97F4A7C15ull;
		h ^= h >> 32;
	}
	for (; i < bytes; i++)
		h = (h ^ *CTIL_N(mem_at)((uint32_t)(ea + i))) * 0x100000001B3ull;
	return h;
}

void CTIL_N(host_mem_zero)(uint32_t ea, uint32_t bytes)
{
	/* memset where it fits in the memory, else a byte at a time (the wrap, a window's top) */
	if (bytes != 0 && bytes - 1u <= CTIL_MEM_TOP && CTIL_MEM_FITS(ea, bytes)) {
		uint8_t *p = CTIL_N(mem_span)(ea, bytes);
		if (__builtin_expect(p != NULL, 1)) {
			memset(p, 0, bytes);
			return;
		}
		while (bytes > 0) {
			uint32_t chunk = 4096u - (ea & 4095u);
			if (chunk > bytes)
				chunk = bytes;
			memset(CTIL_N(mem_at)(ea), 0, chunk);
			ea += chunk;
			bytes -= chunk;
		}
		return;
	}
	while (bytes-- > 0)
		*CTIL_N(mem_at)(ea++) = 0;
}

/* ---- the thread machinery's host mode (src/sched/host.lisp) ---- */

/* the slots (src/sched/table.lisp, THREAD-MAX), the run loop, then the units
   (UNIT-MAX: what runs without a guest thread, the PS3's SPUs) */
#define SCHED_SLOTS 64
#define SCHED_UNITS 16
#define SCHED_WHO (SCHED_SLOTS + 1 + SCHED_UNITS)

/* the entry of a guest thread's host thread; weak: a program without the
   machinery has none, and never starts a thread */
#if defined(__APPLE__)
__attribute__((weak)) void CTIL_N(sched_thread)(uint32_t slot) { (void)slot; }
#elif defined(__GNUC__)
__attribute__((weak))
void CTIL_N(sched_thread)(uint32_t slot);
#else
void CTIL_N(sched_thread)(uint32_t slot);
#endif

static pthread_mutex_t sched_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t sched_cond[SCHED_WHO];
static pthread_once_t sched_once = PTHREAD_ONCE_INIT;

/* the condition variables wait on the monotonic clock */
static void sched_init(void)
{
	pthread_condattr_t a;
	int i;
	pthread_condattr_init(&a);
#if !defined(__APPLE__)
	pthread_condattr_setclock(&a, CLOCK_MONOTONIC);
#endif
	for (i = 0; i < SCHED_WHO; i++)
		pthread_cond_init(&sched_cond[i], &a);
	pthread_condattr_destroy(&a);
}

/* the who of this host thread: its slot, a unit's, or the run loop's (SCHED_SLOTS) for the binary's own thread */
static __thread uint32_t sched_self_1; /* the who + 1, 0: the run loop */

static void *sched_main(void *arg)
{
	sched_self_1 = (uint32_t)(uintptr_t)arg + 1u;
	/* the x87's precision control is per thread (ctilrt.h) */
	CTIL_N(fpu_init)();
	CTIL_N(sched_thread)((uint32_t)(uintptr_t)arg);
	return NULL;
}

uint32_t CTIL_N(host_sched_self)(void) { return sched_self_1 ? sched_self_1 - 1u : SCHED_SLOTS; }

int32_t CTIL_N(host_sched_start)(uint32_t slot)
{
	pthread_t t;
	pthread_attr_t a;
	int r;
	/* a guest thread's slot, or a unit's (after the run loop's) */
	if (slot == SCHED_SLOTS || slot >= SCHED_WHO || !CTIL_N(sched_thread))
		return -1;
	pthread_once(&sched_once, sched_init);
	pthread_attr_init(&a);
	pthread_attr_setdetachstate(&a, PTHREAD_CREATE_DETACHED);
	pthread_attr_setstacksize(&a, (size_t)8 << 20);   /* the interpreter recurses little, the HLE some */
	r = pthread_create(&t, &a, sched_main, (void *)(uintptr_t)slot);
	pthread_attr_destroy(&a);
	return r == 0 ? 0 : -1;
}

/* 1 while this host thread holds the machine lock; a wait gives the lock up and
   has it again when it returns, so it leaves this alone */
static __thread uint8_t sched_held;

void CTIL_N(host_sched_lock)(void)
{
	pthread_once(&sched_once, sched_init);
	pthread_mutex_lock(&sched_lock);
	sched_held = 1;
}

void CTIL_N(host_sched_unlock)(void)
{
	sched_held = 0;
	pthread_mutex_unlock(&sched_lock);
}

uint8_t CTIL_N(host_sched_held)(void) { return sched_held; }

void CTIL_N(host_sched_wait)(uint32_t who, uint64_t usec)
{
	struct timespec ts;
	if (who >= SCHED_WHO)
		return;
	if (!usec) {
		pthread_cond_wait(&sched_cond[who], &sched_lock);
		return;
	}
#if defined(__APPLE__)
	ts.tv_sec = (time_t)(usec / 1000000u);
	ts.tv_nsec = (long)(usec % 1000000u) * 1000L;
	pthread_cond_timedwait_relative_np(&sched_cond[who], &sched_lock, &ts);
#else
	clock_gettime(CLOCK_MONOTONIC, &ts);
	ts.tv_sec += (time_t)(usec / 1000000u);
	ts.tv_nsec += (long)(usec % 1000000u) * 1000;
	if (ts.tv_nsec >= 1000000000L) {
		ts.tv_sec++;
		ts.tv_nsec -= 1000000000L;
	}
	pthread_cond_timedwait(&sched_cond[who], &sched_lock, &ts);
#endif
}

void CTIL_N(host_sched_signal)(uint32_t who)
{
	if (who < SCHED_WHO)
		pthread_cond_signal(&sched_cond[who]);
}

void CTIL_N(host_sched_broadcast)(void)
{
	int i;
	for (i = 0; i < SCHED_WHO; i++)
		pthread_cond_broadcast(&sched_cond[i]);
}

uint64_t CTIL_N(host_sched_usec)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000u + (uint64_t)ts.tv_nsec / 1000u;
}

/* ---- the waits (src/core/wait.lisp) ------------------------------------------------- */

enum { WAY_SLEEP = 1, WAY_SPIN_PAUSE, WAY_SPIN_MWAITX, WAY_SLEEP_PAUSE, WAY_SLEEP_MWAITX };

static uint64_t wait_late_ns;     /* how late a sleep of 100 us ends here: the middle of 15 */

static uint64_t mono_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static void sleep_ns(uint64_t ns)
{
	struct timespec ts;
	ts.tv_sec = (time_t)(ns / 1000000000u);
	ts.tv_nsec = (long)(ns % 1000000000u);
	while (nanosleep(&ts, &ts) != 0 && errno == EINTR)
		;
}

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return (x > y) - (x < y);
}

static void wait_measure_late(void)
{
	uint64_t late[15];
	int i;
	for (i = 0; i < 15; i++) {
		uint64_t t0 = mono_ns();
		sleep_ns(100000);
		late[i] = mono_ns() - t0 - 100000;
	}
	qsort(late, 15, sizeof late[0], cmp_u64);
	wait_late_ns = late[7];
}

uint64_t CTIL_N(host_wait_late)(void)
{
	static pthread_once_t once = PTHREAD_ONCE_INIT;
	pthread_once(&once, wait_measure_late);
	return wait_late_ns;
}

/* the spins read the time-stamp counter in order, RDTSC after LFENCE: x86-64, and IA-32 with SSE2. An older
   IA-32 target (the -march=i486 tests) has no LFENCE: its waits sleep */
#if defined(__x86_64__) || (defined(__i386__) && defined(__SSE2__))
#define WAIT_SPIN 1
#else
#define WAIT_SPIN 0
#endif

#if WAIT_SPIN
static uint32_t wait_declared;
static uint32_t wait_tsc_mhz;     /* the counter's ticks a microsecond the spins count */
static int wait_mwaitx;           /* the core has MONITORX */

/* the counter's rate against the monotonic clock over 2 ms, and whether the
   core has MONITORX; a rate that differs from the build's by more than 2% is
   said once, with both, and the measured one counts */
static void wait_check_tsc(void)
{
	unsigned a, b, c, d;
	uint64_t t0 = mono_ns(), k0 = __rdtsc(), t1, k1, mhz;
	sleep_ns(2000000);
	t1 = mono_ns();
	k1 = __rdtsc();
	mhz = (k1 - k0) * 1000u / (t1 - t0);
	wait_tsc_mhz = wait_declared;
	if (mhz * 50 < (uint64_t)wait_declared * 49 || mhz * 50 > (uint64_t)wait_declared * 51) {
		fprintf(stderr, CTIL_NAME ": the time-stamp counter runs at %llu MHz here, the build declared %u "
		        "(src/core/wait.lisp, *wait-clock-mhz*, xspe#247): the spins count %llu\n",
		        (unsigned long long)mhz, (unsigned)wait_declared, (unsigned long long)mhz);
		wait_tsc_mhz = (uint32_t)mhz;
	}
	wait_mwaitx = __get_cpuid(0x80000001, &a, &b, &c, &d) && (c >> 29 & 1);
}

static void spin_until(uint64_t end_ns, int mwaitx)
{
	static volatile uint64_t line[8] __attribute__((aligned(64)));
	uint64_t now = mono_ns(), k0, ticks;
	if (now >= end_ns)
		return;
	ticks = (end_ns - now) * wait_tsc_mhz / 1000u;
	k0 = __rdtsc();
	for (;;) {
		uint64_t k;
		_mm_lfence();
		k = __rdtsc() - k0;
		if (k >= ticks)
			return;
		if (mwaitx) {
			uint64_t left = ticks - k;
			__asm__ volatile("monitorx" : : "a"(line), "c"(0), "d"(0));
			__asm__ volatile("mwaitx" : : "a"(0xf0), "b"((uint32_t)(left < 1000 ? left : 1000)), "c"(2));
		} else
			_mm_pause();
	}
}
#endif

void CTIL_N(host_wait_run)(uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end = mono_ns() + ns, late;
	if (way == WAY_SLEEP || way < WAY_SLEEP || way > WAY_SLEEP_MWAITX || mhz == 0) {
		sleep_ns(ns);
		return;
	}
#if WAIT_SPIN
	{
		static pthread_once_t once = PTHREAD_ONCE_INIT;
		static uint8_t said_mwaitx;
		int mwaitx = way == WAY_SPIN_MWAITX || way == WAY_SLEEP_MWAITX;
		wait_declared = mhz;
		pthread_once(&once, wait_check_tsc);
		if (mwaitx && !wait_mwaitx) {
			if (!said_mwaitx++)
				fprintf(stderr, CTIL_NAME ": a wait priced MWAITX, which this core lacks (no MONITORX): "
				        "it spins on PAUSE\n");
			mwaitx = 0;
		}
		if (way == WAY_SLEEP_PAUSE || way == WAY_SLEEP_MWAITX) {
			late = CTIL_N(host_wait_late)();
			if (ns > late)
				sleep_ns(ns - late);
		}
		spin_until(end, mwaitx);
	}
#else
	{
		static uint8_t said_spin;
		if (!said_spin) {
			said_spin = 1;
			fprintf(stderr, CTIL_NAME ": a wait priced a spin (way %u), which this build's target cannot do (no "
			        "LFENCE to order RDTSC): it sleeps\n", (unsigned)way);
		}
	}
	(void)end;
	(void)late;
	sleep_ns(ns);
#endif
}

/* ---- a device node's driver: open, ioctl, mmap over the argument block (unix.h) ------------------------- */

#define DEV_ARG_BYTES 4096
#define DEV_MAPS 32

/* aligned for every struct an ioctl takes (their widest member is 8 bytes) */
static union {
    unsigned char b[DEV_ARG_BYTES];
    uint64_t align;
} dev_block;
static int dev_last_errno;
static struct {
    void *p;
    uint64_t size;
} dev_maps[DEV_MAPS];

static unsigned char *dev_arg_at(uint32_t off, uint32_t bytes)
{
    if (off > DEV_ARG_BYTES || bytes > DEV_ARG_BYTES - off) {
        CTIL_N(trap)("an argument block access past its 4096 bytes", "dev");
        return dev_block.b;
    }
    return dev_block.b + off;
}

void CTIL_N(host_dev_arg_clear)(void) { memset(dev_block.b, 0, DEV_ARG_BYTES); }
void CTIL_N(host_dev_arg_set32)(uint32_t off, uint32_t v) { memcpy(dev_arg_at(off, 4), &v, 4); }
void CTIL_N(host_dev_arg_set64)(uint32_t off, uint64_t v) { memcpy(dev_arg_at(off, 8), &v, 8); }

uint32_t CTIL_N(host_dev_arg_get32)(uint32_t off)
{
    uint32_t v;
    memcpy(&v, dev_arg_at(off, 4), 4);
    return v;
}

uint64_t CTIL_N(host_dev_arg_get64)(uint32_t off)
{
    uint64_t v;
    memcpy(&v, dev_arg_at(off, 8), 8);
    return v;
}

uint64_t CTIL_N(host_dev_arg_addr)(uint32_t off) { return (uint64_t)(uintptr_t)dev_arg_at(off, 0); }

uint32_t CTIL_N(host_dev_arg_is)(uint32_t off, const char *text)
{
    size_t n = strlen(text);
    unsigned char *p = dev_arg_at(off, (uint32_t)n + 1);
    return memcmp(p, text, n) == 0 && p[n] == 0;
}

int32_t CTIL_N(host_dev_errno)(void) { return dev_last_errno; }

uint64_t CTIL_N(host_dev_now_ns)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}
void CTIL_N(host_dev_say_errno)(int32_t e) { CTIL_N(host_write_string)(strerror(e)); }

int32_t CTIL_N(host_dev_open)(const char *path, int32_t n)
{
    char name[256];
    int fd;
    if (n >= 0)
        snprintf(name, sizeof name, "%s%d", path, (int)n);
    else
        snprintf(name, sizeof name, "%s", path);
    fd = open(name, O_RDWR);
    if (fd < 0) {
        dev_last_errno = errno;
        return -errno;
    }
    fcntl(fd, F_SETFD, FD_CLOEXEC);
    return fd;
}

void CTIL_N(host_dev_close)(int32_t fd) { close(fd); }

int32_t CTIL_N(host_dev_ioctl)(int32_t fd, uint64_t request)
{
    int rc;
    do
        rc = ioctl(fd, (unsigned long)request, dev_block.b);
    while (rc == -1 && (errno == EINTR || errno == EAGAIN));
    if (rc == -1) {
        dev_last_errno = errno;
        return -errno;
    }
    return 0;
}

uint32_t CTIL_N(host_dev_map)(int32_t fd, uint64_t offset, uint64_t size)
{
    for (uint32_t i = 0; i < DEV_MAPS; i++)
        if (!dev_maps[i].p) {
            void *p = mmap(NULL, (size_t)size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, (off_t)offset);
            if (p == MAP_FAILED) {
                dev_last_errno = errno;
                return 0;
            }
            dev_maps[i].p = p;
            dev_maps[i].size = size;
            return i + 1;
        }
    dev_last_errno = ENOMEM;
    return 0;
}

static unsigned char *dev_map_at(uint32_t map, uint64_t off, uint64_t n)
{
    static uint64_t none[2];
    if (map < 1 || map > DEV_MAPS || !dev_maps[map - 1].p || off > dev_maps[map - 1].size ||
        dev_maps[map - 1].size - off < n) {
        CTIL_N(trap)("a map access outside its mapping", "dev");
        return (unsigned char *)none;
    }
    return (unsigned char *)dev_maps[map - 1].p + off;
}

void CTIL_N(host_dev_unmap)(uint32_t map)
{
    if (map >= 1 && map <= DEV_MAPS && dev_maps[map - 1].p) {
        munmap(dev_maps[map - 1].p, (size_t)dev_maps[map - 1].size);
        dev_maps[map - 1].p = NULL;
    }
}

void CTIL_N(host_dev_map_write32)(uint32_t map, uint64_t off, uint32_t v)
{
    CTIL_CHECK(off % 4 == 0, "a map access not 4-aligned", "dev");
    *(volatile uint32_t *)dev_map_at(map, off, 4) = v;
}

uint32_t CTIL_N(host_dev_map_read32)(uint32_t map, uint64_t off)
{
    CTIL_CHECK(off % 4 == 0, "a map access not 4-aligned", "dev");
    return *(volatile uint32_t *)dev_map_at(map, off, 4);
}

uint64_t CTIL_N(host_dev_map_addr)(uint32_t map, uint64_t off, uint64_t n)
{
    return (uint64_t)(uintptr_t)dev_map_at(map, off, n);
}

void CTIL_N(host_dev_map_to_guest)(uint32_t map, uint64_t off, uint32_t ea, uint32_t n)
{
    if ((uint64_t)ea + n - 1 > (uint64_t)CTIL_MEM_TOP && n > 0) {
        CTIL_N(trap)("a copy to guest memory past its top", "dev");
        return;
    }
    memcpy(CTIL_MEM_PTR(ea), dev_map_at(map, off, n), n);
}
