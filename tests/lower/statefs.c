/* statefs.c - tests/lower/statefs.lisp: a save state's open files under another fs root, a file that cannot be
 * reopened, the guest's clock carried across boots, and the states of earlier versions refused; every path relative
 * to the test's directory, so the output is the same wherever the build is */
#define _POSIX_C_SOURCE 200809L /* setenv */
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#ifdef _WIN32
#include <direct.h>
#define statefs_mkdir(p) _mkdir(p)
#define statefs_setenv(k, v) _putenv_s((k), (v))
#else
#define statefs_mkdir(p) mkdir((p), 0777)
#define statefs_setenv(k, v) setenv((k), (v), 1)
#endif

#include "unix.h"

#define STATEFS_PATH_EA 0x10000u
#define STATEFS_READ_EA 0x20000u

/* ROOT/dev_hdd0/f.txt holding TEXT */
static void statefs_put(const char *root, const char *text)
{
	char p[256];
	FILE *f;
	statefs_mkdir("statefs");
	statefs_mkdir(root);
	snprintf(p, sizeof p, "%s/dev_hdd0", root);
	statefs_mkdir(p);
	snprintf(p, sizeof p, "%s/dev_hdd0/f.txt", root);
	f = fopen(p, "wb");
	if (!f || fputs(text, f) < 0 || fclose(f)) {
		printf("cannot write %s\n", p);
		exit(1);
	}
}

/* 4 bytes from handle H, as the guest reads them */
static void statefs_read(int32_t h, const char *what)
{
	char b[5] = {0};
	int64_t n = CTIL_N(host_fs_read)((uint32_t)h, STATEFS_READ_EA, 4);
	if (n == 4)
		memcpy(b, CTIL_N(mem) + STATEFS_READ_EA, 4);
	printf("%s: read %lld, \"%s\"\n", what, (long long)n, b);
}

static int32_t statefs_load(const char *state, const char *root)
{
	statefs_setenv(CTIL_ENV("LOAD_STATE"), state);
	statefs_setenv(CTIL_ENV("FS_ROOT"), root);
	return CTIL_N(host_state_load)();
}

/* FROM (KITSTAT4) rewritten as TO in an older layout: VERSION 3 (the same, its magic aside), 2 (no clock), or 1 (no
 * clock, the one file named by the host path HOST) */
static void statefs_old(const char *from, const char *to, int version, const char *host)
{
	FILE *f = fopen(from, "rb"), *t = fopen(to, "wb");
	char head[28], name[1024];
	uint32_t n, i, h, flags, kind, len, hl = (uint32_t)strlen(host);
	int64_t pos;
	int c;
	if (!f || !t || fread(head, 1, 28, f) != 28)
		exit(1);
	memcpy(&n, head + 24, 4);
	head[7] = (char)('0' + version);
	if (version == 3) {
		fwrite(head, 1, 28, t);
		while ((c = getc(f)) != EOF)
			putc(c, t);
		fclose(f);
		fclose(t);
		return;
	}
	fwrite(head, 1, 16, t);
	fwrite(&n, 4, 1, t);
	for (i = 0; i < n; i++) {
		if (fread(&h, 4, 1, f) != 1 || fread(&flags, 4, 1, f) != 1 || fread(&pos, 8, 1, f) != 1 ||
		    fread(&kind, 4, 1, f) != 1 || fread(&len, 4, 1, f) != 1 || len >= sizeof name ||
		    fread(name, 1, len, f) != len)
			exit(1);
		fwrite(&h, 4, 1, t);
		fwrite(&flags, 4, 1, t);
		fwrite(&pos, 8, 1, t);
		if (version == 1) {
			fwrite(&hl, 4, 1, t);
			fwrite(host, 1, hl, t);
		} else {
			fwrite(&kind, 4, 1, t);
			fwrite(&len, 4, 1, t);
			fwrite(name, 1, len, t);
		}
	}
	while ((c = getc(f)) != EOF)
		putc(c, t);
	fclose(f);
	fclose(t);
}

/* FROM (KITSTAT4) as TO with its guest clock ADD nanoseconds later: a state saved that much longer after its host's
 * boot, as one from before a reboot is */
static uint64_t statefs_later(const char *from, const char *to, uint64_t add)
{
	FILE *f = fopen(from, "rb"), *t = fopen(to, "wb");
	char head[28];
	uint64_t clock;
	int c;
	if (!f || !t || fread(head, 1, 28, f) != 28)
		exit(1);
	memcpy(&clock, head + 16, 8);
	clock += add;
	memcpy(head + 16, &clock, 8);
	fwrite(head, 1, 28, t);
	while ((c = getc(f)) != EOF)
		putc(c, t);
	fclose(f);
	fclose(t);
	return clock;
}

/* the timebase's ticks at NS nanoseconds (unix.c's host_timebase) */
static uint64_t statefs_ticks(uint64_t ns) { return ns / 1000000000u * 79800000u + ns % 1000000000u * 798u / 10000u; }

void CTIL_N(host_test_statefs)(void)
{
	static const char guest[] = "/dev_hdd0/f.txt";
	int32_t h;
	uint64_t clock, tb;
	statefs_put("statefs/a", "AAAA0123");
	statefs_put("statefs/b", "BBBB4567");
	statefs_setenv(CTIL_ENV("FS_ROOT"), "statefs/a");
	memcpy(CTIL_N(mem) + STATEFS_PATH_EA, guest, sizeof guest - 1);
	h = CTIL_N(host_fs_open)(STATEFS_PATH_EA, (uint32_t)(sizeof guest - 1), 0);
	printf("opened %s under statefs/a: handle %d, at %lld\n", guest, h, (long long)CTIL_N(host_fs_seek)((uint32_t)h, 4, 0));
	statefs_setenv(CTIL_ENV("LOAD_STATE"), "statefs/s4.st");
	printf("saved: %d\n", CTIL_N(host_state_save)());
	statefs_read(h, "under statefs/a, after the save");
	printf("loaded under statefs/b: %d\n", statefs_load("statefs/s4.st", "statefs/b"));
	statefs_read(h, "the handle, reopened under statefs/b");
	/* a state saved 11.6 days after its host's boot, loaded now: the timebase goes on from its clock */
	clock = statefs_later("statefs/s4.st", "statefs/s4-later.st", UINT64_C(1000000000000000));
	printf("a state saved 1000000 s further into its host's boot, loaded: %d\n", statefs_load("statefs/s4-later.st", "statefs/b"));
	tb = CTIL_N(host_timebase)();
	printf("its timebase %s\n", tb < statefs_ticks(clock) ? "went back" :
	       tb - statefs_ticks(clock) < statefs_ticks(UINT64_C(10000000000)) ? "goes on from the saved clock" :
									   "jumped more than 10 s past the saved clock");
	/* the earlier versions, each refused before anything changes */
	statefs_old("statefs/s4.st", "statefs/s3.st", 3, "");
	printf("a KITSTAT3 state: %d\n", statefs_load("statefs/s3.st", "statefs/b"));
	statefs_old("statefs/s4.st", "statefs/s2.st", 2, "");
	printf("a KITSTAT2 state: %d\n", statefs_load("statefs/s2.st", "statefs/b"));
	statefs_old("statefs/s4.st", "statefs/s1.st", 1, "statefs/a/dev_hdd0/f.txt");
	printf("a KITSTAT1 state: %d\n", statefs_load("statefs/s1.st", "statefs/b"));
	statefs_read(h, "the handle, as the last state loaded left it");
	if (remove("statefs/b/dev_hdd0/f.txt"))
		printf("cannot remove statefs/b/dev_hdd0/f.txt: %s\n", strerror(errno));
	fflush(stdout);
	printf("loaded under statefs/b with its file gone: %d\n", statefs_load("statefs/s4.st", "statefs/b"));
	statefs_read(h, "the handle");
}
