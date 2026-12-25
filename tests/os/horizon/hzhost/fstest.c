/* fstest.c - the horizon resolute's calls under a main of the test's own: the options, the guest's files with a save
 * made anew over the old one, renames, listings and host files, and the recompiler's code memory with blocks of the
 * test's own. With the option stop-trap or stop-exception it opens files and stops there. SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A check that fails traps with its line.
 */
#include <string.h>

#include "horizon.h"
#include "concodes.h"
#include "setting.h"
#include "step.h"

#define STR2(x) #x
#define STR(x) STR2(x)
#define CHECK(c)                                                                                                       \
	do {                                                                                                           \
		if (!(c))                                                                                              \
			CTIL_N(trap)("a check failed", "fstest.c line " STR(__LINE__));                                \
	} while (0)

/* guest offsets */
enum { NAME = 0x1000, NAME2 = 0x2000, DATA = 0x3000, BACK = 0x4000 };

static uint32_t put(uint32_t ea, const char *s)
{
	CTIL_N(host_mem_put)((const uint8_t *)s, ea, (uint32_t)strlen(s));
	return (uint32_t)strlen(s);
}

static int back_is(uint32_t ea, const char *s)
{
	char buf[64];
	size_t n = strlen(s);
	CTIL_N(host_mem_get)((uint8_t *)buf, ea, (uint32_t)n);
	return !memcmp(buf, s, n);
}

/* the file NAME made anew with TEXT */
static void save(const char *name, const char *text)
{
	int32_t h = CTIL_N(host_fs_open)(NAME, put(NAME, name), CON_O_WRONLY | CON_O_CREATE | CON_O_EMPTY);
	CHECK(h >= 0);
	CHECK(CTIL_N(host_fs_write)((uint32_t)h, DATA, put(DATA, text)) == (int64_t)strlen(text));
	CHECK(CTIL_N(host_fs_close)((uint32_t)h) == 0);
}

static void reads(const char *name, const char *text)
{
	int32_t h = CTIL_N(host_fs_open)(NAME, put(NAME, name), 0);
	CHECK(h >= 0);
	CHECK(CTIL_N(host_fs_size)((uint32_t)h) == (int64_t)strlen(text));
	CHECK(CTIL_N(host_fs_read)((uint32_t)h, BACK, 64) == (int64_t)strlen(text));
	CHECK(back_is(BACK, text));
	CHECK(CTIL_N(host_fs_close)((uint32_t)h) == 0);
}

static int64_t stat_of(const char *name) { return CTIL_N(host_fs_stat)(NAME, put(NAME, name)); }

static int32_t entry(const char *dir, uint32_t i) { return CTIL_N(host_fs_dirent)(NAME, put(NAME, dir), i, BACK, 32); }

#define NOP 0xD503201Fu
#define RET 0xD65F03C0u
#define MOVZ_W0(n) (0x52800000u | ((uint32_t)(n) << 5))

/* a block that answers N */
static uint32_t block(uint32_t n)
{
	const uint32_t code[2] = { MOVZ_W0(n), RET };
	return CTIL_N(host_code_commit)((const uint8_t *)code, sizeof code);
}

/* code memory (codehz.c): blocks and stubs written while earlier ones stay, one across the chunks of the mapping,
 * and the region used again */
static void code(void)
{
	static uint32_t big[32768];
	const uint32_t stub[2] = { MOVZ_W0(3), RET };
	uint32_t a, b, c, i;
	uint32_t (*s)(void);

	a = block(41);
	s = (uint32_t (*)(void))(uintptr_t)CTIL_N(host_code_stub)((const uint8_t *)stub, sizeof stub);
	CHECK(CTIL_N(host_code_run)(a, NULL) == 41);
	b = block(7);
	CHECK(CTIL_N(host_code_run)(a, NULL) == 41 && CTIL_N(host_code_run)(b, NULL) == 7 && s() == 3);
	for (i = 0; i < 32766; i++)
		big[i] = NOP;
	big[32766] = MOVZ_W0(9);
	big[32767] = RET;
	CHECK(CTIL_N(host_code_commit)((const uint8_t *)big, sizeof big) != 0xFFFFFFFFu);
	c = CTIL_N(host_code_commit)((const uint8_t *)big, sizeof big);
	CHECK(c < (1u << 18) && c + sizeof big > (1u << 18)); /* across two chunks */
	CHECK(CTIL_N(host_code_run)(c, NULL) == 9 && CTIL_N(host_code_run)(b, NULL) == 7);
	CTIL_N(host_code_reset)();
	a = block(15);
	CHECK(a == 0 && CTIL_N(host_code_run)(a, NULL) == 15 && s() == 3);
}

/* a loader's config: an entry with a key that nobody knows is passed over, but when it is marked mandatory the program
 * ends with module 346 and 100 + the key; a key that the program knows may be marked so */
static void config(void)
{
	struct entry {
		uint32_t key, flags;
		uint64_t value[2];
	} e[3] = { { 5, 1, { 0, 0 } }, { 77, 0, { 0, 0 } }, { 0, 0, { 0, 0 } } };
	CHECK(hz_config_refused(NULL) == 0);
	CHECK(hz_config_refused(e) == 0);
	e[1].flags = 1;
	CHECK(hz_config_refused(e) == (346u | (100u + 77u) << 9));
}

/* addresses kept in data: the program moved itself there (start.c) */
static uint32_t (*volatile stored)(uint32_t) = block;
static const char *volatile words[2] = { "one", "two" };

void CTIL_N(main)(void)
{
	int32_t h;
	uint32_t n, m;

	/* the ways out of a program that something stops: with files open, one of them for writing */
	if (CTIL_N(host_arg)(0, BACK, 32) > 5 && back_is(BACK, "stop-")) {
		int trap = back_is(BACK, "stop-trap");
		CHECK(CTIL_N(setting_put)("FS_ROOT", "--fs-root", "/new/saves") == 0);
		h = CTIL_N(host_fs_open)(NAME, put(NAME, "/left"), CON_O_WRONLY | CON_O_CREATE | CON_O_EMPTY);
		CHECK(h >= 0 && CTIL_N(host_file_open)(NAME, put(NAME, "fstest.txt")) >= 0);
		if (trap)
			CTIL_N(trap)("stopped as asked", "fstest.c");
		__asm__ __volatile__("udf #0");
	}

	/* a kernel's question to the CPU (step.h): nothing is known of it here, so its text runs */
	CHECK(CTIL_N(host_step_has)(1, 7, 0, 1, 29) == 0 && CTIL_N(host_step_has)(2, 0, 0, 0, 20) == 0);
	CHECK(CTIL_N(host_step_lane32)(CTIL_N(host_step_lanes32)(1, 2, 3, 4), 2) == 3);

	/* the options' file: --first with its value, and second */
	CHECK(CTIL_N(host_arg)(0, BACK, 32) == 7 && back_is(BACK, "--first"));
	CHECK(CTIL_N(host_arg)(1, BACK, 32) == 7 && back_is(BACK, "one two"));
	CHECK(CTIL_N(host_arg)(2, BACK, 32) == 6 && back_is(BACK, "second"));

	/* the guest's files lie in a folder from the SD card's root, of which no name is there yet */
	CHECK(CTIL_N(setting_put)("FS_ROOT", "--fs-root", "/new/saves") == 0);
	CHECK(CTIL_N(host_fs_mkdir)(NAME, put(NAME, "/d")) == 0);
	CHECK(CTIL_N(host_fs_mkdir)(NAME, put(NAME, "/d")) == CON_FS_EEXIST);
	CHECK(stat_of("/d") == CON_FS_EISDIR);
	CHECK(stat_of("/d/save") == CON_FS_ENOENT);
	/* a name that climbs is refused, with a backslash too; two dots within a name are a name */
	CHECK(stat_of("/d/../d") == CON_FS_EINVAL && stat_of("..") == CON_FS_EINVAL);
	CHECK(stat_of("/d\\..\\d") == CON_FS_EINVAL && stat_of("/d/..\\d") == CON_FS_EINVAL);
	CHECK(stat_of("/d/..x") == CON_FS_ENOENT && stat_of("/d/x..") == CON_FS_ENOENT);

	/* a save made anew, then made anew again: the second takes the first's place, though Horizon renames onto no
	 * file that is there */
	save("/d/save", "the first contents");
	reads("/d/save", "the first contents");
	save("/d/save", "second");
	reads("/d/save", "second");
	CHECK(stat_of("/d/save.new") == CON_FS_ENOENT && stat_of("/d/save.part") == CON_FS_ENOENT);
	CHECK(stat_of("/d/save") == 6);

	/* written in place at an offset, and past its end */
	h = CTIL_N(host_fs_open)(NAME, put(NAME, "/d/save"), CON_O_WRONLY);
	CHECK(h >= 0);
	CHECK(CTIL_N(host_fs_seek)((uint32_t)h, -2, 2) == 4);
	CHECK(CTIL_N(host_fs_write)((uint32_t)h, DATA, put(DATA, "XYZW")) == 4);
	CHECK(CTIL_N(host_fs_close)((uint32_t)h) == 0);
	reads("/d/save", "secoXYZW");

	/* a rename onto a file that is there */
	save("/d/b", "bee");
	n = put(NAME, "/d/save");
	m = put(NAME2, "/d/b");
	CHECK(CTIL_N(host_fs_rename)(NAME, n, NAME2, m) == 0);
	reads("/d/b", "secoXYZW");
	CHECK(stat_of("/d/save") == CON_FS_ENOENT);

	/* a listing, in order */
	save("/d/c", "");
	save("/d/a", "a");
	CHECK(CTIL_N(host_fs_mkdir)(NAME, put(NAME, "/d/e")) == 0);
	CHECK(entry("/d", 0) == 1 && back_is(BACK, "a"));
	CHECK(entry("/d", 1) == 1 && back_is(BACK, "b"));
	CHECK(entry("/d", 2) == 1 && back_is(BACK, "c"));
	CHECK(entry("/d", 3) == (1 | 0x10000) && back_is(BACK, "e"));
	CHECK(entry("/d", 4) == CON_FS_ENOENT);
	CHECK(CTIL_N(host_fs_unlink)(NAME, put(NAME, "/d/a")) == 0);
	CHECK(entry("/d", 0) == 1 && back_is(BACK, "b"));
	CHECK(CTIL_N(host_fs_unlink)(NAME, put(NAME, "/d")) == CON_FS_ENOTEMPTY);

	/* a host file, by its name in the program's folder */
	h = CTIL_N(host_file_open)(NAME, put(NAME, "fstest.txt"));
	CHECK(h >= 0);
	CHECK(CTIL_N(host_file_size)((uint32_t)h) > 20);
	CHECK(CTIL_N(host_file_read)((uint32_t)h, 2, BACK, 3) == 3 && back_is(BACK, "the"));
	CHECK(CTIL_N(host_file_close)((uint32_t)h) == 0);

	/* the clock goes on across a sleep */
	{
		uint64_t a = CTIL_N(host_real_usec)();
		CTIL_N(host_sleep_usec)(2000);
		CHECK(CTIL_N(host_real_usec)() >= a + 2000);
	}

	CHECK(stored == block && !strcmp(words[1], "two"));
	config();
	code();

	n = put(DATA, "fstest: all checks passed\n");
	CTIL_N(host_write_bytes)(DATA, n);
	CTIL_N(host_exit_status)(7);
}
