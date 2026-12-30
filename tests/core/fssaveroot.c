/* fssaveroot.c - regression test for --save (SAVE setting) host-path resolution in win32/unix resolute.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#include "unix.h"
#include "setting.h"

static uint32_t g_tag = 0x53415645u;
const struct ctil_state_var CTIL_N(state)[] = {
	{"tag", &g_tag, sizeof g_tag},
	{NULL, NULL, 0}
};

enum { PATH_EA = 0x1000, PATH2_EA = 0x2000, DATA_EA = 0x4000, READ_EA = 0x8000 };

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "fssaveroot failed: %s\n", what);
		abort();
	}
}

static uint32_t put_str(uint32_t ea, const char *s)
{
	uint32_t n = (uint32_t)strlen(s);
	CTIL_N(host_mem_put)((const uint8_t *)s, ea, n);
	return n;
}

static void mkdirs_guest(const char *path)
{
	size_t i, n = strlen(path);
	for (i = 1; i <= n; i++) {
		if (i == n || path[i] == '/') {
			char tmp[512];
			check(i < sizeof tmp, "mkdirs_guest path length");
			memcpy(tmp, path, i);
			tmp[i] = 0;
			(void)CTIL_N(host_fs_mkdir)(PATH_EA, put_str(PATH_EA, tmp));
		}
	}
}

void CTIL_N(main)(void)
{
	char fs_root[512], save_dir[512], host_file[1024], wrong_dir[1024];
	uint8_t payload[4612], readback[4612];
	int32_t h, n0, n1_arg;
	uint32_t n1, n2;
	size_t i;
#ifdef _WIN32
	struct _stat64 st;
#else
	struct stat st;
#endif

	n0 = CTIL_N(host_arg)(0, PATH_EA, (uint32_t)(sizeof fs_root - 1));
	n1_arg = CTIL_N(host_arg)(1, PATH2_EA, (uint32_t)(sizeof save_dir - 1));
	check(n0 > 0 && n1_arg > 0, "expected <fs_root> <save_dir> args");
	CTIL_N(host_mem_get)((uint8_t *)fs_root, PATH_EA, (uint32_t)n0);
	fs_root[n0] = 0;
	CTIL_N(host_mem_get)((uint8_t *)save_dir, PATH2_EA, (uint32_t)n1_arg);
	save_dir[n1_arg] = 0;

	check(CTIL_N(setting_put)("FS_ROOT", "--fs-root", fs_root) == 0, "setting FS_ROOT");
	check(CTIL_N(setting_put)("SAVE", "--save", save_dir) == 0, "setting SAVE");

	/* Mirror Horizon journaled save directory layout under /nx/save/... */
	mkdirs_guest("/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/0");
	mkdirs_guest("/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/1");

	/* Create .journaled marker */
	h = CTIL_N(host_fs_open)(PATH_EA,
		put_str(PATH_EA, "/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/.journaled"),
		2u | 0100u);
	check(h >= 0, "create .journaled");
	check(CTIL_N(host_fs_close)((uint32_t)h) == 0, "close .journaled");

	/* Create, write, and read back 4612-byte working save file in 1/system */
	for (i = 0; i < sizeof payload; i++)
		payload[i] = (uint8_t)((i * 37u + 13u) & 0xFFu);
	CTIL_N(host_mem_put)(payload, DATA_EA, (uint32_t)sizeof payload);

	h = CTIL_N(host_fs_open)(PATH_EA,
		put_str(PATH_EA, "/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/1/system"),
		2u | 0100u | 0200u);
	check(h >= 0, "create 1/system");
	check(CTIL_N(host_fs_write)((uint32_t)h, DATA_EA, (uint32_t)sizeof payload) == (int64_t)sizeof payload,
		"write 1/system");
	check(CTIL_N(host_fs_close)((uint32_t)h) == 0, "close 1/system");

	/* Re-open existing 1/system RDWR and verify size & contents */
	h = CTIL_N(host_fs_open)(PATH_EA,
		put_str(PATH_EA, "/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/1/system"),
		2u);
	check(h >= 0, "reopen 1/system RDWR");
	check(CTIL_N(host_fs_size)((uint32_t)h) == (int64_t)sizeof payload, "size 1/system");
	check(CTIL_N(host_fs_read)((uint32_t)h, READ_EA, (uint32_t)sizeof readback) == (int64_t)sizeof readback,
		"read 1/system");
	check(CTIL_N(host_fs_close)((uint32_t)h) == 0, "close reopened 1/system");
	CTIL_N(host_mem_get)(readback, READ_EA, (uint32_t)sizeof readback);
	check(memcmp(payload, readback, sizeof payload) == 0, "verify payload bytes");

	/* Commit via rename 1/system -> 0/system */
	n1 = put_str(PATH_EA, "/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/1/system");
	n2 = put_str(PATH2_EA, "/nx/save/0100000000000001/user.0123456789abcdef0123456789abcdef/0/system");
	check(CTIL_N(host_fs_rename)(PATH_EA, n1, PATH2_EA, n2) == 0, "rename 1/system -> 0/system");

	/* Verify committed file landed directly inside <save_dir>, NOT under <fs_root>/nx/save */
	snprintf(host_file, sizeof host_file,
		"%s/0100000000000001/user.0123456789abcdef0123456789abcdef/0/system", save_dir);
	snprintf(wrong_dir, sizeof wrong_dir, "%s/nx/save/0100000000000001", fs_root);
#ifdef _WIN32
	check(_stat64(host_file, &st) == 0 && st.st_size == (int64_t)sizeof payload, "host file exists in save_dir");
	check(_stat64(wrong_dir, &st) != 0, "must not write under fs_root/nx/save");
#else
	check(stat(host_file, &st) == 0 && st.st_size == (off_t)sizeof payload, "host file exists in save_dir");
	check(stat(wrong_dir, &st) != 0, "must not write under fs_root/nx/save");
#endif

	fputs("fssaveroot ok\n", stdout);
}
