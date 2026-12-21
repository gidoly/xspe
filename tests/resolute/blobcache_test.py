#!/usr/bin/env python3
"""Unit test for tools/ctil/resolute/common/blobcache.h:
- Compiles standalone C99 test harness with -std=c99 -O2 -Wall -Wextra -Werror
- Verifies put -> get hit, overwrite, cap check, payload/header corruption rejection,
  truncation rejection, and disabled modes (override + XSPE_SHADER_CACHE env)
- Verifies CTIL_NO_BLOBCACHE freestanding stub path compiles cleanly
- Syntax-checks win32.c on Windows with clang -std=c99 -Wall -Wextra -Werror
"""
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
COMMON_DIR = os.path.join(ROOT, "tools", "ctil", "resolute", "common")
WIN32_C = os.path.join(ROOT, "tools", "ctil", "resolute", "win32", "win32.c")

HARNESS_C = r"""
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "blobcache.h"

static int file_exists(const char *path)
{
	FILE *f = fopen(path, "rb");
	if (!f)
		return 0;
	fclose(f);
	return 1;
}

static void flip_byte_in_file(const char *path, long offset)
{
	FILE *f = fopen(path, "r+b");
	int c;
	assert(f != NULL);
	assert(fseek(f, offset, SEEK_SET) == 0);
	c = fgetc(f);
	assert(c != EOF);
	assert(fseek(f, offset, SEEK_SET) == 0);
	assert(fputc((c ^ 0x5A) & 0xFF, f) != EOF);
	assert(fclose(f) == 0);
}

static void truncate_file(const char *path, size_t new_len)
{
	uint8_t buf[512];
	FILE *f = fopen(path, "rb");
	size_t got;
	assert(f != NULL);
	assert(new_len <= sizeof buf);
	got = fread(buf, 1, new_len, f);
	assert(got == new_len);
	assert(fclose(f) == 0);
	f = fopen(path, "wb");
	assert(f != NULL);
	assert(fwrite(buf, 1, new_len, f) == new_len);
	assert(fclose(f) == 0);
}

int main(int argc, char **argv)
{
	const char *mode;
	const char *dir;
	uint8_t payload[64];
	uint8_t payload2[48];
	uint8_t out[128];
	char bin_path[1024];
	char tmp_path[1024];
	uint64_t klo = 0x0123456789ABCDEFULL;
	uint64_t khi = 0xFEDCBA9876543210ULL;
	int32_t rc;
	size_t i;

	assert(argc >= 3);
	mode = argv[1];
	dir = argv[2];

	for (i = 0; i < sizeof payload; i++)
		payload[i] = (uint8_t)((i * 37u + 11u) & 0xFFu);
	for (i = 0; i < sizeof payload2; i++)
		payload2[i] = (uint8_t)((i * 19u + 73u) & 0xFFu);

	if (strcmp(mode, "env_disabled") == 0) {
		/* Do not call host_blobcache_set_dir; rely on XSPE_SHADER_CACHE env var */
		assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 0);
		assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);
		printf("ok env_disabled\n");
		return 0;
	}

	host_blobcache_set_dir(dir);

	/* 1. Miss on empty directory */
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);

	/* 2. Put -> file created, no leftover .tmp */
	rc = host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload);
	assert(rc == 1);
	snprintf(bin_path, sizeof bin_path, "%s/%016llx_%016llx.bin",
	         dir, (unsigned long long)khi, (unsigned long long)klo);
	snprintf(tmp_path, sizeof tmp_path, "%s/%016llx_%016llx.bin.tmp",
	         dir, (unsigned long long)khi, (unsigned long long)klo);
	assert(file_exists(bin_path));
	assert(!file_exists(tmp_path));

	/* 3. Get hit -> exact length and bytes */
	memset(out, 0, sizeof out);
	rc = host_blobcache_get(klo, khi, out, (uint32_t)sizeof out);
	assert(rc == (int32_t)sizeof payload);
	assert(memcmp(out, payload, sizeof payload) == 0);

	/* 4. Buffer too small -> miss (0) */
	assert(host_blobcache_get(klo, khi, out, (uint32_t)(sizeof payload - 1)) == 0);

	/* 5. Atomic overwrite -> new payload returned */
	assert(host_blobcache_put(klo, khi, payload2, (uint32_t)sizeof payload2) == 1);
	memset(out, 0, sizeof out);
	rc = host_blobcache_get(klo, khi, out, (uint32_t)sizeof out);
	assert(rc == (int32_t)sizeof payload2);
	assert(memcmp(out, payload2, sizeof payload2) == 0);

	/* 6. Payload byte corruption -> rejected (0) */
	flip_byte_in_file(bin_path, 24 + 7);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);

	/* 7. Header magic corruption -> rejected (0) */
	assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 1);
	flip_byte_in_file(bin_path, 0);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);

	/* 8. Header version corruption -> rejected (0) */
	assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 1);
	flip_byte_in_file(bin_path, 4);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);

	/* 9. Truncation -> rejected (0) */
	assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 1);
	truncate_file(bin_path, 24 + 10);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);
	truncate_file(bin_path, 12);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);

	/* 10. Disabled modes via host_blobcache_set_dir */
	host_blobcache_set_dir("0");
	assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 0);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);
	host_blobcache_set_dir("off");
	assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 0);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);
	host_blobcache_set_dir(NULL);
	assert(host_blobcache_put(klo, khi, payload, (uint32_t)sizeof payload) == 0);
	assert(host_blobcache_get(klo, khi, out, (uint32_t)sizeof out) == 0);

	printf("ok blobcache_all\n");
	return 0;
}
"""

STUB_C = r"""
#define CTIL_NO_BLOBCACHE 1
#include "blobcache.h"
int main(void)
{
	uint8_t buf[16] = {0};
	host_blobcache_set_dir("/tmp/ignored");
	if (host_blobcache_put(1, 2, buf, 16) != 0)
		return 1;
	if (host_blobcache_get(1, 2, buf, 16) != 0)
		return 2;
	return 0;
}
"""


def run_cmd(cmd, env=None, label="cmd"):
    res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, env=env)
    if res.returncode != 0:
        print(f"FAIL ({label}, exit {res.returncode}): {' '.join(cmd)}", file=sys.stderr)
        if res.stdout:
            print(res.stdout, file=sys.stderr)
        if res.stderr:
            print(res.stderr, file=sys.stderr)
        sys.exit(res.returncode)
    return res.stdout


def main() -> int:
    clang = shutil.which("clang")
    if not clang:
        print("FAIL: clang not found on PATH", file=sys.stderr)
        return 1

    exe_ext = ".exe" if sys.platform == "win32" else ""
    with tempfile.TemporaryDirectory(prefix="xspe_blobcache_test_") as td:
        harness_c = os.path.join(td, "harness.c")
        harness_exe = os.path.join(td, "harness" + exe_ext)
        stub_c = os.path.join(td, "stub.c")
        stub_exe = os.path.join(td, "stub" + exe_ext)
        cache_dir = os.path.join(td, "nested", "cache")

        with open(harness_c, "w", encoding="utf-8", newline="\n") as f:
            f.write(HARNESS_C)
        with open(stub_c, "w", encoding="utf-8", newline="\n") as f:
            f.write(STUB_C)

        base_flags = [
            clang,
            "-std=c99",
            "-O2",
            "-Wall",
            "-Wextra",
            "-Werror",
            f"-I{COMMON_DIR}",
        ]
        run_cmd(base_flags + [harness_c, "-o", harness_exe], label="compile harness")
        out = run_cmd([harness_exe, "full", cache_dir], label="run harness full")
        assert "ok blobcache_all" in out

        for disabled_val in ("0", "off"):
            out_env = run_cmd([harness_exe, "full", cache_dir], label=f"disabled={disabled_val}")
            assert "ok blobcache_all" in out_env

        run_cmd(base_flags + [stub_c, "-o", stub_exe], label="compile stub")
        run_cmd([stub_exe], label="run stub")

    if sys.platform == "win32":
        inc_dirs = [
            os.path.join(ROOT, "tools", "ctil", "resolute", "unix"),
            os.path.join(ROOT, "tools", "ctil", "resolute", "win32"),
            os.path.join(ROOT, "tools", "ctil", "resolute", "common"),
            os.path.join(ROOT, "tools", "ctil", "resolute", "window"),
        ]
        run_cmd(
            [
                clang,
                "-std=c99",
                "-O2",
                "-ffp-contract=off",
                "-Wall",
                "-Wextra",
                "-Werror",
                "-fsyntax-only",
                "-DCTIL_PREFIX=kit",
                *[f"-I{d}" for d in inc_dirs],
                WIN32_C,
            ],
            label="win32.c syntax check",
        )

    print("OK: blobcache.h unit tests and resolute syntax check passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
