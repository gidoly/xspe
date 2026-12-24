/* win32_unicode.c - Win32 UTF-8 CLI argv and Unicode host path open tests.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Checks:
 *   1. Pure parser unit tests on win32_parse_cmdline_utf8(): quoted/unquoted argv[0],
 *      backslash/quote escaping, empty arguments, Latin-1 (é), en-dash (–), CJK, and
 *      supplementary-plane surrogate pairs.
 *   2. End-to-end child process test: creates real temp files with 'é', en-dash '–',
 *      and CJK characters in their names, spawns this binary via CreateProcessW(), and
 *      verifies that win32_utf8_argv() recovers the exact UTF-8 paths and opens every
 *      file via MultiByteToWideChar(CP_UTF8) + CreateFileW() with the expected payload.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

#include "ctilrt.h"
#include "utf8argv.h"

const struct ctil_state_var wuni_state[] = {{0}};
extern uint32_t wuni_host_file_drives(void);

static int failed;

static void check(const char *what, int ok, const char *detail)
{
	printf("%s %s: %s\n", ok ? "ok" : "FAIL", what, detail);
	if (!ok)
		failed = 1;
}

static void test_parser(void)
{
	int argc = 0;
	char **argv = NULL;
	/* Program with space + Unicode args: Pokémon (é=U+00E9), en-dash (–=U+2013),
	 * CJK (マリオ桜龙), escaped quote, doubled backslash before quote, empty arg. */
	const wchar_t *cmd =
	    L"\"C:\\Program Files\\xspe\\kit.exe\" "
	    L"\"D:\\ROMs\\Pok\x00E9mon \x2013 \x30DE\x30EA\x30AA\x685C\x9F99.nsp\" "
	    L"a\\\"b "
	    L"\"c\\\\\" "
	    L"\"\" "
	    L"\"d\"\"e\" "
	    L"\xD83D\xDE80";

	const char *want1 = "D:\\ROMs\\Pok\xC3\xA9mon \xE2\x80\x93 \xE3\x83\x9E\xE3\x83\xAA\xE3\x82\xAA\xE6\xA1\x9C\xE9\xBE\x99.nsp";
	const char *want6 = "\xF0\x9F\x9A\x80"; /* U+1F680 ROCKET */

	if (!win32_parse_cmdline_utf8(cmd, &argc, &argv)) {
		check("parse_cmdline_utf8", 0, "returned 0");
		return;
	}
	check("argc", argc == 7, argc == 7 ? "7" : "wrong count");
	if (argc == 7) {
		check("argv[0]", strcmp(argv[0], "C:\\Program Files\\xspe\\kit.exe") == 0, argv[0]);
		check("argv[1] unicode", strcmp(argv[1], want1) == 0, argv[1]);
		check("argv[2] escaped quote", strcmp(argv[2], "a\"b") == 0, argv[2]);
		check("argv[3] trailing backslash", strcmp(argv[3], "c\\") == 0, argv[3]);
		check("argv[4] empty arg", strcmp(argv[4], "") == 0, argv[4]);
		check("argv[5] doubled quote", strcmp(argv[5], "d\"e") == 0, argv[5]);
		check("argv[6] surrogate pair", strcmp(argv[6], want6) == 0, argv[6]);
	}
	win32_free_utf8_argv(argc, argv);
}

static int run_child(int argc, char **argv)
{
	int i;
	if (argc < 3) {
		fprintf(stderr, "child: expected paths, got argc=%d\n", argc);
		return 2;
	}
	for (i = 2; i < argc; i++) {
		wchar_t wpath[1024];
		HANDLE h;
		char buf[32];
		DWORD got = 0;
		int wn = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, argv[i], -1, wpath,
					     (int)(sizeof wpath / sizeof wpath[0]));
		if (wn <= 0) {
			fprintf(stderr, "child: arg %d invalid UTF-8\n", i);
			return 3;
		}
		h = CreateFileW(wpath, GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
		if (h == INVALID_HANDLE_VALUE) {
			fprintf(stderr, "child: CreateFileW failed for arg %d (err=%lu)\n", i,
				(unsigned long)GetLastError());
			return 4;
		}
		if (!ReadFile(h, buf, 4, &got, NULL) || got != 4 || memcmp(buf, "XSPE", 4) != 0) {
			CloseHandle(h);
			fprintf(stderr, "child: ReadFile payload mismatch for arg %d\n", i);
			return 5;
		}
		CloseHandle(h);
	}
	return 0;
}

static void test_child_process(void)
{
	wchar_t tmp[MAX_PATH], dir[MAX_PATH], exe[MAX_PATH];
	wchar_t paths[3][MAX_PATH];
	const wchar_t *names[3] = {
		L"Pok\x00E9mon.bin",
		L"Game \x2013 Test.bin",
		L"\x30DE\x30EA\x30AA\x685C\x9F99.bin"
	};
	wchar_t cmd[4096];
	STARTUPINFOW si;
	PROCESS_INFORMATION pi;
	DWORD rc = 1;
	int i, created = 0;

	if (GetTempPathW(MAX_PATH, tmp) == 0) {
		check("GetTempPathW", 0, "failed");
		return;
	}
	_snwprintf(dir, MAX_PATH, L"%sxspe_win32_uni_%lu", tmp, (unsigned long)GetCurrentProcessId());
	dir[MAX_PATH - 1] = L'\0';
	if (!CreateDirectoryW(dir, NULL)) {
		check("CreateDirectoryW", 0, "failed");
		return;
	}

	for (i = 0; i < 3; i++) {
		HANDLE h;
		DWORD wrote = 0;
		_snwprintf(paths[i], MAX_PATH, L"%s\\%s", dir, names[i]);
		paths[i][MAX_PATH - 1] = L'\0';
		h = CreateFileW(paths[i], GENERIC_WRITE, 0, NULL, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
		if (h == INVALID_HANDLE_VALUE || !WriteFile(h, "XSPE", 4, &wrote, NULL) || wrote != 4) {
			if (h != INVALID_HANDLE_VALUE)
				CloseHandle(h);
			check("create unicode temp file", 0, "failed");
			goto cleanup;
		}
		CloseHandle(h);
		created++;
	}

	if (GetModuleFileNameW(NULL, exe, MAX_PATH) == 0) {
		check("GetModuleFileNameW", 0, "failed");
		goto cleanup;
	}
	_snwprintf(cmd, sizeof cmd / sizeof cmd[0], L"\"%s\" --child \"%s\" \"%s\" \"%s\"", exe, paths[0], paths[1],
		   paths[2]);
	cmd[(sizeof cmd / sizeof cmd[0]) - 1] = L'\0';

	memset(&si, 0, sizeof si);
	si.cb = sizeof si;
	memset(&pi, 0, sizeof pi);
	if (!CreateProcessW(exe, cmd, NULL, NULL, FALSE, 0, NULL, NULL, &si, &pi)) {
		check("CreateProcessW", 0, "failed");
		goto cleanup;
	}
	WaitForSingleObject(pi.hProcess, 10000);
	GetExitCodeProcess(pi.hProcess, &rc);
	CloseHandle(pi.hThread);
	CloseHandle(pi.hProcess);
	check("child opened é / – / CJK files", rc == 0, rc == 0 ? "rc=0" : "child failed");

cleanup:
	for (i = 0; i < created; i++)
		DeleteFileW(paths[i]);
	RemoveDirectoryW(dir);
}

static void test_logical_drives(void)
{
	uint32_t mask = wuni_host_file_drives();
	DWORD raw = GetLogicalDrives() & 0x3ffffffu;
	wchar_t tmp[MAX_PATH];
	check("host_file_drives non-zero", mask != 0, mask != 0 ? "ok" : "0");
	check("host_file_drives matches GetLogicalDrives", mask == (uint32_t)raw,
	      mask == (uint32_t)raw ? "matches" : "mismatch");
	if (GetTempPathW(MAX_PATH, tmp) >= 2 && tmp[1] == L':') {
		wchar_t ch = tmp[0];
		int idx = (ch >= L'A' && ch <= L'Z') ? (int)(ch - L'A')
			  : (ch >= L'a' && ch <= L'z') ? (int)(ch - L'a') : -1;
		check("temp drive bit present in host_file_drives", idx >= 0 && ((mask >> idx) & 1u) != 0,
		      idx >= 0 ? "present" : "invalid drive");
	}
}

int main(int argc, char **argv)
{
	win32_utf8_argv(&argc, &argv);
	if (argc >= 2 && strcmp(argv[1], "--child") == 0)
		return run_child(argc, argv);
	test_parser();
	test_child_process();
	test_logical_drives();
	return failed ? 1 : 0;
}
