/* vk_replay.c - standalone CLI for replaying pipeline records ([SCARLETNX] tests/vk_pipeline_replay.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 *
 * Usage: vk_replay RECORD
 *   Exit 0 when the driver created the recorded graphics pipelines, 3 when it
 *   returned a negative VkResult, 1 when the record could not be read/replayed,
 *   2 on invalid command line.
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif

#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "pipeline_record.h"
#include "pipeline_record_fs.h"

#ifdef _WIN32
static LONG WINAPI replay_crashed(EXCEPTION_POINTERS *e)
{
	void *pc = e->ExceptionRecord->ExceptionAddress;
	HMODULE m = NULL;
	char name[MAX_PATH] = "an unknown module";
	const char *leaf = name, *p;
	if (GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
		    (LPCSTR)pc, &m))
		GetModuleFileNameA(m, name, sizeof name);
	for (p = name; *p; p++)
		if (*p == '\\' || *p == '/')
			leaf = p + 1;
	fprintf(stderr, "vk_replay: crashed (exception %#lx) in %s +%llx\n",
		(unsigned long)e->ExceptionRecord->ExceptionCode, leaf,
		(unsigned long long)((uintptr_t)pc - (uintptr_t)m));
	fflush(stderr);
	return EXCEPTION_CONTINUE_SEARCH;
}
#else
static void replay_crashed(int sig)
{
	static const char line[] = "vk_replay: crashed (a signal) while the driver made the record's objects\n";
	if (write(2, line, sizeof line - 1) < 0) {
		/* ignore */
	}
	signal(sig, SIG_DFL);
	raise(sig);
}
#endif

int main(int argc, char **argv)
{
	static const char usage[] =
		"usage: vk_replay RECORD\n"
		"  makes again the graphics pipelines of the record in the folder RECORD "
		"(KIT_VK_PIPELINE_RECORDS=DIR keeps each in DIR/<run>-<n>), on a device made as its device.txt says\n";
	VkResult made = VK_SUCCESS;
	char why[1024];

	if (argc == 2 && (!strcmp(argv[1], "--help") || !strcmp(argv[1], "-h"))) {
		fputs(usage, stdout);
		return 0;
	}
	if (argc != 2 || argv[1][0] == '-') {
		if (argc == 2)
			fprintf(stderr, "vk_replay: unknown option: %s\n", argv[1]);
		fputs(usage, stderr);
		return 2;
	}
	if (!rec_is_dir(argv[1])) {
		fprintf(stderr, "vk_replay: %s is no folder\n", argv[1]);
		return 1;
	}
#ifdef _WIN32
	SetUnhandledExceptionFilter(replay_crashed);
#else
	signal(SIGSEGV, replay_crashed);
	signal(SIGBUS, replay_crashed);
	signal(SIGILL, replay_crashed);
#endif
	if (vk_pipeline_replay(VK_NULL_HANDLE, argv[1], &made, why, sizeof why)) {
		fprintf(stderr, "vk_replay: %s: %s\n", argv[1], why);
		return 1;
	}
	printf("vk_replay: %s: the driver answered %s (%d)\n", argv[1], rec_vk_result_str(made), (int)made);
	return made >= 0 ? 0 : 3;
}
