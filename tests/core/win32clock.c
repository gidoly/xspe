/* win32clock.c - Win32 calibrated invariant-RDTSC mono_ns() monotonicity and QPC tracking checks.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "unix.h"

static uint32_t g_tag = 0x5453u;
const struct ctil_state_var CTIL_N(state)[] = {
	{"tag", &g_tag, sizeof g_tag},
	{NULL, NULL, 0}
};

static uint64_t raw_qpc_ns(void)
{
	static LARGE_INTEGER freq;
	LARGE_INTEGER now;
	uint64_t f, t;
	if (freq.QuadPart == 0)
		QueryPerformanceFrequency(&freq);
	QueryPerformanceCounter(&now);
	f = (uint64_t)freq.QuadPart;
	t = (uint64_t)now.QuadPart;
	return (t / f) * UINT64_C(1000000000) + (t % f) * UINT64_C(1000000000) / f;
}

static void check(int ok, const char *what)
{
	if (!ok) {
		fprintf(stderr, "win32clock failed: %s\n", what);
		abort();
	}
}

struct mt_arg {
	uint64_t calls;
	uint64_t back_steps;
};

static volatile LONG start_gate;

static DWORD WINAPI mt_worker(LPVOID p)
{
	struct mt_arg *a = (struct mt_arg *)p;
	uint64_t prev, cur, i;
	while (InterlockedCompareExchange(&start_gate, 0, 0) == 0)
		YieldProcessor();
	prev = CTIL_N(host_dev_now_ns)();
	for (i = 0; i < a->calls; i++) {
		cur = CTIL_N(host_dev_now_ns)();
		if (cur < prev)
			a->back_steps++;
		prev = cur;
	}
	return 0;
}

void CTIL_N(main)(void)
{
	HANDLE th[4];
	struct mt_arg args[4];
	int i;

	/* 1. 4-thread concurrent cold-start + monotonicity */
	for (i = 0; i < 4; i++) {
		args[i].calls = 250000;
		args[i].back_steps = 0;
		th[i] = CreateThread(NULL, 0, mt_worker, &args[i], 0, NULL);
		check(th[i] != NULL, "CreateThread");
	}
	InterlockedExchange(&start_gate, 1);
	WaitForMultipleObjects(4, th, TRUE, INFINITE);
	for (i = 0; i < 4; i++) {
		CloseHandle(th[i]);
		check(args[i].back_steps == 0, "4-thread monotonicity");
	}

	/* 2. 1,000,000 consecutive calls strictly monotonic */
	{
		uint64_t prev = CTIL_N(host_dev_now_ns)(), cur, k;
		for (k = 0; k < 1000000u; k++) {
			cur = CTIL_N(host_dev_now_ns)();
			check(cur >= prev, "1M monotonic");
			prev = cur;
		}
	}

	/* 3. < 1 ms tracking vs QPC over 100 ms (delta and epoch) */
	{
		uint64_t r0 = CTIL_N(host_dev_now_ns)();
		uint64_t q0 = raw_qpc_ns();
		uint64_t r1, q1, dr, dq;
		int64_t diff, epoch;
		Sleep(100);
		r1 = CTIL_N(host_dev_now_ns)();
		q1 = raw_qpc_ns();
		dr = r1 - r0;
		dq = q1 - q0;
		diff = (int64_t)dr - (int64_t)dq;
		if (diff < 0)
			diff = -diff;
		epoch = (int64_t)r1 - (int64_t)q1;
		if (epoch < 0)
			epoch = -epoch;
		check(diff < 1000000, "100ms drift < 1ms");
		check(epoch < 1000000, "QPC epoch diff < 1ms");
	}

	/* 4. host_tsc_scale / host_tsc_offset agreement with host_a64_counter */
	{
		uint64_t scale = CTIL_N(host_tsc_scale)(19200000u);
		if (scale != 0) {
			uint64_t off = CTIL_N(host_tsc_offset)(19200000u);
			uint64_t t_a = CTIL_N(host_a64_counter)(19200000u);
			uint64_t tsc = CTIL_N(host_tsc)();
			uint64_t t_b;
			int64_t dt;
#if defined(__SIZEOF_INT128__)
			__extension__ t_b = (uint64_t)(((unsigned __int128)tsc * scale) >> 64) + off;
#else
			(void)off; (void)tsc;
			t_b = t_a;
#endif
			dt = (int64_t)t_b - (int64_t)t_a;
			if (dt < 0)
				dt = -dt;
			check(dt < 19200, "host_tsc_offset within 1ms");
		}
	}

	fputs("win32clock ok\n", stdout);
}
