/* nt_raw.c - functional test and optional microbenchmark for Windows nt_raw (tools/ctil/resolute/win32/nt_raw.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Functional checks:
 *   1. ntdll.dll dynamic resolution (NtAlertThreadByThreadId, NtWaitForAlertByThreadId, NtWaitForMultipleObjects).
 *   2. Simulated older-Windows fallback when NtAlertThreadByThreadId is absent (clean -2 refusal on alert calls,
 *      while NtWaitForMultipleObjects remains available).
 *   3. NtWaitForAlertByThreadId + NtAlertThreadByThreadId: poll timeout, pre-queued alert, cross-thread wake,
 *      and timed wait never returning early.
 *   4. NtWaitForMultipleObjects: auto-reset & manual-reset events, 4-object WAIT_ANY across slots 0..3,
 *      4-object WAIT_ALL atomic consumption (partial set leaves events intact; full set consumes all 4),
 *      and 1 ms relative timeout never returning early.
 *
 * Pass --bench to also print unedited no-sleep + cross-thread wake latency distributions (median, p99).
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "nt_raw.h"

static int failed;

static void check(const char *what, int ok)
{
	if (!ok) {
		fprintf(stderr, "FAIL: %s\n", what);
		failed = 1;
	}
}

static uint64_t now_ns(void)
{
	static LARGE_INTEGER freq;
	LARGE_INTEGER now;
	if (freq.QuadPart == 0)
		QueryPerformanceFrequency(&freq);
	QueryPerformanceCounter(&now);
	return (uint64_t)(now.QuadPart / freq.QuadPart) * 1000000000ull +
	       (uint64_t)(now.QuadPart % freq.QuadPart) * 1000000000ull / (uint64_t)freq.QuadPart;
}

/* ---- 1 & 2. Resolution & older-Windows refusal/fallback ---- */

static void test_fallback(const struct ctil_nt_raw_api *live)
{
	struct ctil_nt_raw_api old_win = *live;
	HANDLE ev;
	uint32_t idx = 99;

	/* Simulate Windows 7 / Vista without NtAlertThreadByThreadId */
	old_win.p_alert_tid = NULL;
	old_win.avail_alert = 0;

	check("fallback: alert_avail is 0", ctil_nt_raw_alert_avail(&old_win) == 0);
	check("fallback: full avail is 0", ctil_nt_raw_avail(&old_win) == 0);
	check("fallback: alert refuses (-2)", ctil_nt_raw_alert(&old_win, GetCurrentThreadId()) == -2);
	check("fallback: wait_alert refuses (-2)", ctil_nt_raw_wait_alert(&old_win, NULL, 0) == -2);
	check("fallback: wait_multi still available", ctil_nt_raw_wait_multi_avail(&old_win) == 1);

	ev = CreateEventW(NULL, FALSE, TRUE, NULL);
	check("fallback: create event", ev != NULL);
	if (ev) {
		check("fallback: wait_multiple still works",
		      ctil_nt_raw_wait_multiple(&old_win, &ev, 1, 0, 0, &idx) == 0 && idx == 0);
		CloseHandle(ev);
	}
}

/* ---- 3. NtAlertThreadByThreadId / NtWaitForAlertByThreadId ---- */

struct alert_ctx {
	const struct ctil_nt_raw_api *api;
	DWORD target_tid;
	volatile LONG ready;
};

static DWORD WINAPI alert_worker(LPVOID arg)
{
	struct alert_ctx *c = (struct alert_ctx *)arg;
	Sleep(2);
	InterlockedExchange(&c->ready, 1);
	ctil_nt_raw_alert(c->api, c->target_tid);
	return 0;
}

static void test_alert(const struct ctil_nt_raw_api *api)
{
	struct alert_ctx ctx;
	HANDLE th;
	uint64_t t0, dt;

	if (!ctil_nt_raw_alert_avail(api)) {
		printf("nt_raw: NtAlertThreadByThreadId unavailable on this Windows build, skipping live alert test\n");
		return;
	}

	/* Drain any stale alert on this thread first */
	(void)ctil_nt_raw_wait_alert(api, NULL, 0);

	/* Poll with no pending alert returns -1 (timeout) */
	check("alert: empty poll timeout", ctil_nt_raw_wait_alert(api, NULL, 0) == -1);

	/* Pre-queued alert to self is consumed immediately by wait_alert */
	check("alert: self alert succeeds", ctil_nt_raw_alert(api, GetCurrentThreadId()) == 0);
	check("alert: pre-queued wait succeeds", ctil_nt_raw_wait_alert(api, NULL, 0) == 0);
	check("alert: consumed after wait", ctil_nt_raw_wait_alert(api, NULL, 0) == -1);

	/* Cross-thread alert wake */
	ctx.api = api;
	ctx.target_tid = GetCurrentThreadId();
	ctx.ready = 0;
	th = CreateThread(NULL, 0, alert_worker, &ctx, 0, NULL);
	check("alert: create worker thread", th != NULL);
	if (th) {
		check("alert: cross-thread wake succeeds",
		      ctil_nt_raw_wait_alert(api, (void *)&ctx.ready, 5000000ull) == 0);
		check("alert: worker signaled before wake", InterlockedCompareExchange(&ctx.ready, 0, 0) == 1);
		WaitForSingleObject(th, INFINITE);
		CloseHandle(th);
	}

	/* 1 ms timed alert wait does not return early */
	t0 = now_ns();
	check("alert: 1 ms timeout returns -1", ctil_nt_raw_wait_alert(api, NULL, 1000ull) == -1);
	dt = now_ns() - t0;
	check("alert: 1 ms timeout elapsed >= 500 us", dt >= 500000ull);
}

/* ---- 4. NtWaitForMultipleObjects ---- */

static void test_wait_multiple(const struct ctil_nt_raw_api *api)
{
	HANDLE ev_auto, ev_man, evs[4];
	uint32_t idx = 99;
	int i;
	uint64_t t0, dt;

	ev_auto = CreateEventW(NULL, FALSE, FALSE, NULL);
	check("multi: create auto event", ev_auto != NULL);
	if (ev_auto) {
		check("multi: auto unsignaled poll timeout",
		      ctil_nt_raw_wait_multiple(api, &ev_auto, 1, 0, 0, &idx) == -1);
		check("multi: auto set", SetEvent(ev_auto) != 0);
		check("multi: auto wait succeeds",
		      ctil_nt_raw_wait_multiple(api, &ev_auto, 1, 0, 0, &idx) == 0 && idx == 0);
		check("multi: auto reset after wait",
		      ctil_nt_raw_wait_multiple(api, &ev_auto, 1, 0, 0, &idx) == -1);
		CloseHandle(ev_auto);
	}

	ev_man = CreateEventW(NULL, TRUE, FALSE, NULL);
	check("multi: create manual event", ev_man != NULL);
	if (ev_man) {
		check("multi: manual unsignaled poll timeout",
		      ctil_nt_raw_wait_multiple(api, &ev_man, 1, 0, 0, &idx) == -1);
		check("multi: manual set", SetEvent(ev_man) != 0);
		check("multi: manual first wait succeeds",
		      ctil_nt_raw_wait_multiple(api, &ev_man, 1, 0, 0, &idx) == 0 && idx == 0);
		check("multi: manual stays signaled",
		      ctil_nt_raw_wait_multiple(api, &ev_man, 1, 0, 0, &idx) == 0 && idx == 0);
		check("multi: manual reset", ResetEvent(ev_man) != 0);
		check("multi: manual cleared after reset",
		      ctil_nt_raw_wait_multiple(api, &ev_man, 1, 0, 0, &idx) == -1);
		CloseHandle(ev_man);
	}

	for (i = 0; i < 4; i++) {
		evs[i] = CreateEventW(NULL, FALSE, FALSE, NULL);
		check("multi: create 4-slot event", evs[i] != NULL);
	}
	if (evs[0] && evs[1] && evs[2] && evs[3]) {
		/* 4-object WAIT_ANY across slots 0..3 */
		for (i = 0; i < 4; i++) {
			check("multi: wait_any set slot", SetEvent(evs[i]) != 0);
			idx = 99;
			check("multi: wait_any returns exact slot",
			      ctil_nt_raw_wait_multiple(api, evs, 4, 0, 0, &idx) == 0 && idx == (uint32_t)i);
			check("multi: wait_any consumed",
			      ctil_nt_raw_wait_multiple(api, evs, 4, 0, 0, &idx) == -1);
		}

		/* 4-object WAIT_ALL atomic consumption */
		SetEvent(evs[0]);
		SetEvent(evs[1]);
		SetEvent(evs[2]);
		check("multi: wait_all partial times out",
		      ctil_nt_raw_wait_multiple(api, evs, 4, 1, 0, &idx) == -1);
		/* Partial timeout must NOT have consumed evs[0..2] */
		SetEvent(evs[3]);
		idx = 99;
		check("multi: wait_all full succeeds",
		      ctil_nt_raw_wait_multiple(api, evs, 4, 1, 0, &idx) == 0 && idx == 0);
		check("multi: wait_all consumed all 4",
		      ctil_nt_raw_wait_multiple(api, evs, 4, 0, 0, &idx) == -1);

		/* 1 ms relative timeout */
		t0 = now_ns();
		check("multi: 1 ms timeout returns -1",
		      ctil_nt_raw_wait_multiple(api, evs, 4, 0, 1000ull, &idx) == -1);
		dt = now_ns() - t0;
		check("multi: 1 ms timeout elapsed >= 500 us", dt >= 500000ull);
	}
	for (i = 0; i < 4; i++) {
		if (evs[i])
			CloseHandle(evs[i]);
	}
}

/* ---- Optional --bench ---- */

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y ? 1 : 0;
}

struct bench_wake_ctx {
	const struct ctil_nt_raw_api *api;
	HANDLE go;
	HANDLE done;
	HANDLE evs[4];
	HANDLE sem;
	volatile LONG stop;
	DWORD waiter_tid;
	volatile uint64_t t_send;
	volatile int mode; /* 0 = alert, 1 = wait_any, 2 = wait_all, 3 = sem_wake */
};

static DWORD WINAPI bench_waker_thread(LPVOID param)
{
	struct bench_wake_ctx *c = (struct bench_wake_ctx *)param;
	for (;;) {
		WaitForSingleObject(c->go, INFINITE);
		if (InterlockedCompareExchange(&c->stop, 0, 0))
			break;
		c->t_send = now_ns();
		if (c->mode == 0) {
			ctil_nt_raw_alert(c->api, c->waiter_tid);
		} else if (c->mode == 1) {
			SetEvent(c->evs[2]);
		} else if (c->mode == 2) {
			SetEvent(c->evs[0]);
			SetEvent(c->evs[1]);
			SetEvent(c->evs[2]);
			SetEvent(c->evs[3]);
		} else {
			ReleaseSemaphore(c->sem, 1, NULL);
		}
		WaitForSingleObject(c->done, INFINITE);
	}
	return 0;
}

static void run_bench(const struct ctil_nt_raw_api *api)
{
	enum { N = 1000, NW = 400 };
	uint64_t samples[N];
	HANDLE ev = CreateEventW(NULL, TRUE, TRUE, NULL);
	uint32_t idx = 0;
	int i;

	if (ev) {
		for (i = 0; i < 64; i++)
			ctil_nt_raw_wait_multiple(api, &ev, 1, 0, 0, &idx);
		for (i = 0; i < N; i++) {
			uint64_t t0 = now_ns();
			ctil_nt_raw_wait_multiple(api, &ev, 1, 0, 0, &idx);
			samples[i] = now_ns() - t0;
		}
		qsort(samples, N, sizeof samples[0], cmp_u64);
		printf("nt_raw_wait_any_1_nosleep: med %" PRIu64 " ns, p99 %" PRIu64 " ns\n",
		       samples[N / 2], samples[(N * 99) / 100]);
		CloseHandle(ev);
	}

	{
		struct bench_wake_ctx ctx;
		HANDLE th;
		int mode;
		memset(&ctx, 0, sizeof ctx);
		ctx.api = api;
		ctx.waiter_tid = GetCurrentThreadId();
		ctx.go = CreateEventW(NULL, FALSE, FALSE, NULL);
		ctx.done = CreateEventW(NULL, FALSE, FALSE, NULL);
		ctx.sem = CreateSemaphoreW(NULL, 0, 1024, NULL);
		for (i = 0; i < 4; i++)
			ctx.evs[i] = CreateEventW(NULL, FALSE, FALSE, NULL);
		th = (ctx.go && ctx.done && ctx.sem && ctx.evs[0] && ctx.evs[1] && ctx.evs[2] && ctx.evs[3])
			? CreateThread(NULL, 0, bench_waker_thread, &ctx, 0, NULL) : NULL;
		if (th) {
			for (mode = 0; mode < 4; mode++) {
				if (mode == 0 && !ctil_nt_raw_alert_avail(api))
					continue;
				ctx.mode = mode;
				for (i = 0; i < 32 + NW; i++) {
					uint64_t dt;
					SetEvent(ctx.go);
					if (mode == 0)
						ctil_nt_raw_wait_alert(api, (void *)&ctx.waiter_tid, 5000000ull);
					else if (mode == 1)
						ctil_nt_raw_wait_multiple(api, ctx.evs, 4, 0, 5000000ull, &idx);
					else if (mode == 2)
						ctil_nt_raw_wait_multiple(api, ctx.evs, 4, 1, 5000000ull, &idx);
					else
						ctil_nt_raw_wait_multiple(api, &ctx.sem, 1, 0, 5000000ull, &idx);
					dt = now_ns() - ctx.t_send;
					SetEvent(ctx.done);
					if (i >= 32)
						samples[i - 32] = dt;
				}
				qsort(samples, NW, sizeof samples[0], cmp_u64);
				printf("nt_raw_%s: med %" PRIu64 " ns, p99 %" PRIu64 " ns\n",
				       mode == 0 ? "alert_wake" : mode == 1 ? "wait_any_4" : mode == 2 ? "wait_all_4" : "sem_wake",
				       samples[NW / 2], samples[(NW * 99) / 100]);
			}
			InterlockedExchange(&ctx.stop, 1);
			SetEvent(ctx.go);
			WaitForSingleObject(th, 5000);
			CloseHandle(th);
		}
		if (ctx.go) CloseHandle(ctx.go);
		if (ctx.done) CloseHandle(ctx.done);
		if (ctx.sem) CloseHandle(ctx.sem);
		for (i = 0; i < 4; i++)
			if (ctx.evs[i]) CloseHandle(ctx.evs[i]);
	}
}

int main(int argc, char **argv)
{
	const struct ctil_nt_raw_api *api = ctil_nt_raw_get();
	int bench = (argc > 1 && strcmp(argv[1], "--bench") == 0);

	check("resolve: NtWaitForMultipleObjects resolved", ctil_nt_raw_wait_multi_avail(api) == 1);
	if (!ctil_nt_raw_wait_multi_avail(api)) {
		fprintf(stderr, "nt_raw: ntdll.dll NtWaitForMultipleObjects unavailable\n");
		return 1;
	}

	test_fallback(api);
	test_alert(api);
	test_wait_multiple(api);

	if (bench)
		run_bench(api);

	if (failed) {
		fprintf(stderr, "hostisa_nt_raw: FAIL\n");
		return 1;
	}
	printf("hostisa_nt_raw: PASS (alert=%d, wait_multi=%d)\n",
	       ctil_nt_raw_alert_avail(api), ctil_nt_raw_wait_multi_avail(api));
	return 0;
}
