/* framewait.h - the Win32 frame's one deadline wait, driven by the build's command-ISA table (docs/hostisa.md).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by win32.c (and standalone tests in tests/hostisa/). Mirrors tools/ctil/resolute/unix/framewait.h
 * over Win32 waitable timers and WaitForMultipleObjectsEx:
 *   - CreateWaitableTimerExW(..., CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS) on Windows 10 1803+;
 *   - falls back cleanly to CreateWaitableTimerW (with timeBeginPeriod(1) when winmm.dll is available) if
 *     CREATE_WAITABLE_TIMER_HIGH_RESOLUTION is absent or refused;
 *   - refuses cleanly by name on stderr and disables the frame table (host_frame_on() == 0) if no timer can be made.
 *
 * Monotonic time uses QueryPerformanceCounter nanoseconds, matching win32.c's host_real_usec and winwin.c's
 * SyncQPCTime conversion.
 */
#ifndef CTIL_WIN32_FRAMEWAIT_H
#define CTIL_WIN32_FRAMEWAIT_H

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "hostframe.h"
#include "setting.h"
#ifdef CTIL_WAIT_NT_RAW
#include "nt_raw.h"
#endif

#ifndef CREATE_WAITABLE_TIMER_HIGH_RESOLUTION
#define CREATE_WAITABLE_TIMER_HIGH_RESOLUTION 0x00000002u
#endif
#ifndef TIMER_ALL_ACCESS
#define TIMER_ALL_ACCESS 0x001F0003u
#endif

#ifdef CTIL_HOSTISA_TABLE
#include CTIL_HOSTISA_TABLE
#else
#define HOSTISA_KIT 0
#define HOSTISA_VBLANK 0
#define HOSTISA_REFRESH_NS 16666667ull
#define HOSTISA_REAL_LATCH_VERIFIED 0
enum { HA_VBLANK, HA_COMPLETION, HA_PACE };
enum { HW_BLOCK, HW_HELPER, HW_FIBER, HW_POLL, HW_MUX };
struct hostisa_row { unsigned char anchor, way, mix_after; unsigned long long guest_ns, rest_ns, latch_ns, margin_ns; };
static const struct hostisa_row hostisa_rows[2] = {
	{ HA_PACE, HW_HELPER, 0, 0, 0, 0, 0 }, { HA_PACE, HW_HELPER, 0, 0, 0, 0, 0 } };
#endif

#define HF_HANDLES 8
#define HF_STAMPS 32
#define HF_RING 4096

typedef HANDLE (WINAPI *hf_timer_ex_fn)(LPSECURITY_ATTRIBUTES, LPCWSTR, DWORD, DWORD);
typedef HANDLE (WINAPI *hf_timer_w_fn)(LPSECURITY_ATTRIBUTES, BOOL, LPCWSTR);
typedef UINT (WINAPI *hf_time_period_fn)(UINT);

static int hf_timer_resolved;
static hf_timer_ex_fn hf_create_timer_ex;
static hf_timer_w_fn hf_create_timer_w;

static struct {
	int on;                /* the table drives the run loop */
	int high_res;          /* 1: CREATE_WAITABLE_TIMER_HIGH_RESOLUTION active; 0: CreateWaitableTimerW fallback */
	int row;               /* hostisa_rows[row]: 0 fake/composited CRTC, 1 real display CRTC */
	int crtc_said;
	HANDLE timer;          /* waitable timer handle */
	HANDLE handles[HF_HANDLES];
	int nhandle;
	int period_set;        /* 1: timeBeginPeriod(1) acquired for CreateWaitableTimerW fallback */
	hf_time_period_fn p_end_period;
	void (*wake[4])(void); /* callbacks run at each wait wake and before sleeping */
	int nwake;
	/* vblank grid, monotonic QPC ns */
	uint64_t stamp[HF_STAMPS];
	uint32_t nstamp;
	uint64_t first_stamp, first_msc, last_stamp, last_msc, period, phase;
	/* frame state */
	uint64_t start;
	uint64_t aimed;
	uint64_t guest_ns;
	uint64_t seq;
	uint64_t prev_issue;
	/* statistics (KIT_FRAME_STATS) */
	int stats;
	uint64_t f_start[HF_RING], f_aim[HF_RING], f_issue[HF_RING], f_shown[HF_RING];
	uint64_t blocked_ns, asleep_ns, late, repeats, wakes;
} HF;

static uint64_t hf_now(void)
{
	static int qpc_ready;
	static uint64_t freq_cached, ns_mul;
	uint64_t f, mul, ticks;
	LARGE_INTEGER now;
	if (__builtin_expect(__atomic_load_n(&qpc_ready, __ATOMIC_ACQUIRE) != 2, 0)) {
		int expected = 0;
		if (__atomic_compare_exchange_n(&qpc_ready, &expected, 1, 0,
		                                __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)) {
			LARGE_INTEGER freq;
			QueryPerformanceFrequency(&freq);
			f = (uint64_t)freq.QuadPart;
			mul = (f != 0 && (1000000000ull % f) == 0) ? (1000000000ull / f) : 0;
			freq_cached = f;
			ns_mul = mul;
			__atomic_store_n(&qpc_ready, 2, __ATOMIC_RELEASE);
		} else {
			while (__atomic_load_n(&qpc_ready, __ATOMIC_ACQUIRE) != 2)
				Sleep(0);
		}
	}
	f = freq_cached;
	mul = ns_mul;
	if (__builtin_expect(f == 0, 0))
		return 0;
	QueryPerformanceCounter(&now);
	ticks = (uint64_t)now.QuadPart;
	if (__builtin_expect(mul != 0, 1))
		return ticks * mul;
	return (ticks / f) * 1000000000ull +
	       (ticks % f) * 1000000000ull / f;
}

/* ---- the presenters' side ---- */

void CTIL_N(frame_crtc)(int real)
{
	HF.row = real ? 1 : 0;
	HF.crtc_said = 1;
}

int CTIL_N(frame_way)(void)
{
	return HF.on ? hostisa_rows[HF.row].way : HW_HELPER;
}

int CTIL_N(frame_driven)(void) { return HF.on; }

void CTIL_N(frame_watch_fd)(int fd)
{
	(void)fd;
}

void CTIL_N(frame_watch_handle)(void *handle)
{
	HANDLE h = (HANDLE)handle;
	int i;
	if (!h || h == INVALID_HANDLE_VALUE || HF.nhandle >= HF_HANDLES)
		return;
	for (i = 0; i < HF.nhandle; i++)
		if (HF.handles[i] == h)
			return;
	HF.handles[HF.nhandle++] = h;
}

void CTIL_N(frame_unwatch_handle)(void *handle)
{
	HANDLE h = (HANDLE)handle;
	int i;
	for (i = 0; i < HF.nhandle; i++) {
		if (HF.handles[i] == h) {
			HF.handles[i] = HF.handles[--HF.nhandle];
			return;
		}
	}
}

void CTIL_N(frame_on_wake)(void (*fn)(void))
{
	if (fn && HF.nwake < 4)
		HF.wake[HF.nwake++] = fn;
}

void CTIL_N(frame_blocked)(uint64_t ns) { HF.blocked_ns += ns; }

uint64_t CTIL_N(frame_shown)(void)
{
	uint64_t s = HF.seq++, i = s % HF_RING, now = hf_now();
	if (!HF.on) {
		HF.f_start[i] = HF.prev_issue;
		HF.prev_issue = now;
	} else {
		HF.f_start[i] = HF.start;
	}
	HF.f_aim[i] = HF.aimed;
	HF.f_issue[i] = now;
	HF.f_shown[i] = 0;
	return s;
}

uint64_t CTIL_N(frame_next)(void) { return HF.seq; }

uint64_t CTIL_N(frame_aimed)(void) { return HF.aimed; }

/* Seed the vblank grid from a kernel vblank (D3DKMTWaitForVerticalBlankEvent) or DXGI GetFrameStatistics stamp
 * without tagging a particular frame sequence, and inspect the learned refresh period / phase (monotonic QPC ns). */
void CTIL_N(frame_vblank_seed)(uint64_t ns, uint64_t msc)
{
	CTIL_N(frame_vblank)(UINT64_MAX, ns, msc);
}

uint64_t CTIL_N(frame_vblank_period)(void) { return HF.period; }
uint64_t CTIL_N(frame_vblank_phase)(void) { return HF.phase; }

void CTIL_N(frame_vblank)(uint64_t seq, uint64_t ns, uint64_t msc)
{
	uint32_t k;
	if (seq < HF.seq && HF.seq - seq <= HF_RING && HF.f_shown[seq % HF_RING] == 0)
		HF.f_shown[seq % HF_RING] = ns;
	if (HF.nstamp == 0) {
		HF.first_stamp = ns;
		HF.first_msc = msc;
	} else if (msc > HF.first_msc && msc != HF.last_msc) {
		HF.period = (ns - HF.first_stamp) / (msc - HF.first_msc);
	} else if (msc == 0 && ns > HF.last_stamp) {
		uint64_t p = HF.period ? HF.period : HOSTISA_REFRESH_NS, d = ns - HF.first_stamp;
		uint64_t n = (d + p / 2) / p;
		if (n > 0)
			HF.period = d / n;
	}
	HF.last_stamp = ns;
	HF.last_msc = msc;
	HF.stamp[HF.nstamp % HF_STAMPS] = ns;
	HF.nstamp++;
	if (HF.period) {
		uint64_t best = ns, n = HF.nstamp < HF_STAMPS ? HF.nstamp : HF_STAMPS;
		for (k = 0; k < n; k++) {
			uint64_t s = HF.stamp[k];
			uint64_t m = (ns - s + HF.period / 2) / HF.period;
			uint64_t at = s + m * HF.period;
			if (at < best)
				best = at;
		}
		HF.phase = best;
	}
}

/* ---- the run loop's side (src/run/hosts.lisp) ---- */

static void hf_say(void);

static void hf_cleanup(void)
{
	if (HF.stats)
		hf_say();
	if (HF.timer) {
		CloseHandle(HF.timer);
		HF.timer = NULL;
	}
	if (HF.period_set && HF.p_end_period) {
		HF.p_end_period(1);
		HF.period_set = 0;
	}
}

static void hf_resolve_timers(void)
{
	HMODULE k32;
	FARPROC fp;
	if (hf_timer_resolved)
		return;
	hf_timer_resolved = 1;
	k32 = GetModuleHandleW(L"kernel32.dll");
	if (k32) {
		fp = GetProcAddress(k32, "CreateWaitableTimerExW");
		if (fp)
			memcpy(&hf_create_timer_ex, &fp, sizeof hf_create_timer_ex);
		fp = GetProcAddress(k32, "CreateWaitableTimerW");
		if (fp)
			memcpy(&hf_create_timer_w, &fp, sizeof hf_create_timer_w);
	}
}

static void hf_enable_1ms_period(void)
{
	HMODULE mm = GetModuleHandleW(L"winmm.dll");
	FARPROC fb, fe;
	hf_time_period_fn p_begin = NULL;
	if (!mm)
		mm = LoadLibraryW(L"winmm.dll");
	if (!mm)
		return;
	fb = GetProcAddress(mm, "timeBeginPeriod");
	fe = GetProcAddress(mm, "timeEndPeriod");
	if (fb)
		memcpy(&p_begin, &fb, sizeof p_begin);
	if (fe)
		memcpy(&HF.p_end_period, &fe, sizeof HF.p_end_period);
	if (p_begin && p_begin(1) == 0)
		HF.period_set = 1;
}

static void hf_open(void)
{
	const char *t = CTIL_N(setting)("FRAME_TABLE"), *c = CTIL_N(setting)("FRAME_CRTC"),
		   *s = CTIL_N(setting)("FRAME_STATS");
	DWORD err_ex = 0;
	int ex_tried = 0;
	HF.stats = s && *s && *s != '0';
	atexit(hf_cleanup);
	HF.guest_ns = hostisa_rows[0].guest_ns;
	if (!HOSTISA_KIT || (t && *t == '0'))
		return;
	if (c && !strcmp(c, "real"))
		CTIL_N(frame_crtc)(1);
	else if (c && !strcmp(c, "fake"))
		CTIL_N(frame_crtc)(0);

#ifdef CTIL_WAIT_NT_RAW
	if (!ctil_nt_raw_wait_multi_avail(ctil_nt_raw_get())) {
		fprintf(stderr, "frame: XSPE_WAIT_HOST is nt_raw, and this host refuses NtWaitForMultipleObjects (ntdll.dll): "
			"the frame table off, the run loop keeps pace-wait (KIT_FRAME_TABLE=0's order)\n");
		return;
	}
#endif

	hf_resolve_timers();
	if (hf_create_timer_ex) {
		ex_tried = 1;
		SetLastError(0);
		HF.timer = hf_create_timer_ex(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
		if (HF.timer) {
			HF.high_res = 1;
			HF.on = 1;
			return;
		}
		err_ex = GetLastError();
	}
	if (hf_create_timer_w) {
		SetLastError(0);
		HF.timer = hf_create_timer_w(NULL, FALSE, NULL);
		if (HF.timer) {
			hf_enable_1ms_period();
			fprintf(stderr, "frame: CreateWaitableTimerExW(HIGH_RESOLUTION) %s (%lu), "
				"falling back to CreateWaitableTimerW\n",
				ex_tried ? "failed" : "unavailable", (unsigned long)err_ex);
			HF.high_res = 0;
			HF.on = 1;
			return;
		}
		fprintf(stderr, "frame: XSPE_WAIT_HOST is %s, and this host refuses %s (error %lu): "
			"the frame table off, the run loop keeps pace-wait (KIT_FRAME_TABLE=0's order)\n",
#ifdef CTIL_WAIT_NT_RAW
			"nt_raw",
#else
			"native",
#endif
			"CreateWaitableTimerW", (unsigned long)GetLastError());
		return;
	}
	fprintf(stderr, "frame: XSPE_WAIT_HOST is %s, and this host refuses %s (error %lu): "
		"the frame table off, the run loop keeps pace-wait (KIT_FRAME_TABLE=0's order)\n",
#ifdef CTIL_WAIT_NT_RAW
		"nt_raw",
#else
		"native",
#endif
		ex_tried ? "CreateWaitableTimerExW" : "CreateWaitableTimerW",
		(unsigned long)(ex_tried ? err_ex : ERROR_PROC_NOT_FOUND));
}

uint32_t CTIL_N(host_frame_on)(void)
{
	static int opened;
	if (!opened) {
		opened = 1;
		hf_open();
	}
	return HF.on ? 1u : 0u;
}

static void hf_wakes(void)
{
	int i;
	for (i = 0; i < HF.nwake; i++)
		HF.wake[i]();
}

static void hf_wait_until(uint64_t deadline)
{
	for (;;) {
		uint64_t now = hf_now(), d;
		HANDLE objs[1u + HF_HANDLES];
		DWORD nobj = 0;
		LARGE_INTEGER due;
		int i;
		if (now >= deadline)
			return;
		d = deadline - now;
		due.QuadPart = -(LONGLONG)((d + 99ull) / 100ull);
		if (due.QuadPart == 0)
			due.QuadPart = -1;
		if (!SetWaitableTimer(HF.timer, &due, 0, NULL, NULL, FALSE)) {
			DWORD ms = (DWORD)(d / 1000000ull);
			Sleep(ms > 0 ? ms : 1u);
			HF.wakes++;
			continue;
		}
		objs[nobj++] = HF.timer;
		for (i = 0; i < HF.nhandle; i++)
			objs[nobj++] = HF.handles[i];
#ifdef CTIL_WAIT_NT_RAW
		{
			const struct ctil_nt_raw_api *api = ctil_nt_raw_get();
			uint32_t ready_idx = 0;
			int ntr = ctil_nt_raw_wait_multiple(api, objs, (uint32_t)nobj, 0, UINT64_MAX, &ready_idx);
			HF.wakes++;
			if (ntr == 0) {
				if (ready_idx == 0)
					continue;
				hf_wakes();
				continue;
			}
			if (ntr == -2) {
				int dropped = 0;
				uint32_t probe_idx = 0;
				for (i = 0; i < HF.nhandle; ) {
					if (ctil_nt_raw_wait_multiple(api, &HF.handles[i], 1, 0, 0, &probe_idx) == -2) {
						fprintf(stderr, "frame: wait on handle %p failed: the wait leaves it out\n",
							(void *)HF.handles[i]);
						HF.handles[i] = HF.handles[--HF.nhandle];
						dropped = 1;
					} else {
						i++;
					}
				}
				if (!dropped) {
					fprintf(stderr, "frame: NtWaitForMultipleObjects failed\n");
					return;
				}
				continue;
			}
			return;
		}
#else
		{
		DWORD r = WaitForMultipleObjectsEx(nobj, objs, FALSE, INFINITE, FALSE);
		HF.wakes++;
		if (r == WAIT_OBJECT_0)
			continue;
		if (r > WAIT_OBJECT_0 && r < WAIT_OBJECT_0 + nobj) {
			hf_wakes();
			continue;
		}
		if (r == WAIT_FAILED) {
			DWORD err = GetLastError();
			int dropped = 0;
			for (i = 0; i < HF.nhandle; ) {
				if (WaitForSingleObject(HF.handles[i], 0) == WAIT_FAILED) {
					fprintf(stderr, "frame: wait on handle %p failed (%lu): the wait leaves it out\n",
						(void *)HF.handles[i], (unsigned long)GetLastError());
					HF.handles[i] = HF.handles[--HF.nhandle];
					dropped = 1;
				} else {
					i++;
				}
			}
			if (!dropped) {
				fprintf(stderr, "frame: WaitForMultipleObjectsEx failed (%lu)\n", (unsigned long)err);
				return;
			}
			continue;
		}
		return;
		}
#endif
	}
}

static uint64_t hf_vblank_at(uint64_t t)
{
	uint64_t p = HF.period, k;
	if (!p || !HF.phase)
		return 0;
	if (t <= HF.phase)
		return HF.phase - ((HF.phase - t) / p) * p;
	k = (t - HF.phase + p - 1) / p;
	return HF.phase + k * p;
}

uint64_t CTIL_N(host_frame_wait)(uint64_t due_us)
{
	const struct hostisa_row *r = &hostisa_rows[HF.row];
	uint64_t now = hf_now(), t, start, lead, guest, due;
	uint64_t real_us = CTIL_N(host_real_usec)();
	if (!HF.on)
		return 0;
	fflush(stdout);
	if (HF.start) {
		guest = now - HF.start;
		if (guest > HF.guest_ns)
			HF.guest_ns = guest;
		else
			HF.guest_ns -= (HF.guest_ns - guest) / 8;
	}
	hf_wakes();
	due = due_us > real_us ? now + (due_us - real_us) * 1000ull : now;
	start = due;
	HF.aimed = 0;
	if (r->anchor == HA_VBLANK && HOSTISA_VBLANK) {
		uint64_t v;
		lead = HF.guest_ns + r->rest_ns;
		t = (due > now ? due : now) + lead;
		v = hf_vblank_at(t);
		if (v) {
			uint64_t last = HF.seq ? HF.f_aim[(HF.seq - 1) % HF_RING] : 0;
			if (last && v <= last + HF.period / 2)
				v = last + HF.period;
			HF.aimed = v;
			start = v - lead;
		}
	}
	if (start > now) {
		hf_wait_until(start);
		HF.asleep_ns += hf_now() - now;
	}
	HF.start = hf_now();
	return (HF.start - now) / 1000u;
}

static int hf_cmp(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y;
}

static void hf_say(void)
{
	static uint64_t lat[HF_RING];
	uint64_t n = 0, i, from = HF.seq > HF_RING ? HF.seq - HF_RING : 0, sum = 0, late = 0, shown_v = 0;
	for (i = from + 10; i < HF.seq; i++) {
		uint64_t k = i % HF_RING, end = HF.f_shown[k] ? HF.f_shown[k] : HF.f_issue[k];
		if (!HF.f_start[k] || end < HF.f_start[k])
			continue;
		if (HF.f_shown[k])
			shown_v++;
		if (HF.f_aim[k] && HF.f_shown[k] && HF.f_shown[k] > HF.f_aim[k] + HF.period / 2)
			late++;
		lat[n++] = end - HF.f_start[k];
		sum += end - HF.f_start[k];
	}
	if (!n) {
		fprintf(stderr, "frame: no frames measured\n");
		return;
	}
	qsort(lat, (size_t)n, sizeof lat[0], hf_cmp);
	fprintf(stderr, "frame: %s, row %s%s, %llu frames (%llu with a vblank's stamp): latency mean %.2f p50 %.2f p99 %.2f ms; "
		"late %llu; guest %.2f ms; period %.3f ms; blocked in the API %.1f ms; asleep by plan %.1f ms; wakes %llu\n",
		HF.on ? "table" : "no table", HF.row ? "real" : "fake", HF.crtc_said ? "" : " (assumed)",
		(unsigned long long)n, (unsigned long long)shown_v, (double)sum / (double)n / 1e6, (double)lat[n / 2] / 1e6,
		(double)lat[(n * 99) / 100] / 1e6, (unsigned long long)late, (double)HF.guest_ns / 1e6,
		(double)HF.period / 1e6, (double)HF.blocked_ns / 1e6, (double)HF.asleep_ns / 1e6,
		(unsigned long long)HF.wakes);
}

#endif
