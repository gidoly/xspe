/* framewait_win32.c - Win32 frame wait tests (tools/ctil/resolute/win32/framewait.h) with framekit.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Checks:
 *   1. Refusal when CreateWaitableTimerExW and CreateWaitableTimerW fail (child process): named refusal on stderr,
 *      host_frame_on() == 0, host_frame_wait returns 0 without sleeping.
 *   2. Fallback when CreateWaitableTimerExW(HIGH_RESOLUTION) fails (child process): falls back to CreateWaitableTimerW,
 *      logs fallback on stderr, host_frame_on() == 1, HF.high_res == 0, wait not early.
 *   3. Live high-resolution waits: 200 frames at 4.7 ms (0 early, median lateness < 2 ms), watched HANDLE event wake
 *      from another thread (< 2 ms median, 0 early), and closed HANDLE dropped cleanly without spinning.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CTIL_PREFIX t
#define CTIL_ENV_PREFIX "KIT_"
#include "ctilrt.h"
#include "setting.h"
/* the settings the run was given (setting.h): none, so the table is on, its phase automatic, no statistics */
const char *t_setting(const char *name)
{
	(void)name;
	return NULL;
}
uint64_t t_host_real_usec(void);

#ifndef CTIL_HOSTISA_TABLE
#define CTIL_HOSTISA_TABLE "framekit.h"
#endif
#include "framewait.h"

uint64_t t_host_real_usec(void)
{
	static uint64_t start;
	uint64_t us = hf_now() / 1000u;
	if (!start)
		start = us - 1u;
	return us - start;
}

static int failed;

static void check(const char *what, int ok, const char *detail)
{
	printf("%s %s: %s\n", ok ? "ok" : "FAIL", what, detail);
	if (!ok)
		failed = 1;
}

static int cmp64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y ? 1 : 0;
}

static HANDLE wake_ev;
static volatile uint64_t wrote_at, read_at;

static void drain(void)
{
	if (wake_ev && WaitForSingleObject(wake_ev, 0) == WAIT_OBJECT_0) {
		if (!read_at && wrote_at)
			read_at = hf_now();
		ResetEvent(wake_ev);
	}
}

static DWORD WINAPI writer(LPVOID arg)
{
	HANDLE t = CreateWaitableTimerExW(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
	(void)arg;
	if (t) {
		LARGE_INTEGER due;
		due.QuadPart = -20000LL; /* 2 ms */
		SetWaitableTimer(t, &due, 0, NULL, NULL, FALSE);
		WaitForSingleObject(t, INFINITE);
		CloseHandle(t);
	} else {
		Sleep(2);
	}
	wrote_at = hf_now();
	SetEvent(wake_ev);
	return 0;
}

static int64_t frame_after(uint64_t us)
{
	uint64_t real = t_host_real_usec(), due = hf_now() + us * 1000u;
	t_host_frame_wait(real + us);
	return (int64_t)(hf_now() - due);
}

#define EARLY(d) ((d) < -2000)

static HANDLE WINAPI mock_fail_ex(LPSECURITY_ATTRIBUTES sa, LPCWSTR name, DWORD flags, DWORD access)
{
	(void)sa;
	(void)name;
	(void)flags;
	(void)access;
	SetLastError(ERROR_INVALID_PARAMETER);
	return NULL;
}

static HANDLE WINAPI mock_fail_w(LPSECURITY_ATTRIBUTES sa, BOOL manual, LPCWSTR name)
{
	(void)sa;
	(void)manual;
	(void)name;
	SetLastError(ERROR_NOT_SUPPORTED);
	return NULL;
}

static int run_child_stderr(const wchar_t *arg, char *errbuf, size_t errcap, DWORD *out_exit)
{
	WCHAR exe[MAX_PATH], cmd[MAX_PATH + 64];
	SECURITY_ATTRIBUTES sa;
	HANDLE rd = NULL, wr = NULL;
	STARTUPINFOW si;
	PROCESS_INFORMATION pi;
	DWORD got = 0, total = 0;

	if (!GetModuleFileNameW(NULL, exe, MAX_PATH))
		return -1;
	swprintf(cmd, sizeof cmd / sizeof cmd[0], L"\"%ls\" %ls", exe, arg);
	memset(&sa, 0, sizeof sa);
	sa.nLength = sizeof sa;
	sa.bInheritHandle = TRUE;
	if (!CreatePipe(&rd, &wr, &sa, 0))
		return -1;
	SetHandleInformation(rd, HANDLE_FLAG_INHERIT, 0);

	memset(&si, 0, sizeof si);
	si.cb = sizeof si;
	si.dwFlags = STARTF_USESTDHANDLES;
	si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
	si.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
	si.hStdError = wr;
	memset(&pi, 0, sizeof pi);
	if (!CreateProcessW(NULL, cmd, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi)) {
		CloseHandle(rd);
		CloseHandle(wr);
		return -1;
	}
	CloseHandle(wr);
	while (total + 1 < (DWORD)errcap && ReadFile(rd, errbuf + total, (DWORD)errcap - 1u - total, &got, NULL) && got > 0)
		total += got;
	errbuf[total] = 0;
	CloseHandle(rd);
	WaitForSingleObject(pi.hProcess, INFINITE);
	GetExitCodeProcess(pi.hProcess, out_exit);
	CloseHandle(pi.hThread);
	CloseHandle(pi.hProcess);
	return 0;
}

int main(int argc, char **argv)
{
	enum { LATE = 200, WAKES = 20 };
	static uint64_t late[LATE], wake[WAKES];
	char errbuf[2048], line[256];
	DWORD rc = 1;
	uint64_t i, early = 0, waits0;
	int k;

	setvbuf(stdout, NULL, _IONBF, 0);
	if (argc > 1 && !strcmp(argv[1], "--mode=refuse")) {
		hf_timer_resolved = 1;
		hf_create_timer_ex = mock_fail_ex;
		hf_create_timer_w = mock_fail_w;
		return (t_host_frame_on() == 0 && t_host_frame_wait(t_host_real_usec() + 100000u) == 0) ? 0 : 2;
	}
	if (argc > 1 && !strcmp(argv[1], "--mode=fallback")) {
		HMODULE k32 = GetModuleHandleW(L"kernel32.dll");
		FARPROC fp = k32 ? GetProcAddress(k32, "CreateWaitableTimerW") : NULL;
		int64_t d;
		hf_timer_resolved = 1;
		hf_create_timer_ex = mock_fail_ex;
		if (fp)
			memcpy(&hf_create_timer_w, &fp, sizeof hf_create_timer_w);
		if (t_host_frame_on() != 1 || HF.high_res != 0)
			return 2;
		d = frame_after(20000u);
		return !EARLY(d) ? 0 : 3;
	}

	if (run_child_stderr(L"--mode=refuse", errbuf, sizeof errbuf, &rc) != 0) {
		check("refused: spawn child", 0, "CreateProcessW failed");
	} else {
		printf("refused: child said: %s", errbuf);
		check("refused: the table off, host_frame_on 0", rc == 0, errbuf);
		check("refused: names wait host and pace-wait fallback",
#ifdef CTIL_WAIT_NT_RAW
		      strstr(errbuf, "XSPE_WAIT_HOST is nt_raw, and this host refuses") != NULL &&
#else
		      strstr(errbuf, "XSPE_WAIT_HOST is native, and this host refuses") != NULL &&
#endif
		      strstr(errbuf, "the frame table off, the run loop keeps pace-wait") != NULL,
		      errbuf);
	}

	if (run_child_stderr(L"--mode=fallback", errbuf, sizeof errbuf, &rc) != 0) {
		check("fallback: spawn child", 0, "CreateProcessW failed");
	} else {
		printf("fallback: child said: %s", errbuf);
		check("fallback: CreateWaitableTimerW keeps table on and wait not early", rc == 0, errbuf);
		check("fallback: names CreateWaitableTimerExW fallback",
		      strstr(errbuf, "falling back to CreateWaitableTimerW") != NULL, errbuf);
	}

	wake_ev = CreateEventW(NULL, TRUE, FALSE, NULL);
	if (!wake_ev)
		return 1;
	t_frame_watch_handle(wake_ev);
	t_frame_on_wake(drain);
	check("the table drives the run", t_host_frame_on() == 1, "on");
	check("CreateWaitableTimerExW(HIGH_RESOLUTION) active", HF.high_res == 1, "high-res");
	check("frame_driven and frame_way", t_frame_driven() == 1 && t_frame_way() == HW_MUX, "HW_MUX");

	waits0 = HF.wakes;
	for (i = 0; i < LATE; i++) {
		int64_t d = frame_after(4700u);
		early += EARLY(d);
		late[i] = d > 0 ? (uint64_t)d : 0;
	}
	qsort(late, LATE, sizeof late[0], cmp64);
	snprintf(line, sizeof line, "median %llu ns, p99 %llu ns, %llu early, %.2f kernel waits a frame",
		 (unsigned long long)late[LATE / 2], (unsigned long long)late[(LATE * 99) / 100],
		 (unsigned long long)early, (double)(HF.wakes - waits0) / LATE);
	check("no frame starts before its due time", early == 0, line);
	check("the lateness's median under 2 ms", late[LATE / 2] < 2000000u, line);

	early = 0;
	for (k = 0; k < WAKES; k++) {
		HANDLE th;
		wrote_at = read_at = 0;
		ResetEvent(wake_ev);
		th = CreateThread(NULL, 0, writer, NULL, 0, NULL);
		early += EARLY(frame_after(20000u));
		WaitForSingleObject(th, INFINITE);
		CloseHandle(th);
		wake[k] = read_at && read_at >= wrote_at ? read_at - wrote_at : UINT64_MAX;
	}
	qsort(wake, WAKES, sizeof wake[0], cmp64);
	snprintf(line, sizeof line, "median %llu ns, slowest %llu ns, %llu frames early",
		 (unsigned long long)wake[WAKES / 2], (unsigned long long)wake[WAKES - 1],
		 (unsigned long long)early);
	check("a signaled handle wakes the wait, its median latency under 2 ms", wake[WAKES / 2] < 2000000u, line);
	check("a wake does not start the frame before its due time", early == 0, line);

	{
		HANDLE bad = CreateEventW(NULL, FALSE, FALSE, NULL), th;
		int64_t d;
		CloseHandle(bad);
		t_frame_watch_handle(bad);
		waits0 = HF.wakes;
		d = frame_after(10000u);
		snprintf(line, sizeof line, "%llu kernel waits, started %lld ns after due time, nhandle %d",
			 (unsigned long long)(HF.wakes - waits0), (long long)d, HF.nhandle);
		check("a closed handle: left out, no spin, frame not early",
		      (HF.wakes - waits0) <= 3 && !EARLY(d) && HF.nhandle == 1, line);
		wrote_at = read_at = 0;
		ResetEvent(wake_ev);
		th = CreateThread(NULL, 0, writer, NULL, 0, NULL);
		frame_after(20000u);
		WaitForSingleObject(th, INFINITE);
		CloseHandle(th);
		check("the watched event still wakes the wait", read_at != 0 && read_at >= wrote_at, "ok");
	}
	CloseHandle(wake_ev);

	/* Live D3DKMTWaitForVerticalBlankEvent + D3DKMTGetScanLine vblank grid seeding check */
	{
		typedef struct { WCHAR DeviceName[32]; UINT hAdapter; LUID AdapterLuid; UINT VidPnSourceId; } kmt_og;
		typedef struct { UINT hAdapter; UINT hDevice; UINT VidPnSourceId; } kmt_wv;
		typedef struct { UINT hAdapter; UINT VidPnSourceId; BOOLEAN InVerticalBlank; UINT ScanLine; } kmt_sl;
		typedef struct { UINT hAdapter; } kmt_cl;
		typedef LONG (WINAPI *fn_og)(kmt_og *);
		typedef LONG (WINAPI *fn_wv)(kmt_wv *);
		typedef LONG (WINAPI *fn_sl)(kmt_sl *);
		typedef LONG (WINAPI *fn_cl)(kmt_cl *);
		HMODULE gdi = GetModuleHandleW(L"gdi32.dll");
		fn_og p_og = gdi ? (fn_og)(void (*)(void))GetProcAddress(gdi, "D3DKMTOpenAdapterFromGdiDisplayName") : NULL;
		fn_wv p_wv = gdi ? (fn_wv)(void (*)(void))GetProcAddress(gdi, "D3DKMTWaitForVerticalBlankEvent") : NULL;
		fn_sl p_sl = gdi ? (fn_sl)(void (*)(void))GetProcAddress(gdi, "D3DKMTGetScanLine") : NULL;
		fn_cl p_cl = gdi ? (fn_cl)(void (*)(void))GetProcAddress(gdi, "D3DKMTCloseAdapter") : NULL;
		if (p_og && p_wv && p_sl && p_cl) {
			MONITORINFOEXW mi;
			POINT pt = { 0, 0 };
			kmt_og og;
			memset(&mi, 0, sizeof mi);
			mi.cbSize = sizeof mi;
			memset(&og, 0, sizeof og);
			if (GetMonitorInfoW(MonitorFromPoint(pt, MONITOR_DEFAULTTOPRIMARY), (MONITORINFO *)&mi)) {
				memcpy(og.DeviceName, mi.szDevice, sizeof og.DeviceName);
				if (p_og(&og) == 0 && og.hAdapter) {
					kmt_wv wv;
					kmt_sl sl;
					kmt_cl cl;
					uint64_t per, ph;
					int vi;
					wv.hAdapter = og.hAdapter;
					wv.hDevice = 0;
					wv.VidPnSourceId = og.VidPnSourceId;
					for (vi = 1; vi <= 5; vi++) {
						if (p_wv(&wv) == 0)
							t_frame_vblank_seed(hf_now(), (uint64_t)vi);
					}
					memset(&sl, 0, sizeof sl);
					sl.hAdapter = og.hAdapter;
					sl.VidPnSourceId = og.VidPnSourceId;
					check("D3DKMTGetScanLine succeeds on primary display", p_sl(&sl) == 0, "ok");
					per = t_frame_vblank_period();
					ph = t_frame_vblank_phase();
					snprintf(line, sizeof line, "period %llu ns, phase %llu, scanline %u (in_vb=%u)",
						 (unsigned long long)per, (unsigned long long)ph, sl.ScanLine,
						 (unsigned)sl.InVerticalBlank);
					check("D3DKMT vblank seed learns display refresh period (2..40 ms) and phase",
					      per >= 2000000ull && per <= 40000000ull && ph > 0, line);
					cl.hAdapter = og.hAdapter;
					p_cl(&cl);
				}
			}
		}
	}
	return failed;
}
