/* winwin.c - the win_raw window back end (XSPE_WINDOW_HOST=win_raw, or win): the abstract window state (window.h)
 * on Win32 windows of our own, with no SDL.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled only in a build whose window host is win_raw (cmake/window.cmake, CTIL_WINDOW_WIN), beside the win32
 * resolute (window.c is win32.c's).
 *
 * The pump thread: the windows are made, and their messages read (GetMessage), on a thread of this back end's own.
 * A window's messages go to the thread that made it [W32-MSG], so DefWindowProc's modal move and size loop
 * (WM_ENTERSIZEMOVE to WM_EXITSIZEMOVE, which runs its own message loop until the user lets go [W32-SIZEMOVE]) blocks
 * only that thread: the run's frames go on. The window procedure notes each event into the state as it comes
 * (win_note, under the state's lock, the stamp the time it is read); win_pump on the run's thread only notes the
 * injected events, and posts the wants and the title to the pump thread when their serials changed: it never waits.
 * win_open and win_close are the two calls that wait for the pump thread (the window made or gone).
 *
 * Present paths (docs/window.md): Vulkan, vkCreateWin32SurfaceKHR on the window [VK-WSI]; a picture in memory, a
 * DIB section [W32-DIB]: the screen resolute's stores go into its bits in place (B G R X, top-down rows), and
 * win_pic_show blits it to the window (StretchBlt, the GDI's one copy, scaled to the window as SDL's renderer does).
 * GDI has no vblank: the show waits for the compositor's next frame (DwmFlush [W32-DWM]) when FIFO is wanted, else
 * not at all.
 *
 * The input (XSPE_INPUT_HOST=rawinput, tools/ctil/resolute/win32/hidraw.c): WM_INPUT reaches this window procedure,
 * which hands it to hidraw.c, on the pump thread. With XSPE_INPUT_HOST=winmm (win32/hidmsg.c) the keystroke and mouse
 * button messages go to hidmsg.c the same way.
 *
 * win_gdi (XSPE_WINDOW_HOST=win_gdi, CTIL_WINDOW_GDI): the same windows with the GDI alone, the calls of Windows 95,
 * for Windows 98 (src/hostisa/window/win_gdi.lisp). No Vulkan surface; no compositor, so no FIFO: the show is the
 * StretchBlt and returns, and the frame's schedule paces. In a Windows 98 build (CTIL_WIN32_9X) USER's W calls are
 * its A calls (win32/win9x.h).
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <windows.h>

#ifdef CTIL_WIN32_9X
#include "../win32/win9x.h"
#endif

#ifndef CTIL_WINDOW_NO_VULKAN
#define VK_USE_PLATFORM_WIN32_KHR 1
#include <vulkan/vulkan.h>
#endif

#include "window.h"

#ifdef CTIL_INPUT_WINMM
/* hidmsg.c's: a keystroke message's key, a mouse button (the touch panel) down or up */
void CTIL_N(winmsg_key)(WPARAM wp, LPARAM lp, uint64_t ns);
void CTIL_N(winmsg_button)(uint32_t panel, int down, uint64_t ns);
#endif
#ifdef CTIL_INPUT_RAWINPUT
/* hidraw.c's: the devices registered for window HWND (the pump thread), a WM_INPUT read */
void CTIL_N(winraw_register)(HWND hwnd);
void CTIL_N(winraw_input)(HWND hwnd, LPARAM lparam, uint64_t ns);
#endif

enum { MSG_OPEN = WM_APP + 1, MSG_CLOSE = WM_APP + 2, MSG_WANTS = WM_APP + 3, MSG_TITLE = WM_APP + 4 };

static HWND window[CTIL_WIN_N];
static HINSTANCE instance;
static HANDLE pump_thread, answer;          /* the pump thread; an event set when it has done what was asked */
static DWORD pump_id;
static CRITICAL_SECTION lock;               /* the state's ring and flags: the pump thread's notes, the run's injects */
static int opened;
static uint32_t asked_mode[CTIL_WIN_N];
static RECT windowed_rect[CTIL_WIN_N];      /* the window's place before full screen */
static uint32_t cursor_want[CTIL_WIN_N];
/* the picture: a DIB section a window, its memory DC */
static HBITMAP dib[CTIL_WIN_N];
static HDC dib_dc[CTIL_WIN_N];
static HGDIOBJ dib_old[CTIL_WIN_N];
static uint32_t *dib_bits[CTIL_WIN_N];
static uint32_t dib_w[CTIL_WIN_N], dib_h[CTIL_WIN_N];
/* a request to the pump thread: open window I at W x H with FLAGS -> RESULT */
static struct {
	uint32_t i, w, h, flags;
	int result;
} req;

static const wchar_t class_name[] = L"xspe-window";

uint64_t CTIL_N(win_now_ns)(void)
{
	static LARGE_INTEGER f;
	LARGE_INTEGER c;
	if (!f.QuadPart)
		QueryPerformanceFrequency(&f);
	QueryPerformanceCounter(&c);
	return (uint64_t)(c.QuadPart / f.QuadPart) * 1000000000u +
	       (uint64_t)(c.QuadPart % f.QuadPart) * 1000000000u / (uint64_t)f.QuadPart;
}

int CTIL_N(win_available)(void)
{
	return 1;
}

/* the primary display's work area (SPI_GETWORKAREA [W32-SPI]: the screen less the task bar), w | h << 16 */
uint32_t CTIL_N(win_display)(void)
{
	RECT r;
	uint32_t d = 0;
	if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &r, 0) && r.right > r.left && r.bottom > r.top)
		d = (uint32_t)((r.right - r.left) & 0xFFFF) | (uint32_t)((r.bottom - r.top) & 0xFFFF) << 16;
	CTIL_N(win).display = d;
	return d;
}

static int index_of(HWND hwnd)
{
	uint32_t i;
	for (i = 0; i < CTIL_WIN_N; i++)
		if (window[i] == hwnd)
			return (int)i;
	return -1;
}

static void note(uint32_t i, uint32_t kind, uint32_t arg)
{
	EnterCriticalSection(&lock);
	CTIL_N(win_note)(i, kind, arg, CTIL_N(win_now_ns)());
	LeaveCriticalSection(&lock);
}

static uint32_t refresh_mhz(HWND hwnd)
{
	MONITORINFOEXW mi;
	DEVMODEW dm;
	mi.cbSize = sizeof mi;
	memset(&dm, 0, sizeof dm);
	dm.dmSize = sizeof dm;
	if (!GetMonitorInfoW(MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST), (MONITORINFO *)&mi) ||
	    !EnumDisplaySettingsW(mi.szDevice, ENUM_CURRENT_SETTINGS, &dm) || dm.dmDisplayFrequency <= 1)
		return 0;
	return (uint32_t)dm.dmDisplayFrequency * 1000u;
}

static uint32_t scale_q16(HWND hwnd)
{
	HDC dc = GetDC(hwnd);
	int dpi = dc ? GetDeviceCaps(dc, LOGPIXELSX) : 96;
	if (dc)
		ReleaseDC(hwnd, dc);
	return (uint32_t)(((uint64_t)(dpi > 0 ? dpi : 96) << 16) / 96);
}

static LRESULT CALLBACK proc(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp)
{
	int k = index_of(hwnd);
	uint32_t i = k < 0 ? 0 : (uint32_t)k;
	if (k < 0)
		return DefWindowProcW(hwnd, msg, wp, lp);
	switch (msg) {
	case WM_CLOSE:
		/* the run's to end: the window stays until win_close */
		note(i, CTIL_WIN_EV_CLOSE, 0);
		return 0;
	case WM_SIZE:
		if (wp == SIZE_MINIMIZED) {
			note(i, CTIL_WIN_EV_MINIMISE, 1);
			return 0;
		}
		if (CTIL_N(win).flags[i] & CTIL_WIN_MINIMISED)
			note(i, CTIL_WIN_EV_MINIMISE, 0);
		note(i, CTIL_WIN_EV_RESIZE, (uint32_t)(LOWORD(lp)) | (uint32_t)HIWORD(lp) << 16);
		return 0;
	case WM_SETFOCUS:
	case WM_KILLFOCUS:
		note(i, CTIL_WIN_EV_FOCUS, msg == WM_SETFOCUS);
		return 0;
#ifdef WM_DPICHANGED /* Windows 8.1's: not in the headers of a Windows 98 build, and never sent there */
	case WM_DPICHANGED:
		note(i, CTIL_WIN_EV_SCALE, (uint32_t)(((uint64_t)LOWORD(wp) << 16) / 96));
		break;
#endif
	case WM_DISPLAYCHANGE:
		note(i, CTIL_WIN_EV_REFRESH, refresh_mhz(hwnd));
		break;
	case WM_SETCURSOR:
		if (LOWORD(lp) == HTCLIENT && (cursor_want[i] & 1)) {
			SetCursor(NULL);
			return TRUE;
		}
		break;
	case WM_ERASEBKGND:
		/* the picture or the swapchain covers the whole client area */
		return 1;
	case WM_PAINT: {
		PAINTSTRUCT ps;
		HDC dc = BeginPaint(hwnd, &ps);
		RECT r;
		GetClientRect(hwnd, &r);
		if (dib_dc[i])
			StretchBlt(dc, 0, 0, r.right, r.bottom, dib_dc[i], 0, 0, (int)dib_w[i], (int)dib_h[i], SRCCOPY);
		EndPaint(hwnd, &ps);
		return 0;
	}
#ifdef CTIL_INPUT_WINMM
	case WM_KEYDOWN:
	case WM_KEYUP:
	case WM_SYSKEYDOWN:
	case WM_SYSKEYUP:
		CTIL_N(winmsg_key)(wp, lp, CTIL_N(win_now_ns)());
		break; /* DefWindowProc's too: Alt+F4, the window menu */
	case WM_LBUTTONDOWN:
	case WM_LBUTTONUP:
	case WM_RBUTTONDOWN:
	case WM_RBUTTONUP:
		CTIL_N(winmsg_button)(msg == WM_RBUTTONDOWN || msg == WM_RBUTTONUP,
				      msg == WM_LBUTTONDOWN || msg == WM_RBUTTONDOWN, CTIL_N(win_now_ns)());
		break;
#endif
#ifdef CTIL_INPUT_RAWINPUT
	case WM_INPUT:
		CTIL_N(winraw_input)(hwnd, lp, CTIL_N(win_now_ns)());
		break; /* DefWindowProc frees the input [W32-RAW] */
#endif
	default:
		break;
	}
	return DefWindowProcW(hwnd, msg, wp, lp);
}

/* window I at W x H of client area, or the largest of its shape the work area takes */
static void fit(uint32_t i, uint32_t width, uint32_t height)
{
	RECT wa, r;
	uint64_t w = width, h = height;
	DWORD style = (DWORD)GetWindowLongPtrW(window[i], GWL_STYLE);
	if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &wa, 0) && wa.right > wa.left && wa.bottom > wa.top) {
		uint64_t aw = (uint64_t)(wa.right - wa.left), ah = (uint64_t)(wa.bottom - wa.top);
		if (w > aw || h > ah) {
			if (w * ah > h * aw) {
				h = h * aw / w;
				w = aw;
			} else {
				w = w * ah / h;
				h = ah;
			}
		}
	}
	r.left = r.top = 0;
	r.right = (LONG)w;
	r.bottom = (LONG)h;
	AdjustWindowRect(&r, style, FALSE);
	SetWindowPos(window[i], NULL, 0, 0, r.right - r.left, r.bottom - r.top, SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE);
}

/* window I in MODE: full screen and borderless are both a popup over its monitor (the display's mode is not changed:
   an exclusive mode is the swapchain's, VK_EXT_full_screen_exclusive, not done) */
static void set_mode(uint32_t i, uint32_t m)
{
	HWND h = window[i];
	if (m == CTIL_N(win).mode[i])
		return;
	asked_mode[i] = m;
	if (m != CTIL_WIN_WINDOWED) {
		MONITORINFO mi;
		mi.cbSize = sizeof mi;
		/* no monitor's rectangle: the mode stays as it is (no MODE event: the want is not met) */
		if (!GetMonitorInfoW(MonitorFromWindow(h, MONITOR_DEFAULTTONEAREST), &mi))
			return;
		if (CTIL_N(win).mode[i] == CTIL_WIN_WINDOWED)
			GetWindowRect(h, &windowed_rect[i]);
		SetWindowLongPtrW(h, GWL_STYLE, WS_POPUP | WS_VISIBLE);
		SetWindowPos(h, HWND_TOP, mi.rcMonitor.left, mi.rcMonitor.top, mi.rcMonitor.right - mi.rcMonitor.left,
			     mi.rcMonitor.bottom - mi.rcMonitor.top, SWP_FRAMECHANGED);
	} else {
		RECT *r = &windowed_rect[i];
		SetWindowLongPtrW(h, GWL_STYLE, WS_OVERLAPPEDWINDOW | WS_VISIBLE);
		SetWindowPos(h, HWND_NOTOPMOST, r->left, r->top, r->right - r->left, r->bottom - r->top, SWP_FRAMECHANGED);
	}
	note(i, CTIL_WIN_EV_MODE, m);
}

/* the wants of every window (the pump thread, on MSG_WANTS) */
static void apply_wants(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t i;
	for (i = 0; i < CTIL_WIN_N; i++) {
		uint32_t m = s->want[CTIL_WIN_WANT_MODE][i], c = s->want[CTIL_WIN_WANT_CURSOR][i];
		uint32_t f = s->want[CTIL_WIN_WANT_FIT][i], p = s->want[CTIL_WIN_WANT_PRESENT][i];
		if (!window[i])
			continue;
		if (m <= CTIL_WIN_BORDERLESS)
			set_mode(i, m);
		if (f && s->mode[i] == CTIL_WIN_WINDOWED) {
			fit(i, f & 0xFFFF, f >> 16);
			s->want[CTIL_WIN_WANT_FIT][i] = 0;
		}
		cursor_want[i] = c;
		if (c & 2) {
			/* captured: the cursor kept in the client area (relative motion is the raw input's) */
			RECT r;
			GetClientRect(window[i], &r);
			MapWindowPoints(window[i], NULL, (POINT *)&r, 2);
			ClipCursor(&r);
		} else {
			ClipCursor(NULL);
		}
		EnterCriticalSection(&lock);
		CTIL_N(win_store32)(&s->flags[i], (s->flags[i] & ~(uint32_t)(CTIL_WIN_CURSOR_HIDDEN | CTIL_WIN_CURSOR_CAPTURED)) |
				    (c & 1 ? CTIL_WIN_CURSOR_HIDDEN : 0) | (c & 2 ? CTIL_WIN_CURSOR_CAPTURED : 0));
		/* the picture's show: FIFO by DwmFlush, else none (the Vulkan presenter sets its own); the GDI's alone has
		   no compositor to wait for */
#ifdef CTIL_WINDOW_GDI
		if (p <= CTIL_WIN_IMMEDIATE && dib[i])
			s->present[i] = CTIL_WIN_IMMEDIATE;
#else
		if (p <= CTIL_WIN_IMMEDIATE && dib[i])
			s->present[i] = p == CTIL_WIN_FIFO ? CTIL_WIN_FIFO : CTIL_WIN_IMMEDIATE;
#endif
		LeaveCriticalSection(&lock);
	}
}

static void make_window(void)
{
	uint32_t i = req.i;
	DWORD style = WS_OVERLAPPEDWINDOW;
	RECT r;
	int32_t x = (int32_t)CW_USEDEFAULT, y = (int32_t)CW_USEDEFAULT;
	r.left = r.top = 0;
	r.right = (LONG)req.w;
	r.bottom = (LONG)req.h;
	AdjustWindowRect(&r, style, FALSE);
#if CTIL_WIN_N > 1 && CTIL_SCREENS > 1
	{
		/* a multiplexer's windows where the layout puts them (window.c win_place), in the work area */
		RECT wa;
		CTIL_N(win_place)(i, req.w, req.h, &x, &y);
		if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &wa, 0)) {
			x += wa.left;
			y += wa.top;
		}
	}
#endif
	window[i] = CreateWindowExW(0, class_name, L"", style, x, y, r.right - r.left, r.bottom - r.top, NULL, NULL,
				    instance, NULL);
	if (!window[i]) {
		fprintf(stderr, "window: CreateWindowExW: error %lu\n", (unsigned long)GetLastError());
		req.result = -1;
		return;
	}
	CTIL_N(win_reset)(i);
	note(i, CTIL_WIN_EV_SCALE, scale_q16(window[i]));
	note(i, CTIL_WIN_EV_REFRESH, refresh_mhz(window[i]));
	ShowWindow(window[i], SW_SHOWNORMAL);
	if (req.flags & CTIL_WIN_OPEN_FULLSCREEN)
		set_mode(i, CTIL_WIN_BORDERLESS);
	GetClientRect(window[i], &r);
	note(i, CTIL_WIN_EV_RESIZE, (uint32_t)(r.right & 0xFFFF) | (uint32_t)(r.bottom & 0xFFFF) << 16);
#ifdef CTIL_INPUT_RAWINPUT
	if (i == 0)
		CTIL_N(winraw_register)(window[0]);
#endif
	EnterCriticalSection(&lock);
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] | CTIL_WIN_OPEN);
	LeaveCriticalSection(&lock);
	req.result = 0;
}

static DWORD WINAPI pump_main(void *arg)
{
	MSG m;
	(void)arg;
	/* the thread's message queue, made before the run's first post */
	PeekMessageW(&m, NULL, WM_USER, WM_USER, PM_NOREMOVE);
	SetEvent(answer);
	while (GetMessageW(&m, NULL, 0, 0) > 0) {
		if (m.hwnd == NULL) {
			switch (m.message) {
			case MSG_OPEN:
				make_window();
				SetEvent(answer);
				continue;
			case MSG_CLOSE:
				if (window[m.wParam]) {
					DestroyWindow(window[m.wParam]);
					window[m.wParam] = NULL;
				}
				SetEvent(answer);
				continue;
			case MSG_WANTS:
				apply_wants();
				continue;
			case MSG_TITLE: {
				uint32_t i = (uint32_t)m.wParam;
				wchar_t t[CTIL_WIN_TITLE];
				char c[CTIL_WIN_TITLE];
				EnterCriticalSection(&lock);
				memcpy(c, CTIL_N(win).title[i], sizeof c);
				LeaveCriticalSection(&lock);
				c[CTIL_WIN_TITLE - 1] = 0;
				if (window[i] && MultiByteToWideChar(CP_UTF8, 0, c, -1, t, CTIL_WIN_TITLE) > 0)
					SetWindowTextW(window[i], t);
				continue;
			}
			default:
				break;
			}
		}
		TranslateMessage(&m);
		DispatchMessageW(&m);
	}
	return 0;
}

/* the pump thread started, the class registered: once */
static int start(void)
{
	WNDCLASSEXW wc;
	if (pump_thread)
		return 0;
	instance = GetModuleHandleW(NULL);
	memset(&wc, 0, sizeof wc);
	wc.cbSize = sizeof wc;
	wc.style = CS_OWNDC;
	wc.lpfnWndProc = proc;
	wc.hInstance = instance;
	wc.hCursor = LoadCursorW(NULL, (LPCWSTR)IDC_ARROW);
	wc.lpszClassName = class_name;
	if (!RegisterClassExW(&wc) && GetLastError() != ERROR_CLASS_ALREADY_EXISTS) {
		fprintf(stderr, "window: RegisterClassExW: error %lu\n", (unsigned long)GetLastError());
		return -1;
	}
	InitializeCriticalSection(&lock);
	answer = CreateEventW(NULL, FALSE, FALSE, NULL);
	pump_thread = answer ? CreateThread(NULL, 0, pump_main, NULL, 0, &pump_id) : NULL;
	if (!pump_thread) {
		fprintf(stderr, "window: the pump thread: error %lu\n", (unsigned long)GetLastError());
		return -1;
	}
	WaitForSingleObject(answer, INFINITE);
	return 0;
}

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint32_t i = CTIL_WIN_I(w);
	if (window[i])
		return 0;
	if (start())
		return -1;
	req.i = i;
	req.w = width;
	req.h = height;
	req.flags = flags;
	req.result = -1;
	if (!PostThreadMessageW(pump_id, MSG_OPEN, 0, 0))
		return -1;
	WaitForSingleObject(answer, INFINITE);
	if (req.result == 0)
		opened++;
	return req.result;
}

static void pic_free(uint32_t i)
{
	if (dib_dc[i]) {
		SelectObject(dib_dc[i], dib_old[i]);
		DeleteDC(dib_dc[i]);
	}
	if (dib[i])
		DeleteObject(dib[i]);
	dib[i] = NULL;
	dib_dc[i] = NULL;
	dib_bits[i] = NULL;
	dib_w[i] = dib_h[i] = 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	uint32_t i = CTIL_WIN_I(w);
	if (!window[i])
		return;
	PostThreadMessageW(pump_id, MSG_CLOSE, i, 0);
	WaitForSingleObject(answer, INFINITE);
	pic_free(i);
	EnterCriticalSection(&lock);
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] & ~(uint32_t)CTIL_WIN_OPEN);
	LeaveCriticalSection(&lock);
	if (--opened == 0) {
		PostThreadMessageW(pump_id, WM_QUIT, 0, 0);
		WaitForSingleObject(pump_thread, INFINITE);
		CloseHandle(pump_thread);
		CloseHandle(answer);
		DeleteCriticalSection(&lock);
		pump_thread = answer = NULL;
	}
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = CTIL_N(win_load32)(&s->head), i;
	if (!pump_thread) {
		CTIL_N(win_note_injected)();
		return s->head - head;
	}
	EnterCriticalSection(&lock);
	CTIL_N(win_note_injected)();
	LeaveCriticalSection(&lock);
	/* the wants and the titles to the pump thread, posted: never waited for */
	if (s->want_serial != s->applied) {
		s->applied = s->want_serial;
		PostThreadMessageW(pump_id, MSG_WANTS, 0, 0);
	}
	for (i = 0; i < CTIL_WIN_N; i++)
		if (window[i] && s->title_serial[i] != s->title_applied[i]) {
			s->title_applied[i] = s->title_serial[i];
			PostThreadMessageW(pump_id, MSG_TITLE, i, 0);
		}
	return CTIL_N(win_load32)(&s->head) - head;
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w);
	if (!window[i] || width == 0 || height == 0)
		return NULL;
	if (!dib[i] || dib_w[i] != width || dib_h[i] != height) {
		BITMAPINFO bi;
		void *bits = NULL;
		HDC dc;
		pic_free(i);
		memset(&bi, 0, sizeof bi);
		bi.bmiHeader.biSize = sizeof bi.bmiHeader;
		bi.bmiHeader.biWidth = (LONG)width;
		bi.bmiHeader.biHeight = -(LONG)height; /* top-down: row 0 first, as the stores have it */
		bi.bmiHeader.biPlanes = 1;
		bi.bmiHeader.biBitCount = 32;          /* B G R X bytes, rows of width * 4 (DWORD-aligned) [W32-DIB] */
		bi.bmiHeader.biCompression = BI_RGB;
		dc = GetDC(window[i]);
		dib[i] = CreateDIBSection(dc, &bi, DIB_RGB_COLORS, &bits, NULL, 0);
		dib_dc[i] = dib[i] ? CreateCompatibleDC(dc) : NULL;
		ReleaseDC(window[i], dc);
		if (!dib[i] || !dib_dc[i] || !bits) {
			pic_free(i);
			return NULL;
		}
		dib_old[i] = SelectObject(dib_dc[i], dib[i]);
		SetStretchBltMode(dib_dc[i], COLORONCOLOR);
		dib_bits[i] = bits;
		dib_w[i] = width;
		dib_h[i] = height;
	}
	/* the GDI's own drawing into the section done before the stores [W32-DIB] */
	GdiFlush();
	return dib_bits[i];
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w);
	HDC dc;
	RECT r;
	if (!window[i] || !dib[i] || width != dib_w[i] || height != dib_h[i])
		return -1;
	dc = GetDC(window[i]);
	if (!dc)
		return -1;
	GetClientRect(window[i], &r);
	SetStretchBltMode(dc, COLORONCOLOR);
	StretchBlt(dc, 0, 0, r.right, r.bottom, dib_dc[i], 0, 0, (int)width, (int)height, SRCCOPY);
	ReleaseDC(window[i], dc);
	GdiFlush();
#ifndef CTIL_WINDOW_GDI
	if (CTIL_N(win).present[i] == CTIL_WIN_FIFO) {
		/* the compositor's next frame [W32-DWM]: the one wait of the show */
		typedef HRESULT(WINAPI * flush_fn)(void);
		static flush_fn flush;
		static int looked;
		if (!looked) {
			HMODULE dwm = LoadLibraryW(L"dwmapi.dll");
			flush = dwm ? (flush_fn)(void (*)(void))GetProcAddress(dwm, "DwmFlush") : NULL;
			looked = 1;
		}
		if (flush)
			flush();
	}
#endif
	return 0;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	if (what == CTIL_WIN_NATIVE_HWND)
		return (void *)window[CTIL_WIN_I(w)];
	if (what == CTIL_WIN_NATIVE_HINSTANCE)
		return (void *)instance;
	return NULL;
}

#ifndef CTIL_WINDOW_NO_VULKAN
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	static const char *const e[] = { VK_KHR_SURFACE_EXTENSION_NAME, VK_KHR_WIN32_SURFACE_EXTENSION_NAME };
	*count = 2;
	return e;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance inst, VkSurfaceKHR *surface)
{
	VkWin32SurfaceCreateInfoKHR ci;
	PFN_vkCreateWin32SurfaceKHR create =
		(PFN_vkCreateWin32SurfaceKHR)vkGetInstanceProcAddr(inst, "vkCreateWin32SurfaceKHR");
	VkResult r;
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_WIN32_SURFACE_CREATE_INFO_KHR;
	ci.hinstance = instance;
	ci.hwnd = window[CTIL_WIN_I(w)];
	if (!create || !ci.hwnd)
		return -1;
	r = create(inst, &ci, NULL, surface);
	if (r != VK_SUCCESS) {
		fprintf(stderr, "window: vkCreateWin32SurfaceKHR: %d\n", (int)r);
		return -1;
	}
	return 0;
}
#endif

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
	*out = (void *)window[CTIL_WIN_I(w)];
	return *out ? 0 : -1;
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w;
	(void)out;
	fprintf(stderr, "window: a Metal layer is Apple's (SDL_Metal_CreateView)\n");
	return -1;
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w;
	(void)fd;
	(void)width;
	(void)height;
	(void)stride;
	(void)fourcc;
	fprintf(stderr, "window: a dma-buf is not Win32's\n");
	return -1;
}

/* a GPU host's dma-bufs with no WSI: x11_raw's alone (window.h); Win32 has no dma-buf and no sync file */
int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
	(void)w;
	(void)i;
	(void)fd;
	(void)width;
	(void)height;
	(void)stride;
	(void)offset;
	(void)fourcc;
	(void)modifier;
	fprintf(stderr, "window: a dma-buf is not Win32's\n");
	return -1;
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
	(void)i;
	(void)acquire_fence_fd;
	return -1;
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
	(void)w;
	(void)i;
	return 1;
}

int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
	(void)w;
	(void)i;
	(void)width;
	(void)height;
	(void)fourcc;
	(void)fd;
	(void)stride;
	(void)offset, (void)modifier, (void)size;
	fprintf(stderr, "window: scanout buffers are not done on Win32 (a DXGI swapchain's)\n");
	return -1;
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
	(void)i;
	(void)acquire_fence_fd;
	return -1;
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return -1;
}
