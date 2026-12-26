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
 * Under FIFO, win_pic_show waits for the display output's vertical blank via D3DKMTWaitForVerticalBlankEvent (falling
 * back to DwmFlush for pacing when D3DKMT is unavailable, refusing vblank stamps by name); a DXGI swapchain attached
 * via win_dxgi_swapchain stamps completed presents from IDXGISwapChain::GetFrameStatistics (PresentCount, SyncQPCTime).
 *
 * The frame's table (hostframe.h, docs/hostisa.md "The run time"): window 0's shows are the machine's frames
 * (screen.c); frame_crtc identifies the DXGI output window 0 is on and distinguishes DWM-composited desktop (0) from
 * exclusive or independent-flip mode (1), and frame_vblank stamps each shown frame tagged via frame_next(). Refused
 * clearly by name on stderr when unavailable (never fabricated).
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

#ifndef COBJMACROS
#define COBJMACROS
#endif
#include <windows.h>

#ifdef CTIL_WIN32_9X
#include "../win32/win9x.h"
#endif

#ifndef CTIL_WINDOW_GDI
#include <dxgi.h>
#if defined(__has_include)
#if __has_include(<dxgi1_2.h>)
#include <dxgi1_2.h>
#define WINWIN_HAVE_DXGI1_2 1
#endif
#if __has_include(<dxgi1_3.h>)
#include <dxgi1_3.h>
#define WINWIN_HAVE_DXGI1_3 1
#endif
#if __has_include(<dxgi1_5.h>)
#include <dxgi1_5.h>
#define WINWIN_HAVE_DXGI1_5 1
#endif
#endif
#ifndef DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT
#define DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT 0x40u
#endif
#ifndef DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING
#define DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING 0x800u
#endif
#ifndef DXGI_PRESENT_ALLOW_TEARING
#define DXGI_PRESENT_ALLOW_TEARING 0x00000200u
#endif
#endif

#ifndef CTIL_WINDOW_NO_VULKAN
#define VK_USE_PLATFORM_WIN32_KHR 1
#include <vulkan/vulkan.h>
#endif

#include "window.h"
#include "hostframe.h"

#ifdef CTIL_INPUT_WINMM
/* hidmsg.c's: a keystroke message's key, a mouse button (the touch panel) down or up, focus loss, touch pointer */
void CTIL_N(winmsg_key)(WPARAM wp, LPARAM lp, uint64_t ns);
void CTIL_N(winmsg_button)(uint32_t panel, int down, uint64_t ns);
void CTIL_N(winmsg_blur)(uint64_t ns);
void CTIL_N(winmsg_pointer)(uint32_t pid, int down, int is_touch, uint64_t ns);
#endif
#if defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB)
/* hidraw.c's: the devices registered for window HWND (the pump thread), a WM_INPUT read, focus loss, touch pointer */
void CTIL_N(winraw_register)(HWND hwnd);
void CTIL_N(winraw_input)(HWND hwnd, LPARAM lparam, uint64_t ns);
void CTIL_N(winraw_blur)(uint64_t ns);
void CTIL_N(winraw_pointer)(uint32_t pid, int down, int is_touch, uint64_t ns);
void CTIL_N(winraw_device_change)(void);
#endif

#if defined(WM_POINTERDOWN) && (defined(CTIL_INPUT_WINMM) || defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB))
/* Windows 8+ GetPointerType resolved dynamically so Win7/Win98 links keep no hard import. */
static int win_pointer_is_touch(uint32_t pid)
{
	typedef BOOL(WINAPI *get_pointer_type_fn)(UINT32, DWORD *);
	static int resolved;
	static get_pointer_type_fn fn;
	DWORD pt = 0;
	if (!resolved) {
		HMODULE u32 = GetModuleHandleW(L"user32.dll");
		if (u32) {
			FARPROC sym = GetProcAddress(u32, "GetPointerType");
			if (sym)
				memcpy(&fn, &sym, sizeof fn);
		}
		resolved = 1;
	}
	/* PT_TOUCH == 2 */
	return fn && fn((UINT32)pid, &pt) && pt == 2u;
}
#endif

enum { MSG_OPEN = WM_APP + 1, MSG_CLOSE = WM_APP + 2, MSG_WANTS = WM_APP + 3, MSG_TITLE = WM_APP + 4 };

static HWND window[CTIL_WIN_N];
static HINSTANCE instance;
static HANDLE pump_thread, answer;          /* the pump thread; an event set when it has done what was asked */
static DWORD pump_id;
static CRITICAL_SECTION lock;               /* the state's ring and flags: the pump thread's notes, the run's injects */
static int opened;
static uint32_t asked_mode[CTIL_WIN_N];
static RECT windowed_rect[CTIL_WIN_N];      /* fallback rect before full screen when GetWindowPlacement fails */
static WINDOWPLACEMENT windowed_place[CTIL_WIN_N];
static int windowed_place_ok[CTIL_WIN_N];
static int user_moved[CTIL_WIN_N];
static int self_move[CTIL_WIN_N];
static LONG placed_x[CTIL_WIN_N], placed_y[CTIL_WIN_N];
static int placed_ok[CTIL_WIN_N];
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

/* the frame's table (hostframe.h): DXGI output / composition kind (frame_crtc) and vblank stamps (frame_vblank) */
#ifndef CTIL_WINDOW_GDI
#ifndef DXGI_ERROR_FRAME_STATISTICS_DISJOINT
#define DXGI_ERROR_FRAME_STATISTICS_DISJOINT ((HRESULT)0x887A000Bu)
#endif

static const GUID w32_IID_IDXGIFactory1 = {
	0x770aae78u, 0xf26fu, 0x4dbau, { 0xa8u, 0x29u, 0x25u, 0x3cu, 0x83u, 0xd1u, 0xb3u, 0x87u }
};
#ifdef WINWIN_HAVE_DXGI1_2
static const GUID w32_IID_IDXGIFactory2 = {
	0x50c83a1cu, 0xe072u, 0x4c48u, { 0x87u, 0xb0u, 0x36u, 0x30u, 0xfau, 0x36u, 0xa6u, 0xd0u }
};
static const GUID w32_IID_IDXGISwapChain1 = {
	0x790a45f7u, 0x0d42u, 0x4876u, { 0x98u, 0x3au, 0x0au, 0x55u, 0xcfu, 0xe6u, 0xf4u, 0xaau }
};
#endif
#ifdef WINWIN_HAVE_DXGI1_3
static const GUID w32_IID_IDXGISwapChain2 = {
	0xa8be2ac4u, 0x199fu, 0x4946u, { 0xb3u, 0x31u, 0x79u, 0x59u, 0x9fu, 0xb9u, 0x8du, 0xe7u }
};
static const GUID w32_IID_IDXGISwapChainMedia = {
	0xdd95b90bu, 0xf05fu, 0x4f6au, { 0xbdu, 0x65u, 0x25u, 0xbfu, 0xb2u, 0x64u, 0xbdu, 0x84u }
};
#endif
#ifdef WINWIN_HAVE_DXGI1_5
static const GUID w32_IID_IDXGIFactory5 = {
	0x7632e1f5u, 0xee65u, 0x4dcau, { 0x87u, 0xfdu, 0x84u, 0xcdu, 0x75u, 0xf8u, 0x83u, 0x8du }
};
#endif

typedef HRESULT (WINAPI *w32_create_dxgi_fn)(REFIID, void **);
typedef HRESULT (WINAPI *w32_dwm_flush_fn)(void);
typedef HRESULT (WINAPI *w32_dwm_comp_fn)(BOOL *);

typedef struct {
	WCHAR DeviceName[32];
	UINT hAdapter;
	LUID AdapterLuid;
	UINT VidPnSourceId;
} w32_kmt_open_gdi;

typedef struct {
	HDC hDc;
	UINT hAdapter;
	LUID AdapterLuid;
	UINT VidPnSourceId;
} w32_kmt_open_hdc;

typedef struct {
	UINT hAdapter;
	UINT hDevice;
	UINT VidPnSourceId;
} w32_kmt_wait_vb;

typedef struct {
	UINT hAdapter;
	UINT VidPnSourceId;
	BOOLEAN InVerticalBlank;
	UINT ScanLine;
} w32_kmt_scanline;

typedef struct {
	UINT hAdapter;
} w32_kmt_close;

typedef LONG (WINAPI *w32_kmt_open_gdi_fn)(w32_kmt_open_gdi *);
typedef LONG (WINAPI *w32_kmt_open_hdc_fn)(w32_kmt_open_hdc *);
typedef LONG (WINAPI *w32_kmt_wait_vb_fn)(w32_kmt_wait_vb *);
typedef LONG (WINAPI *w32_kmt_scanline_fn)(w32_kmt_scanline *);
typedef LONG (WINAPI *w32_kmt_close_fn)(w32_kmt_close *);

static w32_create_dxgi_fn p_create_dxgi;
static int dxgi_looked;
static int dxgi_tearing_probed, dxgi_tearing_ok;
static w32_dwm_flush_fn p_dwm_flush;
static w32_dwm_comp_fn p_dwm_comp;
static int dwm_looked;
static w32_kmt_open_gdi_fn p_kmt_open_gdi;
static w32_kmt_open_hdc_fn p_kmt_open_hdc;
static w32_kmt_wait_vb_fn p_kmt_wait_vb;
static w32_kmt_scanline_fn p_kmt_scanline;
static w32_kmt_close_fn p_kmt_close;
static int kmt_looked;

#define DXGI_SEQS 32
static IDXGISwapChain *dxgi_sc[CTIL_WIN_N];
static uint32_t dxgi_flags[CTIL_WIN_N];
static HANDLE dxgi_waitable[CTIL_WIN_N];
static uint32_t dxgi_last_pc[CTIL_WIN_N];
static uint32_t dxgi_pc_ring[CTIL_WIN_N][DXGI_SEQS];
static uint64_t dxgi_seq_ring[CTIL_WIN_N][DXGI_SEQS];
static uint8_t dxgi_seen_ring[CTIL_WIN_N][DXGI_SEQS];
static uint8_t dxgi_stats_refused[CTIL_WIN_N];

static WCHAR output_dev[CTIL_WIN_N][32];
static UINT kmt_adapter[CTIL_WIN_N];
static UINT kmt_vidpn[CTIL_WIN_N];
static WCHAR kmt_dev[CTIL_WIN_N][32];
static uint64_t kmt_msc[CTIL_WIN_N];
static uint8_t kmt_refused[CTIL_WIN_N];

static int pending_vb_valid;
static uint64_t pending_vb_seq, pending_vb_ns, pending_vb_msc;
static int crtc_said, crtc_last_real = -1, crtc_refused;
#else
static uint8_t kmt_refused[CTIL_WIN_N];
static int crtc_refused;
#endif

static uint64_t qpc_to_ns(LONGLONG qpc)
{
	static int qpc_ready;
	static uint64_t freq_cached, ns_mul;
	uint64_t f, mul, ticks;
	if (qpc <= 0)
		return 0;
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
	ticks = (uint64_t)qpc;
	if (__builtin_expect(mul != 0, 1))
		return ticks * mul;
	return (ticks / f) * 1000000000ull +
	       (ticks % f) * 1000000000ull / f;
}

uint64_t CTIL_N(win_now_ns)(void)
{
	LARGE_INTEGER c;
	QueryPerformanceCounter(&c);
	return qpc_to_ns(c.QuadPart);
}

#ifndef CTIL_WINDOW_GDI
static void load_dxgi(void)
{
	if (!dxgi_looked) {
		HMODULE m = LoadLibraryW(L"dxgi.dll");
		p_create_dxgi = m ? (w32_create_dxgi_fn)(void (*)(void))GetProcAddress(m, "CreateDXGIFactory1") : NULL;
		dxgi_looked = 1;
	}
}

static void load_dwm(void)
{
	if (!dwm_looked) {
		HMODULE m = LoadLibraryW(L"dwmapi.dll");
		p_dwm_flush = m ? (w32_dwm_flush_fn)(void (*)(void))GetProcAddress(m, "DwmFlush") : NULL;
		p_dwm_comp = m ? (w32_dwm_comp_fn)(void (*)(void))GetProcAddress(m, "DwmIsCompositionEnabled") : NULL;
		dwm_looked = 1;
	}
}

static void load_kmt(void)
{
	if (!kmt_looked) {
		HMODULE m = GetModuleHandleW(L"gdi32.dll");
		if (!m)
			m = LoadLibraryW(L"gdi32.dll");
		if (m) {
			p_kmt_open_gdi = (w32_kmt_open_gdi_fn)(void (*)(void))GetProcAddress(
				m, "D3DKMTOpenAdapterFromGdiDisplayName");
			p_kmt_open_hdc = (w32_kmt_open_hdc_fn)(void (*)(void))GetProcAddress(
				m, "D3DKMTOpenAdapterFromHdc");
			p_kmt_wait_vb = (w32_kmt_wait_vb_fn)(void (*)(void))GetProcAddress(
				m, "D3DKMTWaitForVerticalBlankEvent");
			p_kmt_scanline = (w32_kmt_scanline_fn)(void (*)(void))GetProcAddress(
				m, "D3DKMTGetScanLine");
			p_kmt_close = (w32_kmt_close_fn)(void (*)(void))GetProcAddress(m, "D3DKMTCloseAdapter");
		}
		kmt_looked = 1;
	}
}

/* identify the DXGI output window HWND (or active swapchain SC) is on -> 0 with *OUT_P and *OUT_DESC, or -1 */
static int dxgi_find_output(HWND hwnd, IDXGISwapChain *sc, IDXGIOutput **out_p, DXGI_OUTPUT_DESC *out_desc,
			    const char **err_fn, HRESULT *err_hr)
{
	IDXGIFactory1 *fac = NULL;
	IDXGIAdapter1 *adp = NULL;
	HMONITOR mon;
	POINT pt = { 0, 0 };
	UINT ai;
	HRESULT hr;
	*out_p = NULL;
	memset(out_desc, 0, sizeof *out_desc);
	if (sc) {
		IDXGIOutput *o = NULL;
		hr = IDXGISwapChain_GetContainingOutput(sc, &o);
		if (SUCCEEDED(hr) && o) {
			hr = IDXGIOutput_GetDesc(o, out_desc);
			if (SUCCEEDED(hr)) {
				*out_p = o;
				return 0;
			}
			IDXGIOutput_Release(o);
		}
	}
	load_dxgi();
	if (!p_create_dxgi) {
		*err_fn = "dxgi.dll (CreateDXGIFactory1)";
		*err_hr = E_NOINTERFACE;
		return -1;
	}
	hr = p_create_dxgi(&w32_IID_IDXGIFactory1, (void **)&fac);
	if (FAILED(hr) || !fac) {
		*err_fn = "CreateDXGIFactory1";
		*err_hr = hr;
		return -1;
	}
	mon = hwnd ? MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST) : MonitorFromPoint(pt, MONITOR_DEFAULTTOPRIMARY);
	for (ai = 0; IDXGIFactory1_EnumAdapters1(fac, ai, &adp) != DXGI_ERROR_NOT_FOUND; ai++) {
		IDXGIOutput *o = NULL;
		UINT oi;
		for (oi = 0; IDXGIAdapter1_EnumOutputs(adp, oi, &o) != DXGI_ERROR_NOT_FOUND; oi++) {
			DXGI_OUTPUT_DESC od;
			memset(&od, 0, sizeof od);
			if (SUCCEEDED(IDXGIOutput_GetDesc(o, &od)) && od.AttachedToDesktop && od.Monitor == mon) {
				*out_p = o;
				*out_desc = od;
				IDXGIAdapter1_Release(adp);
				IDXGIFactory1_Release(fac);
				return 0;
			}
			IDXGIOutput_Release(o);
		}
		IDXGIAdapter1_Release(adp);
	}
	IDXGIFactory1_Release(fac);
	*err_fn = "IDXGIFactory1::EnumOutputs (no attached DXGI output for window monitor)";
	*err_hr = DXGI_ERROR_NOT_FOUND;
	return -1;
}

/* report the display's kind for window 0 (frame_crtc): identify the DXGI output it is on and distinguish
   DWM-composited desktop (0) from exclusive fullscreen or independent-flip mode (1) */
static void crtc_kind_ask(uint32_t i)
{
	IDXGIOutput *out = NULL;
	DXGI_OUTPUT_DESC od;
	const char *err_fn = NULL;
	HRESULT err_hr = S_OK;
	int decided = 0, real = 0;
	if (i != 0 || !window[0])
		return;
	if (dxgi_find_output(window[0], dxgi_sc[0], &out, &od, &err_fn, &err_hr) != 0) {
		if (!crtc_refused) {
			crtc_refused = 1;
			fprintf(stderr, "window: %s: %s (HRESULT 0x%08lx): the display's kind is not said "
				"(frame_crtc), DWM compositor assumed (KIT_FRAME_CRTC=real says otherwise)\n",
				CTIL_WINDOW_HOST, err_fn, (unsigned long)err_hr);
		}
		return;
	}
	memcpy(output_dev[0], od.DeviceName, sizeof output_dev[0]);
	if (dxgi_sc[0]) {
		BOOL fs = FALSE;
		IDXGIOutput *fs_out = NULL;
		if (SUCCEEDED(IDXGISwapChain_GetFullscreenState(dxgi_sc[0], &fs, &fs_out))) {
			if (fs_out)
				IDXGIOutput_Release(fs_out);
			if (fs) {
				real = 1;
				decided = 1;
			}
		}
#ifdef WINWIN_HAVE_DXGI1_3
		if (!decided) {
			IDXGISwapChainMedia *scm = NULL;
			if (SUCCEEDED(IDXGISwapChain_QueryInterface(dxgi_sc[0], &w32_IID_IDXGISwapChainMedia,
								    (void **)&scm)) && scm) {
				DXGI_FRAME_STATISTICS_MEDIA fsm;
				memset(&fsm, 0, sizeof fsm);
				if (SUCCEEDED(IDXGISwapChainMedia_GetFrameStatisticsMedia(scm, &fsm)) &&
				    fsm.PresentCount > 0) {
					if (fsm.CompositionMode == DXGI_FRAME_PRESENTATION_MODE_OVERLAY ||
					    fsm.CompositionMode == DXGI_FRAME_PRESENTATION_MODE_NONE) {
						real = 1;
						decided = 1;
					} else if (fsm.CompositionMode == DXGI_FRAME_PRESENTATION_MODE_COMPOSED) {
						real = 0;
						decided = 1;
					}
				}
				IDXGISwapChainMedia_Release(scm);
			}
		}
#endif
	}
	if (!decided) {
		DXGI_FRAME_STATISTICS ofs;
		memset(&ofs, 0, sizeof ofs);
		if (SUCCEEDED(IDXGIOutput_GetFrameStatistics(out, &ofs))) {
			real = 1;
			decided = 1;
		}
	}
	if (!decided) {
		BOOL dwm_on = FALSE;
		HRESULT hr;
		load_dwm();
		hr = p_dwm_comp ? p_dwm_comp(&dwm_on) : E_NOINTERFACE;
		if (FAILED(hr)) {
			IDXGIOutput_Release(out);
			if (!crtc_refused) {
				crtc_refused = 1;
				fprintf(stderr, "window: %s: DwmIsCompositionEnabled failed (HRESULT 0x%08lx): "
					"the display's kind is not said (frame_crtc), DWM compositor assumed "
					"(KIT_FRAME_CRTC=real says otherwise)\n",
					CTIL_WINDOW_HOST, (unsigned long)hr);
			}
			return;
		}
		real = dwm_on ? 0 : 1;
	}
	IDXGIOutput_Release(out);
	if (!crtc_said || real != crtc_last_real) {
		crtc_said = 1;
		crtc_last_real = real;
		CTIL_N(frame_crtc)(real);
	}
}

static void kmt_close_win(uint32_t i)
{
	if (kmt_adapter[i] && p_kmt_close) {
		w32_kmt_close kc;
		kc.hAdapter = kmt_adapter[i];
		p_kmt_close(&kc);
	}
	kmt_adapter[i] = 0;
	kmt_vidpn[i] = 0;
	memset(kmt_dev[i], 0, sizeof kmt_dev[i]);
}

static int kmt_ensure_adapter(uint32_t i)
{
	MONITORINFOEXW mi;
	WCHAR dev[32];
	load_kmt();
	if (!p_kmt_close)
		return -1;
	memset(&mi, 0, sizeof mi);
	mi.cbSize = sizeof mi;
	memset(dev, 0, sizeof dev);
	if (GetMonitorInfoW(MonitorFromWindow(window[i], MONITOR_DEFAULTTONEAREST), (MONITORINFO *)&mi))
		memcpy(dev, mi.szDevice, sizeof dev);
	else if (output_dev[i][0])
		memcpy(dev, output_dev[i], sizeof dev);
	if (kmt_adapter[i] && dev[0] && memcmp(kmt_dev[i], dev, sizeof dev) != 0) {
		kmt_close_win(i);
		if (i == 0)
			crtc_kind_ask(0);
	}
	if (!kmt_adapter[i]) {
		int ok = 0;
		LONG open_st = (LONG)0xC00000BBu;
		const char *open_fn = "D3DKMTOpenAdapterFromGdiDisplayName";
		if (p_kmt_open_gdi && dev[0]) {
			w32_kmt_open_gdi ko;
			memset(&ko, 0, sizeof ko);
			memcpy(ko.DeviceName, dev, sizeof ko.DeviceName);
			open_st = p_kmt_open_gdi(&ko);
			if (open_st == 0 && ko.hAdapter) {
				kmt_adapter[i] = ko.hAdapter;
				kmt_vidpn[i] = ko.VidPnSourceId;
				memcpy(kmt_dev[i], dev, sizeof dev);
				ok = 1;
			}
		}
		if (!ok && p_kmt_open_hdc) {
			HDC hdc = GetDC(window[i]);
			open_fn = "D3DKMTOpenAdapterFromHdc";
			if (hdc) {
				w32_kmt_open_hdc kh;
				memset(&kh, 0, sizeof kh);
				kh.hDc = hdc;
				open_st = p_kmt_open_hdc(&kh);
				ReleaseDC(window[i], hdc);
				if (open_st == 0 && kh.hAdapter) {
					kmt_adapter[i] = kh.hAdapter;
					kmt_vidpn[i] = kh.VidPnSourceId;
					memcpy(kmt_dev[i], dev, sizeof dev);
					ok = 1;
				}
			}
		}
		if (!ok) {
			if (!kmt_refused[i]) {
				kmt_refused[i] = 1;
				fprintf(stderr, "window: %s: %s failed (NTSTATUS 0x%08lx) and no DXGI "
					"GetFrameStatistics swapchain is active: frame_vblank unavailable\n",
					CTIL_WINDOW_HOST, open_fn, (unsigned long)open_st);
			}
			return -1;
		}
	}
	return 0;
}

static int kmt_wait_vblank(uint32_t i, uint64_t *out_ns)
{
	w32_kmt_wait_vb wv;
	LONG st;
	load_kmt();
	if (!p_kmt_wait_vb || !p_kmt_close) {
		if (!kmt_refused[i]) {
			kmt_refused[i] = 1;
			fprintf(stderr, "window: %s: gdi32.dll D3DKMTWaitForVerticalBlankEvent unavailable and no "
				"DXGI GetFrameStatistics swapchain is active: frame_vblank unavailable\n",
				CTIL_WINDOW_HOST);
		}
		return -1;
	}
	if (kmt_ensure_adapter(i) != 0)
		return -1;
	wv.hAdapter = kmt_adapter[i];
	wv.hDevice = 0;
	wv.VidPnSourceId = kmt_vidpn[i];
	st = p_kmt_wait_vb(&wv);
	if (st != 0) {
		if (!kmt_refused[i]) {
			kmt_refused[i] = 1;
			fprintf(stderr, "window: %s: D3DKMTWaitForVerticalBlankEvent failed (NTSTATUS 0x%08lx) and no "
				"DXGI GetFrameStatistics swapchain is active: frame_vblank unavailable\n",
				CTIL_WINDOW_HOST, (unsigned long)st);
		}
		return -1;
	}
	*out_ns = CTIL_N(win_now_ns)();
	return 0;
}

static int kmt_get_scanline(uint32_t i, int *in_vblank, uint32_t *scanline)
{
	w32_kmt_scanline sl;
	LONG st;
	load_kmt();
	if (!p_kmt_scanline || !p_kmt_close) {
		if (!kmt_refused[i]) {
			kmt_refused[i] = 1;
			fprintf(stderr, "window: %s: gdi32.dll D3DKMTGetScanLine unavailable\n", CTIL_WINDOW_HOST);
		}
		return -1;
	}
	if (kmt_ensure_adapter(i) != 0)
		return -1;
	memset(&sl, 0, sizeof sl);
	sl.hAdapter = kmt_adapter[i];
	sl.VidPnSourceId = kmt_vidpn[i];
	st = p_kmt_scanline(&sl);
	if (st != 0) {
		if (!kmt_refused[i]) {
			kmt_refused[i] = 1;
			fprintf(stderr, "window: %s: D3DKMTGetScanLine failed (NTSTATUS 0x%08lx)\n",
				CTIL_WINDOW_HOST, (unsigned long)st);
		}
		return -1;
	}
	if (in_vblank)
		*in_vblank = sl.InVerticalBlank ? 1 : 0;
	if (scanline)
		*scanline = (uint32_t)sl.ScanLine;
	return 0;
}

static void flush_pending_vb(void)
{
	if (pending_vb_valid && CTIL_N(frame_next)() > pending_vb_seq) {
		pending_vb_valid = 0;
		CTIL_N(frame_vblank)(pending_vb_seq, pending_vb_ns, pending_vb_msc);
	}
}

static void dxgi_ring_reset(uint32_t i)
{
	memset(dxgi_pc_ring[i], 0, sizeof dxgi_pc_ring[i]);
	memset(dxgi_seq_ring[i], 0, sizeof dxgi_seq_ring[i]);
	memset(dxgi_seen_ring[i], 0, sizeof dxgi_seen_ring[i]);
}

static int dxgi_poll_stats(uint32_t i)
{
	DXGI_FRAME_STATISTICS fs;
	HRESULT hr;
	if (!dxgi_sc[i])
		return 0;
	memset(&fs, 0, sizeof fs);
	hr = IDXGISwapChain_GetFrameStatistics(dxgi_sc[i], &fs);
	if (hr == DXGI_ERROR_FRAME_STATISTICS_DISJOINT) {
		dxgi_ring_reset(i);
		dxgi_last_pc[i] = fs.PresentCount;
		return 0;
	}
	if (FAILED(hr)) {
		if (!dxgi_stats_refused[i]) {
			dxgi_stats_refused[i] = 1;
			fprintf(stderr, "window: %s: DXGI GetFrameStatistics failed (HRESULT 0x%08lx) and no "
				"D3DKMTWaitForVerticalBlankEvent is active on this path: frame_vblank unavailable\n",
				CTIL_WINDOW_HOST, (unsigned long)hr);
		}
		return -1;
	}
	if ((int32_t)(fs.PresentCount - dxgi_last_pc[i]) > 0 && fs.SyncQPCTime.QuadPart > 0) {
		uint64_t ns = qpc_to_ns(fs.SyncQPCTime.QuadPart);
		uint64_t msc = (uint64_t)fs.SyncRefreshCount;
		uint32_t slot = fs.PresentCount % DXGI_SEQS;
		if (i == 0 && dxgi_seen_ring[i][slot] && dxgi_pc_ring[i][slot] == fs.PresentCount) {
			/* defer until caller's frame_shown() advances frame_next() past this show's seq */
			if (CTIL_N(frame_next)() <= dxgi_seq_ring[i][slot])
				return 0;
			dxgi_seen_ring[i][slot] = 0;
			dxgi_last_pc[i] = fs.PresentCount;
			CTIL_N(win_vsync)(i, ns, msc);
			CTIL_N(frame_vblank)(dxgi_seq_ring[i][slot], ns, msc);
		} else {
			dxgi_last_pc[i] = fs.PresentCount;
			CTIL_N(win_vsync)(i, ns, msc);
		}
		if (i == 0)
			crtc_kind_ask(0);
	}
	return 0;
}
#else
static void crtc_kind_ask(uint32_t i)
{
	if (i != 0 || crtc_refused)
		return;
	crtc_refused = 1;
	fprintf(stderr, "window: %s: GDI-only build (CTIL_WINDOW_GDI) has no DXGI output or D3DKMT: "
		"the display's kind is not said (frame_crtc), assumed row kept (KIT_FRAME_CRTC=real says otherwise)\n",
		CTIL_WINDOW_HOST);
}
#endif

int CTIL_N(win_available)(void)
{
	return 1;
}

static uint32_t scale_q16(HWND hwnd);

/* the primary display's work area (SPI_GETWORKAREA [W32-SPI]: the screen less the task bar), logical w | h << 16 */
uint32_t CTIL_N(win_display)(void)
{
	RECT r;
	uint32_t d = 0;
	if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &r, 0) && r.right > r.left && r.bottom > r.top) {
		d = (uint32_t)((r.right - r.left) & 0xFFFF) | (uint32_t)((r.bottom - r.top) & 0xFFFF) << 16;
		d = CTIL_N(win_logical_of)(d, scale_q16(NULL));
	}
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
		if (wp == SIZE_MAXHIDE || wp == SIZE_MAXSHOW)
			return 0;
		if (wp == SIZE_MINIMIZED) {
			note(i, CTIL_WIN_EV_MINIMISE, 1);
			return 0;
		}
		if (wp != SIZE_RESTORED && wp != SIZE_MAXIMIZED)
			return 0;
		if (CTIL_N(win_load32)(&CTIL_N(win).flags[i]) & CTIL_WIN_MINIMISED)
			note(i, CTIL_WIN_EV_MINIMISE, 0);
		note(i, CTIL_WIN_EV_MAXIMISE, wp == SIZE_MAXIMIZED ? 1 : 0);
		note(i, CTIL_WIN_EV_RESIZE, (uint32_t)(LOWORD(lp)) | (uint32_t)HIWORD(lp) << 16);
		return 0;
	case WM_MOVE:
		if (!self_move[i] && CTIL_N(win).mode[i] == CTIL_WIN_WINDOWED &&
		    !IsIconic(hwnd) && !IsZoomed(hwnd)) {
			RECT wr;
			if (GetWindowRect(hwnd, &wr)) {
				if (!placed_ok[i]) {
					placed_x[i] = wr.left;
					placed_y[i] = wr.top;
					placed_ok[i] = 1;
				} else if (wr.left != placed_x[i] || wr.top != placed_y[i]) {
					user_moved[i] = 1;
				}
			}
		}
		return 0;
	case WM_SETFOCUS:
		note(i, CTIL_WIN_EV_FOCUS, 1);
		return 0;
	case WM_KILLFOCUS:
		note(i, CTIL_WIN_EV_FOCUS, 0);
#ifdef CTIL_INPUT_WINMM
		CTIL_N(winmsg_blur)(CTIL_N(win_now_ns)());
#endif
#if defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB)
		CTIL_N(winraw_blur)(CTIL_N(win_now_ns)());
#endif
		return 0;
#ifdef WM_DPICHANGED /* Windows 8.1's: not in the headers of a Windows 98 build, and never sent there */
	case WM_DPICHANGED: {
		uint32_t q16 = (uint32_t)(((uint64_t)LOWORD(wp) << 16) / 96);
		MONITORINFO mi;
		mi.cbSize = sizeof mi;
		if (i == 0 && GetMonitorInfoW(MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST), &mi) &&
		    mi.rcWork.right > mi.rcWork.left && mi.rcWork.bottom > mi.rcWork.top) {
			uint32_t d = (uint32_t)((mi.rcWork.right - mi.rcWork.left) & 0xFFFF) |
				     (uint32_t)((mi.rcWork.bottom - mi.rcWork.top) & 0xFFFF) << 16;
			CTIL_N(win).display = CTIL_N(win_logical_of)(d, q16);
		}
		note(i, CTIL_WIN_EV_SCALE, q16);
		break;
	}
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
#if defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB)
	case WM_INPUT:
		CTIL_N(winraw_input)(hwnd, lp, CTIL_N(win_now_ns)());
		break; /* DefWindowProc frees the input [W32-RAW] */
	case WM_DEVICECHANGE:
		if (wp == 0x0007u || wp == 0x8000u) /* DBT_DEVNODES_CHANGED | DBT_DEVICEARRIVAL */
			CTIL_N(winraw_device_change)();
		break;
#endif
#if defined(WM_POINTERDOWN) && (defined(CTIL_INPUT_WINMM) || defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB))
	case WM_POINTERDOWN:
	case WM_POINTERUP:
	case WM_POINTERCAPTURECHANGED: {
		uint32_t pid = (uint32_t)LOWORD(wp);
		int is_touch = win_pointer_is_touch(pid);
		int down = msg == WM_POINTERDOWN;
		if (is_touch) {
#ifdef CTIL_INPUT_WINMM
			CTIL_N(winmsg_pointer)(pid, down, 1, CTIL_N(win_now_ns)());
#endif
#if defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB)
			CTIL_N(winraw_pointer)(pid, down, 1, CTIL_N(win_now_ns)());
#endif
		}
		break;
	}
#endif
	default:
		break;
	}
	return DefWindowProcW(hwnd, msg, wp, lp);
}

/* window I at W x H (logical) of client area, or the largest of its shape its monitor's work area takes */
static void frame_insets(DWORD style, DWORD ex_style, int32_t *fw, int32_t *fh)
{
	RECT r;
	r.left = r.top = r.right = r.bottom = 0;
	AdjustWindowRectEx(&r, style, FALSE, ex_style);
	*fw = (int32_t)(r.right - r.left);
	*fh = (int32_t)(r.bottom - r.top);
}

static void fit(uint32_t i, uint32_t width, uint32_t height)
{
	MONITORINFO mi;
	RECT wa, cur, cli;
	uint32_t q16 = CTIL_N(win).scale_q16[i];
	uint64_t w = q16 && q16 != 65536 ? ((uint64_t)width * q16 + 32768) >> 16 : width;
	uint64_t h = q16 && q16 != 65536 ? ((uint64_t)height * q16 + 32768) >> 16 : height;
	DWORD style = (DWORD)GetWindowLongPtrW(window[i], GWL_STYLE);
	DWORD ex_style = (DWORD)GetWindowLongPtrW(window[i], GWL_EXSTYLE);
	int32_t fw = 0, fh = 0, out_w, out_h;
	uint32_t cw, ch;
	int have_wa = 0, have_cur = 0;
	if (!w)
		w = 1;
	if (!h)
		h = 1;
	mi.cbSize = sizeof mi;
	if (GetMonitorInfoW(MonitorFromWindow(window[i], MONITOR_DEFAULTTONEAREST), &mi) &&
	    mi.rcWork.right > mi.rcWork.left && mi.rcWork.bottom > mi.rcWork.top) {
		wa = mi.rcWork;
		have_wa = 1;
	} else if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &wa, 0) && wa.right > wa.left && wa.bottom > wa.top) {
		have_wa = 1;
	}
	have_cur = GetWindowRect(window[i], &cur) ? 1 : 0;
	if (have_cur && GetClientRect(window[i], &cli) &&
	    (cur.right - cur.left) > (cli.right - cli.left) &&
	    (cur.bottom - cur.top) > (cli.bottom - cli.top)) {
		fw = (int32_t)((cur.right - cur.left) - (cli.right - cli.left));
		fh = (int32_t)((cur.bottom - cur.top) - (cli.bottom - cli.top));
	} else {
		frame_insets(style, ex_style, &fw, &fh);
	}
	ctil_win_fit_client_in_work_area(w > 0xFFFFFFFFu ? 0xFFFFFFFFu : (uint32_t)w,
					 h > 0xFFFFFFFFu ? 0xFFFFFFFFu : (uint32_t)h,
					 have_wa ? (int32_t)(wa.right - wa.left) : 0,
					 have_wa ? (int32_t)(wa.bottom - wa.top) : 0, fw, fh, &cw, &ch);
	out_w = (int32_t)cw + fw;
	out_h = (int32_t)ch + fh;
	if (have_wa && have_cur) {
		int32_t nx, ny;
		ctil_win_place_in_work_area((int32_t)wa.left, (int32_t)wa.top,
					    (int32_t)wa.right, (int32_t)wa.bottom,
					    (int32_t)cur.left, (int32_t)cur.top,
					    out_w, out_h, user_moved[i], &nx, &ny);
		self_move[i]++;
		SetWindowPos(window[i], NULL, nx, ny, out_w, out_h, SWP_NOZORDER | SWP_NOACTIVATE);
		self_move[i]--;
		if (GetWindowRect(window[i], &cur)) {
			placed_x[i] = cur.left;
			placed_y[i] = cur.top;
			placed_ok[i] = 1;
		}
	} else {
		self_move[i]++;
		SetWindowPos(window[i], NULL, 0, 0, out_w, out_h, SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE);
		self_move[i]--;
	}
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
		if (CTIL_N(win).mode[i] == CTIL_WIN_WINDOWED) {
			windowed_place[i].length = sizeof windowed_place[i];
			windowed_place_ok[i] = GetWindowPlacement(h, &windowed_place[i]) ? 1 : 0;
			GetWindowRect(h, &windowed_rect[i]);
		}
		note(i, CTIL_WIN_EV_MODE, m);
		self_move[i]++;
		SetWindowLongPtrW(h, GWL_STYLE, WS_POPUP | WS_VISIBLE);
		SetWindowPos(h, HWND_TOP, mi.rcMonitor.left, mi.rcMonitor.top, mi.rcMonitor.right - mi.rcMonitor.left,
			     mi.rcMonitor.bottom - mi.rcMonitor.top, SWP_FRAMECHANGED);
		self_move[i]--;
	} else if (windowed_place_ok[i]) {
		RECT wr;
		note(i, CTIL_WIN_EV_MODE, m);
		self_move[i]++;
		/* leave WS_MAXIMIZE off here so SetWindowPlacement applies SW_SHOWMAXIMIZED and fires WM_SIZE */
		SetWindowLongPtrW(h, GWL_STYLE, WS_OVERLAPPEDWINDOW | WS_VISIBLE);
		SetWindowPlacement(h, &windowed_place[i]);
		SetWindowPos(h, HWND_NOTOPMOST, 0, 0, 0, 0,
			     SWP_NOMOVE | SWP_NOSIZE | SWP_NOOWNERZORDER | SWP_FRAMECHANGED);
		self_move[i]--;
		if (!IsIconic(h) && !IsZoomed(h) && GetWindowRect(h, &wr)) {
			placed_x[i] = wr.left;
			placed_y[i] = wr.top;
			placed_ok[i] = 1;
		}
	} else {
		RECT *r = &windowed_rect[i];
		RECT wr;
		note(i, CTIL_WIN_EV_MODE, m);
		self_move[i]++;
		SetWindowLongPtrW(h, GWL_STYLE, WS_OVERLAPPEDWINDOW | WS_VISIBLE);
		SetWindowPos(h, HWND_NOTOPMOST, r->left, r->top, r->right - r->left, r->bottom - r->top, SWP_FRAMECHANGED);
		self_move[i]--;
		if (!IsIconic(h) && !IsZoomed(h) && GetWindowRect(h, &wr)) {
			placed_x[i] = wr.left;
			placed_y[i] = wr.top;
			placed_ok[i] = 1;
		}
	}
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
			if (!(CTIL_N(win_load32)(&s->flags[i]) & (CTIL_WIN_MAXIMISED | CTIL_WIN_MINIMISED)) &&
			    !IsIconic(window[i]) && !IsZoomed(window[i]))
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
	RECT r, wa, wr;
	int32_t x = (int32_t)CW_USEDEFAULT, y = (int32_t)CW_USEDEFAULT;
	int32_t fw = 0, fh = 0;
	uint32_t cw, ch;
	int have_wa = 0;
	windowed_place_ok[i] = 0;
	user_moved[i] = 0;
	self_move[i] = 0;
	placed_ok[i] = 0;
#if CTIL_WIN_N > 1 && CTIL_SCREENS > 1
	if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &wa, 0) &&
	    wa.right > wa.left && wa.bottom > wa.top)
		have_wa = 1;
#else
	{
		/* one window belongs in the middle of the work area of the monitor with the cursor */
		POINT cur;
		HMONITOR mon = NULL;
		MONITORINFO mi;
		mi.cbSize = sizeof mi;
		if (GetCursorPos(&cur))
			mon = MonitorFromPoint(cur, MONITOR_DEFAULTTONEAREST);
		if (!mon) {
			POINT origin = {0, 0};
			mon = MonitorFromPoint(origin, MONITOR_DEFAULTTOPRIMARY);
		}
		if (mon && GetMonitorInfoW(mon, &mi) &&
		    mi.rcWork.right > mi.rcWork.left && mi.rcWork.bottom > mi.rcWork.top) {
			wa = mi.rcWork;
			have_wa = 1;
		} else if (SystemParametersInfoW(SPI_GETWORKAREA, 0, &wa, 0) &&
			   wa.right > wa.left && wa.bottom > wa.top) {
			have_wa = 1;
		}
	}
#endif
	frame_insets(style, 0, &fw, &fh);
	ctil_win_fit_client_in_work_area(req.w, req.h,
					 have_wa ? (int32_t)(wa.right - wa.left) : 0,
					 have_wa ? (int32_t)(wa.bottom - wa.top) : 0, fw, fh, &cw, &ch);
	r.left = r.top = 0;
	r.right = (LONG)cw;
	r.bottom = (LONG)ch;
	AdjustWindowRectEx(&r, style, FALSE, 0);
#if CTIL_WIN_N > 1 && CTIL_SCREENS > 1
	{
		/* a multiplexer's windows where the layout puts them (window.c win_place), in the work area */
		CTIL_N(win_place)(i, cw, ch, &x, &y);
		if (have_wa) {
			x += (int32_t)wa.left;
			y += (int32_t)wa.top;
			ctil_win_place_in_work_area((int32_t)wa.left, (int32_t)wa.top,
						    (int32_t)wa.right, (int32_t)wa.bottom, x, y,
						    (int32_t)(r.right - r.left), (int32_t)(r.bottom - r.top),
						    1, &x, &y);
		}
		user_moved[i] = 1;
	}
#else
	if (have_wa)
		ctil_win_center_in_work_area((int32_t)wa.left, (int32_t)wa.top,
					     (int32_t)wa.right, (int32_t)wa.bottom,
					     (int32_t)(r.right - r.left), (int32_t)(r.bottom - r.top), &x, &y);
#endif
	self_move[i]++;
	window[i] = CreateWindowExW(0, class_name, L"", style, x, y, r.right - r.left, r.bottom - r.top, NULL, NULL,
				    instance, NULL);
	self_move[i]--;
	if (!window[i]) {
		fprintf(stderr, "window: CreateWindowExW: error %lu\n", (unsigned long)GetLastError());
		req.result = -1;
		return;
	}
	CTIL_N(win_reset)(i);
	{
		uint32_t q16 = scale_q16(window[i]);
		MONITORINFO mi;
		mi.cbSize = sizeof mi;
		if (GetMonitorInfoW(MonitorFromWindow(window[i], MONITOR_DEFAULTTONEAREST), &mi) &&
		    mi.rcWork.right > mi.rcWork.left && mi.rcWork.bottom > mi.rcWork.top) {
			uint32_t d = (uint32_t)((mi.rcWork.right - mi.rcWork.left) & 0xFFFF) |
				     (uint32_t)((mi.rcWork.bottom - mi.rcWork.top) & 0xFFFF) << 16;
			CTIL_N(win).display = CTIL_N(win_logical_of)(d, q16);
		} else if (!CTIL_N(win).display) {
			CTIL_N(win_display)();
		}
		note(i, CTIL_WIN_EV_SCALE, q16);
	}
	note(i, CTIL_WIN_EV_REFRESH, refresh_mhz(window[i]));
	self_move[i]++;
	ShowWindow(window[i], SW_SHOWNORMAL);
	/* First ShowWindow in a process obeys STARTUPINFO.wShowWindow (SW_HIDE under piped runners). */
	if (!IsWindowVisible(window[i]))
		ShowWindow(window[i], SW_SHOWNORMAL);
	self_move[i]--;
	if (GetWindowRect(window[i], &wr)) {
		placed_x[i] = wr.left;
		placed_y[i] = wr.top;
		placed_ok[i] = 1;
	}
	if (req.flags & CTIL_WIN_OPEN_FULLSCREEN)
		set_mode(i, CTIL_WIN_BORDERLESS);
	GetClientRect(window[i], &r);
	note(i, CTIL_WIN_EV_RESIZE, (uint32_t)(r.right & 0xFFFF) | (uint32_t)(r.bottom & 0xFFFF) << 16);
#if defined(CTIL_INPUT_RAWINPUT) || defined(CTIL_WINRAW_KB)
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
					user_moved[m.wParam] = 0;
					self_move[m.wParam] = 0;
					placed_ok[m.wParam] = 0;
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
	if (req.result == 0) {
		opened++;
		if (i == 0)
			crtc_kind_ask(0);
	}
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
#ifndef CTIL_WINDOW_GDI
	if (i == 0)
		flush_pending_vb();
	if (dxgi_sc[i]) {
		dxgi_poll_stats(i);
		IDXGISwapChain_Release(dxgi_sc[i]);
		dxgi_sc[i] = NULL;
	}
	if (dxgi_waitable[i]) {
		CloseHandle(dxgi_waitable[i]);
		dxgi_waitable[i] = NULL;
	}
	dxgi_flags[i] = 0;
	dxgi_ring_reset(i);
	dxgi_last_pc[i] = 0;
	kmt_close_win(i);
	memset(output_dev[i], 0, sizeof output_dev[i]);
	kmt_msc[i] = 0;
	kmt_refused[i] = 0;
	dxgi_stats_refused[i] = 0;
	if (i == 0) {
		pending_vb_valid = 0;
		crtc_said = 0;
		crtc_last_real = -1;
		crtc_refused = 0;
	}
#else
	kmt_refused[i] = 0;
	if (i == 0)
		crtc_refused = 0;
#endif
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
#ifndef CTIL_WINDOW_GDI
	flush_pending_vb();
	for (i = 0; i < CTIL_WIN_N; i++)
		if (dxgi_sc[i])
			dxgi_poll_stats(i);
#endif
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
	int hidden;
	if (!window[i] || !dib[i] || width != dib_w[i] || height != dib_h[i])
		return -1;
#ifndef CTIL_WINDOW_GDI
	if (i == 0)
		flush_pending_vb();
#endif
	hidden = IsIconic(window[i]) || !IsWindowVisible(window[i]);
	GetClientRect(window[i], &r);
	if (r.right <= 0 || r.bottom <= 0)
		hidden = 1;
	dc = GetDC(window[i]);
	if (!dc)
		return -1;
	if (!hidden) {
		RECT clip;
		if (GetClipBox(dc, &clip) == NULLREGION)
			hidden = 1;
	}
	if (!hidden) {
		SetStretchBltMode(dc, COLORONCOLOR);
		StretchBlt(dc, 0, 0, r.right, r.bottom, dib_dc[i], 0, 0, (int)width, (int)height, SRCCOPY);
	}
	ReleaseDC(window[i], dc);
	GdiFlush();
#ifndef CTIL_WINDOW_GDI
	if (!hidden && CTIL_N(win).present[i] == CTIL_WIN_FIFO) {
		uint64_t seq = i == 0 ? CTIL_N(frame_next)() : 0;
		uint64_t ns = 0;
		if (kmt_wait_vblank(i, &ns) == 0) {
			uint64_t msc = ++kmt_msc[i];
			CTIL_N(win_vsync)(i, ns, msc);
			if (i == 0) {
				pending_vb_seq = seq;
				pending_vb_ns = ns;
				pending_vb_msc = msc;
				pending_vb_valid = 1;
			}
		} else {
			/* D3DKMT unavailable (refusal already printed): pace via DwmFlush if available without
			   fabricating a vblank timestamp */
			load_dwm();
			if (p_dwm_flush)
				p_dwm_flush();
		}
	}
#else
	if (i == 0 && !kmt_refused[i]) {
		kmt_refused[i] = 1;
		fprintf(stderr, "window: %s: GDI-only build (CTIL_WINDOW_GDI) has no DXGI GetFrameStatistics or "
			"D3DKMTWaitForVerticalBlankEvent: frame_vblank unavailable\n", CTIL_WINDOW_HOST);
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

int CTIL_N(win_dxgi_swapchain)(uint32_t w, void *swapchain)
{
#ifdef CTIL_WINDOW_GDI
	(void)w;
	(void)swapchain;
	fprintf(stderr, "window: %s: GDI-only build (CTIL_WINDOW_GDI) has no DXGI swapchain or "
		"GetFrameStatistics\n", CTIL_WINDOW_HOST);
	return -1;
#else
	uint32_t i = CTIL_WIN_I(w);
	if (!window[i]) {
		fprintf(stderr, "window: %s: win_dxgi_swapchain: window %u is not open\n", CTIL_WINDOW_HOST, w);
		return -1;
	}
	if (swapchain)
		IDXGISwapChain_AddRef((IDXGISwapChain *)swapchain);
	if (dxgi_waitable[i]) {
		CloseHandle(dxgi_waitable[i]);
		dxgi_waitable[i] = NULL;
	}
	if (dxgi_sc[i])
		IDXGISwapChain_Release(dxgi_sc[i]);
	dxgi_sc[i] = (IDXGISwapChain *)swapchain;
	dxgi_flags[i] = 0;
	dxgi_last_pc[i] = 0;
	dxgi_stats_refused[i] = 0;
	dxgi_ring_reset(i);
	if (swapchain) {
#ifdef WINWIN_HAVE_DXGI1_2
		IDXGISwapChain1 *sc1 = NULL;
		if (SUCCEEDED(IDXGISwapChain_QueryInterface(dxgi_sc[i], &w32_IID_IDXGISwapChain1,
							    (void **)&sc1)) && sc1) {
			DXGI_SWAP_CHAIN_DESC1 d1;
			memset(&d1, 0, sizeof d1);
			if (SUCCEEDED(IDXGISwapChain1_GetDesc1(sc1, &d1)))
				dxgi_flags[i] = (uint32_t)d1.Flags;
			IDXGISwapChain1_Release(sc1);
		}
#endif
#ifdef WINWIN_HAVE_DXGI1_3
		if (dxgi_flags[i] & DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT) {
			IDXGISwapChain2 *sc2 = NULL;
			if (SUCCEEDED(IDXGISwapChain_QueryInterface(dxgi_sc[i], &w32_IID_IDXGISwapChain2,
								    (void **)&sc2)) && sc2) {
				IDXGISwapChain2_SetMaximumFrameLatency(sc2, 1u);
				dxgi_waitable[i] = IDXGISwapChain2_GetFrameLatencyWaitableObject(sc2);
				IDXGISwapChain2_Release(sc2);
			}
		}
#endif
		crtc_kind_ask(i);
	}
	return 0;
#endif
}

int CTIL_N(win_dxgi_tearing_supported)(void)
{
#if defined(CTIL_WINDOW_GDI) || !defined(WINWIN_HAVE_DXGI1_5)
	return 0;
#else
	if (!dxgi_tearing_probed) {
		IDXGIFactory1 *fac1 = NULL;
		IDXGIFactory5 *fac5 = NULL;
		BOOL ok = FALSE;
		dxgi_tearing_probed = 1;
		dxgi_tearing_ok = 0;
		load_dxgi();
		if (p_create_dxgi && SUCCEEDED(p_create_dxgi(&w32_IID_IDXGIFactory1, (void **)&fac1)) && fac1) {
			if (SUCCEEDED(IDXGIFactory1_QueryInterface(fac1, &w32_IID_IDXGIFactory5,
								   (void **)&fac5)) && fac5) {
				if (SUCCEEDED(IDXGIFactory5_CheckFeatureSupport(
					    fac5, DXGI_FEATURE_PRESENT_ALLOW_TEARING, &ok, sizeof ok)) && ok)
					dxgi_tearing_ok = 1;
				IDXGIFactory5_Release(fac5);
			}
			IDXGIFactory1_Release(fac1);
		}
	}
	return dxgi_tearing_ok;
#endif
}

int CTIL_N(win_dxgi_create_swapchain)(uint32_t w, void *factory_or_null, void *device_or_queue,
				      uint32_t width, uint32_t height, uint32_t format, uint32_t buffer_count,
				      int want_waitable, int want_tearing,
				      void **out_swapchain, uint32_t *out_flags, void **out_waitable)
{
#if defined(CTIL_WINDOW_GDI) || !defined(WINWIN_HAVE_DXGI1_2)
	(void)w;
	(void)factory_or_null;
	(void)device_or_queue;
	(void)width;
	(void)height;
	(void)format;
	(void)buffer_count;
	(void)want_waitable;
	(void)want_tearing;
	if (out_swapchain)
		*out_swapchain = NULL;
	if (out_flags)
		*out_flags = 0;
	if (out_waitable)
		*out_waitable = NULL;
	fprintf(stderr, "window: %s: DXGI Flip Model swapchain creation unavailable in this build\n",
		CTIL_WINDOW_HOST);
	return -1;
#else
	uint32_t i = CTIL_WIN_I(w);
	IDXGIFactory2 *fac2 = NULL;
	int owned_fac = 0;
	DXGI_SWAP_CHAIN_DESC1 scd;
	IDXGISwapChain1 *sc1 = NULL;
	HRESULT hr;
	if (out_swapchain)
		*out_swapchain = NULL;
	if (out_flags)
		*out_flags = 0;
	if (out_waitable)
		*out_waitable = NULL;
	if (!window[i] || !device_or_queue || !out_swapchain) {
		fprintf(stderr, "window: %s: win_dxgi_create_swapchain: invalid window %u or device\n",
			CTIL_WINDOW_HOST, w);
		return -1;
	}
	if (factory_or_null) {
		hr = IUnknown_QueryInterface((IUnknown *)factory_or_null, &w32_IID_IDXGIFactory2, (void **)&fac2);
		if (FAILED(hr) || !fac2) {
			fprintf(stderr, "window: %s: QueryInterface(IDXGIFactory2) failed (HRESULT 0x%08lx)\n",
				CTIL_WINDOW_HOST, (unsigned long)hr);
			return -1;
		}
		owned_fac = 1;
	} else {
		IDXGIFactory1 *fac1 = NULL;
		load_dxgi();
		if (!p_create_dxgi) {
			fprintf(stderr, "window: %s: dxgi.dll (CreateDXGIFactory1) unavailable\n", CTIL_WINDOW_HOST);
			return -1;
		}
		hr = p_create_dxgi(&w32_IID_IDXGIFactory1, (void **)&fac1);
		if (FAILED(hr) || !fac1) {
			fprintf(stderr, "window: %s: CreateDXGIFactory1 failed (HRESULT 0x%08lx)\n",
				CTIL_WINDOW_HOST, (unsigned long)hr);
			return -1;
		}
		hr = IDXGIFactory1_QueryInterface(fac1, &w32_IID_IDXGIFactory2, (void **)&fac2);
		IDXGIFactory1_Release(fac1);
		if (FAILED(hr) || !fac2) {
			fprintf(stderr, "window: %s: IDXGIFactory2 unavailable (HRESULT 0x%08lx)\n",
				CTIL_WINDOW_HOST, (unsigned long)hr);
			return -1;
		}
		owned_fac = 1;
	}
	memset(&scd, 0, sizeof scd);
	scd.Width = width;
	scd.Height = height;
	scd.Format = (DXGI_FORMAT)(format ? format : (uint32_t)DXGI_FORMAT_B8G8R8A8_UNORM);
	scd.SampleDesc.Count = 1;
	scd.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;
	scd.BufferCount = buffer_count >= 2u ? buffer_count : 2u;
	scd.Scaling = DXGI_SCALING_STRETCH;
	scd.SwapEffect = DXGI_SWAP_EFFECT_FLIP_DISCARD;
	scd.AlphaMode = DXGI_ALPHA_MODE_UNSPECIFIED;
	if (want_tearing && CTIL_N(win_dxgi_tearing_supported)())
		scd.Flags |= DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING;
	if (want_waitable)
		scd.Flags |= DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT;

	hr = IDXGIFactory2_CreateSwapChainForHwnd(fac2, (IUnknown *)device_or_queue, window[i], &scd, NULL, NULL, &sc1);
	if (FAILED(hr) && (scd.Flags & DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING)) {
		scd.Flags &= ~(UINT)DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING;
		hr = IDXGIFactory2_CreateSwapChainForHwnd(fac2, (IUnknown *)device_or_queue, window[i], &scd, NULL,
							  NULL, &sc1);
	}
	if (FAILED(hr) && (scd.Flags & DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT)) {
		scd.Flags &= ~(UINT)DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT;
		hr = IDXGIFactory2_CreateSwapChainForHwnd(fac2, (IUnknown *)device_or_queue, window[i], &scd, NULL,
							  NULL, &sc1);
	}
	if (FAILED(hr) || !sc1) {
		fprintf(stderr, "window: %s: CreateSwapChainForHwnd(FLIP_DISCARD) failed (HRESULT 0x%08lx)\n",
			CTIL_WINDOW_HOST, (unsigned long)hr);
		if (owned_fac)
			IDXGIFactory2_Release(fac2);
		return -1;
	}
	IDXGIFactory2_MakeWindowAssociation(fac2, window[i], DXGI_MWA_NO_ALT_ENTER);
	if (owned_fac)
		IDXGIFactory2_Release(fac2);

	if (CTIL_N(win_dxgi_swapchain)(w, sc1) != 0) {
		IDXGISwapChain1_Release(sc1);
		return -1;
	}
	*out_swapchain = (void *)sc1;
	if (out_flags)
		*out_flags = dxgi_flags[i] ? dxgi_flags[i] : (uint32_t)scd.Flags;
	if (out_waitable)
		*out_waitable = (void *)dxgi_waitable[i];
	return 0;
#endif
}

void *CTIL_N(win_dxgi_waitable)(uint32_t w)
{
#ifdef CTIL_WINDOW_GDI
	(void)w;
	return NULL;
#else
	return (void *)dxgi_waitable[CTIL_WIN_I(w)];
#endif
}

uint32_t CTIL_N(win_dxgi_present_flags)(uint32_t w, int vsync_off)
{
#ifdef CTIL_WINDOW_GDI
	(void)w;
	(void)vsync_off;
	return 0;
#else
	uint32_t i = CTIL_WIN_I(w);
	BOOL fs_now = FALSE;
	if (!vsync_off || !dxgi_sc[i] || !(dxgi_flags[i] & DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING))
		return 0;
	if (SUCCEEDED(IDXGISwapChain_GetFullscreenState(dxgi_sc[i], &fs_now, NULL)) && fs_now)
		return 0;
	return DXGI_PRESENT_ALLOW_TEARING;
#endif
}

int CTIL_N(win_d3dkmt_wait_vblank)(uint32_t w, uint64_t *out_ns)
{
#ifdef CTIL_WINDOW_GDI
	(void)w;
	(void)out_ns;
	fprintf(stderr, "window: %s: GDI-only build (CTIL_WINDOW_GDI) has no D3DKMTWaitForVerticalBlankEvent\n",
		CTIL_WINDOW_HOST);
	return -1;
#else
	uint32_t i = CTIL_WIN_I(w);
	uint64_t ns = 0;
	if (!window[i]) {
		fprintf(stderr, "window: %s: win_d3dkmt_wait_vblank: window %u is not open\n", CTIL_WINDOW_HOST, w);
		return -1;
	}
	if (kmt_wait_vblank(i, &ns) != 0)
		return -1;
	CTIL_N(win_vsync)(i, ns, ++kmt_msc[i]);
	if (out_ns)
		*out_ns = ns;
	return 0;
#endif
}

int CTIL_N(win_d3dkmt_scanline)(uint32_t w, int *in_vblank, uint32_t *scanline)
{
#ifdef CTIL_WINDOW_GDI
	(void)w;
	(void)in_vblank;
	(void)scanline;
	fprintf(stderr, "window: %s: GDI-only build (CTIL_WINDOW_GDI) has no D3DKMTGetScanLine\n", CTIL_WINDOW_HOST);
	return -1;
#else
	uint32_t i = CTIL_WIN_I(w);
	if (!window[i]) {
		fprintf(stderr, "window: %s: win_d3dkmt_scanline: window %u is not open\n", CTIL_WINDOW_HOST, w);
		return -1;
	}
	return kmt_get_scanline(i, in_vblank, scanline);
#endif
}

int CTIL_N(win_dxgi_presented)(uint32_t w, uint32_t present_count)
{
#ifdef CTIL_WINDOW_GDI
	(void)w;
	(void)present_count;
	fprintf(stderr, "window: %s: GDI-only build (CTIL_WINDOW_GDI) has no DXGI GetFrameStatistics\n",
		CTIL_WINDOW_HOST);
	return -1;
#else
	uint32_t i = CTIL_WIN_I(w);
	if (!window[i] || !dxgi_sc[i]) {
		fprintf(stderr, "window: %s: win_dxgi_presented: no active DXGI swapchain on window %u "
			"(DXGI GetFrameStatistics unavailable)\n", CTIL_WINDOW_HOST, w);
		return -1;
	}
	if (i == 0) {
		uint32_t slot = present_count % DXGI_SEQS;
		dxgi_pc_ring[i][slot] = present_count;
		dxgi_seq_ring[i][slot] = CTIL_N(frame_next)();
		dxgi_seen_ring[i][slot] = 1;
	}
	return dxgi_poll_stats(i);
#endif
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
