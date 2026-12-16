/* backend.c - a window back end run against a real window system (tests/window/backend.cmake): the sdl3 back end
 * on SDL's offscreen driver, x11_xcb, x11_xlib and x11_raw on Xvfb, win_raw under wine (on an Xvfb of its own).
 * Exit 77 (skipped) when the back end has no
 * display. The X11 checks (the readback, the close) go through a connection of the test's own (XCB), so that they
 * see the server's side whichever back end made the window.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * What it checks, each window of the build (CTIL_WIN_N: 2 with the multiplexer):
 *   open        OPEN set, a RESIZE to the size asked noted with a stamp, focus or not
 *   picture     two pictures stored in place and shown; on X11 the window's pixels read back (GetImage): the
 *               stores' pixels at the window's size, then scaled 2x by Render's nearest transform
 *   fit         a logical 400x300 wanted -> the window at 400x300 pixels (scale 1)
 *   full screen wanted -> the mode and the display's size; windowed -> the size before it again
 *   close       the window system's close (X11: a WM_DELETE_WINDOW message sent by another client) -> CLOSE,
 *               its stamp, the ring's event with its window
 *   Vulkan      (CTIL_TEST_VK, lavapipe through VK_DRIVER_FILES) the window's surface made and supported
 *   Present     (CTIL_TEST_PRESENT: x11_raw, x11_xcb) the shows completed: the vsync stamp (UST) and MSC set,
 *               the MSC rising; the connection's fd given (CTIL_WIN_NATIVE_FD)
 *   the frame   (x11_xcb, x11_xlib: the frame's table, hostframe.h, played here as framewait.h and screen.c play
 *               it) the display's kind said from RandR's providers (Xvfb: none, a server's timer), and each shown
 *               completion the frame_vblank of the frame it showed: the vsync stamp's UST and MSC
 */
#define _XOPEN_SOURCE 700 /* struct timespec and nanosleep under -std=c99, as tests/audio/oss.c */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#ifdef CTIL_TEST_VK
#include <vulkan/vulkan.h>
#endif
#if defined(CTIL_WINDOW_X11)
#include <xcb/xcb.h>
#endif
#if defined(CTIL_WINDOW_WIN)
#include <windows.h>
#endif
#include "window.h"
#if defined(CTIL_WINDOW_X11_XCB) || defined(CTIL_WINDOW_X11_XLIB) || defined(CTIL_WINDOW_WIN_RAW)
#include "hostframe.h"
#define T_FRAME 1
#elif defined(CTIL_WINDOW_WIN)
#include "framenone.h"
#endif

/* the platform's clock (unix.c's): window.c's none back end reads it */
uint64_t CTIL_N(host_real_usec)(void) { return 1; }
#if defined(CTIL_WINDOW_SDL)
/* the input back end's (hidsdl.c): none here */
union SDL_Event;
void CTIL_N(sdl3_hid_event)(const union SDL_Event *e) { (void)e; }
#endif

static int failed;
#define CHECK(c, ...) do { if (!(c)) { printf("FAIL %s:%d: ", __FILE__, __LINE__); printf(__VA_ARGS__); \
	printf("\n"); failed++; } } while (0)

#ifdef T_FRAME
/* the frame's table as the back end sees it (framewait.h's side): what it says, kept for the checks; t_seq the
   frames shown (screen.c's frame_shown after each show) */
static int t_crtc_said = -1, t_crtc_calls;
static uint64_t t_seq, t_vblanks, t_vb_seq, t_vb_ns, t_vb_msc, t_vb_bad;
void CTIL_N(frame_crtc)(int real)
{
	t_crtc_said = real;
	t_crtc_calls++;
}
uint64_t CTIL_N(frame_next)(void) { return t_seq; }
void CTIL_N(frame_vblank)(uint64_t seq, uint64_t ns, uint64_t msc)
{
	/* each frame once at most, in order, after it was shown, at a later or equal vblank */
	if (seq >= t_seq || (t_vblanks && (seq <= t_vb_seq || msc < t_vb_msc || ns < t_vb_ns)))
		t_vb_bad++;
	t_vblanks++;
	t_vb_seq = seq;
	t_vb_ns = ns;
	t_vb_msc = msc;
}
#endif

static void sleep_ms(int ms)
{
#if defined(CTIL_WINDOW_WIN)
	Sleep((DWORD)ms);
#else
	struct timespec t = { 0, ms * 1000000L };
	nanosleep(&t, NULL);
#endif
}

/* pump until window W's WHAT is VALUE, two seconds at most -> 1 when it is */
static int pump_until(uint32_t w, uint32_t what, uint32_t mask, uint32_t value)
{
	int k;
	for (k = 0; k < 400; k++) {
		CTIL_N(host_win_pump)();
		if ((CTIL_N(host_win_get)(w, what) & mask) == value)
			return 1;
		sleep_ms(5);
	}
	return 0;
}

static uint32_t pattern(uint32_t x, uint32_t y, uint32_t w)
{
	/* the description's R-low pixel */
	return ((x * 7 + w * 40) & 0xFF) | ((y * 5) & 0xFF) << 8 | ((x ^ y) & 0xFF) << 16 | 0xFF000000u;
}

#if defined(CTIL_WINDOW_X11)
/* the test's own connection */
static xcb_connection_t *test_conn(void)
{
	static xcb_connection_t *c;
	if (!c)
		c = xcb_connect(NULL, NULL);
	return c;
}

/* window W's pixel (x, y) as the server has it, the description's R-low order */
static uint32_t read_pixel(uint32_t w, uint32_t x, uint32_t y)
{
	xcb_connection_t *c = test_conn();
	xcb_window_t win = (xcb_window_t)(uintptr_t)CTIL_N(win_native)(w, CTIL_WIN_NATIVE_XCB_WINDOW);
	xcb_get_image_reply_t *r = xcb_get_image_reply(c, xcb_get_image(c, XCB_IMAGE_FORMAT_Z_PIXMAP, win,
		(int16_t)x, (int16_t)y, 1, 1, ~0u), NULL);
	uint32_t v = 0;
	if (r && xcb_get_image_data_length(r) >= 4)
		memcpy(&v, xcb_get_image_data(r), 4);
	free(r);
	/* B G R X in memory -> R G B */
	return (v & 0xFF) << 16 | (v & 0xFF00) | (v >> 16 & 0xFF);
}

#if CTIL_WIN_N > 1 && CTIL_SCREENS > 1
/* window W's top-left corner on the root as the server has it */
static int read_pos(uint32_t w, int32_t *x, int32_t *y)
{
	xcb_connection_t *c = test_conn();
	xcb_window_t win = (xcb_window_t)(uintptr_t)CTIL_N(win_native)(w, CTIL_WIN_NATIVE_XCB_WINDOW);
	xcb_get_geometry_reply_t *r = xcb_get_geometry_reply(c, xcb_get_geometry(c, win), NULL);
	if (!r)
		return -1;
	*x = r->x;
	*y = r->y;
	free(r);
	return 0;
}
#endif

/* another client's close of window W: WM_DELETE_WINDOW, as a window manager sends it [ICCCM 4.2.8.1] */
static void send_close(uint32_t w)
{
	xcb_connection_t *c = test_conn();
	xcb_window_t win = (xcb_window_t)(uintptr_t)CTIL_N(win_native)(w, CTIL_WIN_NATIVE_XCB_WINDOW);
	xcb_intern_atom_reply_t *p = xcb_intern_atom_reply(c, xcb_intern_atom(c, 0, 12, "WM_PROTOCOLS"), NULL);
	xcb_intern_atom_reply_t *d = xcb_intern_atom_reply(c, xcb_intern_atom(c, 0, 16, "WM_DELETE_WINDOW"), NULL);
	xcb_client_message_event_t e;
	memset(&e, 0, sizeof e);
	e.response_type = XCB_CLIENT_MESSAGE;
	e.format = 32;
	e.window = win;
	e.type = p ? p->atom : 0;
	e.data.data32[0] = d ? d->atom : 0;
	e.data.data32[1] = XCB_CURRENT_TIME;
	xcb_send_event(c, 0, win, XCB_EVENT_MASK_NO_EVENT, (const char *)&e);
	xcb_flush(c);
	free(p);
	free(d);
}
#elif defined(CTIL_WINDOW_WIN)
/* window W's pixel (x, y) as the GDI has it: a COLORREF is R in the low byte, the description's order */
static uint32_t read_pixel(uint32_t w, uint32_t x, uint32_t y)
{
	HWND h = CTIL_N(win_native)(w, CTIL_WIN_NATIVE_HWND);
	HDC dc = GetDC(h);
	COLORREF c = GetPixel(dc, (int)x, (int)y);
	ReleaseDC(h, dc);
	return (uint32_t)c & 0xFFFFFF;
}

/* another thread's close of window W: WM_CLOSE, as the system menu and Alt+F4 send it */
static void send_close(uint32_t w)
{
	PostMessageA(CTIL_N(win_native)(w, CTIL_WIN_NATIVE_HWND), WM_CLOSE, 0, 0);
}
#else
static void send_close(uint32_t w)
{
	CTIL_N(host_win_inject)(CTIL_WIN_EV_CLOSE | w << 8, 0, 0);
}
#endif

static void show(uint32_t w, uint32_t pw, uint32_t ph)
{
	uint32_t *p = CTIL_N(win_pic_begin)(w, pw, ph), x, y;
	CHECK(p != NULL, "window %u: no picture memory for %ux%u", w, pw, ph);
	if (!p)
		return;
	for (y = 0; y < ph; y++)
		for (x = 0; x < pw; x++)
			p[y * pw + x] = CTIL_WIN_PIC(pattern(x, y, w));
	CHECK(CTIL_N(win_pic_show)(w, pw, ph) == 0, "window %u: the show failed", w);
#ifdef T_FRAME
	if (w == 0)
		t_seq++;   /* screen.c's frame_shown: window 0's shows are the machine's frames */
#endif
}

#ifdef CTIL_TEST_VK
static void vulkan(uint32_t w)
{
	uint32_t n = 0, k, nd = 8, ok = 0;
	const char *const *ext = CTIL_N(win_vk_extensions)(&n);
	VkInstanceCreateInfo ci;
	VkInstance inst;
	VkSurfaceKHR surface;
	VkPhysicalDevice dev[8];
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ci.enabledExtensionCount = n;
	ci.ppEnabledExtensionNames = ext;
	if (vkCreateInstance(&ci, NULL, &inst) != VK_SUCCESS) {
		CHECK(0, "vkCreateInstance with the window's %u extensions", n);
		return;
	}
	CHECK(CTIL_N(win_vk_surface)(w, inst, &surface) == 0, "window %u: no surface", w);
	vkEnumeratePhysicalDevices(inst, &nd, dev);
	for (k = 0; k < nd; k++) {
		VkBool32 s = 0;
		vkGetPhysicalDeviceSurfaceSupportKHR(dev[k], 0, surface, &s);
		ok |= s;
	}
	CHECK(ok, "window %u: no device presents to its surface (%u devices)", w, nd);
	vkDestroySurfaceKHR(inst, surface, NULL);
	vkDestroyInstance(inst, NULL);
	printf("window %u: Vulkan surface on %u device(s), presentable\n", w, nd);
}
#endif

int main(void)
{
	uint32_t w, head0;
	uint64_t t0;
	setvbuf(stdout, NULL, _IONBF, 0);
	t0 = CTIL_N(win_now_ns)();   /* (the back end's clock: no clock_gettime on Windows) */
	if (!CTIL_N(win_available)()) {
		printf("skipped: the %s back end has no display here\n", CTIL_WINDOW_HOST);
		return 77;
	}
#if defined(CTIL_WINDOW_X11)
	{
		uint32_t d = CTIL_N(win_display_now)(), dw = d & 0xFFFF, dh = d >> 16;
		CHECK(dw > 0 && dh > 0, "X11 display size unknown (%ux%u)", dw, dh);
		CHECK(CTIL_N(win).display == d, "state display %08x != win_display_now %08x", CTIL_N(win).display, d);
		printf("display: %ux%u\n", dw, dh);
#ifdef T_FRAME
		/* the display's kind beside the display's query, once: Xvfb's RandR has no provider (a server's timer) */
		CHECK(t_crtc_calls == 1 && t_crtc_said == 0, "the display's kind: frame_crtc called %d times, said %d (Xvfb: "
		      "once, 0)", t_crtc_calls, t_crtc_said);
		printf("the display's kind: %s (RandR's providers)\n", t_crtc_said ? "a display's CRTC" : "a server's timer");
#endif
#if CTIL_SCREENS > 1
		{
			struct ctil_win_layout l;
			CTIL_N(win_layout_pick)(dw, dh, &l);
			CHECK(l.kind == CTIL_LAYOUT_ROW && l.scale >= 2,
			      "layout on %ux%u: kind %u scale %u, want row scale >= 2", dw, dh, l.kind, l.scale);
		}
#endif
	}
#endif
	for (w = 0; w < CTIL_WIN_N; w++) {
		CHECK(CTIL_N(win_open)(w, 320, 240, CTIL_WIN_OPEN_PICTURE | CTIL_WIN_OPEN_VULKAN) == 0, "window %u: open", w);
		if (w == 0) {
			/* the connection and the first window: the setup and the start's round trips */
			printf("connect + open: %ld us\n", (long)((CTIL_N(win_now_ns)() - t0) / 1000));
		}
		CHECK(CTIL_N(host_win_get)(w, CTIL_WIN_GET_FLAGS) & CTIL_WIN_OPEN, "window %u: not OPEN", w);
		CHECK(pump_until(w, CTIL_WIN_GET_PIXELS, ~0u, 320 | 240 << 16), "window %u: pixels %08x, not 320x240", w,
		      CTIL_N(host_win_get)(w, CTIL_WIN_GET_PIXELS));
		CHECK(CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_RESIZE) != 0, "window %u: the resize has no stamp", w);
#if defined(CTIL_WINDOW_X11) && CTIL_WIN_N > 1 && CTIL_SCREENS > 1
		{
			int32_t want_x = 0, want_y = 0, got_x = 0, got_y = 0;
			CTIL_N(win_place)(w, 320, 240, &want_x, &want_y);
			CHECK(read_pos(w, &got_x, &got_y) == 0 && got_x == want_x && got_y == want_y,
			      "window %u: placed at (%d,%d), win_place wanted (%d,%d)", w, got_x, got_y, want_x, want_y);
		}
#endif
		CTIL_N(host_win_title)(w, 'x');
		CTIL_N(host_win_title)(w, '0' + w);
		CTIL_N(host_win_title)(w, 0);
	}
	CTIL_N(host_win_pump)();
#if defined(CTIL_WINDOW_WIN_RAW) && defined(T_FRAME)
	if (t_crtc_calls) {
		CHECK(t_crtc_calls == 1 && (t_crtc_said == 0 || t_crtc_said == 1),
		      "the display's kind: frame_crtc called %d times, said %d", t_crtc_calls, t_crtc_said);
		printf("the display's kind: %s (DXGI output + DWM)\n",
		       t_crtc_said ? "exclusive or independent-flip" : "DWM-composited desktop");
	}
#endif
#if defined(CTIL_WINDOW_WIN)
	{
		/* the pump only posts to the pump thread: a thousand of them, none waiting (a millisecond each at most), the
		   pump thread meanwhile in the window system's own move loop (SC_MOVE: DefWindowProc's modal loop) */
		uint64_t t0, t, most = 0;
		int k;
		PostMessageA(CTIL_N(win_native)(0, CTIL_WIN_NATIVE_HWND), WM_SYSCOMMAND, SC_MOVE, 0);
		sleep_ms(50);
		for (k = 0; k < 1000; k++) {
			CTIL_N(host_win_want)(0, CTIL_WIN_WANT_CURSOR, (uint32_t)k & 1);
			t0 = CTIL_N(win_now_ns)();
			CTIL_N(host_win_pump)();
			t = CTIL_N(win_now_ns)() - t0;
			most = t > most ? t : most;
		}
		CHECK(most < 1000000, "a pump took %llu ns", (unsigned long long)most);
		printf("pump: 1000 pumps during the move loop, %llu ns at most\n", (unsigned long long)most);
		/* the move loop left (Escape), the cursor shown again */
		PostMessageA(CTIL_N(win_native)(0, CTIL_WIN_NATIVE_HWND), WM_KEYDOWN, VK_ESCAPE, 0);
		CTIL_N(host_win_want)(0, CTIL_WIN_WANT_CURSOR, 0);
		CTIL_N(host_win_pump)();
	}
#endif
	/* the pictures: the window's size, then half of it scaled up (the second of the two in flight) */
	for (w = 0; w < CTIL_WIN_N; w++) {
		show(w, 320, 240);
		show(w, 320, 240);
	}
#if defined(CTIL_WINDOW_X11) || defined(CTIL_WINDOW_WIN)
	/* the first pictures shown: pump until the server has done them (Present's show is at a vblank) */
	for (w = 0; w < CTIL_WIN_N; w++)
		CTIL_N(win_pic_begin)(w, 320, 240);
	CTIL_N(host_win_pump)();
	sleep_ms(50);
	for (w = 0; w < CTIL_WIN_N; w++) {
		CHECK(read_pixel(w, 13, 17) == (pattern(13, 17, w) & 0xFFFFFF), "window %u: pixel (13,17) %06x, stored %06x",
		      w, read_pixel(w, 13, 17), pattern(13, 17, w) & 0xFFFFFF);
		show(w, 160, 120);
	}
	for (w = 0; w < CTIL_WIN_N; w++)
		CTIL_N(win_pic_begin)(w, 160, 120);
	CTIL_N(host_win_pump)();
	sleep_ms(100);   /* Present shows at the next vblank */
	for (w = 0; w < CTIL_WIN_N; w++) {
		CHECK(read_pixel(w, 2 * 13, 2 * 17) == (pattern(13, 17, w) & 0xFFFFFF),
		      "window %u: scaled pixel (26,34) %06x, the picture's (13,17) %06x", w, read_pixel(w, 26, 34),
		      pattern(13, 17, w) & 0xFFFFFF);
		CHECK(read_pixel(w, 2 * 13 + 1, 2 * 17 + 1) == (pattern(13, 17, w) & 0xFFFFFF),
		      "window %u: scaled pixel (27,35) %06x, the picture's (13,17) %06x", w, read_pixel(w, 27, 35),
		      pattern(13, 17, w) & 0xFFFFFF);
	}
#endif
#ifdef CTIL_TEST_PRESENT
	/* Present: the completions' UST and MSC, the MSC rising with more shows; the connection's fd */
	for (w = 0; w < CTIL_WIN_N; w++) {
		uint64_t msc0, msc1, ust;
		int k;
		for (k = 0; k < 400 && !CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_VSYNC); k++) {
			CTIL_N(host_win_pump)();
			sleep_ms(5);
		}
		msc0 = CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_MSC);
		ust = CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_VSYNC);
		CHECK(ust != 0, "window %u: no Present completion (no vsync stamp)", w);
		for (k = 0; k < 4; k++)
			show(w, 160, 120);
		for (k = 0; k < 400; k++) {
			CTIL_N(host_win_pump)();
			if (CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_MSC) >= msc0 + 3)
				break;
			sleep_ms(5);
		}
		msc1 = CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_MSC);
		CHECK(msc1 >= msc0 + 3, "window %u: FIFO shows did not take a vblank each (MSC %llu -> %llu)", w,
		      (unsigned long long)msc0, (unsigned long long)msc1);
#ifdef T_FRAME
		if (w == 0) {
			/* the frame's table: the completions that showed a picture as frame_vblank, in order; the last frame
			   shown (never skipped: none came after it) gets its own, the vsync stamp */
			for (k = 0; k < 400 && !(t_vblanks && t_vb_seq + 1 == t_seq); k++) {
				CTIL_N(host_win_pump)();
				sleep_ms(5);
			}
			CHECK(t_vblanks && t_vb_seq + 1 == t_seq, "window 0: the last frame shown (%llu) has no frame_vblank (the "
			      "last of %llu was frame %llu)", (unsigned long long)(t_seq - 1), (unsigned long long)t_vblanks,
			      (unsigned long long)t_vb_seq);
			CHECK(t_vb_bad == 0, "window 0: %llu frame_vblank calls out of order or of a frame not shown",
			      (unsigned long long)t_vb_bad);
			/* the same vblank as the vsync stamp (whose UST a skipped show's completion, at that MSC too, may
			   have set a few microseconds later) */
			CHECK(t_vb_ns && t_vb_msc == CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_MSC),
			      "window 0: the last frame_vblank (%llu ns, MSC %llu) is not the vsync stamp's vblank (%llu ns, MSC %llu)",
			      (unsigned long long)t_vb_ns, (unsigned long long)t_vb_msc,
			      (unsigned long long)CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_VSYNC),
			      (unsigned long long)CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_MSC));
			printf("the frame: %llu frames shown, %llu frame_vblank calls, the last frame %llu at MSC %llu\n",
			       (unsigned long long)t_seq, (unsigned long long)t_vblanks, (unsigned long long)t_vb_seq,
			       (unsigned long long)t_vb_msc);
		}
#endif
		printf("window %u: Present: MSC %llu -> %llu, vsync %llu us ago, refresh %u mHz\n", w,
		       (unsigned long long)msc0, (unsigned long long)msc1,
		       (unsigned long long)((CTIL_N(host_win_now)() - CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_VSYNC)) / 1000),
		       CTIL_N(host_win_get)(w, CTIL_WIN_GET_REFRESH));
	}
#endif
#if defined(CTIL_WINDOW_X11)
	CHECK(CTIL_N(win_native)(0, CTIL_WIN_NATIVE_FD) != NULL, "no connection fd (CTIL_WIN_NATIVE_FD)");
#endif
	/* fit, full screen, windowed */
	for (w = 0; w < CTIL_WIN_N; w++) {
		CTIL_N(host_win_want)(w, CTIL_WIN_WANT_FIT, 400 | 300 << 16);
		CHECK(pump_until(w, CTIL_WIN_GET_PIXELS, ~0u, 400 | 300 << 16), "window %u: fit: pixels %08x, not 400x300", w,
		      CTIL_N(host_win_get)(w, CTIL_WIN_GET_PIXELS));
		CTIL_N(host_win_want)(w, CTIL_WIN_WANT_MODE, CTIL_WIN_BORDERLESS);
		CHECK(pump_until(w, CTIL_WIN_GET_MODE, ~0u, CTIL_WIN_BORDERLESS), "window %u: not full screen (mode %u)", w,
		      CTIL_N(host_win_get)(w, CTIL_WIN_GET_MODE));
		pump_until(w, CTIL_WIN_GET_PIXELS, ~0u, 0xFFFFFFFFu);   /* the display's size settles */
		printf("window %u: full screen at %ux%u\n", w, CTIL_N(host_win_get)(w, CTIL_WIN_GET_PIXELS) & 0xFFFF,
		       CTIL_N(host_win_get)(w, CTIL_WIN_GET_PIXELS) >> 16);
		CTIL_N(host_win_want)(w, CTIL_WIN_WANT_MODE, CTIL_WIN_WINDOWED);
		CHECK(pump_until(w, CTIL_WIN_GET_MODE, ~0u, CTIL_WIN_WINDOWED), "window %u: not windowed again", w);
		CHECK(pump_until(w, CTIL_WIN_GET_PIXELS, ~0u, 400 | 300 << 16), "window %u: windowed at %08x, not 400x300",
		      w, CTIL_N(host_win_get)(w, CTIL_WIN_GET_PIXELS));
	}
#ifdef CTIL_TEST_VK
	for (w = 0; w < CTIL_WIN_N; w++)
		vulkan(w);
#endif
	/* the close: the last window's, and only its */
	w = CTIL_WIN_N - 1;
	head0 = CTIL_N(host_win_get)(0, CTIL_WIN_GET_HEAD);
	send_close(w);
	CHECK(pump_until(w, CTIL_WIN_GET_FLAGS, CTIL_WIN_CLOSE, CTIL_WIN_CLOSE), "window %u: no CLOSE", w);
	CHECK(CTIL_N(host_win_stamp)(w, CTIL_WIN_STAMP_CLOSE) != 0, "window %u: the close has no stamp", w);
	{
		uint32_t head = CTIL_N(host_win_get)(0, CTIL_WIN_GET_HEAD), i, seen = 0;
		for (i = head0; i != head; i++)
			if (CTIL_N(host_win_ring_kind)(i) == (CTIL_WIN_EV_CLOSE | w << 8))
				seen++;
		CHECK(seen == 1, "the ring has %u closes of window %u", seen, w);
	}
	if (CTIL_WIN_N > 1)
		CHECK(!(CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & CTIL_WIN_CLOSE), "window 0 closed with window %u", w);
	for (w = 0; w < CTIL_WIN_N; w++)
		CTIL_N(win_close)(w);
	printf("%s, %u window(s): %s\n", CTIL_WINDOW_HOST, (unsigned)CTIL_WIN_N, failed ? "FAILED" : "ok");
	return failed != 0;
}
