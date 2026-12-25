/* winxraw.c - the x11_raw and x11_raw_iouring window back ends (XSPE_WINDOW_HOST=x11_raw, x11_raw_iouring, or x11):
 * the abstract window state (window.h) on an X11 window, the wire protocol spoken by us (xraw.c): no Xlib, no XCB.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled only in a build whose window host is x11_raw (cmake/window.cmake: CTIL_WINDOW_X11, CTIL_WINDOW_X11_RAW)
 * or x11_raw_iouring (CTIL_WINDOW_X11, CTIL_WINDOW_X11_RAW_IOURING: xraw.c drives the socket over Linux io_uring
 * via raw system calls in unix/uring.h, no liburing).
 * [XPROTO] [PRESENT] [MIT-SHM] [RENDER] [RANDR] [XFIXES] [XI2PROTO] [DRI3PROTO] [BIGREQ]
 *
 * As winx11.c (x11_xcb) does, through xraw.c's issues and completions:
 *   the pump      xr_read until the socket has nothing (never a wait), each event noted in place; the wants
 *                 applied; one xr_flush
 *   the events    ConfigureNotify RESIZE, ClientMessage WM_DELETE_WINDOW CLOSE [ICCCM], FocusIn/Out FOCUS,
 *                 PropertyNotify of _NET_WM_STATE: its GetProperty issued, its reply (a completion, not a wait)
 *                 MODE and MINIMISE [EWMH], Unmap/MapNotify MINIMISE with no window manager, RRScreenChangeNotify
 *                 REFRESH (its GetScreenResourcesCurrent a completion too), Present's CompleteNotify the vsync
 *                 stamp (UST, MSC) and IdleNotify a picture free; the device events (core and XI2's) the input
 *                 back end's (hidxraw.c, CTIL_XRAW_INPUT), dropped without it
 *   a picture     two MIT-SHM pixmaps a window; shown by PresentPixmap with a target MSC (FIFO: the one after
 *                 the last target; IMMEDIATE: PresentOptionAsync), scaled first by RENDER's Composite into a
 *                 window-sized pixmap when the sizes differ; the segment free at the IdleNotify of the pixmap
 *                 shown. Without Present: CopyArea / Composite into the window and a GetInputFocus as the free
 *                 signal (x11_xcb's way)
 *   Vulkan        no WSI (VK_KHR_xcb_surface wants XCB): the GPU host's exported dma-bufs, DRI3
 *                 PixmapFromBuffers, then PresentPixmap (win_dmabuf_import / win_dmabuf_show)
 *   the fd        win_native(CTIL_WIN_NATIVE_FD): the connection's fd + 1, for the frame loop's multiplexed wait
 * The round trips (xr_wait): the connection's setup, the atoms (with the facts' two when the model is dynamic) at
 * the first open, _NET_SUPPORTING_WM_CHECK only for a window opened full screen, and a segment's last use before
 * its shmdt (a size change, a close). None in a frame.
 */
/* xraw.c's set (glibc's default: getaddrinfo, the CMSG_* macros), defined before this file's own headers, which
   come before xraw.c's */
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE 1
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <sys/ipc.h>
#include <sys/shm.h>

#include "xraw.c"
#include "window.h"
#include "../common/setting.h" /* --x11-errors: the platform's store */

#ifdef CTIL_WINDOW_X11_RAW_IOURING
#define XRAW_NAME "x11_raw_iouring"
#else
#define XRAW_NAME "x11_raw"
#endif

#ifdef CTIL_XRAW_INPUT
/* the input back end's (hidxraw.c): a device event, window W's (-1: the root's, XI2's raw events), noted at NS;
   1 when XI2's raw events are selected (the core key and button events then only place the pointer) */
void CTIL_N(xraw_input)(const uint8_t *p, uint32_t len, int w, uint64_t ns);
extern int CTIL_N(xraw_xi2);
#endif

enum { A_PROTOCOLS, A_DELETE, A_STATE, A_FULLSCREEN, A_HIDDEN, A_NAME, A_UTF8, A_CHECK, A_ATOMS };
static const char *const atom_names[A_ATOMS] = {
	"WM_PROTOCOLS", "WM_DELETE_WINDOW", "_NET_WM_STATE", "_NET_WM_STATE_FULLSCREEN", "_NET_WM_STATE_HIDDEN",
	"_NET_WM_NAME", "UTF8_STRING", "_NET_SUPPORTING_WM_CHECK"
};
/* the core protocol's predefined atoms [XPROTO, "Predefined atoms"] */
enum { XA_ATOM = 4, XA_STRING = 31, XA_WINDOW = 33, XA_WM_NAME = 39 };

/* this back end's reply kinds */
enum { K_ATOM = XK_USER, K_WMCHECK, K_STATE, K_FOCUS, K_RR, K_RR_DISP_RES, K_RR_PRIM, K_RR_OUT, K_RR_CRTC, K_IGNORE };

static uint32_t atom[A_ATOMS];
static int has_wm = -1, connected, opened, refresh_known;
static uint32_t blank_cursor, cursor_hidden;
static uint32_t refresh_mhz_now, refresh_measured[CTIL_WIN_N];
static uint32_t rr_config_ts, rr_prim_out, rr_prim_crtc, rr_crtcs[16], rr_ncrtcs, rr_disp_w, rr_disp_h;
static int32_t display_x, display_y; /* the primary RandR CRTC's origin on the root screen */

static uint32_t window[CTIL_WIN_N];
static uint32_t windowed_geom[CTIL_WIN_N][2];
static uint32_t asked_mode[CTIL_WIN_N];
static uint32_t present_eid[CTIL_WIN_N];
static uint64_t last_target[CTIL_WIN_N], last_msc[CTIL_WIN_N], first_msc[CTIL_WIN_N], first_ust[CTIL_WIN_N];
static uint32_t present_serial;

enum { PICS = 2, BUFS = 3 };
struct pic {
	uint32_t *pix;
	uint32_t w, h;
	int shmid;
	uint32_t seg, pixmap, gc, src;          /* the segment, its pixmap, a GC, RENDER's picture of it */
	uint32_t spix, spict, sw, sh;           /* the window-sized pixmap a scaled picture is composited into */
	uint32_t busy_pixmap;                   /* held by Present until this pixmap's IdleNotify */
	uint32_t busy_seq;                      /* held until this GetInputFocus's reply (no Present) */
};
static struct pic pics[CTIL_WIN_N][PICS];
static uint32_t pic_next[CTIL_WIN_N];
/* the GPU host's dma-bufs as pixmaps (DRI3) */
static uint32_t buf_pixmap[CTIL_WIN_N][BUFS], buf_busy[CTIL_WIN_N][BUFS];

uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

static int index_of(uint32_t id)
{
	uint32_t i;
	for (i = 0; i < CTIL_WIN_N; i++)
		if (window[i] == id && id)
			return (int)i;
	return -1;
}

/* ---- the requests this back end issues (each one issue; the comment its opcode) ---- */

static void rq_intern(uint32_t k)
{
	uint32_t n = (uint32_t)strlen(atom_names[k]);
	uint8_t *p = xr_req(16, 0, 8 + pad4(n));            /* InternAtom, only-if-exists 0 */
	put16(p + 4, n);
	memcpy(p + 8, atom_names[k], n);
	xr_expect(K_ATOM, (uint16_t)k);
}

static void rq_get_property(uint32_t win, uint32_t prop, uint32_t type, uint32_t longs, uint16_t kind, uint16_t arg)
{
	uint8_t *p = xr_req(20, 0, 24);                     /* GetProperty, delete 0 */
	put32(p + 4, win);
	put32(p + 8, prop);
	put32(p + 12, type);
	put32(p + 16, 0);
	put32(p + 20, longs);
	xr_expect(kind, arg);
}

static void rq_change_property(uint32_t win, uint32_t prop, uint32_t type, uint32_t format, uint32_t n, const void *d)
{
	uint32_t bytes = n * (format / 8);
	uint8_t *p = xr_req(18, 0, 24 + pad4(bytes));       /* ChangeProperty, mode Replace */
	put32(p + 4, win);
	put32(p + 8, prop);
	put32(p + 12, type);
	p[16] = (uint8_t)format;
	put32(p + 20, n);
	memcpy(p + 24, d, bytes);
}

static void rq_configure(uint32_t win, uint32_t mask, const uint32_t *v, uint32_t n)
{
	uint8_t *p = xr_req(12, 0, 12 + 4 * n);             /* ConfigureWindow */
	uint32_t k;
	put32(p + 4, win);
	put16(p + 8, mask);
	for (k = 0; k < n; k++)
		put32(p + 12 + 4 * k, v[k]);
}

static uint32_t rq_input_focus(void)
{
	xr_req(43, 0, 4);                                   /* GetInputFocus: a round trip's marker */
	return xr_expect(K_FOCUS, 0);
}

static void rq_free_pixmap(uint32_t pixmap)
{
	put32(xr_req(54, 0, 8) + 4, pixmap);                /* FreePixmap */
}

static uint32_t rq_create_pixmap(uint32_t depth, uint32_t drawable, uint32_t w, uint32_t h)
{
	uint32_t id = xr_id();
	uint8_t *p = xr_req(53, (uint8_t)depth, 16);        /* CreatePixmap */
	put32(p + 4, id);
	put32(p + 8, drawable);
	put16(p + 12, w);
	put16(p + 14, h);
	return id;
}

#if XRAW_CAN(RENDER)
static uint32_t rq_render_picture(uint32_t drawable, uint32_t repeat)
{
	uint32_t id = xr_id();
	uint8_t *p = xr_req(XRAW_MAJOR(RENDER), 4, repeat ? 24 : 20);   /* RenderCreatePicture */
	put32(p + 4, id);
	put32(p + 8, drawable);
	put32(p + 12, XF.render_format);
	put32(p + 16, repeat ? 1 : 0);                      /* CPRepeat */
	return id;
}

static void rq_render_free(uint32_t pict)
{
	put32(xr_req(XRAW_MAJOR(RENDER), 7, 8) + 4, pict);  /* RenderFreePicture */
}

/* SRC (SW x SH) scaled onto DST (DW x DH) by nearest: the transform maps the destination to the source, 16.16 */
static void rq_render_scale(uint32_t src, uint32_t sw, uint32_t sh, uint32_t dst, uint32_t dw, uint32_t dh)
{
	uint8_t *p = xr_req(XRAW_MAJOR(RENDER), 28, 44);    /* RenderSetPictureTransform */
	put32(p + 4, src);
	put32(p + 8, (uint32_t)(((uint64_t)sw << 16) / dw));
	put32(p + 24, (uint32_t)(((uint64_t)sh << 16) / dh));
	put32(p + 40, 1u << 16);
	p = xr_req(XRAW_MAJOR(RENDER), 8, 36);              /* RenderComposite, PictOpSrc */
	p[4] = 1;
	put32(p + 8, src);
	put32(p + 12, 0);
	put32(p + 16, dst);
	put16(p + 32, dw);
	put16(p + 34, dh);
}
#endif

static void hide_cursor(uint32_t i, int hide)
{
#if XRAW_CAN(XFIXES)
	if (XRAW_HAS(XFIXES) && XRAW_VER(XFIXES, 4, 0)) {
		/* HideCursor / ShowCursor nest: one each way */
		if (!!hide != !!(cursor_hidden >> i & 1)) {
			put32(xr_req(XRAW_MAJOR(XFIXES), hide ? 29 : 30, 8) + 4, window[i]);
			cursor_hidden ^= 1u << i;
		}
		return;
	}
#endif
	{
		uint8_t *p = xr_req(2, 0, 16);                  /* ChangeWindowAttributes, CWCursor */
		put32(p + 4, window[i]);
		put32(p + 8, 1u << 14);
		put32(p + 12, hide ? blank_cursor : 0);
	}
}

/* ---- the connection ---- */

static int connect_once(void)
{
	uint32_t k, last = 0;
	if (connected)
		return X.lost ? -1 : 0;
	if (xr_connect(getenv("DISPLAY")))
		return -1;
	/* the atoms first: their replies come with the facts' (dynamic), or are the one wait (native) */
	for (k = 0; k < A_ATOMS; k++)
		rq_intern(k);
	last = X.seq;
	if (xr_start_facts()) {
		xr_disconnect();
		return -1;
	}
	/* the hidden cursor where XFIXES cannot hide it: an empty 1x1 glyph */
	if (!(XRAW_HAS(XFIXES) && XRAW_VER(XFIXES, 4, 0))) {
		uint32_t pm = rq_create_pixmap(1, X.root, 1, 1);
		uint8_t *p;
		blank_cursor = xr_id();
		p = xr_req(93, 0, 32);                          /* CreateCursor */
		put32(p + 4, blank_cursor);
		put32(p + 8, pm);
		put32(p + 12, pm);
		rq_free_pixmap(pm);
	}
#if XRAW_CAN(RANDR)
	if (XRAW_HAS(RANDR)) {
		uint8_t *p = xr_req(XRAW_MAJOR(RANDR), 4, 12);  /* RRSelectInput: RRScreenChangeNotify */
		put32(p + 4, X.root);
		put16(p + 8, 1);
	}
#endif
	refresh_mhz_now = XF.refresh_mhz;
	refresh_known = XF.refresh_mhz != 0;
	xr_wait(last);
	if (X.lost || xr_refused) {
		xr_disconnect();
		return -1;
	}
	connected = 1;
	return 0;
}

int CTIL_N(win_available)(void)
{
	const char *d = getenv("DISPLAY");
	return d && *d && connect_once() == 0 && X.root_depth == 24 && X.pix_bpp == 32;
}

/* the primary output's CRTC from RandR (else the first active CRTC, else the root screen) -> state's DISPLAY */
static uint32_t display_ask(void)
{
	rr_config_ts = rr_prim_out = rr_prim_crtc = rr_ncrtcs = rr_disp_w = rr_disp_h = 0;
	display_x = display_y = 0;
#if XRAW_CAN(RANDR)
	if (XRAW_HAS(RANDR) && XRAW_VER(RANDR, 1, 2)) {
		uint8_t *q;
		uint32_t k;
		/* RRGetScreenResourcesCurrent (1.3: 25) or RRGetScreenResources (1.2: 8) */
		q = xr_req(XRAW_MAJOR(RANDR), XRAW_VER(RANDR, 1, 3) ? 25 : 8, 8);
		put32(q + 4, X.root);
		xr_expect(K_RR_DISP_RES, 0);
		if (XRAW_VER(RANDR, 1, 3)) {
			q = xr_req(XRAW_MAJOR(RANDR), 31, 8);   /* RRGetOutputPrimary */
			put32(q + 4, X.root);
			xr_expect(K_RR_PRIM, 0);
		}
		xr_wait(X.seq);
		if (rr_prim_out) {
			q = xr_req(XRAW_MAJOR(RANDR), 9, 12);   /* RRGetOutputInfo */
			put32(q + 4, rr_prim_out);
			put32(q + 8, rr_config_ts);
			xr_expect(K_RR_OUT, 0);
			xr_wait(X.seq);
		}
		if (rr_prim_crtc || rr_ncrtcs) {
			if (rr_prim_crtc) {
				q = xr_req(XRAW_MAJOR(RANDR), 20, 12);   /* RRGetCrtcInfo (primary) */
				put32(q + 4, rr_prim_crtc);
				put32(q + 8, rr_config_ts);
				xr_expect(K_RR_CRTC, 0);
			}
			for (k = 0; k < rr_ncrtcs; k++) {
				if (rr_crtcs[k] == rr_prim_crtc)
					continue;
				q = xr_req(XRAW_MAJOR(RANDR), 20, 12);   /* RRGetCrtcInfo */
				put32(q + 4, rr_crtcs[k]);
				put32(q + 8, rr_config_ts);
				xr_expect(K_RR_CRTC, 1);
			}
			xr_wait(X.seq);
		}
	}
#endif
	if (!rr_disp_w || !rr_disp_h) {
		rr_disp_w = X.width;
		rr_disp_h = X.height;
		display_x = display_y = 0;
	} else {
		if (rr_disp_w > X.width)
			rr_disp_w = X.width;
		if (rr_disp_h > X.height)
			rr_disp_h = X.height;
	}
	CTIL_N(win).display = CTIL_N(win_logical_of)((rr_disp_w & 0xFFFF) | (rr_disp_h & 0xFFFF) << 16,
						     CTIL_N(win).scale_q16[0]);
	return CTIL_N(win).display;
}

uint32_t CTIL_N(win_display)(void)
{
	if (!CTIL_N(win_available)())
		return CTIL_N(win).display;
	return display_ask();
}

/* ---- the completions ---- */

static void read_state_reply(uint32_t i, const uint8_t *p, uint64_t ns)
{
	int full = 0, hidden = 0;
	uint32_t n = p ? get32(p + 16) : 0, k;
	if (p && p[1] == 32)
		for (k = 0; k < n && 32 + 4 * (k + 1) <= 32 + 4 * get32(p + 4); k++) {
			uint32_t a = get32(p + 32 + 4 * k);
			full |= a == atom[A_FULLSCREEN];
			hidden |= a == atom[A_HIDDEN];
		}
	CTIL_N(win_note)(i, CTIL_WIN_EV_MODE, full ? (asked_mode[i] ? asked_mode[i] : CTIL_WIN_BORDERLESS)
						    : CTIL_WIN_WINDOWED, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_MINIMISE, hidden, ns);
}

/* RandR's modes in a GetScreenResourcesCurrent reply: the first with a rate, mHz */
static uint32_t rr_refresh(const uint8_t *p, uint32_t len)
{
	uint32_t nc = get16(p + 16), no = get16(p + 18), nm = get16(p + 20), k;
	const uint8_t *m = p + 32 + 4 * (nc + no);
	for (k = 0; k < nm && m + 32 * (k + 1) <= p + len; k++) {
		const uint8_t *e = m + 32 * k;
		uint64_t clock = get32(e + 8), ht = get16(e + 16), vt = get16(e + 24);
		if (ht && vt)
			return (uint32_t)(clock * 1000u / (ht * vt));
	}
	return 0;
}

static void xr_on_reply(uint16_t kind, uint16_t arg, uint32_t seq, const uint8_t *p, uint32_t len, const uint8_t *err)
{
	uint64_t ns = CTIL_N(win_now_ns)();
	uint32_t i, k;
	if (xr_facts_reply(kind, arg, p, len, err))
		return;
	switch (kind) {
	case K_ATOM:
		atom[arg] = p ? get32(p + 8) : 0;
		/* a window manager: the root's _NET_SUPPORTING_WM_CHECK names a window [EWMH] (its reply when it
		   comes; only a window opened full screen waits for it) */
		if (arg == A_CHECK) {
			if (atom[A_CHECK])
				rq_get_property(X.root, atom[A_CHECK], XA_WINDOW, 1, K_WMCHECK, 0);
			else
				has_wm = 0;
		}
		return;
	case K_WMCHECK:
		has_wm = p && p[1] == 32 && get32(p + 16) == 1;
		return;
	case K_STATE:
		if (arg < CTIL_WIN_N && window[arg])
			read_state_reply(arg, p, ns);
		return;
	case K_FOCUS:
		/* a picture's free signal without Present: the server has done every request before it */
		for (i = 0; i < CTIL_WIN_N; i++)
			for (k = 0; k < PICS; k++)
				if (pics[i][k].busy_seq && !xr_after(pics[i][k].busy_seq, seq))
					pics[i][k].busy_seq = 0;
		return;
	case K_RR:
		if (p) {
			uint32_t r = rr_refresh(p, len);
			if (r) {
				refresh_mhz_now = r;
				refresh_known = 1;
				for (i = 0; i < CTIL_WIN_N; i++)
					if (window[i])
						CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, r, ns);
			}
		}
		return;
	case K_RR_DISP_RES:
		if (p && len >= 32) {
			uint32_t nc = get16(p + 16);
			rr_config_ts = get32(p + 12);
			if (nc > 16)
				nc = 16;
			rr_ncrtcs = 0;
			for (k = 0; k < nc && 32 + 4 * (k + 1) <= len; k++)
				rr_crtcs[rr_ncrtcs++] = get32(p + 32 + 4 * k);
		}
		return;
	case K_RR_PRIM:
		if (p && len >= 12)
			rr_prim_out = get32(p + 8);
		return;
	case K_RR_OUT:
		if (p && len >= 16 && p[1] == 0)
			rr_prim_crtc = get32(p + 12);
		return;
	case K_RR_CRTC:
		if (p && len >= 24 && p[1] == 0) {
			uint32_t mode = get32(p + 20), cw = get16(p + 16), ch = get16(p + 18);
			if (mode != 0 && cw && ch && (arg == 0 || !rr_disp_w)) {
				rr_disp_w = cw;
				rr_disp_h = ch;
				display_x = (int16_t)get16(p + 12);
				display_y = (int16_t)get16(p + 14);
			}
		}
		return;
	default:
		return;
	}
}

static void xr_on_error(uint32_t seq, const uint8_t *err)
{
	(void)seq;
	xr_check_error(err);
	if (CTIL_N(setting)("X11_ERRORS"))
		fprintf(stderr, "window: X error %u on request %u.%u, sequence %u, value 0x%x\n", err[1], err[10],
			get16(err + 8), seq, get32(err + 4));
}

#if XRAW_CAN(PRESENT)
/* Present's events: a show completed at a vblank (UST, MSC: the vsync stamp, and the refresh where RandR has
   none), a pixmap idle (its picture or buffer free) */
static void present_event(const uint8_t *p, uint64_t ns)
{
	uint32_t t = get16(p + 8), i, k;
	int w;
	if (t == 1) {                                       /* PresentCompleteNotify */
		uint64_t ust = get64(p + 24), msc = get64(p + 32);
		if ((w = index_of(get32(p + 16))) < 0 || p[10] != 0)
			return;
		CTIL_N(win_vsync)((uint32_t)w, ust * 1000u, msc);
		if (!first_msc[w]) {
			first_msc[w] = msc;
			first_ust[w] = ust;
		} else if (!refresh_known && msc > first_msc[w] + 2 && ust > first_ust[w]) {
			/* the refresh measured from the window's first completion to this one: mHz = 1e9 x vblanks / us;
			   noted again when it moves by more than 1% */
			uint32_t r = (uint32_t)((msc - first_msc[w]) * 1000000000ull / (ust - first_ust[w]));
			uint32_t o = refresh_measured[w];
			if (!o || r > o + o / 100 || r + o / 100 < o) {
				refresh_measured[w] = r;
				CTIL_N(win_note)((uint32_t)w, CTIL_WIN_EV_REFRESH, r, ns);
			}
		}
		last_msc[w] = msc;
	} else if (t == 2) {                                /* PresentIdleNotify */
		uint32_t pm = get32(p + 24);
		for (i = 0; i < CTIL_WIN_N; i++) {
			for (k = 0; k < PICS; k++)
				if (pics[i][k].busy_pixmap == pm)
					pics[i][k].busy_pixmap = 0;
			for (k = 0; k < BUFS; k++)
				if (buf_pixmap[i][k] == pm)
					buf_busy[i][k] = 0;
		}
	}
}
#endif

static uint64_t pump_ns;

static void xr_on_event(const uint8_t *p, uint32_t len)
{
	uint8_t t = p[0] & 0x7F;
	uint64_t ns = pump_ns ? pump_ns : CTIL_N(win_now_ns)();
	int k;
	switch (t) {
	case 22:                                            /* ConfigureNotify */
		if ((k = index_of(get32(p + 8))) >= 0)
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_RESIZE, get16(p + 20) | (uint32_t)get16(p + 22) << 16, ns);
		return;
	case 33:                                            /* ClientMessage */
		if ((k = index_of(get32(p + 4))) >= 0 && get32(p + 8) == atom[A_PROTOCOLS] &&
		    get32(p + 12) == atom[A_DELETE])
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_CLOSE, 0, ns);
		return;
	case 9:                                             /* FocusIn */
	case 10:                                            /* FocusOut */
		/* the grab's own NotifyGrab (1) / NotifyUngrab (2) left out */
		if ((k = index_of(get32(p + 4))) >= 0 && p[8] != 1 && p[8] != 2)
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_FOCUS, t == 9, ns);
		return;
	case 28:                                            /* PropertyNotify */
		if ((k = index_of(get32(p + 4))) >= 0 && get32(p + 8) == atom[A_STATE] && atom[A_STATE])
			rq_get_property(window[k], atom[A_STATE], XA_ATOM, 32, K_STATE, (uint16_t)k);
		return;
	case 18:                                            /* UnmapNotify */
	case 19:                                            /* MapNotify */
		if ((k = index_of(get32(p + 8))) >= 0 && has_wm == 0)
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_MINIMISE, t == 18, ns);
		return;
	case 2: case 3: case 4: case 5: case 6:             /* Key, Button, Motion */
#ifdef CTIL_XRAW_INPUT
		CTIL_N(xraw_input)(p, len, index_of(get32(p + 12)), ns);
#endif
		return;
	case 35:                                            /* GenericEvent */
#if XRAW_CAN(PRESENT)
		if (XRAW_HAS(PRESENT) && p[1] == XRAW_MAJOR(PRESENT)) {
			present_event(p, ns);
			return;
		}
#endif
#if defined(CTIL_XRAW_INPUT) && XRAW_CAN(XI)
		if (XRAW_HAS(XI) && p[1] == XRAW_MAJOR(XI))
			CTIL_N(xraw_input)(p, len, -1, ns);
#endif
		return;
	default:
#if XRAW_CAN(RANDR)
		if (XRAW_HAS(RANDR) && t == XF.ext[XE_RANDR].event) {   /* RRScreenChangeNotify */
			uint32_t sw = get16(p + 24), sh = get16(p + 26);
			uint8_t *q = xr_req(XRAW_MAJOR(RANDR), 25, 8);   /* RRGetScreenResourcesCurrent */
			if (sw && sh)
				CTIL_N(win).display = CTIL_N(win_logical_of)(sw | sh << 16, CTIL_N(win).scale_q16[0]);
			put32(q + 4, X.root);
			xr_expect(K_RR, 0);
		}
#endif
		(void)len;
		return;
	}
}

/* ---- the windows ---- */

static void set_title(uint32_t i, const char *t)
{
	uint32_t n = (uint32_t)strlen(t);
	rq_change_property(window[i], XA_WM_NAME, XA_STRING, 8, n, t);
	if (atom[A_NAME] && atom[A_UTF8])
		rq_change_property(window[i], atom[A_NAME], atom[A_UTF8], 8, n, t);
}

static void set_fullscreen(uint32_t i, int on, uint64_t ns)
{
	if (has_wm > 0) {
		uint8_t *p = xr_req(25, 0, 44);                 /* SendEvent to the root: _NET_WM_STATE [EWMH] */
		put32(p + 4, X.root);
		put32(p + 8, (1u << 20) | (1u << 19));          /* SubstructureRedirect | SubstructureNotify */
		p[12] = 33;                                     /* ClientMessage */
		p[13] = 32;
		put32(p + 16, window[i]);
		put32(p + 20, atom[A_STATE]);
		put32(p + 24, on ? 1 : 0);
		put32(p + 28, atom[A_FULLSCREEN]);
		put32(p + 36, 1);
		return;
	}
	{
		uint32_t v[4] = { 0, 0, on ? X.width : windowed_geom[i][0], on ? X.height : windowed_geom[i][1] };
		rq_configure(window[i], 15, v, 4);
		CTIL_N(win_note)(i, CTIL_WIN_EV_MODE, on ? asked_mode[i] : CTIL_WIN_WINDOWED, ns);
	}
}

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint32_t i = CTIL_WIN_I(w);
	int32_t wx, wy;
	uint64_t ns;
	uint8_t *p;
	if (window[i])
		return 0;
	if (!CTIL_N(win_available)()) {
#ifdef CTIL_WINDOW_X11_RAW_IOURING
		if (!X.ring_refused)
#endif
		fprintf(stderr, "window: no X server with a 24-bit root (DISPLAY: %s)\n",
			getenv("DISPLAY") ? getenv("DISPLAY") : "unset");
		return -1;
	}
	if (!CTIL_N(win).display)
		display_ask();
	if (width == 0 || height == 0 || width > 0xFFFF || height > 0xFFFF) {
		width = 640;
		height = 480;
	}
	wx = (int32_t)(i * (width + 8));
	wy = 0;
#if CTIL_WIN_N > 1 && CTIL_SCREENS > 1
	/* a multiplexer's windows where the layout puts them (window.c win_place); a window manager may move them */
	if (!(flags & CTIL_WIN_OPEN_FULLSCREEN)) {
		CTIL_N(win_place)(i, width, height, &wx, &wy);
		wx += display_x;
		wy += display_y;
	}
#else
	(void)display_x;
	(void)display_y;
#endif
	window[i] = xr_id();
	p = xr_req(1, X.root_depth, 40);                    /* CreateWindow: BackPixel, EventMask */
	put32(p + 4, window[i]);
	put32(p + 8, X.root);
	put16(p + 12, (uint16_t)(int16_t)wx);
	put16(p + 14, (uint16_t)(int16_t)wy);
	put16(p + 16, width);
	put16(p + 18, height);
	put16(p + 22, 1);                                   /* InputOutput */
	put32(p + 24, X.root_visual);
	put32(p + 28, (1u << 1) | (1u << 11));
	put32(p + 32, X.black);
	/* StructureNotify, FocusChange, PropertyChange, Exposure; the keys, the buttons, the motion */
	put32(p + 36, (1u << 17) | (1u << 21) | (1u << 22) | (1u << 15) | 1u | 2u | 4u | 8u | (1u << 6));
	windowed_geom[i][0] = width;
	windowed_geom[i][1] = height;
	if (atom[A_PROTOCOLS] && atom[A_DELETE])
		rq_change_property(window[i], atom[A_PROTOCOLS], XA_ATOM, 32, 1, &atom[A_DELETE]);
	if (flags & CTIL_WIN_OPEN_FULLSCREEN) {
		/* whether a window manager is there decides how: its answer waited for, once */
		if (has_wm < 0)
			xr_wait(X.seq);
		if (has_wm > 0)
			rq_change_property(window[i], atom[A_STATE], XA_ATOM, 32, 1, &atom[A_FULLSCREEN]);
	}
#if XRAW_CAN(PRESENT)
	if (XRAW_HAS(PRESENT)) {
		present_eid[i] = xr_id();
		p = xr_req(XRAW_MAJOR(PRESENT), 3, 16);         /* PresentSelectInput: Complete, Idle */
		put32(p + 4, present_eid[i]);
		put32(p + 8, window[i]);
		put32(p + 12, 2 | 4);
	}
#endif
#if defined(CTIL_XRAW_INPUT) && defined(CTIL_XRAW_XI2) && XRAW_CAN(XI)
	if (XRAW_HAS(XI) && XRAW_VER(XI, 2, 0) && !opened) {
		/* XI2's raw events on the root (they come whichever window has the focus; the input back end keeps
		   those of a focused window): RawKeyPress/Release, RawButtonPress/Release, RawMotion [XI2PROTO] */
		p = xr_req(XRAW_MAJOR(XI), 46, 20);             /* XISelectEvents, one mask */
		put32(p + 4, X.root);
		put16(p + 8, 1);
		put16(p + 12, 1);                               /* XIAllMasterDevices */
		put16(p + 14, 1);
		put32(p + 16, (1u << 13) | (1u << 14) | (1u << 15) | (1u << 16) | (1u << 17));
		CTIL_N(xraw_xi2) = 1;
	}
#endif
#if defined(CTIL_XRAW_XI2_ONLY)
	if (!CTIL_N(xraw_xi2) && !opened)
		fprintf(stderr, "window: XSPE_INPUT_HOST=x11_raw_xi2 and this X server has no XI 2.0: no keys or buttons "
			"(x11_raw takes the core events then)\n");
#endif
	put32(xr_req(8, 0, 8) + 4, window[i]);              /* MapWindow */
	CTIL_N(win_reset)(i);
	ns = CTIL_N(win_now_ns)();
	CTIL_N(win_note)(i, CTIL_WIN_EV_RESIZE, width | height << 16, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, refresh_mhz_now, ns);
	if (flags & CTIL_WIN_OPEN_FULLSCREEN) {
		asked_mode[i] = CTIL_WIN_BORDERLESS;
		if (has_wm <= 0)
			set_fullscreen(i, 1, ns);
	}
	last_target[i] = last_msc[i] = first_msc[i] = first_ust[i] = 0;
	refresh_measured[i] = 0;
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] | CTIL_WIN_OPEN);
	opened++;
	xr_flush();
	return 0;
}

static void pic_free(uint32_t i, uint32_t k)
{
	struct pic *p = &pics[i][k];
	if (!p->pix)
		return;
#if XRAW_CAN(RENDER)
	if (p->src)
		rq_render_free(p->src);
	if (p->spict)
		rq_render_free(p->spict);
#endif
	if (p->spix)
		rq_free_pixmap(p->spix);
	put32(xr_req(60, 0, 8) + 4, p->gc);                 /* FreeGC */
	rq_free_pixmap(p->pixmap);
	put32(xr_req(XRAW_MAJOR(SHM), 2, 8) + 4, p->seg);   /* ShmDetach */
	/* the server's last use of the segment done before it goes (a round trip) */
	xr_wait(rq_input_focus());
	shmdt(p->pix);
	memset(p, 0, sizeof *p);
}

void CTIL_N(win_close)(uint32_t w)
{
	uint32_t i = CTIL_WIN_I(w), k;
	if (!window[i])
		return;
	for (k = 0; k < PICS; k++)
		pic_free(i, k);
	for (k = 0; k < BUFS; k++)
		if (buf_pixmap[i][k]) {
			rq_free_pixmap(buf_pixmap[i][k]);
			buf_pixmap[i][k] = buf_busy[i][k] = 0;
		}
	put32(xr_req(4, 0, 8) + 4, window[i]);              /* DestroyWindow */
	window[i] = 0;
	cursor_hidden &= ~(1u << i);
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] & ~(uint32_t)CTIL_WIN_OPEN);
	if (--opened == 0) {
		xr_disconnect();
		connected = 0;
		has_wm = -1;
	} else {
		xr_flush();
	}
}

static void apply_wants(uint32_t i, uint64_t ns)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t m = s->want[CTIL_WIN_WANT_MODE][i], c = s->want[CTIL_WIN_WANT_CURSOR][i];
	uint32_t f = s->want[CTIL_WIN_WANT_FIT][i], pm = s->want[CTIL_WIN_WANT_PRESENT][i];
	if (m <= CTIL_WIN_BORDERLESS && m != s->mode[i]) {
		if (s->mode[i] == CTIL_WIN_WINDOWED) {
			windowed_geom[i][0] = s->pixels[i] & 0xFFFF;
			windowed_geom[i][1] = s->pixels[i] >> 16;
		}
		asked_mode[i] = m;
		set_fullscreen(i, m != CTIL_WIN_WINDOWED, ns);
	}
	if (f && s->mode[i] == CTIL_WIN_WINDOWED) {
		uint64_t w = ((uint64_t)(f & 0xFFFF) * s->scale_q16[i] + 32768) >> 16;
		uint64_t h = ((uint64_t)(f >> 16) * s->scale_q16[i] + 32768) >> 16;
		uint32_t v[2];
		if (w > X.width || h > X.height) {
			if (w * X.height > h * X.width) {
				h = h * X.width / w;
				w = X.width;
			} else {
				w = w * X.height / h;
				h = X.height;
			}
		}
		v[0] = w ? (uint32_t)w : 1;
		v[1] = h ? (uint32_t)h : 1;
		rq_configure(window[i], 4 | 8, v, 2);
		s->want[CTIL_WIN_WANT_FIT][i] = 0;
	}
	hide_cursor(i, c & 1);
	if (c & 2) {
		uint8_t *p = xr_req(26, 1, 24);                 /* GrabPointer, owner events, async both */
		put32(p + 4, window[i]);
		put16(p + 8, (1u << 6) | 4 | 8);
		p[10] = 1;
		p[11] = 1;
		put32(p + 12, window[i]);
		xr_expect(K_IGNORE, 0);
	} else {
		put32(xr_req(27, 0, 8) + 4, 0);                 /* UngrabPointer, CurrentTime */
	}
	CTIL_N(win_store32)(&s->flags[i], (s->flags[i] & ~(uint32_t)(CTIL_WIN_CURSOR_HIDDEN | CTIL_WIN_CURSOR_CAPTURED)) |
			    (c & 1 ? CTIL_WIN_CURSOR_HIDDEN : 0) | (c & 2 ? CTIL_WIN_CURSOR_CAPTURED : 0));
	if (pm <= CTIL_WIN_IMMEDIATE)
		s->present[i] = pm;
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head, i;
	CTIL_N(win_note_injected)();
	if (!connected || !opened)
		return s->head - head;
	pump_ns = CTIL_N(win_now_ns)();
	xr_flush();
	xr_read();
	pump_ns = 0;
	if (X.lost || xr_refused) {
		/* the server gone (or not the probed one): every window closed */
		for (i = 0; i < CTIL_WIN_N; i++)
			if (window[i])
				CTIL_N(win_note)(i, CTIL_WIN_EV_CLOSE, 0, CTIL_N(win_now_ns)());
		return s->head - head;
	}
	if (s->want_serial != s->applied) {
		s->applied = s->want_serial;
		for (i = 0; i < CTIL_WIN_N; i++)
			if (window[i])
				apply_wants(i, CTIL_N(win_now_ns)());
	}
	for (i = 0; i < CTIL_WIN_N; i++)
		if (window[i] && s->title_serial[i] != s->title_applied[i]) {
			s->title_applied[i] = s->title_serial[i];
			set_title(i, s->title[i]);
		}
	xr_flush();
	return s->head - head;
}

/* ---- pictures ---- */

static int pic_busy(const struct pic *p) { return p->busy_pixmap || p->busy_seq; }

/* block until the server has let picture P go: its IdleNotify, or its GetInputFocus's reply (the server's pace) */
static void pic_wait(const struct pic *p)
{
	while (pic_busy(p) && !X.lost) {
		xr_flush();
		xr_read();
		if (!pic_busy(p) || X.lost)
			break;
		if (!xr_poll_wait(1000))
			break;   /* a server that never says idle: the segment is reused (a torn picture, not a hang) */
		xr_read();
	}
}

static int pic_make(uint32_t i, struct pic *p, uint32_t width, uint32_t height)
{
	size_t bytes = (size_t)width * height * 4;
	uint8_t *q;
	p->shmid = shmget(IPC_PRIVATE, bytes, IPC_CREAT | 0600);
	if (p->shmid < 0)
		return -1;
	p->pix = shmat(p->shmid, NULL, 0);
	shmctl(p->shmid, IPC_RMID, NULL);
	if (p->pix == (void *)-1) {
		p->pix = NULL;
		return -1;
	}
	p->seg = xr_id();
	q = xr_req(XRAW_MAJOR(SHM), 1, 16);                 /* ShmAttach (writable: a pixmap's must be) */
	put32(q + 4, p->seg);
	put32(q + 8, (uint32_t)p->shmid);
	p->pixmap = xr_id();
	q = xr_req(XRAW_MAJOR(SHM), 5, 28);                 /* ShmCreatePixmap */
	put32(q + 4, p->pixmap);
	put32(q + 8, window[i]);
	put16(q + 12, width);
	put16(q + 14, height);
	q[16] = 24;
	put32(q + 20, p->seg);
	p->gc = xr_id();
	q = xr_req(55, 0, 16);                              /* CreateGC */
	put32(q + 4, p->gc);
	put32(q + 8, p->pixmap);
#if XRAW_CAN(RENDER)
	if (XRAW_HAS(RENDER) && XF.render_format != 0) {
		uint32_t n = 7;
		p->src = rq_render_picture(p->pixmap, 0);
		q = xr_req(XRAW_MAJOR(RENDER), 30, 12 + pad4(n));   /* RenderSetPictureFilter "nearest" */
		put32(q + 4, p->src);
		put16(q + 8, n);
		memcpy(q + 12, "nearest", n);
	}
#endif
	p->w = width;
	p->h = height;
	return 0;
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w), k;
	struct pic *p;
	if (!window[i] || !XRAW_HAS(SHM) || width == 0 || height == 0 || width > 0x7FFF || height > 0x7FFF)
		return NULL;
	xr_read();
	k = pic_next[i];
	if (pic_busy(&pics[i][k]) && !pic_busy(&pics[i][k ^ 1]))
		k ^= 1;
	p = &pics[i][k];
	pic_wait(p);
	pic_next[i] = k;
	if (p->pix && (p->w != width || p->h != height))
		pic_free(i, k);
	if (!p->pix && pic_make(i, p, width, height)) {
		fprintf(stderr, "window: no MIT-SHM segment of %ux%u\n", width, height);
		return NULL;
	}
	return p->pix;
}

#if XRAW_CAN(PRESENT)
/* PIXMAP shown in window I by Present at the target MSC the present mode gives */
static void present_pixmap(uint32_t i, uint32_t pixmap)
{
	uint8_t *p = xr_req(XRAW_MAJOR(PRESENT), 1, 72);    /* PresentPixmap */
	uint32_t mode = CTIL_N(win).present[i];
	uint64_t target = 0;
	put32(p + 4, window[i]);
	put32(p + 8, pixmap);
	put32(p + 12, ++present_serial);
	if (mode == CTIL_WIN_FIFO) {
		/* each show its own vblank, after the last target and after the last completed */
		target = last_target[i] + 1 > last_msc[i] + 1 ? last_target[i] + 1 : last_msc[i] + 1;
		last_target[i] = target;
	}
	put32(p + 40, mode == CTIL_WIN_IMMEDIATE ? 1u : 0u);   /* PresentOptionAsync */
	put64(p + 48, target);
}
#endif

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w), k = pic_next[i];
	uint32_t ww = CTIL_N(win).pixels[i] & 0xFFFF, wh = CTIL_N(win).pixels[i] >> 16, shown;
	struct pic *p = &pics[i][k];
	if (!window[i] || !p->pix || p->w != width || p->h != height)
		return -1;
	shown = p->pixmap;
#if XRAW_CAN(RENDER)
	if (p->src && ww && wh && (ww != width || wh != height)) {
#if XRAW_CAN(PRESENT)
		if (XRAW_HAS(PRESENT)) {
			/* scaled into a window-sized pixmap of the picture's own, which Present shows */
			if (p->spix && (p->sw != ww || p->sh != wh)) {
				rq_render_free(p->spict);
				rq_free_pixmap(p->spix);
				p->spix = 0;
			}
			if (!p->spix) {
				p->spix = rq_create_pixmap(24, window[i], ww, wh);
				p->spict = rq_render_picture(p->spix, 0);
				p->sw = ww;
				p->sh = wh;
			}
			rq_render_scale(p->src, width, height, p->spict, ww, wh);
			shown = p->spix;
		} else
#endif
		{
			static uint32_t dst[CTIL_WIN_N];
			if (!dst[i])
				dst[i] = rq_render_picture(window[i], 0);
			rq_render_scale(p->src, width, height, dst[i], ww, wh);
			shown = 0;
		}
	} else
#endif
	if (!XRAW_HAS(PRESENT)) {
		uint8_t *q = xr_req(62, 0, 28);                 /* CopyArea */
		put32(q + 4, p->pixmap);
		put32(q + 8, window[i]);
		put32(q + 12, p->gc);
		put16(q + 24, width);
		put16(q + 26, height);
		shown = 0;
	}
	(void)ww;
	(void)wh;
#if XRAW_CAN(PRESENT)
	if (XRAW_HAS(PRESENT) && shown) {
		present_pixmap(i, shown);
		p->busy_pixmap = shown;
	} else
#endif
		p->busy_seq = rq_input_focus();
	pic_next[i] = k ^ 1;
	xr_flush();
	return 0;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	uint32_t i = CTIL_WIN_I(w);
	int fd;
	switch (what) {
	case CTIL_WIN_NATIVE_XCB_WINDOW: return window[i] ? (void *)(uintptr_t)window[i] : NULL;
	case CTIL_WIN_NATIVE_XCB_ROOT: return connected ? (void *)(uintptr_t)X.root : NULL;
	case CTIL_WIN_NATIVE_FD:
		fd = xr_native_fd();
		return connected && fd >= 0 ? (void *)(intptr_t)(fd + 1) : NULL;
	default: return NULL;
	}
}

#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
/* no surface: x11_raw has no WSI (VK_KHR_xcb_surface and VK_KHR_xlib_surface want those libraries' connections).
   The GPU host exports its images as dma-bufs (win_dmabuf_import) instead */
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	*count = 0;
	return NULL;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	(void)w;
	(void)instance;
	(void)surface;
	fprintf(stderr, "window: " XRAW_NAME " has no Vulkan surface (no WSI): the GPU host's images are shown as dma-bufs "
		"(DRI3 + Present, win_dmabuf_import)\n");
	return -1;
}
#endif

/* ---- the GPU host's dma-bufs: DRI3 + Present ---- */

int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
#if XRAW_CAN(DRI3) && XRAW_CAN(PRESENT)
	uint32_t wi = CTIL_WIN_I(w);
	uint8_t *p;
	int d;
	/* XRGB8888 / ARGB8888 ('XR24', 'AR24'): the root's depth 24 at 32 bits a pixel */
	if (!window[wi] || i >= BUFS || !XRAW_HAS(DRI3) || !XRAW_HAS(PRESENT) || X.nfds == XR_FDS ||
	    (fourcc != 0x34325258u && fourcc != 0x34325241u)) {
		fprintf(stderr, "window: no DRI3 + Present for a dma-buf here (DRI3 %s, format 0x%08x)\n",
			XRAW_HAS(DRI3) ? "yes" : "no", fourcc);
		return -1;
	}
	if (buf_pixmap[wi][i]) {
		rq_free_pixmap(buf_pixmap[wi][i]);   /* Present keeps a pixmap it still shows */
		buf_busy[wi][i] = 0;
	}
	d = dup(fd);
	if (d < 0)
		return -1;
	buf_pixmap[wi][i] = xr_id();
	if (XRAW_VER(DRI3, 1, 2)) {
		p = xr_req(XRAW_MAJOR(DRI3), 7, 64);            /* DRI3PixmapFromBuffers, one plane */
		put32(p + 4, buf_pixmap[wi][i]);
		put32(p + 8, window[wi]);
		p[12] = 1;
		put16(p + 16, width);
		put16(p + 18, height);
		put32(p + 20, stride);
		put32(p + 24, offset);
		p[52] = 24;
		p[53] = 32;
		put64(p + 56, modifier);
	} else {
		if (offset || (modifier != 0 && modifier != 0x00ffffffffffffffull)) {
			close(d);
			fprintf(stderr, "window: DRI3 %u.%u takes a linear buffer at offset 0 only\n",
				XF.ext[XE_DRI3].vmaj, XF.ext[XE_DRI3].vmin);
			return -1;
		}
		p = xr_req(XRAW_MAJOR(DRI3), 2, 24);            /* DRI3PixmapFromBuffer */
		put32(p + 4, buf_pixmap[wi][i]);
		put32(p + 8, window[wi]);
		put32(p + 12, stride * height);
		put16(p + 16, width);
		put16(p + 18, height);
		put16(p + 20, stride);
		p[22] = 24;
		p[23] = 32;
	}
	X.fds[X.nfds++] = d;   /* sent with the request's bytes */
	xr_flush();
	return 0;
#else
	(void)w;
	(void)i;
	(void)fd;
	(void)width;
	(void)height;
	(void)stride;
	(void)offset;
	(void)fourcc;
	(void)modifier;
	fprintf(stderr, "window: the X server this build probed has no DRI3 (or no Present): no dma-buf is shown\n");
	return -1;
#endif
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
#if XRAW_CAN(DRI3) && XRAW_CAN(PRESENT)
	uint32_t wi = CTIL_WIN_I(w);
	if (!window[wi] || i >= BUFS || !buf_pixmap[wi][i]) {
		if (acquire_fence_fd >= 0)
			close(acquire_fence_fd);
		return -1;
	}
	if (acquire_fence_fd >= 0) {
		/* the GPU's work done: the sync file waited for here (a wait :on :fence). PresentPixmapSynced with a
		   DRI3 syncobj would hand it to the server instead (docs/window.md, decisions) */
		xr_wait_fd(acquire_fence_fd, 1000);
		close(acquire_fence_fd);
	}
	while (buf_busy[wi][i] && !X.lost) {
		xr_flush();
		xr_read();
		if (!buf_busy[wi][i] || X.lost)
			break;
		if (!xr_poll_wait(1000))
			break;
		xr_read();
	}
	present_pixmap(wi, buf_pixmap[wi][i]);
	buf_busy[wi][i] = 1;
	xr_flush();
	return 0;
#else
	(void)w;
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return -1;
#endif
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
	uint32_t wi = CTIL_WIN_I(w);
	if (i >= BUFS)
		return 1;
	if (buf_busy[wi][i])
		xr_read();
	return !buf_busy[wi][i];
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	/* one buffer, linear: imported again each call (i915's raw host, until it keeps its buffers) */
	if (CTIL_N(win_dmabuf_import)(w, 0, fd, width, height, stride, 0, fourcc, 0))
		return -1;
	return CTIL_N(win_dmabuf_show)(w, 0, -1);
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
	fprintf(stderr, "window: " XRAW_NAME " allocates no buffers (no GBM): the GPU host exports its own and imports them "
		"with win_dmabuf_import\n");
	return -1;
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return -1;
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
	(void)w;
	(void)i;
	return -1;
}

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
	(void)w;
	(void)out;
	fprintf(stderr, "window: a DXGI swapchain's window is the win_raw back end's (XSPE_WINDOW_HOST=win)\n");
	return -1;
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w;
	(void)out;
	fprintf(stderr, "window: Metal's layer is SDL 3's window's (XSPE_WINDOW_HOST=sdl)\n");
	return -1;
}
