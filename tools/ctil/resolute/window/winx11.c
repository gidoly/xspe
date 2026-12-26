/* winx11.c - the x11_xcb window back end (XSPE_WINDOW_HOST=x11_xcb, or x11): the abstract window state (window.h)
 * on an X11 window through XCB.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled only in a build whose window host is x11_xcb (cmake/window.cmake, CTIL_WINDOW_X11_XCB). [XPROTO] [XCB]
 *
 * The pump: xcb_poll_for_event until it gives none, never xcb_wait_for_event; XCB hands each event over in the
 * buffer it read it into (no copy of ours). Requests are sent without waiting for a reply: the one round trip is
 * at win_open (the atoms, the window manager's check). The events:
 *   ConfigureNotify   RESIZE (a move, the same size, changes nothing: win_note drops it)
 *   ClientMessage     WM_PROTOCOLS / WM_DELETE_WINDOW: CLOSE [ICCCM 4.2.8.1]
 *   FocusIn/FocusOut  FOCUS (the grab's own NotifyGrab/NotifyUngrab left out)
 *   PropertyNotify    _NET_WM_STATE: MODE (_NET_WM_STATE_FULLSCREEN), MINIMISE (_NET_WM_STATE_HIDDEN) and
 *                     MAXIMISE (_NET_WM_STATE_MAXIMIZED_HORZ/_VERT) [EWMH]
 *   UnmapNotify/Map   MINIMISE where no window manager says _NET_WM_STATE
 *   RRScreenChangeNotify  REFRESH (the RandR CRTC's mode) [RANDR]
 * A stamp is CLOCK_MONOTONIC when the pump takes the event: X's own timestamps are the server's milliseconds, on
 * another clock, and not every event has one.
 *
 * Full screen: the EWMH request (a _NET_WM_STATE client message to the root) where a window manager says it
 * supports it, its answer the PropertyNotify; with no window manager (Xvfb, a bare server) the window is
 * configured over the screen itself and the MODE noted at once. Borderless and exclusive are the same here: X has
 * no exclusive mode of its own (a RandR mode change would be one; not done).
 *
 * A picture in memory: MIT-SHM [MIT-SHM]. Each window has two System V segments, each a server pixmap
 * (xcb_shm_create_pixmap), so the server reads the stores in place: the screen resolute's stores go into the
 * segment, and the show is one server-side copy into the window (CopyArea, or Render's Composite with a scaling
 * transform when the window's size is not the picture's [RENDER]). A segment is written again only after the
 * server has done its show: the show's request is followed by a GetInputFocus, whose reply (taken without waiting,
 * xcb_poll_for_reply) frees it; with both in flight, the older one's reply is waited for (the server's pace, the
 * FIFO a compositor gives). Copies: 0 on the CPU, 1 in the server (2 with a compositor's own).
 *
 * Present [PRESENT] (CTIL_HAVE_XCB_PRESENT, and the server has it): the picture's pixmap (or, scaled, a window-sized
 * pixmap RENDER composited it into) shown by PresentPixmap at a target MSC, the window's CompleteNotify and
 * IdleNotify on a special event queue of their own (xcb_register_for_special_xge, polled by the pump): the
 * completion's UST and MSC the vsync stamp, the IdleNotify the segment's free signal in place of GetInputFocus.
 *
 * The frame's table (hostframe.h, docs/hostisa.md "The run time"): window 0's shows are the machine's frames
 * (screen.c). A FIFO show targets the MSC of the vblank its frame aims at (frame_aimed, the table's HA_VBLANK row:
 * the last completion's MSC plus the periods since its UST), never before FIFO's next. Each of its completions that
 * showed a picture (not skipped) is the vblank's stamp of the frame it showed (frame_vblank: each PresentPixmap keeps
 * frame_next, the number its caller's frame_shown gives it, under its serial), the grid the frames aim at. The
 * display's kind is RandR 1.4's providers', said once beside the display's query (frame_crtc: a
 * display's server has one, a GPU's driver; Xvfb none, its CRTC Present's timer); a server with no RandR 1.4 cannot
 * say it: refused by name, and the table's row stays the assumed one.
 *
 * x11_xlib (winxlib.c includes this file with CTIL_WINDOW_X11_XLIB): the connection is Xlib's (XOpenDisplay), XCB's
 * under it taken with XGetXCBConnection and its event queue given to XCB (XSetEventQueueOwner), so every path here
 * is the same; Vulkan's surface is VK_KHR_xlib_surface on the Display.
 *
 * The facts (xfacts.h): with the window build model native (KIT_MODEL_WINDOW_DYNAMIC 0) RENDER's format of the root
 * visual and RandR's refresh are the configure probe's, and their round trips at the first open are gone; XCB still
 * asks QueryExtension itself, once, the first time an extension's request is made.
 *
 * Vulkan: VK_KHR_xcb_surface on the window [VK-WSI]. The input back end (hidxcb.c: x11_xinput, x11_core) takes the
 * window's device events from this pump (CTIL_XCB_INPUT); without it they are dropped here.
 */
#define _POSIX_C_SOURCE 200809L
#include <stdint.h>
#include <stdio.h>
#include <unistd.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <poll.h>
#include <sys/ipc.h>
#include <sys/shm.h>

#include <xcb/xcb.h>
#include <xcb/xcbext.h>   /* xcb_poll_for_reply */
#include <xcb/shm.h>
#ifdef CTIL_HAVE_XCB_RANDR
#include <xcb/randr.h>
#endif
#ifdef CTIL_HAVE_XCB_RENDER
#include <xcb/render.h>
#endif
#ifdef CTIL_HAVE_XCB_PRESENT
#include <xcb/present.h>
#endif
#if defined(CTIL_XCB_INPUT) && defined(CTIL_XCB_XI2)
#include <xcb/xinput.h>
#endif
#ifdef CTIL_WINDOW_X11_XLIB
#include <X11/Xlib.h>
#include <X11/Xlib-xcb.h>
#endif
#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
#ifdef CTIL_WINDOW_X11_XLIB
#include <vulkan/vulkan_xlib.h>
#else
#include <vulkan/vulkan_xcb.h>
#endif
#endif

#include "window.h"
#include "xfacts.h"
#include "hostframe.h"

#ifdef CTIL_XCB_INPUT
/* the input back end's (hidxcb.c): a device event at NS; XI's major opcode, 0 without XI2 */
void CTIL_N(xcb_input_event)(const xcb_generic_event_t *e, uint64_t ns);
extern uint8_t CTIL_N(xcb_xi_opcode);
#endif

enum { A_PROTOCOLS, A_DELETE, A_STATE, A_FULLSCREEN, A_HIDDEN, A_MAX_HORZ, A_MAX_VERT, A_NAME, A_UTF8, A_CHECK,
       A_WORKAREA, A_FRAME_EXTENTS, A_CURRENT_DESKTOP, A_ATOMS };
static const char *const atom_names[A_ATOMS] = {
	"WM_PROTOCOLS", "WM_DELETE_WINDOW", "_NET_WM_STATE", "_NET_WM_STATE_FULLSCREEN", "_NET_WM_STATE_HIDDEN",
	"_NET_WM_STATE_MAXIMIZED_HORZ", "_NET_WM_STATE_MAXIMIZED_VERT", "_NET_WM_NAME", "UTF8_STRING",
	"_NET_SUPPORTING_WM_CHECK", "_NET_WORKAREA", "_NET_FRAME_EXTENTS", "_NET_CURRENT_DESKTOP"
};

static xcb_connection_t *conn;
static xcb_screen_t *screen;
static xcb_atom_t atom[A_ATOMS];
static int has_wm, has_shm, opened;
static int32_t display_x, display_y; /* the primary RandR CRTC's origin on the root screen */
static uint32_t display_w, display_h;
static int32_t win_x[CTIL_WIN_N], win_y[CTIL_WIN_N];
static int32_t placed_x[CTIL_WIN_N], placed_y[CTIL_WIN_N];
static int placed_ok[CTIL_WIN_N], user_moved[CTIL_WIN_N];
static uint8_t shm_event;            /* the MIT-SHM extension's first event (none used: the replies free) */
#ifdef CTIL_HAVE_XCB_RANDR
static uint8_t randr_event;
static int has_randr;
#endif
#ifdef CTIL_HAVE_XCB_RENDER
static int has_render;
static xcb_render_pictformat_t window_format;
#endif
static xcb_cursor_t blank_cursor;
#ifdef CTIL_WINDOW_X11_XLIB
static Display *dpy;
#endif
#ifdef CTIL_HAVE_XCB_PRESENT
static int has_present;
static xcb_special_event_t *present_q[CTIL_WIN_N];
static uint64_t last_target[CTIL_WIN_N], last_msc[CTIL_WIN_N], last_ust[CTIL_WIN_N], first_msc[CTIL_WIN_N],
	first_ust[CTIL_WIN_N];
static uint32_t present_serial, refresh_now[CTIL_WIN_N];
/* the frame (frame_next) each PresentPixmap of window 0 shows, by its serial: the completion's frame_vblank */
#define PRESENT_SEQS 16
static uint64_t present_seq[PRESENT_SEQS];
#endif

static int copy_said;   /* window 0 shown by CopyArea while the frame's table drives: said */

/* a window: its id, the size the server last said, the mode asked for; its two pictures */
static xcb_window_t window[CTIL_WIN_N];
static uint32_t windowed_geom[CTIL_WIN_N][2];   /* the windowed size, kept while full screen without a WM */
static uint32_t asked_mode[CTIL_WIN_N];
enum { PICS = 2 };
struct pic {
	uint32_t *pix;
	uint32_t w, h;
	int shmid;
	xcb_shm_seg_t seg;
	xcb_pixmap_t pixmap;
	xcb_gcontext_t gc;
#ifdef CTIL_HAVE_XCB_RENDER
	xcb_render_picture_t src, dst;
#endif
	unsigned busy;                        /* the show's GetInputFocus: its reply frees the segment */
	xcb_pixmap_t busy_pixmap;             /* Present holds this pixmap until its IdleNotify */
	xcb_pixmap_t spix;                    /* the window-sized pixmap a scaled picture is composited into */
#ifdef CTIL_HAVE_XCB_RENDER
	xcb_render_picture_t spict;
#endif
	uint32_t sw, sh;
};
static struct pic pics[CTIL_WIN_N][PICS];
static uint32_t pic_next[CTIL_WIN_N];

uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

/* the connection, made once: the atoms and the extensions asked for together, one round trip for them all */
static int connect_once(void)
{
	xcb_intern_atom_cookie_t ac[A_ATOMS];
	const xcb_query_extension_reply_t *ext;
	int n, i;
	if (conn)
		return 0;
#ifdef CTIL_WINDOW_X11_XLIB
	/* Xlib's connection, XCB's under it: the events read by XCB */
	dpy = XOpenDisplay(NULL);
	if (!dpy)
		return -1;
	conn = XGetXCBConnection(dpy);
	XSetEventQueueOwner(dpy, XCBOwnsEventQueue);
	n = DefaultScreen(dpy);
#else
	conn = xcb_connect(NULL, &n);
	if (xcb_connection_has_error(conn)) {
		xcb_disconnect(conn);
		conn = NULL;
		return -1;
	}
#endif
	{
		xcb_screen_iterator_t it = xcb_setup_roots_iterator(xcb_get_setup(conn));
		for (; it.rem && n > 0; n--)
			xcb_screen_next(&it);
		screen = it.data;
	}
	xcb_prefetch_extension_data(conn, &xcb_shm_id);
#ifdef CTIL_HAVE_XCB_RANDR
	xcb_prefetch_extension_data(conn, &xcb_randr_id);
#endif
#ifdef CTIL_HAVE_XCB_RENDER
	xcb_prefetch_extension_data(conn, &xcb_render_id);
#endif
#ifdef CTIL_HAVE_XCB_PRESENT
	xcb_prefetch_extension_data(conn, &xcb_present_id);
#endif
	for (i = 0; i < A_ATOMS; i++)
		ac[i] = xcb_intern_atom(conn, 0, (uint16_t)strlen(atom_names[i]), atom_names[i]);
	for (i = 0; i < A_ATOMS; i++) {
		xcb_intern_atom_reply_t *r = xcb_intern_atom_reply(conn, ac[i], NULL);
		atom[i] = r ? r->atom : XCB_ATOM_NONE;
		free(r);
	}
	/* a window manager: the root's _NET_SUPPORTING_WM_CHECK names a window [EWMH] */
	{
		xcb_get_property_reply_t *r = xcb_get_property_reply(conn,
			xcb_get_property(conn, 0, screen->root, atom[A_CHECK], XCB_ATOM_WINDOW, 0, 1), NULL);
		has_wm = r && xcb_get_property_value_length(r) == 4;
		free(r);
	}
	ext = xcb_get_extension_data(conn, &xcb_shm_id);
	has_shm = ext && ext->present;
	shm_event = ext ? ext->first_event : 0;
	(void)shm_event;
#ifdef CTIL_HAVE_XCB_RANDR
	ext = xcb_get_extension_data(conn, &xcb_randr_id);
	has_randr = ext && ext->present;
	randr_event = ext ? ext->first_event : 0;
#endif
#ifdef CTIL_HAVE_XCB_RENDER
	ext = xcb_get_extension_data(conn, &xcb_render_id);
	has_render = ext && ext->present;
#if !KIT_MODEL_WINDOW_DYNAMIC
	/* the probe's: no round trip */
	window_format = XF.render_format;
	has_render = has_render && window_format != 0;
	if (0) {
#else
	if (has_render) {
#endif
		/* the root visual's format: the windows', and the pixmaps' (the same depth and visual) */
		xcb_render_query_pict_formats_reply_t *r = xcb_render_query_pict_formats_reply(conn,
			xcb_render_query_pict_formats(conn), NULL);
		xcb_render_pictscreen_iterator_t si;
		has_render = 0;
		if (r)
			for (si = xcb_render_query_pict_formats_screens_iterator(r); si.rem; xcb_render_pictscreen_next(&si)) {
				xcb_render_pictdepth_iterator_t di = xcb_render_pictscreen_depths_iterator(si.data);
				for (; di.rem; xcb_render_pictdepth_next(&di)) {
					xcb_render_pictvisual_iterator_t vi = xcb_render_pictdepth_visuals_iterator(di.data);
					for (; vi.rem; xcb_render_pictvisual_next(&vi))
						if (vi.data->visual == screen->root_visual) {
							window_format = vi.data->format;
							has_render = 1;
						}
				}
			}
		free(r);
	}
#endif
#ifdef CTIL_HAVE_XCB_PRESENT
	ext = xcb_get_extension_data(conn, &xcb_present_id);
	has_present = ext && ext->present;
#endif
#if defined(CTIL_XCB_INPUT) && defined(CTIL_XCB_XI2)
	/* XI2's raw events on the root: the version announced (its reply not waited for), then the selection */
	ext = xcb_get_extension_data(conn, &xcb_input_id);
	if (ext && ext->present) {
		struct {
			xcb_input_event_mask_t head;
			uint32_t mask;
		} m = { { XCB_INPUT_DEVICE_ALL_MASTER, 1 },
			XCB_INPUT_XI_EVENT_MASK_RAW_KEY_PRESS | XCB_INPUT_XI_EVENT_MASK_RAW_KEY_RELEASE |
			XCB_INPUT_XI_EVENT_MASK_RAW_BUTTON_PRESS | XCB_INPUT_XI_EVENT_MASK_RAW_BUTTON_RELEASE |
			XCB_INPUT_XI_EVENT_MASK_RAW_MOTION };
		xcb_discard_reply(conn, xcb_input_xi_query_version(conn, 2, 2).sequence);
		xcb_input_xi_select_events(conn, screen->root, 1, &m.head);
		CTIL_N(xcb_xi_opcode) = ext->major_opcode;
	}
#endif
	/* the hidden cursor: an empty 1x1 glyph */
	{
		xcb_pixmap_t p = xcb_generate_id(conn);
		blank_cursor = xcb_generate_id(conn);
		xcb_create_pixmap(conn, 1, p, screen->root, 1, 1);
		xcb_create_cursor(conn, blank_cursor, p, p, 0, 0, 0, 0, 0, 0, 0, 0);
		xcb_free_pixmap(conn, p);
	}
	return 0;
}

int CTIL_N(win_available)(void)
{
	const char *d = getenv("DISPLAY");
	return d && *d && connect_once() == 0 && screen && screen->root_depth == 24;
}

/* the display's kind, once, for the frame's table (frame_crtc): RandR 1.4's providers (GetProviders), which a
   display's server has (a GPU's driver) and Xvfb has none (its CRTC Present's timer). Refused by name where RandR
   cannot say: the table's row stays the assumed one (KIT_FRAME_CRTC gives it) */
static void crtc_kind_ask(void)
{
	static int asked;
	if (asked)
		return;
	asked = 1;
#ifdef CTIL_HAVE_XCB_RANDR
	if (!has_randr) {
		fprintf(stderr, "window: %s: the X server has no RANDR: the display's kind is not said (frame_crtc), "
			"a server's timer assumed (KIT_FRAME_CRTC=real says otherwise)\n", CTIL_WINDOW_HOST);
		return;
	}
	{
		xcb_randr_query_version_reply_t *v = xcb_randr_query_version_reply(conn,
			xcb_randr_query_version(conn, 1, 4), NULL);
		uint32_t major = v ? v->major_version : 0, minor = v ? v->minor_version : 0;
		xcb_randr_get_providers_reply_t *p;
		free(v);
		if (major < 1 || (major == 1 && minor < 4)) {
			fprintf(stderr, "window: %s: the X server's RANDR is %u.%u, and its providers (GetProviders) are "
				"1.4's: the display's kind is not said (frame_crtc), a server's timer assumed "
				"(KIT_FRAME_CRTC=real says otherwise)\n", CTIL_WINDOW_HOST, major, minor);
			return;
		}
		p = xcb_randr_get_providers_reply(conn, xcb_randr_get_providers(conn, screen->root), NULL);
		if (!p) {
			fprintf(stderr, "window: %s: RANDR %u.%u's GetProviders gave no reply: the display's kind is not "
				"said (frame_crtc), a server's timer assumed (KIT_FRAME_CRTC=real says otherwise)\n",
				CTIL_WINDOW_HOST, major, minor);
			return;
		}
		CTIL_N(frame_crtc)(p->num_providers > 0);
		free(p);
	}
#else
	fprintf(stderr, "window: %s: built without xcb-randr (CTIL_HAVE_XCB_RANDR): the display's kind is not said "
		"(frame_crtc), a server's timer assumed (KIT_FRAME_CRTC=real says otherwise)\n", CTIL_WINDOW_HOST);
#endif
}

/* the primary output's CRTC (else the first active CRTC, else the root screen) -> state's DISPLAY and origin; the
   display's kind beside it, the first time */
static uint32_t display_ask(void)
{
	uint32_t w = 0, h = 0;
	int32_t ox = 0, oy = 0;
#ifdef CTIL_HAVE_XCB_RANDR
	if (has_randr) {
		xcb_randr_get_screen_resources_current_cookie_t rc =
			xcb_randr_get_screen_resources_current(conn, screen->root);
		xcb_randr_get_output_primary_cookie_t pc = xcb_randr_get_output_primary(conn, screen->root);
		xcb_randr_get_screen_resources_current_reply_t *r =
			xcb_randr_get_screen_resources_current_reply(conn, rc, NULL);
		xcb_randr_get_output_primary_reply_t *pr = xcb_randr_get_output_primary_reply(conn, pc, NULL);
		if (r) {
			xcb_randr_crtc_t crtc = XCB_NONE;
			if (pr && pr->output != XCB_NONE) {
				xcb_randr_get_output_info_reply_t *oi = xcb_randr_get_output_info_reply(conn,
					xcb_randr_get_output_info(conn, pr->output, r->config_timestamp), NULL);
				if (oi) {
					crtc = oi->crtc;
					free(oi);
				}
			}
			if (crtc != XCB_NONE) {
				xcb_randr_get_crtc_info_reply_t *ci = xcb_randr_get_crtc_info_reply(conn,
					xcb_randr_get_crtc_info(conn, crtc, r->config_timestamp), NULL);
				if (ci && ci->mode != XCB_NONE && ci->width && ci->height) {
					ox = ci->x;
					oy = ci->y;
					w = ci->width;
					h = ci->height;
				}
				free(ci);
			}
			if (!w || !h) {
				xcb_randr_crtc_t *crtcs = xcb_randr_get_screen_resources_current_crtcs(r);
				int n = xcb_randr_get_screen_resources_current_crtcs_length(r), k;
				for (k = 0; k < n && (!w || !h); k++) {
					xcb_randr_get_crtc_info_reply_t *ci = xcb_randr_get_crtc_info_reply(conn,
						xcb_randr_get_crtc_info(conn, crtcs[k], r->config_timestamp), NULL);
					if (ci && ci->mode != XCB_NONE && ci->width && ci->height) {
						ox = ci->x;
						oy = ci->y;
						w = ci->width;
						h = ci->height;
					}
					free(ci);
				}
			}
			free(r);
		}
		free(pr);
	}
#endif
	if ((!w || !h) && screen) {
		w = screen->width_in_pixels;
		h = screen->height_in_pixels;
		ox = oy = 0;
	} else if (screen) {
		if (w > screen->width_in_pixels)
			w = screen->width_in_pixels;
		if (h > screen->height_in_pixels)
			h = screen->height_in_pixels;
	}
	display_x = ox;
	display_y = oy;
	display_w = w;
	display_h = h;
	CTIL_N(win).display = CTIL_N(win_logical_of)((w & 0xFFFF) | (h & 0xFFFF) << 16, CTIL_N(win).scale_q16[0]);
	crtc_kind_ask();
	return CTIL_N(win).display;
}

static void monitor_for_rect(int32_t wx, int32_t wy, int32_t ww, int32_t wh,
			     int32_t *ml, int32_t *mt, int32_t *mr, int32_t *mb)
{
	int32_t l = display_w && display_h ? display_x : 0;
	int32_t t = display_w && display_h ? display_y : 0;
	int32_t r = display_w && display_h ? display_x + (int32_t)display_w : (int32_t)screen->width_in_pixels;
	int32_t b = display_w && display_h ? display_y + (int32_t)display_h : (int32_t)screen->height_in_pixels;
#ifdef CTIL_HAVE_XCB_RANDR
	if (has_randr && ww > 0 && wh > 0) {
		xcb_randr_get_screen_resources_current_reply_t *sr = xcb_randr_get_screen_resources_current_reply(conn,
			xcb_randr_get_screen_resources_current(conn, screen->root), NULL);
		if (sr) {
			xcb_randr_crtc_t *crtcs = xcb_randr_get_screen_resources_current_crtcs(sr);
			int n = xcb_randr_get_screen_resources_current_crtcs_length(sr), k;
			int64_t best_area = 0;
			for (k = 0; k < n; k++) {
				xcb_randr_get_crtc_info_reply_t *ci = xcb_randr_get_crtc_info_reply(conn,
					xcb_randr_get_crtc_info(conn, crtcs[k], sr->config_timestamp), NULL);
				if (ci && ci->mode != XCB_NONE && ci->width && ci->height) {
					int32_t cl = ci->x, ct = ci->y;
					int32_t cr = cl + (int32_t)ci->width, cb = ct + (int32_t)ci->height;
					int32_t ol = wx > cl ? wx : cl;
					int32_t ot = wy > ct ? wy : ct;
					int32_t or_ = wx + ww < cr ? wx + ww : cr;
					int32_t ob = wy + wh < cb ? wy + wh : cb;
					if (or_ > ol && ob > ot) {
						int64_t area = (int64_t)(or_ - ol) * (int64_t)(ob - ot);
						if (area > best_area) {
							best_area = area;
							l = cl;
							t = ct;
							r = cr;
							b = cb;
						}
					}
				}
				free(ci);
			}
			free(sr);
		}
	}
#else
	(void)wx;
	(void)wy;
	(void)ww;
	(void)wh;
#endif
	*ml = l;
	*mt = t;
	*mr = r;
	*mb = b;
}

static uint32_t current_desktop_ask(void)
{
	uint32_t desk = 0;
	if (has_wm && atom[A_CURRENT_DESKTOP]) {
		xcb_get_property_reply_t *rep = xcb_get_property_reply(conn,
			xcb_get_property(conn, 0, screen->root, atom[A_CURRENT_DESKTOP], XCB_ATOM_CARDINAL, 0, 1), NULL);
		if (rep) {
			if (xcb_get_property_value_length(rep) >= 4)
				desk = *(const uint32_t *)xcb_get_property_value(rep);
			free(rep);
		}
	}
	return desk;
}

static void work_area_ask(int32_t wx, int32_t wy, int32_t ww, int32_t wh,
			  int32_t *left, int32_t *top, int32_t *right, int32_t *bottom)
{
	int32_t ml, mt, mr, mb;
	monitor_for_rect(wx, wy, ww, wh, &ml, &mt, &mr, &mb);
	*left = ml;
	*top = mt;
	*right = mr;
	*bottom = mb;
	if (has_wm && atom[A_WORKAREA]) {
		uint32_t desk = current_desktop_ask();
		xcb_get_property_reply_t *rep = xcb_get_property_reply(conn,
			xcb_get_property(conn, 0, screen->root, atom[A_WORKAREA], XCB_ATOM_CARDINAL, desk * 4, 4), NULL);
		if ((!rep || xcb_get_property_value_length(rep) < 16) && desk > 0) {
			free(rep);
			rep = xcb_get_property_reply(conn,
				xcb_get_property(conn, 0, screen->root, atom[A_WORKAREA], XCB_ATOM_CARDINAL, 0, 4), NULL);
		}
		if (rep) {
			if (xcb_get_property_value_length(rep) >= 16) {
				const uint32_t *v = (const uint32_t *)xcb_get_property_value(rep);
				if (v[2] > 0 && v[3] > 0) {
					int32_t wal = (int32_t)v[0], wat = (int32_t)v[1];
					ctil_win_clip_work_area(ml, mt, mr, mb,
								wal, wat, wal + (int32_t)v[2], wat + (int32_t)v[3],
								left, top, right, bottom);
				}
			}
			free(rep);
		}
	}
}

static void frame_extents_ask(uint32_t i, int32_t *bl, int32_t *br, int32_t *bt, int32_t *bb)
{
	*bl = *br = *bt = *bb = 0;
	if (has_wm && atom[A_FRAME_EXTENTS] && window[i]) {
		xcb_get_property_reply_t *rep = xcb_get_property_reply(conn,
			xcb_get_property(conn, 0, window[i], atom[A_FRAME_EXTENTS], XCB_ATOM_CARDINAL, 0, 4), NULL);
		if (rep) {
			if (xcb_get_property_value_length(rep) >= 16) {
				const uint32_t *v = (const uint32_t *)xcb_get_property_value(rep);
				*bl = (int32_t)v[0];
				*br = (int32_t)v[1];
				*bt = (int32_t)v[2];
				*bb = (int32_t)v[3];
			}
			free(rep);
		}
	}
}

uint32_t CTIL_N(win_display)(void)
{
	if (!CTIL_N(win_available)())
		return CTIL_N(win).display;
	return display_ask();
}

static int index_of(xcb_window_t id)
{
	uint32_t i;
	for (i = 0; i < CTIL_WIN_N; i++)
		if (window[i] == id && id)
			return (int)i;
	return -1;
}

static uint32_t refresh_ask(uint32_t i);
/* the refresh of the CRTC that shows most of window I, mHz; 0 unknown */
static uint32_t refresh_mhz(uint32_t i)
{
#if !KIT_MODEL_WINDOW_DYNAMIC
	(void)i;
	return XF.refresh_mhz;   /* the probe's; a RandR change asks again (refresh_ask) */
#endif
	return refresh_ask(i);
}

static uint32_t refresh_ask(uint32_t i)
{
#ifdef CTIL_HAVE_XCB_RANDR
	xcb_randr_get_screen_resources_current_reply_t *r;
	uint32_t best = 0;
	(void)i;
	if (!has_randr)
		return 0;
	r = xcb_randr_get_screen_resources_current_reply(conn,
		xcb_randr_get_screen_resources_current(conn, screen->root), NULL);
	if (r) {
		xcb_randr_mode_info_t *m = xcb_randr_get_screen_resources_current_modes(r);
		int n = xcb_randr_get_screen_resources_current_modes_length(r), k;
		/* the first mode with a rate: one monitor's, which a window on Xvfb or a single display is on */
		for (k = 0; k < n && !best; k++)
			if (m[k].htotal && m[k].vtotal)
				best = (uint32_t)((uint64_t)m[k].dot_clock * 1000u / ((uint64_t)m[k].htotal * m[k].vtotal));
		free(r);
	}
	return best;
#else
	(void)i;
	return 0;
#endif
}

static void set_title(uint32_t i, const char *t)
{
	uint32_t n = (uint32_t)strlen(t);
	xcb_change_property(conn, XCB_PROP_MODE_REPLACE, window[i], XCB_ATOM_WM_NAME, XCB_ATOM_STRING, 8, n, t);
	if (atom[A_NAME])
		xcb_change_property(conn, XCB_PROP_MODE_REPLACE, window[i], atom[A_NAME], atom[A_UTF8], 8, n, t);
}

/* window I full screen or not: the window manager's (EWMH), or with none the window over the screen */
static void set_fullscreen(uint32_t i, int on, uint64_t ns)
{
	if (has_wm) {
		xcb_client_message_event_t e;
		memset(&e, 0, sizeof e);
		e.response_type = XCB_CLIENT_MESSAGE;
		e.format = 32;
		e.window = window[i];
		e.type = atom[A_STATE];
		e.data.data32[0] = on ? 1 : 0;   /* _NET_WM_STATE_ADD / _REMOVE */
		e.data.data32[1] = atom[A_FULLSCREEN];
		e.data.data32[3] = 1;            /* a normal application's */
		xcb_send_event(conn, 0, screen->root, XCB_EVENT_MASK_SUBSTRUCTURE_REDIRECT |
			       XCB_EVENT_MASK_SUBSTRUCTURE_NOTIFY, (const char *)&e);
		return;
	}
	{
		uint32_t v[4];
		if (on) {
			v[0] = 0;
			v[1] = 0;
			v[2] = screen->width_in_pixels;
			v[3] = screen->height_in_pixels;
		} else {
			v[0] = 0;
			v[1] = 0;
			v[2] = windowed_geom[i][0];
			v[3] = windowed_geom[i][1];
		}
		xcb_configure_window(conn, window[i], XCB_CONFIG_WINDOW_X | XCB_CONFIG_WINDOW_Y |
				     XCB_CONFIG_WINDOW_WIDTH | XCB_CONFIG_WINDOW_HEIGHT, v);
		CTIL_N(win_note)(i, CTIL_WIN_EV_MODE, on ? asked_mode[i] : CTIL_WIN_WINDOWED, ns);
	}
}

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint32_t i = CTIL_WIN_I(w), mask, v[3];
	int32_t wx, wy;
	uint64_t ns;
	if (window[i])
		return 0;
	if (!CTIL_N(win_available)()) {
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
	{
		int32_t wa_l, wa_t, wa_r, wa_b;
		work_area_ask(0, 0, 0, 0, &wa_l, &wa_t, &wa_r, &wa_b);
		ctil_win_fit_client_in_work_area(width, height, wa_r - wa_l, wa_b - wa_t, 0, 0, &width, &height);
	}
	wx = (int32_t)(i * (width + 8));
	wy = 0;
	placed_ok[i] = 0;
	user_moved[i] = 0;
#if CTIL_WIN_N > 1 && CTIL_SCREENS > 1
	/* a multiplexer's windows where the layout puts them (window.c win_place); a window manager may move them */
	if (!(flags & CTIL_WIN_OPEN_FULLSCREEN)) {
		CTIL_N(win_place)(i, width, height, &wx, &wy);
		wx += display_x;
		wy += display_y;
		user_moved[i] = 1;
	}
#else
	(void)display_x;
	(void)display_y;
#endif
	win_x[i] = wx;
	win_y[i] = wy;
	window[i] = xcb_generate_id(conn);
	mask = XCB_CW_BACK_PIXEL | XCB_CW_EVENT_MASK;
	v[0] = screen->black_pixel;
	v[1] = XCB_EVENT_MASK_STRUCTURE_NOTIFY | XCB_EVENT_MASK_FOCUS_CHANGE | XCB_EVENT_MASK_PROPERTY_CHANGE |
	       XCB_EVENT_MASK_EXPOSURE | XCB_EVENT_MASK_KEY_PRESS | XCB_EVENT_MASK_KEY_RELEASE |
	       XCB_EVENT_MASK_BUTTON_PRESS | XCB_EVENT_MASK_BUTTON_RELEASE | XCB_EVENT_MASK_POINTER_MOTION;
	xcb_create_window(conn, XCB_COPY_FROM_PARENT, window[i], screen->root, (int16_t)wx, (int16_t)wy,
			  (uint16_t)width, (uint16_t)height,
			  0, XCB_WINDOW_CLASS_INPUT_OUTPUT, screen->root_visual, mask, v);
	windowed_geom[i][0] = width;
	windowed_geom[i][1] = height;
	if (atom[A_PROTOCOLS] && atom[A_DELETE])
		xcb_change_property(conn, XCB_PROP_MODE_REPLACE, window[i], atom[A_PROTOCOLS], XCB_ATOM_ATOM, 32, 1,
				    &atom[A_DELETE]);
	/* full screen from the start: the state said before the map, which a window manager honours [EWMH] */
	if ((flags & CTIL_WIN_OPEN_FULLSCREEN) && has_wm)
		xcb_change_property(conn, XCB_PROP_MODE_REPLACE, window[i], atom[A_STATE], XCB_ATOM_ATOM, 32, 1,
				    &atom[A_FULLSCREEN]);
#ifdef CTIL_HAVE_XCB_RANDR
	if (has_randr && !opened)
		xcb_randr_select_input(conn, screen->root, XCB_RANDR_NOTIFY_MASK_SCREEN_CHANGE);
#endif
#ifdef CTIL_HAVE_XCB_PRESENT
	if (has_present) {
		/* Present's CompleteNotify and IdleNotify on a queue of their own, polled by the pump [PRESENT] */
		uint32_t eid = xcb_generate_id(conn);
		xcb_present_select_input(conn, eid, window[i], XCB_PRESENT_EVENT_MASK_COMPLETE_NOTIFY |
					 XCB_PRESENT_EVENT_MASK_IDLE_NOTIFY);
		present_q[i] = xcb_register_for_special_xge(conn, &xcb_present_id, eid, NULL);
		last_target[i] = last_msc[i] = last_ust[i] = first_msc[i] = first_ust[i] = 0;
	}
#endif
	xcb_map_window(conn, window[i]);
	CTIL_N(win_reset)(i);
	ns = CTIL_N(win_now_ns)();
	CTIL_N(win_note)(i, CTIL_WIN_EV_RESIZE, width | height << 16, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, refresh_mhz(i), ns);
	if (flags & CTIL_WIN_OPEN_FULLSCREEN) {
		asked_mode[i] = CTIL_WIN_BORDERLESS;
		if (!has_wm)
			set_fullscreen(i, 1, ns);
	}
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] | CTIL_WIN_OPEN);
	opened++;
	xcb_flush(conn);
	return 0;
}

static void pic_free(uint32_t i, uint32_t k)
{
	struct pic *p = &pics[i][k];
	if (!p->pix)
		return;
#ifdef CTIL_HAVE_XCB_RENDER
	if (p->src)
		xcb_render_free_picture(conn, p->src);
	if (p->dst)
		xcb_render_free_picture(conn, p->dst);
	if (p->spict)
		xcb_render_free_picture(conn, p->spict);
	p->src = p->dst = p->spict = 0;
#endif
	if (p->spix)
		xcb_free_pixmap(conn, p->spix);
	p->spix = 0;
	p->busy_pixmap = 0;
	xcb_free_gc(conn, p->gc);
	xcb_free_pixmap(conn, p->pixmap);
	xcb_shm_detach(conn, p->seg);
	/* the server's last use of the segment done before it goes */
	free(xcb_get_input_focus_reply(conn, xcb_get_input_focus(conn), NULL));
	shmdt(p->pix);
	p->pix = NULL;
	p->busy = 0;
	p->w = p->h = 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	uint32_t i = CTIL_WIN_I(w), k;
	if (!window[i])
		return;
	for (k = 0; k < PICS; k++)
		pic_free(i, k);
#ifdef CTIL_HAVE_XCB_PRESENT
	if (present_q[i]) {
		xcb_unregister_for_special_event(conn, present_q[i]);
		present_q[i] = NULL;
	}
#endif
	xcb_destroy_window(conn, window[i]);
	window[i] = 0;
	placed_ok[i] = 0;
	user_moved[i] = 0;
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] & ~(uint32_t)CTIL_WIN_OPEN);
	if (--opened == 0) {
#ifdef CTIL_WINDOW_X11_XLIB
		XCloseDisplay(dpy);
		dpy = NULL;
#else
		xcb_disconnect(conn);
#endif
		conn = NULL;
		screen = NULL;
	} else {
		xcb_flush(conn);
	}
}

/* window I's _NET_WM_STATE as the window manager set it: full screen, hidden, maximised */
static void read_state(uint32_t i, uint64_t ns)
{
	xcb_get_property_reply_t *r = xcb_get_property_reply(conn,
		xcb_get_property(conn, 0, window[i], atom[A_STATE], XCB_ATOM_ATOM, 0, 32), NULL);
	int full = 0, hidden = 0, maxed = 0;
	if (r) {
		xcb_atom_t *a = xcb_get_property_value(r);
		int n = xcb_get_property_value_length(r) / 4, k;
		for (k = 0; k < n; k++) {
			full |= a[k] == atom[A_FULLSCREEN];
			hidden |= a[k] == atom[A_HIDDEN];
			maxed |= a[k] == atom[A_MAX_HORZ] || a[k] == atom[A_MAX_VERT];
		}
		free(r);
	}
	CTIL_N(win_note)(i, CTIL_WIN_EV_MODE, full ? (asked_mode[i] ? asked_mode[i] : CTIL_WIN_BORDERLESS)
						    : CTIL_WIN_WINDOWED, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_MINIMISE, hidden, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_MAXIMISE, maxed, ns);
}

static void event(xcb_generic_event_t *e, uint64_t ns)
{
	uint8_t t = e->response_type & 0x7F;
	int k;
	switch (t) {
	case XCB_CONFIGURE_NOTIFY: {
		xcb_configure_notify_event_t *c = (xcb_configure_notify_event_t *)e;
		if ((k = index_of(c->window)) >= 0) {
			uint32_t idx = (uint32_t)k;
			if (!has_wm || (e->response_type & 0x80)) {
				win_x[idx] = c->x;
				win_y[idx] = c->y;
				if (CTIL_N(win).mode[idx] == CTIL_WIN_WINDOWED &&
				    !(CTIL_N(win).flags[idx] & (CTIL_WIN_MAXIMISED | CTIL_WIN_MINIMISED))) {
					if (!placed_ok[idx]) {
						placed_x[idx] = c->x;
						placed_y[idx] = c->y;
						placed_ok[idx] = 1;
					} else if (c->x != placed_x[idx] || c->y != placed_y[idx]) {
						user_moved[idx] = 1;
					}
				}
			}
			CTIL_N(win_note)(idx, CTIL_WIN_EV_RESIZE, (uint32_t)c->width | (uint32_t)c->height << 16, ns);
		}
		break;
	}
	case XCB_CLIENT_MESSAGE: {
		xcb_client_message_event_t *c = (xcb_client_message_event_t *)e;
		if ((k = index_of(c->window)) >= 0 && c->type == atom[A_PROTOCOLS] && c->data.data32[0] == atom[A_DELETE])
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_CLOSE, 0, ns);
		break;
	}
	case XCB_FOCUS_IN:
	case XCB_FOCUS_OUT: {
		xcb_focus_in_event_t *f = (xcb_focus_in_event_t *)e;
		if ((k = index_of(f->event)) >= 0 && f->mode != XCB_NOTIFY_MODE_GRAB && f->mode != XCB_NOTIFY_MODE_UNGRAB)
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_FOCUS, t == XCB_FOCUS_IN, ns);
		break;
	}
	case XCB_PROPERTY_NOTIFY: {
		xcb_property_notify_event_t *p = (xcb_property_notify_event_t *)e;
		if ((k = index_of(p->window)) >= 0 && p->atom == atom[A_STATE])
			read_state((uint32_t)k, ns);
		break;
	}
	case XCB_UNMAP_NOTIFY:
	case XCB_MAP_NOTIFY: {
		xcb_map_notify_event_t *m = (xcb_map_notify_event_t *)e;
		if ((k = index_of(m->window)) >= 0 && !has_wm)
			CTIL_N(win_note)((uint32_t)k, CTIL_WIN_EV_MINIMISE, t == XCB_UNMAP_NOTIFY, ns);
		break;
	}
	default:
#ifdef CTIL_HAVE_XCB_RANDR
		if (has_randr && t == randr_event + XCB_RANDR_SCREEN_CHANGE_NOTIFY) {
			uint32_t i;
			display_ask();
			for (i = 0; i < CTIL_WIN_N; i++)
				if (window[i])
					CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, refresh_ask(i), ns);
		}
#endif
#ifdef CTIL_XCB_INPUT
		if (t == XCB_KEY_PRESS || t == XCB_KEY_RELEASE || t == XCB_BUTTON_PRESS || t == XCB_BUTTON_RELEASE ||
		    t == XCB_MOTION_NOTIFY || t == XCB_GE_GENERIC)
			CTIL_N(xcb_input_event)(e, ns);
#endif
		/* the device events: the input back end's, when it is built (x11_xinput, x11_core) */
		break;
	}
}

#ifdef CTIL_HAVE_XCB_PRESENT
/* window I's Present events: a show completed at a vblank (the vsync stamp; the refresh measured where RandR gives
   none), a pixmap idle (its segment free) */
static void present_event(uint32_t i, const xcb_present_generic_event_t *e, uint64_t ns)
{
	uint32_t k;
	if (e->evtype == XCB_PRESENT_EVENT_COMPLETE_NOTIFY) {
		const xcb_present_complete_notify_event_t *c = (const xcb_present_complete_notify_event_t *)e;
		if (c->kind != XCB_PRESENT_COMPLETE_KIND_PIXMAP)
			return;
		CTIL_N(win_vsync)(i, c->ust * 1000u, c->msc);
		/* the frame's table: the vblank that showed the machine's frame (a skipped show showed nothing) */
		if (i == 0 && c->mode != XCB_PRESENT_COMPLETE_MODE_SKIP)
			CTIL_N(frame_vblank)(present_seq[c->serial % PRESENT_SEQS], c->ust * 1000u, c->msc);
		if (!first_msc[i]) {
			first_msc[i] = c->msc;
			first_ust[i] = c->ust;
		} else if (!CTIL_N(win).refresh_mhz[i] || refresh_now[i]) {
			if (c->msc > first_msc[i] + 2 && c->ust > first_ust[i]) {
				uint32_t r = (uint32_t)((c->msc - first_msc[i]) * 1000000000ull / (c->ust - first_ust[i]));
				uint32_t o = refresh_now[i];
				if (!o || r > o + o / 100 || r + o / 100 < o) {
					refresh_now[i] = r;
					CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, r, ns);
				}
			}
		}
		last_msc[i] = c->msc;
		last_ust[i] = c->ust;
	} else if (e->evtype == XCB_PRESENT_EVENT_IDLE_NOTIFY) {
		const xcb_present_idle_notify_event_t *d = (const xcb_present_idle_notify_event_t *)e;
		for (k = 0; k < PICS; k++)
			if (pics[i][k].busy_pixmap == d->pixmap)
				pics[i][k].busy_pixmap = 0;
	}
}
#endif

#ifdef CTIL_HAVE_XCB_PRESENT
/* the MSC of window 0's vblank at NS (CLOCK_MONOTONIC; frame_aimed's, on the grid frame_vblank's stamps made): the
   last completion's MSC plus the periods since its UST, the period over the longest baseline (the first
   completion's to the last's) -> 0 when NS is 0 or there are not two completions yet */
static uint64_t aimed_msc(uint64_t ns)
{
	uint64_t p, at;
	if (!ns || !first_msc[0] || last_msc[0] <= first_msc[0] || last_ust[0] <= first_ust[0])
		return 0;
	p = (last_ust[0] - first_ust[0]) * 1000u / (last_msc[0] - first_msc[0]);
	at = last_ust[0] * 1000u;
	return ns > at ? last_msc[0] + (ns - at + p / 2) / p : last_msc[0];
}
#endif

/* window I's wants; the server's (or the window manager's) answers come back as events */
static void apply_wants(uint32_t i, uint64_t ns)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t m = s->want[CTIL_WIN_WANT_MODE][i], c = s->want[CTIL_WIN_WANT_CURSOR][i];
	uint32_t f = s->want[CTIL_WIN_WANT_FIT][i], p = s->want[CTIL_WIN_WANT_PRESENT][i];
	if (m <= CTIL_WIN_BORDERLESS && m != s->mode[i]) {
		if (s->mode[i] == CTIL_WIN_WINDOWED) {
			windowed_geom[i][0] = s->pixels[i] & 0xFFFF;
			windowed_geom[i][1] = s->pixels[i] >> 16;
		}
		asked_mode[i] = m;
		set_fullscreen(i, m != CTIL_WIN_WINDOWED, ns);
	}
	if (f && s->mode[i] == CTIL_WIN_WINDOWED) {
		if (!(s->flags[i] & (CTIL_WIN_MAXIMISED | CTIL_WIN_MINIMISED))) {
			/* the logical size at the scale, outer frame held to the work area, its shape kept */
			uint64_t w = ((uint64_t)(f & 0xFFFF) * s->scale_q16[i] + 32768) >> 16;
			uint64_t h = ((uint64_t)(f >> 16) * s->scale_q16[i] + 32768) >> 16;
			int32_t wa_l, wa_t, wa_r, wa_b, bl, br, bt, bb, nx, ny;
			uint32_t cw, ch, v[4];
			int32_t cur_w = (int32_t)(s->pixels[i] & 0xFFFF);
			int32_t cur_h = (int32_t)(s->pixels[i] >> 16);
			frame_extents_ask(i, &bl, &br, &bt, &bb);
			work_area_ask(win_x[i] - bl, win_y[i] - bt,
				      cur_w + bl + br, cur_h + bt + bb,
				      &wa_l, &wa_t, &wa_r, &wa_b);
			ctil_win_fit_client_in_work_area(w > 0xFFFFFFFFu ? 0xFFFFFFFFu : (uint32_t)w,
							 h > 0xFFFFFFFFu ? 0xFFFFFFFFu : (uint32_t)h,
							 wa_r - wa_l, wa_b - wa_t, bl + br, bt + bb, &cw, &ch);
			ctil_win_place_in_work_area(wa_l, wa_t, wa_r, wa_b,
						    win_x[i] - bl, win_y[i] - bt,
						    (int32_t)cw + bl + br, (int32_t)ch + bt + bb,
						    user_moved[i], &nx, &ny);
			if (nx != win_x[i] - bl || ny != win_y[i] - bt) {
				v[0] = (uint32_t)nx;
				v[1] = (uint32_t)ny;
				v[2] = cw;
				v[3] = ch;
				placed_x[i] = nx + bl;
				placed_y[i] = ny + bt;
				placed_ok[i] = 1;
				xcb_configure_window(conn, window[i],
						     XCB_CONFIG_WINDOW_X | XCB_CONFIG_WINDOW_Y |
						     XCB_CONFIG_WINDOW_WIDTH | XCB_CONFIG_WINDOW_HEIGHT, v);
			} else {
				v[0] = cw;
				v[1] = ch;
				xcb_configure_window(conn, window[i], XCB_CONFIG_WINDOW_WIDTH | XCB_CONFIG_WINDOW_HEIGHT, v);
			}
		}
		s->want[CTIL_WIN_WANT_FIT][i] = 0;
	}
	{
		uint32_t cur = c & 1 ? blank_cursor : XCB_NONE;
		xcb_change_window_attributes(conn, window[i], XCB_CW_CURSOR, &cur);
		if (c & 2)
			xcb_discard_reply(conn, xcb_grab_pointer(conn, 1, window[i], XCB_EVENT_MASK_POINTER_MOTION |
				XCB_EVENT_MASK_BUTTON_PRESS | XCB_EVENT_MASK_BUTTON_RELEASE, XCB_GRAB_MODE_ASYNC,
				XCB_GRAB_MODE_ASYNC, window[i], XCB_NONE, XCB_CURRENT_TIME).sequence);
		else
			xcb_ungrab_pointer(conn, XCB_CURRENT_TIME);
		CTIL_N(win_store32)(&s->flags[i], (s->flags[i] & ~(uint32_t)(CTIL_WIN_CURSOR_HIDDEN |
				    CTIL_WIN_CURSOR_CAPTURED)) | (c & 1 ? CTIL_WIN_CURSOR_HIDDEN : 0) |
				    (c & 2 ? CTIL_WIN_CURSOR_CAPTURED : 0));
	}
	/* a picture's present: the server's copy at once (immediate); the Vulkan presenter sets its own */
	if (p <= CTIL_WIN_IMMEDIATE)
		s->present[i] = p;
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head, i;
	xcb_generic_event_t *e;
	uint64_t ns;
	CTIL_N(win_note_injected)();
	if (!conn || !opened)
		return s->head - head;
	ns = CTIL_N(win_now_ns)();
	while ((e = xcb_poll_for_event(conn))) {
		event(e, ns);
		free(e);
	}
#ifdef CTIL_HAVE_XCB_PRESENT
	for (i = 0; i < CTIL_WIN_N; i++)
		while (present_q[i] && (e = xcb_poll_for_special_event(conn, present_q[i]))) {
			present_event(i, (const xcb_present_generic_event_t *)e, ns);
			free(e);
		}
#endif
	/* the server gone: every window closed */
	if (xcb_connection_has_error(conn)) {
		for (i = 0; i < CTIL_WIN_N; i++)
			if (window[i])
				CTIL_N(win_note)(i, CTIL_WIN_EV_CLOSE, 0, ns);
		return s->head - head;
	}
	if (s->want_serial != s->applied) {
		s->applied = s->want_serial;
		for (i = 0; i < CTIL_WIN_N; i++)
			if (window[i])
				apply_wants(i, ns);
	}
	for (i = 0; i < CTIL_WIN_N; i++)
		if (window[i] && s->title_serial[i] != s->title_applied[i]) {
			s->title_applied[i] = s->title_serial[i];
			set_title(i, s->title[i]);
		}
	xcb_flush(conn);
	return s->head - head;
}

/* picture K of window I free when the server has done its last show of it: the GetInputFocus reply, taken
   without waiting unless WAIT */
static int pic_ready(struct pic *p, int wait)
{
	void *r;
	xcb_generic_error_t *err = NULL;
#ifdef CTIL_HAVE_XCB_PRESENT
	if (p->busy_pixmap) {
		/* Present's IdleNotify: the pump takes it; WAIT polls the connection's fd for it (the server's pace) */
		uint32_t i, k;
		do {
			xcb_generic_event_t *e;
			for (i = 0; i < CTIL_WIN_N; i++)
				for (k = 0; k < PICS; k++)
					if (&pics[i][k] == p)
						while (present_q[i] && (e = xcb_poll_for_special_event(conn, present_q[i]))) {
							present_event(i, (const xcb_present_generic_event_t *)e,
								      CTIL_N(win_now_ns)());
							free(e);
						}
			if (p->busy_pixmap && wait) {
				struct pollfd q = { xcb_get_file_descriptor(conn), POLLIN, 0 };
				xcb_flush(conn);
				if (poll(&q, 1, 1000) == 0)
					p->busy_pixmap = 0;   /* never idle: reused (a torn picture, not a hang) */
			}
		} while (p->busy_pixmap && wait);
		if (p->busy_pixmap)
			return 0;
	}
#endif
	if (!p->busy)
		return 1;
	if (wait) {
		r = xcb_get_input_focus_reply(conn, (xcb_get_input_focus_cookie_t){ p->busy }, &err);
	} else if (!xcb_poll_for_reply(conn, p->busy, &r, &err)) {
		return 0;
	}
	free(r);
	free(err);
	p->busy = 0;
	return 1;
}

static int pic_make(uint32_t i, struct pic *p, uint32_t width, uint32_t height)
{
	size_t bytes = (size_t)width * height * 4;
	p->shmid = shmget(IPC_PRIVATE, bytes, IPC_CREAT | 0600);
	if (p->shmid < 0)
		return -1;
	p->pix = shmat(p->shmid, NULL, 0);
	/* removed now: gone when both sides have detached, a crash leaving nothing behind */
	shmctl(p->shmid, IPC_RMID, NULL);
	if (p->pix == (void *)-1) {
		p->pix = NULL;
		return -1;
	}
	p->seg = xcb_generate_id(conn);
	xcb_shm_attach(conn, p->seg, (uint32_t)p->shmid, 0);
	p->pixmap = xcb_generate_id(conn);
	xcb_shm_create_pixmap(conn, p->pixmap, window[i], (uint16_t)width, (uint16_t)height, 24, p->seg, 0);
	p->gc = xcb_generate_id(conn);
	xcb_create_gc(conn, p->gc, p->pixmap, 0, NULL);
#ifdef CTIL_HAVE_XCB_RENDER
	if (has_render) {
		uint32_t nearest_repeat = XCB_RENDER_REPEAT_NONE;
		p->src = xcb_generate_id(conn);
		p->dst = xcb_generate_id(conn);
		xcb_render_create_picture(conn, p->src, p->pixmap, window_format, XCB_RENDER_CP_REPEAT, &nearest_repeat);
		xcb_render_create_picture(conn, p->dst, window[i], window_format, 0, NULL);
		xcb_render_set_picture_filter(conn, p->src, 7, "nearest", 0, NULL);
	}
#endif
	p->w = width;
	p->h = height;
	p->busy = 0;
	return 0;
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w), k;
	struct pic *p;
	if (!window[i] || !has_shm || width == 0 || height == 0 || width > 0x7FFF || height > 0x7FFF)
		return NULL;
	/* the picture not in flight; both in flight, the older one's show waited for */
	k = pic_next[i];
	if (!pic_ready(&pics[i][k], 0) && pic_ready(&pics[i][k ^ 1], 0))
		k ^= 1;
	p = &pics[i][k];
	pic_ready(p, 1);
	pic_next[i] = k;
	if (p->pix && (p->w != width || p->h != height))
		pic_free(i, k);
	if (!p->pix && pic_make(i, p, width, height)) {
		fprintf(stderr, "window: no MIT-SHM segment of %ux%u\n", width, height);
		return NULL;
	}
	return p->pix;
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w), k = pic_next[i];
	uint32_t ww = CTIL_N(win).pixels[i] & 0xFFFF, wh = CTIL_N(win).pixels[i] >> 16;
	struct pic *p = &pics[i][k];
	if (!window[i] || !p->pix || p->w != width || p->h != height)
		return -1;
#ifdef CTIL_HAVE_XCB_PRESENT
	if (has_present) {
		xcb_pixmap_t shown = p->pixmap;
		uint64_t target = 0;
		uint32_t mode = CTIL_N(win).present[i];
#ifdef CTIL_HAVE_XCB_RENDER
		if (has_render && ww && wh && (ww != width || wh != height)) {
			/* scaled into a window-sized pixmap of the picture's own, which Present shows */
			xcb_render_transform_t m = {
				(xcb_render_fixed_t)(((uint64_t)width << 16) / ww), 0, 0,
				0, (xcb_render_fixed_t)(((uint64_t)height << 16) / wh), 0,
				0, 0, 1 << 16
			};
			if (p->spix && (p->sw != ww || p->sh != wh)) {
				xcb_render_free_picture(conn, p->spict);
				xcb_free_pixmap(conn, p->spix);
				p->spix = 0;
			}
			if (!p->spix) {
				p->spix = xcb_generate_id(conn);
				xcb_create_pixmap(conn, 24, p->spix, window[i], (uint16_t)ww, (uint16_t)wh);
				p->spict = xcb_generate_id(conn);
				xcb_render_create_picture(conn, p->spict, p->spix, window_format, 0, NULL);
				p->sw = ww;
				p->sh = wh;
			}
			xcb_render_set_picture_transform(conn, p->src, m);
			xcb_render_composite(conn, XCB_RENDER_PICT_OP_SRC, p->src, XCB_NONE, p->spict, 0, 0, 0, 0, 0, 0,
					     (uint16_t)ww, (uint16_t)wh);
			shown = p->spix;
		}
#endif
		if (mode == CTIL_WIN_FIFO) {
			target = last_target[i] + 1 > last_msc[i] + 1 ? last_target[i] + 1 : last_msc[i] + 1;
			/* the frame's table aims the machine's frame at a vblank (frame_aimed): that vblank's MSC, never
			   before FIFO's next */
			if (i == 0) {
				uint64_t a = aimed_msc(CTIL_N(frame_aimed)());
				if (a > target)
					target = a;
			}
			last_target[i] = target;
		}
		/* the frame this show is: its caller (screen.c) marks it shown (frame_shown) just after */
		if (i == 0)
			present_seq[(present_serial + 1) % PRESENT_SEQS] = CTIL_N(frame_next)();
		xcb_present_pixmap(conn, window[i], shown, ++present_serial, XCB_NONE, XCB_NONE, 0, 0, XCB_NONE, XCB_NONE,
				   XCB_NONE, mode == CTIL_WIN_IMMEDIATE ? XCB_PRESENT_OPTION_ASYNC : 0, target, 0, 0, 0,
				   NULL);
		p->busy_pixmap = shown;
		pic_next[i] = k ^ 1;
		xcb_flush(conn);
		return 0;
	}
#endif
#ifdef CTIL_HAVE_XCB_RENDER
	if (has_render && ww && wh && (ww != width || wh != height)) {
		/* the window's pixel (x, y) from the picture's (x * width / ww, ...): the transform maps the
		   destination to the source, 16.16 [RENDER] */
		xcb_render_transform_t m = {
			(xcb_render_fixed_t)(((uint64_t)width << 16) / ww), 0, 0,
			0, (xcb_render_fixed_t)(((uint64_t)height << 16) / wh), 0,
			0, 0, 1 << 16
		};
		xcb_render_set_picture_transform(conn, p->src, m);
		xcb_render_composite(conn, XCB_RENDER_PICT_OP_SRC, p->src, XCB_NONE, p->dst, 0, 0, 0, 0, 0, 0,
				     (uint16_t)ww, (uint16_t)wh);
	} else
#endif
		xcb_copy_area(conn, p->pixmap, window[i], p->gc, 0, 0, 0, 0, (uint16_t)width, (uint16_t)height);
	(void)ww;
	(void)wh;
	/* no Present: the frame's table (x11_xcb's scanout, Present's vblanks) gets no vblank's stamp; said once */
	if (i == 0 && !copy_said && CTIL_N(frame_driven)()) {
		copy_said = 1;
		fprintf(stderr, "window: %s: %s: the machine's frames are shown by CopyArea, with no vblank's stamp for the "
			"frame's table (its scanout is Present's): no vblank to aim at, each frame starts at the virtual "
			"clock's due time\n", CTIL_WINDOW_HOST,
#ifdef CTIL_HAVE_XCB_PRESENT
			"the X server has no Present"
#else
			"built without xcb-present (CTIL_HAVE_XCB_PRESENT)"
#endif
		);
	}
	p->busy = xcb_get_input_focus(conn).sequence;
	pic_next[i] = k ^ 1;
	xcb_flush(conn);
	return 0;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	uint32_t i = CTIL_WIN_I(w);
	switch (what) {
	case CTIL_WIN_NATIVE_XCB: return conn;
	case CTIL_WIN_NATIVE_XCB_WINDOW: return window[i] ? (void *)(uintptr_t)window[i] : NULL;
	case CTIL_WIN_NATIVE_XCB_ROOT: return screen ? (void *)(uintptr_t)screen->root : NULL;
	case CTIL_WIN_NATIVE_FD: return conn ? (void *)(intptr_t)(xcb_get_file_descriptor(conn) + 1) : NULL;
#ifdef CTIL_WINDOW_X11_XLIB
	case CTIL_WIN_NATIVE_XLIB_DISPLAY: return dpy;
#endif
	default: return NULL;
	}
}

#ifndef CTIL_WINDOW_NO_VULKAN
#ifdef CTIL_WINDOW_X11_XLIB
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	static const char *const ext[] = { VK_KHR_SURFACE_EXTENSION_NAME, VK_KHR_XLIB_SURFACE_EXTENSION_NAME };
	*count = 2;
	return ext;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	uint32_t i = CTIL_WIN_I(w);
	VkXlibSurfaceCreateInfoKHR ci;
	PFN_vkCreateXlibSurfaceKHR create =
		(PFN_vkCreateXlibSurfaceKHR)vkGetInstanceProcAddr(instance, "vkCreateXlibSurfaceKHR");
	VkResult r;
	if (!window[i] || !create)
		return -1;
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_XLIB_SURFACE_CREATE_INFO_KHR;
	ci.dpy = dpy;
	ci.window = window[i];
	r = create(instance, &ci, NULL, surface);
	if (r != VK_SUCCESS) {
		fprintf(stderr, "window: vkCreateXlibSurfaceKHR: %d\n", (int)r);
		return -1;
	}
	return 0;
}
#else
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	static const char *const ext[] = { VK_KHR_SURFACE_EXTENSION_NAME, VK_KHR_XCB_SURFACE_EXTENSION_NAME };
	*count = 2;
	return ext;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	uint32_t i = CTIL_WIN_I(w);
	VkXcbSurfaceCreateInfoKHR ci;
	PFN_vkCreateXcbSurfaceKHR create =
		(PFN_vkCreateXcbSurfaceKHR)vkGetInstanceProcAddr(instance, "vkCreateXcbSurfaceKHR");
	VkResult r;
	if (!window[i] || !create)
		return -1;
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_XCB_SURFACE_CREATE_INFO_KHR;
	ci.connection = conn;
	ci.window = window[i];
	r = create(instance, &ci, NULL, surface);
	if (r != VK_SUCCESS) {
		fprintf(stderr, "window: vkCreateXcbSurfaceKHR: %d\n", (int)r);
		return -1;
	}
	return 0;
}
#endif
#endif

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

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w;
	(void)fd;
	(void)width;
	(void)height;
	(void)stride;
	(void)fourcc;
	fprintf(stderr, "window: a dma-buf's present (DRI3 PixmapFromBuffers + Present) is not done yet\n");
	return -1;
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
	fprintf(stderr, "window: scanout buffers on X11 (DRI3 PixmapFromBuffers + Present) are not done yet\n");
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
	(void)w;
	(void)i;
	return -1;
}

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
	fprintf(stderr, "window: a GPU host's dma-bufs shown with no WSI are x11_raw's (DRI3 + Present)\n");
	return -1;
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);  /* the back end's to close, refused or not (window.h) */
	return -1;
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
	(void)w;
	(void)i;
	return 1;
}
