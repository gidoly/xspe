/* winwlraw.c - the wayland_raw and wayland_raw_iouring window back ends (XSPE_WINDOW_HOST=wayland_raw,
 * wayland_raw_iouring): the abstract window state (window.h) on a Wayland xdg_toplevel, the wire protocol spoken
 * by us (wlraw.c): no libwayland-client.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled only in a build whose window host is wayland_raw (cmake/window.cmake: CTIL_WINDOW_WAYLAND) or
 * wayland_raw_iouring (CTIL_WINDOW_WAYLAND, CTIL_WINDOW_WAYLAND_RAW_IOURING: wlraw.c drives the socket and
 * optional syncobj release eventfd on Linux io_uring via raw system calls in unix/uring.h, no liburing).
 * [WAYLAND] [XDGSHELL] [PRESTIME] [VIEWPORTER] [LINUXDMABUF] [UDMABUF] [DMABUFUAPI] [WLSYNCOBJ] [DRMSYNCOBJ]
 * [WLFIFO] [TEARING] [COMMITTIMING]
 *
 * As winxraw.c does, in issues and completions:
 *   the globals   at the first connect, two round trips (wl_display.get_registry, then wl_display.sync's done):
 *                 wl_compositor (version 4, for damage_buffer), wl_shm, xdg_wm_base, the first wl_output (its
 *                 current mode: the display's size and refresh), and where the compositor has them
 *                 wp_presentation (the vsync stamps) and wp_viewporter (a picture scaled to the window); the globals
 *                 of the ways the build may take (below), and zwp_linux_dmabuf_v1's default feedback (its format
 *                 table, its main device, its tranches)
 *   the pump      wl_read until the socket has nothing (never a wait), each event noted in place:
 *                 xdg_toplevel.configure RESIZE (a size of 0 the client's: the size kept), its states MODE
 *                 (fullscreen) and FOCUS (activated), then xdg_surface.configure acknowledged; xdg_toplevel.close
 *                 CLOSE; xdg_wm_base.ping answered (a pong, or the compositor says the client hangs);
 *                 wl_buffer.release a buffer free; wp_presentation_feedback.presented the vsync stamp (UST, MSC);
 *                 then the wants applied and one wl_flush
 *   a picture     three slots a window in one memfd, made at the window's open with the display's size (3840 x 2160
 *                 when the output gives none: a larger picture is refused, said), XRGB8888 (B G R X in memory:
 *                 CTIL_WIN_PIC_BGRX); a size change makes only wl_buffer objects again, no memory. Shown by attach,
 *                 damage_buffer and commit, with a presentation feedback; scaled to the window by its wp_viewport
 *                 when the sizes differ. A slot the compositor holds is not written: when it holds all three the
 *                 picture is dropped, counted (never a wait)
 *   the fd        win_native(CTIL_WIN_NATIVE_FD): the connection's fd + 1, for the frame loop's multiplexed wait
 * The round trips: the globals, a window's first configure at its open (an xdg_surface takes no buffer before it,
 * [XDGSHELL] xdg_surface) and, with it, the dma-buf probe of the window's memory. None in a frame.
 *
 * The ways (src/hostisa/window/wayland_raw.lisp's :choices): each a constant of the build, the solver's choice from
 * the facts tools/wlprobe found (the window build model native), or 0: the run's, from the facts of the connect
 * (dynamic), the cheapest first. A way the build did not choose is not compiled. A native build on a compositor
 * without the facts it baked refuses the connect, said with the way out.
 *   picture  DMABUF  the window's memfd as a dma-buf (a udmabuf of it, [UDMABUF]), each slot a wl_buffer of
 *                    zwp_linux_dmabuf_v1 (XR24, LINEAR): the compositor samples our pages, no copy. CPU writes
 *                    bracketed by DMA_BUF_IOCTL_SYNC. The compositor's pitch rule is probed at the open (a buffer of
 *                    rows of 260 bytes, and one of 256, by create: created or failed); a width it refuses is shown
 *                    by wl_shm, counted and said
 *            SHM     wl_shm buffers of the same memfd: the compositor uploads each picture (one copy). The floor
 *   latch    a GPU host's dma-buf (win_dmabuf_*) shown once its fence signals, never waited for by us:
 *            SYNCOBJ an acquire point of a linux-drm-syncobj timeline of ours (the fence's sync file imported, then
 *                    transferred to the point; with no fence the point signalled now), the release a point too:
 *                    win_dmabuf_idle reads the timeline (SYNCOBJ_QUERY), no wait. The timeline is made on the
 *                    compositor's main device's render node, at the open
 *            IMPORT  the fence put into the dma-buf's reservation (DMA_BUF_IOCTL_IMPORT_SYNC_FILE): the
 *                    compositor's implicit sync waits for it; the release is wl_buffer.release
 *            NONE    a show with a fence is refused (the floor: a wait of ours is not a way)
 *   fifo     BARRIER FIFO by wp_fifo_v1: each commit waits for the barrier the one before it set. MAILBOX: FIFO
 *                    asked is shown as mailbox, said
 *   tearing  HINT    IMMEDIATE by wp_tearing_control_v1's hint async (vsync otherwise). VSYNC: mailbox, said
 *   timing   TIMER   each commit's target time by wp_commit_timer_v1: the vblank the frame aims at (frame_aimed,
 *                    the frame table's), so the compositor holds a frame made early until its vblank. NONE: as
 *                    soon as possible
 *   release  EVENTFD with the syncobj latch, each release point signals an eventfd of ours (DRM_IOCTL_SYNCOBJ_EVENTFD,
 *                    [DRMSYNCOBJ]). The eventfd and the connection are in one epoll fd, which win_native gives the frame
 *                    loop: a release wakes the loop's one wait, the pump drains the eventfd and asks the timeline
 *                    once, and win_dmabuf_idle reads a flag (no syscall)
 *            QUERY   win_dmabuf_idle asks the timeline (SYNCOBJ_QUERY) at each call: a release is seen only when
 *                    asked (the floor; with the import latch, wl_buffer.release on the connection)
 *
 * The multiplexer (CTIL_WIN_N > 1, docs/window.md "Several screens"): each window is a toplevel of its own on the one
 * connection, with its own surface, pictures, viewport, configure and presentation stamps; the pump, the feedback
 * ring and the globals are shared. A client cannot place a toplevel ([XDGSHELL]): the compositor places them, and
 * win_place is not used. The direct paths are a one-window build's (WL_DIRECT): a multiplexer's windows have wl_shm
 * pictures only, said. A one-window build pays nothing for the multiplexer: every loop over the windows is of the
 * constant 1.
 *
 * Refused, each said once (docs/window.md, "wayland_raw"):
 *   scanout  win_scanout_show must give the release fence of the buffer before it, which the compositor has not
 *            given yet at the show: the GPU host's dma-bufs go through win_dmabuf_* (an idle query, no fence)
 *   Vulkan   no WSI: VK_KHR_wayland_surface wants libwayland-client's wl_display
 *   the cursor  without CTIL_WLRAW_INPUT, no wl_seat is bound (no cursor to hide or capture); with
 *               CTIL_WLRAW_INPUT, wl_seat / wl_keyboard / wl_pointer bind on the wire socket and cursor hide
 *               uses wl_pointer.set_cursor(NULL) while capture stays refused (no pointer-constraints)
 *   the scale   the buffer scale is 1: a compositor that scales the window scales the picture too
 *
 * Nothing of the compositor's own is changed: no global is bound that changes another client (no layer shell, no
 * output management, no screen capture); the window is a toplevel as any client's. The render node opened for the
 * syncobj timeline is used for syncobjs only: no context, no submission, no mode setting.
 */
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE 1
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <sys/mman.h>
#if defined(__linux__)
#include <dirent.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/sysmacros.h>
#ifndef CTIL_WINDOW_WAYLAND_RAW_IOURING
#include <sys/epoll.h>
#endif
#include <sys/eventfd.h>
#include <linux/dma-buf.h>
#include <linux/udmabuf.h>
#include <drm/drm.h>
#define WL_LINUX 1
#else
#define WL_LINUX 0
#endif

#include "wlraw.c"
#include "window.h"
#include "hostframe.h"
#ifdef CTIL_HOSTISA_TABLE
#include CTIL_HOSTISA_TABLE
#endif

#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
#define WLRAW_NAME "wayland_raw_iouring"
#else
#define WLRAW_NAME "wayland_raw"
#endif

/* ---- the ways (wayland_raw.lisp's :choices): the table's constants, or every way the run's (0) ---- */

#ifndef HC_WAYLAND_RAW_PICTURE_DMABUF
#define HC_WAYLAND_RAW_PICTURE_DMABUF 1
#define HC_WAYLAND_RAW_PICTURE_SHM 2
#define HC_WAYLAND_RAW_LATCH_SYNCOBJ 1
#define HC_WAYLAND_RAW_LATCH_IMPORT 2
#define HC_WAYLAND_RAW_LATCH_NONE 3
#define HC_WAYLAND_RAW_FIFO_BARRIER 1
#define HC_WAYLAND_RAW_FIFO_MAILBOX 2
#define HC_WAYLAND_RAW_TEARING_HINT 1
#define HC_WAYLAND_RAW_TEARING_VSYNC 2
#define HC_WAYLAND_RAW_TIMING_TIMER 1
#define HC_WAYLAND_RAW_TIMING_NONE 2
#define HC_WAYLAND_RAW_RELEASE_EVENTFD 1
#define HC_WAYLAND_RAW_RELEASE_QUERY 2
#define HC_WAYLAND_RAW_GUEST_DMABUF 1
#define HC_WAYLAND_RAW_GUEST_COPY 2
#endif
#ifndef HOSTISA_WAYLAND_RAW_PICTURE
#define HOSTISA_WAYLAND_RAW_PICTURE 0
#endif
#ifndef HOSTISA_WAYLAND_RAW_LATCH
#define HOSTISA_WAYLAND_RAW_LATCH 0
#endif
#ifndef HOSTISA_WAYLAND_RAW_FIFO
#define HOSTISA_WAYLAND_RAW_FIFO 0
#endif
#ifndef HOSTISA_WAYLAND_RAW_TEARING
#define HOSTISA_WAYLAND_RAW_TEARING 0
#endif
#ifndef HOSTISA_WAYLAND_RAW_TIMING
#define HOSTISA_WAYLAND_RAW_TIMING 0
#endif
#ifndef HOSTISA_WAYLAND_RAW_RELEASE
#define HOSTISA_WAYLAND_RAW_RELEASE 0
#endif
#ifndef HOSTISA_WAYLAND_RAW_GUEST
#define HOSTISA_WAYLAND_RAW_GUEST 0
#endif

/* The direct paths (a dma-buf of the window's memory, a GPU's dma-buf, scanout): a build of one window only (a
 * constant of the build). A multiplexer's windows (CTIL_WIN_N > 1) show through wl_shm pictures, and the build has
 * none of it. */
#define WL_DIRECT (CTIL_WIN_N == 1)
/* way ALT of CHOICE compiled: the build chose it, or the run chooses */
#define WL_CAN(choice, alt) (HOSTISA_WAYLAND_RAW_##choice == 0 || HOSTISA_WAYLAND_RAW_##choice == HC_WAYLAND_RAW_##choice##_##alt)
#define WL_DMA_PIC (WL_LINUX && WL_DIRECT && WL_CAN(PICTURE, DMABUF))
#define WL_GPU (WL_LINUX && WL_DIRECT)
#define WL_SYNCOBJ (WL_GPU && WL_CAN(LATCH, SYNCOBJ))
#define WL_IMPORT (WL_GPU && WL_CAN(LATCH, IMPORT))
#define WL_FIFO WL_CAN(FIFO, BARRIER)
#define WL_TEARING WL_CAN(TEARING, HINT)
#define WL_TIMING WL_CAN(TIMING, TIMER)
#define WL_EVENTFD (WL_SYNCOBJ && WL_CAN(RELEASE, EVENTFD))

/* the run's ways (the build's constant, or chosen at the connect) */
static uint32_t way_picture, way_latch, way_fifo, way_tearing, way_timing, way_release, way_guest;

#define DRM_XR24 0x34325258u        /* DRM_FORMAT_XRGB8888 [DRMFOURCC]: the same bytes as wl_shm's XRGB8888 */
#ifndef F_ADD_SEALS
#define F_ADD_SEALS 1033            /* F_LINUX_SPECIFIC_BASE + 9 [LNXFCNTL] */
#define F_SEAL_SHRINK 0x0002
#endif

/* the globals bound (0: not there) */
static uint32_t g_compositor, g_shm, g_wm, g_output, g_presentation, g_viewporter, g_registry;
static uint32_t g_dmabuf, g_tearing, g_fifo, g_timing, g_syncobj;
#ifdef CTIL_WLRAW_INPUT
static uint32_t g_seat, g_seat_ver, g_keyboard, g_pointer, ptr_enter_serial;
void CTIL_N(wlraw_input_kb_enter)(uint32_t w, const uint32_t *keys, uint32_t nkeys, uint64_t ns);
void CTIL_N(wlraw_input_kb_leave)(uint64_t ns);
void CTIL_N(wlraw_input_key)(uint32_t evcode, int down, uint64_t ns);
void CTIL_N(wlraw_input_ptr_enter)(uint32_t w, int32_t x, int32_t y, uint64_t ns);
void CTIL_N(wlraw_input_ptr_leave)(uint64_t ns);
void CTIL_N(wlraw_input_ptr_motion)(int32_t x, int32_t y, uint64_t ns);
void CTIL_N(wlraw_input_ptr_button)(uint32_t button, int down, uint64_t ns);
#endif
static uint32_t output_refresh;       /* the output's current refresh, mHz (0 unknown) */
static uint32_t output_w, output_h;   /* the output's current mode in physical pixels (0 unknown) */
static uint32_t output_scale = 1;     /* the output's integer scale factor (wl_output.scale) */

static void output_display_update(void)
{
	uint32_t q16 = CTIL_N(win).scale_q16[0];
	if ((!q16 || q16 == 65536) && output_scale > 1)
		q16 = output_scale << 16;
	CTIL_N(win).display = output_w && output_h ? CTIL_N(win_logical_of)(output_w | output_h << 16, q16) : 0;
}
static uint32_t clock_monotonic = 1;  /* wp_presentation.clock_id is CLOCK_MONOTONIC: its stamps are ours */
static uint32_t sync_cb, sync_done;   /* the round trip's wl_callback */
static int connected, opened, failed;
static uint32_t said;                 /* the refusals said once, a bit each */
enum { SAID_FIFO = 1, SAID_CURSOR = 2, SAID_SCALE = 4, SAID_DMABUF = 8, SAID_BUSY = 16, SAID_PITCH = 32,
       SAID_BIG = 64, SAID_TEAR = 128, SAID_HELD = 256, SAID_LATCH = 512, SAID_FMT = 1024, SAID_REFUSED = 2048 };

/* the dma-buf feedback (zwp_linux_dmabuf_feedback_v1, the default's): its format table mapped (16 bytes an entry:
   format, pad, modifier [LINUXDMABUF]), the entries a tranche gives, the main device; XR24 LINEAR in a tranche */
static uint32_t fbk_obj, fbk_done;
static const uint8_t *ftab;
static size_t ftab_bytes;
static uint8_t ftab_ok[8192];         /* a bit an entry: in a tranche (the first 65536 entries) */
static uint64_t main_dev;
static uint32_t tr_xr24, tr_flags, has_xr24, scanout_xr24;
/* the main device's render node, for the syncobj timeline; a binary syncobj to import a sync file into */
static int rfd = -1;
#if WL_SYNCOBJ
static uint32_t tmp_sync;
#endif
/* the release's eventfd (the kernel has DRM_IOCTL_SYNCOBJ_EVENTFD: ev_ok), and the epoll fd of it and the connection
   that the frame loop waits on (-1 none; wayland_raw_iouring watches ev_fd directly on WL.ring via IORING_OP_READ) */
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
static int ev_fd = -1, ev_ok;
#else
static int ev_fd = -1, ep_fd = -1, ev_ok;
#endif

/* a window */
static uint32_t surface[CTIL_WIN_N], xsurface[CTIL_WIN_N], toplevel[CTIL_WIN_N], viewport[CTIL_WIN_N];
static uint32_t configured[CTIL_WIN_N];          /* its first configure acknowledged */
static uint32_t pending_serial[CTIL_WIN_N];      /* an xdg_surface.configure to acknowledge (0 none) */
static uint32_t conf_w[CTIL_WIN_N], conf_h[CTIL_WIN_N], conf_states[CTIL_WIN_N];   /* the last toplevel configure */
static uint32_t cur_w[CTIL_WIN_N], cur_h[CTIL_WIN_N];                              /* the window's size */
static uint32_t windowed_w[CTIL_WIN_N], windowed_h[CTIL_WIN_N];
static uint32_t asked_mode[CTIL_WIN_N];
static uint32_t tear_obj[CTIL_WIN_N], fifo_obj[CTIL_WIN_N], timer_obj[CTIL_WIN_N];

/* the window's pictures: one memfd of PICS slots, made at the open; its udmabuf (-1 none); the wl_shm pool made
   the first time a slot is shown by wl_shm */
enum { PICS = 3, GBUFS = 8, FEEDBACKS = 8, PROBES = 2 };   /* GBUFS: a GPU's buffers, or a machine's display buffers */
struct slot {
	uint32_t buffer, params;          /* its wl_buffer (0 none), the params it was made from (0: wl_shm's) */
	uint32_t w, h, dma;
	uint32_t busy;                    /* attached and committed, until its wl_buffer.release */
};
static uint8_t *pic_mem[CTIL_WIN_N];
static size_t slot_bytes[CTIL_WIN_N];
static uint32_t cap_w[CTIL_WIN_N], cap_h[CTIL_WIN_N];
static int pic_fd[CTIL_WIN_N] = { -1 }, pic_dma[CTIL_WIN_N] = { -1 };
static uint32_t pic_pool[CTIL_WIN_N];
static struct slot slots[CTIL_WIN_N][PICS];
static uint32_t pic_next[CTIL_WIN_N];
static uint32_t pitch_any[CTIL_WIN_N];           /* the compositor takes rows of any multiple of 4 bytes */
static uint32_t dma_bad[CTIL_WIN_N];             /* the compositor refused this window's dma-buf: wl_shm */
/* the open's probe: the params of its two buffers, and their answer (1 created, 2 failed) */
static uint32_t probe_params[PROBES], probe_got[PROBES], probe_buf[PROBES];

/* a GPU host's dma-bufs (win_dmabuf_*): buffer I of window W */
struct gbuf {
	uint32_t buffer, params, w, h, busy, synced, bad;
	uint32_t ev;                      /* its release point signals the eventfd */
	int fd;                           /* our dup, for DMA_BUF_IOCTL_IMPORT_SYNC_FILE */
	uint64_t rel;                     /* the release point (synced) */
};
static struct gbuf gbufs[CTIL_WIN_N][GBUFS];
/* the window's syncobj timeline: its handle on the render node, its protocol objects, the next point */
static uint32_t tl_handle[CTIL_WIN_N], tl_obj[CTIL_WIN_N], sync_surf[CTIL_WIN_N];
#if WL_SYNCOBJ
static uint64_t tl_next[CTIL_WIN_N];
#endif

/* the presentation feedbacks in flight: their object, their window (one ring of all windows) */
static uint32_t fb_id[FEEDBACKS], fb_win[FEEDBACKS], fb_next;

/* what was done, said at the disconnect */
static uint64_t n_dma, n_shm, n_dropped, n_gpu, n_gpu_refused, n_timed, n_big, n_ev_wakes;

uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

/* ---- the events ---- */

static int win_of_toplevel(uint32_t id, uint32_t *i)
{
	uint32_t k;
	for (k = 0; k < CTIL_WIN_N; k++)
		if (id && (toplevel[k] == id || xsurface[k] == id)) {
			*i = k;
			return 1;
		}
	return 0;
}

#ifdef CTIL_WLRAW_INPUT
static int win_of_surface(uint32_t id, uint32_t *i)
{
	uint32_t k;
	for (k = 0; k < CTIL_WIN_N; k++)
		if (id && surface[k] == id) {
			*i = k;
			return 1;
		}
	return 0;
}
#endif

static void toplevel_configured(uint32_t i, uint64_t ns)
{
	uint32_t mode = conf_states[i] & 1u << XDG_TOPLEVEL_STATE_FULLSCREEN ? (asked_mode[i] ? asked_mode[i]
											   : CTIL_WIN_BORDERLESS)
										  : CTIL_WIN_WINDOWED;
	/* a size of 0 is the client's to choose: the one it has */
	if (conf_w[i] && conf_h[i] && (conf_w[i] != cur_w[i] || conf_h[i] != cur_h[i])) {
		cur_w[i] = conf_w[i];
		cur_h[i] = conf_h[i];
	}
	CTIL_N(win_note)(i, CTIL_WIN_EV_RESIZE, cur_w[i] | cur_h[i] << 16, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_MODE, mode, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_FOCUS, conf_states[i] & 1u << XDG_TOPLEVEL_STATE_ACTIVATED ? 1 : 0, ns);
}

/* the format table's entry K: its format and modifier */
static void ftab_entry(size_t k, uint32_t *fmt, uint64_t *mod)
{
	memcpy(fmt, ftab + 16 * k, 4);
	memcpy(mod, ftab + 16 * k + 8, 8);
}

static void on_feedback(uint32_t op, const uint32_t *p, uint32_t words)
{
	switch (op) {
	case ZWP_LINUX_DMABUF_FEEDBACK_V1_FORMAT_TABLE: {
		/* the table's fd (taken in order) and its size */
		int fd = wl_take_fd();
		if (fd < 0 || words < 1)
			break;
		if (ftab)
			munmap((void *)ftab, ftab_bytes);
		ftab = NULL;
		ftab_bytes = 0;
		if (p[0]) {
			void *m = mmap(NULL, p[0], PROT_READ, MAP_PRIVATE, fd, 0);
			if (m != MAP_FAILED) {
				ftab = m;
				ftab_bytes = p[0];
			}
		}
		close(fd);
		memset(ftab_ok, 0, sizeof ftab_ok);
		break;
	}
	case ZWP_LINUX_DMABUF_FEEDBACK_V1_MAIN_DEVICE:
		/* an array: one dev_t */
		if (words >= 3 && p[0] >= sizeof(uint64_t))
			memcpy(&main_dev, p + 1, sizeof main_dev);
		break;
	case ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_FORMATS: {
		/* an array of u16 indices into the table */
		uint32_t n = words >= 1 ? p[0] / 2 : 0, k;
		const uint8_t *b = (const uint8_t *)(p + 1);
		if (words < 1 + (p[0] + 3) / 4)
			break;
		for (k = 0; k < n; k++) {
			uint16_t x;
			uint32_t fmt;
			uint64_t mod;
			memcpy(&x, b + 2 * k, 2);
			if (!ftab || (size_t)x * 16 + 16 > ftab_bytes)
				continue;
			ftab_ok[x >> 3] |= (uint8_t)(1u << (x & 7));
			ftab_entry(x, &fmt, &mod);
			if (fmt == DRM_XR24 && mod == 0)
				tr_xr24 = 1;
		}
		break;
	}
	case ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_FLAGS:
		if (words >= 1)
			tr_flags = p[0];
		break;
	case ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_DONE:
		if (tr_xr24) {
			has_xr24 = 1;
			if (tr_flags & ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_FLAGS_SCANOUT)
				scanout_xr24 = 1;
		}
		tr_xr24 = tr_flags = 0;
		break;
	case ZWP_LINUX_DMABUF_FEEDBACK_V1_DONE:
		fbk_done = 1;
		wl_req(fbk_obj, ZWP_LINUX_DMABUF_FEEDBACK_V1_DESTROY, 0);
		fbk_obj = 0;
		break;
	default:
		break;
	}
}

/* a params object's answer: an open's probe, or a slot's or a GPU buffer's create_immed refused */
static int on_params(uint32_t id, uint32_t op, const uint32_t *p, uint32_t words)
{
	uint32_t i, k;
	for (k = 0; k < PROBES; k++)
		if (probe_params[k] && probe_params[k] == id) {
			if (op == ZWP_LINUX_BUFFER_PARAMS_V1_CREATED && words >= 1) {
				probe_got[k] = 1;
				probe_buf[k] = p[0];
			} else if (op == ZWP_LINUX_BUFFER_PARAMS_V1_FAILED) {
				probe_got[k] = 2;
			}
			return 1;
		}
	if (op != ZWP_LINUX_BUFFER_PARAMS_V1_FAILED)
		return 0;
	for (i = 0; i < CTIL_WIN_N; i++)
		for (k = 0; k < GBUFS; k++) {
			if (k < PICS && slots[i][k].params && slots[i][k].params == id) {
				if (!(said & SAID_REFUSED)) {
					said |= SAID_REFUSED;
					fprintf(stderr, "window: the compositor refused the window's dma-buf (%ux%u): wl_shm "
						"from now on\n", slots[i][k].w, slots[i][k].h);
				}
				dma_bad[i] = 1;
				/* the buffer is not one: destroyed, made again by wl_shm at the slot's next picture */
				wl_req(slots[i][k].buffer, WL_BUFFER_DESTROY, 0);
				slots[i][k].buffer = slots[i][k].params = 0;
				slots[i][k].busy = 0;
				return 1;
			}
			if (gbufs[i][k].params && gbufs[i][k].params == id) {
				fprintf(stderr, "window: the compositor refused the GPU's dma-buf %u (%ux%u)\n", k,
					gbufs[i][k].w, gbufs[i][k].h);
				gbufs[i][k].bad = 1;
				return 1;
			}
		}
	return 0;
}

#ifdef CTIL_WINDOW_WAYLAND_LEASE
/* wayland_lease (winlease.c): the `display' way, a connector leased */
#define WL_LEASE 1
#include "../common/setting.h" /* --wl-lease: the platform's store */
#include "wllease.c"
#else
#define WL_LEASE 0
#endif

static void wl_on_event(uint32_t id, uint32_t op, const uint32_t *p, uint32_t len)
{
	uint32_t words = len / 4, i, k;
	uint64_t ns = CTIL_N(win_now_ns)();
#if WL_LEASE
	if (wle_event(id, op, p, words))
		return;
#endif
	if (id == 1) {
		if (op == WL_DISPLAY_ERROR && words >= 3) {
			fprintf(stderr, "window: the compositor refused object %u: error %u: %s\n", p[0], p[1],
				wl_get_str(p + 2, words - 2));
			failed = 1;
		}
		return;                                 /* delete_id: no id is used again (wl_next_id) */
	}
	if (id == g_registry && op == WL_REGISTRY_GLOBAL && words >= 3) {
		const char *name = wl_get_str(p + 1, words - 1);
		uint32_t ver = p[words - 1], want = 0, *slot = NULL;
		uint32_t *q;
#if WL_LEASE
		wle_global(p, name);
#endif
		if (!strcmp(name, "wl_compositor") && ver >= 4) {
			slot = &g_compositor;
			want = 4;
		} else if (!strcmp(name, "wl_shm")) {
			slot = &g_shm;
			want = 1;
		} else if (!strcmp(name, "xdg_wm_base")) {
			slot = &g_wm;
			want = 1;
		} else if (!strcmp(name, "wl_output") && ver >= 2 && !g_output) {
			slot = &g_output;
			want = 2;
#ifdef CTIL_WLRAW_INPUT
		} else if (!strcmp(name, "wl_seat") && !g_seat) {
			slot = &g_seat;
			want = ver >= 5 ? 5 : ver;
			g_seat_ver = want;
#endif
		} else if (!strcmp(name, "wp_presentation")) {
			slot = &g_presentation;
			want = 1;
		} else if (!strcmp(name, "wp_viewporter")) {
			slot = &g_viewporter;
			want = 1;
		} else if (WL_GPU && !strcmp(name, "zwp_linux_dmabuf_v1") && ver >= 4) {
			slot = &g_dmabuf;           /* version 4: the feedback */
			want = 4;
		} else if (WL_TEARING && !strcmp(name, "wp_tearing_control_manager_v1")) {
			slot = &g_tearing;
			want = 1;
		} else if (WL_FIFO && !strcmp(name, "wp_fifo_manager_v1")) {
			slot = &g_fifo;
			want = 1;
		} else if (WL_TIMING && !strcmp(name, "wp_commit_timing_manager_v1")) {
			slot = &g_timing;
			want = 1;
		} else if (WL_SYNCOBJ && !strcmp(name, "wp_linux_drm_syncobj_manager_v1")) {
			slot = &g_syncobj;
			want = 1;
		}
		if (!slot || *slot)
			return;
		*slot = wl_next_id();
		/* bind: name, then the new_id of an interface the request does not name: its name, version, id */
		q = wl_req(g_registry, WL_REGISTRY_BIND, 1 + wl_str_words(name) + 2);
		q[0] = p[0];
		q = wl_put_str(q + 1, name);
		q[0] = want;
		q[1] = *slot;
		if (slot == &g_dmabuf) {
			/* its default feedback, answered with the binds' events */
			fbk_obj = wl_next_id();
			wl_req(g_dmabuf, ZWP_LINUX_DMABUF_V1_GET_DEFAULT_FEEDBACK, 1)[0] = fbk_obj;
		}
		return;
	}
	if (id == sync_cb && op == WL_CALLBACK_DONE) {
		sync_done = 1;
		return;
	}
	if (id == g_wm && op == XDG_WM_BASE_PING && words >= 1) {
		wl_req(g_wm, XDG_WM_BASE_PONG, 1)[0] = p[0];
		return;
	}
	if (id == g_output && op == WL_OUTPUT_MODE && words >= 4 && (p[0] & WL_OUTPUT_MODE_CURRENT)) {
		/* the display's size (its mode, in logical coordinates) and refresh, mHz */
		output_w = p[1] & 0xFFFF;
		output_h = p[2] & 0xFFFF;
		output_display_update();
		output_refresh = p[3];
		for (i = 0; i < CTIL_WIN_N; i++)
			if (configured[i])
				CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, p[3], ns);
		return;
	}
	if (id == g_output && op == WL_OUTPUT_SCALE && words >= 1) {
		output_scale = p[0] > 0 && p[0] <= 16 ? p[0] : 1;
		output_display_update();
		return;
	}
	if (id == g_presentation && op == WP_PRESENTATION_CLOCK_ID && words >= 1) {
		clock_monotonic = p[0] == CLOCK_MONOTONIC;
		return;
	}
#ifdef CTIL_WLRAW_INPUT
	if (g_seat && id == g_seat) {
		if (op == WL_SEAT_CAPABILITIES && words >= 1) {
			uint32_t caps = p[0];
			if ((caps & WL_SEAT_CAPABILITY_KEYBOARD) && !g_keyboard) {
				g_keyboard = wl_next_id();
				wl_req(g_seat, WL_SEAT_GET_KEYBOARD, 1)[0] = g_keyboard;
			} else if (!(caps & WL_SEAT_CAPABILITY_KEYBOARD) && g_keyboard) {
				if (g_seat_ver >= 3)
					wl_req(g_keyboard, WL_KEYBOARD_RELEASE, 0);
				g_keyboard = 0;
				CTIL_N(wlraw_input_kb_leave)(ns);
			}
			if ((caps & WL_SEAT_CAPABILITY_POINTER) && !g_pointer) {
				g_pointer = wl_next_id();
				wl_req(g_seat, WL_SEAT_GET_POINTER, 1)[0] = g_pointer;
			} else if (!(caps & WL_SEAT_CAPABILITY_POINTER) && g_pointer) {
				if (g_seat_ver >= 3)
					wl_req(g_pointer, WL_POINTER_RELEASE, 0);
				g_pointer = 0;
				ptr_enter_serial = 0;
				CTIL_N(wlraw_input_ptr_leave)(ns);
			}
		}
		return;
	}
	if (g_keyboard && id == g_keyboard) {
		if (op == WL_KEYBOARD_KEYMAP) {
			/* Take and close the keymap fd so the SCM_RIGHTS queue stays aligned; keycodes use hidevdev.h. */
			int kfd = wl_take_fd();
			if (kfd >= 0)
				close(kfd);
		} else if (op == WL_KEYBOARD_ENTER && words >= 3) {
			uint32_t nkeys = p[2] / 4;
			if (nkeys > words - 3)
				nkeys = words - 3;
			if (win_of_surface(p[1], &i))
				CTIL_N(wlraw_input_kb_enter)(i, p + 3, nkeys, ns);
		} else if (op == WL_KEYBOARD_LEAVE) {
			CTIL_N(wlraw_input_kb_leave)(ns);
		} else if (op == WL_KEYBOARD_KEY && words >= 4) {
			if (p[3] != WL_KEYBOARD_KEY_STATE_REPEATED)
				CTIL_N(wlraw_input_key)(p[2], p[3] == WL_KEYBOARD_KEY_STATE_PRESSED, ns);
		}
		return;
	}
	if (g_pointer && id == g_pointer) {
		if (op == WL_POINTER_ENTER && words >= 4) {
			ptr_enter_serial = p[0];
			if (win_of_surface(p[1], &i)) {
				CTIL_N(wlraw_input_ptr_enter)(i, (int32_t)p[2] / 256, (int32_t)p[3] / 256, ns);
				if (CTIL_N(win).want[CTIL_WIN_WANT_CURSOR][i] == 1) {
					uint32_t *q = wl_req(g_pointer, WL_POINTER_SET_CURSOR, 4);
					q[0] = ptr_enter_serial;
					q[1] = 0;
					q[2] = 0;
					q[3] = 0;
					CTIL_N(win_store32)(&CTIL_N(win).flags[i],
							    CTIL_N(win).flags[i] | CTIL_WIN_CURSOR_HIDDEN);
				}
			}
		} else if (op == WL_POINTER_LEAVE) {
			ptr_enter_serial = 0;
			CTIL_N(wlraw_input_ptr_leave)(ns);
		} else if (op == WL_POINTER_MOTION && words >= 3) {
			CTIL_N(wlraw_input_ptr_motion)((int32_t)p[1] / 256, (int32_t)p[2] / 256, ns);
		} else if (op == WL_POINTER_BUTTON && words >= 4) {
			CTIL_N(wlraw_input_ptr_button)(p[2], p[3] == WL_POINTER_BUTTON_STATE_PRESSED, ns);
		}
		return;
	}
#endif
	if (fbk_obj && id == fbk_obj) {
		on_feedback(op, p, words);
		return;
	}
	if (on_params(id, op, p, words))
		return;
	for (k = 0; k < FEEDBACKS; k++)
		if (fb_id[k] == id) {
			/* presented: tv_sec_hi, tv_sec_lo, tv_nsec, refresh, seq_hi, seq_lo, flags; the object is gone after
			   either event [PRESTIME] */
			if (op == WP_PRESENTATION_FEEDBACK_PRESENTED && words >= 7 && clock_monotonic)
				CTIL_N(win_vsync)(fb_win[k], ((uint64_t)p[0] << 32 | p[1]) * 1000000000u + p[2],
						  (uint64_t)p[4] << 32 | p[5]);
			if (op != 0)
				fb_id[k] = 0;                   /* sync_output (0) comes before the last */
			return;
		}
	if (op == WL_BUFFER_RELEASE)
		for (i = 0; i < CTIL_WIN_N; i++)
			for (k = 0; k < GBUFS; k++) {
				if (k < PICS && slots[i][k].buffer == id) {
					slots[i][k].busy = 0;
					return;
				}
				if (gbufs[i][k].buffer == id) {
					gbufs[i][k].busy = 0;
					return;
				}
			}
	if (!win_of_toplevel(id, &i))
		return;
	if (id == toplevel[i] && op == XDG_TOPLEVEL_CONFIGURE && words >= 3) {
		uint32_t n = p[2] / 4, s;
		conf_w[i] = p[0];
		conf_h[i] = p[1];
		conf_states[i] = 0;
		for (s = 0; s < n && 3 + s < words; s++)
			if (p[3 + s] < 32)
				conf_states[i] |= 1u << p[3 + s];
	} else if (id == toplevel[i] && op == XDG_TOPLEVEL_CLOSE) {
		CTIL_N(win_note)(i, CTIL_WIN_EV_CLOSE, 0, ns);
	} else if (id == xsurface[i] && op == XDG_SURFACE_CONFIGURE && words >= 1) {
		/* the configure's end: its toplevel state applied, then acknowledged (with the next commit) */
		pending_serial[i] = p[0] ? p[0] : 1;
		if (configured[i])
			toplevel_configured(i, ns);
	}
}

/* ---- the connection ---- */

/* one round trip: a wl_display.sync, and the events until its done -> 0, or -1 */
static int round_trip(void)
{
	uint64_t until = CTIL_N(win_now_ns)() + 1000000000u;
	sync_cb = wl_next_id();
	sync_done = 0;
	wl_req(1, WL_DISPLAY_SYNC, 1)[0] = sync_cb;
	if (wl_flush())
		return -1;
	while (!sync_done && !failed && !WL.lost && CTIL_N(win_now_ns)() < until)
		wl_read_wait(100);
	return sync_done && !failed ? 0 : -1;
}

#if WL_SYNCOBJ
/* the render node of the device DEV (the feedback's main device: a primary or a render node) -> its fd, or -1 */
static int open_render(uint64_t dev)
{
	char path[96];
	DIR *d;
	struct dirent *e;
	int fd = -1;
	snprintf(path, sizeof path, "/sys/dev/char/%u:%u/device/drm", (unsigned)major((dev_t)dev),
		 (unsigned)minor((dev_t)dev));
	d = opendir(path);
	if (!d)
		return -1;
	while ((e = readdir(d)) != NULL)
		if (!strncmp(e->d_name, "renderD", 7)) {
			snprintf(path, sizeof path, "/dev/dri/%.32s", e->d_name);
			fd = open(path, O_RDWR | O_CLOEXEC);
			break;
		}
	closedir(d);
	return fd;
}

/* the render node with timeline syncobjs, and the binary syncobj a sync file is imported into -> 0, or -1 */
static int syncobj_open(void)
{
	struct drm_get_cap cap;
	struct drm_syncobj_create c;
	if (!main_dev)
		return -1;
	rfd = open_render(main_dev);
	if (rfd < 0)
		return -1;
	memset(&cap, 0, sizeof cap);
	cap.capability = DRM_CAP_SYNCOBJ_TIMELINE;
	memset(&c, 0, sizeof c);
	if (ioctl(rfd, DRM_IOCTL_GET_CAP, &cap) || !cap.value || ioctl(rfd, DRM_IOCTL_SYNCOBJ_CREATE, &c)) {
		close(rfd);
		rfd = -1;
		return -1;
	}
	tmp_sync = c.handle;
#if WL_EVENTFD
	{
		/* the eventfd ioctl tried on a syncobj made signalled (it fires at once), then the counter drained */
		struct drm_syncobj_create s1;
		struct drm_syncobj_eventfd e;
		struct drm_syncobj_destroy d;
		uint64_t n;
		memset(&s1, 0, sizeof s1);
		s1.flags = DRM_SYNCOBJ_CREATE_SIGNALED;
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
		/* blocking eventfd so IORING_OP_READ on WL.ring arms internal poll without -EAGAIN */
		ev_fd = eventfd(0, EFD_CLOEXEC);
#else
		ev_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
#endif
		if (ev_fd >= 0 && ioctl(rfd, DRM_IOCTL_SYNCOBJ_CREATE, &s1) == 0) {
			memset(&e, 0, sizeof e);
			e.handle = s1.handle;
			e.fd = ev_fd;
			ev_ok = ioctl(rfd, DRM_IOCTL_SYNCOBJ_EVENTFD, &e) == 0;
			memset(&d, 0, sizeof d);
			d.handle = s1.handle;
			ioctl(rfd, DRM_IOCTL_SYNCOBJ_DESTROY, &d);
			if (ev_ok && read(ev_fd, &n, sizeof n) < 0)
				n = 0;
		}
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
		if (ev_ok)
			wl_watch_evfd(ev_fd);
#else
		{
			struct epoll_event ee;
			ep_fd = ev_ok ? epoll_create1(EPOLL_CLOEXEC) : -1;
			memset(&ee, 0, sizeof ee);
			ee.events = EPOLLIN;
			if (ep_fd >= 0 && (epoll_ctl(ep_fd, EPOLL_CTL_ADD, WL.fd, &ee) || epoll_ctl(ep_fd, EPOLL_CTL_ADD, ev_fd, &ee))) {
				close(ep_fd);
				ep_fd = -1;
			}
			ev_ok = ev_ok && ep_fd >= 0;
		}
#endif
	}
#endif
	return 0;
}
#endif

/* the facts of the run (the connect's) each way needs: wayland_raw.lisp's :needs */
static int way_holds(int choice, uint32_t alt)
{
	switch (choice) {
	case 0:
		return alt != HC_WAYLAND_RAW_PICTURE_DMABUF ||
		       (WL_DMA_PIC && g_dmabuf && has_xr24 && access("/dev/udmabuf", R_OK | W_OK) == 0);
	case 1:
		return alt == HC_WAYLAND_RAW_LATCH_NONE ||
		       (alt == HC_WAYLAND_RAW_LATCH_SYNCOBJ && WL_SYNCOBJ && g_dmabuf && g_syncobj && rfd >= 0) ||
		       (alt == HC_WAYLAND_RAW_LATCH_IMPORT && WL_IMPORT && g_dmabuf);
	case 2:
		return alt != HC_WAYLAND_RAW_FIFO_BARRIER || g_fifo;
	case 3:
		return alt != HC_WAYLAND_RAW_TEARING_HINT || g_tearing;
	case 4:
		return alt != HC_WAYLAND_RAW_TIMING_TIMER || (g_timing && clock_monotonic);
	case 5:
		/* the eventfd is the syncobj latch's: its release points */
		return alt != HC_WAYLAND_RAW_RELEASE_EVENTFD ||
		       (WL_EVENTFD && ev_ok && way_latch == HC_WAYLAND_RAW_LATCH_SYNCOBJ);
#if WL_LEASE
	case 7:
		/* wayland_lease's: a connector offered for lease (--wl-lease's, where it names one) */
		return alt != HC_WAYLAND_LEASE_DISPLAY_LEASE || wle_offered(0) >= 0;
#endif
	default:
		/* a display buffer of guest memory in place: a udmabuf of it (screen.c, unix.c), imported here */
		return alt != HC_WAYLAND_RAW_GUEST_DMABUF ||
		       (WL_GPU && g_dmabuf && access("/dev/udmabuf", R_OK | W_OK) == 0);
	}
}

static const char *const way_choice[8] = { "picture", "latch", "fifo", "tearing", "timing", "release", "guest",
					   "display" };
static const char *const way_name[8][3] = { { "dmabuf", "shm", "" }, { "syncobj", "import", "none" },
					    { "barrier", "mailbox", "" }, { "hint", "vsync", "" },
					    { "timer", "none", "" }, { "eventfd", "query", "" }, { "dmabuf", "copy", "" },
					    { "lease", "toplevel", "" } };

/* choice C's way: the build's (its facts must hold: a native build tests nothing else), or the first of ORDER that
   holds -> 0, or -1 said */
static int way_take(int c, uint32_t built, const uint32_t *order, uint32_t n, uint32_t *out)
{
	uint32_t k;
	if (built) {
		if (!way_holds(c, built)) {
#if WL_LEASE
			if (c == 7)
				wle_offered(1);   /* what the compositor offers */
#endif
			fprintf(stderr, "window: this build chose the window's way %s %s from the facts of another compositor "
				"(XSPE_WINDOW_MODEL=native, tools/wlprobe), and this one has not what it needs: build "
				"against this one, or -DXSPE_WINDOW_MODEL=dynamic\n", way_choice[c], way_name[c][built - 1]);
			return -1;
		}
		*out = built;
		return 0;
	}
	for (k = 0; k < n; k++)
		if (way_holds(c, order[k])) {
			*out = order[k];
			return 0;
		}
	return -1;
}

static int ways_choose(void)
{
	static const uint32_t o_pic[] = { HC_WAYLAND_RAW_PICTURE_DMABUF, HC_WAYLAND_RAW_PICTURE_SHM };
	static const uint32_t o_latch[] = { HC_WAYLAND_RAW_LATCH_SYNCOBJ, HC_WAYLAND_RAW_LATCH_IMPORT,
					    HC_WAYLAND_RAW_LATCH_NONE };
	static const uint32_t o_fifo[] = { HC_WAYLAND_RAW_FIFO_BARRIER, HC_WAYLAND_RAW_FIFO_MAILBOX };
	static const uint32_t o_tear[] = { HC_WAYLAND_RAW_TEARING_HINT, HC_WAYLAND_RAW_TEARING_VSYNC };
	static const uint32_t o_time[] = { HC_WAYLAND_RAW_TIMING_TIMER, HC_WAYLAND_RAW_TIMING_NONE };
	static const uint32_t o_rel[] = { HC_WAYLAND_RAW_RELEASE_EVENTFD, HC_WAYLAND_RAW_RELEASE_QUERY };
	static const uint32_t o_guest[] = { HC_WAYLAND_RAW_GUEST_DMABUF, HC_WAYLAND_RAW_GUEST_COPY };
	if (way_take(0, HOSTISA_WAYLAND_RAW_PICTURE, o_pic, 2, &way_picture) ||
	    way_take(1, HOSTISA_WAYLAND_RAW_LATCH, o_latch, 3, &way_latch) ||
	    way_take(2, HOSTISA_WAYLAND_RAW_FIFO, o_fifo, 2, &way_fifo) ||
	    way_take(3, HOSTISA_WAYLAND_RAW_TEARING, o_tear, 2, &way_tearing) ||
	    way_take(4, HOSTISA_WAYLAND_RAW_TIMING, o_time, 2, &way_timing) ||
	    way_take(5, HOSTISA_WAYLAND_RAW_RELEASE, o_rel, 2, &way_release) ||
	    way_take(6, HOSTISA_WAYLAND_RAW_GUEST, o_guest, 2, &way_guest))
		return -1;
#if WL_LEASE
	{
		static const uint32_t o_disp[] = { HC_WAYLAND_LEASE_DISPLAY_LEASE, HC_WAYLAND_LEASE_DISPLAY_TOPLEVEL };
		if (way_take(7, HOSTISA_WAYLAND_LEASE_DISPLAY, o_disp, 2, &way_display))
			return -1;
		if (!HOSTISA_WAYLAND_LEASE_DISPLAY && way_display == HC_WAYLAND_LEASE_DISPLAY_TOPLEVEL && WLE_CAN) {
			wle_offered(1);   /* why no lease */
			fprintf(stderr, "window: wayland_lease: no connector to lease: the picture goes to a window of the "
				"compositor (the toplevel way)\n");
		}
	}
#endif
	fprintf(stderr, "window: " WLRAW_NAME ": pictures by %s, a GPU's fence latched by %s, FIFO by %s, IMMEDIATE by %s, "
		"commits timed by %s, releases seen by %s, display buffers of guest memory by %s (the %s)%s\n",
		way_name[0][way_picture - 1], way_name[1][way_latch - 1], way_name[2][way_fifo - 1],
		way_name[3][way_tearing - 1], way_name[4][way_timing - 1], way_name[5][way_release - 1],
		way_name[6][way_guest - 1],
		HOSTISA_WAYLAND_RAW_PICTURE ? "build's choice" : "run's choice",
		scanout_xr24 ? "; XR24 LINEAR in a scanout tranche" : "");
	return 0;
}

static void disconnect(void);

static int connect_once(void)
{
	if (connected)
		return 0;
	if (failed)
		return -1;
	if (wl_connect()) {
		failed = 1;
		return -1;
	}
	g_compositor = g_shm = g_wm = g_output = g_presentation = g_viewporter = 0;
	g_dmabuf = g_tearing = g_fifo = g_timing = g_syncobj = 0;
#ifdef CTIL_WLRAW_INPUT
	g_seat = g_seat_ver = g_keyboard = g_pointer = ptr_enter_serial = 0;
#endif
	has_xr24 = scanout_xr24 = fbk_done = 0;
	main_dev = 0;
#if WL_LEASE
	wle_reset();
#endif
	g_registry = wl_next_id();
	wl_req(1, WL_DISPLAY_GET_REGISTRY, 1)[0] = g_registry;
	/* the globals, then their binds' first events (the output's mode, the presentation's clock, the feedback) */
	if (round_trip() || round_trip() || !g_compositor || !g_shm || !g_wm) {
		fprintf(stderr, "window: the Wayland compositor has no %s\n", !g_compositor ? "wl_compositor 4"
			: !g_shm ? "wl_shm" : !g_wm ? "xdg_wm_base" : "answer");
		wl_disconnect();
		failed = 1;
		return -1;
	}
	connected = 1;
#if WL_SYNCOBJ
	if (g_syncobj)
		syncobj_open();
#endif
	if (ways_choose()) {
		disconnect();
		failed = 1;
		return -1;
	}
	return 0;
}

static void disconnect(void)
{
	if (n_dma + n_shm + n_dropped + n_gpu + n_gpu_refused + n_big)
		fprintf(stderr, "window: " WLRAW_NAME ": pictures shown by dma-buf %llu (no copy: the compositor samples "
			"our pages), by wl_shm %llu (the compositor's upload: one copy each), dropped %llu (every buffer "
			"held), refused %llu (larger than the window's memory); dma-bufs imported (a GPU's, guest memory's) shown %llu, refused "
			"%llu; commits timed %llu; the release eventfd woke the loop %llu\n", (unsigned long long)n_dma,
			(unsigned long long)n_shm, (unsigned long long)n_dropped, (unsigned long long)n_big,
			(unsigned long long)n_gpu, (unsigned long long)n_gpu_refused, (unsigned long long)n_timed,
			(unsigned long long)n_ev_wakes);
	n_dma = n_shm = n_dropped = n_gpu = n_gpu_refused = n_timed = n_big = n_ev_wakes = 0;
#ifdef CTIL_WLRAW_INPUT
	if (g_keyboard && g_seat_ver >= 3)
		wl_req(g_keyboard, WL_KEYBOARD_RELEASE, 0);
	if (g_pointer && g_seat_ver >= 3)
		wl_req(g_pointer, WL_POINTER_RELEASE, 0);
	if (g_seat && g_seat_ver >= 5)
		wl_req(g_seat, WL_SEAT_RELEASE, 0);
	if (g_keyboard || g_pointer || g_seat)
		wl_flush();
	g_seat = g_seat_ver = g_keyboard = g_pointer = ptr_enter_serial = 0;
#endif
	wl_disconnect();
	connected = 0;
	output_w = output_h = 0;
	output_scale = 1;
	CTIL_N(win).display = 0;
	if (ftab)
		munmap((void *)ftab, ftab_bytes);
	ftab = NULL;
	ftab_bytes = 0;
#if WL_SYNCOBJ
	if (rfd >= 0) {
		struct drm_syncobj_destroy d;
		memset(&d, 0, sizeof d);
		d.handle = tmp_sync;
		ioctl(rfd, DRM_IOCTL_SYNCOBJ_DESTROY, &d);
		close(rfd);
	}
	tmp_sync = 0;
#endif
	rfd = -1;
#ifndef CTIL_WINDOW_WAYLAND_RAW_IOURING
	if (ep_fd >= 0)
		close(ep_fd);
	ep_fd = -1;
#endif
	if (ev_fd >= 0)
		close(ev_fd);
	ev_fd = -1;
	ev_ok = 0;
}

int CTIL_N(win_available)(void)
{
	const char *d = getenv("WAYLAND_DISPLAY"), *s = getenv("WAYLAND_SOCKET");
	if (connected)
		return 1;   /* WAYLAND_SOCKET is unset once taken */
	return ((d && *d) || (s && *s)) && connect_once() == 0;
}

/* ---- the window's memory ---- */

/* a file of BYTES in memory, unnamed, its size sealed (a udmabuf wants F_SEAL_SHRINK) -> its fd, or -1 */
static int anon_file(size_t bytes)
{
	int fd = -1;
#if defined(__linux__) && defined(SYS_memfd_create)
	fd = (int)syscall(SYS_memfd_create, "xspe-wl", 1u /* MFD_CLOEXEC */ | 2u /* MFD_ALLOW_SEALING */);
#endif
	if (fd < 0) {
		char name[64];
		snprintf(name, sizeof name, "/xspe-wl-%ld-%lu", (long)getpid(), (unsigned long)CTIL_N(win_now_ns)());
		fd = shm_open(name, O_RDWR | O_CREAT | O_EXCL, 0600);
		if (fd >= 0)
			shm_unlink(name);
	}
	if (fd >= 0 && ftruncate(fd, (off_t)bytes) < 0) {
		close(fd);
		fd = -1;
	}
#if defined(__linux__)
	if (fd >= 0)
		fcntl(fd, F_ADD_SEALS, F_SEAL_SHRINK);
#endif
	return fd;
}

#if WL_DMA_PIC
/* the memfd FD of BYTES as one dma-buf -> its fd, or -1 */
static int udmabuf_of(int fd, size_t bytes)
{
	struct udmabuf_create c;
	int u = open("/dev/udmabuf", O_RDWR | O_CLOEXEC), d;
	if (u < 0)
		return -1;
	memset(&c, 0, sizeof c);
	c.memfd = (uint32_t)fd;
	c.flags = UDMABUF_FLAGS_CLOEXEC;
	c.offset = 0;
	c.size = bytes;
	d = ioctl(u, UDMABUF_CREATE, &c);
	close(u);
	return d;
}

/* a params object of the window's dma-buf, plane 0 at slot K's start, rows of STRIDE bytes, LINEAR -> its id */
static uint32_t dma_params(uint32_t i, uint32_t k, uint32_t stride)
{
	uint32_t prm = wl_next_id(), *q;
	wl_req(g_dmabuf, ZWP_LINUX_DMABUF_V1_CREATE_PARAMS, 1)[0] = prm;
	q = wl_req(prm, ZWP_LINUX_BUFFER_PARAMS_V1_ADD, 5);   /* fd (out of band), plane, offset, stride, mod hi, lo */
	q[0] = 0;
	q[1] = (uint32_t)(k * slot_bytes[i]);
	q[2] = stride;
	q[3] = q[4] = 0;
	wl_put_fd(pic_dma[i]);
	return prm;
}

/* the compositor's pitch rule for the window's dma-buf, one round trip at the open: a buffer of 65 x 1 (rows of 260
   bytes) and one of 64 x 1 (256), by create (created or failed: no protocol error) -> 0 (dma-bufs taken), or -1 */
static int dma_probe(uint32_t i)
{
	static const uint32_t pw[PROBES] = { 65, 64 };
	uint32_t k, *q;
	for (k = 0; k < PROBES; k++) {
		probe_got[k] = probe_buf[k] = 0;
		probe_params[k] = dma_params(i, 0, pw[k] * 4);
		q = wl_req(probe_params[k], ZWP_LINUX_BUFFER_PARAMS_V1_CREATE, 4);   /* width, height, format, flags */
		q[0] = pw[k];
		q[1] = 1;
		q[2] = DRM_XR24;
		q[3] = 0;
	}
	if (round_trip())
		return -1;
	for (k = 0; k < PROBES; k++) {
		if (probe_buf[k])
			wl_req(probe_buf[k], WL_BUFFER_DESTROY, 0);
		wl_req(probe_params[k], ZWP_LINUX_BUFFER_PARAMS_V1_DESTROY, 0);
		probe_params[k] = 0;
	}
	pitch_any[i] = probe_got[0] == 1;
	return probe_got[1] == 1 ? 0 : -1;
}
#endif

static void pics_free(uint32_t i)
{
	uint32_t k;
	for (k = 0; k < PICS; k++) {
		/* the buffer's storage the compositor's until its release; a destroyed buffer it never reads again */
		if (slots[i][k].buffer)
			wl_req(slots[i][k].buffer, WL_BUFFER_DESTROY, 0);
		memset(&slots[i][k], 0, sizeof slots[i][k]);
	}
	if (pic_pool[i])
		wl_req(pic_pool[i], WL_SHM_POOL_DESTROY, 0);
	pic_pool[i] = 0;
	if (pic_mem[i])
		munmap(pic_mem[i], slot_bytes[i] * PICS);
	pic_mem[i] = NULL;
	if (pic_dma[i] >= 0)
		close(pic_dma[i]);
	if (pic_fd[i] >= 0)
		close(pic_fd[i]);
	pic_dma[i] = pic_fd[i] = -1;
}

/* the window's memory, made at its open: PICS slots of the display's size -> 0, or -1 said */
static int pics_make(uint32_t i)
{
	uint32_t d = output_w && output_h ? (output_w | output_h << 16) : CTIL_N(win).display;
	size_t page = (size_t)sysconf(_SC_PAGESIZE);
	void *m;
	cap_w[i] = d & 0xFFFF ? d & 0xFFFF : 3840;
	cap_h[i] = d >> 16 ? d >> 16 : 2160;
	slot_bytes[i] = ((size_t)cap_w[i] * cap_h[i] * 4 + page - 1) / page * page;
	pic_dma[i] = -1;
	pic_fd[i] = anon_file(slot_bytes[i] * PICS);
	if (pic_fd[i] < 0) {
		fprintf(stderr, "window: no memory for the window's pictures (%u of %ux%u)\n", PICS, cap_w[i], cap_h[i]);
		return -1;
	}
	m = mmap(NULL, slot_bytes[i] * PICS, PROT_READ | PROT_WRITE, MAP_SHARED, pic_fd[i], 0);
	if (m == MAP_FAILED) {
		close(pic_fd[i]);
		pic_fd[i] = -1;
		return -1;
	}
	pic_mem[i] = m;
	dma_bad[i] = pitch_any[i] = 0;
#if WL_DMA_PIC
	if (way_picture == HC_WAYLAND_RAW_PICTURE_DMABUF) {
		pic_dma[i] = udmabuf_of(pic_fd[i], slot_bytes[i] * PICS);
		if (pic_dma[i] < 0 || dma_probe(i)) {
			fprintf(stderr, "window: the window's memory is no dma-buf the compositor takes (%s): wl_shm\n",
				pic_dma[i] < 0 ? "no udmabuf of it" : "its probe failed");
			dma_bad[i] = 1;
		}
	}
#endif
	return 0;
}

/* ---- the windows ---- */

static void apply_present(uint32_t i, uint32_t pm);

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint32_t i = CTIL_WIN_I(w), *q;
	uint64_t ns, until;
	if (toplevel[i])
		return 0;
	if (!CTIL_N(win_available)()) {
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
		if (!WL.ring_refused)
#endif
		fprintf(stderr, "window: no Wayland compositor (WAYLAND_DISPLAY: %s)\n",
			getenv("WAYLAND_DISPLAY") ? getenv("WAYLAND_DISPLAY") : "unset");
		return -1;
	}
	if (width == 0 || height == 0 || width > 0x7FFF || height > 0x7FFF) {
		width = 640;
		height = 480;
	}
	if (pics_make(i))
		return -1;
	surface[i] = wl_next_id();
	wl_req(g_compositor, WL_COMPOSITOR_CREATE_SURFACE, 1)[0] = surface[i];
	xsurface[i] = wl_next_id();
	q = wl_req(g_wm, XDG_WM_BASE_GET_XDG_SURFACE, 2);
	q[0] = xsurface[i];
	q[1] = surface[i];
	toplevel[i] = wl_next_id();
	wl_req(xsurface[i], XDG_SURFACE_GET_TOPLEVEL, 1)[0] = toplevel[i];
	q = wl_req(toplevel[i], XDG_TOPLEVEL_SET_APP_ID, wl_str_words("xspe"));
	wl_put_str(q, "xspe");
	if (g_viewporter) {
		viewport[i] = wl_next_id();
		q = wl_req(g_viewporter, WP_VIEWPORTER_GET_VIEWPORT, 2);
		q[0] = viewport[i];
		q[1] = surface[i];
	}
	/* the ways' objects of the surface */
	if (way_tearing == HC_WAYLAND_RAW_TEARING_HINT) {
		tear_obj[i] = wl_next_id();
		q = wl_req(g_tearing, WP_TEARING_CONTROL_MANAGER_V1_GET_TEARING_CONTROL, 2);
		q[0] = tear_obj[i];
		q[1] = surface[i];
	}
	if (way_fifo == HC_WAYLAND_RAW_FIFO_BARRIER) {
		fifo_obj[i] = wl_next_id();
		q = wl_req(g_fifo, WP_FIFO_MANAGER_V1_GET_FIFO, 2);
		q[0] = fifo_obj[i];
		q[1] = surface[i];
	}
	if (way_timing == HC_WAYLAND_RAW_TIMING_TIMER) {
		timer_obj[i] = wl_next_id();
		q = wl_req(g_timing, WP_COMMIT_TIMING_MANAGER_V1_GET_TIMER, 2);
		q[0] = timer_obj[i];
		q[1] = surface[i];
	}
#if WL_SYNCOBJ
	if (way_latch == HC_WAYLAND_RAW_LATCH_SYNCOBJ) {
		/* the window's timeline: made on the render node, its fd given to the compositor */
		struct drm_syncobj_create c;
		struct drm_syncobj_handle h;
		memset(&c, 0, sizeof c);
		memset(&h, 0, sizeof h);
		if (ioctl(rfd, DRM_IOCTL_SYNCOBJ_CREATE, &c) == 0) {
			h.handle = c.handle;
			if (ioctl(rfd, DRM_IOCTL_SYNCOBJ_HANDLE_TO_FD, &h) == 0) {
				tl_handle[i] = c.handle;
				tl_obj[i] = wl_next_id();
				wl_req(g_syncobj, WP_LINUX_DRM_SYNCOBJ_MANAGER_V1_IMPORT_TIMELINE, 1)[0] = tl_obj[i];
				wl_put_fd(h.fd);
				close(h.fd);
				tl_next[i] = 1;
			}
		}
	}
#endif
	asked_mode[i] = 0;
	if (flags & CTIL_WIN_OPEN_FULLSCREEN) {
		asked_mode[i] = CTIL_WIN_BORDERLESS;
		wl_req(toplevel[i], XDG_TOPLEVEL_SET_FULLSCREEN, 1)[0] = 0;   /* the output: the compositor's choice */
	}
	cur_w[i] = windowed_w[i] = width;
	cur_h[i] = windowed_h[i] = height;
	conf_w[i] = conf_h[i] = conf_states[i] = 0;
	configured[i] = pending_serial[i] = 0;
	wl_req(surface[i], WL_SURFACE_COMMIT, 0);           /* the first commit, with no buffer: a configure comes */
	wl_flush();
	until = CTIL_N(win_now_ns)() + 1000000000u;
	while (!pending_serial[i] && !failed && !WL.lost && CTIL_N(win_now_ns)() < until)
		wl_read_wait(100);
	if (!pending_serial[i]) {
		fprintf(stderr, "window: the compositor sent no configure for the new window\n");
		CTIL_N(win_close)(i);
		return -1;
	}
	CTIL_N(win_reset)(i);
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] | CTIL_WIN_OPEN);
	/* the present mode wanted (FIFO when nothing was asked: a want that does not change makes no serial) */
	CTIL_N(win).present[i] = CTIL_WIN_MAILBOX;
	apply_present(i, CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][i] <= CTIL_WIN_IMMEDIATE
				 ? CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][i] : CTIL_WIN_FIFO);
	ns = CTIL_N(win_now_ns)();
	configured[i] = 1;
	toplevel_configured(i, ns);
	CTIL_N(win_note)(i, CTIL_WIN_EV_REFRESH, output_refresh, ns);
	opened++;
	return 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	uint32_t i = CTIL_WIN_I(w), k;
	if (!toplevel[i])
		return;
	pics_free(i);
	for (k = 0; k < GBUFS; k++) {
		struct gbuf *g = &gbufs[i][k];
		if (g->buffer)
			wl_req(g->buffer, WL_BUFFER_DESTROY, 0);
		if (g->buffer && g->fd >= 0)
			close(g->fd);
		memset(g, 0, sizeof *g);
	}
	for (k = 0; k < FEEDBACKS; k++)
		if (fb_id[k] && fb_win[k] == i)
			fb_id[k] = 0;
	if (sync_surf[i])
		wl_req(sync_surf[i], WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_DESTROY, 0);
	if (tl_obj[i])
		wl_req(tl_obj[i], WP_LINUX_DRM_SYNCOBJ_TIMELINE_V1_DESTROY, 0);
#if WL_SYNCOBJ
	if (tl_handle[i] && rfd >= 0) {
		struct drm_syncobj_destroy d;
		memset(&d, 0, sizeof d);
		d.handle = tl_handle[i];
		ioctl(rfd, DRM_IOCTL_SYNCOBJ_DESTROY, &d);
	}
#endif
	sync_surf[i] = tl_obj[i] = tl_handle[i] = 0;
	if (tear_obj[i])
		wl_req(tear_obj[i], WP_TEARING_CONTROL_V1_DESTROY, 0);
	if (fifo_obj[i])
		wl_req(fifo_obj[i], WP_FIFO_V1_DESTROY, 0);
	if (timer_obj[i])
		wl_req(timer_obj[i], WP_COMMIT_TIMER_V1_DESTROY, 0);
	tear_obj[i] = fifo_obj[i] = timer_obj[i] = 0;
	if (viewport[i])
		wl_req(viewport[i], WP_VIEWPORT_DESTROY, 0);
	wl_req(toplevel[i], XDG_TOPLEVEL_DESTROY, 0);
	wl_req(xsurface[i], XDG_SURFACE_DESTROY, 0);
	wl_req(surface[i], WL_SURFACE_DESTROY, 0);
	surface[i] = xsurface[i] = toplevel[i] = viewport[i] = 0;
	CTIL_N(win_store32)(&CTIL_N(win).flags[i], CTIL_N(win).flags[i] & ~(uint32_t)CTIL_WIN_OPEN);
	if (configured[i]) {
		configured[i] = 0;
		if (--opened == 0) {
			wl_flush();
			disconnect();
			return;
		}
	}
	wl_flush();
}

static void set_title(uint32_t i, const char *t)
{
	uint32_t *q = wl_req(toplevel[i], XDG_TOPLEVEL_SET_TITLE, wl_str_words(t));
	wl_put_str(q, t);
}

/* present mode PM of window I: FIFO by the barriers, IMMEDIATE by the tearing hint, where the run has the way;
   else mailbox (a commit replaces the one not yet shown), said */
static void apply_present(uint32_t i, uint32_t pm)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t got = CTIL_WIN_MAILBOX;
	if (pm == CTIL_WIN_FIFO && fifo_obj[i]) {
		got = CTIL_WIN_FIFO;
	} else if (pm == CTIL_WIN_IMMEDIATE && tear_obj[i]) {
		got = CTIL_WIN_IMMEDIATE;
	} else if (pm == CTIL_WIN_FIFO && !(said & SAID_FIFO)) {
		said |= SAID_FIFO;
		fprintf(stderr, "window: " WLRAW_NAME " has no wp_fifo_v1 way: FIFO is shown as mailbox\n");
	} else if (pm == CTIL_WIN_IMMEDIATE && !(said & SAID_TEAR)) {
		said |= SAID_TEAR;
		fprintf(stderr, "window: " WLRAW_NAME " has no tearing-control way: IMMEDIATE is shown as mailbox\n");
	}
	if (tear_obj[i] && (got == CTIL_WIN_IMMEDIATE) != (s->present[i] == CTIL_WIN_IMMEDIATE))
		wl_req(tear_obj[i], WP_TEARING_CONTROL_V1_SET_PRESENTATION_HINT, 1)[0] =
			got == CTIL_WIN_IMMEDIATE ? WP_TEARING_CONTROL_V1_PRESENTATION_HINT_ASYNC
						  : WP_TEARING_CONTROL_V1_PRESENTATION_HINT_VSYNC;
	s->present[i] = got;
}

static void apply_wants(uint32_t i)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t m = s->want[CTIL_WIN_WANT_MODE][i], c = s->want[CTIL_WIN_WANT_CURSOR][i];
	uint32_t f = s->want[CTIL_WIN_WANT_FIT][i], pm = s->want[CTIL_WIN_WANT_PRESENT][i];
	uint64_t ns = CTIL_N(win_now_ns)();
	if (m <= CTIL_WIN_BORDERLESS && m != s->mode[i]) {
		if (s->mode[i] == CTIL_WIN_WINDOWED) {
			windowed_w[i] = cur_w[i];
			windowed_h[i] = cur_h[i];
		}
		asked_mode[i] = m;
		if (m != CTIL_WIN_WINDOWED) {
			wl_req(toplevel[i], XDG_TOPLEVEL_SET_FULLSCREEN, 1)[0] = 0;
		} else {
			wl_req(toplevel[i], XDG_TOPLEVEL_UNSET_FULLSCREEN, 0);
			/* the size before, where the compositor leaves it to the client (a configure of 0 x 0) */
			cur_w[i] = windowed_w[i];
			cur_h[i] = windowed_h[i];
		}
	}
	if (f && s->mode[i] == CTIL_WIN_WINDOWED) {
		/* a floating toplevel's size is the client's: the next pictures are shown at it */
		uint32_t d = s->display, dw = d & 0xFFFF, dh = d >> 16;
		uint64_t w = f & 0xFFFF, h = f >> 16;
		if (dw && dh && (w > dw || h > dh)) {
			if (w * dh > h * dw) {
				h = h * dw / w;
				w = dw;
			} else {
				w = w * dh / h;
				h = dh;
			}
		}
		cur_w[i] = w ? (uint32_t)w : 1;
		cur_h[i] = h ? (uint32_t)h : 1;
		s->want[CTIL_WIN_WANT_FIT][i] = 0;
		CTIL_N(win_note)(i, CTIL_WIN_EV_RESIZE,
				 CTIL_N(win_pixels_of)(cur_w[i] | cur_h[i] << 16, s->scale_q16[i]), ns);
	}
	if (c) {
#ifdef CTIL_WLRAW_INPUT
		if (c == 1 && g_pointer && ptr_enter_serial && !(s->flags[i] & CTIL_WIN_CURSOR_HIDDEN)) {
			uint32_t *q = wl_req(g_pointer, WL_POINTER_SET_CURSOR, 4);
			q[0] = ptr_enter_serial;
			q[1] = 0;
			q[2] = 0;
			q[3] = 0;
			CTIL_N(win_store32)(&s->flags[i], s->flags[i] | CTIL_WIN_CURSOR_HIDDEN);
		} else if (c > 1 && !(said & SAID_CURSOR)) {
			said |= SAID_CURSOR;
			fprintf(stderr, "window: " WLRAW_NAME " has no pointer-constraints: the cursor is not captured\n");
		}
#else
		if (!(said & SAID_CURSOR)) {
			said |= SAID_CURSOR;
			fprintf(stderr, "window: " WLRAW_NAME " binds no wl_seat: the cursor is not hidden or captured\n");
		}
#endif
	} else if (s->flags[i] & CTIL_WIN_CURSOR_HIDDEN) {
		CTIL_N(win_store32)(&s->flags[i], s->flags[i] & ~CTIL_WIN_CURSOR_HIDDEN);
	}
	if (pm <= CTIL_WIN_IMMEDIATE)
		apply_present(i, pm);
}

#if WL_EVENTFD
/* the release eventfd drained: when it fired, the timeline asked once, and each GPU buffer whose release point it
   reached free */
static void rel_drain(void)
{
	struct drm_syncobj_timeline_array a;
	uint64_t v;
	uint32_t i, k;
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
	if (ev_fd < 0 || !wl_take_evfd())
		return;
#else
	uint64_t n = 0;
	if (ev_fd < 0 || read(ev_fd, &n, sizeof n) != (ssize_t)sizeof n || !n)
		return;
#endif
	n_ev_wakes++;
	for (i = 0; i < CTIL_WIN_N; i++) {
		if (!tl_handle[i])
			continue;
		memset(&a, 0, sizeof a);
		v = 0;
		a.handles = (uint64_t)(uintptr_t)&tl_handle[i];
		a.points = (uint64_t)(uintptr_t)&v;
		a.count_handles = 1;
		if (ioctl(rfd, DRM_IOCTL_SYNCOBJ_QUERY, &a))
			continue;
		for (k = 0; k < GBUFS; k++)
			if (gbufs[i][k].synced && gbufs[i][k].ev && v >= gbufs[i][k].rel)
				gbufs[i][k].synced = gbufs[i][k].busy = gbufs[i][k].ev = 0;
	}
}
#endif

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head, i;
	CTIL_N(win_note_injected)();
	if (!connected || !opened)
		return s->head - head;
	wl_flush();
	wl_read();
#if WL_EVENTFD
	rel_drain();
#endif
	if (WL.lost || failed) {
		/* the compositor gone, or it refused us: every window closed */
		for (i = 0; i < CTIL_WIN_N; i++)
			if (toplevel[i])
				CTIL_N(win_note)(i, CTIL_WIN_EV_CLOSE, 0, CTIL_N(win_now_ns)());
		return s->head - head;
	}
	if (s->want_serial != s->applied) {
		s->applied = s->want_serial;
		for (i = 0; i < CTIL_WIN_N; i++)
			if (toplevel[i])
				apply_wants(i);
	}
	for (i = 0; i < CTIL_WIN_N; i++) {
		if (toplevel[i] && s->title_serial[i] != s->title_applied[i]) {
			s->title_applied[i] = s->title_serial[i];
			set_title(i, s->title[i]);
		}
		if (configured[i] && pending_serial[i]) {
			/* a configure no picture has shown yet: acknowledged, with a commit of what the surface has */
			wl_req(xsurface[i], XDG_SURFACE_ACK_CONFIGURE, 1)[0] = pending_serial[i];
			pending_serial[i] = 0;
			wl_req(surface[i], WL_SURFACE_COMMIT, 0);
		}
	}
	wl_flush();
	return s->head - head;
}

/* ---- a show ---- */

/* BUFFER of WIDTH x HEIGHT committed to window I: the configure acknowledged, attach, damage, the viewport, the
   feedback, the present mode's barrier, the commit's target time, commit */
static void commit_buffer(uint32_t i, uint32_t buffer, uint32_t width, uint32_t height)
{
	uint32_t ww = cur_w[i], wh = cur_h[i], *q;
	if (pending_serial[i]) {
		wl_req(xsurface[i], XDG_SURFACE_ACK_CONFIGURE, 1)[0] = pending_serial[i];
		pending_serial[i] = 0;
	}
	q = wl_req(surface[i], WL_SURFACE_ATTACH, 3);
	q[0] = buffer;
	q[1] = q[2] = 0;
	q = wl_req(surface[i], WL_SURFACE_DAMAGE_BUFFER, 4);
	q[0] = q[1] = 0;
	q[2] = width;
	q[3] = height;
	if (viewport[i]) {
		/* the window's size; the buffer's own when they are the same (the viewport's destination unset) */
		q = wl_req(viewport[i], WP_VIEWPORT_SET_DESTINATION, 2);
		q[0] = ww != width || wh != height ? ww : (uint32_t)-1;
		q[1] = ww != width || wh != height ? wh : (uint32_t)-1;
	} else if ((ww != width || wh != height) && !(said & SAID_SCALE)) {
		said |= SAID_SCALE;
		fprintf(stderr, "window: no wp_viewporter: a picture of %ux%u is shown unscaled in a window of %ux%u\n",
			width, height, ww, wh);
	}
	if (g_presentation) {
		uint32_t f = fb_next;
		if (fb_id[f])
			fb_id[f] = 0;   /* its events, when they come, find no slot and are dropped */
		fb_id[f] = wl_next_id();
		fb_win[f] = i;
		q = wl_req(g_presentation, WP_PRESENTATION_FEEDBACK, 2);
		q[0] = surface[i];
		q[1] = fb_id[f];
		fb_next = (f + 1) % FEEDBACKS;
	}
	if (fifo_obj[i] && CTIL_N(win).present[i] == CTIL_WIN_FIFO) {
		/* shown after the one before it: its barrier waited for, this one's set [WLFIFO] */
		wl_req(fifo_obj[i], WP_FIFO_V1_WAIT_BARRIER, 0);
		wl_req(fifo_obj[i], WP_FIFO_V1_SET_BARRIER, 0);
	}
	if (timer_obj[i]) {
		/* not before the vblank the frame aims at [COMMITTIMING]: a frame made early waits there, not here */
		uint64_t t = CTIL_N(frame_aimed)();
		if (t > CTIL_N(win_now_ns)()) {
			uint64_t sec = t / 1000000000u;
			q = wl_req(timer_obj[i], WP_COMMIT_TIMER_V1_SET_TIMESTAMP, 3);
			q[0] = (uint32_t)(sec >> 32);
			q[1] = (uint32_t)sec;
			q[2] = (uint32_t)(t % 1000000000u);
			n_timed++;
		}
	}
	wl_req(surface[i], WL_SURFACE_COMMIT, 0);
	wl_flush();
}

/* ---- pictures ---- */

/* slot K of window I as a wl_buffer of WIDTH x HEIGHT, rows packed: a dma-buf where the run takes it and the
   compositor takes the rows' length, else wl_shm (the pool made the first time) -> 0 */
static int slot_buffer(uint32_t i, uint32_t k, uint32_t width, uint32_t height)
{
	struct slot *s = &slots[i][k];
	uint32_t stride = width * 4, dma = 0, *q;
#if WL_DMA_PIC
	if (way_picture == HC_WAYLAND_RAW_PICTURE_DMABUF && !dma_bad[i]) {
		dma = pitch_any[i] || stride % 256 == 0;
		if (!dma && !(said & SAID_PITCH)) {
			said |= SAID_PITCH;
			fprintf(stderr, "window: the compositor takes a dma-buf's rows in multiples of 256 bytes only: a "
				"picture %u wide (rows of %u bytes) is shown by wl_shm\n", width, stride);
		}
	}
#endif
	if (s->buffer && s->w == width && s->h == height && s->dma == dma)
		return 0;
	if (s->buffer)
		wl_req(s->buffer, WL_BUFFER_DESTROY, 0);
	s->buffer = 0;
	s->params = 0;
#if WL_DMA_PIC
	if (dma) {
		s->params = dma_params(i, k, stride);
		s->buffer = wl_next_id();
		q = wl_req(s->params, ZWP_LINUX_BUFFER_PARAMS_V1_CREATE_IMMED, 5);   /* id, width, height, format, flags */
		q[0] = s->buffer;
		q[1] = width;
		q[2] = height;
		q[3] = DRM_XR24;
		q[4] = 0;
		wl_req(s->params, ZWP_LINUX_BUFFER_PARAMS_V1_DESTROY, 0);
	}
#endif
	if (!dma) {
		if (!pic_pool[i]) {
			pic_pool[i] = wl_next_id();
			q = wl_req(g_shm, WL_SHM_CREATE_POOL, 2);   /* new_id, the fd out of band, size */
			q[0] = pic_pool[i];
			q[1] = (uint32_t)(slot_bytes[i] * PICS);
			wl_put_fd(pic_fd[i]);
		}
		s->buffer = wl_next_id();
		q = wl_req(pic_pool[i], WL_SHM_POOL_CREATE_BUFFER, 6);   /* new_id, offset, width, height, stride, format */
		q[0] = s->buffer;
		q[1] = (uint32_t)(k * slot_bytes[i]);
		q[2] = width;
		q[3] = height;
		q[4] = stride;
		q[5] = WL_SHM_FORMAT_XRGB8888;
	}
	s->w = width;
	s->h = height;
	s->dma = dma;
	s->busy = 0;
	return 0;
}

#if WL_DMA_PIC
static void dma_sync(uint32_t i, uint64_t flags)
{
	struct dma_buf_sync s;
	s.flags = flags | DMA_BUF_SYNC_WRITE;
	ioctl(pic_dma[i], DMA_BUF_IOCTL_SYNC, &s);
}
#endif

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w), k, n;
	if (!toplevel[i] || !configured[i] || width == 0 || height == 0)
		return NULL;
	if (width > cap_w[i] || height > cap_h[i] || (size_t)width * height * 4 > slot_bytes[i]) {
		n_big++;
		if (!(said & SAID_BIG)) {
			said |= SAID_BIG;
			fprintf(stderr, "window: a picture of %ux%u is larger than the window's memory (%ux%u, the "
				"display's): refused\n", width, height, cap_w[i], cap_h[i]);
		}
		return NULL;
	}
	wl_read();
	/* the next slot the compositor does not hold; none: the picture dropped (never a wait) */
	for (n = 0, k = pic_next[i]; n < PICS && slots[i][k].busy; n++)
		k = (k + 1) % PICS;
	if (n == PICS) {
		n_dropped++;
		if (!(said & SAID_BUSY)) {
			said |= SAID_BUSY;
			fprintf(stderr, "window: the compositor holds every buffer of the window: the picture is dropped, "
				"counted\n");
		}
		return NULL;
	}
	pic_next[i] = k;
	slot_buffer(i, k, width, height);
#if WL_DMA_PIC
	if (slots[i][k].dma)
		dma_sync(i, DMA_BUF_SYNC_START);
#endif
	return (uint32_t *)(void *)(pic_mem[i] + k * slot_bytes[i]);
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t i = CTIL_WIN_I(w), k = pic_next[i];
	struct slot *s = &slots[i][k];
	if (!toplevel[i] || !s->buffer || s->busy || s->w != width || s->h != height)
		return -1;
#if WL_DMA_PIC
	if (s->dma)
		dma_sync(i, DMA_BUF_SYNC_END);
#endif
	if (sync_surf[i]) {
		/* a picture is no GPU's: the surface's syncobj points are for the GPU's dma-bufs (wl_shm is refused) */
		wl_req(sync_surf[i], WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_DESTROY, 0);
		sync_surf[i] = 0;
	}
	commit_buffer(i, s->buffer, width, height);
	s->busy = 1;
	if (s->dma)
		n_dma++;
	else
		n_shm++;
	pic_next[i] = (k + 1) % PICS;
	return WL.lost ? -1 : 0;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	(void)w;
	switch (what) {
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
	/* WL.ring.fd wakes on both Wayland socket messages and syncobj release eventfd completions */
	case CTIL_WIN_NATIVE_FD: return !connected || wl_native_fd() < 0 ? NULL : (void *)(intptr_t)(wl_native_fd() + 1);
#else
	/* the epoll fd of the connection and the release eventfd, where the run has it: one fd wakes the loop */
	case CTIL_WIN_NATIVE_FD: return !connected || WL.fd < 0 ? NULL : (void *)(intptr_t)((ep_fd >= 0 ? ep_fd : WL.fd) + 1);
#endif
	default: return NULL;
	}
}

#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
/* no surface: VK_KHR_wayland_surface takes libwayland-client's wl_display and wl_surface */
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	*count = 0;
	return NULL;
}
int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface_out)
{
	(void)w;
	(void)instance;
	(void)surface_out;
	fprintf(stderr, "window: " WLRAW_NAME " has no Vulkan surface (no WSI: VK_KHR_wayland_surface wants "
		"libwayland-client)\n");
	return -1;
}
#endif

/* ---- a GPU host's dma-bufs ---- */

static int no_dmabuf(const char *why)
{
	if (!(said & SAID_DMABUF)) {
		said |= SAID_DMABUF;
		fprintf(stderr, "window: " WLRAW_NAME " shows no GPU dma-buf here: %s\n", why);
	}
	return -1;
}

#if WL_GPU
/* FOURCC with MODIFIER in a tranche of the compositor's feedback */
static int format_taken(uint32_t fourcc, uint64_t modifier)
{
	size_t k, n = ftab_bytes / 16;
	for (k = 0; k < n && k < 65536; k++) {
		uint32_t f;
		uint64_t m;
		ftab_entry(k, &f, &m);
		if (f == fourcc && m == modifier && (ftab_ok[k >> 3] & (1u << (k & 7))))
			return 1;
	}
	return 0;
}

/* a GPU buffer of window W free: its release point reached (syncobj), else its wl_buffer.release */
static int gbuf_idle(uint32_t w, struct gbuf *g)
{
#if WL_SYNCOBJ
	if (g->synced && g->ev)
		return 0;   /* the pump frees it when the eventfd fires (rel_drain) */
	if (g->synced) {
		struct drm_syncobj_timeline_array a;
		uint64_t v = 0;
		memset(&a, 0, sizeof a);
		a.handles = (uint64_t)(uintptr_t)&tl_handle[w];
		a.points = (uint64_t)(uintptr_t)&v;
		a.count_handles = 1;
		if (ioctl(rfd, DRM_IOCTL_SYNCOBJ_QUERY, &a) == 0 && v >= g->rel)
			g->synced = g->busy = 0;
		return !g->synced;
	}
#else
	(void)w;
#endif
	return !g->busy;
}
#endif

int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
#if WL_GPU
	uint32_t wi = CTIL_WIN_I(w), *q;
	struct gbuf *g;
	if (!toplevel[wi] || !g_dmabuf || i >= GBUFS || fd < 0)
		return no_dmabuf(!g_dmabuf ? "the compositor has no zwp_linux_dmabuf_v1 (version 4)" : "no window");
	if (!format_taken(fourcc, modifier)) {
		if (!(said & SAID_FMT)) {
			said |= SAID_FMT;
			fprintf(stderr, "window: the compositor's dma-buf feedback has no format %08x with the modifier "
				"%016llx: refused\n", fourcc, (unsigned long long)modifier);
		}
		return -1;
	}
	g = &gbufs[wi][i];
	wl_read();
	if (g->buffer && !gbuf_idle(wi, g)) {
		fprintf(stderr, "window: the GPU's dma-buf %u is the compositor's still: not imported again\n", i);
		return -1;
	}
	if (g->buffer) {
		wl_req(g->buffer, WL_BUFFER_DESTROY, 0);
		close(g->fd);
	}
	memset(g, 0, sizeof *g);
	g->fd = dup(fd);   /* ours: the implicit latch puts a fence into it */
	if (g->fd < 0)
		return -1;
	g->params = wl_next_id();
	wl_req(g_dmabuf, ZWP_LINUX_DMABUF_V1_CREATE_PARAMS, 1)[0] = g->params;
	q = wl_req(g->params, ZWP_LINUX_BUFFER_PARAMS_V1_ADD, 5);
	q[0] = 0;
	q[1] = offset;
	q[2] = stride;
	q[3] = (uint32_t)(modifier >> 32);
	q[4] = (uint32_t)modifier;
	wl_put_fd(fd);
	g->buffer = wl_next_id();
	q = wl_req(g->params, ZWP_LINUX_BUFFER_PARAMS_V1_CREATE_IMMED, 5);
	q[0] = g->buffer;
	q[1] = width;
	q[2] = height;
	q[3] = fourcc;
	q[4] = 0;
	wl_req(g->params, ZWP_LINUX_BUFFER_PARAMS_V1_DESTROY, 0);
	g->w = width;
	g->h = height;
	wl_flush();
	return WL.lost ? -1 : 0;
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
	return no_dmabuf(WL_DIRECT ? "not Linux" : "a multiplexer's windows show through pictures in memory");
#endif
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
#if WL_GPU
	uint32_t wi = CTIL_WIN_I(w);
	struct gbuf *g = &gbufs[wi][i < GBUFS ? i : 0];
	int r = -1;
	if (i >= GBUFS || !toplevel[wi] || !g->buffer || g->bad)
		goto out;
	wl_read();
	if (!gbuf_idle(wi, g)) {
		/* the compositor holds it: refused, counted (the caller asks win_dmabuf_idle first) */
		n_gpu_refused++;
		if (!(said & SAID_HELD)) {
			said |= SAID_HELD;
			fprintf(stderr, "window: a show of a GPU dma-buf the compositor holds still: refused, counted\n");
		}
		goto out;
	}
	g->synced = 0;
#if WL_SYNCOBJ
	if (way_latch == HC_WAYLAND_RAW_LATCH_SYNCOBJ && tl_obj[wi]) {
		/* the acquire point: the fence's sync file imported, then moved onto the point; none: signalled now */
		uint64_t acq = tl_next[wi]++, rel = tl_next[wi]++;
		uint32_t *q;
		int ok;
		if (acquire_fence_fd >= 0) {
			struct drm_syncobj_handle h;
			struct drm_syncobj_transfer t;
			memset(&h, 0, sizeof h);
			memset(&t, 0, sizeof t);
			h.handle = tmp_sync;
			h.flags = DRM_SYNCOBJ_FD_TO_HANDLE_FLAGS_IMPORT_SYNC_FILE;
			h.fd = acquire_fence_fd;
			t.src_handle = tmp_sync;
			t.dst_handle = tl_handle[wi];
			t.dst_point = acq;
			ok = ioctl(rfd, DRM_IOCTL_SYNCOBJ_FD_TO_HANDLE, &h) == 0 &&
			     ioctl(rfd, DRM_IOCTL_SYNCOBJ_TRANSFER, &t) == 0;
		} else {
			struct drm_syncobj_timeline_array a;
			memset(&a, 0, sizeof a);
			a.handles = (uint64_t)(uintptr_t)&tl_handle[wi];
			a.points = (uint64_t)(uintptr_t)&acq;
			a.count_handles = 1;
			ok = ioctl(rfd, DRM_IOCTL_SYNCOBJ_TIMELINE_SIGNAL, &a) == 0;
		}
		if (!ok) {
			fprintf(stderr, "window: the acquire point %llu not set on the timeline\n", (unsigned long long)acq);
			goto out;
		}
		if (!sync_surf[wi]) {
			sync_surf[wi] = wl_next_id();
			q = wl_req(g_syncobj, WP_LINUX_DRM_SYNCOBJ_MANAGER_V1_GET_SURFACE, 2);
			q[0] = sync_surf[wi];
			q[1] = surface[wi];
		}
		q = wl_req(sync_surf[wi], WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_SET_ACQUIRE_POINT, 3);
		q[0] = tl_obj[wi];
		q[1] = (uint32_t)(acq >> 32);
		q[2] = (uint32_t)acq;
		q = wl_req(sync_surf[wi], WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_SET_RELEASE_POINT, 3);
		q[0] = tl_obj[wi];
		q[1] = (uint32_t)(rel >> 32);
		q[2] = (uint32_t)rel;
		g->rel = rel;
		g->synced = 1;
#if WL_EVENTFD
		if (way_release == HC_WAYLAND_RAW_RELEASE_EVENTFD) {
			/* the release point signals the eventfd: the frame loop's wait wakes, the pump frees the buffer */
			struct drm_syncobj_eventfd e;
			memset(&e, 0, sizeof e);
			e.handle = tl_handle[wi];
			e.point = rel;
			e.fd = ev_fd;
			g->ev = ioctl(rfd, DRM_IOCTL_SYNCOBJ_EVENTFD, &e) == 0;
			if (!g->ev)
				fprintf(stderr, "window: the release point %llu has no eventfd: its buffer's release is asked "
					"for (SYNCOBJ_QUERY)\n", (unsigned long long)rel);
		}
#endif
	} else
#endif
	if (acquire_fence_fd >= 0) {
#if WL_IMPORT
		if (way_latch == HC_WAYLAND_RAW_LATCH_IMPORT) {
			/* into the dma-buf's reservation: the compositor's implicit sync waits for it [DMABUFUAPI] */
			struct dma_buf_import_sync_file is;
			is.flags = DMA_BUF_SYNC_WRITE;
			is.fd = acquire_fence_fd;
			if (ioctl(g->fd, DMA_BUF_IOCTL_IMPORT_SYNC_FILE, &is) != 0) {
				fprintf(stderr, "window: the kernel takes no fence into the GPU's dma-buf "
					"(DMA_BUF_IOCTL_IMPORT_SYNC_FILE): refused, not waited for\n");
				goto out;
			}
		} else
#endif
		{
			if (!(said & SAID_LATCH)) {
				said |= SAID_LATCH;
				fprintf(stderr, "window: " WLRAW_NAME " has no way to latch a GPU's fence (no syncobj timeline, "
					"no implicit sync import): a show with a fence is refused, not waited for\n");
			}
			n_gpu_refused++;
			goto out;
		}
	}
	commit_buffer(wi, g->buffer, g->w, g->h);
	g->busy = 1;
	n_gpu++;
	r = WL.lost ? -1 : 0;
out:
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);  /* the back end's to close, shown or not (window.h) */
	return r;
#else
	(void)w;
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return no_dmabuf(WL_DIRECT ? "not Linux" : "a multiplexer's windows show through pictures in memory");
#endif
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
#if WL_GPU
	uint32_t wi = CTIL_WIN_I(w);
	if (i >= GBUFS)
		return 1;
	wl_read();
	return gbuf_idle(wi, &gbufs[wi][i]);
#else
	(void)w;
	(void)i;
	return 1;
#endif
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w;
	(void)fd;
	(void)width;
	(void)height;
	(void)stride;
	(void)fourcc;
	return no_dmabuf("win_dmabuf_present makes a buffer a frame: win_dmabuf_import makes it once");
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
	return no_dmabuf("scanout's release fence is not known at the show on Wayland: win_dmabuf_* (an idle query)");
}
int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return no_dmabuf("scanout's release fence is not known at the show on Wayland: win_dmabuf_* (an idle query)");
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
	return -1;
}
int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w;
	(void)out;
	return -1;
}
