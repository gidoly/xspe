/* winand.c - the window back ends of an Android app (XSPE_WINDOW_HOST=android_sc, android_ndk; docs/window.md,
 * docs/android.md "Window"): the activity's ANativeWindow (tools/ctil/resolute/android/app.c) as window 0.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * android_ndk (API 21 and later in an app): a picture in memory is the window's own buffer, ANativeWindow_lock'd
 * [NDK-NW]: the screen resolute writes its pixels where the compositor reads them, and unlockAndPost queues it (one
 * copy only when the buffer's stride is not the picture's width). No scanout buffers: a GPU host draws through
 * VK_KHR_android_surface, or not at all.
 *
 * android_sc (API 29 and later): a child ASurfaceControl of the window's surface [NDK-SC] and three
 * AHardwareBuffers [NDK-AHB] as the scanout buffers of win_scanout_get, each a dma-buf (its handle's first fd,
 * through AHardwareBuffer_sendHandleToUnixSocket and SCM_RIGHTS [AOSP-AHB-SOCKET]) that a raw GPU host imports.
 * A show is a transaction: setBuffer with the GPU's acquire fence, setDesiredPresentTime one vsync after the
 * last AChoreographer frame [NDK-CHOREO], apply. Its OnComplete gives the release fence of the buffer shown before.
 * The buffers ask no CPU usage. UBWC asked (win_scanout_get's modifier) is Qualcomm gralloc's VENDOR_0; each
 * buffer's layout, as the handle's flags say, goes back with it, the writer following it.
 *
 * The command ISA (docs/hostisa.md): issue = ASurfaceTransaction_apply (no wait: SurfaceFlinger latches it later),
 * wait = the per-buffer OnComplete futex in win_scanout_release / win_scanout_show (only when that buffer
 * is about to be reused, or when draining pending callbacks on close/resize, 100 ms at most), poll = the
 * choreographer's looper in the pump (ALooper_pollOnce with no timeout). Nothing else blocks.
 *
 * Built only with XSPE_WINDOW_HOST=android_sc or android_ndk (CTIL_WINDOW_ANDROID, and CTIL_WINDOW_ANDROID_SC or
 * CTIL_WINDOW_ANDROID_NDK); links libandroid (and libnativewindow from API 26).
 */
#define _GNU_SOURCE
#include "window.h"
#include "winfit.h"

#if __ANDROID_API__ >= 24
#include <android/choreographer.h>
#define WA_CHOREO 1     /* AChoreographer: API 24 [NDK-CHOREO]; below it the pump measures no refresh */
#endif
#include <android/looper.h>
#include <android/native_window.h>
#include <errno.h>
#include <linux/futex.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>
#ifdef CTIL_WINDOW_ANDROID_SC
#include <android/hardware_buffer.h>
#include <android/surface_control.h>
#endif

#include "../android/app.h"

#ifndef CTIL_WINDOW_NO_VULKAN
#define VK_USE_PLATFORM_ANDROID_KHR 1
#include <vulkan/vulkan.h>
#endif

#ifdef CTIL_WINDOW_ANDROID_SC
struct wa_session;
struct wa_tx {
	struct wa_session *s;
	int cur;
	int prev;
};

struct wa_session {
	ASurfaceControl *sc;
	_Atomic uint32_t refs;           /* 1 owned by wa, +1 per in-flight OnComplete callback */
	_Atomic uint32_t inflight[3];    /* pending OnComplete count touching buffer slot 0..2 */
	_Atomic uint32_t total_inflight; /* total pending OnComplete callbacks on this session */
	_Atomic int release_fd[3];       /* previous release fence fd for buffer slot 0..2 */
	_Atomic int closing;             /* 1 while tearing down: wa_complete closes fences directly */
	int last_buf;                    /* last buffer index submitted on sc, or -1 if none */
	struct wa_tx tx[3];              /* per-slot callback context (idle whenever inflight[i] == 0) */
};
#endif

static struct {
	int opened;
	uint32_t serial;              /* app.h's serial as last read */
	ANativeWindow *window;        /* the window in use (acquired), NULL while there is none */
	uint32_t width, height;
	uint32_t focused;
	/* the picture (android_ndk; android_sc's CPU path too): the locked buffer */
	ANativeWindow_Buffer locked;
	int is_locked;
	uint32_t *own;                /* the picture when the buffer's stride is not its width */
	uint32_t own_px;
	uint32_t ox, oy;                /* the picture's corner in the locked buffer (the aspect's bars) */
	/* the choreographer: its frame times, the last and the period measured */
	ALooper *looper;
#ifdef WA_CHOREO
	AChoreographer *choreo;
#endif
	int64_t frame_ns, period_ns;
	int posted;
#ifdef CTIL_WINDOW_ANDROID_SC
	ASurfaceControl *sc;
	struct wa_session *session;
	AHardwareBuffer *buf[3];
	int fd[3];
	uint32_t bw, bh, bfourcc, bstride;
	uint64_t basked;              /* the layout asked of gralloc (DRM's modifier) */
	uint64_t mod[3], size[3];    /* each buffer's layout as gralloc gave it and its bytes */
#endif
} wa;

uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

int CTIL_N(win_available)(void)
{
	return ctil_android_app.activity != NULL;
}

/* ---- the choreographer: the vsync source (its frame time the stamp), polled in the pump ---- */
#ifdef WA_CHOREO
static void wa_frame(int64_t ns, void *u);
#if __ANDROID_API__ < 29
/* API 24 to 28: the frame time as a long (32 bits on a 32-bit ABI: it wraps every 4.3 s, and the period's
   measure skips the wrap: a gap of more than 100 ms is not taken) */
static void wa_frame_long(long ns, void *u)
{
	wa_frame((int64_t)ns, u);
}
#endif

static void wa_post(void)
{
	if (wa.choreo && !wa.posted) {
#if __ANDROID_API__ >= 29
		AChoreographer_postFrameCallback64(wa.choreo, wa_frame, NULL);
#else
		AChoreographer_postFrameCallback(wa.choreo, wa_frame_long, NULL);
#endif
		wa.posted = 1;
	}
}

static void wa_frame(int64_t ns, void *u)
{
	(void)u;
	if (wa.frame_ns && ns > wa.frame_ns && ns - wa.frame_ns < 100000000) {
		int64_t d = ns - wa.frame_ns;
		/* the period: the least gap seen recently (a missed frame is a double gap) */
		wa.period_ns = !wa.period_ns || d < wa.period_ns ? d : wa.period_ns + (d - wa.period_ns) / 64;
	}
	wa.frame_ns = ns;
	wa.posted = 0;
	wa_post();
}
#else
static void wa_post(void)
{
}
#endif

/* ---- the window's arrival and departure ---- */
#ifdef CTIL_WINDOW_ANDROID_SC
static int wa_wait_zero(_Atomic uint32_t *word)
{
	uint64_t end = CTIL_N(win_now_ns)() + 100000000ull;
	uint32_t v;
	while ((v = atomic_load_explicit(word, memory_order_acquire)) != 0) {
		uint64_t now = CTIL_N(win_now_ns)();
		struct timespec rem;
		if (now >= end)
			return -1;
		rem.tv_sec = (time_t)((end - now) / 1000000000ull);
		rem.tv_nsec = (long)((end - now) % 1000000000ull);
		if (syscall(__NR_futex, word, FUTEX_WAIT_PRIVATE, v, &rem, NULL, 0) != 0 && errno == ETIMEDOUT)
			return -1;
	}
	return 0;
}

static void wa_wake_dec(_Atomic uint32_t *word)
{
	if (atomic_fetch_sub_explicit(word, 1, memory_order_acq_rel) == 1)
		syscall(__NR_futex, word, FUTEX_WAKE_PRIVATE, 1, NULL, NULL, 0);
}

static void wa_close_fences(struct wa_session *s)
{
	int k;
	for (k = 0; k < 3; k++) {
		int f = atomic_exchange_explicit(&s->release_fd[k], -1, memory_order_acq_rel);
		if (f >= 0)
			close(f);
	}
}

static void wa_session_free(struct wa_session *s)
{
	wa_close_fences(s);
	ASurfaceControl_release(s->sc);
	free(s);
}

static int wa_drain_session(struct wa_session *s)
{
	if (!s)
		return 0;
	if (wa_wait_zero(&s->total_inflight) != 0)
		return -1;
	wa_close_fences(s);
	s->last_buf = -1;
	return 0;
}
#endif

static void wa_release(void)
{
#ifdef CTIL_WINDOW_ANDROID_SC
	int k;
	if (wa.session) {
		struct wa_session *s = wa.session;
		atomic_store_explicit(&s->closing, 1, memory_order_release);
		if (wa_drain_session(s) != 0)
			wa_close_fences(s);
		wa.session = NULL;
		wa.sc = NULL;
		if (atomic_fetch_sub_explicit(&s->refs, 1, memory_order_acq_rel) == 1)
			wa_session_free(s);
	} else if (wa.sc) {
		ASurfaceControl_release(wa.sc);
		wa.sc = NULL;
	}
	for (k = 0; k < 3; k++) {
		if (wa.fd[k] >= 0)
			close(wa.fd[k]);
		if (wa.buf[k])
			AHardwareBuffer_release(wa.buf[k]);
		wa.buf[k] = NULL;
		wa.fd[k] = -1;
	}
#endif
	if (wa.is_locked) {
		ANativeWindow_unlockAndPost(wa.window);
		wa.is_locked = 0;
	}
	if (wa.window) {
		ANativeWindow_release(wa.window);
		wa.window = NULL;
	}
	ctil_android_app_window_released();
}

static void wa_take(ANativeWindow *w, uint64_t ns)
{
	ANativeWindow_acquire(w);
	wa.window = w;
	wa.width = (uint32_t)ANativeWindow_getWidth(w);
	wa.height = (uint32_t)ANativeWindow_getHeight(w);
#ifdef CTIL_WINDOW_ANDROID_SC
	wa.sc = ASurfaceControl_createFromWindow(w, "xspe");
	if (!wa.sc) {
		fprintf(stderr, "window: ASurfaceControl_createFromWindow refused the activity's window\n");
	} else {
		wa.session = calloc(1, sizeof *wa.session);
		if (!wa.session) {
			ASurfaceControl_release(wa.sc);
			wa.sc = NULL;
		} else {
			int k;
			wa.session->sc = wa.sc;
			atomic_init(&wa.session->refs, 1);
			wa.session->last_buf = -1;
			for (k = 0; k < 3; k++)
				atomic_init(&wa.session->release_fd[k], -1);
		}
	}
#endif
	CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, (wa.width & 0xFFFF) | wa.height << 16, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_MINIMISE, 0, ns);
}

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint64_t ns = CTIL_N(win_now_ns)();
	(void)width, (void)height, (void)flags;
	if (CTIL_WIN_I(w) != 0) {
		fprintf(stderr, "window: an Android app has one window\n");
		return -1;
	}
	if (wa.opened)
		return 0;
	if (!CTIL_N(win_available)()) {
		fprintf(stderr, "window: no activity (an app build run as an executable?)\n");
		return -1;
	}
#ifdef CTIL_WINDOW_ANDROID_SC
	wa.fd[0] = wa.fd[1] = wa.fd[2] = -1;
#endif
	atomic_store(&ctil_android_app.window_user, 1);
	wa.looper = ALooper_prepare(0);
#ifdef WA_CHOREO
	wa.choreo = AChoreographer_getInstance();
#endif
	wa_post();
	CTIL_N(win_reset)(0);
	wa.opened = 1;
	/* the size and the refresh come with the activity's window (the pump), the window is the activity's */
	CTIL_N(win_note)(0, CTIL_WIN_EV_MINIMISE, 1, ns);
	CTIL_N(win_store32)(&CTIL_N(win).flags[0], CTIL_N(win).flags[0] | CTIL_WIN_OPEN);
	CTIL_N(win_pump)();
	return 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	(void)w;
	if (!wa.opened)
		return;
	if (wa.window)
		wa_release();
	atomic_store(&ctil_android_app.window_user, 0);
	free(wa.own);
	wa.own = NULL;
	wa.opened = 0;
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head, serial;
	uint64_t ns;
	int fd, ev;
	void *data;
	CTIL_N(win_note_injected)();
	if (!wa.opened)
		return s->head - head;
	/* the choreographer's callbacks: run here, never waited for */
	while (wa.looper && ALooper_pollOnce(0, &fd, &ev, &data) >= ALOOPER_POLL_CALLBACK)
		;
	serial = atomic_load_explicit(&ctil_android_app.serial, memory_order_acquire);
	if (serial == wa.serial)
		return s->head - head;
	wa.serial = serial;
	ns = CTIL_N(win_now_ns)();
	{
		ANativeWindow *now = atomic_load_explicit(&ctil_android_app.window, memory_order_acquire);
		uint32_t f = atomic_load(&ctil_android_app.focused);
		if (now != wa.window) {
			if (wa.window) {
				wa_release();
				CTIL_N(win_note)(0, CTIL_WIN_EV_MINIMISE, 1, ns);
			}
			if (now)
				wa_take(now, ns);
		} else if (now) {
			uint32_t ww = (uint32_t)ANativeWindow_getWidth(now), wh = (uint32_t)ANativeWindow_getHeight(now);
			if (ww != wa.width || wh != wa.height) {
				wa.width = ww;
				wa.height = wh;
				CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, (ww & 0xFFFF) | wh << 16, ns);
			}
		}
		if (f != wa.focused) {
			wa.focused = f;
			CTIL_N(win_note)(0, CTIL_WIN_EV_FOCUS, f, ns);
		}
		if (atomic_load(&ctil_android_app.destroyed))
			CTIL_N(win_note)(0, CTIL_WIN_EV_CLOSE, 0, ns);
	}
	if (wa.period_ns)
		CTIL_N(win_note)(0, CTIL_WIN_EV_REFRESH, (uint32_t)(1000000000000000ull / (uint64_t)wa.period_ns / 1000u), ns);
	return s->head - head;
}

/* ---- a picture in memory: the window's buffer, locked ---- */
uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	(void)w;
	if (!wa.window || !width || !height)
		return NULL;
	uint32_t fb[4], fr[4], bw, bh;
	if (wa.is_locked)
		ANativeWindow_unlockAndPost(wa.window);
	wa.is_locked = 0;
	/* the compositor scales the buffer to the whole window: a buffer of the window's aspect with the picture
	   centred in it keeps the picture's aspect, the rest black bars (winfit.h) */
	win_fit_buffer(wa.width, wa.height, width, height, fb);
	win_fit_rect(wa.width, wa.height, width, height, fr);
	bw = fb[0], bh = fb[1], wa.ox = fb[2], wa.oy = fb[3];
	for (int k = 0; k < 4; k++)
		atomic_store_explicit(&ctil_android_app.pic_rect[k], fr[k], memory_order_relaxed);
	ANativeWindow_setBuffersGeometry(wa.window, (int32_t)bw, (int32_t)bh, WINDOW_FORMAT_RGBX_8888);
	if (ANativeWindow_lock(wa.window, &wa.locked, NULL) != 0)
		return NULL;
	wa.is_locked = 1;
	if (!wa.ox && !wa.oy && (uint32_t)wa.locked.stride == width && (uint32_t)wa.locked.width == width)
		return wa.locked.bits;
	/* the buffer's rows are longer than the picture's: the picture in our memory, copied at the show */
	if (wa.own_px < width * height) {
		free(wa.own);
		wa.own = malloc((size_t)width * height * 4);
		wa.own_px = wa.own ? width * height : 0;
	}
	return wa.own;
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	(void)w;
	if (!wa.is_locked)
		return -1;
	if (wa.locked.bits != NULL && wa.own &&
	    (wa.ox || wa.oy || (uint32_t)wa.locked.stride != width || (uint32_t)wa.locked.width != width)) {
		uint32_t lw = (uint32_t)wa.locked.width, lh = (uint32_t)wa.locked.height, st = (uint32_t)wa.locked.stride;
		uint32_t *px = wa.locked.bits, y;
		uint32_t ox = wa.ox < lw ? wa.ox : lw, oy = wa.oy < lh ? wa.oy : lh;
		uint32_t rows = height < lh - oy ? height : lh - oy, cols = width < lw - ox ? width : lw - ox;
		/* the bars black each frame: a locked buffer holds whatever it showed last */
		for (y = 0; y < lh; y++) {
			uint32_t *row = px + (size_t)y * st;
			if (y < oy || y >= oy + rows) {
				memset(row, 0, (size_t)lw * 4);
				continue;
			}
			memset(row, 0, (size_t)ox * 4);
			memcpy(row + ox, wa.own + (size_t)(y - oy) * width, (size_t)cols * 4);
			memset(row + ox + cols, 0, (size_t)(lw - ox - cols) * 4);
		}
	}
	wa.is_locked = 0;
	return ANativeWindow_unlockAndPost(wa.window) == 0 ? 0 : -1;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	(void)w;
	switch (what) {
	case CTIL_WIN_NATIVE_ANATIVEWINDOW: return wa.window;
#ifdef CTIL_WINDOW_ANDROID_SC
	case CTIL_WIN_NATIVE_ASURFACECONTROL: return wa.sc;
#endif
	case CTIL_WIN_NATIVE_AINPUTQUEUE: return atomic_load(&ctil_android_app.queue);
	default: return NULL;
	}
}

#ifndef CTIL_WINDOW_NO_VULKAN
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	static const char *const ext[] = { VK_KHR_SURFACE_EXTENSION_NAME, VK_KHR_ANDROID_SURFACE_EXTENSION_NAME };
	*count = 2;
	return ext;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	VkAndroidSurfaceCreateInfoKHR ci;
	PFN_vkCreateAndroidSurfaceKHR create =
		(PFN_vkCreateAndroidSurfaceKHR)vkGetInstanceProcAddr(instance, "vkCreateAndroidSurfaceKHR");
	(void)w;
	if (!wa.window || !create)
		return -1;
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_ANDROID_SURFACE_CREATE_INFO_KHR;
	ci.window = wa.window;
	return create(instance, &ci, NULL, surface) == VK_SUCCESS ? 0 : -1;
}
#endif

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
	(void)w, (void)out;
	fprintf(stderr, "window: a DXGI swapchain's window is the win_raw back end's (XSPE_WINDOW_HOST=win)\n");
	return -1;
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w, (void)out;
	fprintf(stderr, "window: Metal's layer is SDL 3's window's (XSPE_WINDOW_HOST=sdl)\n");
	return -1;
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w, (void)fd, (void)width, (void)height, (void)stride, (void)fourcc;
	fprintf(stderr, "window: on Android a raw GPU draws into the scanout buffers (win_scanout_get, android_sc)\n");
	return -1;
}

#ifdef CTIL_WINDOW_ANDROID_SC
/* DRM's fourcc as AHardwareBuffer's format: XB24/AB24 (R G B X/A bytes) and RG16 */
static uint32_t wa_format(uint32_t fourcc)
{
	switch (fourcc) {
	case 0x34324258: return AHARDWAREBUFFER_FORMAT_R8G8B8X8_UNORM;  /* XB24 */
	case 0x34324241: return AHARDWAREBUFFER_FORMAT_R8G8B8A8_UNORM;  /* AB24 */
	case 0x36314752: return AHARDWAREBUFFER_FORMAT_R5G6B5_UNORM;    /* RG16 */
	default: return 0;
	}
}

/* Qualcomm gralloc's UBWC bit in its private handle's flags (PRIV_FLAGS_UBWC_ALIGNED), as two of its versions
   place the flags: after the magic 'gmsm' (the Poco M3's LineageOS gralloc, the layout Mesa's u_gralloc reads), else
   in the handle's third int (the POCO F8 Pro's); tests/isa/adreno/bringup, "What the phones gave" */
#define WA_GMSM 0x676D736Du
#define WA_UBWC_ALIGNED 0x08000000u
#define WA_MOD_QCOM_COMPRESSED 0x0500000000000001ull   /* fourcc_mod_code(QCOM, 1) */

/* the buffer's dma-buf: its native handle sent over a socket pair, the first fd received [AOSP-AHB-SOCKET]; *UBWC
   1 when the handle's flags say gralloc laid it out UBWC. The flattened handle: 13 words of GraphicBuffer's, the
   fds' count at 10 and the ints' at 11, then the ints */
static int wa_dmabuf(AHardwareBuffer *b, int *ubwc)
{
	int sv[2], fd = -1;
	uint32_t data[128];
	union { struct cmsghdr h; char c[CMSG_SPACE(sizeof(int) * 8)]; } u;
	struct iovec io = { data, sizeof data };
	struct msghdr m;
	if (socketpair(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0, sv) != 0)
		return -1;
	if (AHardwareBuffer_sendHandleToUnixSocket(b, sv[0]) == 0) {
		memset(&m, 0, sizeof m);
		m.msg_iov = &io;
		m.msg_iovlen = 1;
		m.msg_control = u.c;
		m.msg_controllen = sizeof u.c;
		ssize_t got = recvmsg(sv[1], &m, MSG_CMSG_CLOEXEC);
		*ubwc = 0;
		if (got >= (ssize_t)(16 * 4) && data[11] >= 3) {
			uint32_t flags = data[13] == WA_GMSM ? data[14] : data[15];
			*ubwc = (flags & WA_UBWC_ALIGNED) != 0;
		}
		if (got >= 0) {
			struct cmsghdr *c = CMSG_FIRSTHDR(&m);
			if (c && c->cmsg_level == SOL_SOCKET && c->cmsg_type == SCM_RIGHTS) {
				int n = (int)((c->cmsg_len - CMSG_LEN(0)) / sizeof(int)), k, *fds = (int *)CMSG_DATA(c);
				fd = n > 0 ? fds[0] : -1;
				for (k = 1; k < n; k++)
					close(fds[k]);  /* the handle's other fds (metadata): not ours to keep */
			}
		}
	}
	close(sv[0]);
	close(sv[1]);
	return fd;
}

int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
	AHardwareBuffer_Desc d;
	uint32_t k;
	uint64_t asked = *modifier;
	(void)w;
	if (asked != 0 && asked != WA_MOD_QCOM_COMPRESSED) {
		fprintf(stderr, "window: android_sc: buffer %u asked in layout %016llx: linear (0) or UBWC (%016llx) "
			"only\n", i, (unsigned long long)asked, (unsigned long long)WA_MOD_QCOM_COMPRESSED);
		return -1;
	}
	if (!wa.sc || i > 2 || !wa_format(fourcc)) {
		fprintf(stderr, "window: android_sc: buffer %u of %ux%u in %08x refused (no surface, or a format other than "
			"XB24, AB24, RG16)\n", i, width, height, fourcc);
		return -1;
	}
	if (wa.bw != width || wa.bh != height || wa.bfourcc != fourcc || wa.basked != asked) {
		if (wa_drain_session(wa.session) != 0)
			return -1;
		for (k = 0; k < 3; k++) {
			if (wa.fd[k] >= 0)
				close(wa.fd[k]);
			if (wa.buf[k])
				AHardwareBuffer_release(wa.buf[k]);
			wa.buf[k] = NULL;
			wa.fd[k] = -1;
		}
	}
	if (!wa.buf[i]) {
		memset(&d, 0, sizeof d);
		d.width = width;
		d.height = height;
		d.layers = 1;
		d.format = wa_format(fourcc);
		/* the composer's overlay where it can (no GPU composition pass), no CPU usage. UBWC asked (a raw writer
		   whose model bakes it: src/isa/adreno/present.lisp) is Qualcomm gralloc's private usage VENDOR_0
		   (PRIVATE_ALLOC_UBWC); what gralloc gave comes back in *MODIFIER, and the writer follows it */
		d.usage = AHARDWAREBUFFER_USAGE_GPU_COLOR_OUTPUT | AHARDWAREBUFFER_USAGE_GPU_SAMPLED_IMAGE |
			  AHARDWAREBUFFER_USAGE_COMPOSER_OVERLAY;
		if (asked == WA_MOD_QCOM_COMPRESSED)
			d.usage |= AHARDWAREBUFFER_USAGE_VENDOR_0;
		if (AHardwareBuffer_allocate(&d, &wa.buf[i]) != 0) {
			fprintf(stderr, "window: AHardwareBuffer_allocate %ux%u refused\n", width, height);
			return -1;
		}
		AHardwareBuffer_describe(wa.buf[i], &d);
		{
			int ubwc = 0;
			off_t bytes;
			wa.fd[i] = wa_dmabuf(wa.buf[i], &ubwc);
			if (wa.fd[i] < 0) {
				fprintf(stderr, "window: the buffer's dma-buf did not come through the socket\n");
				return -1;
			}
			bytes = lseek(wa.fd[i], 0, SEEK_END);
			wa.mod[i] = ubwc ? WA_MOD_QCOM_COMPRESSED : 0;
			wa.size[i] = bytes > 0 ? (uint64_t)bytes : 0;
			if ((ubwc != 0) != (asked != 0))
				fprintf(stderr, "window: android_sc: buffer %u of %ux%u asked %s, gralloc gave it %s\n",
					i, width, height, asked ? "UBWC" : "linear", ubwc ? "UBWC" : "linear");
		}
		wa.bw = width;
		wa.bh = height;
		wa.bfourcc = fourcc;
		wa.basked = asked;
		wa.bstride = d.stride * (fourcc == 0x36314752 ? 2u : 4u);
	}
	*fd = wa.fd[i];
	*stride = wa.bstride;
	*offset = 0;
	*modifier = wa.mod[i];
	*size = wa.size[i];
	return 0;
}

static void wa_complete(void *u, ASurfaceTransactionStats *st)
{
	struct wa_tx *tx = u;
	struct wa_session *s = tx->s;
	int cur = tx->cur;
	int prev = tx->prev;
	int f = ASurfaceTransactionStats_getPreviousReleaseFenceFd(st, s->sc);
	if (prev >= 0 && !atomic_load_explicit(&s->closing, memory_order_acquire)) {
		int old = atomic_exchange_explicit(&s->release_fd[prev], f, memory_order_acq_rel);
		if (old >= 0)
			close(old);
	} else if (f >= 0) {
		close(f);
	}
	if (prev >= 0 && prev != cur)
		wa_wake_dec(&s->inflight[prev]);
	wa_wake_dec(&s->inflight[cur]);
	wa_wake_dec(&s->total_inflight);
	if (atomic_fetch_sub_explicit(&s->refs, 1, memory_order_acq_rel) == 1)
		wa_session_free(s);
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
	struct wa_session *s = wa.session;
	(void)w;
	if (!s || i > 2)
		return -1;
	if (wa_wait_zero(&s->inflight[i]) != 0)
		return -1;
	return atomic_exchange_explicit(&s->release_fd[i], -1, memory_order_acq_rel);
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	struct wa_session *s = wa.session;
	ASurfaceTransaction *t;
	int prev, rel;
	(void)w;
	if (!s || !s->sc || i > 2 || !wa.buf[i]) {
		if (acquire_fence_fd >= 0)
			close(acquire_fence_fd);
		/* -2: the buffer is not there (never taken, or gone with the activity's surface): the caller takes it again */
		return i > 2 ? -1 : -2;
	}
	/* wait only if this slot still has a pending OnComplete when a caller skips win_scanout_release */
	if (wa_wait_zero(&s->inflight[i]) != 0) {
		if (acquire_fence_fd >= 0)
			close(acquire_fence_fd);
		return -1;
	}
	rel = atomic_exchange_explicit(&s->release_fd[i], -1, memory_order_acq_rel);
	if (rel >= 0)
		close(rel);
	t = ASurfaceTransaction_create();
	ASurfaceTransaction_setBuffer(t, s->sc, wa.buf[i], acquire_fence_fd);
	/* the buffer is the picture's size: the composer scales it into the window in its aspect (an overlay's
	   scaling, no pass of ours), the rest of the window the activity's own black */
	if (wa.width && wa.height && wa.bw && wa.bh) {
		uint32_t fr[4];
		ARect src = { 0, 0, (int32_t)wa.bw, (int32_t)wa.bh }, dst;
		win_fit_rect(wa.width, wa.height, wa.bw, wa.bh, fr);
		dst.left = (int32_t)fr[0];
		dst.top = (int32_t)fr[1];
		dst.right = (int32_t)(fr[0] + fr[2]);
		dst.bottom = (int32_t)(fr[1] + fr[3]);
		ASurfaceTransaction_setGeometry(t, s->sc, &src, &dst, ANATIVEWINDOW_TRANSFORM_IDENTITY);
		for (int k = 0; k < 4; k++)
			atomic_store_explicit(&ctil_android_app.pic_rect[k], fr[k], memory_order_relaxed);
	}
	ASurfaceTransaction_setVisibility(t, s->sc, ASURFACE_TRANSACTION_VISIBILITY_SHOW);
	if (wa.frame_ns && wa.period_ns)
		ASurfaceTransaction_setDesiredPresentTime(t, wa.frame_ns + wa.period_ns);
	prev = s->last_buf;
	s->tx[i].s = s;
	s->tx[i].cur = (int)i;
	s->tx[i].prev = prev;
	if (prev >= 0 && prev != (int)i)
		atomic_fetch_add_explicit(&s->inflight[prev], 1, memory_order_release);
	atomic_fetch_add_explicit(&s->inflight[i], 1, memory_order_release);
	atomic_fetch_add_explicit(&s->total_inflight, 1, memory_order_release);
	atomic_fetch_add_explicit(&s->refs, 1, memory_order_release);
	s->last_buf = (int)i;
	ASurfaceTransaction_setOnComplete(t, &s->tx[i], wa_complete);
	ASurfaceTransaction_apply(t);        /* issue: no wait */
	ASurfaceTransaction_delete(t);
	return -1;
}
#else
int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
	(void)w, (void)i, (void)width, (void)height, (void)fourcc, (void)fd, (void)stride, (void)offset;
	(void)modifier, (void)size;
	fprintf(stderr, "window: android_ndk has no scanout buffers (android_sc, API 29, has)\n");
	return -1;
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w, (void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return -1;
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return -1;
}
#endif

/* a GPU host's own dma-bufs shown with no WSI are x11_raw's (DRI3 + Present): on Android a raw GPU draws into the scanout buffers (win_scanout_get, android_sc) */
int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
	(void)w, (void)i, (void)fd, (void)width, (void)height, (void)stride, (void)offset, (void)fourcc, (void)modifier;
	fprintf(stderr, "window: on Android a raw GPU draws into the scanout buffers (win_scanout_get, android_sc)\n");
	return -1;
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w, (void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);  /* the back end's to close, refused or not (window.h) */
	return -1;
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return 1;
}
