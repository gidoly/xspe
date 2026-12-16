/* winkms.c - the window back ends of a rooted Android device, the display itself (XSPE_WINDOW_HOST=android_kms,
 * android_fbdev; docs/window.md, docs/android.md "Window"): no SurfaceFlinger (stop it first: adb shell stop), the
 * kernel's display device as window 0, full screen.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * android_kms (API 21 and later, a kernel with atomic KMS): /dev/dri/card0 (KIT_DRM_DEV) through the DRM ioctls,
 * no libdrm [LINUX-KMS], by kmsat.c's core (shared with wayland_lease's leased connector). The first connected connector, its preferred mode, its CRTC and that CRTC's primary plane.
 * Three dumb buffers in XB24 (R G B X bytes, the pictures' order: window.h's CTIL_WIN_PIC) are the pictures and the
 * scanout buffers both: win_scanout_get exports buffer I as a dma-buf (PRIME), which a raw GPU host imports; a show
 * is one atomic commit of the plane's FB_ID, DRM_MODE_ATOMIC_NONBLOCK | DRM_MODE_PAGE_FLIP_EVENT, with the GPU's
 * acquire fence as the plane's IN_FENCE_FD and the CRTC's OUT_FENCE_PTR as the release fence of the buffer it
 * replaces.
 *
 * The command ISA (docs/hostisa.md): issue = the atomic commit (no wait), poll = the flip event read from the DRM
 * fd in the pump (its time the vsync stamp), wait = none here: a commit while one is pending is refused by the
 * kernel (EBUSY), and the show then waits for the flip event (poll on the fd, a frame at most), its one blocking
 * point.
 *
 * android_fbdev (every level): /dev/graphics/fb0 (KIT_FB_DEV, else /dev/fb0) mapped; its virtual height twice the
 * visible one where the driver gives it, the pictures then the two halves, shown by FBIOPAN_DISPLAY (which waits
 * for the vsync on most drivers: the blocking point); else one buffer written in place. No scanout buffers.
 *
 * wayland_lease (winlease.c, which includes this file with WK_LEASE): the KMS path of android_kms on the fd of a
 * connector leased from the Wayland compositor, not on a card that we open.
 *
 * Built only with XSPE_WINDOW_HOST=android_kms or android_fbdev (CTIL_WINDOW_ANDROID, and CTIL_WINDOW_ANDROID_KMS
 * or CTIL_WINDOW_ANDROID_FBDEV), or wayland_lease.
 */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "window.h"

/* WK_KMS: the display through atomic KMS (android_kms, or a leased connector) */
#if defined(CTIL_WINDOW_ANDROID_KMS) || defined(WK_LEASE)
#define WK_KMS 1
#define WK_WHO (WK_LEASE_ON ? "wayland_lease" : "android_kms")
#else
#define WK_KMS 0
#endif
#ifdef WK_LEASE
#define WK_LEASE_ON 1
#else
#define WK_LEASE_ON 0
#endif

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>

#if WK_KMS
#include "kmsat.c"
#else
#include <linux/fb.h>
#endif

#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
#endif

enum { WK_BUFS = 3 };

static struct {
	int fd, opened;
	uint32_t width, height, refresh_mhz;
	uint8_t *map[WK_BUFS];
	size_t size[WK_BUFS];
	uint32_t pitch, next;
#if WK_KMS
	struct kmsat km;     /* the display (its fd is FD); the maps above are its buffers' */
#else
	struct fb_var_screeninfo var;
	int pages;
#endif
} wk = { .fd = -1 };

#if !WK_LEASE_ON
/* (the lease's clock and its compositor are winwlraw.c's: winlease.c) */
uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static const char *wk_dev(void)
{
	const char *d = getenv(CTIL_ENV(
#if WK_KMS
		"DRM_DEV"
#else
		"FB_DEV"
#endif
		));
	if (d && *d)
		return d;
#if WK_KMS
	return "/dev/dri/card0";
#else
	return access("/dev/graphics/fb0", F_OK) == 0 ? "/dev/graphics/fb0" : "/dev/fb0";
#endif
}

int CTIL_N(win_available)(void)
{
	return access(wk_dev(), R_OK | W_OK) == 0;
}
#endif

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint64_t ns = CTIL_N(win_now_ns)();
	(void)width, (void)height, (void)flags;
	if (CTIL_WIN_I(w) != 0) {
		fprintf(stderr, "window: the display is one window\n");
		return -1;
	}
	if (wk.opened)
		return 0;
#if WK_LEASE_ON
	{
		uint32_t conn = 0;
		if ((wk.fd = wle_lease(&conn)) < 0) {
			wle_end();
			return -1;
		}
		memset(&wk.km, 0, sizeof wk.km);
		wk.km.fd = wk.fd;
		wk.km.who = WK_WHO;
		if (kms_find(&wk.km, conn) != 0 || kms_buffers(&wk.km, WK_BUFS) != 0) {
			kms_free(&wk.km);
			wle_end();
			wk.fd = -1;
			return -1;
		}
		fprintf(stderr, "window: wayland_lease: connector %s leased (%ux%u, %u.%03u Hz)\n", wle.name, wk.km.width,
			wk.km.height, wk.km.refresh_mhz / 1000, wk.km.refresh_mhz % 1000);
	}
#else
	if ((wk.fd = open(wk_dev(), O_RDWR | O_CLOEXEC)) < 0) {
		fprintf(stderr, "window: %s: %s (root, and SurfaceFlinger stopped: adb shell stop)\n", wk_dev(),
			strerror(errno));
		return -1;
	}
#endif
#if WK_KMS
#if !WK_LEASE_ON
	memset(&wk.km, 0, sizeof wk.km);
	wk.km.fd = wk.fd;
	wk.km.who = WK_WHO;
	if (kms_find(&wk.km, 0) != 0 || kms_buffers(&wk.km, WK_BUFS) != 0) {
		kms_free(&wk.km);
		wk.fd = -1;
		return -1;
	}
#endif
	{
		uint32_t k;
		wk.width = wk.km.width;
		wk.height = wk.km.height;
		wk.refresh_mhz = wk.km.refresh_mhz;
		wk.pitch = wk.km.pitch;
		for (k = 0; k < WK_BUFS; k++)
			wk.map[k] = wk.km.map[k];
	}
#else
	{
		struct fb_fix_screeninfo fix;
		if (ioctl(wk.fd, FBIOGET_VSCREENINFO, &wk.var) != 0 || ioctl(wk.fd, FBIOGET_FSCREENINFO, &fix) != 0) {
			fprintf(stderr, "window: %s: not a framebuffer\n", wk_dev());
			close(wk.fd);
			wk.fd = -1;
			return -1;
		}
		/* 32 bits, R G B in the low three bytes (the pictures' order), asked for; two pages where it takes them */
		wk.var.bits_per_pixel = 32;
		wk.var.red.offset = 0;
		wk.var.green.offset = 8;
		wk.var.blue.offset = 16;
		wk.var.red.length = wk.var.green.length = wk.var.blue.length = 8;
		wk.var.yres_virtual = wk.var.yres * 2;
		wk.var.activate = FB_ACTIVATE_NOW;
		if (ioctl(wk.fd, FBIOPUT_VSCREENINFO, &wk.var) != 0) {
			wk.var.yres_virtual = wk.var.yres;
			ioctl(wk.fd, FBIOPUT_VSCREENINFO, &wk.var);
		}
		ioctl(wk.fd, FBIOGET_VSCREENINFO, &wk.var);
		ioctl(wk.fd, FBIOGET_FSCREENINFO, &fix);
		wk.width = wk.var.xres;
		wk.height = wk.var.yres;
		wk.pitch = fix.line_length;
		wk.pages = wk.var.yres_virtual >= 2 * wk.var.yres ? 2 : 1;
		wk.size[0] = (size_t)fix.line_length * wk.var.yres_virtual;
		wk.map[0] = mmap(NULL, wk.size[0], PROT_READ | PROT_WRITE, MAP_SHARED, wk.fd, 0);
		if (wk.map[0] == MAP_FAILED || wk.var.bits_per_pixel != 32 || wk.var.red.offset != 0 ||
		    wk.var.blue.offset != 16) {
			fprintf(stderr, "window: %s: no 32-bit R G B X mode (%u bits, red at %u)\n", wk_dev(),
				wk.var.bits_per_pixel, wk.var.red.offset);
			if (wk.map[0] != MAP_FAILED)
				munmap(wk.map[0], wk.size[0]);
			wk.map[0] = NULL;
			close(wk.fd);
			wk.fd = -1;
			return -1;
		}
		{
			uint64_t pix = (uint64_t)(wk.var.left_margin + wk.var.right_margin + wk.var.hsync_len + wk.var.xres) *
				       (wk.var.upper_margin + wk.var.lower_margin + wk.var.vsync_len + wk.var.yres) *
				       wk.var.pixclock;
			wk.refresh_mhz = pix ? (uint32_t)(1000000000000000000ull / pix) : 60000;
		}
	}
#endif
	CTIL_N(win_reset)(0);
	CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, (wk.width & 0xFFFF) | wk.height << 16, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_REFRESH, wk.refresh_mhz, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_MODE, CTIL_WIN_FULLSCREEN, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_FOCUS, 1, ns);
	CTIL_N(win_store32)(&CTIL_N(win).flags[0], CTIL_N(win).flags[0] | CTIL_WIN_OPEN);
	wk.opened = 1;
	return 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	uint32_t k;
	(void)w;
	if (!wk.opened)
		return;
#if WK_KMS
	(void)k;
	kms_free(&wk.km);    /* the buffers, their maps, the fd */
#if WK_LEASE_ON
	wle_end();           /* the lease destroyed: the connector back to the compositor */
#endif
#else
	for (k = 0; k < WK_BUFS; k++)
		if (wk.map[k])
			munmap(wk.map[k], wk.size[k]);
	close(wk.fd);
#endif
	memset(&wk, 0, sizeof wk);
	wk.fd = -1;
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head;
	CTIL_N(win_note_injected)();
#if WK_KMS
	if (wk.opened) {
		uint64_t seen = wk.km.stamp_ns;
		kms_events(&wk.km, 0);   /* poll: the flip and sequence events, never waited for here */
		if (wk.km.stamp_ns != seen)
			CTIL_N(win_vsync)(0, wk.km.stamp_ns, wk.km.stamp_seq);
		/* no flip coming (a picture held): the next vblank's sequence event asked, so that the stamps go on */
		if (!wk.km.pending)
			kms_queue_vblank(&wk.km);
	}
#if WK_LEASE_ON
	if (wk.opened && wle_pump())
		CTIL_N(win_note)(0, CTIL_WIN_EV_CLOSE, 0, CTIL_N(win_now_ns)());
#endif
#endif
	return s->head - head;
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	(void)w;
	/* the pictures are the display's size: the screen resolute scales into them */
	if (!wk.opened || width != wk.width || height != wk.height || wk.pitch != width * 4)
		return NULL;
#if WK_KMS
	return (uint32_t *)wk.map[wk.next];
#else
	return (uint32_t *)(wk.map[0] + (size_t)wk.pitch * wk.height * (wk.pages == 2 ? wk.next : 0));
#endif
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t k = wk.next;
	(void)w, (void)width, (void)height;
	if (!wk.opened)
		return -1;
#if WK_KMS
	if (kms_commit(&wk.km, k, -1, NULL) != 0)
		return -1;
	wk.next = (k + 1) % WK_BUFS;
	return 0;
#else
	if (wk.pages == 2) {
		wk.var.yoffset = k * wk.height;
		wk.var.activate = FB_ACTIVATE_VBL;
		if (ioctl(wk.fd, FBIOPAN_DISPLAY, &wk.var) != 0)
			return -1;
		wk.next = k ^ 1;
	}
	return 0;
#endif
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	(void)w, (void)what;
	return NULL;
}

#ifndef CTIL_WINDOW_NO_VULKAN
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	*count = 0;
	return NULL;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	(void)w, (void)instance, (void)surface;
	fprintf(stderr, "window: the display's own back ends have no Vulkan surface (a raw GPU, or the picture)\n");
	return -1;
}
#endif

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
	(void)w, (void)out;
	return -1;
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w, (void)out;
	return -1;
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w, (void)fd, (void)width, (void)height, (void)stride, (void)fourcc;
	fprintf(stderr, "window: the display's buffers are the scanout buffers (win_scanout_get)\n");
	return -1;
}

int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
	(void)w;
#if WK_KMS
	if (!wk.opened || i >= WK_BUFS || width != wk.width || height != wk.height || fourcc != KMS_FOURCC) {
		fprintf(stderr, "window: %s: buffer %u is the display's size (%ux%u) in %s only\n", WK_WHO, i, wk.width,
			wk.height, KMS_FOURCC == 0x34325258u ? "XR24" : "XB24");
		return -1;
	}
	if (wk.km.prime[i] < 0) {
		struct drm_prime_handle ph = { wk.km.handle[i], DRM_CLOEXEC | DRM_RDWR, -1 };
		if (kms_io(&wk.km, DRM_IOCTL_PRIME_HANDLE_TO_FD, &ph) != 0)
			return kms_fail(&wk.km, "PRIME_HANDLE_TO_FD");
		wk.km.prime[i] = ph.fd;
	}
	if (*modifier != 0)
		fprintf(stderr, "window: android_kms: buffer %u asked in layout %016llx, a dumb buffer is linear (0)\n",
			i, (unsigned long long)*modifier);
	*fd = wk.km.prime[i];
	*stride = wk.pitch;
	*offset = 0;
	*modifier = 0;
	*size = wk.size[i];
	return 0;
#else
	(void)i, (void)width, (void)height, (void)fourcc, (void)fd, (void)stride, (void)offset;
	(void)modifier, (void)size;
	fprintf(stderr, "window: android_fbdev has no scanout buffers (android_kms has)\n");
	return -1;
#endif
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
#if WK_KMS
	{
		int release = -1;
		if (!wk.opened || i >= WK_BUFS || kms_commit(&wk.km, i, acquire_fence_fd, wk.km.c_out_fence ? &release : NULL) != 0)
			return -1;
		return release;
	}
#else
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return -1;
#endif
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return -1;
}

/* a GPU host's own dma-bufs shown with no WSI are x11_raw's (DRI3 + Present): the display's buffers are the scanout buffers (win_scanout_get) */
int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
	(void)w, (void)i, (void)fd, (void)width, (void)height, (void)stride, (void)offset, (void)fourcc, (void)modifier;
	fprintf(stderr, "window: the display's buffers are the scanout buffers (win_scanout_get)\n");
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
