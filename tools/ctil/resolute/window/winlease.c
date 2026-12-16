/* winlease.c - the wayland_lease window back end: a connector that the Wayland compositor leases to us
 * (wp_drm_lease_device_v1 [DRMLEASE]), driven by atomic KMS as android_kms drives its display (winkms.c, kmsat.c);
 * else, where the compositor leases nothing, wayland_raw's window (winwlraw.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * src/hostisa/window/wayland_lease.lisp: wayland_raw's ways, and the way `display', lease or toplevel, the solver's
 * from the facts (tools/wlprobe's :wl-drm-lease). A native build has the one way chosen, a constant: `toplevel'
 * compiles no KMS (winkms.c is left out, and no lease device is bound), and `lease' refuses a run whose compositor
 * offers no connector, or whose lease fails. A dynamic build chooses at the connect, and takes the toplevel when
 * the lease fails at the open, said once.
 *
 * One TU: winwlraw.c (the connection, its ways, the lease protocol of wllease.c, the toplevel) with its window
 * API renamed wlr_*, then winkms.c with WK_LEASE (the KMS path on the lease's fd) renamed wk_*, then each call of
 * the API sent to the way's. CTIL_N expands its argument, so a #define of the name renames the definition; the
 * static prototypes before them give the renamed functions internal linkage.
 *
 * The lease's run: the pump reads the connection, never waiting. A finished event (the compositor took the connector
 * back: an unplug, or its own need) closes the window (CTIL_WIN_EV_CLOSE), said once. Close: the lease destroyed
 * (the connector goes back to the compositor), the connection closed.
 *
 * Built only with XSPE_WINDOW_HOST=wayland_lease (CTIL_WINDOW_WAYLAND, CTIL_WINDOW_WAYLAND_LEASE), on Linux.
 */
#define _GNU_SOURCE
#include "window.h"   /* first: its declarations keep the API's own names */
#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
#endif

/* ---- the toplevel way, and the connection: winwlraw.c ---- */

static int CTIL_N(wlr_win_available)(void);
static int CTIL_N(wlr_win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags);
static void CTIL_N(wlr_win_close)(uint32_t w);
static uint32_t CTIL_N(wlr_win_pump)(void);
static uint32_t *CTIL_N(wlr_win_pic_begin)(uint32_t w, uint32_t width, uint32_t height);
static int CTIL_N(wlr_win_pic_show)(uint32_t w, uint32_t width, uint32_t height);
static void *CTIL_N(wlr_win_native)(uint32_t w, uint32_t what);
#ifndef CTIL_WINDOW_NO_VULKAN
static const char *const *CTIL_N(wlr_win_vk_extensions)(uint32_t *count);
#endif
#ifndef CTIL_WINDOW_NO_VULKAN
static int CTIL_N(wlr_win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface);
#endif
static int CTIL_N(wlr_win_dxgi_hwnd)(uint32_t w, void **out);
static int CTIL_N(wlr_win_metal_layer)(uint32_t w, void **out);
static int CTIL_N(wlr_win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc);
static int CTIL_N(wlr_win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
					  uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size);
static int CTIL_N(wlr_win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd);
static int CTIL_N(wlr_win_scanout_release)(uint32_t w, uint32_t i);
static int CTIL_N(wlr_win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
					    uint32_t offset, uint32_t fourcc, uint64_t modifier);
static int CTIL_N(wlr_win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd);
static int CTIL_N(wlr_win_dmabuf_idle)(uint32_t w, uint32_t i);
#define win_available wlr_win_available
#define win_open wlr_win_open
#define win_close wlr_win_close
#define win_pump wlr_win_pump
#define win_pic_begin wlr_win_pic_begin
#define win_pic_show wlr_win_pic_show
#define win_native wlr_win_native
#define win_vk_extensions wlr_win_vk_extensions
#define win_vk_surface wlr_win_vk_surface
#define win_dxgi_hwnd wlr_win_dxgi_hwnd
#define win_metal_layer wlr_win_metal_layer
#define win_dmabuf_present wlr_win_dmabuf_present
#define win_scanout_get wlr_win_scanout_get
#define win_scanout_show wlr_win_scanout_show
#define win_scanout_release wlr_win_scanout_release
#define win_dmabuf_import wlr_win_dmabuf_import
#define win_dmabuf_show wlr_win_dmabuf_show
#define win_dmabuf_idle wlr_win_dmabuf_idle
#include "winwlraw.c"
#undef win_available
#undef win_open
#undef win_close
#undef win_pump
#undef win_pic_begin
#undef win_pic_show
#undef win_native
#undef win_vk_extensions
#undef win_vk_surface
#undef win_dxgi_hwnd
#undef win_metal_layer
#undef win_dmabuf_present
#undef win_scanout_get
#undef win_scanout_show
#undef win_scanout_release
#undef win_dmabuf_import
#undef win_dmabuf_show
#undef win_dmabuf_idle

/* ---- the lease way: winkms.c on the lease's fd (not compiled where the build chose the toplevel) ---- */

#if WLE_CAN
static int CTIL_N(wk_win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags);
static void CTIL_N(wk_win_close)(uint32_t w);
static uint32_t CTIL_N(wk_win_pump)(void);
static uint32_t *CTIL_N(wk_win_pic_begin)(uint32_t w, uint32_t width, uint32_t height);
static int CTIL_N(wk_win_pic_show)(uint32_t w, uint32_t width, uint32_t height);
static void *CTIL_N(wk_win_native)(uint32_t w, uint32_t what);
#ifndef CTIL_WINDOW_NO_VULKAN
static const char *const *CTIL_N(wk_win_vk_extensions)(uint32_t *count);
#endif
#ifndef CTIL_WINDOW_NO_VULKAN
static int CTIL_N(wk_win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface);
#endif
static int CTIL_N(wk_win_dxgi_hwnd)(uint32_t w, void **out);
static int CTIL_N(wk_win_metal_layer)(uint32_t w, void **out);
static int CTIL_N(wk_win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc);
static int CTIL_N(wk_win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
					  uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size);
static int CTIL_N(wk_win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd);
static int CTIL_N(wk_win_scanout_release)(uint32_t w, uint32_t i);
static int CTIL_N(wk_win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
					    uint32_t offset, uint32_t fourcc, uint64_t modifier);
static int CTIL_N(wk_win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd);
static int CTIL_N(wk_win_dmabuf_idle)(uint32_t w, uint32_t i);
#define win_open wk_win_open
#define win_close wk_win_close
#define win_pump wk_win_pump
#define win_pic_begin wk_win_pic_begin
#define win_pic_show wk_win_pic_show
#define win_native wk_win_native
#define win_vk_extensions wk_win_vk_extensions
#define win_vk_surface wk_win_vk_surface
#define win_dxgi_hwnd wk_win_dxgi_hwnd
#define win_metal_layer wk_win_metal_layer
#define win_dmabuf_present wk_win_dmabuf_present
#define win_scanout_get wk_win_scanout_get
#define win_scanout_show wk_win_scanout_show
#define win_scanout_release wk_win_scanout_release
#define win_dmabuf_import wk_win_dmabuf_import
#define win_dmabuf_show wk_win_dmabuf_show
#define win_dmabuf_idle wk_win_dmabuf_idle
#define WK_LEASE 1
#include "winkms.c"
#undef win_available
#undef win_open
#undef win_close
#undef win_pump
#undef win_pic_begin
#undef win_pic_show
#undef win_native
#undef win_vk_extensions
#undef win_vk_surface
#undef win_dxgi_hwnd
#undef win_metal_layer
#undef win_dmabuf_present
#undef win_scanout_get
#undef win_scanout_show
#undef win_scanout_release
#undef win_dmabuf_import
#undef win_dmabuf_show
#undef win_dmabuf_idle
#endif

/* ---- the API: each call to the way's ---- */

int CTIL_N(win_available)(void)
{
	return CTIL_N(wlr_win_available)();
}

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	if (!CTIL_N(wlr_win_available)()) {
		if (!failed)
			fprintf(stderr, "window: no Wayland compositor (WAYLAND_DISPLAY: %s)\n",
				getenv("WAYLAND_DISPLAY") ? getenv("WAYLAND_DISPLAY") : "unset");
		return -1;
	}
#if WLE_CAN
	if (WLE_ON) {
		if (CTIL_N(wk_win_open)(w, width, height, flags) == 0)
			return 0;
		/* the lease failed (said, and ended): the build's way refused, the run's the toplevel */
		if (HOSTISA_WAYLAND_LEASE_DISPLAY) {
			disconnect();
			return -1;
		}
		way_display = HC_WAYLAND_LEASE_DISPLAY_TOPLEVEL;
		fprintf(stderr, "window: wayland_lease: no lease: the picture goes to a window of the compositor (the "
			"toplevel way)\n");
	}
#endif
	return CTIL_N(wlr_win_open)(w, width, height, flags);
}

void CTIL_N(win_close)(uint32_t w)
{
#if WLE_CAN
	if (WLE_ON) {
		if (wk.opened) {
			CTIL_N(wk_win_close)(w);   /* the buffers, the lease's fd, the lease (wle_end) */
			disconnect();
		}
		return;
	}
#endif
	CTIL_N(wlr_win_close)(w);
}

uint32_t CTIL_N(win_pump)(void)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_pump)();
#endif
	return CTIL_N(wlr_win_pump)();
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_pic_begin)(w, width, height);
#endif
	return CTIL_N(wlr_win_pic_begin)(w, width, height);
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_pic_show)(w, width, height);
#endif
	return CTIL_N(wlr_win_pic_show)(w, width, height);
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_native)(w, what);
#endif
	return CTIL_N(wlr_win_native)(w, what);
}

#ifndef CTIL_WINDOW_NO_VULKAN
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_vk_extensions)(count);
#endif
	return CTIL_N(wlr_win_vk_extensions)(count);
}
#endif

#ifndef CTIL_WINDOW_NO_VULKAN
int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_vk_surface)(w, instance, surface);
#endif
	return CTIL_N(wlr_win_vk_surface)(w, instance, surface);
}
#endif

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_dxgi_hwnd)(w, out);
#endif
	return CTIL_N(wlr_win_dxgi_hwnd)(w, out);
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_metal_layer)(w, out);
#endif
	return CTIL_N(wlr_win_metal_layer)(w, out);
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_dmabuf_present)(w, fd, width, height, stride, fourcc);
#endif
	return CTIL_N(wlr_win_dmabuf_present)(w, fd, width, height, stride, fourcc);
}

int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
					  uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_scanout_get)(w, i, width, height, fourcc, fd, stride, offset, modifier, size);
#endif
	return CTIL_N(wlr_win_scanout_get)(w, i, width, height, fourcc, fd, stride, offset, modifier, size);
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_scanout_show)(w, i, acquire_fence_fd);
#endif
	return CTIL_N(wlr_win_scanout_show)(w, i, acquire_fence_fd);
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_scanout_release)(w, i);
#endif
	return CTIL_N(wlr_win_scanout_release)(w, i);
}

int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
					    uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_dmabuf_import)(w, i, fd, width, height, stride, offset, fourcc, modifier);
#endif
	return CTIL_N(wlr_win_dmabuf_import)(w, i, fd, width, height, stride, offset, fourcc, modifier);
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_dmabuf_show)(w, i, acquire_fence_fd);
#endif
	return CTIL_N(wlr_win_dmabuf_show)(w, i, acquire_fence_fd);
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
#if WLE_CAN
	if (WLE_ON)
		return CTIL_N(wk_win_dmabuf_idle)(w, i);
#endif
	return CTIL_N(wlr_win_dmabuf_idle)(w, i);
}
