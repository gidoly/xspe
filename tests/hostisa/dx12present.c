/* dx12present.c - live Windows RTX 4090 / D3D12 Debug Layer test for DXGI swapchain + HOSTISA_DX12_* wiring.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled in three configurations by dx12present.cmake (-std=c99 -Wall -Wextra -Werror):
 *   1. dynamic (win_raw, HOSTISA_DX12_* = 0): opens DX12 window, tests FIFO / MAILBOX / IMMEDIATE (ALLOW_TEARING),
 *      waitable swapchain, win_dxgi_swapchain/win_dxgi_presented -> frame_vblank & frame_crtc, B8G8R8A8 + resize/rect,
 *      with Win32 framewait pacing and 0 D3D12 debug errors.
 *   2. baked floor (win_raw, VSYNC + FENCE_POLL + PACE): verifies baked HOSTISA_DX12_* choices disable tearing,
 *      waitable object, and swapchain frame-stats attachment safely, with 0 D3D12 debug errors.
 *   3. win_gdi (CTIL_WINDOW_GDI): verifies windowed open (mode=1) refuses cleanly (-2) while headless (mode=2) works
 *      with 0 D3D12 debug errors.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "dx12.h"
#include "window.h"

static const char *test_setting(const char *name)
{
	(void)name;
	return NULL;
}
#define CTIL_FRAME_SETTING(name) test_setting(name)
uint64_t CTIL_N(host_real_usec)(void);

#include "framewait.h"

uint64_t CTIL_N(host_real_usec)(void)
{
	static uint64_t start;
	uint64_t us = hf_now() / 1000u;
	if (!start)
		start = us - 1u;
	return us - start;
}

void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "trap: %s at %s\n", what ? what : "", where ? where : "");
	abort();
}

static int failed;
#define CHECK(cond, ...) do { if (!(cond)) { printf("FAIL %s:%d: ", __FILE__, __LINE__); \
	printf(__VA_ARGS__); printf("\n"); failed++; } } while (0)

#ifndef TEST_VARIANT
#define TEST_VARIANT "dynamic"
#endif

#ifndef CTIL_WINDOW_GDI
static void run_present_frames(uint32_t img, uint32_t want_mode, int count)
{
	int i;
	CTIL_N(host_win_want)(0, CTIL_WIN_WANT_PRESENT, want_mode);
	CTIL_N(host_dx12p_poll)();
	for (i = 0; i < count; i++) {
		uint64_t due = CTIL_N(host_real_usec)() + 4000u;
		CTIL_N(host_frame_wait)(due);
		CTIL_N(host_dx12p_frame_begin)();
		CHECK(CTIL_N(host_dx12p_frame_end)(img) == 0, "frame_end failed (mode %u iter %d)", want_mode, i);
		CTIL_N(host_dx12p_poll)();
	}
}
#endif

int main(void)
{
	setvbuf(stdout, NULL, _IONBF, 0);
	printf("dx12present [%s]\n", TEST_VARIANT);

#ifdef CTIL_WINDOW_GDI
	{
		Dx12ClearValue cv;
		uint32_t img;
		CHECK(CTIL_N(host_dx12p_open)(64, 64, 1) == -2, "win_gdi windowed open must refuse with -2");
		CHECK(CTIL_N(host_dx12p_open)(64, 64, 2) == 0, "win_gdi headless open failed");
		memset(&cv, 0, sizeof cv);
		cv.format = DX12_FORMAT_R8G8B8A8_UNORM;
		cv.color[0] = 0.2f;
		cv.color[1] = 0.4f;
		cv.color[2] = 0.8f;
		cv.color[3] = 1.0f;
		img = CTIL_N(host_dx12p_image_clear)(64, 64, DX12_FORMAT_R8G8B8A8_UNORM, &cv);
		CHECK(img != 0, "headless image create failed");
		CTIL_N(host_dx12p_frame_begin)();
		CHECK(CTIL_N(host_dx12p_frame_end)(img) == 0, "headless frame_end failed");
		CTIL_N(host_dx12p_image_free)(img);
		CHECK(CTIL_N(host_dx12p_debug_errors)() == 0, "debug layer reported errors");
		CTIL_N(host_dx12p_close)();
		printf("dx12present [%s]: ok\n", TEST_VARIANT);
		return failed ? 1 : 0;
	}
#else
	{
		Dx12ClearValue cv_rgba, cv_bgra;
		uint32_t img_rgba, img_bgra;

		CHECK(CTIL_N(host_dx12p_open)(320, 240, 1) == 0, "windowed host_dx12p_open failed");
		if (failed)
			return 1;
		printf("adapter: %s\n", CTIL_N(host_dx12p_adapter_name)());
		CHECK(CTIL_N(host_frame_on)() == 1, "host_frame_on must be 1");
		CHECK(CTIL_N(host_dx12p_surface_size)() == (320u | (240u << 16)), "unexpected surface size");

		CTIL_N(host_dx12p_title_fact)(1);
		CTIL_N(host_dx12p_title)(0);
		CTIL_N(host_dx12p_video_mode)(320, 240);

		memset(&cv_rgba, 0, sizeof cv_rgba);
		cv_rgba.format = DX12_FORMAT_R8G8B8A8_UNORM;
		cv_rgba.color[0] = 0.1f;
		cv_rgba.color[1] = 0.7f;
		cv_rgba.color[2] = 0.3f;
		cv_rgba.color[3] = 1.0f;
		img_rgba = CTIL_N(host_dx12p_image_clear)(320, 240, DX12_FORMAT_R8G8B8A8_UNORM, &cv_rgba);
		CHECK(img_rgba != 0, "RGBA8 image creation failed");

		memset(&cv_bgra, 0, sizeof cv_bgra);
		cv_bgra.format = DX12_FORMAT_B8G8R8A8_UNORM;
		cv_bgra.color[0] = 0.2f;
		cv_bgra.color[1] = 0.5f;
		cv_bgra.color[2] = 0.9f;
		cv_bgra.color[3] = 1.0f;
		img_bgra = CTIL_N(host_dx12p_image_clear)(160, 120, DX12_FORMAT_B8G8R8A8_UNORM, &cv_bgra);
		CHECK(img_bgra != 0, "BGRA8 image creation failed");

		run_present_frames(img_rgba, CTIL_WIN_FIFO, 6);
		run_present_frames(img_rgba, CTIL_WIN_MAILBOX, 4);
		run_present_frames(img_rgba, CTIL_WIN_IMMEDIATE, 4);

		/* Exercise BGRA8 ResizeBuffers format switch + subrect copy path */
		CTIL_N(host_dx12p_show_rect)(16, 16, 160, 120);
		run_present_frames(img_bgra, CTIL_WIN_FIFO, 3);
		CTIL_N(host_dx12p_show_rect)(0, 0, 0, 0);
		run_present_frames(0, CTIL_WIN_FIFO, 2);

#if defined(TEST_BAKED_FLOOR)
		CHECK(HF.nstamp == 0, "baked floor PACE anchor must not record frame_vblank stamps");
		CHECK(CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_VSYNC) == 0,
		      "baked floor must not attach DXGI frame stats");
#else
		{
			uint64_t vsync_ns = CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_VSYNC);
			int k;

			for (k = 0; k < 30 && (HF.nstamp == 0 || vsync_ns == 0); k++) {
				CTIL_N(host_dx12p_frame_begin)();
				CHECK(CTIL_N(host_dx12p_frame_end)(img_rgba) == 0,
				      "vblank settle frame_end failed");
				CTIL_N(host_dx12p_poll)();
				Sleep(16);
				vsync_ns = CTIL_N(host_win_stamp)(0, CTIL_WIN_STAMP_VSYNC);
			}
			printf("stamps=%u period=%llu ns crtc_said=%d row=%d vsync=%llu ns\n",
			       (unsigned)HF.nstamp, (unsigned long long)HF.period, HF.crtc_said, HF.row,
			       (unsigned long long)vsync_ns);
			CHECK(HF.crtc_said == 1, "frame_crtc must be reported");
			CHECK(HF.nstamp > 0 && vsync_ns > 0,
			      "DXGI GetFrameStatistics must stamp frame_vblank/win_vsync");
		}
#endif

		CTIL_N(host_dx12p_image_free)(img_bgra);
		CTIL_N(host_dx12p_image_free)(img_rgba);
		CHECK(CTIL_N(host_dx12p_debug_errors)() == 0, "D3D12 debug layer reported errors");
		CTIL_N(host_dx12p_close)();
		printf("dx12present [%s]: ok\n", TEST_VARIANT);
		return failed ? 1 : 0;
	}
#endif
}
