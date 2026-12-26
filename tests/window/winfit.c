/* winfit.c - winfit.h's rectangle and buffer held to cases a phone shows, and to what any size must keep.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The cases: a 16:9 picture in a landscape phone (bars left and right), in the same phone in portrait (bars above
 * and below), in a 16:9 window (none), a window not given yet. Then every window and picture size of a grid: the
 * rectangle inside the window, touching two opposite sides, its aspect the picture's to a pixel; the buffer holding
 * the picture whole, its aspect the window's to a pixel. Prints each case and "winfit: PASS".
 */
#include <stdio.h>
#include <stdlib.h>
#include "winfit.h"
#include "window.h"

static int fails;

static void want_i32(const char *what, int32_t a, int32_t b, int32_t ea, int32_t eb)
{
	int ok = a == ea && b == eb;
	printf("%s: %d %d%s\n", what, a, b, ok ? "" : " (wrong)");
	fails += !ok;
}

static void want_u32(const char *what, uint32_t a, uint32_t b, uint32_t ea, uint32_t eb)
{
	int ok = a == ea && b == eb;
	printf("%s: %u %u%s\n", what, a, b, ok ? "" : " (wrong)");
	fails += !ok;
}

static void want(const char *what, const uint32_t *got, uint32_t a, uint32_t b, uint32_t c, uint32_t d)
{
	int ok = got[0] == a && got[1] == b && got[2] == c && got[3] == d;
	printf("%s: %u %u %u %u%s\n", what, got[0], got[1], got[2], got[3], ok ? "" : " (wrong)");
	fails += !ok;
}

static int64_t absd(int64_t x) { return x < 0 ? -x : x; }

int main(void)
{
	uint32_t r[4], b[4];
	win_fit_rect(2400, 1080, 1280, 720, r);
	want("rect, landscape phone", r, 240, 0, 1920, 1080);
	win_fit_buffer(2400, 1080, 1280, 720, b);
	want("buffer, landscape phone", b, 1600, 720, 160, 0);
	win_fit_rect(1080, 2400, 1280, 720, r);
	want("rect, portrait phone", r, 0, 896, 1080, 607);
	win_fit_buffer(1080, 2400, 1280, 720, b);
	want("buffer, portrait phone", b, 1280, 2845, 0, 1062);
	win_fit_rect(1920, 1080, 1280, 720, r);
	want("rect, a 16:9 window", r, 0, 0, 1920, 1080);
	win_fit_buffer(1920, 1080, 1280, 720, b);
	want("buffer, a 16:9 window", b, 1280, 720, 0, 0);
	win_fit_rect(0, 0, 1280, 720, r);
	want("rect, no window yet", r, 0, 0, 0, 0);
	win_fit_buffer(0, 0, 1280, 720, b);
	want("buffer, no window yet", b, 1280, 720, 0, 0);
	for (uint32_t ww = 100; ww <= 3000; ww += 97)
		for (uint32_t wh = 100; wh <= 3000; wh += 89)
			for (uint32_t pw = 160; pw <= 1920; pw += 160)
				for (uint32_t ph = 120; ph <= 1080; ph += 120) {
					win_fit_rect(ww, wh, pw, ph, r);
					win_fit_buffer(ww, wh, pw, ph, b);
					int bad = r[0] + r[2] > ww || r[1] + r[3] > wh || (r[2] != ww && r[3] != wh) ||
						  absd((int64_t)r[2] * ph - (int64_t)r[3] * pw) > (int64_t)(pw > ph ? pw : ph) ||
						  b[0] < pw || b[1] < ph || b[2] + pw > b[0] || b[3] + ph > b[1] ||
						  absd((int64_t)b[0] * wh - (int64_t)b[1] * ww) > (int64_t)(ww > wh ? ww : wh);
					if (bad && fails < 8)
						printf("window %ux%u, picture %ux%u: rect %u %u %u %u, buffer %u %u %u %u (wrong)\n", ww,
						       wh, pw, ph, r[0], r[1], r[2], r[3], b[0], b[1], b[2], b[3]);
					fails += bad;
				}
	{
		uint32_t cw = 0, ch = 0;
		int32_t px = 0, py = 0;
		/* Client + Win32 frame chrome (16x39) held to 1920x1040 work area, 16:9 aspect kept. */
		ctil_win_fit_client_in_work_area(1920, 1080, 1920, 1040, 16, 39, &cw, &ch);
		want_u32("fit 16:9 with chrome in 1920x1040", cw, ch, 1779, 1001);
		/* Fits without scaling when outer size <= work area. */
		ctil_win_fit_client_in_work_area(1280, 720, 1920, 1040, 16, 39, &cw, &ch);
		want_u32("fit 1280x720 with chrome in 1920x1040", cw, ch, 1280, 720);
		/* Width-limited ultrawide with chrome. */
		ctil_win_fit_client_in_work_area(2560, 1080, 1920, 1040, 16, 39, &cw, &ch);
		want_u32("fit 2560x1080 with chrome in 1920x1040", cw, ch, 1904, 803);
		/* Unknown work area (0x0) leaves size unchanged. */
		ctil_win_fit_client_in_work_area(1920, 1080, 0, 0, 16, 39, &cw, &ch);
		want_u32("fit with unknown work area", cw, ch, 1920, 1080);
		/* Degenerate work area smaller than chrome clamps to 1x1 without underflow. */
		ctil_win_fit_client_in_work_area(640, 480, 10, 20, 16, 39, &cw, &ch);
		want_u32("fit degenerate tiny work area", cw, ch, 1, 1);

		/* Placement after programmatic resize: unmoved -> re-centred; moved -> kept if inside, clamped if out. */
		ctil_win_place_in_work_area(0, 0, 1920, 1040, 760, 400, 1296, 759, 0, &px, &py);
		want_i32("place unmoved grown window", px, py, 312, 140);
		ctil_win_place_in_work_area(0, 0, 1920, 1040, 100, 100, 800, 600, 1, &px, &py);
		want_i32("place moved window still inside", px, py, 100, 100);
		ctil_win_place_in_work_area(0, 0, 1920, 1040, 1400, 700, 800, 600, 1, &px, &py);
		want_i32("place moved window clamped bottom-right", px, py, 1120, 440);
		ctil_win_place_in_work_area(0, 0, 1920, 1040, -50, -10, 800, 600, 1, &px, &py);
		want_i32("place moved window clamped top-left", px, py, 0, 0);
		ctil_win_place_in_work_area(-1920, 0, 0, 1080, -500, 600, 800, 600, 1, &px, &py);
		want_i32("place moved window negative monitor", px, py, -800, 480);
		ctil_win_place_in_work_area(100, 50, 900, 650, 400, 300, 1280, 720, 1, &px, &py);
		want_i32("place moved oversized window clamp", px, py, 100, 50);

		/* Multi-monitor _NET_WORKAREA clipped to one monitor (two 1920x1080 monitors + 40px bottom panel). */
		{
			int32_t cl = 0, ct = 0, cr = 0, cb = 0;
			ctil_win_clip_work_area(0, 0, 1920, 1080, 0, 0, 3840, 1040, &cl, &ct, &cr, &cb);
			want_i32("clip dual-mon workarea left origin", cl, ct, 0, 0);
			want_i32("clip dual-mon workarea left extent", cr, cb, 1920, 1040);
			ctil_win_place_in_work_area(cl, ct, cr, cb, 0, 0, 1288, 759, 0, &px, &py);
			want_i32("place unmoved on left monitor", px, py, 316, 140);

			ctil_win_clip_work_area(1920, 0, 3840, 1080, 0, 0, 3840, 1040, &cl, &ct, &cr, &cb);
			want_i32("clip dual-mon workarea right origin", cl, ct, 1920, 0);
			want_i32("clip dual-mon workarea right extent", cr, cb, 3840, 1040);
			ctil_win_place_in_work_area(cl, ct, cr, cb, 1920, 0, 1288, 759, 0, &px, &py);
			want_i32("place unmoved on right monitor", px, py, 2236, 140);

			/* Disjoint work area falls back to monitor rect. */
			ctil_win_clip_work_area(1920, 0, 3840, 1080, 0, 0, 1920, 1040, &cl, &ct, &cr, &cb);
			want_i32("clip disjoint workarea fallback origin", cl, ct, 1920, 0);
			want_i32("clip disjoint workarea fallback extent", cr, cb, 3840, 1080);
		}

		/* Grid sweep: fitted outer size never exceeds work area, aspect preserved to a pixel, placed window whole. */
		for (int32_t waw = 640; waw <= 2560; waw += 384)
			for (int32_t wah = 480; wah <= 1440; wah += 320)
				for (uint32_t pw = 320; pw <= 2560; pw += 320)
					for (uint32_t ph = 240; ph <= 1440; ph += 240) {
						int32_t fw = 16, fh = 39;
						ctil_win_fit_client_in_work_area(pw, ph, waw, wah, fw, fh, &cw, &ch);
						int32_t ow = (int32_t)cw + fw, oh = (int32_t)ch + fh;
						int bad = ow > waw || oh > wah ||
							  absd((int64_t)cw * ph - (int64_t)ch * pw) > (int64_t)(pw > ph ? pw : ph);
						for (int moved = 0; moved <= 1 && !bad; moved++) {
							ctil_win_place_in_work_area(100, 50, 100 + waw, 50 + wah,
										    100 + waw - 200, 50 + wah - 150,
										    ow, oh, moved, &px, &py);
							if (px < 100 || py < 50 || px + ow > 100 + waw || py + oh > 50 + wah)
								bad = 1;
						}
						if (bad && fails < 8)
							printf("fit/place wa %dx%d pic %ux%u -> client %ux%u pos %d,%d (wrong)\n",
							       waw, wah, pw, ph, cw, ch, px, py);
						fails += bad;
					}
	}
	printf("winfit: %s\n", fails ? "FAIL" : "PASS");
	return fails != 0;
}
