/* dosscr.c - the screen resolute on MS-DOS: the picture stored straight into the VESA VBE linear framebuffer.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by dos.c in a build with CTIL_DOS_VBE (a GPU host with no card of its own: XSPE_GPU=sw; cmake/dosplat.cmake),
 * in place of vdpci.c's "the card is the display" (docs/window.md, "The direct display"). The window host is none:
 * MS-DOS has no window system, and its one framebuffer is the screen.
 *
 * The mode: at the first picture of a size, the loader's X_VBE (tools/dosload/dosload.S rm_vbe [VBE3]) finds the
 * smallest mode that holds it with a linear framebuffer, 32 bpp before 16 and 15, and sets it; X_MAPPHYS maps the
 * framebuffer (uncached 4 KiB pages); it is cleared once. The picture is centred in it. A machine of several screens
 * (CTIL_SCREENS: the DS, the 3DS) has them arranged in one framebuffer: of the native layout, a row and a column
 * (window.c), the one whose smallest mode it fills most, the native one on a tie (docs/window.md, "Layout"). The
 * multiplexer is not honoured here: one framebuffer.
 *
 * The stores: host-scr-put (screen.h, inline) is one store into the framebuffer, packed using the mode's
 * ModeInfoBlock [VBE3] RGB mask sizes and field positions (LinRedMaskSize..LinBlueFieldPosition for VBE 3.0+
 * when non-zero, else RedMaskSize..BlueFieldPosition; standard 1:5:5:5 / 5:6:5 / 8:8:8 defaults only when the
 * BIOS reports 0/0/0 mask sizes). No picture between
 * the presenter and the display, and nothing to show: host-scr-show only counts. The stores land while the display
 * scans out (no page flip: 4F07h at a vertical blank with two pages is planned), and a frame can tear.
 *
 * Not done: VBE 1.2's banked window (a 64 KiB window moved with 4F05h: a store per pixel would need the bank's
 * check; the Cirrus and S3 BIOSes of 86Box's 486 boards give only that), VGA mode 13h, a shot (host-scr-dump
 * refuses: the run's --shot is offscreen's), headless (mode 2): the stores go nowhere.
 */

#include "dosvbe.h"
#include "../screen/screen.h"

#define DOS_X_VBE 0x6F360020u

struct ctil_screen CTIL_N(scr);

static struct {
	int open, on;
	uint32_t pw, ph;            /* the picture the mode was chosen for */
	uint32_t mode, mw, mh, pitch, bpp, phys, vbe_ver;
	struct dosvbe_fmt fmt;
	uint8_t *fb;
	uint32_t frames;
	int said;
} V;

int32_t CTIL_N(host_scr_open)(uint32_t width, uint32_t height, uint32_t mode)
{
	(void)width;
	(void)height;
	if (V.open)
		return 0;
	V.open = 1;
	V.on = mode != 2;
	/* every pixel nowhere until a mode is set: split, with no span */
	CTIL_N(scr).split = 1;
	CTIL_N(scr).width = 1;
	CTIL_N(scr).bpp = 32;
	dosvbe_mode_fmt(&CTIL_N(scr).vbe, NULL, 32u, 0u, 1);
	return 0;
}

/* the smallest mode of W x H or more: its six (or seven when MODE_INFO is non-NULL) words (X_VBE), set when SET -> 0, or -1 */
static int vbe(uint32_t w, uint32_t h, uint32_t set, uint32_t out[7], uint8_t mode_info[256])
{
	uint32_t flags = set | (mode_info ? 2u : 0u);
	if (w > 0xFFFF || h > 0xFFFF)
		return -1;
	return dos_sys(DOS_X_VBE, w | h << 16, flags, (uint32_t)(uintptr_t)out,
		       (uint32_t)(uintptr_t)mode_info) == 0 ? 0 : -1;
}

static void say_u(const char *s, uint32_t v)
{
	dos_puts(s);
	CTIL_N(host_write_udec)(v);
}

/* the framebuffer for pictures of WIDTH x HEIGHT: the arrangement, the mode set and mapped, the spans -> 0, or -1 */
static int choose(uint32_t width, uint32_t height)
{
	struct ctil_screen *s = &CTIL_N(scr);
	uint32_t m[7] = {0}, aw = width, ah = height, k, kind = 0;
	uint8_t mode_info[256] = {0};
	struct ctil_win_rect at[CTIL_SCREENS], src[CTIL_SCREENS];
#if CTIL_SCREENS > 1
	{
		/* each arrangement at the picture's scale; the one whose smallest mode it fills most */
		struct ctil_win_layout l;
		uint32_t nw, nh, best = 0, have = 0;
		uint64_t best_fill = 0;
		CTIL_N(win_native_size)(&nw, &nh);
		for (k = CTIL_LAYOUT_NATIVE; k <= CTIL_LAYOUT_COLUMN; k++) {
			uint32_t w, h;
			uint64_t fill;
			CTIL_N(win_layout_set)(k, &l);
			w = (uint32_t)((uint64_t)l.w * width / nw);
			h = (uint32_t)((uint64_t)l.h * height / nh);
			if (vbe(w, h, 0, m, NULL))
				continue;
			fill = ((uint64_t)w * h << 16) / ((uint64_t)m[2] * m[3]);
			if (!have || fill > best_fill) {
				have = 1;
				best = k;
				best_fill = fill;
			}
		}
		if (!have)
			return -1;
		kind = best;
		CTIL_N(win_layout_set)(kind, &l);
		aw = (uint32_t)((uint64_t)l.w * width / nw);
		ah = (uint32_t)((uint64_t)l.h * height / nh);
		for (k = 0; k < CTIL_SCREENS; k++) {
			const struct ctil_win_rect *r = &CTIL_N(win_screens)[k];
			src[k].x = (uint32_t)((uint64_t)r->x * width / nw);
			src[k].y = (uint32_t)((uint64_t)r->y * height / nh);
			src[k].w = (uint32_t)((uint64_t)r->w * width / nw);
			src[k].h = (uint32_t)((uint64_t)r->h * height / nh);
			at[k].x = (uint32_t)((uint64_t)l.at[k].x * width / nw);
			at[k].y = (uint32_t)((uint64_t)l.at[k].y * height / nh);
		}
	}
#else
	src[0].x = src[0].y = at[0].x = at[0].y = 0;
	src[0].w = width;
	src[0].h = height;
#endif
	if (vbe(aw, ah, 1, m, mode_info))
		return -1;
	if (m[0] != V.phys || m[1] * m[3] > V.pitch * V.mh || !V.fb) {
		int32_t va = dos_sys(DOS_X_MAPPHYS, m[0], m[1] * m[3], 0, 0);
		if (va == -1 || va == 0)
			return -1;
		V.fb = (uint8_t *)(uintptr_t)(uint32_t)va;
	}
	V.phys = m[0];
	V.pitch = m[1];
	V.mw = m[2];
	V.mh = m[3];
	V.bpp = m[4];
	V.mode = m[5];
	V.vbe_ver = m[6];
	dosvbe_mode_fmt(&V.fmt, mode_info, V.bpp, (uint16_t)V.vbe_ver, 1);
	{
		/* the framebuffer black once: what no screen covers stays so */
		uint32_t i, n = V.pitch * V.mh / 4;
		for (i = 0; i < n; i++)
			((volatile uint32_t *)V.fb)[i] = 0;
	}
	{
		uint32_t ox = (V.mw - aw) / 2, oy = (V.mh - ah) / 2, b = V.fmt.bytes;
		for (k = 0; k < CTIL_SCREENS; k++) {
			struct ctil_scr_span *p = &s->span[k];
			p->x = src[k].x;
			p->y = src[k].y;
			p->w = src[k].w;
			p->h = src[k].h;
			p->pitch = V.pitch;
			p->dst = V.fb + (size_t)(oy + at[k].y) * V.pitch + (size_t)(ox + at[k].x) * b;
		}
		say_u("screen: VBE mode ", V.mode);
		say_u(", ", V.mw);
		say_u(" x ", V.mh);
		say_u(", ", V.bpp);
		say_u(" bpp; the picture ", width);
		say_u(" x ", height);
		say_u(", layout ", kind);
		dos_puts("\n");
		for (k = 0; k < CTIL_SCREENS; k++) {
			say_u("screen ", k);
			say_u(": ", src[k].x);
			say_u(",", src[k].y);
			say_u(" ", src[k].w);
			say_u("x", src[k].h);
			say_u(" at ", ox + at[k].x);
			say_u(",", oy + at[k].y);
			dos_puts("\n");
		}
	}
	return 0;
}

void CTIL_N(host_scr_begin)(uint32_t width, uint32_t height)
{
	struct ctil_screen *s = &CTIL_N(scr);
	uint32_t k;
	if (!V.open || !V.on || width == 0 || height == 0)
		return;
	if (width == V.pw && height == V.ph)
		return;
	V.pw = width;
	V.ph = height;
	if (choose(width, height)) {
		/* no mode: the stores go nowhere */
		for (k = 0; k < CTIL_SCREENS; k++)
			s->span[k].w = 0;
		if (!V.said) {
			say_u("screen: no VBE 2.0 mode with a linear framebuffer holds ", width);
			say_u(" x ", height);
			dos_puts(" (VBE 1.2's banked window is not done): the pictures are not shown\n");
			V.said = 1;
		}
	}
	s->split = 1;
	s->width = width;
	s->height = height;
	s->recip = (uint64_t)width * width * height < (1ull << 32) ? (uint32_t)(((1ull << 32) + width - 1) / width) : 0;
	s->bpp = V.bpp ? V.bpp : 32;
	if (V.bpp)
		s->vbe = V.fmt;
	else
		dosvbe_mode_fmt(&s->vbe, NULL, 32u, 0u, 1);
	s->bgrx = s->vbe.r.pos > s->vbe.b.pos;
}

void CTIL_N(scr_put_far)(uint32_t i, uint32_t rgba)
{
	(void)i;
	(void)rgba;
}

/* no display buffer is shown in place here: the caller shows it as a picture */
int32_t CTIL_N(host_scr_guest)(uint32_t ea, uint32_t width, uint32_t height, uint32_t pitch, uint32_t fourcc,
			       uint32_t buf)
{
	(void)ea;
	(void)width;
	(void)height;
	(void)pitch;
	(void)fourcc;
	(void)buf;
	return 0;
}

int32_t CTIL_N(host_scr_guest_held)(uint32_t buf)
{
	(void)buf;
	return 0;
}

int32_t CTIL_N(host_scr_show)(uint32_t width, uint32_t height)
{
	(void)width;
	(void)height;
	if (!V.open)
		return -1;
	V.frames++;
	return 0;
}

int32_t CTIL_N(host_scr_poll)(void)
{
	/* the none back end's pump: a script's injected close ends the run */
	CTIL_N(win_pump)();
	return (CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & CTIL_WIN_CLOSE) != 0;
}

void CTIL_N(host_scr_title)(uint32_t c)
{
	(void)c;
}

int32_t CTIL_N(host_scr_dump)(const char *path)
{
	(void)path;
	return -1;
}

void CTIL_N(host_scr_close)(void)
{
	/* the loader sets text mode again when the run ends */
	V.open = 0;
}
