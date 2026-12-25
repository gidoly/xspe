/* SPDX-License-Identifier: GPL-3.0-or-later
   dosfe.c: xmb's back end on MS-DOS (xplat.h), for DJGPP's 32-bit programs under a DPMI host (CWSDPMI,
   HDPMI32): the VGA's mode 13h, 320x200 in 256 colours; the BIOS's own 8x8 font, read with int 10h AX=1130h
   BH=03h, for bfont.c; the mouse through the int 33h driver; the keys through int 16h; the time from uclock()
   ([DOSVGA], docs/refs.md, all unverified). xmb draws in 0xRRGGBB (draw.h's Canvas); xp_present gives each dot
   its palette index through draw.c's table of 32768 cells, 5 bits a channel (pal_lut), and the DAC has the 256
   colours of pal_vga: xmb's own colours exactly (xp_colours), a 6x6x6 cube and greys. Built with xmb's flat look
   (XMB_FLAT) by `make dos` with DJGPP's cross compiler (README.md, "On MS-DOS").

   What it does not do: there is no file dialog (xp_pick answers that there is none: --games FOLDER gives the
   games), no mouse wheel and no gamepad. --shot draws into memory and does not change the screen's mode. */
#include "port.h"
#include "xplat.h"
#include "ftext.h"

#include <dpmi.h>
#include <go32.h>
#include <pc.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/movedata.h>
#include <time.h>
#include <unistd.h>

enum { W = 320, H = 200, NQ = 16 };

struct XpView {
	Canvas cv;
	const unsigned char *lut; /* draw.c's pal_lut(): a 15-bit colour's palette index */
	unsigned char font[128 * 8];
	int screen, oldmode, mouse, buttons, mx, my;
	XpEv q[NQ]; /* the presses of --click, and the answer of xp_pick */
	int nq;
	unsigned char vram[W * H];
};

static const char pick_why[] = "MS-DOS: xmb has no file dialog there";
static int pick_wait;

const char xp_name[] = "MS-DOS: VGA mode 13h, int 16h, int 33h";

double xp_now(void) { return (double)uclock() / UCLOCKS_PER_SEC; }

void xp_delay(int ms)
{
	uclock_t end = uclock() + (uclock_t)ms * UCLOCKS_PER_SEC / 1000;
	while (uclock() < end)
		__dpmi_yield();
}

static void bios_mode(int mode)
{
	__dpmi_regs r;
	memset(&r, 0, sizeof r);
	r.x.ax = (unsigned short)mode;
	__dpmi_int(0x10, &r);
}

static void mouse_show(XpView *v, int on)
{
	if (!v->mouse)
		return;
	__dpmi_regs r;
	memset(&r, 0, sizeof r);
	r.x.ax = on ? 1 : 2;
	__dpmi_int(0x33, &r);
}

/* the DAC's 256 colours: pal_vga(), 6 bits a channel */
static void dac(void)
{
	const uint32_t *pal = pal_vga();
	outportb(0x3c8, 0);
	for (int i = 0; i < 256; i++) {
		outportb(0x3c9, (unsigned char)(pal[i] >> 18 & 0x3f));
		outportb(0x3c9, (unsigned char)(pal[i] >> 10 & 0x3f));
		outportb(0x3c9, (unsigned char)(pal[i] >> 2 & 0x3f));
	}
}

XpView *xp_open(const XpArgs *o, const char *prog, double *scale_out)
{
	char err[256];
	if (ft_init(o->font, err, sizeof err)) {
		fprintf(stderr, "%s: %s\n", prog, err);
		return NULL;
	}
	XpView *v = calloc(1, sizeof *v);
	uint32_t *px = calloc((size_t)W * H, sizeof *px);
	if (!v || !px) {
		free(v);
		free(px);
		fprintf(stderr, "%s: no memory\n", prog);
		return NULL;
	}
	v->cv.px = px, v->cv.w = W, v->cv.h = H;
	v->cv.clip = (Rect){0, 0, W, H};
	if (scale_out)
		*scale_out = o->scale > 0 ? o->scale : 1;
	/* the ROM's 8x8 font: ES:BP, the characters 0 to 127 */
	__dpmi_regs r;
	memset(&r, 0, sizeof r);
	r.x.ax = 0x1130;
	r.h.bh = 0x03;
	__dpmi_int(0x10, &r);
	dosmemget((unsigned long)r.x.es * 16 + r.x.bp, sizeof v->font, v->font);
	bf_rom(v->font);
	if (o->shot) /* --shot: the picture in memory only */
		return v;
	memset(&r, 0, sizeof r);
	r.h.ah = 0x0f; /* the mode now, to leave it as it was */
	__dpmi_int(0x10, &r);
	v->oldmode = r.h.al;
	bios_mode(0x13);
	v->screen = 1;
	memset(&r, 0, sizeof r);
	r.x.ax = 0; /* the mouse driver, reset: AX=FFFF when there is one */
	__dpmi_int(0x33, &r);
	v->mouse = r.x.ax == 0xffff;
	mouse_show(v, 1);
	return v;
}

void xp_close(XpView *v)
{
	if (v->screen) {
		mouse_show(v, 0);
		bios_mode(v->oldmode);
	}
	bf_rom(NULL);
	free(v->cv.px);
	free(v);
}

Canvas *xp_canvas(XpView *v) { return &v->cv; }
int xp_begin(XpView *v) { return (void)v, 0; }
double xp_render_scale(XpView *v, double rs) { return (void)v, (void)rs, 1; } /* the VGA's 320x200 */
XpJob *xp_job(void (*fn)(void *), void *arg) { return fn(arg), NULL; } /* no threads in DJGPP's C library */
const uint32_t *xp_mark(XpView *v, int *w, int *h) { return (void)v, *w = *h = 0, NULL; }
int xp_job_done(XpJob *j) { return (void)j, 1; }
Rect xp_safe_area(XpView *v) { return (void)v, (Rect){0, 0, W, H}; }
double xp_scale(XpView *v, double override_scale) { return (void)v, override_scale > 0 ? override_scale : 1; }

void xp_colours(XpView *v, const uint32_t *col, int n)
{
	pal_exact(col, n);
	v->lut = pal_lut();
	if (v->screen)
		dac();
}

void xp_present(XpView *v, Rect r)
{
	if (!v->screen)
		return;
	if (!v->lut) { /* xmb gave no colours of its own */
		v->lut = pal_lut();
		dac();
	}
	/* the rows of R: the others are on the VGA already */
	int y0 = r.y < 0 ? 0 : r.y, y1 = r.y + r.h > H ? H : r.y + r.h;
	if (y1 <= y0)
		return;
	const uint32_t *s = v->cv.px;
	for (int i = y0 * W; i < y1 * W; i++)
		v->vram[i] = v->lut[PAL_CELL(s[i])];
	mouse_show(v, 0);
	dosmemput(v->vram + y0 * W, (size_t)(y1 - y0) * W, 0xa0000ul + (unsigned long)y0 * W);
	mouse_show(v, 1);
}

static void push(XpView *v, XpEv e)
{
	if (v->nq < NQ)
		v->q[v->nq++] = e;
}

void xp_click(XpView *v, int x, int y)
{
	push(v, (XpEv){.type = XE_MOVE, .x = x, .y = y});
	push(v, (XpEv){.type = XE_DOWN, .x = x, .y = y});
	push(v, (XpEv){.type = XE_UP, .x = x, .y = y});
}

void xp_pick(Fe *f, XpView *v, int folder)
{
	(void)f, (void)folder;
	pick_wait = 1;
	push(v, (XpEv){.type = XE_PICKED});
}

int xp_pick_take(Fe *f)
{
	if (!pick_wait)
		return FE_PICK_NONE;
	pick_wait = 0;
	return fe_picked(f, 3, pick_why);
}

int xp_has_native_pick(void) { return 0; }

void xp_browse_home(char *out, size_t size)
{
	if (!getcwd(out, size))
		snprintf(out, size, "/");
	for (char *c = out; *c; c++)
		if (*c == '\\')
			*c = '/';
}

int xp_browse_places(char paths[][PATH_MAX], const char **labels, int max)
{
	return (void)paths, (void)labels, (void)max, 0;
}

int xp_storage_perm_needed(const char *path) { return (void)path, 0; }
int xp_storage_perm_open(void) { return 0; }

/* a key from int 16h, if one is waiting: its K_ value, or -1 for one that xmb does not take */
static int key_event(XpEv *e)
{
	__dpmi_regs r;
	memset(&r, 0, sizeof r);
	r.h.ah = 0x11;
	__dpmi_int(0x16, &r);
	if (r.x.flags & 0x40) /* ZF: none */
		return 0;
	memset(&r, 0, sizeof r);
	r.h.ah = 0x10;
	__dpmi_int(0x16, &r);
	int scan = r.h.ah, ch = r.h.al, k = -1;
	if (ch == 0 || ch == 0xe0) {
		switch (scan) {
		case 0x48: k = K_UP; break;
		case 0x50: k = K_DOWN; break;
		case 0x4b: k = K_LEFT; break;
		case 0x4d: k = K_RIGHT; break;
		case 0x47: k = K_HOME; break;
		case 0x4f: k = K_END; break;
		case 0x49: k = K_PGUP; break;
		case 0x51: k = K_PGDN; break;
		case 0x0f: k = K_LEFT; break; /* Shift+Tab */
		}
	} else {
		switch (ch) {
		case 13:
		case ' ': k = K_OK; break;
		case 27:
		case 8: k = K_BACK; break;
		case 9: k = K_RIGHT; break;
		}
	}
	if (k < 0)
		return 0;
	memset(e, 0, sizeof *e);
	e->type = XE_KEY, e->key = k;
	return 1;
}

/* the mouse's change since the last look: a press, a release or a motion. The right button is Back */
static int mouse_event(XpView *v, XpEv *e)
{
	if (!v->mouse)
		return 0;
	__dpmi_regs r;
	memset(&r, 0, sizeof r);
	r.x.ax = 3;
	__dpmi_int(0x33, &r);
	int b = r.x.bx & 3, x = r.x.cx / 2, y = r.x.dx; /* mode 13h's x counts 0 to 639 */
	memset(e, 0, sizeof *e);
	e->x = x, e->y = y;
	if ((b & 2) && !(v->buttons & 2)) {
		v->buttons = b;
		e->type = XE_KEY, e->key = K_BACK;
		return 1;
	}
	if ((b & 1) != (v->buttons & 1)) {
		v->buttons = b, v->mx = x, v->my = y;
		e->type = b & 1 ? XE_DOWN : XE_UP;
		return 1;
	}
	v->buttons = b;
	if (x != v->mx || y != v->my) {
		v->mx = x, v->my = y;
		e->type = XE_MOVE;
		return 1;
	}
	return 0;
}

int xp_poll(XpView *v, XpEv *e)
{
	if (v->nq) {
		*e = v->q[0];
		memmove(v->q, v->q + 1, (size_t)--v->nq * sizeof *v->q);
		return 1;
	}
	if (!v->screen)
		return 0;
	return key_event(e) || mouse_event(v, e);
}

int xp_refresh_mhz(XpView *v) { return (void)v, 70000; }
int xp_vsync(XpView *v) { return (void)v, 0; }
int xp_window_state(XpView *v) { return (void)v, 0; }

int xp_wait(XpView *v, XpEv *e, int ms)
{
	uclock_t end = uclock() + (uclock_t)ms * UCLOCKS_PER_SEC / 1000;
	for (;;) {
		if (xp_poll(v, e))
			return 1;
		if (uclock() >= end)
			return 0;
		__dpmi_yield();
	}
}
