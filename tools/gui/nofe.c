/* SPDX-License-Identifier: GPL-3.0-or-later
   nofe.c: xmb's back end with no screen (xplat.h), for `make xmbtools`: the same xmb, with the tools of the
   command line (cli.c) and no window, built with the system's cc alone (no SDL, no FreeType). make check runs the
   tools through it. A command line that asks for the window is refused, with the reason. */
#include "port.h"
#include "xplat.h"

#include <stdio.h>
#include <time.h>

struct XpView {
	Canvas cv;
};

const char xp_name[] = "none: this build has only the tools of the command line";

double xp_now(void) { return (double)clock() / CLOCKS_PER_SEC; }
void xp_delay(int ms) { (void)ms; }

XpView *xp_open(const XpArgs *o, const char *prog, double *scale_out)
{
	(void)o, (void)scale_out;
	fprintf(stderr, "%s: this build has no window (make xmbtools: the tools of the command line only); "
			"make xmb builds the window\n",
		prog);
	return NULL;
}

/* xp_open gives no view, so xmb calls none of these */
void xp_close(XpView *v) { (void)v; }
Canvas *xp_canvas(XpView *v) { return &v->cv; }
int xp_begin(XpView *v) { return (void)v, 0; }
void xp_present(XpView *v, Rect r) { (void)v, (void)r; }
double xp_render_scale(XpView *v, double rs) { return (void)v, (void)rs, 1; }
XpJob *xp_job(void (*fn)(void *), void *arg) { return fn(arg), NULL; }
const uint32_t *xp_mark(XpView *v, int *w, int *h) { return (void)v, *w = *h = 0, NULL; }
int xp_job_done(XpJob *j) { return (void)j, 1; }
Rect xp_safe_area(XpView *v) { return (Rect){0, 0, v->cv.w, v->cv.h}; }
double xp_scale(XpView *v, double override_scale) { return (void)v, override_scale > 0 ? override_scale : 1; }
int xp_refresh_mhz(XpView *v) { return (void)v, 0; }
int xp_vsync(XpView *v) { return (void)v, 0; }
int xp_window_state(XpView *v) { return (void)v, 0; }
int xp_poll(XpView *v, XpEv *e) { return (void)v, (void)e, 0; }
int xp_wait(XpView *v, XpEv *e, int ms) { return (void)v, (void)e, (void)ms, 0; }
void xp_colours(XpView *v, const uint32_t *col, int n) { (void)v, (void)col, (void)n; }
void xp_click(XpView *v, int x, int y) { (void)v, (void)x, (void)y; }
void xp_pick(Fe *f, XpView *v, int folder) { (void)f, (void)v, (void)folder; }
int xp_pick_take(Fe *f) { return (void)f, FE_PICK_NONE; }
int xp_has_native_pick(void) { return 0; }
void xp_browse_home(char *out, size_t size) { snprintf(out, size, "/"); }
int xp_browse_places(char paths[][PATH_MAX], const char **labels, int max)
{
	return (void)paths, (void)labels, (void)max, 0;
}
int xp_storage_perm_needed(const char *path) { return (void)path, 0; }
int xp_storage_perm_open(void) { return 0; }
