/* SPDX-License-Identifier: GPL-3.0-or-later */
/* xmbhost.h - the host side of xmb's Lisp logic (the Lisp files of ui/, lowered by ctil to ui.c with the prefix gui): the
   functions that its DEFHOSTs name (gui_host_NAME) and its trap. The window, the input, the fonts and the files
   stay in C (xmb.c, sdlfe.c, front.c); the Lisp calls them only through this file. */
#ifndef XMBHOST_H
#define XMBHOST_H
#include <stdint.h>

/* a run-time check of the lowered Lisp failed (an integer out of its type, a division by zero): WHAT at WHERE
   (file:line of the Lisp); it does not return (uihost.c) */
void gui_trap(const char *what, const char *where);

/* the entries of the Lisp (define-entry) */
int32_t gui_ed_next(int32_t kind, int32_t val, int32_t d, int32_t lo, int32_t hi);
enum { GUI_ED_CLAMP = 0, GUI_ED_ROUND = 1, GUI_ED_TOGGLE = 2 }; /* ui/edit.lisp: +ED-CLAMP+ ... */

enum { GUI_PACE_FRONT = 0, GUI_PACE_BACK = 1, GUI_PACE_MINIMISED = 2 }; /* ui/pace.lisp: +PACE-FRONT+ ... */
int32_t gui_pace_refresh_usec(int32_t refresh_mhz);
int32_t gui_pace_is_slow(int32_t draw_usec, int32_t refresh_mhz);
int32_t gui_pace_min_gap_usec(int32_t refresh_mhz, int32_t state, int32_t vsync);
int32_t gui_pace_wave_gap_usec(int32_t refresh_mhz, int32_t state, int32_t slow);
int32_t gui_pace_step_gap_usec(int32_t refresh_mhz, int32_t state, int32_t slow, int32_t vsync, int32_t active,
			       int32_t wave);

#endif
