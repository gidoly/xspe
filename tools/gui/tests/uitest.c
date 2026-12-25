/* SPDX-License-Identifier: GPL-3.0-or-later */
/* uitest.c - make check-ui: each entry of xmb's Lisp logic (the Lisp files of ui/, lowered by ctil) over a table of cases;
   tests/ui.txt has the answers, each worked out by hand from README.md "The input" */
#include <stdio.h>

#include "ui/xmbhost.h"

int main(void)
{
	/* ed-next: KIND VAL D LO HI */
	static const int c[][5] = {
		{GUI_ED_CLAMP, 4, 1, 1, 256},    /* Jobs: one more */
		{GUI_ED_CLAMP, 4, -8, 1, 256},   /* a page down stops at 1 */
		{GUI_ED_CLAMP, 255, 8, 1, 256},  /* a page up stops at 256 */
		{GUI_ED_CLAMP, 0, -1, 0, 6},     /* Memory: its own size stays the first */
		{GUI_ED_ROUND, 4, 1, 0, 4},      /* the last colours, then the first */
		{GUI_ED_ROUND, 0, -1, 0, 4},     /* the first, then the last */
		{GUI_ED_ROUND, 1, 8, 0, 2},      /* a page is one place */
		{GUI_ED_ROUND, 0, 1, 0, -1},     /* no names: 0 */
		{GUI_ED_TOGGLE, 0, 1, 0, 1},     /* Right turns it on */
		{GUI_ED_TOGGLE, 1, -1, 0, 1},    /* Left turns it off */
		{GUI_ED_TOGGLE, 1, 8, 0, 1},     /* a page does not */
	};
	for (unsigned i = 0; i < sizeof c / sizeof c[0]; i++)
		printf("ed-next %d %d %d %d %d -> %d\n", c[i][0], c[i][1], c[i][2], c[i][3], c[i][4],
		       (int)gui_ed_next(c[i][0], c[i][1], c[i][2], c[i][3], c[i][4]));
	/* pace-refresh-usec: REFRESH-MHZ */
	static const int pr[] = {0, 60000, 75000, 120000, 144000, 240000, 30000, 5000, 2000000};
	for (unsigned i = 0; i < sizeof pr / sizeof pr[0]; i++)
		printf("pace-refresh-usec %d -> %d\n", pr[i], (int)gui_pace_refresh_usec(pr[i]));
	/* pace-is-slow: DRAW-USEC REFRESH-MHZ */
	static const int ps[][2] = {
		{0, 144000}, {2000, 144000}, {3472, 144000}, {3473, 144000},
		{5000, 60000}, {8333, 60000}, {8334, 60000},
	};
	for (unsigned i = 0; i < sizeof ps / sizeof ps[0]; i++)
		printf("pace-is-slow %d %d -> %d\n", ps[i][0], ps[i][1],
		       (int)gui_pace_is_slow(ps[i][0], ps[i][1]));
	/* pace-step-gap-usec: REFRESH-MHZ STATE SLOW VSYNC ACTIVE WAVE */
	static const int pg[][6] = {
		{144000, GUI_PACE_FRONT, 0, 1, 0, 1},     /* 144 Hz front fast vsync wave -> 0 */
		{144000, GUI_PACE_FRONT, 0, 0, 0, 1},     /* 144 Hz front fast clock wave -> 6944 */
		{144000, GUI_PACE_FRONT, 1, 1, 0, 1},     /* 144 Hz front slow vsync wave -> 10416 */
		{144000, GUI_PACE_FRONT, 1, 0, 0, 1},     /* 144 Hz front slow clock wave -> 13888 */
		{144000, GUI_PACE_BACK, 0, 1, 0, 1},      /* 144 Hz back vsync wave -> 29861 */
		{144000, GUI_PACE_BACK, 0, 0, 0, 1},      /* 144 Hz back clock wave -> 33333 */
		{144000, GUI_PACE_MINIMISED, 0, 1, 1, 1}, /* minimised active+wave -> -1 */
		{144000, GUI_PACE_FRONT, 0, 1, 1, 0},     /* 144 Hz active vsync -> 0 */
		{144000, GUI_PACE_FRONT, 0, 0, 1, 0},     /* 144 Hz active clock -> 6944 */
		{60000, GUI_PACE_FRONT, 0, 0, 0, 0},      /* 60 Hz idle no wave -> -1 */
		{60000, GUI_PACE_FRONT, 1, 0, 0, 1},      /* 60 Hz front slow clock wave -> 33332 */
		{30000, GUI_PACE_BACK, 0, 1, 0, 1},       /* 30 Hz back vsync wave -> 0 */
	};
	for (unsigned i = 0; i < sizeof pg / sizeof pg[0]; i++)
		printf("pace-step-gap-usec %d %d %d %d %d %d -> %d\n", pg[i][0], pg[i][1], pg[i][2], pg[i][3],
		       pg[i][4], pg[i][5],
		       (int)gui_pace_step_gap_usec(pg[i][0], pg[i][1], pg[i][2], pg[i][3], pg[i][4], pg[i][5]));
	return 0;
}
