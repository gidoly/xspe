/* mathcon.h - the functions of <math.h> that take a series: sin, cos, log2, exp2, pow and their like, about one ulp off
 * at most (that file's head says of each how it is made). They are series.c's, in plain C; xcc has its own (src/lib/libc).
 * What a system's *rt.c has in fewer instructions stays that file's: here those have names of this file's own.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by a freestanding system's math file, compiled with -fno-builtin, which gives
 * double conm_fsqrt(double), its processor's square root.
 */
#ifndef CTIL_MATHCON_H
#define CTIL_MATHCON_H

#include <errno.h>
#include <math.h>

int errno;

#define fabs conm_fabs
#define fabsf conm_fabsf
#define sqrt conm_sqrt
#define sqrtf conm_sqrtf
#define trunc conm_trunc
#define truncf conm_truncf
#define floor conm_floor
#define floorf conm_floorf
#define __xcc_sqrt conm_fsqrt
#include "series.c"

double scalbn(double x, int n) { return ldexp(x, n); } /* FLT_RADIX is 2 */
double exp2(double x) { return pow(2.0, x); }          /* a whole X by squaring, so exact */
float exp2f(float x) { return (float)exp2((double)x); }

#endif
