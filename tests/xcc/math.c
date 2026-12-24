/* SPDX-License-Identifier: GPL-3.0-or-later */
/* xcc's <math.h> (src/lib/libc/math.lisp) within a bound of the
 * values glibc gives: the table was written once with Python's math module on
 * glibc 2.43 (the values, as hex floats), not made by the build. check(k) is
 * how many values of function k are further off than its bound, in units of
 * the last place. The host's own build is the table itself (0 everywhere);
 * the lowered one must give 0 too. */
#include <math.h>
#include <stdint.h>
#include <string.h>

struct row {
	double x, y, want;
};

/* how far apart a and b are, in doubles between them */
static uint64_t
ulps(double a, double b)
{
	int64_t ia, ib;

	if (a != a || b != b)
		return a != a && b != b ? 0 : 1000000;
	memcpy(&ia, &a, sizeof ia);
	memcpy(&ib, &b, sizeof ib);
	if (ia < 0)
		ia = INT64_MIN - ia;
	if (ib < 0)
		ib = INT64_MIN - ib;
	return (uint64_t)(ia > ib ? ia - ib : ib - ia);
}

static const struct row t_exp[] = {
	{-0x1.5e00000000000p+9, 0, 0x1.14f2b0fb9307fp-1010},
	{-0x1.4000000000000p+3, 0, 0x1.7cd79b5647c9bp-15},
	{-0x1.0000000000000p+0, 0, 0x1.78b56362cef38p-2},
	{-0x1.0000000000000p-1, 0, 0x1.368b2fc6f960ap-1},
	{0x1.b7cdfd9d7bdbbp-34, 0, 0x1.000000006df38p+0},
	{0x1.999999999999ap-4, 0, 0x1.1aec7b35a00d4p+0},
	{0x1.0000000000000p-1, 0, 0x1.a61298e1e069cp+0},
	{0x1.0000000000000p+0, 0, 0x1.5bf0a8b145769p+1},
	{0x1.4000000000000p+1, 0, 0x1.85d6fd931e0bbp+3},
	{0x1.4000000000000p+3, 0, 0x1.5829dcf950560p+14},
	{0x1.9000000000000p+6, 0, 0x1.3494a9b171bf5p+144},
	{0x1.5e00000000000p+9, 0, 0x1.d945df4f8ec8ep+1009},
};
static const struct row t_log[] = {
	{0x1.56e1fc2f8f359p-997, 0, -0x1.5963447f87fb5p+9},
	{0x1.999999999999ap-4, 0, -0x1.26bb1bbb55515p+1},
	{0x1.0000000000000p-1, 0, -0x1.62e42fefa39efp-1},
	{0x1.ffffde7210be9p-1, 0, -0x1.0c6f82d74d230p-20},
	{0x1.000010c6f7a0bp+0, 0, 0x1.0c6f713f33a1dp-20},
	{0x1.0000000000000p+1, 0, 0x1.62e42fefa39efp-1},
	{0x1.8000000000000p+1, 0, 0x1.193ea7aad030bp+0},
	{0x1.4000000000000p+3, 0, 0x1.26bb1bbb55516p+1},
	{0x1.2a05f20000000p+33, 0, 0x1.7069e2aa2aa5bp+4},
	{0x1.7e43c8800759cp+996, 0, 0x1.5963447f87fb5p+9},
};
static const struct row t_log2[] = {
	{0x1.999999999999ap-4, 0, -0x1.a934f0979a371p+1},
	{0x1.8000000000000p+1, 0, 0x1.95c01a39fbd68p+0},
	{0x1.0000000000000p+3, 0, 0x1.8000000000000p+1},
	{0x1.2a05f20000000p+33, 0, 0x1.09c1165ec0627p+5},
	{0x1.8000000000000p-1, 0, -0x1.a8ff971810a5ep-2},
};
static const struct row t_log10[] = {
	{0x1.0624dd2f1a9fcp-10, 0, -0x1.8000000000000p+1},
	{0x1.8000000000000p+1, 0, 0x1.e8927964fd5fdp-2},
	{0x1.f400000000000p+9, 0, 0x1.8000000000000p+1},
	{0x1.0f0cf064dd592p+73, 0, 0x1.6000000000000p+4},
	{0x1.3a92a30553261p-14, 0, -0x1.07feff0aef1e0p+2},
};
static const struct row t_sin[] = {
	{0x1.b7cdfd9d7bdbbp-34, 0, 0x1.b7cdfd9d7bdbbp-34},
	{0x1.0000000000000p-1, 0, 0x1.eaee8744b05f0p-2},
	{0x1.0000000000000p+0, 0, 0x1.aed548f090ceep-1},
	{0x1.0000000000000p+1, 0, 0x1.d18f6ead1b446p-1},
	{0x1.8000000000000p+1, 0, 0x1.210386db6d55bp-3},
	{0x1.4000000000000p+3, 0, -0x1.1689ef5f34f52p-1},
	{0x1.9000000000000p+6, 0, -0x1.03425b78c4db8p-1},
	{0x1.f400000000000p+9, 0, 0x1.a75cc150a206bp-1},
	{-0x1.e000000000000p+2, 0, -0x1.e041886fcae30p-1},
};
static const struct row t_cos[] = {
	{0x0.0p+0, 0, 0x1.0000000000000p+0},
	{0x1.b7cdfd9d7bdbbp-34, 0, 0x1.0000000000000p+0},
	{0x1.0000000000000p-1, 0, 0x1.c1528065b7d50p-1},
	{0x1.0000000000000p+0, 0, 0x1.14a280fb5068cp-1},
	{0x1.0000000000000p+1, 0, -0x1.aa22657537205p-2},
	{0x1.8000000000000p+1, 0, -0x1.fae04be85e5d2p-1},
	{0x1.4000000000000p+3, 0, -0x1.ad9ac890c6b1fp-1},
	{0x1.9000000000000p+6, 0, 0x1.b981dbf665fdfp-1},
	{0x1.f400000000000p+9, 0, 0x1.1ff026793f1bbp-1},
	{-0x1.e000000000000p+2, 0, 0x1.62f45e66f5c2fp-2},
};
static const struct row t_tan[] = {
	{0x1.b7cdfd9d7bdbbp-34, 0, 0x1.b7cdfd9d7bdbbp-34},
	{0x1.0000000000000p-1, 0, 0x1.17b4f5bf3474ap-1},
	{0x1.0000000000000p+0, 0, 0x1.8eb245cbee3a6p+0},
	{0x1.0000000000000p+1, 0, -0x1.17af62e0950f8p+1},
	{0x1.8000000000000p+1, 0, -0x1.23ef71254b86fp-3},
	{0x1.4000000000000p+3, 0, 0x1.4bf5f34be3782p-1},
	{0x1.9000000000000p+6, 0, -0x1.2ca74d62b5d38p-1},
	{-0x1.e000000000000p+2, 0, -0x1.5a5ea99227d5bp+1},
};
static const struct row t_asin[] = {
	{-0x1.0000000000000p+0, 0, -0x1.921fb54442d18p+0},
	{-0x1.0000000000000p-1, 0, -0x1.0c152382d7366p-1},
	{0x0.0p+0, 0, 0x0.0p+0},
	{0x1.3333333333333p-2, 0, 0x1.380159e14f6ffp-2},
	{0x1.ccccccccccccdp-1, 0, 0x1.1ea93705fa172p+0},
	{0x1.0000000000000p+0, 0, 0x1.921fb54442d18p+0},
};
static const struct row t_acos[] = {
	{-0x1.0000000000000p+0, 0, 0x1.921fb54442d18p+1},
	{-0x1.0000000000000p-1, 0, 0x1.0c152382d7366p+1},
	{0x0.0p+0, 0, 0x1.921fb54442d18p+0},
	{0x1.3333333333333p-2, 0, 0x1.441f5ecbeef59p+0},
	{0x1.ccccccccccccdp-1, 0, 0x1.cdd9f8f922e98p-2},
	{0x1.0000000000000p+0, 0, 0x0.0p+0},
};
static const struct row t_atan[] = {
	{0x1.999999999999ap-5, 0, 0x1.9942597929f27p-5},
	{0x1.3333333333333p-2, 0, 0x1.2a73a661eaf06p-2},
	{0x1.0000000000000p-1, 0, 0x1.dac670561bb4fp-2},
	{0x1.ccccccccccccdp-1, 0, 0x1.77338a80603bep-1},
	{0x1.0000000000000p+0, 0, 0x1.921fb54442d18p-1},
	{0x1.6666666666666p+0, 0, 0x1.e6ae1355353cfp-1},
	{0x1.0000000000000p+1, 0, 0x1.1b6e192ebbe44p+0},
	{0x1.4000000000000p+3, 0, 0x1.789bd2c160054p+0},
	{0x1.2a05f20000000p+33, 0, 0x1.921fb543d4de0p+0},
	{-0x1.8000000000000p+1, 0, -0x1.3fc176b7a8560p+0},
};
static const struct row t_sqrt[] = {
	{0x1.0000000000000p+1, 0, 0x1.6a09e667f3bcdp+0},
	{0x1.56e1fc2f8f359p-997, 0, 0x1.a2fe76a3f9475p-499},
	{0x1.0000000000000p-2, 0, 0x1.0000000000000p-1},
	{0x1.8000000000000p+1, 0, 0x1.bb67ae8584caap+0},
};
static const struct row t_floor[] = {
	{0x1.4000000000000p+1, 0, 0x1.0000000000000p+1},
	{-0x1.4000000000000p+1, 0, -0x1.8000000000000p+1},
	{0x1.c000000000000p+1, 0, 0x1.8000000000000p+1},
	{-0x1.999999999999ap-2, 0, -0x1.0000000000000p+0},
	{0x1.5af1d78b58c40p+66, 0, 0x1.5af1d78b58c40p+66},
	{0x1.0000000000000p-1, 0, 0x0.0p+0},
};
static const struct row t_ceil[] = {
	{0x1.4000000000000p+1, 0, 0x1.8000000000000p+1},
	{-0x1.4000000000000p+1, 0, -0x1.0000000000000p+1},
	{0x1.c000000000000p+1, 0, 0x1.0000000000000p+2},
	{-0x1.999999999999ap-2, 0, 0x0.0p+0},
	{0x1.5af1d78b58c40p+66, 0, 0x1.5af1d78b58c40p+66},
	{0x1.0000000000000p-1, 0, 0x1.0000000000000p+0},
};
static const struct row t_trunc[] = {
	{0x1.4000000000000p+1, 0, 0x1.0000000000000p+1},
	{-0x1.4000000000000p+1, 0, -0x1.0000000000000p+1},
	{0x1.c000000000000p+1, 0, 0x1.8000000000000p+1},
	{-0x1.999999999999ap-2, 0, 0x0.0p+0},
	{0x1.5af1d78b58c40p+66, 0, 0x1.5af1d78b58c40p+66},
	{0x1.0000000000000p-1, 0, 0x0.0p+0},
};
static const struct row t_pow[] = {
	{0x1.0000000000000p+1, 0x1.4000000000000p+3, 0x1.0000000000000p+10},
	{0x1.4000000000000p+3, 0x1.8000000000000p+1, 0x1.f400000000000p+9},
	{0x1.0000000000000p+1, 0x1.0000000000000p-1, 0x1.6a09e667f3bcdp+0},
	{0x1.8000000000000p+0, 0x1.599999999999ap+1, 0x1.7e859efb1238cp+1},
	{0x1.ccccccccccccdp-1, 0x1.9200000000000p+6, 0x1.a6c21cdecf184p-16},
	{0x1.4000000000000p+3, -0x1.4000000000000p+1, 0x1.9e7c6e43390b7p-9},
	{0x1.8000000000000p+1, 0x1.5555555555555p-2, 0x1.7137449123ef6p+0},
	{-0x1.0000000000000p+1, 0x1.8000000000000p+1, -0x1.0000000000000p+3},
	{0x1.c000000000000p+2, -0x1.0000000000000p+0, 0x1.2492492492492p-3},
};
static const struct row t_atan2[] = {
	{0x1.0000000000000p+0, 0x1.0000000000000p+0, 0x1.921fb54442d18p-1},
	{-0x1.0000000000000p+0, -0x1.0000000000000p+0, -0x1.2d97c7f3321d2p+1},
	{0x1.0000000000000p+0, -0x1.0000000000000p+0, 0x1.2d97c7f3321d2p+1},
	{0x0.0p+0, -0x1.0000000000000p+0, 0x1.921fb54442d18p+1},
	{0x1.8000000000000p+1, 0x1.0000000000000p+2, 0x1.4978fa3269ee1p-1},
	{-0x1.0000000000000p+1, 0x1.0000000000000p-1, -0x1.5368c951e9cfdp+0},
	{0x1.4f8b588e368f1p-17, -0x1.8000000000000p+1, 0x1.921f994dfb705p+1},
};
static const struct row t_ldexp[] = {
	{0x1.8000000000000p+0, 0x1.4000000000000p+3, 0x1.8000000000000p+10},
	{0x1.8000000000000p+0, -0x1.0e00000000000p+10, 0x0.0p+0},
	{0x1.8000000000000p+1, 0x1.ff00000000000p+9, 0x1.8000000000000p+1023},
	{-0x1.8000000000000p-1, -0x1.0000000000000p+0, -0x1.8000000000000p-2},
};

const int ncheck = 17;

uint64_t
check(int k)
{
	const struct row *t;
	int n, i, tol;
	uint64_t bad = 0;

	switch (k) {
	case 0: t = t_exp; n = 12; tol = 1; break;
	case 1: t = t_log; n = 10; tol = 1; break;
	case 2: t = t_log2; n = 5; tol = 2; break;
	case 3: t = t_log10; n = 5; tol = 2; break;
	case 4: t = t_sin; n = 9; tol = 1; break;
	case 5: t = t_cos; n = 10; tol = 1; break;
	case 6: t = t_tan; n = 8; tol = 2; break;
	case 7: t = t_asin; n = 6; tol = 2; break;
	case 8: t = t_acos; n = 6; tol = 2; break;
	case 9: t = t_atan; n = 10; tol = 1; break;
	case 10: t = t_sqrt; n = 4; tol = 0; break;
	case 11: t = t_floor; n = 6; tol = 0; break;
	case 12: t = t_ceil; n = 6; tol = 0; break;
	case 13: t = t_trunc; n = 6; tol = 0; break;
	case 14: t = t_pow; n = 9; tol = 16; break;
	case 15: t = t_atan2; n = 7; tol = 2; break;
	case 16: t = t_ldexp; n = 4; tol = 0; break;
	default: return 0;
	}
	for (i = 0; i < n; i++) {
		double got;

		switch (k) {
		case 0: got = exp(t[i].x); break;
		case 1: got = log(t[i].x); break;
		case 2: got = log2(t[i].x); break;
		case 3: got = log10(t[i].x); break;
		case 4: got = sin(t[i].x); break;
		case 5: got = cos(t[i].x); break;
		case 6: got = tan(t[i].x); break;
		case 7: got = asin(t[i].x); break;
		case 8: got = acos(t[i].x); break;
		case 9: got = atan(t[i].x); break;
		case 10: got = sqrt(t[i].x); break;
		case 11: got = floor(t[i].x); break;
		case 12: got = ceil(t[i].x); break;
		case 13: got = trunc(t[i].x); break;
		case 14: got = pow(t[i].x, t[i].y); break;
		case 15: got = atan2(t[i].x, t[i].y); break;
		case 16: got = ldexp(t[i].x, (int)t[i].y); break;
		default: got = 0; break;
		}
		if (ulps(got, t[i].want) > (uint64_t)tol)
			bad++;
	}
	return bad;
}
