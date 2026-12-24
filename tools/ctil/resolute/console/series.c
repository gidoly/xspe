/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * series.c: the functions of <math.h> that ctil calls, for the runtime of a
 * console's C (mathcon.h includes it). Within the error C allows (the maintainer, #214: ulp
 * differences from another library are fine), not bit for bit glibc's:
 *
 * - exact: fabs, floor, ceil, trunc, nearbyint, ldexp, sqrt (the bitcode's
 *   fsqrt, correctly rounded), signbit;
 * - each argument reduced exactly or with a constant split in two or three
 *   doubles (ln 2, pi/2), then a Taylor polynomial whose truncation is far
 *   below an ulp on the reduced range: exp, log, sin, cos, atan, about one
 *   ulp; log2, log10, tan, asin, acos, atan2 a little more, built on them;
 * - pow: exact by squaring for an integer exponent up to 1024 in size, else
 *   exp(y log x), whose error grows with |y log x| (an ulp per unit of it).
 *
 * The constants: ln 2 and pi/2 worked out to 60 digits and split (the hex
 * floats below); the polynomials' coefficients are 1/k! and 2/(2k + 1).
 */
#include <errno.h>
#include <float.h>
#include <math.h>
#include <stdint.h>
#include <string.h>

static uint64_t bits_of(double x) { uint64_t b; memcpy(&b, &x, sizeof b); return b; }
static double of_bits(uint64_t b) { double x; memcpy(&x, &b, sizeof x); return x; }

/* the bitcode's square root (lower.c: a call of __xcc_sqrt is fsqrt64) */
double __xcc_sqrt(double x);

int __cf_signbit(double x) { return (int)(bits_of(x) >> 63); }
/* <math.h>'s classes (C99 7.12.3), of a float converted to double too */
int __cf_isnan(double x) { return (bits_of(x) << 1) > 0xFFE0000000000000ull; }
int __cf_isinf(double x) { return (bits_of(x) << 1) == 0xFFE0000000000000ull; }
int __cf_isfinite(double x) { return (bits_of(x) << 1) < 0xFFE0000000000000ull; }
double fabs(double x) { return of_bits(bits_of(x) & ~(1ull << 63)); }
double sqrt(double x) { return __xcc_sqrt(x); }

/* toward zero: the bits below the point cleared */
double
trunc(double x)
{
	uint64_t b = bits_of(x);
	int e = (int)(b >> 52 & 0x7FF) - 1023;

	if (e >= 52)
		return x;		/* an integer, an infinity or a NaN */
	if (e < 0)
		return of_bits(b & (1ull << 63));	/* a zero of its sign */
	return of_bits(b & ~((1ull << (52 - e)) - 1));
}

double
floor(double x)
{
	double t = trunc(x);

	return t > x ? t - 1 : t;
}

double
ceil(double x)
{
	double t = trunc(x);

	return t < x ? t + 1 : t;
}

/* to nearest, ties to even, as the default rounding: 2^52 added and taken
 * away rounds a smaller magnitude so */
double
nearbyint(double x)
{
	double a = fabs(x), r;

	if (!(a < 4503599627370496.0))
		return x;		/* an integer already, or not finite */
	r = (a + 4503599627370496.0) - 4503599627370496.0;
	return of_bits(bits_of(r) | (bits_of(x) & (1ull << 63)));
}

/* x * 2^n, rounded once */
double
ldexp(double x, int n)
{
	uint64_t b = bits_of(x);
	int e = (int)(b >> 52 & 0x7FF);

	if (e == 0x7FF || x == 0)
		return x;
	if (n > 2200)
		n = 2200;
	if (n < -2200)
		n = -2200;
	if (e == 0) {
		/* a subnormal: made normal first */
		x *= 0x1p54;
		n -= 54;
		b = bits_of(x);
		e = (int)(b >> 52 & 0x7FF);
	}
	e += n;
	if (e >= 0x7FF) {
		errno = ERANGE;
		return x > 0 ? HUGE_VAL : -HUGE_VAL;
	}
	if (e > 0)
		return of_bits((b & ~(0x7FFull << 52)) | (uint64_t)e << 52);
	/* subnormal or zero: the last multiplication rounds */
	if (e < -60)
		return x > 0 ? 0.0 * 0x1p-1022 : -0.0;
	return of_bits((b & ~(0x7FFull << 52)) | (uint64_t)(e + 60) << 52) * 0x1p-60;
}

float ldexpf(float x, int n) { return (float)ldexp(x, n); }

static const double ln2_hi = 0x1.62e42fee00000p-1, ln2_lo = 0x1.a39ef35793c76p-33;
static const double inv_ln2 = 0x1.71547652b82fep+0;

double
exp(double x)
{
	double k, hi, lo, r, p;
	int i;
	static const double c[] = {
		1.0, 1.0, 1.0 / 2, 1.0 / 6, 1.0 / 24, 1.0 / 120, 1.0 / 720, 1.0 / 5040, 1.0 / 40320,
		1.0 / 362880, 1.0 / 3628800, 1.0 / 39916800, 1.0 / 479001600, 1.0 / 6227020800.0,
	};

	if (x != x)
		return x;
	if (x > 709.782712893384) {
		errno = ERANGE;
		return HUGE_VAL;
	}
	if (x < -745.1332191019412) {
		errno = ERANGE;
		return 0;
	}
	/* x = k ln2 + r, |r| <= ln2 / 2; the products with ln2_hi exact */
	k = nearbyint(x * inv_ln2);
	hi = x - k * ln2_hi;
	lo = k * ln2_lo;
	r = hi - lo;
	p = c[13];
	for (i = 12; i >= 1; i--)
		p = p * r + c[i];
	/* 1 + r * p, the small terms first */
	return ldexp(1.0 + (r * p), (int)k);
}

/* log of a finite positive x */
static double
log_pos(double x, int *k_out, double *f_out)
{
	uint64_t b = bits_of(x);
	int k = 0, i;
	double m, f, s, s2, p;

	if ((b >> 52) == 0) {
		x *= 0x1p54;
		k = -54;
		b = bits_of(x);
	}
	k += (int)(b >> 52) - 1023;
	m = of_bits((b & 0xFFFFFFFFFFFFFull) | 0x3FF0000000000000ull);
	if (m > 1.4142135623730951) {
		m *= 0.5;
		k++;
	}
	f = m - 1;
	*k_out = k;
	*f_out = f;
	/* log(1 + f) = 2 atanh(s), s = f / (2 + f), |s| < 0.1716 */
	s = f / (2 + f);
	s2 = s * s;
	p = 2.0 / 23;
	for (i = 21; i >= 3; i -= 2)
		p = p * s2 + 2.0 / i;
	/* 2s + s^3 p: f - 2s(f - s)... kept as k ln2 + 2s + s * s2 * p */
	return k * ln2_hi + (2 * s + (s * s2 * p + k * ln2_lo));
}

double
log(double x)
{
	int k;
	double f;

	if (x != x || x == HUGE_VAL)
		return x;
	if (x == 0) {
		errno = ERANGE;
		return -HUGE_VAL;
	}
	if (x < 0) {
		errno = EDOM;
		return (x - x) / (x - x);
	}
	return log_pos(x, &k, &f);
}

double
log2(double x)
{
	int k;
	double f, l;

	if (x != x || x == HUGE_VAL || x <= 0)
		return log(x);
	l = log_pos(x, &k, &f);
	if (f == 0)
		return k;		/* a power of 2 */
	return l * inv_ln2;
}

double
log10(double x)
{
	double l, r, p = 1;
	int i, n;

	if (x != x || x == HUGE_VAL || x <= 0)
		return log(x);
	l = log(x);
	r = l * 0x1.bcb7b1526e50ep-2;
	/* an exact power of 10 gives its exponent */
	n = (int)nearbyint(r);
	if (n >= 0 && n <= 22 && fabs(r - n) < 1e-9) {
		for (i = 0; i < n; i++)
			p *= 10;
		if (p == x)
			return n;
	}
	return r;
}

static double
ipow(double x, long n)
{
	double r = 1, b = x;
	unsigned long u = n < 0 ? 0ul - (unsigned long)n : (unsigned long)n;

	while (u) {
		if (u & 1)
			r *= b;
		b *= b;
		u >>= 1;
	}
	return n < 0 ? 1 / r : r;
}

double
pow(double x, double y)
{
	double t;

	/* Annex F.10.4.5's cases first */
	if (y == 0 || x == 1)
		return 1;
	if (x != x || y != y)
		return x + y;
	if (trunc(y) == y && fabs(y) <= 1024)
		return ipow(x, (long)y);
	if (x < 0) {
		if (fabs(x) == HUGE_VAL || trunc(y) == y)
			return (trunc(y / 2) * 2 == y ? 1 : -1) * pow(-x, y);
		errno = EDOM;
		return (x - x) / (x - x);
	}
	if (x == 0)
		return y < 0 ? HUGE_VAL : 0;
	if (x == HUGE_VAL)
		return y < 0 ? 0 : HUGE_VAL;
	if (fabs(y) == HUGE_VAL)
		return (x < 1) == (y < 0) ? HUGE_VAL : 0;
	t = y * log(x);
	return exp(t);
}

/* ---- the circular functions ---- */

static const double pio2_1 = 0x1.921fb54400000p+0, pio2_2 = 0x1.0b4611a600000p-34,
    pio2_3 = 0x1.3198a2e000000p-69, two_over_pi = 0x1.45f306dc9c883p-1;

/* sin and cos of |r| <= pi/4 */
static double
ksin(double r)
{
	double r2 = r * r, p = -1.0 / 1307674368000.0;	/* -1/15! */
	static const double c[] = {
		1.0, -1.0 / 6, 1.0 / 120, -1.0 / 5040, 1.0 / 362880, -1.0 / 39916800, 1.0 / 6227020800.0,
	};
	int i;

	for (i = 6; i >= 1; i--)
		p = p * r2 + c[i];
	return r + r * r2 * p;
}

static double
kcos(double r)
{
	double r2 = r * r, p = 1.0 / 20922789888000.0;	/* 1/16! */
	static const double c[] = {
		1.0, -1.0 / 2, 1.0 / 24, -1.0 / 720, 1.0 / 40320, -1.0 / 3628800, 1.0 / 479001600,
		-1.0 / 87178291200.0,
	};
	int i;

	for (i = 7; i >= 2; i--)
		p = p * r2 + c[i];
	return 1.0 + r2 * (-0.5 + r2 * p);
}

/* x = q pi/2 + r, |r| <= pi/4 (three parts of pi/2: exact for |x| up to
 * about 2^20, less so beyond) */
static double
reduce(double x, int *q)
{
	double k = nearbyint(x * two_over_pi);

	*q = (int)((long long)k & 3);
	return ((x - k * pio2_1) - k * pio2_2) - k * pio2_3;
}

double
sin(double x)
{
	int q;
	double r;

	if (x != x || fabs(x) == HUGE_VAL)
		return x - x;
	if (fabs(x) < 0x1p-26)
		return x;
	r = reduce(x, &q);
	switch (q) {
	case 0: return ksin(r);
	case 1: return kcos(r);
	case 2: return -ksin(r);
	default: return -kcos(r);
	}
}

double
cos(double x)
{
	int q;
	double r;

	if (x != x || fabs(x) == HUGE_VAL)
		return x - x;
	r = reduce(x, &q);
	switch (q) {
	case 0: return kcos(r);
	case 1: return -ksin(r);
	case 2: return -kcos(r);
	default: return ksin(r);
	}
}

double
tan(double x)
{
	int q;
	double r;

	if (x != x || fabs(x) == HUGE_VAL)
		return x - x;
	if (fabs(x) < 0x1p-26)
		return x;
	r = reduce(x, &q);
	return q & 1 ? -kcos(r) / ksin(r) : ksin(r) / kcos(r);
}

/* atan of |t| <= 0.1 (a Taylor polynomial to t^23) */
static double
katan(double t)
{
	double t2 = t * t, p = -1.0 / 23;
	int i;

	for (i = 21; i >= 3; i -= 2)
		p = p * t2 + ((i / 2) % 2 ? -1.0 : 1.0) / i;
	return t + t * t2 * p;
}

double
atan(double x)
{
	static const double hi[] = {0x1.dac670561bb4fp-2, 0x1.921fb54442d18p-1, 0x1.f730bd281f69bp-1,
	    0x1.921fb54442d18p+0};
	static const double lo[] = {0x1.a2b7f222f65e2p-56, 0x1.1a62633145c07p-55, 0x1.007887af0cbbdp-56,
	    0x1.1a62633145c07p-54};
	double a = fabs(x), t, r;
	int id, neg = x < 0, k = 0;

	if (x != x)
		return x;
	if (a < 0x1p-27)
		return x;
	/* a reduced against 0.5, 1, 1.5 or infinity, then halved to |t| <= 0.1:
	 * atan t = 2 atan(t / (1 + sqrt(1 + t^2))) */
	if (a < 0.4375)
		id = -1, t = a;
	else if (a < 0.6875)
		id = 0, t = (2 * a - 1) / (2 + a);
	else if (a < 1.1875)
		id = 1, t = (a - 1) / (a + 1);
	else if (a < 2.4375)
		id = 2, t = (a - 1.5) / (1 + 1.5 * a);
	else
		id = 3, t = -1 / a;
	while (fabs(t) > 0.1) {
		t = t / (1 + sqrt(1 + t * t));
		k++;
	}
	r = ldexp(katan(t), k);
	r = id < 0 ? r : hi[id] + (r + lo[id]);
	return neg ? -r : r;
}

double
atan2(double y, double x)
{
	static const double pi_hi = 0x1.921fb54442d18p+1, pi_lo = 0x1.1a62633145c07p-53;
	double a;

	if (x != x || y != y)
		return x + y;
	if (y == 0) {
		if (x > 0 || (x == 0 && !__cf_signbit(x)))
			return y;
		return __cf_signbit(y) ? -(pi_hi + pi_lo) : pi_hi + pi_lo;
	}
	if (x == 0)
		return y > 0 ? 0x1.921fb54442d18p+0 : -0x1.921fb54442d18p+0;
	if (fabs(x) == HUGE_VAL && fabs(y) == HUGE_VAL)
		a = x > 0 ? 0x1.921fb54442d18p-1 : 3 * 0x1.921fb54442d18p-1;
	else if (fabs(x) == HUGE_VAL)
		a = x > 0 ? 0 : pi_hi;
	else if (fabs(y) == HUGE_VAL)
		a = 0x1.921fb54442d18p+0;
	else if (x > 0)
		a = atan(fabs(y / x));
	else
		a = pi_hi - (atan(fabs(y / x)) - pi_lo);
	return y < 0 ? -a : a;
}

double
asin(double x)
{
	if (x != x)
		return x;
	if (fabs(x) > 1) {
		errno = EDOM;
		return (x - x) / (x - x);
	}
	return atan2(x, sqrt((1 - x) * (1 + x)));
}

double
acos(double x)
{
	if (x != x)
		return x;
	if (fabs(x) > 1) {
		errno = EDOM;
		return (x - x) / (x - x);
	}
	return atan2(sqrt((1 - x) * (1 + x)), x);
}

float fabsf(float x) { return (float)fabs(x); }
float sqrtf(float x) { return (float)sqrt(x); }
float truncf(float x) { return (float)trunc(x); }
float floorf(float x) { return (float)floor(x); }
float ceilf(float x) { return (float)ceil(x); }
float nearbyintf(float x) { return (float)nearbyint(x); }
float expf(float x) { return (float)exp(x); }
float logf(float x) { return (float)log(x); }
float log2f(float x) { return (float)log2(x); }
float log10f(float x) { return (float)log10(x); }
float powf(float x, float y) { return (float)pow(x, y); }
float sinf(float x) { return (float)sin(x); }
float cosf(float x) { return (float)cos(x); }
float tanf(float x) { return (float)tan(x); }
float atanf(float x) { return (float)atan(x); }
float atan2f(float y, float x) { return (float)atan2(y, x); }
float asinf(float x) { return (float)asin(x); }
float acosf(float x) { return (float)acos(x); }
