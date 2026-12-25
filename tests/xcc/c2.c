/* SPDX-License-Identifier: GPL-3.0-or-later */
/* GNU C that gcc.c-torture showed xcc lowered wrongly. check(k) is one answer each (tests/xcc/runfile.lisp,
 * driver.c). */
#include <stdint.h>

/* GNU "name...": the variable arguments have a name of their own */
#define SUM3(a, b, c) ((a) + (b) + (c))
#define TAIL(first, rest...) SUM3(rest)
#define ALL(args...) SUM3(args)

/* a compound assignment is one evaluation with respect to a call */
static unsigned x[2] = {2, 0};

static unsigned
bump(void)
{
	x[0] |= 128;
	return 1;
}

static unsigned *
slot(void)
{
	return &x[1];
}

/* a flexible array member with an initialiser is a larger object */
struct flex {
	int n;
	int v[];
};
static struct flex f1 = {3, {10, 20, 30}};
static int after1 = 7;
static struct {
	char c;
	char s[];
} f2 = {'o', "wxyz"};
static struct flex f3 = {.v = {1, 2, 3, 4}};
static int after2 = 9;

/* bit-fields: the layout, the promotions, and writes that leave the other bits and members */
struct bits {
	unsigned a : 3;
	int b : 5;
	unsigned c : 24;
	char d;
	unsigned long long e : 40;
	_Bool f : 1;
	short g : 9;
};
static struct bits sb = {5, -3, 0xabcdef, 'd', 0x123456789aULL, 1, -200};
struct __attribute__((packed)) tight {
	char lead;
	unsigned x : 5;
	unsigned y : 13;
	signed z : 30;
	unsigned long long w : 33;
	char tail;
};
static struct tight st = {'l', 17, 4000, -123456, 0x1ffffffffULL, 't'};
union ub {
	unsigned u;
	int low : 4;
	unsigned one : 1;
};
static union ub su = {0xfffffff9u};

static uint64_t
mix(const struct bits *p)
{
	return (uint64_t)p->a + (uint64_t)(p->b + 100) * 10 + (uint64_t)p->c * 10000 + (uint64_t)p->d +
	       (uint64_t)p->e * 3 + (uint64_t)p->f * 7 + (uint64_t)(p->g + 1000) * 100000000;
}

static uint64_t
mixt(const struct tight *p)
{
	return (uint64_t)p->lead + p->x * 1000 + p->y * 100000ULL + (uint64_t)(p->z + 1000000) * 10 + (uint64_t)p->w * 7 +
	       (uint64_t)p->tail * 3;
}

static uint64_t
bitcheck(int k)
{
	struct bits b = {7, 15, 1, 'x', 0xffffffffffULL, 0, 255};
	struct tight t = {'a', 31, 8191, 536870911, 5, 'z'};
	union ub u = {0};
	uint64_t r = 0;

	switch (k) {
	case 0:
		return mix(&sb);
	case 1:
		return mix(&b);
	case 2:
		b.a++;          /* wraps to 0 */
		b.b += 20;      /* wraps in 5 signed bits */
		b.c -= 2;       /* wraps in 24 bits */
		--b.g;
		b.e += 2;
		b.f = 2;
		return mix(&b);
	case 3:
		r = (b.a = 12);
		r = r * 100 + (b.b = 17) + 50;
		r = r * 100 + b.a++;
		r = r * 100 + ++b.a;
		return r * 1000 + mix(&b) % 1000;
	case 4:
		/* an unsigned field narrower than int is an int */
		b.a = 1;
		return (b.a - 2 < 0) * 10 + (b.c - 2 < 0);
	case 5:
		return mixt(&st);
	case 6:
		t.y = t.y + 1;
		t.z = -t.z;
		t.w <<= 30;
		t.x >>= 1;
		return mixt(&t);
	case 7:
		u.u = 0x50;
		u.low = -1;
		u.one ^= 1;
		return (uint64_t)u.u * 1000 + su.u % 1000 + (su.low + 16) * 1000000000ULL;
	default:
		return sizeof(struct bits) * 1000 + sizeof(struct tight);
	}
}

/* GNU statements and expressions */
#define MAX(a, b) ({ __typeof__(a) x_ = (a); __typeof__(b) y_ = (b); x_ > y_ ? x_ : y_; })

static int
twice(int v)
{
	return ({ int w = v * 2; w; });
}

static int
interp(const unsigned char *ip)
{
	static const void *tab[] = {&&halt, &&inc, &&dbl};
	int acc = 0;

	goto *tab[*ip++];
inc:
	acc++;
	goto *tab[*ip++];
dbl:
	acc *= 2;
	goto *tab[*ip++];
halt:
	return acc;
}

static int
jump(int n)
{
	void *to = n ? &&yes : &&no;
	int kept = n * 3;

	goto *to;
yes:
	return kept + 1;
no:
	return -1;
}

static int
range(int v)
{
	switch (v) {
	case 1 ... 5:
		return 1;
	case 7:
	case 10 ... 12:
		return 2;
	case -3 ... -1:
		return 3;
	default:
		return 0;
	}
}

struct old {
	int a, b, c;
};
static struct old od = {c: 3, a: 1};

static int evals;

static int
once(int v)
{
	evals++;
	return v;
}

/* AND of two constants where only the first is a mask of 8, 16 or 32 bits */
__attribute__((noinline)) static void
merge(unsigned long long *p)
{
	unsigned long long m = 0xffffffffULL, v = 0xcdef1234u, s = 0;
	*p = (*p & ~m) | ((v & m) << s);
}

struct wide {
	unsigned long long a : 8, b : 32;
};

/* a constant converted to _Bool is 1 when it is not 0, not its low bit */
struct flags {
	unsigned char pad : 2;
	_Bool f : 1;
};
static _Bool fold_a = -380, fold_b = (_Bool)4;
static int fold_c = (_Bool)256;
static struct flags fold_d = {1, -380};

/* a statement expression's value is made before its objects' cleanups run */
static int cleaned;

#define MAX2(a, b) ({ __typeof__(a) _a = (a); __typeof__(b) _b = (b); _a > _b ? _a : _b; })
#define CLAMP(x, l, h) ({ __typeof__(x) _x = (x); MAX2(l, _x < (h) ? _x : (h)); })

__attribute__((noinline)) static int
nested_labaddr(int k)
{
	void *lp = ({ k; ({ &&nested_ok; }); });
	goto *lp;
	return 0;
nested_ok:
	return 1;
}

static void
clean(int *p)
{
	cleaned = cleaned * 10 + *p;
	*p = 9;
}

struct cu_b {
	int64_t a[3];
};

struct cu_inner {
	int64_t x, y;
};

struct cu_outer {
	struct cu_inner in;
	int64_t z;
};

static int b_cleanups;
static struct cu_b g_b;

static void
clean_b(struct cu_b *b)
{
	b->a[0] = -1;
	b_cleanups++;
}

static void
unlock_b(int *g)
{
	(void)g;
	g_b.a[0] = -2;
	b_cleanups++;
}

static void
clean_outer(struct cu_outer *o)
{
	o->in.x = -3;
	b_cleanups++;
}

__attribute__((noinline)) static int64_t
take_b(struct cu_b b)
{
	return b.a[0];
}

static uint64_t
gnucheck(int k)
{
	static const unsigned char prog[] = {1, 1, 2, 1, 2, 2, 0};
	struct old lo = {b: 5, 6};
	int i = 3, sum = 0;
	uint64_t r = 0;

	switch (k) {
	case 0:
		return (uint64_t)(MAX(i++, 2)) * 100 + i + ({ 7; }) * 1000 + twice(21) * 100000;
	case 1:
		/* the values below a statement expression survive its statements and calls */
		return 1000 + ({ int j; for (j = 0; j < 4; j++) sum += twice(j); sum; }) * ({ twice(5) + once(0); });
	case 2:
		return interp(prog) * 1000 + jump(2) * 10 + jump(0) + 5;
	case 3:
		for (i = -4; i < 14; i++)
			r = r * 4 + range(i);
		return r;
	case 4:
		return od.a * 100000 + od.b * 10000 + od.c * 1000 + lo.a * 100 + lo.b * 10 + lo.c;
	case 6: {
		unsigned long long x = 0x1111111100000000ULL;
		merge(&x);
		return x;
	}
	case 7: {
		static struct wide w;
		w.a = 12;
		w.b = 0xcdef1234;
		return (uint64_t)w.a * 1000000000000ULL + w.b;
	}
	case 8:
		return fold_a * 1000 + fold_b * 100 + fold_c * 10 + fold_d.f;
	case 9: {
		cleaned = 0;
		int v = ({ __attribute__((cleanup(clean))) int a = 3; __attribute__((cleanup(clean))) int b = 4; a * 10 + b; });
		return (uint64_t)v * 1000 + (uint64_t)cleaned;
	}
	case 5:
		evals = 0;
		i = once(4) ?: once(9);
		sum = once(0) ?: once(9);
		return i * 1000 + sum * 100 + evals;
	case 10:
		return ({ struct old t = {1, 2, 3}; t; }).c + ({ struct old t = {4, 5, 6}; t; }).b * 10;
	case 11: {
		/* a statement expression ending in another statement expression or &&label keeps its type */
		int k = 3;
		double dv = 2.75;
		double h = CLAMP(k, 1, 2);
		int a = ({ k; ({ dv; }); });
		int64_t c = ({ k; ({ -k; }); });
		int d = 1 + ({ k; ({ k; }); });
		int jumped = nested_labaddr(k);
		return (uint64_t)(int)h * 10000 + (uint64_t)a * 1000 + (uint64_t)(c + 10) * 100 +
		       (uint64_t)d * 10 + (uint64_t)jumped;
	}
	case 12: {
		/* a struct value from a statement expression is copied before its scope's cleanups run */
		b_cleanups = 0;
		g_b.a[0] = 42;
		g_b.a[1] = 1;
		g_b.a[2] = 2;
		struct cu_b x = ({ struct cu_b q __attribute__((cleanup(clean_b))) = {{8, 9, 10}}; q; });
		struct cu_b y = ({ int g __attribute__((cleanup(unlock_b))) = 1; g_b; });
		struct cu_inner m = ({ struct cu_outer o __attribute__((cleanup(clean_outer))) = {{5, 6}, 7}; o.in; });
		struct cu_b t = 1 ? ({ struct cu_b q __attribute__((cleanup(clean_b))) = {{7, 8, 9}}; q; }) : g_b;
		int64_t arg = take_b(({ struct cu_b q __attribute__((cleanup(clean_b))) = {{6, 7, 8}}; q; }));
		int64_t mv = ({ struct cu_b q __attribute__((cleanup(clean_b))) = {{4, 5, 6}}; q; }).a[0];
		return (uint64_t)x.a[0] * 10000000ULL + (uint64_t)y.a[0] * 100000ULL +
		       (uint64_t)m.x * 10000ULL + (uint64_t)t.a[0] * 1000ULL +
		       (uint64_t)arg * 100ULL + (uint64_t)mv * 10ULL + (uint64_t)b_cleanups;
	}
	default:
		return 0;
	}
}

uint64_t
check(int k)
{
	if (k >= 16)
		return gnucheck(k - 16);
	if (k >= 7)
		return bitcheck(k - 7);
	switch (k) {
	case 0:
		return TAIL(100, 1, 2, 3);
	case 1:
		return ALL(4, 5, 6);
	case 2:
		x[0] = 2;
		x[0] |= bump();
		return x[0];
	case 3:
		x[1] = 5;
		*slot() += bump() + x[0];
		return x[1];
	case 4:
		f1.v[2] += 1;
		return (uint64_t)f1.v[0] * 10000 + f1.v[1] * 100 + f1.v[2] + (uint64_t)after1 * 1000000;
	case 5:
		return (uint64_t)f2.s[0] << 24 | f2.s[1] << 16 | f2.s[2] << 8 | f2.s[3] | (uint64_t)f2.s[4] << 32;
	case 6:
		return (uint64_t)f3.v[3] * 100 + f3.v[0] + (uint64_t)after2 * 1000 + sizeof f3 * 100000;
	default:
		return 0;
	}
}

const int ncheck = 29;
