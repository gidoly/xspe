/* SPDX-License-Identifier: GPL-3.0-or-later */
/* __attribute__((cleanup)) [GCC16]: each way out of a scope. check(k) is a
 * trace, a hexadecimal digit for each cleanup that ran and each point that was
 * passed, in order. The C compiler of the build gives the same file the same
 * trace, which is the golden file's source. */
#include <stdint.h>

static uint64_t trace;
static void say(int d) { trace = trace * 16 + (unsigned)d; }
static void out(int *p) { say(*p); }

#define C(name, d) __attribute__((cleanup(out))) int name = (d)

static void fall(void)
{
	C(a, 1);
	{
		C(b, 2);
		say(3);
	}
	C(c, 4);
}

static int value(int *p) { say(5); return *p + 100; }

/* the value is worked out before the cleanups run */
static int ret(int k)
{
	C(a, 1);
	C(b, 2);
	if (k)
		return value(&a);
	{
		C(c, 3);
		return a + b + c;
	}
}

static void retvoid(int k)
{
	C(a, 6);
	if (k) {
		C(b, 7);
		return;
	}
	say(8);
}

/* the cleanup changes the object after the return value was read */
static void zap(int *p) { *p = 0; say(9); }
static int copied(void)
{
	__attribute__((cleanup(zap))) int a = 77;
	return a;
}

struct big { uint64_t x, y, z; };
static void zapbig(struct big *p) { p->x = p->y = p->z = 0; say(10); }
static struct big retbig(void)
{
	__attribute__((cleanup(zapbig))) struct big b = {1, 2, 3};
#ifdef __clang__
	return *&b; /* Clang makes the object of `return b` the result itself, and the cleanup empties it */
#else
	return b;
#endif
}

static void loops(void)
{
	int i;

	for (i = 0; i < 4; i++) {
		C(a, i + 1);
		if (i == 1)
			continue;
		if (i == 2)
			break;
		say(15);
	}
	say(14);
	i = 0;
	while (i < 2) {
		C(b, ++i + 4);
	}
	i = 0;
	do {
		C(c, ++i + 8);
		if (i < 2)
			continue;
	} while (i < 2);
}

/* a for's first clause lives as long as the loop, past break and continue */
static void forinit(void)
{
	for (__attribute__((cleanup(out))) int i = 0; i < 3; i++) {
		if (i == 1)
			continue;
		say(10);
		if (i == 2)
			break;
	}
	say(11);
}

static void sw(int k)
{
	C(o, 1);
	switch (k) {
	case 0: {
		C(a, 2);
		break;
	}
	case 1: {
		C(b, 3);
		say(4);
	}
		/* fall through */
	case 2:
		say(5);
		break;
	default:
		for (int i = 0; i < 2; i++) {
			C(c, 6 + i);
			switch (i) {
			case 0:
				continue;
			default:
				break;
			}
			say(8);
		}
		return;
	}
	say(9);
}

static void jumps(void)
{
	int n = 0;

	{
		C(a, 1);
again:
		{
			C(b, 2);
			if (++n < 3)
				goto again;
			{
				C(c, 3);
				goto over;
			}
		}
	}
over:
	say(4);
back:
	{
		C(d, n);
		if (++n < 6)
			goto back;
	}
	{
		C(e, 7);
		goto end;
end:
		say(8);
	}
}

/* each kind of object, and a function that takes void * */
static void any(void *p) { say(*(unsigned char *)p & 15); }
typedef void (*fp)(void);
static void outp(int **p) { say(**p); }
static void kinds(void)
{
	int three = 3, five = 5;
	__attribute__((cleanup(any))) char s[4] = {1, 0, 0, 0};
	__attribute__((__cleanup__(any))) struct big b = {2, 0, 0};
	__attribute__((cleanup(outp))) int *p = &three, *q = &five;
	int __attribute__((cleanup(out))) x = 4, y = 6;
	C(z, 7), w = 8;
	(void)w;
}

/* calls inside a cleanup's scope and from a cleanup */
static void nest(int *p)
{
	C(inner, *p + 1);
	say(*p);
}
static void deep(int n)
{
	__attribute__((cleanup(nest))) int a = n;
	if (n > 1)
		deep(n - 2);
}

/* cleanups that stay calls, which leave their own values in the result's register */
static __attribute__((noinline)) int other(int x) { return x * 3; }
static __attribute__((noinline)) void busy(int *p) { say(other(*p) & 15); }
static int kept(void)
{
	__attribute__((cleanup(busy))) int a = 4;
	return a + 1;
}
static struct big keptbig(void)
{
	__attribute__((cleanup(busy))) int a = 5;
	struct big b = {7, 8, 9};
	return b;
}

uint64_t check(int k)
{
	struct big b;

	trace = 0;
	switch (k) {
	case 0: fall(); break;
	case 1: say(ret(1) - 100); break;
	case 2: say(ret(0)); break;
	case 3: retvoid(1); retvoid(0); break;
	case 4: { int v = copied(); say(v == 77); } break;
	case 5: b = retbig(); say((int)(b.x + b.y + b.z)); break;
	case 6: loops(); break;
	case 7: forinit(); break;
	case 8: sw(0); sw(1); break;
	case 9: sw(2); sw(7); break;
	case 10: jumps(); break;
	case 11: kinds(); break;
	case 12: deep(5); break;
	case 13: { int v = kept(); say(v); } b = keptbig(); say((int)(b.x + b.z)); break;
	}
	return trace;
}

const int ncheck = 14;
