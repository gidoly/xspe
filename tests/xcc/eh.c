/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The bitcode side of xcc_eh (eh.cmake): an image xcc made with --native -fexceptions, entered by the C++
 * host ehhost.cpp, which throws C++ exceptions from the host functions these call, catches them outside and
 * between frames of the image, and ends threads inside them. Each cleanup tells the host its number, so that
 * the host's log is the order in which they ran. */
#include <pthread.h>

void eh_say(long v);
void eh_throw(long v);
long eh_catch(long (*f)(long), long v);
void eh_throw9(long a, long b, long c, long d, long e, long f, long g, long h, long i);
void eh_exit_thread(void);
void eh_wait(void);

static void out(long *p) { eh_say(*p); }
#define C(name, v) __attribute__((cleanup(out))) long name = (v)

/* one frame, the normal ways out and the unwind */
long eh_one(long k)
{
	C(a, 1);
	{
		C(b, 2);
		if (k)
			eh_throw(k);
	}
	return a + 10;
}

/* frames with cleanups, one without any between them, nested scopes */
long eh_deep(long n)
{
	C(c, 30 + n);
	if (n == 0)
		eh_throw(5);
	return eh_deep(n - 1) + c;
}
static long pass(long n) { return eh_deep(n) * 3; }
long eh_through(long n)
{
	C(a, 40);
	{
		C(b, 41);
		return pass(n) + a + b;
	}
}

/* a call through a pointer, and a host call whose arguments go on the stack */
static void thrower(long v) { eh_throw(v); }
void (*volatile eh_pointer)(long) = thrower;
void eh_indirect(long k)
{
	C(a, 50);
	eh_pointer(k);
	eh_say(-1);
}
void eh_stack(long k)
{
	C(a, 60);
	eh_throw9(k, 2, 3, 4, 5, 6, 7, 8, 9);
	eh_say(-1);
}

/* a throw in a loop's scope; the objects before the loop go after */
void eh_loop(long n)
{
	C(o, 70);
	for (long i = 0; i < 5; i++) {
		C(a, 71 + i);
		if (i == n)
			eh_throw(7);
	}
}

/* many values live across a call that comes back after the host caught, inside it, what a callee with many
 * values of its own threw: they are what they were */
long eh_clobber(long x)
{
	volatile long seed = x;
	long a = seed + 1, b = seed + 2, c = seed + 3, d = seed + 4, e = seed + 5, f = seed + 6, g = seed + 7,
	     h = seed + 8, i = seed + 9, j = seed + 10;
	for (long k = 0; k < 3; k++) {
		a += b * j; b += c ^ a; c += d + b; d += e * 3 + c; e += f + d; f += g ^ e;
		g += h + f; h += i * 5 + g; i += j + h; j += a + i;
	}
	eh_throw(a + b + c + d + e + f + g + h + i + j);
	return a + b + c + d + e + f + g + h + i + j;
}
long eh_keep(long x)
{
	volatile long seed = x;
	long a = seed * 3, b = seed * 5, c = seed * 7, d = seed * 11, e = seed * 13, f = seed * 17, g = seed * 19,
	     h = seed * 23, i = seed * 29, j = seed * 31;
	long got = 0;

	for (long k = 0; k < 4; k++) {
		C(n, 80 + k);
		got += eh_catch(eh_clobber, k);
		a += got; b += a; c += b; d += c; e += d; f += e; g += f; h += g; i += h; j += i;
	}
	return a ^ b ^ c ^ d ^ e ^ f ^ g ^ h ^ i ^ j ^ got;
}

/* a cleanup that itself throws and catches, while another unwind goes on */
static long inner_throw(long v) { C(z, 91); eh_throw(v); return z; }
static void catching(long *p) { eh_say(*p); eh_catch(inner_throw, 3); eh_say(*p + 1); }
void eh_in_cleanup(long k)
{
	C(o, 90);
	__attribute__((cleanup(catching))) long a = 92;
	eh_throw(k);
}

/* forced unwinds: pthread_exit and cancellation inside a frame with a cleanup */
void eh_exit(void)
{
	C(a, 95);
	{
		C(b, 96);
		eh_exit_thread();
	}
	eh_say(-1);
}
/* a thread that the bitcode makes through the host's pthread_create, which the host ends inside a cleanup */
static void *ends(void *p)
{
	C(a, 98);
	eh_exit_thread();
	return p;
}
void eh_spawn(void)
{
	pthread_t t;
	void *r = 0;

	if (pthread_create(&t, 0, ends, 0) == 0)
		pthread_join(t, &r);
	eh_say((long)r);
}

void eh_cancelled(void)
{
	C(a, 97);
	eh_wait();
	eh_say(-1);
}

/* recursion with no end, run by `eh deep` and `eh uncaught` alone (the C compiler's build would fault): by name,
 * through a pointer, and through the host and back; each frame counts itself in and its cleanup counts it out */
void eh_in(void);
void eh_out(void);
long eh_back(long (*f)(long), long n);
static void leave(long *p) { eh_out(); (void)p; }
#define IN __attribute__((cleanup(leave))) long one = 1; eh_in()
long eh_bottomless(long n)
{
	IN;
	return eh_bottomless(n + 1) + one;
}
long (*volatile eh_deeper)(long);
static long pointed(long n)
{
	IN;
	return eh_deeper(n + 1) + one;
}
long eh_by_pointer(long n)
{
	eh_deeper = pointed;
	return pointed(n);
}
long eh_bounce(long n)
{
	IN;
	return eh_back(eh_bounce, n + 1) + one;
}
long eh_bounded(long n)
{
	IN;
	return n ? eh_bounded(n - 1) + one : 0;
}
