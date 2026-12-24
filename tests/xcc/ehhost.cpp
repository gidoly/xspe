// SPDX-License-Identifier: GPL-3.0-or-later
// The host side of xcc_eh (eh.cmake): C++ that calls the functions of eh.c, throws through them from the host
// functions they call, catches what comes out, and ends threads inside them. It prints each case's log, the
// numbers the cleanups said in the order they ran.
#include <cstdio>
#include <pthread.h>
#include <unistd.h>

extern "C" {
long eh_one(long);
long eh_through(long);
void eh_indirect(long);
void eh_stack(long);
void eh_loop(long);
long eh_keep(long);
void eh_in_cleanup(long);
void eh_exit(void);
void eh_cancelled(void);
void eh_spawn(void);
}

struct Thrown {
	long v;
};

static long said[64];
static int nsaid;
static int destroyed;
static volatile int waiting;

struct Counted {
	~Counted() { destroyed++; }
};

extern "C" void eh_say(long v)
{
	if (nsaid < 64)
		said[nsaid++] = v;
}

extern "C" void eh_throw(long v) { throw Thrown{v}; }

extern "C" void eh_throw9(long a, long, long, long, long, long, long, long, long i)
{
	throw Thrown{a * 100 + i};
}

// a host frame between two of the image's: the catch is here, the caller goes on
extern "C" long eh_catch(long (*f)(long), long v)
{
	Counted c;

	try {
		return f(v);
	} catch (const Thrown &t) {
		return t.v;
	}
}

extern "C" void eh_exit_thread(void)
{
	Counted c;

	pthread_exit((void *)7);
}

extern "C" void eh_wait(void)
{
	Counted c;

	waiting = 1;
	for (;;)
		pause();
}

static void log(const char *name, long r)
{
	std::printf("%s: %ld |", name, r);
	for (int i = 0; i < nsaid; i++)
		std::printf(" %ld", said[i]);
	std::printf("\n");
	nsaid = 0;
}

template <class F> static void run(const char *name, F f)
{
	long r;

	try {
		Counted c;

		r = f();
	} catch (const Thrown &t) {
		r = -t.v;
	}
	log(name, r);
}

static void *exits(void *)
{
	Counted c;

	eh_exit();
	return nullptr;
}

static void *waits(void *)
{
	Counted c;

	eh_cancelled();
	return nullptr;
}

int main()
{
	pthread_t t;
	void *r;

	run("returns", [] { return eh_one(0); });
	run("throws", [] { return eh_one(9); });
	run("deep", [] { return eh_through(3); });
	run("indirect", [] { eh_indirect(11); return 0L; });
	run("stack", [] { eh_stack(12); return 0L; });
	run("loop", [] { eh_loop(2); return 0L; });
	run("keep", [] { return eh_keep(1000); });
	run("in-cleanup", [] { eh_in_cleanup(13); return 0L; });
	// the thread's state is as it was after any number of unwinds
	long sum = 0;
	for (int i = 0; i < 20000; i++) {
		try {
			eh_through(20);
		} catch (const Thrown &t) {
			sum += t.v;
		}
		nsaid = 0;
	}
	run("after", [sum] { return sum + eh_one(0); });
	pthread_create(&t, nullptr, exits, nullptr);
	pthread_join(t, &r);
	log("exit", (long)r);
	pthread_create(&t, nullptr, waits, nullptr);
	while (!waiting)
		usleep(1000);
	pthread_cancel(t);
	pthread_join(t, &r);
	log("cancel", r == PTHREAD_CANCELED);
	run("spawn", [] { eh_spawn(); return 0L; });
	run("still", [] { return eh_one(0); });
	std::printf("host destructors: %d\n", destroyed);
	return 0;
}
