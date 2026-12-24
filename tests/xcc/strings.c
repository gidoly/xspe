/* strings.c - <string.h> ([C23] 7.26) on random and edge-case strings: one golden for the host's C library and
 * xcc's (src/lib/libc), which no file of this program defines. check(k) is a hash of one batch of answers
 * (tests/xcc/runfile.lisp, driver.c). A comparison counts by its sign: ISO C leaves its value to the library. */
#define _GNU_SOURCE
#include <errno.h>
#include <stdint.h>
#include <string.h>
#include <strings.h>

#define N 48
static unsigned seed, sum;

static unsigned
rnd(unsigned n)
{
	seed ^= seed << 13;
	seed ^= seed >> 17;
	seed ^= seed << 5;
	return seed % n;
}

static void
mix(long v)
{
	sum = (sum ^ (unsigned)v) * 16777619u;
}

static void
cmp(int v)
{
	mix((v > 0) - (v < 0));
}

static void
at(const void *p, const void *base)
{
	mix(p ? (const char *)p - (const char *)base : -1000);
}

static void
bytes(const char *p, size_t n)
{
	size_t i;

	for (i = 0; i < n; i++)
		mix((unsigned char)p[i]);
}

/* few different characters, some upper case and some above 127, so that searches match and signs matter */
static void
fill(char *s)
{
	static const char set[] = "aabbAB c,;\200\377z";
	unsigned i, n = rnd(rnd(4) ? 8 : N / 2);

	for (i = 0; i < N; i++)
		s[i] = set[rnd(sizeof set - 1)];
	s[n] = 0;
}

static void
one(void)
{
	char a[N], b[N], d[2 * N], e[2 * N], *save, *t;
	size_t n = rnd(N / 2), k;
	int c, i;

	fill(a);
	fill(b);
	c = rnd(3) ? (unsigned char)a[rnd(N / 4)] : (int)rnd(600) - 300;

	mix(strlen(a));
	mix(strnlen(a, n));
	cmp(strcmp(a, b));
	cmp(strcoll(a, b));
	cmp(strncmp(a, b, n));
	cmp(memcmp(a, b, n));
	cmp(strcasecmp(a, b));
	cmp(strncasecmp(a, b, n));
	at(strchr(a, c), a);
	at(strrchr(a, c), a);
	at(memchr(a, c, n), a);
	mix(strspn(a, b));
	mix(strcspn(a, b));
	at(strpbrk(a, b), a);
	if (rnd(2))
		b[rnd(4)] = 0;
	at(strstr(a, b), a);
	at(strcasestr(a, b), a);
	at(memmem(a, n, b, strnlen(b, 3)), a);
	mix(ffs(c));

	memset(d, '.', sizeof d);
	at(strcpy(d, a), d);
	at(strcat(d, b), d);
	at(strncat(d, a, n), d);
	bytes(d, sizeof d);
	memset(d, '.', sizeof d);
	at(strncpy(d, a, n), d);
	at(memcpy(d + N, b, n), d);
	k = rnd(8);
	at(memset(d + 3, c, k), d);
	bytes(d, sizeof d);
	/* overlaps both ways; c is done with as a character */
	i = c;
	k = rnd(16); /* one rnd in each statement: C leaves the order of arguments open */
	c = rnd(16);
	at(memmove(d + k, d + c, n), d);
	c = i;
	bytes(d, sizeof d);
	memset(e, '.', sizeof e);
	at(memccpy(e, a, c, n), e);
	bytes(e, N);
	k = strxfrm(e + N, a, n);
	mix(k);
	if (k < n) /* else what the array holds is indeterminate */
		bytes(e + N, k + 1);

	strcpy(d, a);
	for (t = strtok(d, b); t; t = strtok(NULL, b)) {
		at(t, d);
		mix(strlen(t));
	}
	at(strtok(NULL, b), d);
	strcpy(d, a);
	for (t = strtok_r(d, ", ", &save), k = 0; t && k < N; t = strtok_r(NULL, ", ", &save), k++) {
		at(t, d);
		at(save, d);
		mix(strlen(t));
	}
	at(save, d);
}

static void
text(const char *s)
{
	bytes(s, strlen(s) + 1);
}

const int ncheck = 21;

uint64_t
check(int k)
{
	int j;

	sum = 2166136261u;
	if (k < 20) {
		seed = 2463534242u + 7919u * (unsigned)k;
		for (j = 0; j < 100; j++)
			one();
	} else {
		/* the texts of the numbers the two libraries both have (form.lisp, :error-texts) */
		for (j = -1; j <= 40; j++)
			text(strerror(j));
		text(strerror(EOVERFLOW));
		text(strerror(12345678));
		text(strstr("abc", ""));
		text(strrchr("a/b/c", '/'));
	}
	return sum;
}
