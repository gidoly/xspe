/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * stdio.c: <stdio.h> ([C23] 7.23), xcc's C library: streams over the sys
 * call's files, and the printf family.
 *
 * A stream has one buffer; it reads or writes, and a seek or a flush between
 * the two empties it. stderr has none; stdout and the others write when the
 * buffer is full, on fflush and fclose, and when the program ends (exit
 * calls __xcc_at_exit_flush, sys.c).
 *
 * The floating conversions are exact: the double is written out in full as
 * a decimal (or hexadecimal) number with integers of base 10^9, then rounded
 * once, to nearest with ties to even, to the digits asked. So every
 * conversion is correctly rounded, as glibc's are, and gives the same text.
 */
#include <errno.h>
#include <limits.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <xcc/sys.h>

#define BUF 4096
#define F_READ 1	/* opened for reading */
#define F_WRITE 2	/* for writing */
#define F_EOF 4
#define F_ERR 8
#define F_UNBUF 16	/* no buffer: stderr */
#define F_APPEND 32
#define F_FREE 64	/* the FILE is malloc's (fopen), not a static one */
#define F_LINEBUF 128	/* _IOLBF: flush on newline */

struct __FILE {
	int fd, flags;
	int writing;		/* the buffer holds bytes to write, not read */
	size_t pos, len;	/* reading: the next byte and the end */
	unsigned char buf[BUF];
};

static FILE g_in = {0, F_READ, 0, 0, 0, {0}};
static FILE g_out = {1, F_WRITE, 0, 0, 0, {0}};
static FILE g_err = {2, F_WRITE | F_UNBUF, 0, 0, 0, {0}};
FILE *stdin = &g_in;
FILE *stdout = &g_out;
FILE *stderr = &g_err;

/* MinGW-w64's <stdio.h> expands stdin/stdout/stderr to __acrt_iob_func(0/1/2) on Windows. */
FILE *__acrt_iob_func(unsigned idx)
{
	if (idx == 0)
		return &g_in;
	if (idx == 1)
		return &g_out;
	if (idx == 2)
		return &g_err;
	return 0;
}

/* sys.c's hook: called when the program ends */
extern void (*__xcc_at_exit_flush)(void);

#define OPEN_MAX 64
static FILE *g_open[OPEN_MAX];	/* the streams fopen made, for the end's flush */

static long long
sys_err(long long r)
{
	if (r < 0) {
		errno = (int)-r;
		return -1;
	}
	return r;
}

/* the bytes the buffer holds to write, written; 0 or EOF */
static int
drain(FILE *f)
{
	size_t at = 0;

	while (f->writing && at < f->len) {
		long long n = __xcc_sys(XCC_SYS_WRITE, f->fd, (long long)(uintptr_t)(f->buf + at),
		    (long long)(f->len - at), 0, 0, 0);

		if (n <= 0) {
			f->flags |= F_ERR;
			errno = n < 0 ? (int)-n : EIO;
			return EOF;
		}
		at += (size_t)n;
	}
	f->len = 0;
	f->writing = 0;
	return 0;
}

static void
flush_all(void)
{
	int i;

	fflush(stdout);
	for (i = 0; i < OPEN_MAX; i++)
		if (g_open[i])
			fflush(g_open[i]);
}

static void
hook(void)
{
	__xcc_at_exit_flush = flush_all;
}

int
fflush(FILE *f)
{
	if (f == NULL) {
		flush_all();
		return 0;
	}
	if (f->writing)
		return drain(f);
	if (f->pos < f->len) {
		/* what was read ahead is given back to the file */
		__xcc_sys(XCC_SYS_SEEK, f->fd, -(long long)(f->len - f->pos), 1, 0, 0, 0);
	}
	f->pos = f->len = 0;
	return 0;
}

static int
put(FILE *f, const void *p, size_t n)
{
	const unsigned char *b = p;
	int has_nl;

	hook();
	if (!(f->flags & F_WRITE)) {
		f->flags |= F_ERR;
		errno = EBADF;
		return EOF;
	}
	has_nl = (f->flags & F_LINEBUF) && memchr(b, '\n', n) != NULL;
	if (!f->writing) {
		fflush(f);
		f->writing = 1;
		f->len = 0;
	}
	while (n > 0) {
		size_t k = BUF - f->len < n ? BUF - f->len : n;

		memcpy(f->buf + f->len, b, k);
		f->len += k;
		b += k;
		n -= k;
		if (f->len == BUF && drain(f) == EOF)
			return EOF;
		f->writing = 1;
	}
	if ((f->flags & F_UNBUF) || has_nl)
		return drain(f);
	return 0;
}

size_t
fwrite(const void *restrict p, size_t s, size_t n, FILE *restrict f)
{
	if (s == 0 || n == 0)
		return 0;
	return put(f, p, s * n) == EOF ? 0 : n;
}

int
fputc(int c, FILE *f)
{
	unsigned char b = (unsigned char)c;

	return put(f, &b, 1) == EOF ? EOF : b;
}

int putc(int c, FILE *f) { return fputc(c, f); }
int putchar(int c) { return fputc(c, stdout); }

int
fputs(const char *restrict s, FILE *restrict f)
{
	return put(f, s, strlen(s)) == EOF ? EOF : 0;
}

int
puts(const char *s)
{
	if (fputs(s, stdout) == EOF)
		return EOF;
	return fputc('\n', stdout) == EOF ? EOF : 0;
}

/* the next byte, reading ahead into the buffer */
int
fgetc(FILE *f)
{
	if (!(f->flags & F_READ)) {
		f->flags |= F_ERR;
		errno = EBADF;
		return EOF;
	}
	if (f->writing && drain(f) == EOF)
		return EOF;
	if (f->pos == f->len) {
		long long n = __xcc_sys(XCC_SYS_READ, f->fd, (long long)(uintptr_t)f->buf, BUF, 0, 0, 0);

		if (n <= 0) {
			f->flags |= n == 0 ? F_EOF : F_ERR;
			if (n < 0)
				errno = (int)-n;
			return EOF;
		}
		f->pos = 0;
		f->len = (size_t)n;
	}
	return f->buf[f->pos++];
}

int getc(FILE *f) { return fgetc(f); }
int getchar(void) { return fgetc(stdin); }

int
ungetc(int c, FILE *f)
{
	if (c == EOF || f->pos == 0)
		return EOF;
	f->buf[--f->pos] = (unsigned char)c;
	f->flags &= ~F_EOF;
	return (unsigned char)c;
}

char *
fgets(char *restrict s, int n, FILE *restrict f)
{
	int i = 0, c;

	if (n <= 0)
		return NULL;
	while (i + 1 < n && (c = fgetc(f)) != EOF) {
		s[i++] = (char)c;
		if (c == '\n')
			break;
	}
	if (i == 0)
		return NULL;
	s[i] = 0;
	return s;
}

size_t
fread(void *restrict p, size_t s, size_t n, FILE *restrict f)
{
	unsigned char *b = p;
	size_t want = s * n, got = 0;
	int c;

	if (s == 0 || n == 0)
		return 0;
	while (got < want && (c = fgetc(f)) != EOF)
		b[got++] = (unsigned char)c;
	return got / s;
}

/* "r", "w", "a", each with "+" and "b" (which changes nothing) */
static int
parse_mode(const char *m, int *flags_out, int *oflags_out)
{
	int flags, oflags;

	switch (m[0]) {
	case 'r': flags = F_READ; oflags = 0; break;
	case 'w': flags = F_WRITE; oflags = 1 | 0x40 | 0x200; break;
	case 'a': flags = F_WRITE | F_APPEND; oflags = 1 | 0x40 | 0x400; break;
	default:
		errno = EINVAL;
		return -1;
	}
	if (strchr(m, '+')) {
		flags |= F_READ | F_WRITE;
		oflags = (oflags & ~3) | 2;
	}
	*flags_out = flags;
	*oflags_out = oflags;
	return 0;
}

FILE *
fopen(const char *restrict p, const char *restrict m)
{
	int flags, oflags, i;
	long long fd;
	FILE *f;

	if (parse_mode(m, &flags, &oflags) < 0)
		return NULL;
	for (i = 0; i < OPEN_MAX && g_open[i]; i++)
		;
	if (i == OPEN_MAX) {
		errno = EMFILE;
		return NULL;
	}
	fd = sys_err(__xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)p, oflags, 0666, 0, 0, 0));
	if (fd < 0)
		return NULL;
	f = calloc(1, sizeof *f);
	if (f == NULL) {
		__xcc_sys(XCC_SYS_CLOSE, fd, 0, 0, 0, 0, 0);
		return NULL;
	}
	f->fd = (int)fd;
	f->flags = flags | F_FREE;
	g_open[i] = f;
	return f;
}

FILE *
fdopen(int fd, const char *m)
{
	int flags, oflags, i;
	FILE *f;

	if (fd < 0) {
		errno = EBADF;
		return NULL;
	}
	if (parse_mode(m, &flags, &oflags) < 0)
		return NULL;
	for (i = 0; i < OPEN_MAX && g_open[i]; i++)
		;
	if (i == OPEN_MAX) {
		errno = EMFILE;
		return NULL;
	}
	f = calloc(1, sizeof *f);
	if (f == NULL)
		return NULL;
	f->fd = fd;
	f->flags = flags | F_FREE;
	g_open[i] = f;
	return f;
}

FILE *
freopen(const char *restrict p, const char *restrict m, FILE *restrict f)
{
	int flags, oflags, keep;
	long long fd;

	fflush(f);
	if (f->fd >= 0)
		__xcc_sys(XCC_SYS_CLOSE, f->fd, 0, 0, 0, 0, 0);
	f->fd = -1;
	f->writing = 0;
	f->pos = f->len = 0;
	if (p == NULL) {
		errno = ENOSYS;
		return NULL;
	}
	if (parse_mode(m, &flags, &oflags) < 0)
		return NULL;
	fd = sys_err(__xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)p, oflags, 0666, 0, 0, 0));
	if (fd < 0)
		return NULL;
	keep = f->flags & F_FREE;
	f->fd = (int)fd;
	f->flags = flags | keep;
	return f;
}

int
fclose(FILE *f)
{
	int r = fflush(f), i;

	if (sys_err(__xcc_sys(XCC_SYS_CLOSE, f->fd, 0, 0, 0, 0, 0)) < 0)
		r = EOF;
	for (i = 0; i < OPEN_MAX; i++)
		if (g_open[i] == f)
			g_open[i] = NULL;
	if (f->flags & F_FREE)
		free(f);
	return r;
}

int
fseek(FILE *f, long o, int w)
{
	if (fflush(f) == EOF)
		return -1;
	if (sys_err(__xcc_sys(XCC_SYS_SEEK, f->fd, o, w, 0, 0, 0)) < 0)
		return -1;
	f->flags &= ~F_EOF;
	return 0;
}

long
ftell(FILE *f)
{
	long long at = sys_err(__xcc_sys(XCC_SYS_SEEK, f->fd, 0, 1, 0, 0, 0));

	if (at < 0)
		return -1;
	if (f->writing)
		return (long)(at + (long long)f->len);
	return (long)(at - (long long)(f->len - f->pos));
}

/* fseek and ftell with an off_t ([POSIX] fseeko): long and off_t are both 64 bits here */
int fseeko(FILE *f, off_t o, int w) { return fseek(f, (long)o, w); }
off_t ftello(FILE *f) { return (off_t)ftell(f); }

void rewind(FILE *f) { fseek(f, 0, SEEK_SET); f->flags &= ~F_ERR; }
int feof(FILE *f) { return (f->flags & F_EOF) != 0; }
int ferror(FILE *f) { return (f->flags & F_ERR) != 0; }
void clearerr(FILE *f) { f->flags &= ~(F_EOF | F_ERR); }
int fileno(FILE *f) { return f->fd; }
int _fileno(FILE *f) { return f->fd; }

int
setvbuf(FILE *restrict f, char *restrict b, int m, size_t n)
{
	(void)b, (void)n;
	if (m != _IOFBF && m != _IOLBF && m != _IONBF) {
		errno = EINVAL;
		return -1;
	}
	if (fflush(f) == EOF)
		return -1;
	f->flags &= ~(F_UNBUF | F_LINEBUF);
	if (m == _IONBF)
		f->flags |= F_UNBUF;
	else if (m == _IOLBF)
		f->flags |= F_LINEBUF;
	return 0;
}

void
perror(const char *s)
{
	int e = errno;

	if (s && *s)
		fprintf(stderr, "%s: %s\n", s, strerror(e));
	else
		fprintf(stderr, "%s\n", strerror(e));
}

int
remove(const char *p)
{
	return (int)sys_err(__xcc_sys(XCC_SYS_UNLINK, (long long)(uintptr_t)p, 0, 0, 0, 0, 0));
}

int
rename(const char *a, const char *b)
{
	return (int)sys_err(__xcc_sys(XCC_SYS_RENAME, (long long)(uintptr_t)a, (long long)(uintptr_t)b, 0, 0, 0, 0));
}

/* a file of its own that is gone once closed: created, opened, and its name
 * removed at once */
FILE *
tmpfile(void)
{
	static unsigned serial;
	char name[64], digits[24];
	FILE *f;
	int tries;

	for (tries = 0; tries < 100; tries++) {
		unsigned long long v = (unsigned long long)__xcc_sys(XCC_SYS_GETPID, 0, 0, 0, 0, 0, 0) * 1000 + serial++;
		int n = 0;

		strcpy(name, "/tmp/xcc-tmp-");
		do {
			digits[n++] = (char)('0' + v % 10);
			v /= 10;
		} while (v);
		while (n)
			strncat(name, &digits[--n], 1);
		f = fopen(name, "w+");
		if (f) {
			remove(name);
			return f;
		}
	}
	return NULL;
}

/* ---- the printf family ---- */

/* where the text goes: a stream, or a buffer of size room (what does not fit
 * is counted, not written) */
struct out {
	FILE *f;
	char *p;
	size_t room, n;
	int err;
};

static void
emit(struct out *o, const char *s, size_t n)
{
	if (o->f) {
		if (put(o->f, s, n) == EOF)
			o->err = 1;
	} else {
		size_t i;

		for (i = 0; i < n; i++)
			if (o->n + i + 1 < o->room)
				o->p[o->n + i] = s[i];
	}
	o->n += n;
}

static void
pad(struct out *o, char c, long n)
{
	char b[32];
	long k;

	memset(b, c, sizeof b);
	for (; n > 0; n -= k) {
		k = n < (long)sizeof b ? n : (long)sizeof b;
		emit(o, b, (size_t)k);
	}
}

#define FL_LEFT 1
#define FL_PLUS 2
#define FL_SPACE 4
#define FL_ALT 8
#define FL_ZERO 16

/* a converted field: sign or prefix, zeros to reach the precision, the
 * digits, laid out in the width */
static void
field(struct out *o, int fl, long width, const char *pre, long zeros, const char *s, size_t n)
{
	long len = (long)strlen(pre) + zeros + (long)n;

	if (!(fl & FL_LEFT) && !(fl & FL_ZERO))
		pad(o, ' ', width - len);
	emit(o, pre, strlen(pre));
	if (!(fl & FL_LEFT) && (fl & FL_ZERO))
		pad(o, '0', width - len);
	pad(o, '0', zeros);
	emit(o, s, n);
	if (fl & FL_LEFT)
		pad(o, ' ', width - len);
}

/* ---- exact decimal digits of a double ----
 * A big number in base 10^9, least significant limb first: a double's
 * integer m times 2^e (e >= 0) or times 5^-e (e < 0, the decimal point then
 * -e digits from the right) has at most 767 digits. */
#define LIMBS 100

struct big {
	uint32_t l[LIMBS];
	int n;
};

static void
big_mul(struct big *b, uint32_t m)
{
	uint64_t carry = 0;
	int i;

	for (i = 0; i < b->n; i++) {
		uint64_t v = (uint64_t)b->l[i] * m + carry;

		b->l[i] = (uint32_t)(v % 1000000000u);
		carry = v / 1000000000u;
	}
	while (carry) {
		b->l[b->n++] = (uint32_t)(carry % 1000000000u);
		carry /= 1000000000u;
	}
}

/* the digits of b, most significant first, no leading zero (a 0 is "0") */
static int
big_digits(const struct big *b, char *d)
{
	int i, k, n = 0;
	char t[10];

	for (i = b->n - 1; i >= 0; i--) {
		uint32_t v = b->l[i];

		for (k = 8; k >= 0; k--) {
			t[k] = (char)('0' + v % 10);
			v /= 10;
		}
		for (k = 0; k < 9; k++)
			if (n > 0 || t[k] != '0' || (i == 0 && k == 8))
				d[n++] = t[k];
	}
	return n;
}

/* a finite positive v as digits d (no leading zero) and the place of the
 * point: v = 0.d * 10^point; a zero is no digit */
static int
decimal(double v, char *d, int *point)
{
	uint64_t bits, m;
	int e, n, i;
	struct big b;

	memcpy(&bits, &v, sizeof bits);
	m = bits & 0xFFFFFFFFFFFFFull;
	e = (int)(bits >> 52 & 0x7FF);
	if (e == 0)
		e = -1074;
	else {
		m |= 1ull << 52;
		e -= 1075;
	}
	if (m == 0) {
		*point = 1;
		return 0;
	}
	b.n = 0;
	b.l[b.n++] = (uint32_t)(m % 1000000000u);
	if (m / 1000000000u)
		b.l[b.n++] = (uint32_t)(m / 1000000000u % 1000000000u);
	if (m / 1000000000u / 1000000000u)
		b.l[b.n++] = (uint32_t)(m / 1000000000u / 1000000000u);
	if (e >= 0) {
		for (i = e; i > 0; i -= 29)
			big_mul(&b, 1u << (i > 29 ? 29 : i));
		n = big_digits(&b, d);
		*point = n;
	} else {
		for (i = -e; i > 0; i -= 13) {
			uint32_t f = 1;
			int k;

			for (k = 0; k < (i > 13 ? 13 : i); k++)
				f *= 5;
			big_mul(&b, f);
		}
		n = big_digits(&b, d);
		*point = n + e;
	}
	while (n > 0 && d[n - 1] == '0')
		n--;
	return n;
}

/* d (n digits, point) rounded to keep digits, to nearest, ties to even;
 * the point moves when 9s carry out; -> the digits kept (keep, or fewer
 * when keep < 0) */
static int
round_digits(char *d, int n, int *point, int keep)
{
	int up, i;

	if (keep >= n)
		return n;
	if (keep < 0)
		return 0;
	if (d[keep] > '5')
		up = 1;
	else if (d[keep] < '5')
		up = 0;
	else {
		up = 0;
		for (i = keep + 1; i < n; i++)
			if (d[i] != '0')
				up = 1;
		if (!up)	/* a tie: to the even digit */
			up = keep > 0 ? (d[keep - 1] - '0') & 1 : 0;
	}
	if (up) {
		for (i = keep - 1; i >= 0 && d[i] == '9'; i--)
			d[i] = '0';
		if (i >= 0) {
			d[i]++;
		} else {
			/* all 9s: 1 and the point one place on */
			memmove(d + 1, d, (size_t)keep);
			d[0] = '1';
			(*point)++;
		}
	}
	return keep;
}

#define DMAX 1200

/* %e: one digit, the point, prec digits, the exponent */
static int
fmt_e(char *s, const char *d, int n, int point, int prec, int alt, int upper)
{
	int len = 0, i, x = n ? point - 1 : 0;
	char e[8];
	int k = 0;

	s[len++] = n ? d[0] : '0';
	if (prec > 0 || alt)
		s[len++] = '.';
	for (i = 1; i <= prec; i++)
		s[len++] = i < n ? d[i] : '0';
	s[len++] = upper ? 'E' : 'e';
	s[len++] = x < 0 ? '-' : '+';
	if (x < 0)
		x = -x;
	do {
		e[k++] = (char)('0' + x % 10);
		x /= 10;
	} while (x);
	if (k < 2)
		e[k++] = '0';
	while (k)
		s[len++] = e[--k];
	return len;
}

/* %f: the integer digits, the point, prec digits */
static int
fmt_f(char *s, const char *d, int n, int point, int prec, int alt)
{
	int len = 0, i;

	if (point <= 0)
		s[len++] = '0';
	for (i = 0; i < point; i++)
		s[len++] = i < n ? d[i] : '0';
	if (prec > 0 || alt)
		s[len++] = '.';
	for (i = 0; i < prec; i++) {
		int at = point + i;

		s[len++] = at >= 0 && at < n ? d[at] : '0';
	}
	return len;
}

/* a floating conversion of v: c one of e E f F g G a A */
static void
float_field(struct out *o, double v, int c, int fl, long width, int prec)
{
	static char d[DMAX], s[DMAX + 64];
	char pre[4] = "";
	uint64_t bits;
	int n, point, len, upper = c == 'E' || c == 'F' || c == 'G' || c == 'A';

	memcpy(&bits, &v, sizeof bits);
	if (bits >> 63)
		strcpy(pre, "-");
	else if (fl & FL_PLUS)
		strcpy(pre, "+");
	else if (fl & FL_SPACE)
		strcpy(pre, " ");
	bits &= ~(1ull << 63);
	memcpy(&v, &bits, sizeof v);
	if ((bits >> 52) == 0x7FF) {
		const char *t = (bits & 0xFFFFFFFFFFFFFull) ? (upper ? "NAN" : "nan") : (upper ? "INF" : "inf");

		field(o, fl & ~FL_ZERO, width, pre, 0, t, 3);
		return;
	}
	if (c == 'a' || c == 'A') {
		/* the hexadecimal significand, rounded to prec digits (all its
		 * digits, no trailing zero, if prec < 0) */
		uint64_t m = bits & 0xFFFFFFFFFFFFFull;
		int e = (int)(bits >> 52), lead = e != 0, x, k, i;
		const char *hex = upper ? "0123456789ABCDEF" : "0123456789abcdef";
		char h[16];

		x = e ? e - 1023 : (m ? -1022 : 0);
		if (prec >= 0 && prec < 13) {
			int drop = 4 * (13 - prec);
			uint64_t rest = m & ((1ull << drop) - 1), half = 1ull << (drop - 1);

			m >>= drop;
			if (rest > half || (rest == half && (m & 1)))
				m++;
			if (m >> (4 * prec)) {
				/* carried into the leading digit */
				lead++;
				m &= (1ull << (4 * prec)) - 1;
			}
			m <<= drop;
		}
		k = prec >= 0 ? prec : 13;
		if (prec < 0)
			while (k > 0 && ((m >> (4 * (13 - k))) & 0xF) == 0)
				k--;
		strcat(pre, upper ? "0X" : "0x");
		len = 0;
		s[len++] = (char)('0' + lead);
		if (k > 0 || (fl & FL_ALT))
			s[len++] = '.';
		for (i = 0; i < k; i++)
			s[len++] = i < 13 ? hex[(m >> (4 * (12 - i))) & 0xF] : '0';
		s[len++] = upper ? 'P' : 'p';
		s[len++] = x < 0 ? '-' : '+';
		if (x < 0)
			x = -x;
		i = 0;
		do {
			h[i++] = (char)('0' + x % 10);
			x /= 10;
		} while (x);
		while (i)
			s[len++] = h[--i];
		field(o, fl, width, pre, 0, s, (size_t)len);
		return;
	}
	if (prec < 0)
		prec = 6;
	n = decimal(v, d, &point);
	if (c == 'e' || c == 'E') {
		n = round_digits(d, n, &point, prec + 1);
		len = fmt_e(s, d, n, point, prec, fl & FL_ALT, upper);
	} else if (c == 'f' || c == 'F') {
		int keep = point + prec;

		if (keep < 0) {
			n = 0;
		} else if (keep == 0 && n > 0) {
			/* below one unit of the last place: 0 or 1 of it */
			int p0 = point;

			memmove(d + 1, d, (size_t)n);
			d[0] = '0';
			n++;
			point++;
			n = round_digits(d, n, &point, 1);
			if (d[0] == '0') {
				n = 0;
				point = p0;
			}
		} else {
			n = round_digits(d, n, &point, keep);
		}
		len = fmt_f(s, d, n, point, prec, fl & FL_ALT);
	} else {
		/* %g: P significant digits, as %e or %f by the exponent */
		int p = prec == 0 ? 1 : prec, x;

		n = round_digits(d, n, &point, p);
		x = n ? point - 1 : 0;
		if (x < p && x >= -4) {
			len = fmt_f(s, d, n, point, p - 1 - x, fl & FL_ALT);
		} else {
			len = fmt_e(s, d, n, point, p - 1, fl & FL_ALT, c == 'G');
		}
		if (!(fl & FL_ALT)) {
			/* no trailing zero, no point alone */
			char *ep = memchr(s, c == 'G' ? 'E' : 'e', (size_t)len);
			int end = ep ? (int)(ep - s) : len, cut = end;

			if (memchr(s, '.', (size_t)end)) {
				while (cut > 0 && s[cut - 1] == '0')
					cut--;
				if (cut > 0 && s[cut - 1] == '.')
					cut--;
				memmove(s + cut, s + end, (size_t)(len - end));
				len -= end - cut;
			}
		}
	}
	field(o, fl, width, pre, 0, s, (size_t)len);
}

/* the integer conversions: v, its sign apart */
static void
int_field(struct out *o, unsigned long long v, int neg, int c, int fl, long width, int prec)
{
	char s[72], pre[4] = "";
	int n = 0, base = c == 'o' ? 8 : c == 'x' || c == 'X' || c == 'p' ? 16 : 10;
	const char *digits = c == 'X' ? "0123456789ABCDEF" : "0123456789abcdef";
	long zeros;

	if (neg)
		strcpy(pre, "-");
	else if ((fl & FL_PLUS) && (c == 'd' || c == 'i'))
		strcpy(pre, "+");
	else if ((fl & FL_SPACE) && (c == 'd' || c == 'i'))
		strcpy(pre, " ");
	if (c == 'p' || ((fl & FL_ALT) && v && (c == 'x' || c == 'X')))
		strcpy(pre, c == 'X' ? "0X" : "0x");
	while (v) {
		s[sizeof s - 1 - n++] = digits[v % (unsigned)base];
		v /= (unsigned)base;
	}
	if ((fl & FL_ALT) && c == 'o' && (n == 0 || prec <= n))
		prec = n + 1;	/* a leading 0 */
	if (prec < 0)
		prec = 1;
	else
		fl &= ~FL_ZERO;	/* a precision takes the place of 0 */
	zeros = prec > n ? prec - n : 0;
	field(o, fl, width, pre, zeros, s + sizeof s - n, (size_t)n);
}

static int
vformat(struct out *o, const char *f, va_list ap)
{
	for (; *f; f++) {
		int fl = 0, prec = -1, len = 0, c;
		long width = 0;
		const char *start = f;

		if (*f != '%') {
			const char *e = strchr(f, '%');
			size_t k = e ? (size_t)(e - f) : strlen(f);

			emit(o, f, k);
			f += k - 1;
			continue;
		}
		for (f++;; f++) {
			if (*f == '-') fl |= FL_LEFT;
			else if (*f == '+') fl |= FL_PLUS;
			else if (*f == ' ') fl |= FL_SPACE;
			else if (*f == '#') fl |= FL_ALT;
			else if (*f == '0') fl |= FL_ZERO;
			else break;
		}
		if (*f == '*') {
			width = va_arg(ap, int);
			if (width < 0) {
				fl |= FL_LEFT;
				width = -width;
			}
			f++;
		} else {
			while (*f >= '0' && *f <= '9')
				width = width * 10 + (*f++ - '0');
		}
		if (*f == '.') {
			f++;
			prec = 0;
			if (*f == '*') {
				prec = va_arg(ap, int);
				if (prec < 0)
					prec = -1;
				f++;
			} else {
				while (*f >= '0' && *f <= '9')
					prec = prec * 10 + (*f++ - '0');
			}
		}
		/* the length: 1 hh, 2 h, 3 l, 4 ll (and j, z, t on LP64), 5 L */
		if (*f == 'h') {
			len = f[1] == 'h' ? 1 : 2;
			f += len == 1 ? 2 : 1;
		} else if (*f == 'l') {
			len = f[1] == 'l' ? 4 : 3;
			f += len == 4 ? 2 : 1;
		} else if (*f == 'j' || *f == 'z' || *f == 't') {
			len = 4;
			f++;
		} else if (*f == 'L') {
			len = 5;
			f++;
		}
		if (fl & FL_LEFT)
			fl &= ~FL_ZERO;
		c = *f;
		switch (c) {
		case 'd': case 'i': {
			long long v = len == 4 ? va_arg(ap, long long) : len == 3 ? va_arg(ap, long) : va_arg(ap, int);

			if (len == 1)
				v = (signed char)v;
			else if (len == 2)
				v = (short)v;
			int_field(o, v < 0 ? 0ull - (unsigned long long)v : (unsigned long long)v, v < 0, c, fl, width, prec);
			break;
		}
		case 'u': case 'o': case 'x': case 'X': {
			unsigned long long v = len == 4 ? va_arg(ap, unsigned long long) :
			    len == 3 ? va_arg(ap, unsigned long) : va_arg(ap, unsigned);

			if (len == 1)
				v = (unsigned char)v;
			else if (len == 2)
				v = (unsigned short)v;
			int_field(o, v, 0, c, fl, width, prec);
			break;
		}
		case 'p': {
			void *p = va_arg(ap, void *);

			if (p == NULL)
				field(o, fl & ~FL_ZERO, width, "", 0, "(nil)", 5);
			else
				int_field(o, (uintptr_t)p, 0, 'p', fl & ~FL_ALT, width, -1);
			break;
		}
		case 'c': {
			char ch = (char)va_arg(ap, int);

			field(o, fl & ~FL_ZERO, width, "", 0, &ch, 1);
			break;
		}
		case 's': {
			const char *s = va_arg(ap, const char *);
			size_t k;

			if (s == NULL)
				s = prec < 0 || prec >= 6 ? "(null)" : "";
			k = prec < 0 ? strlen(s) : strnlen(s, (size_t)prec);
			field(o, fl & ~FL_ZERO, width, "", 0, s, k);
			break;
		}
		case 'e': case 'E': case 'f': case 'F': case 'g': case 'G': case 'a': case 'A':
			if (len == 5) {
				/* long double has no value in the bitcode: said in the text */
				emit(o, "<long double>", 13);
				(void)va_arg(ap, double);
				break;
			}
			float_field(o, va_arg(ap, double), c, fl, width, prec);
			break;
		case 'n':
			if (len == 4)
				*va_arg(ap, long long *) = (long long)o->n;
			else if (len == 3)
				*va_arg(ap, long *) = (long)o->n;
			else
				*va_arg(ap, int *) = (int)o->n;
			break;
		case '%':
			emit(o, "%", 1);
			break;
		default:
			/* not a conversion: written as it is */
			emit(o, start, (size_t)(f - start + (*f != 0)));
			if (*f == 0)
				f--;
			break;
		}
	}
	if (o->n > INT_MAX) {
		errno = EOVERFLOW;
		return -1;
	}
	return o->err ? -1 : (int)o->n;
}

int
vsnprintf(char *restrict d, size_t n, const char *restrict f, va_list a)
{
	struct out o = {NULL, d, n, 0, 0};
	int r = vformat(&o, f, a);

	if (n > 0)
		d[o.n < n ? o.n : n - 1] = 0;
	return r;
}

int
snprintf(char *restrict d, size_t n, const char *restrict f, ...)
{
	va_list a;
	int r;

	va_start(a, f);
	r = vsnprintf(d, n, f, a);
	va_end(a);
	return r;
}

int
vsprintf(char *restrict d, const char *restrict f, va_list a)
{
	return vsnprintf(d, SIZE_MAX, f, a);
}

int
sprintf(char *restrict d, const char *restrict f, ...)
{
	va_list a;
	int r;

	va_start(a, f);
	r = vsnprintf(d, SIZE_MAX, f, a);
	va_end(a);
	return r;
}

int
vfprintf(FILE *restrict o, const char *restrict f, va_list a)
{
	struct out t = {o, NULL, 0, 0, 0};

	return vformat(&t, f, a);
}

int
fprintf(FILE *restrict o, const char *restrict f, ...)
{
	va_list a;
	int r;

	va_start(a, f);
	r = vfprintf(o, f, a);
	va_end(a);
	return r;
}

int
vprintf(const char *restrict f, va_list a)
{
	return vfprintf(stdout, f, a);
}

int
printf(const char *restrict f, ...)
{
	va_list a;
	int r;

	va_start(a, f);
	r = vfprintf(stdout, f, a);
	va_end(a);
	return r;
}
