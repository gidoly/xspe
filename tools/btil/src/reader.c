/* The Common Lisp reader (standard syntax, no read tables).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "lisp.h"

#include <ctype.h>
#include <stdlib.h>
#include <string.h>

static L features = ABSENT;

void add_feature(const char *kw)
{
	if (features == ABSENT) {
		features = NIL;
		gc_root(&features);
	}
	features = cons(intern(kw), features);
}

void reader_init(reader *r, const char *text, size_t n, int file)
{
	r->p = r->base = text;
	r->end = text + n;
	r->file = file;
	r->line = 1;
	r->suppress = 0;
	r->labels = NIL;
}

static void rerr(reader *r, const char *msg)
{
	L where = cons(ABSENT, NIL); /* a form whose position is the reader's */
	OBJ_FILE(where) = (unsigned short)r->file;
	OBJ_LINE(where) = r->line;
	ctil_error(where, "read error: %s", msg);
}

static int peekc(reader *r) { return r->p < r->end ? (unsigned char)*r->p : -1; }

static int getc_(reader *r)
{
	int c;
	if (r->p >= r->end)
		return -1;
	c = (unsigned char)*r->p++;
	if (c == '\n')
		r->line++;
	return c;
}

static int is_terminating(int c)
{
	return c == -1 || isspace(c) || c == '(' || c == ')' || c == '\'' || c == '"' || c == ';' ||
	       c == '`' || c == ',';
}

static void skip_ws(reader *r)
{
	for (;;) {
		int c = peekc(r);
		if (c == -1)
			return;
		if (isspace(c)) {
			getc_(r);
			continue;
		}
		if (c == ';') {
			while ((c = getc_(r)) != -1 && c != '\n')
				;
			continue;
		}
		if (c == '#' && r->p + 1 < r->end && r->p[1] == '|') {
			int depth = 1;
			getc_(r);
			getc_(r);
			while (depth) {
				c = getc_(r);
				if (c == -1)
					rerr(r, "unterminated #| comment");
				if (c == '|' && peekc(r) == '#') {
					getc_(r);
					depth--;
				} else if (c == '#' && peekc(r) == '|') {
					getc_(r);
					depth++;
				}
			}
			continue;
		}
		return;
	}
}

static L located(reader *r, L x, unsigned line)
{
	if (CONSP(x)) {
		OBJ_FILE(x) = (unsigned short)r->file;
		OBJ_LINE(x) = line;
	}
	return x;
}

static int read1(reader *r, L *out);

static L read_req(reader *r, const char *what)
{
	L x;
	int k;
	while ((k = read1(r, &x)) == 2) {
		skip_ws(r);
		if (peekc(r) == ')')
			rerr(r, what);
	}
	if (!k)
		rerr(r, what);
	return x;
}

typedef struct {
	char *p;
	size_t n;
	size_t cap;
	char small[256];
} tokbuf;

static void tokbuf_init(tokbuf *t)
{
	t->p = t->small;
	t->n = 0;
	t->cap = sizeof t->small;
}

static void tokbuf_free(tokbuf *t)
{
	if (t->p != t->small)
		free(t->p);
	t->p = t->small;
	t->n = 0;
	t->cap = sizeof t->small;
}

static void tokbuf_push(reader *r, tokbuf *t, int c)
{
	if (t->n + 1 >= t->cap) {
		size_t ncap = t->cap * 2;
		char *np;
		if (t->p == t->small) {
			np = malloc(ncap);
			if (!np)
				rerr(r, "out of memory reading token");
			memcpy(np, t->small, t->n);
		} else {
			np = realloc(t->p, ncap);
			if (!np) {
				tokbuf_free(t);
				rerr(r, "out of memory reading token");
			}
		}
		t->p = np;
		t->cap = ncap;
	}
	t->p[t->n++] = (char)c;
}

/* collects a token into t; escaped = token had | or \ (forces symbol) */
static size_t read_token(reader *r, tokbuf *t, int *escaped)
{
	*escaped = 0;
	for (;;) {
		int c = peekc(r);
		if (c == '|') {
			getc_(r);
			*escaped = 1;
			for (;;) {
				c = getc_(r);
				if (c == -1) {
					tokbuf_free(t);
					rerr(r, "unterminated |symbol|");
				}
				if (c == '|')
					break;
				if (c == '\\')
					c = getc_(r);
				tokbuf_push(r, t, c);
			}
			continue;
		}
		if (c == '\\') {
			getc_(r);
			*escaped = 1;
			c = getc_(r);
			if (c == -1) {
				tokbuf_free(t);
				rerr(r, "\\ at end of input");
			}
			tokbuf_push(r, t, c);
			continue;
		}
		if (is_terminating(c))
			break;
		getc_(r);
		tokbuf_push(r, t, toupper(c));
	}
	t->p[t->n] = 0;
	return t->n;
}

static int digit_val(int c)
{
	if (c >= '0' && c <= '9')
		return c - '0';
	c = toupper(c);
	if (c >= 'A' && c <= 'Z')
		return c - 'A' + 10;
	return 99;
}

/* parse integer in radix into a Lisp object; 1 on success, 0 not an integer, -1 overflow */
static int parse_int_obj(const char *s, size_t n, int radix, L *out)
{
	size_t i = 0;
	int neg = 0, ovf = 0;
	uint64_t u = 0, lim = (UINT64_MAX - (uint64_t)radix) / (uint64_t)radix;
	if (n && (s[0] == '+' || s[0] == '-')) {
		neg = s[0] == '-';
		i = 1;
	}
	if (i < n && s[n - 1] == '.' && radix == 10)
		n--; /* trailing decimal point: integer */
	if (i >= n)
		return 0;
	for (; i < n; i++) {
		int d = digit_val((unsigned char)s[i]);
		if (d >= radix)
			return 0;
		if (u <= lim) {
			u = u * (uint64_t)radix + (uint64_t)d;
		} else {
			iv v = iv_from_u64(u), R = iv_from_i64(radix);
			for (; i < n; i++) {
				d = digit_val((unsigned char)s[i]);
				if (d >= radix)
					return 0;
				v = iv_mul(v, R, &ovf);
				v = iv_add(v, iv_from_i64(d), &ovf);
			}
			if (ovf)
				return -1;
			if (neg)
				v = iv_neg(v, &ovf);
			if (ovf)
				return -1;
			*out = mk_int(v);
			return 1;
		}
	}
	if (!neg) {
		*out = mk_int_u64(u);
		return 1;
	}
	if (u <= (uint64_t)INT64_MAX) {
		*out = mk_int64(-(int64_t)u);
		return 1;
	}
	if (u == (uint64_t)INT64_MAX + 1u) {
		*out = mk_int64(INT64_MIN);
		return 1;
	}
	{
		iv v = iv_neg(iv_from_u64(u), &ovf);
		if (ovf)
			return -1;
		*out = mk_int(v);
		return 1;
	}
}

/* float: [sign] digits [. digits] [exp-marker [sign] digits], with a digit
 * somewhere and either a '.' followed by digits or an exponent. */
static int parse_float(const char *s, size_t n, L *out)
{
	char tmp[128];
	size_t i = 0, j = 0;
	int digits = 0, dot = 0, exp = 0, dbl = 0;
	if (n >= sizeof tmp)
		return 0;
	if (i < n && (s[i] == '+' || s[i] == '-'))
		tmp[j++] = s[i++];
	while (i < n && isdigit((unsigned char)s[i])) {
		tmp[j++] = s[i++];
		digits++;
	}
	if (i < n && s[i] == '.') {
		int fd = 0;
		tmp[j++] = s[i++];
		while (i < n && isdigit((unsigned char)s[i])) {
			tmp[j++] = s[i++];
			fd++;
		}
		digits += fd;
		dot = fd > 0;
	}
	if (!digits)
		return 0;
	if (i < n && strchr("ESFDL", s[i])) {
		dbl = s[i] == 'D' || s[i] == 'L';
		i++;
		tmp[j++] = 'e';
		if (i < n && (s[i] == '+' || s[i] == '-'))
			tmp[j++] = s[i++];
		if (i >= n || !isdigit((unsigned char)s[i]))
			return 0;
		while (i < n && isdigit((unsigned char)s[i]))
			tmp[j++] = s[i++];
		exp = 1;
	}
	if (i != n || (!dot && !exp))
		return 0;
	tmp[j] = 0;
	*out = mk_flt(dbl ? strtod(tmp, NULL) : (double)strtof(tmp, NULL), dbl);
	return 1;
}

static L token_to_obj(reader *r, char *buf, size_t n, int escaped)
{
	L f;
	char *colon;
	if (r->suppress)
		return NIL; /* a skipped form's tokens mean nothing */
	if (!escaped) {
		int k = parse_int_obj(buf, n, 10, &f);
		if (k == 1)
			return f;
		if (k == -1)
			rerr(r, "integer literal exceeds 1023 bits");
		if (parse_float(buf, n, &f))
			return f;
		if (n == 1 && buf[0] == '.')
			rerr(r, "dot context error");
		if (strchr(buf, '/') && buf[0] && isdigit((unsigned char)buf[0]))
			rerr(r, "ratios are not supported");
	}
	/* package prefixes: pkg:name (external) and pkg::name */
	colon = escaped ? NULL : strchr(buf, ':');
	if (colon && colon != buf) {
		size_t pl = (size_t)(colon - buf);
		int dbl = colon[1] == ':';
		const char *rest = colon + (dbl ? 2 : 1);
		char pname[256];
		pkg *p;
		L sym;
		int st;
		if (pl >= sizeof pname)
			rerr(r, "package name too long");
		memcpy(pname, buf, pl);
		pname[pl] = 0;
		{
			const char *rname = pkg_alias_resolve_file(r->file, pname);
			p = pkg_find_raw(rname);
			if (!p) {
				char msg[600];
				if (strcmp(rname, pname) != 0)
					snprintf(msg, sizeof msg, "there is no package named %s (aliased from %s)", rname, pname);
				else
					snprintf(msg, sizeof msg, "there is no package named %s", pname);
				rerr(r, msg);
			}
		}
		if (p == pkg_kw)
			return pkg_intern(pkg_kw, rest, strlen(rest));
		if (dbl || p == pkg_cl) /* every COMMON-LISP symbol is external */
			return pkg_intern(p, rest, strlen(rest));
		sym = pkg_find_symbol(p, rest, strlen(rest), &st);
		if (sym == ABSENT || (st != 2 && !(SYM_FLAGS(sym) & SF_EXTERNAL))) {
			char msg[600];
			snprintf(msg, sizeof msg, "symbol %s is not external in package %s", rest, p->name);
			rerr(r, msg);
		}
		return sym;
	}
	if (n && buf[0] == ':')
		return pkg_intern(pkg_kw, buf, n);
	return pkg_intern(cur_pkg(), buf, n);
}

static int feature_true(L e)
{
	if (SYMBOLP(e)) {
		L f;
		const char *nm = SYM_NAME(e);
		L kw = nm[0] == ':' ? e : ABSENT;
		if (kw == ABSENT) {
			char tmp[256];
			snprintf(tmp, sizeof tmp, ":%s", nm);
			kw = intern(tmp);
		}
		for (f = features != ABSENT ? features : NIL; CONSP(f); f = CDR(f))
			if (CAR(f) == kw)
				return 1;
		return 0;
	}
	if (CONSP(e)) {
		L op = CAR(e), a;
		const char *nm = SYMBOLP(op) ? SYM_NAME(op) : "";
		if (nm[0] == ':')
			nm++;
		if (!strcmp(nm, "NOT"))
			return !feature_true(car(CDR(e)));
		if (!strcmp(nm, "AND")) {
			for (a = CDR(e); CONSP(a); a = CDR(a))
				if (!feature_true(CAR(a)))
					return 0;
			return 1;
		}
		if (!strcmp(nm, "OR")) {
			for (a = CDR(e); CONSP(a); a = CDR(a))
				if (feature_true(CAR(a)))
					return 1;
			return 0;
		}
	}
	ctil_error(e, "bad feature expression");
}

static const struct {
	const char *name;
	int c;
} char_names[] = {{"SPACE", ' '},   {"NEWLINE", '\n'}, {"TAB", '\t'},    {"RETURN", '\r'},
		  {"LINEFEED", '\n'}, {"PAGE", '\f'},    {"BACKSPACE", 8}, {"RUBOUT", 127},
		  {"NUL", 0},         {"NULL", 0},       {"ESCAPE", 27},   {"BELL", 7}};

static L read_list(reader *r, int close)
{
	L head = NIL, tail = NIL;
	for (;;) {
		int c;
		L x;
		skip_ws(r);
		c = peekc(r);
		if (c == -1)
			rerr(r, "unterminated list");
		if (c == close) {
			getc_(r);
			return head;
		}
		if (c == '.' && r->p + 1 < r->end && is_terminating((unsigned char)r->p[1])) {
			getc_(r);
			if (tail == NIL)
				rerr(r, "dot at start of list");
			CDR(tail) = read_req(r, "missing object after dot");
			skip_ws(r);
			if (getc_(r) != close)
				rerr(r, "more than one object after dot");
			return head;
		}
		if (read1(r, &x) != 1)
			continue; /* a #+/#- that skipped its form */
		{
			L cell = cons(x, NIL);
			OBJ_FILE(cell) = (unsigned short)r->file;
			OBJ_LINE(cell) = r->line;
			if (tail == NIL)
				head = cell;
			else
				CDR(tail) = cell;
			tail = cell;
		}
	}
}

static int read_dispatch(reader *r, L *out, unsigned line)
{
	int c = getc_(r), arg = -1;
	while (c >= '0' && c <= '9') {
		arg = (arg < 0 ? 0 : arg * 10) + (c - '0');
		c = getc_(r);
	}
	switch (toupper(c)) {
	case '\'':
		*out = located(r, list2(S_FUNCTION, read_req(r, "missing object after #'")), line);
		return 1;
	case '\\': {
		char buf[64];
		size_t n = 0;
		int first = getc_(r);
		if (first == -1)
			rerr(r, "#\\ at end of input");
		buf[n++] = (char)first;
		while (!is_terminating(peekc(r)) && n + 1 < sizeof buf)
			buf[n++] = (char)getc_(r);
		buf[n] = 0;
		if (n == 1) {
			*out = mk_chr((unsigned char)buf[0]);
			return 1;
		} else {
			size_t i;
			for (i = 0; i < n; i++)
				buf[i] = (char)toupper((unsigned char)buf[i]);
			for (i = 0; i < sizeof char_names / sizeof char_names[0]; i++)
				if (!strcmp(buf, char_names[i].name)) {
					*out = mk_chr(char_names[i].c);
					return 1;
				}
			rerr(r, "unknown character name");
		}
	}
	/* fallthrough not reached */
	case 'X':
	case 'B':
	case 'O':
	case 'R': {
		tokbuf tb;
		int esc, radix = toupper(c) == 'X' ? 16 : toupper(c) == 'B' ? 2 : toupper(c) == 'O' ? 8 : arg;
		L val = NIL;
		int k;
		if (radix < 2 || radix > 36)
			rerr(r, "bad radix");
		tokbuf_init(&tb);
		read_token(r, &tb, &esc);
		k = parse_int_obj(tb.p, tb.n, radix, &val);
		tokbuf_free(&tb);
		if (k != 1 || esc)
			rerr(r, k == -1 ? "integer literal exceeds 1023 bits" : "bad digits for radix");
		*out = val;
		return 1;
	}
	case '(': {
		L l = read_list(r, ')');
		int n = list_length(l), i;
		L v = mk_vec((size_t)n, NIL);
		for (i = 0; i < n; i++, l = CDR(l))
			VEC_P(v)[i] = CAR(l);
		*out = v;
		return 1;
	}
	case ':': {
		tokbuf tb;
		int esc;
		tokbuf_init(&tb);
		read_token(r, &tb, &esc);
		*out = make_symbol(tb.p);
		tokbuf_free(&tb);
		return 1;
	}
	case '+':
	case '-': {
		L fe, x;
		int want = c == '+', take, save = r->suppress;
		fe = read_req(r, "missing feature expression");
		take = r->suppress ? 0 : feature_true(fe) == want;
		if (!take)
			r->suppress = 1;
		x = read_req(r, "missing object after feature expression");
		r->suppress = save;
		if (take) {
			*out = x;
			return 1;
		}
		return 0;
	}
	case '=': {
		/* #n=object: the object, kept for #n# (*PRINT-CIRCLE*'s output) */
		L key = mk_int64(arg), x;
		int found;
		if (arg < 0)
			rerr(r, "#= with no label number");
		if (r->suppress) {
			*out = read_req(r, "missing object after #n=");
			return 1;
		}
		if (r->labels == NIL)
			r->labels = mk_hash(1);
		hash_get(r->labels, key, &found);
		if (found)
			rerr(r, "a #n= label defined twice");
		hash_put(r->labels, key, r->labels); /* the table itself: the object is being read */
		x = read_req(r, "missing object after #n=");
		hash_put(r->labels, key, x);
		*out = x;
		return 1;
	}
	case '#': {
		L x;
		int found = 0;
		if (arg < 0)
			rerr(r, "## with no label number");
		if (r->suppress) {
			*out = NIL;
			return 1;
		}
		x = r->labels == NIL ? NIL : hash_get(r->labels, mk_int64(arg), &found);
		if (!found)
			rerr(r, "#n# with no #n= before it");
		if (x == r->labels)
			rerr(r, "#n# inside its own #n= object: ctil reads no circular object");
		*out = x;
		return 1;
	}
	/* fallthrough not reached */
	case '.': {
		/* read-time evaluation: the form evaluated in the null environment as it is read, so it
		 * sees what the file defined before it (a constant, a function); refused when
		 * *READ-EVAL* is nil */
		L x = read_req(r, "missing object after #.");
		if (r->suppress) {
			*out = NIL;
			return 1;
		}
		if ((SYM_FLAGS(intern("*READ-EVAL*")) & SF_BOUND) && SYM_VALUE(intern("*READ-EVAL*")) == NIL)
			rerr(r, "#. with *read-eval* nil");
		*out = eval(x, NIL, NIL);
		return 1;
	}
	default:
		rerr(r, "unknown # dispatch");
	}
	return 0;
}

static int read1(reader *r, L *out)
{
	int c;
	unsigned line;
	skip_ws(r);
	c = peekc(r);
	line = r->line;
	if (c == -1)
		return 0;
	switch (c) {
	case '(':
		getc_(r);
		*out = located(r, read_list(r, ')'), line);
		return 1;
	case ')':
		getc_(r);
		rerr(r, "unexpected )");
	/* fallthrough not reached */
	case '\'':
		getc_(r);
		*out = located(r, list2(S_QUOTE, read_req(r, "missing object after '")), line);
		return 1;
	case '`':
		getc_(r);
		*out = located(r, list2(S_QUASI, read_req(r, "missing object after `")), line);
		return 1;
	case ',':
		getc_(r);
		if (peekc(r) == '@' || peekc(r) == '.') {
			getc_(r);
			*out = located(r, list2(S_UNQUOTE_SPLICING, read_req(r, "missing object after ,@")),
				       line);
		} else
			*out = located(r, list2(S_UNQUOTE, read_req(r, "missing object after ,")), line);
		return 1;
	case '"': {
		size_t cap = 64, n = 0;
		char *buf = malloc(cap);
		getc_(r);
		for (;;) {
			c = getc_(r);
			if (c == -1)
				rerr(r, "unterminated string");
			if (c == '"')
				break;
			if (c == '\\')
				c = getc_(r);
			if (n + 1 >= cap)
				buf = realloc(buf, cap *= 2);
			buf[n++] = (char)c;
		}
		*out = mk_str(buf, n);
		free(buf);
		return 1;
	}
	case '#':
		getc_(r);
		return read_dispatch(r, out, line) ? 1 : 2; /* 2: skipped (#+/#-) */
	default: {
		tokbuf tb;
		int esc;
		tokbuf_init(&tb);
		read_token(r, &tb, &esc);
		*out = token_to_obj(r, tb.p, tb.n, esc);
		tokbuf_free(&tb);
		return 1;
	}
	}
}

int read_form(reader *r, L *out)
{
	for (;;) {
		int k;
		skip_ws(r);
		if (r->p >= r->end)
			return 0;
		r->labels = NIL; /* a label's scope: one form read from the top */
		k = read1(r, out);
		if (k != 2)
			return k;
	}
}

L read_from_string(const char *s, size_t n, size_t *consumed)
{
	reader r;
	L x = NIL;
	reader_init(&r, s, n, 0);
	if (!read_form(&r, &x))
		ctil_error(ABSENT, "end of string while reading");
	if (consumed)
		*consumed = (size_t)(r.p - s);
	return x;
}

L read_file(const char *path)
{
	FILE *f = fopen(path, "rb");
	char *buf;
	long sz;
	reader r;
	L head = NIL, tail = NIL, x;
	int id;
	if (!f)
		ctil_error(ABSENT, "cannot open %s", path);
	fseek(f, 0, SEEK_END);
	sz = ftell(f);
	fseek(f, 0, SEEK_SET);
	buf = malloc((size_t)sz + 1);
	if (fread(buf, 1, (size_t)sz, f) != (size_t)sz) {
		fclose(f);
		ctil_error(ABSENT, "cannot read %s", path);
	}
	fclose(f);
	id = ctil_add_file(path);
	reader_init(&r, buf, (size_t)sz, id);
	while (read_form(&r, &x)) {
		L cell = cons(x, NIL);
		if (tail == NIL)
			head = cell;
		else
			CDR(tail) = cell;
		tail = cell;
	}
	free(buf);
	return head;
}
