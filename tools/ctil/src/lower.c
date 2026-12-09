/* Lowering of the static runtime subset to C99.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every function reachable from *CTIL-ENTRIES* is specialised for the types
 * of its arguments and emitted as a C function. The rules (docs/ctil.md):
 *
 *  - Integer expressions have exact types (unsigned-byte N) / (signed-byte N).
 *    Inside (ldb (byte N P) e), (logand MASK e) and (the (unsigned-byte N) e)
 *    the operands of + - * logand logior logxor lognot ash are computed
 *    modulo 2^64 (uint64_t), which is exact for the bits kept.
 *  - Elsewhere arithmetic is exact: plain C when the result fits 64 bits,
 *    else a checked helper (ctilrt.h) that traps. Values held by variables,
 *    slots, parameters and returns are at most 64 bits wide.
 *  - Types of let variables and block results that are assigned wider
 *    values are found by iterating the function to a fixpoint.
 *  - Global variables become C data initialised from their compile-time
 *    values; struct and array values are pointers to that storage.
 */
#include "lower.h"
#include "engine.h"

#include <ctype.h>
#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

/* The C prefix (--prefix, default "kit"): every name the generated C shares
 * with the resolutes (the ctilrt.h helpers and types, host functions,
 * entries) starts with "<prefix>_". The lowering writes PFX for it, and
 * lower_program replaces each PFX byte as it writes the file. */
#define PFX "\001"
const char *ctil_prefix = "kit";

/* ---- strings ----------------------------------------------------------------- */

void sb_addn(sbuf *b, const char *s, size_t n)
{
	if (b->n + n + 1 > b->cap) {
		b->cap = (b->n + n + 1) * 2 + 64;
		b->p = realloc(b->p, b->cap);
	}
	memcpy(b->p + b->n, s, n);
	b->n += n;
	b->p[b->n] = 0;
}

void sb_add(sbuf *b, const char *s) { sb_addn(b, s, strlen(s)); }

void sb_printf(sbuf *b, const char *f, ...)
{
	char tmp[4096];
	va_list ap;
	int n;
	va_start(ap, f);
	n = vsnprintf(tmp, sizeof tmp, f, ap);
	va_end(ap);
	if (n < (int)sizeof tmp) {
		sb_addn(b, tmp, (size_t)n);
		return;
	}
	{
		char *big = malloc((size_t)n + 1);
		va_start(ap, f);
		vsnprintf(big, (size_t)n + 1, f, ap);
		va_end(ap);
		sb_addn(b, big, (size_t)n);
		free(big);
	}
}

char *sb_take(sbuf *b)
{
	char *r = ctil_strdup(b->p ? b->p : "", b->n);
	free(b->p);
	b->p = NULL;
	b->n = b->cap = 0;
	return r;
}

char *fmt(const char *f, ...)
{
	char tmp[8192];
	va_list ap;
	int n;
	va_start(ap, f);
	n = vsnprintf(tmp, sizeof tmp, f, ap);
	va_end(ap);
	if (n >= (int)sizeof tmp) {
		char *big = malloc((size_t)n + 1);
		char *r;
		va_start(ap, f);
		vsnprintf(big, (size_t)n + 1, f, ap);
		va_end(ap);
		r = ctil_strdup(big, (size_t)n);
		free(big);
		return r;
	}
	return ctil_strdup(tmp, (size_t)n);
}

/* ---- symbols used here --------------------------------------------------------- */

static L getprop(L sym, const char *ind)
{
	L pl, k = intern(ind);
	if (!SYMBOLP(sym))
		return NIL;
	for (pl = SYM_PLIST(sym); CONSP(pl) && CONSP(CDR(pl)); pl = CDR(CDR(pl)))
		if (CAR(pl) == k)
			return CAR(CDR(pl));
	return NIL;
}

static int sym_is(L x, const char *name) { return SYMBOLP(x) && !strcmp(SYM_NAME(x), name); }

/* X (a function's body) assigns SYM: SETQ, PSETQ or SETF of it, INCF or DECF of it, or
 * MULTIPLE-VALUE-SETQ into it, anywhere but quoted */
static int body_assigns(L x, L sym)
{
	L p;
	if (!CONSP(x) || sym_is(CAR(x), "QUOTE"))
		return 0;
	if (sym_is(CAR(x), "SETQ") || sym_is(CAR(x), "PSETQ") || sym_is(CAR(x), "SETF")) {
		for (p = CDR(x); CONSP(p); p = CONSP(CDR(p)) ? CDR(CDR(p)) : NIL)
			if (CAR(p) == sym)
				return 1;
	} else if (sym_is(CAR(x), "INCF") || sym_is(CAR(x), "DECF")) {
		if (CONSP(CDR(x)) && CAR(CDR(x)) == sym)
			return 1;
	} else if (sym_is(CAR(x), "MULTIPLE-VALUE-SETQ") && CONSP(CDR(x))) {
		for (p = CAR(CDR(x)); CONSP(p); p = CDR(p))
			if (CAR(p) == sym)
				return 1;
	}
	for (p = x; CONSP(p); p = CDR(p))
		if (body_assigns(CAR(p), sym))
			return 1;
	return 0;
}

/* ---- types --------------------------------------------------------------------- */

static lt *lt_new(int k)
{
	lt *t = ctil_alloc(sizeof *t);
	memset(t, 0, sizeof *t);
	t->k = k;
	return t;
}

lt *lt_k(int k) { return lt_new(k); }

lt *lt_int(int sgn, int bits)
{
	lt *t = lt_new(LT_INT);
	t->sgn = sgn;
	t->bits = bits < 1 ? 1 : bits;
	return t;
}

int lt_same(const lt *a, const lt *b)
{
	if (a == b)
		return 1;
	if (!a || !b || a->k != b->k)
		return 0;
	switch (a->k) {
	case LT_INT:
		return a->sgn == b->sgn && a->bits == b->bits && a->isconst == b->isconst &&
		       (!a->isconst || iv_eq(a->cval, b->cval));
	case LT_STRUCT:
		return a->sname == b->sname;
	case LT_ARRAY:
		return a->n == b->n && lt_same(a->elem, b->elem);
	default:
		return 1;
	}
}

static int sbits(const lt *t) { return t->sgn ? t->bits : t->bits + 1; }

static L struct_parent(L s) { return getprop(s, "%STRUCT-INCLUDE"); }

static int struct_isa(L child, L parent)
{
	while (child != NIL) {
		if (child == parent)
			return 1;
		child = struct_parent(child);
	}
	return 0;
}

lt *lt_join(lt *a, lt *b)
{
	if (!a || a->k == LT_BOT)
		return b;
	if (!b || b->k == LT_BOT)
		return a;
	if (a->k == LT_INT && b->k == LT_INT && (a->isconst || b->isconst)) {
		lt *x = lt_int(a->sgn, a->bits), *y = lt_int(b->sgn, b->bits);
		return lt_join(x, y);
	}
	if (lt_same(a, b))
		return a;
	if (a->k == LT_INT && b->k == LT_INT) {
		int s = sbits(a) > sbits(b) ? sbits(a) : sbits(b);
		if (!a->sgn && !b->sgn)
			return lt_int(0, a->bits > b->bits ? a->bits : b->bits);
		/* values of at most 128 bits stay in that class (a 128-bit unsigned
		 * and a signed one: the signed 128 bits, checked where narrowed) */
		return lt_int(1, a->bits <= 128 && b->bits <= 128 && s > 128 ? 128 : s);
	}
	if ((a->k == LT_BOOL || a->k == LT_NIL) && (b->k == LT_BOOL || b->k == LT_NIL))
		return lt_k(LT_BOOL);
	if (a->k == LT_STRUCT && b->k == LT_STRUCT) {
		if (struct_isa(a->sname, b->sname))
			return b;
		if (struct_isa(b->sname, a->sname))
			return a;
	}
	return lt_k(LT_NONE);
}

/* clamp an exact integer type to what storage holds (256 bits) */
static lt *lt_clamp(lt *t)
{
	if (t && t->k == LT_INT && t->bits > 256)
		return lt_int(t->sgn, 256);
	return t;
}

/* widen an integer type to its C storage class (fewer specialisations) */
static lt *lt_storage(lt *t)
{
	if (t && t->k == LT_INT) {
		int b = t->bits <= 8 ? 8 : t->bits <= 16 ? 16 : t->bits <= 32 ? 32 : t->bits <= 64 ? 64
			: t->bits <= 128 ? 128 : 256;
		return lt_int(t->sgn, b);
	}
	return t;
}

static void need_struct(L name);

static int is_struct_name(L s) { return SYMBOLP(s) && getprop(s, "%STRUCT-SLOTS") != NIL; }

static L expand_deftype(L spec)
{
	for (;;) {
		L name = CONSP(spec) ? CAR(spec) : spec;
		L fn = getprop(name, "%DEFTYPE");
		if (fn == NIL)
			return spec;
		spec = apply_fn(fn, CONSP(spec) ? CDR(spec) : NIL);
	}
}

static int int_of(L x, L form)
{
	if (!INTP(x) || !iv_fits_i64(INT_IV(x)))
		ctil_error(form, "integer expected in type specifier");
	return (int)iv_to_i64(INT_IV(x));
}

static int len_of_iv(iv v) { return iv_length(v); }

lt *lt_parse(L spec, L form)
{
	spec = expand_deftype(spec);
	if (spec == T)
		return NULL;
	if (SYMBOLP(spec)) {
		const char *n = SYM_NAME(spec);
		if (!strcmp(n, "BIT"))
			return lt_int(0, 1);
		if (!strcmp(n, "FIXNUM"))
			return lt_int(1, 64);
		if (!strcmp(n, "BOOLEAN"))
			return lt_k(LT_BOOL);
		if (!strcmp(n, "NULL"))
			return lt_k(LT_NIL);
		if (!strcmp(n, "SINGLE-FLOAT") || !strcmp(n, "SHORT-FLOAT"))
			return lt_k(LT_F32);
		if (!strcmp(n, "DOUBLE-FLOAT") || !strcmp(n, "LONG-FLOAT"))
			return lt_k(LT_F64);
		if (!strcmp(n, "STRING") || !strcmp(n, "SIMPLE-STRING"))
			return lt_k(LT_STR);
		if (is_struct_name(spec)) {
			lt *t = lt_new(LT_STRUCT);
			t->sname = spec;
			need_struct(spec);
			return t;
		}
		ctil_error(form, "type %s has no fixed-width runtime representation", n);
	}
	if (CONSP(spec)) {
		L h = CAR(spec), a = CDR(spec);
		if (sym_is(h, "UNSIGNED-BYTE"))
			return lt_int(0, int_of(car(a), form));
		if (sym_is(h, "SIGNED-BYTE"))
			return lt_int(1, int_of(car(a), form));
		if (sym_is(h, "MOD")) {
			int o = 0;
			return lt_int(0, len_of_iv(iv_sub(INT_IV(car(a)), iv_from_i64(1), &o)));
		}
		if (sym_is(h, "INTEGER")) {
			L lo = car(a), hi = car(cdr(a));
			if (!INTP(lo) || !INTP(hi))
				ctil_error(form, "unbounded INTEGER type has no runtime representation");
			if (iv_sign(INT_IV(lo)) >= 0)
				return lt_int(0, len_of_iv(INT_IV(hi)));
			{
				int l1 = len_of_iv(INT_IV(lo)), l2 = len_of_iv(INT_IV(hi));
				return lt_int(1, (l1 > l2 ? l1 : l2) + 1);
			}
		}
		if (sym_is(h, "SIMPLE-ARRAY") || sym_is(h, "ARRAY") || sym_is(h, "VECTOR")) {
			lt *t = lt_new(LT_ARRAY);
			L dims = car(cdr(a));
			t->elem = lt_parse(car(a), form);
			if (!t->elem)
				ctil_error(form, "array element type T has no runtime representation");
			if (sym_is(h, "VECTOR"))
				t->n = int_of(dims, form);
			else if (CONSP(dims) && CDR(dims) == NIL)
				t->n = int_of(CAR(dims), form);
			else
				ctil_error(form, "only one-dimensional arrays of constant size are supported");
			return t;
		}
		if (sym_is(h, "MEMBER") && list_length(a) == 2 &&
		    ((car(a) == T && car(cdr(a)) == NIL) || (car(a) == NIL && car(cdr(a)) == T)))
			return lt_k(LT_BOOL);
		if (sym_is(h, "EQL") && INTP(car(a))) {
			iv v = INT_IV(car(a));
			return iv_negp(v) ? lt_int(1, len_of_iv(v) + 1) : lt_int(0, len_of_iv(v));
		}
	}
	ctil_error(form, "unsupported runtime type %s", print_to_string(spec, 1));
}

char *lt_str(const lt *t)
{
	if (!t)
		return "T";
	switch (t->k) {
	case LT_BOT:
		return "<unknown>";
	case LT_INT:
		return fmt("(%s %d)", t->sgn ? "signed-byte" : "unsigned-byte", t->bits);
	case LT_BOOL:
		return "boolean";
	case LT_NIL:
		return "null";
	case LT_F32:
		return "single-float";
	case LT_F64:
		return "double-float";
	case LT_STRUCT:
		return fmt("%s", SYM_NAME(t->sname));
	case LT_ARRAY:
		return fmt("(simple-array %s (%ld))", lt_str(t->elem), t->n);
	case LT_STR:
		return "string";
	default:
		return "<no value>";
	}
}

static char *mangle(const char *prefix, L sym)
{
	sbuf b = {0, 0, 0};
	const char *p = SYM_NAME(sym);
	sb_add(&b, prefix);
	/* symbols of the description's packages carry the last component of the
	 * package name: ISA.PPC::GPR -> ppc__gpr */
	if (strcmp(prefix, PFX "host_") && SYM_HOME(sym) && SYM_HOME(sym) != pkg_cl &&
	    SYM_HOME(sym) != pkg_user && SYM_HOME(sym) != pkg_kw) {
		const char *pn = SYM_HOME(sym)->name, *dot = strrchr(pn, '.');
		for (pn = dot ? dot + 1 : pn; *pn; pn++)
			sb_printf(&b, "%c", isalnum((unsigned char)*pn) ? tolower((unsigned char)*pn) : '_');
		sb_add(&b, "__");
	}
	for (; *p; p++) {
		unsigned char c = (unsigned char)*p;
		if (isalnum(c))
			sb_printf(&b, "%c", tolower(c));
		else if (c == '-')
			sb_add(&b, "_");
		else if (c == '*')
			sb_add(&b, "S");
		else if (c == '+')
			sb_add(&b, "P");
		else if (c == '%')
			sb_add(&b, "Q");
		else if (c == '/')
			sb_add(&b, "__");
		else
			sb_printf(&b, "X%02x", c);
	}
	return sb_take(&b);
}

/* MANGLE for a variable: an uninterned symbol's name without its last digits. GENSYM ends a name with its counter,
 * which the evaluator draws from too, and again after each collection (it expands a form once more when a
 * collection has cleared its expansions), so that number follows the collections and would rename the variable
 * with them. A local carries its number in the function instead (bind_local), a parameter its position. */
static char *mangle_var(const char *prefix, L sym)
{
	char *m = mangle(prefix, sym);
	size_t k = strlen(m), lo = strlen(prefix);
	if (!SYM_HOME(sym))
		while (k > lo && isdigit((unsigned char)m[k - 1]))
			m[--k] = 0;
	return m;
}

/* parameter I's C name */
static char *param_name(L sym, int i)
{
	return SYM_HOME(sym) ? mangle("p_", sym) : fmt("%s_%d", mangle_var("p_", sym), i);
}

static const char *int_ctype(int sgn, int bits)
{
	if (bits > 64)
		return sgn ? "int64_t" : "uint64_t";
	if (sgn)
		return bits <= 8 ? "int8_t" : bits <= 16 ? "int16_t" : bits <= 32 ? "int32_t" : "int64_t";
	return bits <= 8 ? "uint8_t" : bits <= 16 ? "uint16_t" : bits <= 32 ? "uint32_t" : "uint64_t";
}

const char *lt_ctype(const lt *t)
{
	switch (t->k) {
	case LT_INT:
		if (t->bits > 256)
			ctil_error(ABSENT, "%s has no runtime storage", lt_str(t));
		if (t->bits > 128)
			return PFX "u256";
		if (t->bits > 64)
			return PFX "u128";
		return int_ctype(t->sgn, t->bits);
	case LT_BOOL:
	case LT_NIL:
		return "int";
	case LT_F32:
		return "float";
	case LT_F64:
		return "double";
	case LT_STRUCT:
		return fmt("struct %s *", mangle("s_", t->sname));
	case LT_ARRAY:
		return fmt("%s *", t->elem->k == LT_STRUCT ? fmt("struct %s", mangle("s_", t->elem->sname))
							  : lt_ctype(t->elem));
	case LT_STR:
		return "const char *";
	default:
		return "void";
	}
}

/* ---- program state --------------------------------------------------------------- */

typedef struct tstore {
	L key;
	L var;
	lt *t;
	int nchg; /* passes in which the type grew: widen after a few (loop counters) */
	int lastit;   /* the spec's pass of the last growth (growths in one pass count once) */
	int frozen;   /* widened: later growth is checked at the assignment */
	int assigned; /* the variable is assigned (no constant propagation) */
	struct tstore *next;
} tstore;

typedef struct spec {
	L sym;     /* function name symbol */
	L fn;      /* closure */
	int nargs;
	lt **plt;  /* parameter types */
	lt *ret;
	char *cname;
	int state; /* 0 new, 1 lowering, 2 done */
	int ret_used_while_lowering;
	int iters;      /* iterations of lower_spec done (a BOT return after one is real) */
	int redo;       /* a callee lowered inside this iteration took its unknown return */
	int provisional; /* lowered with the unknown return of an outer spec in progress */
	tstore *store;
	char *code;
	char *proto;
	int pgtab;      /* its DEFINE-PAGED cache is declared (lw_call) */
	char *par;      /* the functions its independent loops' workers run (lw_independent), before it */
	struct spec *next;
} spec;

typedef struct gvar {
	L sym;
	char *cname;
	lt *t;
	struct gvar *next;
} gvar;

typedef struct sdef {
	L name;
	int emitted;
	struct sdef *next;
} sdef;

static spec *specs;
static L addr_entries = NIL;

static int addr_entry_has(L sym)
{
	L e;
	for (e = addr_entries; CONSP(e); e = CDR(e))
		if (CAR(e) == sym)
			return 1;
	return 0;
}

static void addr_entry_add(L sym)
{
	if (!addr_entry_has(sym))
		addr_entries = cons(sym, addr_entries);
}

/* each function's specs, beside the list above: GET-SPEC's lookup and LW-CALL's count of a function's
 * constant specialisations read that function's specs alone, not the whole list at every call site
 * (which made lowering O(call sites x specs): two thirds of the time on 15 680x0 models) */
typedef struct {
	L sym;
	spec **v; /* its specs, in the order they were made */
	int n, cap;
	int nconst; /* those with a constant integer parameter (lw_call's limit of 8) */
} sym_specs;
static sym_specs *sym_spec_tab;
static size_t sym_spec_cap, sym_spec_used;

static size_t sym_spec_slot(sym_specs *tab, size_t cap, L sym)
{
	size_t i = (size_t)(((uintptr_t)sym >> 4) * 2654435761u) & (cap - 1);
	while (tab[i].sym && tab[i].sym != sym)
		i = (i + 1) & (cap - 1);
	return i;
}

/* SYM's specs; NULL when it has none and MAKE is 0 */
static sym_specs *specs_of(L sym, int make)
{
	size_t i;
	if (!sym_spec_cap) {
		if (!make)
			return NULL;
		sym_spec_cap = 1024;
		sym_spec_tab = calloc(sym_spec_cap, sizeof *sym_spec_tab);
		if (!sym_spec_tab)
			ctil_error(ABSENT, "lowering: no memory for the table of %zu functions' specs", sym_spec_cap);
	}
	i = sym_spec_slot(sym_spec_tab, sym_spec_cap, sym);
	if (sym_spec_tab[i].sym || !make)
		return sym_spec_tab[i].sym ? &sym_spec_tab[i] : NULL;
	if (2 * (sym_spec_used + 1) > sym_spec_cap) {
		size_t cap = 2 * sym_spec_cap, k;
		sym_specs *tab = calloc(cap, sizeof *tab);
		if (!tab)
			ctil_error(ABSENT, "lowering: no memory for the table of %zu functions' specs", cap);
		for (k = 0; k < sym_spec_cap; k++)
			if (sym_spec_tab[k].sym)
				tab[sym_spec_slot(tab, cap, sym_spec_tab[k].sym)] = sym_spec_tab[k];
		free(sym_spec_tab);
		sym_spec_tab = tab;
		sym_spec_cap = cap;
		i = sym_spec_slot(sym_spec_tab, sym_spec_cap, sym);
	}
	sym_spec_tab[i].sym = sym;
	sym_spec_used++;
	return &sym_spec_tab[i];
}
static gvar *gvars;
static sdef *sdefs;
static sbuf structs_out;
static int spec_counter;

/* ---- function context ----------------------------------------------------------- */

typedef struct var {
	L sym;
	char *c;
	lt *t;
	int declared;
	int has_const; /* bound to a constant and never assigned */
	iv cval;
	L key; /* binding form, for the type store */
	struct var *next;
} var;

typedef struct blk {
	L name;
	char *label;
	char *res;
	L key;
	int want;
	struct blk *next;
} blk;

typedef struct tag {
	L name;
	char *label;
	struct tag *next;
} tag;

typedef struct fctx {
	sbuf *out;
	int ind;
	var *vars;
	blk *blks;
	tag *tags;
	spec *sp;
	int changed;
	int tmp;
	L fenv; /* macrolet environment for macroexpansion */
} fctx;

typedef struct {
	char *e;
	lt *t;
} cv;

static cv CV(char *e, lt *t)
{
	cv r;
	r.e = e;
	r.t = t;
	return r;
}

static void emit(fctx *c, const char *f, ...)
#if defined(__GNUC__)
    __attribute__((format(printf, 2, 3)))
#endif
    ;

static void emit(fctx *c, const char *f, ...)
{
	va_list ap;
	int i, n;
	char *tmp;
	for (i = 0; i < c->ind; i++)
		sb_add(c->out, "\t");
	va_start(ap, f);
	n = vsnprintf(NULL, 0, f, ap);
	va_end(ap);
	tmp = malloc((size_t)n + 1);
	va_start(ap, f);
	vsnprintf(tmp, (size_t)n + 1, f, ap);
	va_end(ap);
	sb_addn(c->out, tmp, (size_t)n);
	free(tmp);
	sb_add(c->out, "\n");
}

/* the condition of an if: redundant outer parentheses removed, so that
   "if ((a == b))" (clang -Wparentheses-equality) is never written */
static char *cond_text(const char *e)
{
	size_t n = strlen(e);
	while (n >= 2 && e[0] == '(' && e[n - 1] == ')') {
		size_t i;
		int d = 0;
		for (i = 0; i < n; i++) {
			if (e[i] == '(')
				d++;
			else if (e[i] == ')' && --d == 0)
				break;
		}
		if (i != n - 1)
			break;
		e++;
		n -= 2;
	}
	return ctil_strdup(e, n);
}

static char *newtmp(fctx *c, const char *base) { return fmt("%s%d", base, ++c->tmp); }

static char *where(L form)
{
	L w = form != ABSENT && OBJ_LINE(form) ? form : ctil_cur_form;
	if (w != ABSENT && OBJ_LINE(w)) {
		const char *f = ctil_file_name(OBJ_FILE(w)), *s = strrchr(f, '/');
		return fmt("\"%s:%u\"", s ? s + 1 : f, OBJ_LINE(w));
	}
	return "\"?\"";
}

static lt *store_get(fctx *c, L key, L v)
{
	tstore *s;
	for (s = c->sp->store; s; s = s->next)
		if (s->key == key && s->var == v)
			return s->t;
	return NULL;
}

static tstore *store_entry(fctx *c, L key, L v)
{
	tstore *s;
	for (s = c->sp->store; s; s = s->next)
		if (s->key == key && s->var == v)
			return s;
	return NULL;
}

static void store_join(fctx *c, L key, L v, lt *t)
{
	tstore *s;
	for (s = c->sp->store; s; s = s->next)
		if (s->key == key && s->var == v) {
			lt *j = lt_join(s->t, t);
			if (s->frozen && j->k == LT_INT && s->t->k == LT_INT && j->sgn == s->t->sgn)
				return;
			if (!lt_same(j, s->t)) {
				/* a loop counter grows once a pass, unbounded; straight-line code (fields
				 * deposited one after another higher up) grows many times in one pass, to a
				 * bound: one pass's growths count once, so that code gets its full width */
				if (s->lastit != c->sp->iters) {
					s->lastit = c->sp->iters;
					s->nchg++;
				}
				if (s->nchg > 2 && j->k == LT_INT) {
					j = lt_int(j->sgn, j->sgn || j->bits <= 64 ? 64 : j->bits <= 128 ? 128 : 256);
					s->frozen = 1;
				}
				s->t = j;
				c->changed = 1;
			}
			return;
		}
	s = ctil_alloc(sizeof *s);
	s->key = key;
	s->var = v;
	s->t = t;
	s->nchg = 0;
	s->lastit = c->sp->iters;
	s->frozen = 0;
	s->assigned = 0;
	s->next = c->sp->store;
	c->sp->store = s;
	c->changed = 1;
}

/* ---- literals ---------------------------------------------------------------------- */

/* a <prefix>_u256 constant: the value modulo 2^256 (two's complement) */
static char *mk256_lit(iv v)
{
	return fmt(PFX "mk256(UINT64_C(0x%llx), UINT64_C(0x%llx), UINT64_C(0x%llx), UINT64_C(0x%llx))",
		   (unsigned long long)v.w[3], (unsigned long long)v.w[2], (unsigned long long)v.w[1],
		   (unsigned long long)v.w[0]);
}

static cv int_lit(iv v)
{
	char buf[600];
	if (!iv_negp(v)) {
		if (!iv_fits_u64(v)) {
			if (iv_length(v) <= 128)
				return CV(fmt(PFX "mk128(UINT64_C(0x%llx), UINT64_C(0x%llx))", (unsigned long long)v.w[1],
					      (unsigned long long)v.w[0]),
					  lt_int(0, iv_length(v)));
			if (iv_length(v) <= 256)
				return CV(mk256_lit(v), lt_int(0, iv_length(v)));
			return CV(NULL, lt_int(0, iv_length(v)));
		}
		iv_to_str(v, 16, buf);
		return CV(fmt("UINT64_C(0x%s)", buf), lt_int(0, iv_length(v)));
	}
	if (!iv_fits_i64(v)) {
		if (iv_length(v) + 1 <= 128)
			return CV(fmt(PFX "mk128(UINT64_C(0x%llx), UINT64_C(0x%llx))", (unsigned long long)v.w[1],
				      (unsigned long long)v.w[0]),
				  lt_int(1, iv_length(v) + 1));
		if (iv_length(v) + 1 <= 256)
			return CV(mk256_lit(v), lt_int(1, iv_length(v) + 1));
		return CV(NULL, lt_int(1, iv_length(v) + 1));
	}
	if (iv_to_i64(v) == INT64_MIN)
		return CV("INT64_MIN", lt_int(1, 64));
	return CV(fmt("INT64_C(%lld)", (long long)iv_to_i64(v)), lt_int(1, iv_length(v) + 1));
}

static char *u64_lit(uint64_t v) { return fmt("UINT64_C(0x%llx)", (unsigned long long)v); }

static char *mask_lit(int n)
{
	return n >= 64 ? "UINT64_MAX" : u64_lit(((uint64_t)1 << n) - 1);
}

static char *flt_lit(double v, int dbl)
{
	char b[64];
	snprintf(b, sizeof b, dbl ? "%.17g" : "%.9g", v);
	if (!strchr(b, '.') && !strchr(b, 'e') && !strchr(b, 'n') && !strchr(b, 'i'))
		strcat(b, ".0");
	return dbl ? fmt("%s", b) : fmt("%sf", b);
}

static char *c_string(L s)
{
	sbuf b = {0, 0, 0};
	size_t i;
	sb_add(&b, "\"");
	for (i = 0; i < STR_N(s); i++) {
		unsigned char ch = (unsigned char)STR_P(s)[i];
		if (ch == '"' || ch == '\\')
			sb_printf(&b, "\\%c", ch);
		else if (ch == '\n')
			sb_add(&b, "\\n");
		else if (ch < 32 || ch > 126)
			sb_printf(&b, "\\%03o", ch);
		else
			sb_printf(&b, "%c", ch);
	}
	sb_add(&b, "\"");
	return sb_take(&b);
}

/* ---- memoised expansions: the fixpoint keys types by form identity, so a
 * form must expand to the same forms (and gensyms) on every pass ---------- */

static L memo_tab = ABSENT;

static L memo_get(L form, int tag)
{
	int found;
	L v;
	if (memo_tab == ABSENT) {
		memo_tab = mk_hash(0);
		gc_root(&memo_tab);
	}
	v = hash_get(memo_tab, form, &found);
	for (; found && CONSP(v); v = CDR(v))
		if (iv_to_i64(INT_IV(CAR(CAR(v)))) == tag)
			return CDR(CAR(v));
	return ABSENT;
}

static void memo_put(L form, int tag, L val)
{
	int found;
	L old;
	if (memo_tab == ABSENT) {
		memo_tab = mk_hash(0);
		gc_root(&memo_tab);
	}
	old = hash_get(memo_tab, form, &found);
	hash_put(memo_tab, form, cons(cons(mk_int64(tag), val), found ? old : NIL));
}

static L mexpand(L form, L fenv)
{
	L r;
	if (!CONSP(form))
		return form;
	/* memoised once for each set of local macros it was expanded under
	 * (MACRO_KEY, eval.c): a form shared by two WITH-ISA bodies, or by two
	 * operands one of which sits inside the other's MACROLET, would
	 * otherwise expand again each time, with new gensyms, and the types of
	 * the function lowering it would never settle */
	if (memo_get(form, 0) != ABSENT) {
		int found;
		L v = hash_get(memo_tab, form, &found);
		for (; found && CONSP(v); v = CDR(v))
			if (iv_to_i64(INT_IV(CAR(CAR(v)))) == 0 && macro_key_eq(CAR(CDR(CAR(v))), fenv))
				return CDR(CDR(CAR(v)));
	}
	r = macroexpand(form, fenv);
	memo_put(form, 0, cons(macro_key(fenv), r));
	return r;
}

/* ---- forward declarations -------------------------------------------------- */

static cv lw(fctx *c, L form, int want);
static char *lw_mod(fctx *c, L form, int n);
static spec *get_spec(L sym, L fn, lt **plt, int n, L form);
static void lower_spec(spec *s);
static gvar *get_gvar(L sym, L form);
static int is_int(cv v) { return v.t && v.t->k == LT_INT; }
static int is_wide_t(const lt *t) { return t && t->k == LT_INT && t->bits > 64; }
static int is_wide(cv v) { return is_wide_t(v.t); }

/* The width class of an integer: 64 (a C integer), 128 (65 to 128 bits, a
 * <prefix>_u128) or 256 (129 to 256 bits, a <prefix>_u256). The helpers of
 * the wide classes are named for 128 bits (add128, shr128_chk, s128to64);
 * WN gives the one of a class, its "128" read "256". */
static int wcls_t(const lt *t) { return !is_wide_t(t) ? 64 : t->bits > 128 ? 256 : 128; }
static int wcls(cv v) { return wcls_t(v.t); }

/* the wide class two operands are computed in: the wider one's, at least 128 */
static int wmax(cv a, cv b) { return wcls(a) == 256 || wcls(b) == 256 ? 256 : 128; }

static const char *WN(int w, const char *h)
{
	const char *p = strstr(h, "128");
	if (w != 256 || !p)
		return h;
	return fmt("%.*s256%s", (int)(p - h), h, p + 3);
}

/* the C type, the zero and the low 64 bits of wide class w */
static const char *wtype(int w) { return w == 256 ? PFX "u256" : PFX "u128"; }
static const char *wzero(int w) { return w == 256 ? PFX "mk256(0, 0, 0, 0)" : PFX "mk128(0, 0)"; }
static const char *LO64(int w) { return w == 256 ? PFX "lo64_256" : PFX "lo64"; }

/* expression E of class FROM (64: uint64_t) as class TO, modulo 2^TO:
 * zero-extended to a wider class, truncated to a narrower one (modular
 * contexts, where only the low bits count) */
static char *mcvt(char *e, int from, int to)
{
	if (from == to)
		return e;
	if (to == 128)
		return from == 256 ? fmt(PFX "lo128_256(%s)", e) : fmt(PFX "from64(%s)", e);
	return from == 128 ? fmt(PFX "from128_256(%s)", e) : fmt(PFX "from64_256(%s)", e);
}

/* an integer value in wide class w (128 or 256); a signed value is taken
 * modulo 2^w (sign-extended); a 256-bit value read as 128 bits is truncated,
 * which only modular contexts ask for */
static char *tow(cv v, int w)
{
	int k = wcls(v);
	if (k == w)
		return v.e; /* signed wide values are two's complement already */
	if (k == 256)
		return fmt(PFX "lo128_256(%s)", v.e);
	if (k == 128)
		return fmt("%s(%s)", v.t->sgn ? PFX "from_s128_256" : PFX "from128_256", v.e);
	if (w == 256)
		return v.t->sgn ? fmt(PFX "from_s64_256((int64_t)(%s))", v.e) : fmt(PFX "from64_256((uint64_t)(%s))", v.e);
	if (v.t->sgn)
		return fmt(PFX "from_s64((int64_t)(%s))", v.e);
	return fmt(PFX "from64((uint64_t)(%s))", v.e);
}

/* an integer value as <prefix>_u128 (its class at most 128) */
static char *to128(cv v) { return tow(v, 128); }

/* an integer used as a count or position (shift, bit index): a wide value
 * is narrowed to 64 bits, checked */
static char *cnt64(cv v, L form);

/* the low 64 bits of an integer value, as uint64_t */
static char *lo64(cv v)
{
	if (is_wide(v))
		return fmt("%s(%s)", LO64(wcls(v)), v.e);
	return fmt("((uint64_t)(%s))", v.e);
}

static const char *lowering_fn = "?";
static cv need_int(cv v, L form)
{
	/* an unknown (recursive) value during the fixpoint: a placeholder; the
	 * function is lowered again once the type is known */
	if (v.t && v.t->k == LT_BOT)
		return CV("0", lt_int(1, 64));
	if (!is_int(v))
		ctil_error(form, "integer expected, got a value of type %s (in %s)", lt_str(v.t), lowering_fn);
	return v;
}

/* the C domain (int64_t/uint64_t) an integer of type t is computed in */
static const char *dom(int sgn) { return sgn ? "int64_t" : "uint64_t"; }

/* convert integer value v into the 64-bit domain of signedness sgn, checked */
static char *to_dom(cv v, int sgn, L form);

static char *cnt64(cv v, L form)
{
	if (is_wide(v))
		return to_dom(v, v.t->sgn, form);
	return v.e;
}

static char *to_dom(cv v, int sgn, L form)
{
	if (is_wide(v)) {
		int w = wcls(v);
		if (v.t->sgn)
			return sgn ? fmt("%s(%s, 64, %s)", WN(w, PFX "s128to64"), v.e, where(form))
				   : fmt("%s(%s, 64, %s)", WN(w, PFX "s128tou64"), v.e, where(form));
		return sgn ? fmt("((int64_t)%s(%s, 63, %s))", WN(w, PFX "128to64"), v.e, where(form))
			   : fmt("%s(%s, 64, %s)", WN(w, PFX "128to64"), v.e, where(form));
	}
	if (v.t->sgn == sgn)
		return fmt("((%s)(%s))", dom(sgn), v.e);
	if (sgn) /* unsigned -> signed: fits unless 64 bits wide */
		return v.t->bits < 64 ? fmt("((int64_t)(%s))", v.e) : fmt(PFX "u2s((%s), 64, %s)", v.e, where(form));
	return fmt(PFX "s2u((%s), 64, %s)", v.e, where(form));
}

/* convert v to the storage of type t (assignment, parameter, return) */
static char *conv(fctx *c, cv v, lt *t, L form)
{
	(void)c;
	if (!t)
		ctil_error(form, "no runtime type");
	if (v.t && v.t->k == LT_BOT)
		return fmt("((%s)0)", lt_ctype(t));
	switch (t->k) {
	case LT_INT:
		need_int(v, form);
		if (is_wide_t(t)) {
			int fits = t->sgn == v.t->sgn ? v.t->bits <= t->bits : (!v.t->sgn && v.t->bits < t->bits);
			int tw = wcls_t(t);
			if (fits)
				return tow(v, tw);
			if (wcls(v) == 256 && tw == 128)
				return fmt(PFX "fit256_128(%s, %d, %d, %d, %s)", v.e, v.t->sgn, t->sgn, t->bits, where(form));
			return fmt("%s(%s, %d, %d, %d, %s)", WN(tw, PFX "fit128"), tow(v, tw), v.t->sgn, t->sgn, t->bits,
				   where(form));
		}
		if (is_wide(v)) {
			int w = wcls(v);
			if (v.t->sgn)
				return t->sgn ? fmt("((%s)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "s128to64"), v.e, t->bits, where(form))
					      : fmt("((%s)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "s128tou64"), v.e, t->bits, where(form));
			if (t->sgn)
				return fmt("((%s)(int64_t)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "128to64"), v.e, t->bits - 1,
					   where(form));
			return fmt("((%s)%s(%s, %d, %s))", lt_ctype(t), WN(w, PFX "128to64"), v.e, t->bits, where(form));
		}
		if (t->sgn == v.t->sgn ? v.t->bits <= t->bits : (!v.t->sgn && v.t->bits < t->bits))
			return fmt("((%s)(%s))", lt_ctype(t), v.e);
		if (t->sgn)
			return fmt("((%s)%s((%s)(%s), %d, %s))", lt_ctype(t), v.t->sgn ? PFX "s2s" : PFX "u2s",
				   dom(v.t->sgn), v.e, t->bits, where(form));
		return fmt("((%s)%s((%s)(%s), %d, %s))", lt_ctype(t), v.t->sgn ? PFX "s2u" : PFX "u2u",
			   dom(v.t->sgn), v.e, t->bits, where(form));
	case LT_BOOL:
		if (v.t->k == LT_BOOL || v.t->k == LT_NIL)
			return v.e;
		ctil_error(form, "boolean expected, got %s", lt_str(v.t));
	case LT_NIL:
		if (v.t->k == LT_NIL)
			return v.e;
		ctil_error(form, "NIL expected, got %s", lt_str(v.t));
	case LT_F32:
	case LT_F64:
		if (v.t->k == t->k)
			return v.e;
		ctil_error(form, "%s expected, got %s", lt_str(t), lt_str(v.t));
	case LT_STRUCT:
		if (v.t->k == LT_STRUCT && struct_isa(v.t->sname, t->sname)) {
			char *e = v.e;
			L s = v.t->sname;
			while (s != t->sname) {
				e = fmt("(&(%s)->base)", e);
				s = struct_parent(s);
			}
			return e;
		}
		ctil_error(form, "%s expected, got %s", lt_str(t), lt_str(v.t));
	case LT_ARRAY:
		if (lt_same(v.t, t))
			return v.e;
		ctil_error(form, "%s expected, got %s", lt_str(t), lt_str(v.t));
	case LT_STR:
		if (v.t->k == LT_STR)
			return v.e;
		ctil_error(form, "string literal expected");
	default:
		ctil_error(form, "value of type %s cannot be stored", lt_str(t));
	}
}

/* materialise v into a temporary (when a later operand has side effects) */
static cv materialise(fctx *c, cv v)
{
	char *t;
	if (!v.e || v.t->k == LT_NONE || v.t->k == LT_BOT || v.t->k == LT_STR)
		return v;
	t = newtmp(c, "t");
	emit(c, "%s %s = %s;", lt_ctype(lt_clamp(v.t)), t, v.e);
	return CV(t, lt_clamp(v.t));
}

/* ---- purity (does lowering this form have side effects?) ------------------------- */

static int pure_form(fctx *c, L form, int depth)
{
	L op;
	if (depth > 40)
		return 0;
	if (!CONSP(form))
		return 1;
	op = CAR(form);
	if (op == S_QUOTE)
		return 1;
	if (SYMBOLP(op)) {
		static const char *pure[] = {
		    "+", "-", "*", "LOGAND", "LOGIOR", "LOGXOR", "LOGNOT", "ASH", "LDB", "BYTE", "DPB",
		    "LOGBITP", "=", "/=", "<", ">", "<=", ">=", "NOT", "NULL", "THE", "IF", "1+", "1-",
		    "MIN", "MAX", "ABS", "INTEGER-LENGTH", "LOGCOUNT", "ZEROP", "PLUSP", "MINUSP", "EQ",
		    "EQL", "%STRUCT-REF", "AREF", "SVREF", "PROGN", "LET", "LET*", "FLOAT", NULL};
		int i;
		for (i = 0; pure[i]; i++)
			if (!strcmp(SYM_NAME(op), pure[i])) {
				L a;
				for (a = CDR(form); CONSP(a); a = CDR(a))
					if (!pure_form(c, CAR(a), depth + 1))
						return 0;
				return 1;
			}
		if (SYM_FLAGS(op) & SF_MACRO) {
			L e = mexpand(form, c->fenv);
			return pure_form(c, e, depth + 1);
		}
	}
	return 0;
}

/* lower a list of argument forms in order, keeping CL's left-to-right order
 * when a later argument has side effects */
static cv *lw_args(fctx *c, L args, int *n)
{
	int cnt = list_length(args), i, j;
	cv *v = ctil_alloc(sizeof(cv) * (size_t)(cnt ? cnt : 1));
	L a = args;
	for (i = 0; i < cnt; i++, a = CDR(a)) {
		if (i > 0 && !pure_form(c, CAR(a), 0))
			for (j = 0; j < i; j++)
				if (v[j].e && strncmp(v[j].e, "UINT64_C(", 9) && strncmp(v[j].e, "INT64_C(", 8) &&
				    strncmp(v[j].e, "t", 1))
					v[j] = materialise(c, v[j]);
		v[i] = lw(c, CAR(a), 1);
	}
	*n = cnt;
	return v;
}

/* ---- integer arithmetic ---------------------------------------------------- */

enum { AR_ADD, AR_SUB, AR_MUL };

static cv arith2(fctx *c, int op, cv a, cv b, L form)
{
	int sgn, bits;
	need_int(a, form);
	need_int(b, form);
	(void)c;
	if (op == AR_ADD) {
		sgn = a.t->sgn || b.t->sgn;
		bits = (sgn ? (sbits(a.t) > sbits(b.t) ? sbits(a.t) : sbits(b.t))
			    : (a.t->bits > b.t->bits ? a.t->bits : b.t->bits)) + 1;
	} else if (op == AR_SUB) {
		sgn = 1;
		bits = (sbits(a.t) > sbits(b.t) ? sbits(a.t) : sbits(b.t)) + 1;
	} else {
		sgn = a.t->sgn || b.t->sgn;
		bits = sgn ? sbits(a.t) + sbits(b.t) : a.t->bits + b.t->bits;
	}
	/* results up to 128 bits are exact in <prefix>_u128 (two's complement),
	 * and up to 256 bits in <prefix>_u256 when an operand is 256-bit; an
	 * exact result of narrower operands that may exceed 128 bits stays
	 * checked 128-bit arithmetic (a 256-bit context, such as (wrap 256 ...),
	 * computes it in 256 bits) */
	if ((bits > 64 || is_wide(a) || is_wide(b)) && (bits <= 128 || (wmax(a, b) == 256 && bits <= 256))) {
		int w = bits > 128 ? 256 : 128;
		if (op == AR_ADD)
			return CV(fmt("%s(%s, %s)", WN(w, PFX "add128"), tow(a, w), tow(b, w)), lt_int(sgn, bits));
		if (op == AR_SUB)
			return CV(fmt("%s(%s, %s)", WN(w, PFX "sub128"), tow(a, w), tow(b, w)), lt_int(1, bits));
		if (!sgn && !is_wide(a) && !is_wide(b))
			return CV(fmt(PFX "mul64x64((uint64_t)(%s), (uint64_t)(%s))", a.e, b.e), lt_int(0, bits));
		return CV(fmt("%s(%s, %s)", WN(w, PFX "mul128"), tow(a, w), tow(b, w)), lt_int(sgn, bits));
	}
	if (is_wide(a) || is_wide(b) || bits > 128) {
		/* the exact result may exceed 128 (256) bits: checked arithmetic */
		int w = wmax(a, b);
		char *x, *y;
		if (op == AR_SUB)
			sgn = 1;
		x = tow(a, w);
		y = tow(b, w);
		if (sgn) {
			if (!a.t->sgn && a.t->bits >= w)
				x = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), x, where(form));
			if (!b.t->sgn && b.t->bits >= w)
				y = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), y, where(form));
		}
		return CV(fmt("%s(%s, %s, %s)",
			      WN(w, op == AR_ADD ? (sgn ? PFX "adds128" : PFX "addu128")
				    : op == AR_SUB ? PFX "subs128"
						   : (sgn ? PFX "muls128" : PFX "mulu128")),
			      x, y, where(form)),
			  lt_int(sgn, w));
	}
	if (bits <= 64) {
		const char *o = op == AR_ADD ? "+" : op == AR_SUB ? "-" : "*";
		if (op == AR_MUL && sgn) /* avoid signed overflow UB in the product's C type */
			return CV(fmt("((int64_t)((uint64_t)%s * (uint64_t)%s))", to_dom(a, 1, form), to_dom(b, 1, form)),
				  lt_int(1, bits));
		return CV(fmt("(%s %s %s)", to_dom(a, sgn, form), o, to_dom(b, sgn, form)), lt_int(sgn, bits));
	}
	/* beyond 128 bits: checked 64-bit arithmetic that traps on overflow */
	{
		const char *h = op == AR_ADD ? (sgn ? PFX "adds" : PFX "addu")
				: op == AR_SUB ? PFX "subs"
					       : (sgn ? PFX "muls" : PFX "mulu");
		if (op == AR_SUB)
			sgn = 1;
		return CV(fmt("%s(%s, %s, %s)", h, to_dom(a, sgn, form), to_dom(b, sgn, form), where(form)), lt_int(sgn, 64));
	}
}

static cv logop(int op, cv a, cv b, L form)
{
	/* op: '&', '|', '^' */
	int sgn, bits;
	need_int(a, form);
	need_int(b, form);
	if (op == '&') {
		if (!a.t->sgn && !b.t->sgn) {
			sgn = 0;
			bits = a.t->bits < b.t->bits ? a.t->bits : b.t->bits;
		} else if (!a.t->sgn) {
			sgn = 0;
			bits = a.t->bits;
		} else if (!b.t->sgn) {
			sgn = 0;
			bits = b.t->bits;
		} else {
			sgn = 1;
			bits = a.t->bits > b.t->bits ? a.t->bits : b.t->bits;
		}
	} else if (!a.t->sgn && !b.t->sgn) {
		sgn = 0;
		bits = a.t->bits > b.t->bits ? a.t->bits : b.t->bits;
	} else {
		sgn = 1;
		bits = sbits(a.t) > sbits(b.t) ? sbits(a.t) : sbits(b.t);
	}
	if (bits > 64 || (sgn && (is_wide(a) || is_wide(b)))) {
		/* in the result's class: an operand of a wider class is truncated,
		 * which is exact (the result's other bits are the narrower one's);
		 * operands of at most 128 bits stay in 128 */
		int w = bits > 128 && wmax(a, b) == 256 ? 256 : 128;
		const char *h = op == '&' ? PFX "and128" : op == '|' ? PFX "or128" : PFX "xor128";
		return CV(fmt("%s(%s, %s)", WN(w, h), tow(a, w), tow(b, w)), lt_int(sgn, bits > w ? w : bits));
	}
	/* both in uint64_t: bitwise ops are exact on two's complement */
	{
		char *e = fmt("(%s %c %s)", lo64(a), op, lo64(b));
		if (sgn)
			e = fmt("((int64_t)%s)", e);
		return CV(e, lt_int(sgn, bits));
	}
}

/* constant integer value of a form, if it is one */
static int const_bool_d(fctx *c, L form, int depth);

static int const_int_d(fctx *c, L form, iv *out, int depth)
{
	if (INTP(form)) {
		*out = INT_IV(form);
		return 1;
	}
	if (SYMBOLP(form)) {
		var *v;
		for (v = c->vars; v; v = v->next)
			if (v->sym == form) {
				if (v->has_const) {
					*out = v->cval;
					return 1;
				}
				return 0;
			}
		if ((SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND) && INTP(SYM_VALUE(form))) {
			*out = INT_IV(SYM_VALUE(form));
			return 1;
		}
		return 0;
	}
	if (!CONSP(form) || depth > 30)
		return 0;
	if (CAR(form) == S_QUOTE && INTP(car(CDR(form)))) {
		*out = INT_IV(car(CDR(form)));
		return 1;
	}
	if (CAR(form) == intern("IF")) {
		int t = const_bool_d(c, car(CDR(form)), depth + 1);
		if (t < 0)
			return 0;
		return const_int_d(c, t ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), out, depth + 1);
	}
	if (SYMBOLP(CAR(form))) {
		static const char *foldable[] = {"+", "-", "*", "ASH", "LOGAND", "LOGIOR", "LOGXOR", "LOGNOT",
						 "1+", "1-", "MIN", "MAX", "ABS", "INTEGER-LENGTH", "LOGCOUNT", "MOD",
						 "REM", "FLOOR", "TRUNCATE", "CEILING", NULL};
		L op = CAR(form), a, vals = NIL;
		int i;
		if (SYM_FLAGS(op) & SF_MACRO) {
			L e = mexpand(form, c->fenv);
			return e != form && const_int_d(c, e, out, depth + 1);
		}
		for (i = 0; foldable[i]; i++)
			if (!strcmp(SYM_NAME(op), foldable[i]))
				break;
		if (!foldable[i] || !(SYM_FLAGS(op) & SF_FBOUND))
			return 0;
		for (a = CDR(form); CONSP(a); a = CDR(a)) {
			iv v;
			if (!const_int_d(c, CAR(a), &v, depth + 1))
				return 0;
			vals = cons(mk_int(v), vals);
		}
		{
			L r = apply_fn(SYM_FN(op), nreverse(vals));
			if (!INTP(r))
				return 0;
			*out = INT_IV(r);
			return 1;
		}
	}
	return 0;
}

static int const_int(fctx *c, L form, iv *out) { return const_int_d(c, form, out, 0); }

/* a test whose truth is known at compile time: 1 true, 0 false, -1 unknown */
static int const_bool_d(fctx *c, L form, int depth)
{
	static const char *cmps[] = {"=", "/=", "<", ">", "<=", ">=", NULL};
	int i;
	if (depth > 30)
		return -1;
	if (form == T)
		return 1;
	if (form == NIL)
		return 0;
	if (INTP(form))
		return 1;
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return -1;
	if (sym_is(CAR(form), "NOT") || sym_is(CAR(form), "NULL")) {
		int r = const_bool_d(c, car(CDR(form)), depth + 1);
		return r < 0 ? -1 : !r;
	}
	if (CAR(form) == intern("IF")) {
		int t = const_bool_d(c, car(CDR(form)), depth + 1);
		if (t < 0)
			return -1;
		return const_bool_d(c, t ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), depth + 1);
	}
	for (i = 0; cmps[i]; i++)
		if (sym_is(CAR(form), cmps[i])) {
			L a, vals = NIL;
			for (a = CDR(form); CONSP(a); a = CDR(a)) {
				iv v;
				if (!const_int_d(c, CAR(a), &v, depth + 1))
					return -1;
				vals = cons(mk_int(v), vals);
			}
			return apply_fn(SYM_FN(CAR(form)), nreverse(vals)) != NIL;
		}
	if (SYM_FLAGS(CAR(form)) & SF_MACRO) {
		L e = mexpand(form, c->fenv);
		return e != form ? const_bool_d(c, e, depth + 1) : -1;
	}
	return -1;
}

static int const_bool(fctx *c, L form) { return const_bool_d(c, form, 0); }

static int const_small(fctx *c, L form, int *out)
{
	iv v;
	if (!const_int(c, form, &v) || !iv_fits_i64(v) || iv_to_i64(v) > 100000 || iv_to_i64(v) < -100000)
		return 0;
	*out = (int)iv_to_i64(v);
	return 1;
}

/* (byte s p) with constant s and p */
static int const_bytespec(fctx *c, L bs, int *s, int *p)
{
	bs = mexpand(bs, c->fenv);
	if (CONSP(bs) && sym_is(CAR(bs), "BYTE") && const_small(c, car(CDR(bs)), s) &&
	    const_small(c, car(CDR(CDR(bs))), p))
		return 1;
	return 0;
}

/* ---- modular lowering: an expression of type uint64_t equal to the exact
 * value modulo 2^n (n <= 64) ------------------------------------------------- */

static char *mod_fallback(fctx *c, L form, int n)
{
	cv v = lw(c, form, 1);
	need_int(v, form);
	(void)n;
	return lo64(v);
}

static char *lw_modw(fctx *c, L form, int n);
static int binop(L f, const char *name, L *x, L *y);

/* (logior (ash V S) (ash V (- S K))), either order, wanted modulo 2^n for n <= K: V rotated left by S within K
 * bits when V is an unsigned variable of at most K bits and S an unsigned variable no greater than K (rotl's
 * expansion, core/bits.lisp). Lowered as one rotate, where the two shifts would each test their count's sign:
 * uint64_t for n <= 64, kit_u128 above. NULL when FORM is not that, or K is not a width the rotates take
 * (up to 64, or 128) */
static char *lw_rot(fctx *c, L form, int n)
{
	int pass;
	if (!CONSP(form) || !sym_is(CAR(form), "LOGIOR") || list_length(CDR(form)) != 2)
		return NULL;
	for (pass = 0; pass < 2; pass++) {
		L a = mexpand(car(CDR(form)), c->fenv), b = mexpand(car(CDR(CDR(form))), c->fenv);
		L v, s, v2, d, s2, kf;
		iv k;
		int kk;
		cv xv, sv;
		if (pass) {
			L t = a;
			a = b;
			b = t;
		}
		if (!binop(a, "ASH", &v, &s) || !binop(b, "ASH", &v2, &d) || !binop(mexpand(d, c->fenv), "-", &s2, &kf))
			continue;
		if (!SYMBOLP(v) || v != v2 || !SYMBOLP(s) || s != s2 || mexpand(v, c->fenv) != v ||
		    mexpand(s, c->fenv) != s || const_int(c, v, &k) || const_int(c, s, &k) || !const_small(c, kf, &kk))
			continue;
		if (!(kk >= 1 && kk <= 64) && kk != 128)
			continue;
		if (n > kk)
			continue;
		xv = lw(c, v, 1);
		sv = lw(c, s, 1);
		/* V below 2^K, and 0 <= S <= K: S has fewer bits than K + 1 needs */
		if (xv.t->k != LT_INT || xv.t->sgn || xv.t->bits > kk || sv.t->k != LT_INT || sv.t->sgn ||
		    sv.t->bits > 63 || ((uint64_t)1 << sv.t->bits) - 1 > (uint64_t)kk)
			continue;
		if (kk == 128)
			return fmt(n > 64 ? PFX "rotl128(%s, (uint64_t)(%s))" : PFX "lo64(" PFX "rotl128(%s, (uint64_t)(%s)))",
				   tow(xv, 128), sv.e);
		return fmt(PFX "rotl((uint64_t)(%s), (uint64_t)(%s), %d)", xv.e, sv.e, kk);
	}
	return NULL;
}

static char *lw_mod(fctx *c, L form, int n)
{
	iv k;
	L op;
	form = mexpand(form, c->fenv);
	if (const_int(c, form, &k)) {
		uint64_t m = iv_lo(k);
		if (n < 64)
			m &= ((uint64_t)1 << n) - 1;
		return u64_lit(m);
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return mod_fallback(c, form, n);
	op = CAR(form);
	{
		char *r = lw_rot(c, form, n);
		if (r)
			return r;
	}
	if (sym_is(op, "+") || sym_is(op, "*") || sym_is(op, "LOGAND") || sym_is(op, "LOGIOR") ||
	    sym_is(op, "LOGXOR")) {
		const char *o = sym_is(op, "+") ? " + " : sym_is(op, "*") ? " * " : sym_is(op, "LOGAND") ? " & "
						     : sym_is(op, "LOGIOR")                       ? " | "
												  : " ^ ";
		L a = CDR(form);
		sbuf b = {0, 0, 0};
		int first = 1;
		if (a == NIL)
			return sym_is(op, "*") ? "UINT64_C(1)" : sym_is(op, "LOGAND") ? "UINT64_MAX" : "UINT64_C(0)";
		/* operands with side effects keep their order: materialise first */
		for (; CONSP(a); a = CDR(a)) {
			char *e = lw_mod(c, CAR(a), n);
			if (CONSP(CDR(a)) && !pure_form(c, CAR(CDR(a)), 0)) {
				char *t = newtmp(c, "m");
				emit(c, "uint64_t %s = %s;", t, e);
				e = t;
			}
			sb_add(&b, first ? "(" : o);
			sb_add(&b, e);
			first = 0;
		}
		sb_add(&b, ")");
		return sb_take(&b);
	}
	if (sym_is(op, "-")) {
		L a = CDR(form);
		if (CDR(a) == NIL)
			return fmt("((uint64_t)0 - %s)", lw_mod(c, CAR(a), n));
		{
			sbuf b = {0, 0, 0};
			int first = 1;
			for (; CONSP(a); a = CDR(a)) {
				char *e = lw_mod(c, CAR(a), n);
				if (CONSP(CDR(a)) && !pure_form(c, CAR(CDR(a)), 0)) {
					char *t = newtmp(c, "m");
					emit(c, "uint64_t %s = %s;", t, e);
					e = t;
				}
				sb_add(&b, first ? "(" : " - ");
				sb_add(&b, e);
				first = 0;
			}
			sb_add(&b, ")");
			return sb_take(&b);
		}
	}
	if (sym_is(op, "LOGNOT"))
		return fmt("(~%s)", lw_mod(c, car(CDR(form)), n));
	if (sym_is(op, "1+"))
		return fmt("(%s + 1u)", lw_mod(c, car(CDR(form)), n));
	if (sym_is(op, "1-"))
		return fmt("(%s - 1u)", lw_mod(c, car(CDR(form)), n));
	if (sym_is(op, "ASH")) {
		L x = car(CDR(form)), kf = car(CDR(CDR(form)));
		int sh;
		if (const_small(c, kf, &sh)) {
			if (sh >= 0) {
				if (sh >= n) {
					if (!pure_form(c, x, 0))
						lw(c, x, 0);
					return "UINT64_C(0)";
				}
				return fmt("(%s << %d)", lw_mod(c, x, n - sh), sh);
			}
			if (n - sh <= 64)
				return fmt("(%s >> %d)", lw_mod(c, x, n - sh), -sh);
			{
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv))
					return fmt("%s(%s(%s, %d))", LO64(wcls(xv)), WN(wcls(xv), xv.t->sgn ? PFX "sar128" : PFX "shr128"),
						   xv.e, -sh);
				if (xv.t->sgn)
					return fmt("((uint64_t)" PFX "sar((int64_t)(%s), %d))", xv.e, -sh);
				return fmt("((uint64_t)" PFX "shr((uint64_t)(%s), %d))", xv.e, -sh);
			}
		}
		{
			cv kv = need_int(lw(c, kf, 1), form);
			kv.e = cnt64(kv, form);
			if (!kv.t->sgn)
				return fmt(PFX "shl(%s, (uint64_t)(%s))", lw_mod(c, x, n), kv.e);
			{
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv) && !xv.t->sgn)
					/* a value wider than 64 bits shifted by a count of either sign, modulo 2^n
					   (n <= 64): its low half to the left, the whole value to the right */
					return fmt("((int64_t)(%s) >= 0 ? " PFX "shl(%s(%s), (uint64_t)(%s)) : "
						   "%s(%s(%s, (uint64_t)-(int64_t)(%s))))",
						   kv.e, LO64(wcls(xv)), xv.e, kv.e, LO64(wcls(xv)), WN(wcls(xv), PFX "shr128"), xv.e,
						   kv.e);
				if (is_wide(xv))
					/* a signed value wider than 64 bits likewise, shifted arithmetically
					   to the right */
					return fmt("((int64_t)(%s) >= 0 ? " PFX "shl(%s(%s), (uint64_t)(%s)) : "
						   "%s(%s(%s, (uint64_t)-(int64_t)(%s))))",
						   kv.e, LO64(wcls(xv)), xv.e, kv.e, LO64(wcls(xv)), WN(wcls(xv), PFX "sar128"), xv.e,
						   kv.e);
				if (xv.t->sgn)
					return fmt(PFX "ash_mod((uint64_t)(%s), (int64_t)(%s))", xv.e, kv.e);
				return fmt("((int64_t)(%s) >= 0 ? " PFX "shl((uint64_t)(%s), (uint64_t)(%s)) : "
					   PFX "shr((uint64_t)(%s), (uint64_t)-(int64_t)(%s)))",
					   kv.e, xv.e, kv.e, xv.e, kv.e);
			}
		}
	}
	if (sym_is(op, "LDB")) {
		int s, p;
		L x = car(CDR(CDR(form)));
		if (const_bytespec(c, car(CDR(form)), &s, &p) && (p < 0 || s < 0))
			return fmt("(" PFX "trap(\"negative byte specifier\", %s), UINT64_C(0))", where(form));
		if (const_bytespec(c, car(CDR(form)), &s, &p)) {
			int keep = s < n ? s : n, m = p + keep;
			char *e;
			if (m <= 64)
				e = lw_mod(c, x, m);
			else if (m <= 256) {
				int w = m > 128 ? 256 : 128;
				/* a field of the high half is read from it: through shr128, the vector code clang 22's
				 * SLP vectorizer made of both halves' fields was lowered wrong by x86's AVX-512 code
				 * generator (tests/lower/spucmp.lisp) */
				if (w == 128 && p >= 64)
					e = fmt("(" PFX "hi64(%s) >> %d)", lw_modw(c, x, m), p - 64);
				else
					e = fmt("%s(%s(%s, %d))", LO64(w), WN(w, PFX "shr128"), lw_modw(c, x, m), p);
				return s < n ? fmt("(%s & %s)", e, mask_lit(s)) : e;
			} else {
				cv xv = need_int(lw(c, x, 1), form);
				if (is_wide(xv)) {
					int w = wcls(xv);
					e = p >= w && !xv.t->sgn ? "UINT64_C(0)"
								 : fmt("%s(%s(%s, %d))", LO64(w), WN(w, xv.t->sgn ? PFX "sar128" : PFX "shr128"), xv.e, p);
					return s < n ? fmt("(%s & %s)", e, mask_lit(s)) : e;
				}
				e = fmt("((uint64_t)(%s))", xv.e);
				if (xv.t->sgn && p >= 64)
					return fmt("((uint64_t)(-(int64_t)((int64_t)(%s) < 0)) & %s)", xv.e, mask_lit(keep));
				if (p >= 64)
					return "UINT64_C(0)";
			}
			if (p)
				e = fmt("(%s >> %d)", e, p);
			if (s < n)
				e = fmt("(%s & %s)", e, mask_lit(s));
			return e;
		}
		return mod_fallback(c, form, n);
	}
	if (sym_is(op, "DPB")) {
		int s, p;
		if (const_bytespec(c, car(CDR(CDR(form))), &s, &p) && (p < 0 || s < 0))
			return fmt("(" PFX "trap(\"negative byte specifier\", %s), UINT64_C(0))", where(form));
		if (const_bytespec(c, car(CDR(CDR(form))), &s, &p) && p < 64) {
			char *nw = lw_mod(c, car(CDR(form)), n);
			char *x = lw_mod(c, car(CDR(CDR(CDR(form)))), n);
			char *m = fmt("(%s << %d)", mask_lit(s), p);
			return fmt("((%s & ~%s) | ((%s << %d) & %s))", x, m, nw, p, m);
		}
		return mod_fallback(c, form, n);
	}
	if (sym_is(op, "IF")) {
		/* ternary when both branches lower without statements */
		sbuf *save = c->out, ba = {0, 0, 0}, bb = {0, 0, 0};
		int kb = const_bool(c, car(CDR(form)));
		cv test;
		if (kb >= 0) /* a test known at compile time: only the live branch, as LW does */
			return lw_mod(c, kb ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), n);
		test = lw(c, car(CDR(form)), 1);
		char *ea, *eb;
		if (test.t->k != LT_BOOL && test.t->k != LT_NIL) {
			c->out = save;
			return mod_fallback(c, form, n);
		}
		c->out = &ba;
		ea = lw_mod(c, car(CDR(CDR(form))), n);
		c->out = &bb;
		eb = lw_mod(c, car(CDR(CDR(CDR(form)))), n);
		c->out = save;
		if (ba.n == 0 && bb.n == 0)
			return fmt("(%s ? %s : %s)", test.e, ea, eb);
		{
			char *t = newtmp(c, "m");
			emit(c, "uint64_t %s;", t);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			emit(c, "\t%s = %s;", t, ea);
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			emit(c, "\t%s = %s;", t, eb);
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return t;
		}
	}
	return mod_fallback(c, form, n);
}

/* modular lowering for 64 < n <= 256: an expression of n's wide class (a
 * <prefix>_u128 up to 128 bits, a <prefix>_u256 above) equal to the exact
 * value modulo 2^n */
static int ncls(int n) { return n > 128 ? 256 : 128; }

/* the same, in wide class w (at least n's) */
static char *lw_modc(fctx *c, L form, int n, int w)
{
	return mcvt(lw_modw(c, form, n), ncls(n), w);
}

static char *lw_modw(fctx *c, L form, int n)
{
	iv k;
	L op;
	int w = ncls(n);
	form = mexpand(form, c->fenv);
	if (const_int(c, form, &k)) {
		uint64_t m[4];
		int i;
		for (i = 0; i < 4; i++)
			m[i] = i * 64 >= n ? 0 : (i + 1) * 64 <= n ? k.w[i] : k.w[i] & (((uint64_t)1 << (n - i * 64)) - 1);
		if (w == 128)
			return fmt(PFX "mk128(UINT64_C(0x%llx), UINT64_C(0x%llx))", (unsigned long long)m[1], (unsigned long long)m[0]);
		return fmt(PFX "mk256(UINT64_C(0x%llx), UINT64_C(0x%llx), UINT64_C(0x%llx), UINT64_C(0x%llx))",
			   (unsigned long long)m[3], (unsigned long long)m[2], (unsigned long long)m[1], (unsigned long long)m[0]);
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		goto fallback;
	op = CAR(form);
	if (w == 128) {
		char *r = lw_rot(c, form, n);
		if (r)
			return r;
	}
	if (sym_is(op, "+") || sym_is(op, "*") || sym_is(op, "LOGAND") || sym_is(op, "LOGIOR") ||
	    sym_is(op, "LOGXOR") || sym_is(op, "-")) {
		const char *h = WN(w, sym_is(op, "+") ? PFX "add128" : sym_is(op, "*") ? PFX "mul128"
				      : sym_is(op, "LOGAND")                            ? PFX "and128"
				      : sym_is(op, "LOGIOR")                            ? PFX "or128"
				      : sym_is(op, "LOGXOR")                            ? PFX "xor128"
											: PFX "sub128");
		L a = CDR(form);
		char *acc;
		if (a == NIL)
			goto fallback;
		if (sym_is(op, "-") && CDR(a) == NIL)
			return fmt("%s(%s, %s)", WN(w, PFX "sub128"), wzero(w), lw_modw(c, CAR(a), n));
		acc = lw_modw(c, CAR(a), n);
		for (a = CDR(a); CONSP(a); a = CDR(a)) {
			if (!pure_form(c, CAR(a), 0)) {
				char *t = newtmp(c, "m");
				emit(c, "%s %s = %s;", wtype(w), t, acc);
				acc = t;
			}
			acc = fmt("%s(%s, %s)", h, acc, lw_modw(c, CAR(a), n));
		}
		return acc;
	}
	if (sym_is(op, "LOGNOT"))
		return fmt("%s(%s)", WN(w, PFX "not128"), lw_modw(c, car(CDR(form)), n));
	if (sym_is(op, "ASH")) {
		L x = car(CDR(form));
		int sh;
		if (const_small(c, car(CDR(CDR(form))), &sh)) {
			if (sh >= 0)
				return sh >= n ? (char *)wzero(w) : fmt("%s(%s, %d)", WN(w, PFX "shl128"), lw_modc(c, x, n - sh, w), sh);
			if (n - sh <= w) /* x modulo 2^(n - sh), shifted right */
				return fmt("%s(%s, %d)", WN(w, PFX "shr128"), lw_modc(c, x, n - sh, w), -sh);
			goto fallback;
		}
		{
			/* variable count: left shifts are modular, right shifts need x exact */
			cv kv = need_int(lw(c, car(CDR(CDR(form))), 1), form);
			cv xv = need_int(lw(c, x, 1), form);
			int wx = wcls(xv) > w ? wcls(xv) : w;
			kv.e = cnt64(kv, form);
			char *t = newtmp(c, "k");
			if (xv.t->sgn)
				goto fallback;
			emit(c, "int64_t %s = (int64_t)(%s);", t, kv.t->sgn ? kv.e : fmt(PFX "u2s(%s, 64, %s)", kv.e, where(form)));
			return mcvt(fmt("(%s >= 0 ? %s(%s, (uint64_t)%s) : %s(%s, (uint64_t)-%s))", t, WN(wx, PFX "shl128"),
					tow(xv, wx), t, WN(wx, PFX "shr128"), tow(xv, wx), t),
				    wx, w);
		}
	}
	if (sym_is(op, "LDB")) {
		int sz, p;
		if (const_bytespec(c, car(CDR(form)), &sz, &p) && (p < 0 || sz < 0))
			return fmt("(" PFX "trap(\"negative byte specifier\", %s), %s)", where(form), wzero(w));
		if (const_bytespec(c, car(CDR(form)), &sz, &p)) {
			int keep = sz < n ? sz : n, m = p + keep, wm;
			char *e;
			if (m > 256) {
				/* no class holds x modulo 2^m: x exact (256 bits at most), its bits from 256 up its sign's,
				   as lw_mod reads a field past 256 bits; the fallback would lower this LDB again, which
				   lw_prim hands back here */
				cv xv = need_int(lw(c, car(CDR(CDR(form))), 1), form);
				e = fmt("%s(%s, %d)", WN(256, xv.t->sgn ? PFX "sar128" : PFX "shr128"), tow(xv, 256), p);
				if (sz < n)
					e = fmt("%s(%s, %d)", WN(256, PFX "low128"), e, sz);
				return mcvt(e, 256, w);
			}
			if (m < 65)
				m = 65;
			wm = ncls(m) > w ? ncls(m) : w;
			e = fmt("%s(%s, %d)", WN(wm, PFX "shr128"), lw_modc(c, car(CDR(CDR(form))), m, wm), p);
			if (sz < n)
				e = fmt("%s(%s, %d)", WN(wm, PFX "low128"), e, sz);
			return mcvt(e, wm, w);
		}
		goto fallback;
	}
	if (sym_is(op, "DPB")) {
		int sz, p;
		if (const_bytespec(c, car(CDR(CDR(form))), &sz, &p) && p >= 0 && sz >= 0 && p + sz <= w) {
			char *x = lw_modw(c, car(CDR(CDR(CDR(form)))), n);
			char *nw = sz > 64 ? lw_modc(c, car(CDR(form)), sz, w) : mcvt(lw_mod(c, car(CDR(form)), sz), 64, w);
			return fmt("%s(%s, %s, %d, %d)", WN(w, PFX "dpb128"), x, nw, sz, p);
		}
		goto fallback;
	}
	if (sym_is(op, "IF")) {
		/* each branch modulo 2^n (SEXT's (if (logbitp ...) (- v (ash 1 n)) v),
		 * whose exact value may need more than 256 bits) */
		int kb = const_bool(c, car(CDR(form)));
		cv test;
		sbuf *save = c->out, ba = {0, 0, 0}, bb = {0, 0, 0};
		char *ea, *eb, *t;
		if (kb >= 0)
			return lw_modw(c, kb ? car(CDR(CDR(form))) : car(CDR(CDR(CDR(form)))), n);
		test = lw(c, car(CDR(form)), 1);
		if (test.t->k != LT_BOOL && test.t->k != LT_NIL)
			goto fallback;
		c->out = &ba;
		ea = lw_modw(c, car(CDR(CDR(form))), n);
		c->out = &bb;
		eb = lw_modw(c, car(CDR(CDR(CDR(form)))), n);
		c->out = save;
		/* the test as it is: cond_text takes its outer parentheses off, which a ?: of its own (an AND)
		   needs inside this one */
		if (ba.n == 0 && bb.n == 0)
			return fmt("(%s ? %s : %s)", test.e, ea, eb);
		t = newtmp(c, "m");
		emit(c, "%s %s;", wtype(w), t);
		emit(c, "if (%s) {", cond_text(test.e));
		if (ba.n)
			sb_add(c->out, ba.p);
		emit(c, "\t%s = %s;", t, ea);
		emit(c, "} else {");
		if (bb.n)
			sb_add(c->out, bb.p);
		emit(c, "\t%s = %s;", t, eb);
		emit(c, "}");
		free(ba.p);
		free(bb.p);
		return t;
	}
fallback: {
	cv v = need_int(lw(c, form, 1), form);
	return tow(v, w);
}
}

/* (the (unsigned-byte n) x) / (signed-byte n): the value is asserted to fit,
 * so it is computed modulo 2^n (like SBCL at safety 0) */
static cv lw_the_int(fctx *c, lt *t, L x)
{
	int n = t->bits > 64 ? 64 : t->bits;
	if (t->bits > 64) {
		int w = t->bits > 256 ? 256 : t->bits, k = ncls(w);
		char *e = lw_modw(c, x, w);
		if (t->sgn)
			return CV(w < k ? fmt("%s(%s, %d)", WN(k, PFX "sext128"), e, w) : e, lt_int(1, w));
		return CV(w < k ? fmt("%s(%s, %d)", WN(k, PFX "low128"), e, w) : e, lt_int(0, w));
	}
	char *e = lw_mod(c, x, n);
	if (!t->sgn)
		return CV(n < 64 ? fmt("(%s & %s)", e, mask_lit(n)) : e, lt_int(0, t->bits));
	if (n == 64)
		return CV(fmt("((int64_t)%s)", e), lt_int(1, 64));
	return CV(fmt("((int64_t)((%s ^ %s) & %s) - (int64_t)%s)", e, u64_lit((uint64_t)1 << (n - 1)), mask_lit(n),
		      u64_lit((uint64_t)1 << (n - 1))),
		  lt_int(1, n));
}

/* ---- comparisons ------------------------------------------------------------------ */

static char *cmp2(cv a, cv b, const char *op, L form)
{
	if (a.t->k == LT_F32 || a.t->k == LT_F64 || b.t->k == LT_F32 || b.t->k == LT_F64)
		return fmt("(%s %s %s)", a.e, op, b.e);
	need_int(a, form);
	need_int(b, form);
	if (is_wide(a) || is_wide(b)) {
		char *x, *y;
		int sg = a.t->sgn || b.t->sgn, w = wmax(a, b);
		const char *lt = WN(w, sg ? PFX "lts128" : PFX "lt128");
		const char *ng = WN(w, PFX "neg128p"), *eq = WN(w, PFX "eq128"), *ult = WN(w, PFX "lt128");
		x = tow(a, w);
		y = tow(b, w);
		if (sg && ((!a.t->sgn && a.t->bits >= w) || (!b.t->sgn && b.t->bits >= w))) {
			/* a signed value against an unsigned one that may have its top
			 * bit set: a negative value is below it, else compare unsigned */
			int a_signed = a.t->sgn;
			const char *s = a_signed ? x : y, *u = a_signed ? y : x;
			const char *rel = op;
			if (!a_signed) /* rewrite u OP s as s OP' u */
				rel = !strcmp(op, "<") ? ">" : !strcmp(op, ">") ? "<" : !strcmp(op, "<=") ? ">=" : !strcmp(op, ">=") ? "<=" : op;
			if (!strcmp(rel, "=="))
				return fmt("(!%s(%s) && %s(%s, %s))", ng, s, eq, s, u);
			if (!strcmp(rel, "!="))
				return fmt("(%s(%s) || !%s(%s, %s))", ng, s, eq, s, u);
			if (!strcmp(rel, "<"))
				return fmt("(%s(%s) || %s(%s, %s))", ng, s, ult, s, u);
			if (!strcmp(rel, "<="))
				return fmt("(%s(%s) || !%s(%s, %s))", ng, s, ult, u, s);
			if (!strcmp(rel, ">"))
				return fmt("(!%s(%s) && %s(%s, %s))", ng, s, ult, u, s);
			return fmt("(!%s(%s) && !%s(%s, %s))", ng, s, ult, s, u);
		}
		if (!strcmp(op, "=="))
			return fmt("%s(%s, %s)", eq, x, y);
		if (!strcmp(op, "!="))
			return fmt("(!%s(%s, %s))", eq, x, y);
		if (!strcmp(op, "<"))
			return fmt("%s(%s, %s)", lt, x, y);
		if (!strcmp(op, ">"))
			return fmt("%s(%s, %s)", lt, y, x);
		if (!strcmp(op, "<="))
			return fmt("(!%s(%s, %s))", lt, y, x);
		return fmt("(!%s(%s, %s))", lt, x, y);
	}
	if (a.t->sgn == b.t->sgn)
		return fmt("((%s)(%s) %s (%s)(%s))", dom(a.t->sgn), a.e, op, dom(a.t->sgn), b.e);
	/* mixed: if the unsigned one fits int64, compare signed */
	if ((!a.t->sgn && a.t->bits < 64) || (!b.t->sgn && b.t->bits < 64))
		return fmt("((int64_t)(%s) %s (int64_t)(%s))", a.e, op, b.e);
	{
		const char *sa = a.e, *sb = b.e;
		int a_signed = a.t->sgn;
		if (!strcmp(op, "=="))
			return a_signed ? fmt(PFX "eq_su(%s, %s)", sa, sb) : fmt(PFX "eq_su(%s, %s)", sb, sa);
		if (!strcmp(op, "!="))
			return a_signed ? fmt("(!" PFX "eq_su(%s, %s))", sa, sb) : fmt("(!" PFX "eq_su(%s, %s))", sb, sa);
		if (!strcmp(op, "<"))
			return a_signed ? fmt(PFX "lt_su(%s, %s)", sa, sb) : fmt(PFX "lt_us(%s, %s)", sa, sb);
		if (!strcmp(op, ">"))
			return a_signed ? fmt(PFX "lt_us(%s, %s)", sb, sa) : fmt(PFX "lt_su(%s, %s)", sb, sa);
		if (!strcmp(op, "<="))
			return a_signed ? fmt("(!" PFX "lt_us(%s, %s))", sb, sa) : fmt("(!" PFX "lt_su(%s, %s))", sb, sa);
		return a_signed ? fmt("(!" PFX "lt_su(%s, %s))", sa, sb) : fmt("(!" PFX "lt_us(%s, %s))", sa, sb);
	}
}

/* Compare a constant with the other operand's range in source order. At a range
   boundary an ordered comparison may reduce to equality even if neither answer
   is certain. lw_compare materialises the operands before folding their values. */
static int cmp_folds(fctx *c, cv a, cv b, const char **pair_op, L fa, L fb)
{
	const char *op = *pair_op;
	iv ka, kb;
	int ha = const_int(c, fa, &ka), hb = const_int(c, fb, &kb);
	if (a.t->k != LT_INT || b.t->k != LT_INT || is_wide(a) || is_wide(b))
		return -1;
	if (!ha && !hb)
		return -1;
	lt *t = ha ? b.t : a.t;
	if (t->bits < 1 || t->bits > 64)
		return -1;
	iv k = ha ? ka : kb, lo, hi;
	if (ha && hb) {
		lo = hi = kb;
	} else if (t->sgn) {
		if (t->bits >= 64) {
			lo = iv_from_i64(INT64_MIN);
			hi = iv_from_i64(INT64_MAX);
		} else {
			int64_t m = (int64_t)1 << (t->bits - 1);
			lo = iv_from_i64(-m);
			hi = iv_from_i64(m - 1);
		}
	} else {
		lo = iv_from_u64(0);
		hi = t->bits >= 64 ? iv_from_u64(UINT64_MAX)
					 : iv_from_u64((UINT64_C(1) << t->bits) - 1);
	}
	int xlo = ha ? iv_cmp(k, hi) : iv_cmp(lo, k);
	int xhi = ha ? iv_cmp(k, lo) : iv_cmp(hi, k);
	if ((xlo == 0 && !strcmp(op, "<=")) || (xhi == 0 && !strcmp(op, ">=")))
		*pair_op = "==";
	else if ((xlo == 0 && !strcmp(op, ">")) || (xhi == 0 && !strcmp(op, "<")))
		*pair_op = "!=";
	if (!strcmp(op, "<"))
		return xlo >= 0 ? 0 : xhi < 0 ? 1 : -1;
	if (!strcmp(op, "<="))
		return xlo > 0 ? 0 : xhi <= 0 ? 1 : -1;
	if (!strcmp(op, ">"))
		return xhi <= 0 ? 0 : xlo > 0 ? 1 : -1;
	if (!strcmp(op, ">="))
		return xhi < 0 ? 0 : xlo >= 0 ? 1 : -1;
	if (!strcmp(op, "=="))
		return xlo > 0 || xhi < 0 ? 0 : xlo == 0 && xhi == 0 ? 1 : -1;
	if (!strcmp(op, "!="))
		return xlo > 0 || xhi < 0 ? 1 : xlo == 0 && xhi == 0 ? 0 : -1;
	return -1;
}

static int fold_pending(const char *e)
{
	/* an expression already a temporary or a literal: no side effect to keep */
	return e && strncmp(e, "UINT64_C(", 9) && strncmp(e, "INT64_C(", 8) && strncmp(e, "t", 1);
}

static cv lw_compare(fctx *c, L form, const char *op)
{
	int n, i;
	cv *v = lw_args(c, CDR(form), &n);
	sbuf b = {0, 0, 0};
	L fa;
	if (n < 1)
		ctil_error(form, "comparison needs arguments");
	if (n == 1)
		return CV("1", lt_k(LT_BOOL));
	if (n > 2)
		for (i = 1; i < n - 1; i++)
			v[i] = materialise(c, v[i]);
	int first = 1;
	for (i = 0, fa = CDR(form); i + 1 < n; i++, fa = CDR(fa)) {
		/* the folded answer replaces the pair, so an operand's side effect runs first */
		if (fold_pending(v[i].e))
			v[i] = materialise(c, v[i]);
		if (fold_pending(v[i + 1].e))
			v[i + 1] = materialise(c, v[i + 1]);
		const char *pair_op = op;
		int f = cmp_folds(c, v[i], v[i + 1], &pair_op, CAR(fa), CAR(CDR(fa)));
		if (f == 0) {
			for (int j = i + 2; j < n; j++)
				if (fold_pending(v[j].e))
					v[j] = materialise(c, v[j]);
			free(b.p);
			return CV("(0)", lt_k(LT_BOOL)); /* one settled false: the conjunction is false */
		}
		if (f == 1)
			continue; /* settled true: it adds nothing to the conjunction */
		if (!first)
			sb_add(&b, " && ");
		sb_add(&b, cmp2(v[i], v[i + 1], pair_op, form));
		first = 0;
	}
	return CV(first ? "(1)" : fmt("(%s)", sb_take(&b)), lt_k(LT_BOOL));
}

/* ---- struct access ------------------------------------------------------------ */

static L struct_slots(L s) { return getprop(s, "%STRUCT-SLOTS"); }

static char *slot_path(L s, int idx)
{
	L parent = struct_parent(s);
	int np = parent != NIL ? list_length(struct_slots(parent)) : 0;
	if (idx < np)
		return fmt("base.%s", slot_path(parent, idx));
	return mangle("f_", car(nth(idx, struct_slots(s))));
}

static lt *slot_type(L s, int idx, L form)
{
	L slot = nth(idx, struct_slots(s));
	lt *t = lt_parse(car(CDR(CDR(slot))), form);
	if (!t)
		ctil_error(form, "slot %s of %s needs a :type for run time", SYM_NAME(car(slot)), SYM_NAME(s));
	return t;
}

/* value of a storage location of type t named by the C lvalue lv */
static cv place_value(char *lv, lt *t)
{
	if (t->k == LT_STRUCT)
		return CV(fmt("(&%s)", lv), t);
	return CV(lv, t); /* arrays decay to pointers */
}

static cv lw_struct_ref(fctx *c, L form, int set)
{
	L a = CDR(form);
	cv obj = lw(c, car(a), 1);
	L tsym = car(CDR(a));
	int idx;
	lt *st;
	if (CONSP(tsym) && CAR(tsym) == S_QUOTE)
		tsym = car(CDR(tsym));
	if (!const_small(c, car(CDR(CDR(a))), &idx))
		ctil_error(form, "%%STRUCT-REF needs a constant index");
	if (obj.t->k != LT_STRUCT)
		ctil_error(form, "struct accessor on %s", lt_str(obj.t));
	need_struct(obj.t->sname);
	{
		cv base = CV(obj.e, obj.t);
		lt want;
		memset(&want, 0, sizeof want);
		want.k = LT_STRUCT;
		want.sname = tsym;
		obj = CV(conv(c, base, &want, form), &want);
	}
	st = slot_type(tsym, idx, form);
	{
		char *lv = fmt("(%s)->%s", obj.e, slot_path(tsym, idx));
		if (!set)
			return place_value(lv, st);
		if (st->k == LT_STRUCT || st->k == LT_ARRAY)
			ctil_error(form, "a struct or array slot cannot be replaced at run time");
		{
			cv v = lw(c, car(CDR(CDR(CDR(a)))), 1);
			char *t = newtmp(c, "t");
			emit(c, "%s %s = %s;", lt_ctype(st), t, conv(c, v, st, form));
			emit(c, "%s = %s;", lv, t);
			return CV(t, st);
		}
	}
}

/* ---- arrays ------------------------------------------------------------------- */

static cv lw_aref(fctx *c, L form, int set)
{
	/* (aref a i) / (svref a i) / set: (%set-svref a i v) or (funcall #'(setf aref) v a i) */
	L a = CDR(form);
	L af, idxf, vf = ABSENT;
	cv arr, idx;
	char *lv;
	if (set == 1) { /* %set-svref a i v */
		af = car(a);
		idxf = car(CDR(a));
		vf = car(CDR(CDR(a)));
	} else if (set == 2) { /* (setf aref) v a i */
		vf = car(a);
		af = car(CDR(a));
		idxf = car(CDR(CDR(a)));
	} else {
		af = car(a);
		idxf = car(CDR(a));
	}
	if (set == 2) {
		cv v;
		a = CDR(a); /* skip the function designator of the FUNCALL */
		vf = car(a);
		af = car(CDR(a));
		idxf = car(CDR(CDR(a)));
		v = lw(c, vf, 1);
		v = materialise(c, v);
		arr = lw(c, af, 1);
		idx = lw(c, idxf, 1);
		if (arr.t->k != LT_ARRAY)
			ctil_error(form, "AREF of %s", lt_str(arr.t));
		need_int(idx, form);
		lv = fmt("(%s)[" PFX "index((int64_t)%s, %ld, %s)]", arr.e, to_dom(idx, 1, form), arr.t->n, where(form));
		if (arr.t->elem->k == LT_STRUCT || arr.t->elem->k == LT_ARRAY)
			ctil_error(form, "struct or array elements cannot be replaced at run time");
		emit(c, "%s = %s;", lv, conv(c, v, arr.t->elem, form));
		return v;
	}
	arr = lw(c, af, 1);
	idx = lw(c, idxf, 1);
	if (arr.t->k != LT_ARRAY)
		ctil_error(form, "AREF of %s", lt_str(arr.t));
	need_int(idx, form);
	{
		char *ie;
		iv k;
		if (const_int(c, idxf, &k) && !iv_negp(k) && iv_fits_u64(k) && iv_lo(k) < (uint64_t)arr.t->n)
			ie = fmt("%llu", (unsigned long long)iv_lo(k));
		else
			ie = fmt(PFX "index(%s, %ld, %s)", to_dom(idx, 1, form), arr.t->n, where(form));
		lv = fmt("(%s)[%s]", arr.e, ie);
	}
	if (!set)
		return place_value(lv, arr.t->elem);
	{
		cv v = lw(c, vf, 1);
		char *t = newtmp(c, "t");
		if (arr.t->elem->k == LT_STRUCT || arr.t->elem->k == LT_ARRAY)
			ctil_error(form, "struct or array elements cannot be replaced at run time");
		emit(c, "%s %s = %s;", lt_ctype(arr.t->elem), t, conv(c, v, arr.t->elem, form));
		emit(c, "%s = %s;", lv, t);
		return CV(t, arr.t->elem);
	}
}

/* ---- variables ------------------------------------------------------------------- */

static var *find_var(fctx *c, L sym)
{
	var *v;
	for (v = c->vars; v; v = v->next)
		if (v->sym == sym)
			return v;
	return NULL;
}

static cv lw_symbol(fctx *c, L sym, L form)
{
	var *v;
	if (sym == T)
		return CV("1", lt_k(LT_BOOL));
	if (sym == NIL)
		return CV("0", lt_k(LT_NIL));
	if (is_keyword(sym))
		ctil_error(sym, "keywords have no runtime representation");
	v = find_var(c, sym);
	if (v)
		return CV(v->c, v->t);
	if ((SYM_FLAGS(sym) & SF_CONST) && (SYM_FLAGS(sym) & SF_BOUND)) {
		L val = SYM_VALUE(sym);
		if (INTP(val)) {
			cv r = int_lit(INT_IV(val));
			if (!r.e)
				ctil_error(form, "constant %s exceeds 64 bits", SYM_NAME(sym));
			return r;
		}
		if (KIND(val) == K_FLT)
			return CV(flt_lit(FLT_V(val), FLT_DBL(val)), lt_k(FLT_DBL(val) ? LT_F64 : LT_F32));
		if (val == T)
			return CV("1", lt_k(LT_BOOL));
		if (val == NIL)
			return CV("0", lt_k(LT_NIL));
		ctil_error(sym, "constant has no runtime representation");
	}
	if (SYM_FLAGS(sym) & SF_SPECIAL) {
		gvar *g = get_gvar(sym, form);
		return place_value(g->cname, g->t);
	}
	ctil_error(sym, "unbound variable at run time");
}

static void decl_types(L decls, L *types)
{
	/* collect (var . typespec) from (declare (type T v...)) and (declare (T v...)) */
	L d, s;
	for (d = decls; CONSP(d); d = CDR(d))
		for (s = CDR(CAR(d)); CONSP(s); s = CDR(s)) {
			L spec = CAR(s), vs, ty;
			if (!CONSP(spec))
				continue;
			if (sym_is(CAR(spec), "TYPE")) {
				ty = car(CDR(spec));
				vs = CDR(CDR(spec));
			} else if (sym_is(CAR(spec), "IGNORE") || sym_is(CAR(spec), "IGNORABLE") ||
				   sym_is(CAR(spec), "OPTIMIZE") || sym_is(CAR(spec), "INLINE") ||
				   sym_is(CAR(spec), "NOTINLINE") || sym_is(CAR(spec), "DYNAMIC-EXTENT") ||
				   sym_is(CAR(spec), "FTYPE") || sym_is(CAR(spec), "SPECIAL") ||
				   sym_is(CAR(spec), "INDEPENDENT")) {
				continue;
			} else {
				ty = CAR(spec);
				vs = CDR(spec);
			}
			for (; CONSP(vs); vs = CDR(vs))
				*types = cons(cons(CAR(vs), ty), *types);
		}
}

static L decl_type_of(L types, L sym)
{
	for (; CONSP(types); types = CDR(types))
		if (CAR(CAR(types)) == sym)
			return CDR(CAR(types));
	return ABSENT;
}

static var *bind_local(fctx *c, L sym, lt *t, int declared, L key)
{
	var *v = ctil_alloc(sizeof *v);
	if (SYM_FLAGS(sym) & SF_SPECIAL)
		ctil_error(sym, "binding the special variable %s at run time is not supported", SYM_NAME(sym));
	v->sym = sym;
	v->c = fmt("%s_%d", mangle_var("v_", sym), ++c->tmp);
	v->t = t;
	v->declared = declared;
	v->key = key;
	v->next = c->vars;
	c->vars = v;
	return v;
}

/* ---- control forms ---------------------------------------------------------------- */

/* ---- weak waits (src/core/wait.lisp) -----------------------------------------------
 *
 * In a body, the first (wait-for (W) usec) of a weak wait starts at the head
 * of the body: the read of W's clock moves there, so the wait overlaps the
 * work before it, when that work reads no clock, waits for nothing and calls
 * no host function but those LOCK-FREE-HOSTS lists (W's clock excepted). The
 * walk goes into the functions the forms call, every branch taken; the body
 * becomes (let ((#:start (CLOCK))) f1 ... (wait-until (W) (+ #:start usec)) ...).
 * A strong wait, and a weak one after work that fails the walk, lower as
 * written. */

static int core_sym(L s, const char *name);
static int kw_is(L x, const char *name);
static L host_entry(L sym);
static L core_value(const char *name);
static int hoist_walk(L clock, L form, L fenv, L seen, int depth);

static int hoist_walk_list(L clock, L forms, L fenv, L seen, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!hoist_walk(clock, CAR(forms), fenv, seen, depth))
			return 0;
	return 1;
}

static int hoist_walk(L clock, L form, L fenv, L seen, int depth)
{
	L op, a, m, f;
	const char *n;
	int found;
	if (!CONSP(form))
		return 1;
	if (depth > 2000)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return hoist_walk_list(clock, form, fenv, seen, depth + 1);
	n = SYM_NAME(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || !strcmp(n, "GO"))
		return 1;
	if (core_sym(op, "WAIT-FOR") || core_sym(op, "WAIT-UNTIL"))
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (!strcmp(n, "LET") || !strcmp(n, "LET*")) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)) && !hoist_walk(clock, car(CDR(CAR(b))), fenv, seen, depth + 1))
					return 0;
			return hoist_walk_list(clock, cdr(a), fenv, seen, depth + 1);
		}
		if (!strcmp(n, "MACROLET"))
			return hoist_walk_list(clock, cdr(a), fenv_add_macrolet(car(a), fenv), seen, depth + 1);
		if (!strcmp(n, "BLOCK") || !strcmp(n, "RETURN-FROM") || !strcmp(n, "THE") || !strcmp(n, "EVAL-WHEN"))
			return hoist_walk_list(clock, cdr(a), fenv, seen, depth + 1);
		return hoist_walk_list(clock, a, fenv, seen, depth + 1);
	}
	m = mexpand(form, fenv);
	if (m != form)
		return hoist_walk(clock, m, fenv, seen, depth + 1);
	if (op == clock)
		return 0;
	if (host_entry(op) != ABSENT) {
		for (f = core_value("*CTIL-LOCK-FREE-HOSTS*"); CONSP(f); f = CDR(f))
			if (CAR(f) == op)
				break;
		if (!CONSP(f))
			return 0;
	} else if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		hash_get(seen, op, &found);
		if (!found) {
			L fn = SYM_FN(op);
			hash_put(seen, op, T);
			if (!hoist_walk_list(clock, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), seen, depth + 1))
				return 0;
		}
	}
	return hoist_walk_list(clock, a, fenv, seen, depth + 1);
}

static L hoist_seen = ABSENT; /* the functions one hoist's walk went into: a hash table */

/* BODY with the start of its first weak WAIT-FOR at its head, or BODY */
static L weak_wait_hoist(fctx *c, L body)
{
	L memo, p, before = NIL, wf = ABSENT, weakp, findw, clock, start, rest, out;
	int k;
	if (!CONSP(body) || !CONSP(CDR(body)))
		return body;
	if ((memo = memo_get(body, 8)) != ABSENT)
		return memo;
	weakp = sym_in("CORE", "WAIT-WEAK-P");
	findw = sym_in("CORE", "FIND-WAIT");
	out = body;
	for (p = body, k = 0; weakp != ABSENT && findw != ABSENT && CONSP(p); p = CDR(p), k++) {
		L f = CAR(p);
		if (CONSP(f) && core_sym(CAR(f), "WAIT-FOR") && CONSP(CDR(f)) && CONSP(car(CDR(f)))) {
			L name = car(car(CDR(f)));
			if (k > 0 &&
			    eval(list3(weakp, list2(S_QUOTE, name), list2(S_QUOTE, f)), NIL, NIL) != NIL)
				wf = p;
			break;
		}
	}
	if (wf != ABSENT) {
		L f = CAR(wf), name = car(car(CDR(f)));
		L entry = eval(list3(findw, list2(S_QUOTE, name), list2(S_QUOTE, f)), NIL, NIL);
		clock = ABSENT;
		for (p = CDR(entry); CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p)))
			if (kw_is(CAR(p), "CLOCK"))
				clock = CAR(CDR(p));
		if (hoist_seen == ABSENT)
			gc_root(&hoist_seen);
		hoist_seen = mk_hash(0);
		for (p = body; p != wf; p = CDR(p))
			if (!hoist_walk(clock, CAR(p), c->fenv, hoist_seen, 0))
				break;
		if (p == wf && clock != ABSENT) {
			start = make_symbol("START");
			for (p = body; p != wf; p = CDR(p))
				before = cons(CAR(p), before);
			rest = cons(list3(sym_in("CORE", "WAIT-UNTIL"), car(CDR(f)),
					  list3(sym_in("COMMON-LISP", "+"), start, car(CDR(CDR(f))))),
				    CDR(wf));
			for (; CONSP(before); before = CDR(before))
				rest = cons(CAR(before), rest);
			out = list1(cons(sym_in("COMMON-LISP", "LET"),
					 cons(list1(list2(start, list1(clock))), rest)));
		}
	}
	memo_put(body, 8, out);
	return out;
}

/* lower body forms; the last one's value if want */
static cv lw_progn(fctx *c, L body, int want)
{
	cv r = CV("0", lt_k(LT_NIL));
	body = weak_wait_hoist(c, body);
	if (body == NIL)
		return want ? r : CV(NULL, lt_k(LT_NONE));
	for (; CONSP(body); body = CDR(body)) {
		int last = CDR(body) == NIL;
		r = lw(c, CAR(body), last ? want : 0);
	}
	return r;
}

/* a declared type, or (%below n) (a counter that never exceeds the integer
 * variable n, see dotimes in the prelude): n's width, unsigned */
static lt *below_type(fctx *c, L dt, L form)
{
	if (CONSP(dt) && sym_is(CAR(dt), "%BELOW")) {
		var *v = find_var(c, car(CDR(dt)));
		iv k;
		if (v && v->has_const && !iv_negp(v->cval))
			return lt_int(0, iv_length(v->cval) ? iv_length(v->cval) : 1);
		if (v && v->t->k == LT_INT)
			return lt_int(0, v->t->sgn ? (v->t->bits > 1 ? v->t->bits - 1 : 1) : v->t->bits);
		if (const_int(c, car(CDR(dt)), &k) && !iv_negp(k))
			return lt_int(0, iv_length(k) ? iv_length(k) : 1);
		/* unknown: as wide as a counter can usefully be (inferring it from its
		   initial 0 would make it one bit) */
		return lt_int(0, 64);
	}
	return lt_parse(dt, form);
}

/* a variable bound to a constant, never assigned (optimistic: an assignment
 * found later marks it and the function is lowered again) */
static void note_const(fctx *c, var *v, L init, L key)
{
	iv k;
	tstore *e;
	if (!is_int(CV(NULL, v->t)) || !const_int(c, init, &k))
		return;
	e = store_entry(c, key, v->sym);
	if (!e) {
		store_join(c, key, v->sym, v->t);
		e = store_entry(c, key, v->sym);
	}
	if (e && !e->assigned) {
		v->has_const = 1;
		v->cval = k;
	}
}

/* emit "<type> res;" + captured statements + "res = value;" for a value that
 * must escape a C scope */
static cv lw_let(fctx *c, L form, int seq)
{
	L bindings = car(CDR(form)), decls = NIL, types = NIL, body, b;
	var *saved = c->vars;
	sbuf inner = {0, 0, 0}, *save_out = c->out;
	cv r;
	int want = 1;
	body = parse_body(CDR(CDR(form)), &decls, NULL);
	decl_types(decls, &types);
	c->out = &inner;
	c->ind++;
	{
		/* parallel let: evaluate all inits before binding */
		int n = list_length(bindings), i;
		cv *vals = ctil_alloc(sizeof(cv) * (size_t)(n ? n : 1));
		L *syms = ctil_alloc(sizeof(L) * (size_t)(n ? n : 1));
		L *inits = ctil_alloc(sizeof(L) * (size_t)(n ? n : 1));
		for (i = 0, b = bindings; CONSP(b); b = CDR(b), i++) {
			L x = CAR(b);
			L init = CONSP(x) ? car(CDR(x)) : NIL;
			syms[i] = CONSP(x) ? CAR(x) : x;
			inits[i] = init;
			vals[i] = lw(c, init, 1);
			if (!seq && n > 1)
				vals[i] = materialise(c, vals[i]);
			if (seq) {
				L dt = decl_type_of(types, syms[i]);
				lt *t = dt != ABSENT ? below_type(c, dt, form) : NULL;
				var *v;
				if (!t) {
					lt *st = store_get(c, form, syms[i]);
					t = lt_clamp(vals[i].t);
					if (st)
						t = lt_join(st, t);
					if (!st || !lt_same(st, t))
						store_join(c, form, syms[i], t);
					t = lt_clamp(t);
				}
				if (t->k == LT_BOT && c->changed)
					t = lt_int(0, 1); /* a recursive call's result, not known yet: the next pass has it */
				if (t->k == LT_NONE || t->k == LT_BOT)
					ctil_error(form, "cannot infer a runtime type for %s", SYM_NAME(syms[i]));
				v = bind_local(c, syms[i], t, dt != ABSENT, form);
				if (t->k == LT_NIL)
					t = lt_k(LT_BOOL), v->t = t;
				note_const(c, v, CONSP(CAR(b)) ? car(CDR(CAR(b))) : NIL, form);
				emit(c, "%s %s = %s;", lt_ctype(t), v->c, conv(c, vals[i], t, form));
			}
		}
		if (!seq)
			for (i = 0; i < n; i++) {
				L dt = decl_type_of(types, syms[i]);
				lt *t = dt != ABSENT ? below_type(c, dt, form) : NULL;
				var *v;
				if (!t) {
					lt *st = store_get(c, form, syms[i]);
					t = lt_clamp(vals[i].t);
					if (st)
						t = lt_join(st, t);
					if (!st || !lt_same(st, t))
						store_join(c, form, syms[i], t);
					t = lt_clamp(t);
				}
				if (t->k == LT_NIL)
					t = lt_k(LT_BOOL);
				if (t->k == LT_BOT && c->changed)
					t = lt_int(0, 1); /* a recursive call's result, not known yet: the next pass has it */
				if (t->k == LT_NONE || t->k == LT_BOT)
					ctil_error(form, "cannot infer a runtime type for %s", SYM_NAME(syms[i]));
				v = bind_local(c, syms[i], t, dt != ABSENT, form);
				note_const(c, v, inits[i], form);
				emit(c, "%s %s = %s;", lt_ctype(t), v->c, conv(c, vals[i], t, form));
			}
	}
	r = lw_progn(c, body, want);
	c->ind--;
	c->out = save_out;
	c->vars = saved;
	if (r.e && r.t->k != LT_NONE && r.t->k != LT_BOT) {
		lt *rt = lt_clamp(r.t);
		char *res = newtmp(c, "r");
		emit(c, "%s %s;", lt_ctype(rt), res);
		emit(c, "{");
		sb_add(c->out, inner.p ? inner.p : "");
		emit(c, "\t%s = %s;", res, conv(c, r, rt, form));
		emit(c, "}");
		free(inner.p);
		return CV(res, rt);
	}
	emit(c, "{");
	sb_add(c->out, inner.p ? inner.p : "");
	emit(c, "}");
	free(inner.p);
	return CV(NULL, r.t ? r.t : lt_k(LT_NONE));
}

static cv lw_setq(fctx *c, L form)
{
	L p;
	cv r = CV("0", lt_k(LT_NIL));
	for (p = CDR(form); CONSP(p); p = CDR(CDR(p))) {
		L sym = CAR(p);
		cv v = lw(c, car(CDR(p)), 1);
		var *lv = find_var(c, sym);
		if (lv) {
			if (lv->key != ABSENT) {
				tstore *e = store_entry(c, lv->key, sym);
				if (e && !e->assigned) {
					e->assigned = 1;
					if (lv->has_const)
						c->changed = 1;
				}
				lv->has_const = 0;
			}
			if (!lv->declared && lv->key != ABSENT) {
				lt *j = lt_clamp(lt_join(lv->t, lt_clamp(v.t)));
				if (!lt_same(j, lv->t))
					store_join(c, lv->key, sym, j);
			}
			emit(c, "%s = %s;", lv->c, conv(c, v, lv->t, form));
			r = CV(lv->c, lv->t);
		} else if (SYMBOLP(sym) && (SYM_FLAGS(sym) & SF_SPECIAL) && !(SYM_FLAGS(sym) & SF_CONST)) {
			gvar *g = get_gvar(sym, form);
			if (g->t->k == LT_STRUCT || g->t->k == LT_ARRAY)
				ctil_error(form, "a struct or array global cannot be replaced at run time");
			emit(c, "%s = %s;", g->cname, conv(c, v, g->t, form));
			r = CV(g->cname, g->t);
		} else
			ctil_error(form, "SETQ of %s at run time", SYMBOLP(sym) ? SYM_NAME(sym) : "?");
	}
	return r;
}

static int test_kind(cv t)
{
	/* 1 always true, 0 always false, -1 depends */
	if (t.t->k == LT_NIL)
		return 0;
	if (t.t->k == LT_BOOL)
		return t.e && !strcmp(t.e, "1") ? 1 : t.e && !strcmp(t.e, "0") ? 0 : -1;
	return 1; /* any non-nil value is true */
}

/* the deepest nesting of brackets in the C expression E */
static int paren_depth(const char *e)
{
	int d = 0, most = 0;
	for (; e && *e; e++) {
		if (*e == '(' || *e == '[') {
			if (++d > most)
				most = d;
		} else if (*e == ')' || *e == ']')
			d--;
	}
	return most;
}

/* A chain of IFs as values (a decoder's tree) nests one ?: per IF; past
 * CTIL_IF_DEPTH brackets a C compiler refuses it (clang: 256), and so with
 * blocks: an IF whose statements are nested past CTIL_IF_DEPTH / 2 blocks.
 * Such an IF, and each IF around it, is lowered as statements without
 * nesting: the then-branch jumps past the else-branch (labels ctil_flat_N). */
#define CTIL_IF_DEPTH 200
#define CTIL_FLAT_MARK "ctil_flat_"

static cv lw_if(fctx *c, L form, int want)
{
	L thenf = car(CDR(CDR(form))), elsef = car(CDR(CDR(CDR(form))));
	int kb = const_bool(c, car(CDR(form)));
	cv test;
	if (kb >= 0) /* a test known at compile time: only the live branch */
		return lw(c, kb ? thenf : elsef, want);
	test = lw(c, car(CDR(form)), 1);
	sbuf ba = {0, 0, 0}, bb = {0, 0, 0}, *save = c->out;
	cv a, b;
	int k = test_kind(test);
	if (k >= 0) {
		/* the test is constant; it was evaluated for its effects */
		return lw(c, k ? thenf : elsef, want);
	}
	c->out = &ba;
	c->ind++;
	a = lw(c, thenf, want);
	c->ind--;
	c->out = &bb;
	c->ind++;
	b = lw(c, elsef, want);
	c->ind--;
	c->out = save;
	if (!want) {
		if ((bb.n && strstr(bb.p, CTIL_FLAT_MARK)) || c->ind > CTIL_IF_DEPTH / 2) {
			/* statements nested past CTIL_IF_DEPTH / 2 blocks (a decoder's
			   tree of statements): flat, as below */
			char *done = newtmp(c, CTIL_FLAT_MARK);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			emit(c, "\tgoto %s;", done);
			emit(c, "}");
			if (bb.n)
				sb_add(c->out, bb.p);
			emit(c, "%s:;", done);
			free(ba.p);
			free(bb.p);
			return CV(NULL, lt_k(LT_NONE));
		}
		emit(c, "if (%s) {", cond_text(test.e));
		if (ba.n)
			sb_add(c->out, ba.p);
		if (bb.n) {
			emit(c, "} else {");
			sb_add(c->out, bb.p);
		}
		emit(c, "}");
		free(ba.p);
		free(bb.p);
		return CV(NULL, lt_k(LT_NONE));
	}
	{
		lt *rt = lt_clamp(lt_join(a.t, b.t));
		if (a.t->k == LT_BOT && b.t->k == LT_BOT) {
			/* neither branch ends (a RETURN in one, a RETURN-FROM the function in the other): the IF gives
			   no value either, and no variable of C type void holds one (tests/lower/ifbot.lisp) */
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return CV("0", lt_k(LT_BOT));
		}
		if (rt->k == LT_NONE || !a.e || !b.e || a.t->k == LT_NONE || b.t->k == LT_NONE) {
			/* no usable value: still lower both branches, and a branch's
			   value that is dropped is still evaluated if it may have effects
			   (a host call's result, say, beside NIL) */
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			if (a.e && a.t->k != LT_NONE && a.t->k != LT_BOT && !pure_form(c, thenf, 0)) {
				c->ind++;
				emit(c, "(void)(%s);", a.e);
				c->ind--;
			}
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			if (b.e && b.t->k != LT_NONE && b.t->k != LT_BOT && !pure_form(c, elsef, 0)) {
				c->ind++;
				emit(c, "(void)(%s);", b.e);
				c->ind--;
			}
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return CV(NULL, lt_k(LT_NONE));
		}
		if (rt->k == LT_NIL)
			rt = lt_k(LT_BOOL);
		if (ba.n == 0 && bb.n == 0 && a.t->k != LT_BOT && b.t->k != LT_BOT) {
			/* A bit test can have unsigned C type even though a Lisp boolean is stored as int. */
			const char *pattern = rt->k == LT_BOOL ? "(%s ? (int)(%s) : (int)(%s))" : "(%s ? %s : %s)";
			char *t = fmt(pattern, test.e, conv(c, a, rt, form), conv(c, b, rt, form));
			if (paren_depth(t) <= CTIL_IF_DEPTH)
				return CV(t, rt);
		}
		if ((bb.n && strstr(bb.p, CTIL_FLAT_MARK)) || paren_depth(a.e) > CTIL_IF_DEPTH / 2 ||
		    paren_depth(b.e) > CTIL_IF_DEPTH / 2 || c->ind > CTIL_IF_DEPTH / 2) {
			char *res = newtmp(c, "r"), *done = newtmp(c, CTIL_FLAT_MARK);
			emit(c, "%s %s;", lt_ctype(rt), res);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			if (a.t->k != LT_BOT)
				emit(c, "\t%s = %s;", res, conv(c, a, rt, form));
			emit(c, "\tgoto %s;", done);
			emit(c, "}");
			if (bb.n) {
				/* the else-branch's statements one level up: no nesting */
				sb_add(c->out, bb.p);
			}
			if (b.t->k != LT_BOT)
				emit(c, "%s = %s;", res, conv(c, b, rt, form));
			emit(c, "%s:;", done);
			free(ba.p);
			free(bb.p);
			return CV(res, rt);
		}
		{
			char *res = newtmp(c, "r");
			emit(c, "%s %s;", lt_ctype(rt), res);
			emit(c, "if (%s) {", cond_text(test.e));
			if (ba.n)
				sb_add(c->out, ba.p);
			if (a.t->k != LT_BOT)
				emit(c, "\t%s = %s;", res, conv(c, a, rt, form));
			emit(c, "} else {");
			if (bb.n)
				sb_add(c->out, bb.p);
			if (b.t->k != LT_BOT)
				emit(c, "\t%s = %s;", res, conv(c, b, rt, form));
			emit(c, "}");
			free(ba.p);
			free(bb.p);
			return CV(res, rt);
		}
	}
}

/* (case key (keys body...) ... [(otherwise body...)]) with integer keys as a
 * C switch: CL's first matching clause wins, so a key seen before is
 * dropped; keys the key's type cannot hold are unreachable */
static int case_lowerable(L form)
{
	L cl;
	for (cl = CDR(CDR(form)); CONSP(cl); cl = CDR(cl)) {
		L keys = car(CAR(cl));
		if (sym_is(keys, "OTHERWISE") || keys == T) {
			if (CDR(cl) != NIL)
				return 0;
			continue;
		}
		if (INTP(keys))
			continue;
		if (!LISTP(keys))
			return 0;
		for (; CONSP(keys); keys = CDR(keys))
			if (!INTP(CAR(keys)))
				return 0;
	}
	return 1;
}

static int key_fits(cv k, iv v)
{
	if (!k.t->sgn)
		return !iv_negp(v) && iv_fits_u64(v) && iv_length(v) <= k.t->bits;
	return iv_fits_i64(v) && iv_length(v) + 1 <= k.t->bits;
}

static cv lw_case(fctx *c, L form, int want)
{
	cv key = need_int(lw(c, car(CDR(form)), 1), form);
	L cl, seen = NIL;
	if (is_wide(key))
		ctil_error(form, "CASE on a 128-bit key");
	int n = 0, i, has_default = 0;
	sbuf *save = c->out;
	sbuf *bufs;
	cv *vals;
	char **labels;
	lt *rt = NULL;
	char *res = NULL;
	for (cl = CDR(CDR(form)); CONSP(cl); cl = CDR(cl))
		n++;
	bufs = ctil_alloc(sizeof(sbuf) * (size_t)(n + 1));
	vals = ctil_alloc(sizeof(cv) * (size_t)(n + 1));
	labels = ctil_alloc(sizeof(char *) * (size_t)(n + 1));
	memset(bufs, 0, sizeof(sbuf) * (size_t)(n + 1));
	key = materialise(c, key);
	for (i = 0, cl = CDR(CDR(form)); CONSP(cl); cl = CDR(cl), i++) {
		L keys = car(CAR(cl)), k;
		sbuf lb = {0, 0, 0};
		int any = 0;
		if (sym_is(keys, "OTHERWISE") || keys == T) {
			sb_add(&lb, "default:");
			has_default = 1;
			any = 1;
		} else {
			if (INTP(keys))
				keys = list1(keys);
			for (k = keys; CONSP(k); k = CDR(k)) {
				L s2;
				int dup = 0;
				for (s2 = seen; CONSP(s2); s2 = CDR(s2))
					if (iv_eq(INT_IV(CAR(s2)), INT_IV(CAR(k))))
						dup = 1;
				if (dup || !key_fits(key, INT_IV(CAR(k))))
					continue;
				seen = cons(CAR(k), seen);
				sb_printf(&lb, "%scase %s:", any ? " " : "", int_lit(INT_IV(CAR(k))).e);
				any = 1;
			}
		}
		labels[i] = any ? sb_take(&lb) : NULL;
		c->out = &bufs[i];
		c->ind += 2;
		vals[i] = lw_progn(c, CDR(CAR(cl)), want);
		c->ind -= 2;
		c->out = save;
		if (labels[i] && want && vals[i].t && vals[i].t->k != LT_BOT)
			rt = rt ? lt_join(rt, vals[i].t) : vals[i].t;
	}
	if (want && !has_default)
		rt = rt ? lt_join(rt, lt_k(LT_NIL)) : lt_k(LT_NIL);
	if (want && rt)
		rt = lt_clamp(rt);
	if (want && rt && (rt->k == LT_NONE || rt->k == LT_BOT))
		rt = NULL;
	if (want && rt && rt->k == LT_NIL)
		rt = lt_k(LT_BOOL);
	for (i = 0; want && rt && i < n; i++)
		if (labels[i] && vals[i].t && vals[i].t->k != LT_BOT && (!vals[i].e || vals[i].t->k == LT_NONE))
			rt = NULL; /* a clause without a usable value */
	if (want && rt) {
		res = newtmp(c, "r");
		emit(c, "%s %s;", lt_ctype(rt), res);
	}
	emit(c, "switch ((%s)(%s)) {", dom(key.t->sgn), key.e);
	for (i = 0; i < n; i++) {
		if (!labels[i])
			continue;
		emit(c, "%s {", labels[i]);
		sb_add(c->out, bufs[i].p ? bufs[i].p : "");
		if (res && vals[i].t && vals[i].t->k != LT_BOT)
			emit(c, "\t\t%s = %s;", res, conv(c, vals[i], rt, form));
		emit(c, "\t\tbreak;");
		emit(c, "\t}");
	}
	if (!has_default) {
		emit(c, "default:");
		if (res)
			emit(c, "\t%s = 0;", res);
		emit(c, "\tbreak;");
	}
	emit(c, "}");
	for (i = 0; i < n; i++)
		free(bufs[i].p);
	if (res)
		return CV(res, rt);
	return CV(NULL, lt_k(LT_NONE));
}

static cv lw_block(fctx *c, L form, int want)
{
	blk bl;
	cv r;
	lt *st;
	sbuf inner = {0, 0, 0}, *save = c->out;
	bl.name = car(CDR(form));
	bl.label = newtmp(c, "B");
	bl.res = newtmp(c, "b");
	bl.key = form;
	bl.want = want;
	bl.next = c->blks;
	c->blks = &bl;
	c->out = &inner;
	r = lw_progn(c, CDR(CDR(form)), want);
	c->out = save;
	c->blks = bl.next;
	if (!want) {
		sb_add(c->out, inner.p ? inner.p : "");
		emit(c, "%s:;", bl.label);
		free(inner.p);
		return CV(NULL, lt_k(LT_NONE));
	}
	if (r.e && r.t->k != LT_NONE)
		store_join(c, form, NIL, lt_clamp(r.t->k == LT_NIL ? lt_k(LT_NIL) : r.t));
	else if (r.t && r.t->k != LT_BOT)
		store_join(c, form, NIL, lt_k(LT_NONE));
	st = store_get(c, form, NIL);
	if (!st || st->k == LT_NONE || st->k == LT_BOT || st->k == LT_NIL) {
		sb_add(c->out, inner.p ? inner.p : "");
		emit(c, "%s:;", bl.label);
		free(inner.p);
		if (st && st->k == LT_NIL)
			return CV("0", st);
		return CV(NULL, st ? st : lt_k(LT_BOT));
	}
	emit(c, "%s %s;", lt_ctype(st), bl.res);
	sb_add(c->out, inner.p ? inner.p : "");
	if (r.e && r.t->k != LT_BOT)
		emit(c, "%s = %s;", bl.res, conv(c, r, st, form));
	emit(c, "%s:;", bl.label);
	free(inner.p);
	return CV(bl.res, st);
}

static cv lw_return_from(fctx *c, L form)
{
	L name = car(CDR(form));
	blk *b;
	for (b = c->blks; b; b = b->next)
		if (b->name == name)
			break;
	if (!b)
		ctil_error(form, "RETURN-FROM %s outside its block (at run time, blocks are lexical in one function)",
			  SYMBOLP(name) ? SYM_NAME(name) : "?");
	{
		cv v = lw(c, car(CDR(CDR(form))), b->want);
		if (b->want) {
			lt *st;
			if (v.e && v.t->k != LT_NONE)
				store_join(c, b->key, NIL, lt_clamp(v.t));
			else
				store_join(c, b->key, NIL, lt_k(LT_NONE));
			st = store_get(c, b->key, NIL);
			if (st && st->k != LT_NONE && st->k != LT_BOT && st->k != LT_NIL && v.e && v.t->k != LT_BOT)
				emit(c, "%s = %s;", b->res, conv(c, v, st, form));
		}
		emit(c, "goto %s;", b->label);
	}
	return CV("0", lt_k(LT_BOT));
}

static cv lw_tagbody(fctx *c, L form)
{
	tag *saved = c->tags;
	L p;
	int last_bot = 0; /* the last form never returns (go, return-from) */
	for (p = CDR(form); CONSP(p); p = CDR(p))
		if (!CONSP(CAR(p))) {
			tag *t = ctil_alloc(sizeof *t);
			t->name = CAR(p);
			t->label = newtmp(c, "T");
			t->next = c->tags;
			c->tags = t;
		}
	emit(c, "{");
	c->ind++;
	for (p = CDR(form); CONSP(p); p = CDR(p)) {
		if (CONSP(CAR(p))) {
			cv r = lw(c, CAR(p), 0);
			last_bot = r.t && r.t->k == LT_BOT;
		} else {
			last_bot = 0;
			tag *t;
			for (t = c->tags; t; t = t->next)
				if (eql(t->name, CAR(p)))
					break;
			c->ind--;
			emit(c, "%s:;", t->label);
			c->ind++;
		}
	}
	c->ind--;
	emit(c, "}");
	c->tags = saved;
	if (last_bot)
		return CV("0", lt_k(LT_BOT)); /* control never leaves through the end */
	return CV("0", lt_k(LT_NIL));
}

static cv lw_go(fctx *c, L form)
{
	tag *t;
	for (t = c->tags; t; t = t->next)
		if (eql(t->name, car(CDR(form))))
			break;
	if (!t)
		ctil_error(form, "GO to an unknown tag");
	emit(c, "goto %s;", t->label);
	return CV("0", lt_k(LT_BOT));
}

/* ---- calls ------------------------------------------------------------------------ */

static L host_entry(L sym)
{
	L hosts = sym_in("CORE", "*CTIL-HOSTS*"), h;
	if (hosts == ABSENT)
		hosts = sym_in("COMMON-LISP-USER", "*CTIL-HOSTS*");
	if (hosts == ABSENT || !(SYM_FLAGS(hosts) & SF_BOUND))
		return ABSENT;
	for (h = SYM_VALUE(hosts); CONSP(h); h = CDR(h))
		if (car(CAR(h)) == sym)
			return CAR(h);
	return ABSENT;
}

static cv lw_host_call(fctx *c, L h, L form)
{
	L params = car(CDR(h)), rt = car(CDR(CDR(h))), p;
	int n, i;
	cv *v = lw_args(c, CDR(form), &n);
	sbuf b = {0, 0, 0};
	if (n != list_length(params))
		ctil_error(form, "host function %s takes %d arguments", SYM_NAME(CAR(h)), list_length(params));
	{
		const char *hn = SYM_NAME(CAR(h));
		if (!strncmp(hn, "HOST-", 5))
			sb_printf(&b, "%s(", mangle(PFX "host_", make_symbol(hn + 5)));
		else
			sb_printf(&b, "%s(", mangle(PFX "host_", CAR(h)));
	}
	for (i = 0, p = params; i < n; i++, p = CDR(p)) {
		lt *t = lt_parse(car(CDR(CAR(p))), form);
		if (i)
			sb_add(&b, ", ");
		if (!t)
			ctil_error(form, "host parameter without a type");
		sb_add(&b, conv(c, v[i], t, form));
	}
	sb_add(&b, ")");
	if (rt == NIL) {
		emit(c, "%s;", sb_take(&b));
		return CV(NULL, lt_k(LT_NONE));
	}
	return CV(sb_take(&b), lt_parse(rt, form));
}

/* ---- calls once for each page (DEFINE-PAGED, docs/ctil.md "Calls once for each page") ----------------
 * (define-paged FN ARG BITS) declares that FN keeps the low BITS bits of its argument ARG in its result,
 * that the other bits depend only on that argument's page (its other bits), on FN's other arguments and on
 * memory, and that a call may be skipped when the same call of the page was made and no memory changed
 * since. Inside a DOTIMES that stores nothing (pg_walk), FN's calls are then computed once for each page:
 * the loop opens FN's scope (%PAGED-SCOPE), and each call looks in a table of its spec first (lw_call). The
 * scope and the tables are each thread's own (__thread): a thread that stores is not in another's scope. */

static L pg_seen = ABSENT; /* paged functions whose scope variables are declared */

static int pg_info(L fsym, int *arg, int *bits)
{
	L pl, v;
	if (!SYMBOLP(fsym))
		return 0;
	for (pl = SYM_PLIST(fsym); CONSP(pl) && CONSP(CDR(pl)); pl = CDR(CDR(pl)))
		if (kw_is(CAR(pl), "CTIL-PAGED")) {
			v = CAR(CDR(pl));
			if (!CONSP(v) || !INTP(CAR(v)) || !CONSP(CDR(v)) || !INTP(CAR(CDR(v))) ||
			    !iv_fits_i64(INT_IV(CAR(v))) || !iv_fits_i64(INT_IV(CAR(CDR(v)))))
				return 0;
			*arg = (int)iv_to_i64(INT_IV(CAR(v)));
			*bits = (int)iv_to_i64(INT_IV(CAR(CDR(v))));
			return *arg >= 0 && *bits > 0 && *bits < 64;
		}
	return 0;
}

/* FSYM's scope: open (pgo_) while a loop that stores nothing runs, and its generation (pgg_) */
static void pg_declare(L fsym)
{
	int found;
	if (pg_seen == ABSENT) {
		pg_seen = mk_hash(0);
		gc_root(&pg_seen);
	}
	hash_get(pg_seen, fsym, &found);
	if (found)
		return;
	hash_put(pg_seen, fsym, T);
	sb_printf(&structs_out, "static __thread int %s __attribute__((unused));\nstatic __thread uint64_t %s __attribute__((unused));\n\n",
		  mangle("pgo_", fsym), mangle("pgg_", fsym));
}

static cv lw_call(fctx *c, L fsym, L argforms, L form)
{
	L fn;
	L params, p;
	int n, i, np = 0;
	cv *v;
	lt **plt;
	spec *s;
	L decls = NIL, types = NIL;
	if (!(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		ctil_error(form, "%s has no runtime definition", SYM_NAME(fsym));
	fn = SYM_FN(fsym);
	if (FN_ENV(fn) != NIL)
		ctil_error(form, "%s is a closure; closures have no runtime representation", SYM_NAME(fsym));
	params = FN_PARAMS(fn);
	/* &optional / &key are resolved here: rebuild the call with all arguments */
	{
		int has_opt = 0;
		for (p = params; CONSP(p); p = CDR(p))
			if (CAR(p) == S_OPTIONAL || CAR(p) == S_KEY || CAR(p) == S_REST || CAR(p) == S_AUX)
				has_opt = 1;
		if (has_opt && memo_get(form, 1) != ABSENT)
			return lw(c, memo_get(form, 1), 1);
		if (has_opt) {
			/* (let* ((g1 a1)...) (let* ((p1 g1) ... (pk default)) (f p1..pk))) */
			L outer = NIL, inner = NIL, callargs = NIL, a = argforms;
			int state = 0; /* 0 req 1 opt 2 key */
			L supplied_keys = NIL;
			for (p = params; CONSP(p); p = CDR(p)) {
				L x = CAR(p), var, init = NIL;
				if (x == S_OPTIONAL) {
					state = 1;
					continue;
				}
				if (x == S_KEY) {
					state = 2;
					supplied_keys = a;
					continue;
				}
				if (x == S_REST || x == S_AUX || x == S_ALLOW_OTHER_KEYS)
					ctil_error(form, "&rest/&aux parameters are not supported at run time (%s)",
						  SYM_NAME(fsym));
				var = CONSP(x) ? CAR(x) : x;
				if (CONSP(var))
					var = car(CDR(var));
				if (CONSP(x))
					init = car(CDR(x));
				if (state == 0) {
					L g = make_symbol("A");
					if (!CONSP(a))
						ctil_error(form, "too few arguments to %s", SYM_NAME(fsym));
					outer = cons(list2(g, CAR(a)), outer);
					inner = cons(list2(var, g), inner);
					a = CDR(a);
				} else if (state == 1) {
					if (CONSP(a)) {
						L g = make_symbol("A");
						outer = cons(list2(g, CAR(a)), outer);
						inner = cons(list2(var, g), inner);
						a = CDR(a);
					} else
						inner = cons(list2(var, init), inner);
				} else {
					L kw = CONSP(x) && CONSP(CAR(x)) ? CAR(CAR(x)) : ABSENT, q, found = ABSENT;
					if (kw == ABSENT) {
						char buf[512];
						snprintf(buf, sizeof buf, ":%s", SYM_NAME(var));
						kw = intern(buf);
					}
					for (q = supplied_keys; CONSP(q) && CONSP(CDR(q)); q = CDR(CDR(q)))
						if (CAR(q) == kw) {
							found = CAR(CDR(q));
							break;
						}
					if (found != ABSENT) {
						L g = make_symbol("A");
						outer = cons(list2(g, found), outer);
						inner = cons(list2(var, g), inner);
					} else
						inner = cons(list2(var, init), inner);
				}
				callargs = cons(var, callargs);
			}
			if (state != 2 && a != NIL)
				ctil_error(form, "too many arguments to %s", SYM_NAME(fsym));
			{
				L call = cons(intern("%CALL-REQUIRED"), cons(fsym, nreverse(callargs)));
				L f2 = list3(intern("LET*"), nreverse(outer),
					     list3(intern("LET*"), nreverse(inner), call));
				OBJ_FILE(f2) = OBJ_FILE(form);
				OBJ_LINE(f2) = OBJ_LINE(form);
				memo_put(form, 1, f2);
				return lw(c, f2, 1);
			}
		}
	}
	v = lw_args(c, argforms, &n);
	np = list_length(params);
	if (np != n)
		ctil_error(form, "%s takes %d arguments, got %d", SYM_NAME(fsym), np, n);
	parse_body(FN_BODY(fn), &decls, NULL);
	decl_types(decls, &types);
	plt = ctil_alloc(sizeof(lt *) * (size_t)(n ? n : 1));
	{
		/* constant arguments specialise the callee (partial evaluation),
		 * up to CONST_SPECS specialisations per function; a parameter the
		 * callee assigns is not: the constant holds only until the assignment */
		sym_specs *mine = specs_of(fsym, 0);
		int nconst = mine ? mine->nconst : 0;
		L a2 = argforms;
		for (i = 0, p = params; i < n; i++, p = CDR(p), a2 = CDR(a2)) {
			L dt = decl_type_of(types, CAR(p));
			iv k;
			if (dt != ABSENT)
				plt[i] = lt_parse(dt, form);
			else {
				if (!v[i].t || v[i].t->k == LT_NONE || v[i].t->k == LT_BOT)
					ctil_error(form, "argument %d of %s has no runtime value", i + 1, SYM_NAME(fsym));
				plt[i] = lt_storage(lt_clamp(v[i].t->k == LT_NIL ? lt_k(LT_BOOL) : v[i].t));
			}
			if (plt[i] && plt[i]->k == LT_INT && nconst < 8 && const_int(c, CAR(a2), &k) && iv_fits_i64(k) &&
			    !body_assigns(FN_BODY(fn), CAR(p))) {
				lt *ct = lt_int(plt[i]->sgn, plt[i]->bits);
				ct->isconst = 1;
				ct->cval = k;
				plt[i] = ct;
			}
		}
	}
	s = get_spec(fsym, fn, plt, n, form);
	if (s->state == 0)
		lower_spec(s);
	{
		sbuf b = {0, 0, 0};
		sb_printf(&b, "%s(", s->cname);
		for (i = 0; i < n; i++) {
			if (i)
				sb_add(&b, ", ");
			sb_add(&b, conv(c, v[i], plt[i], form));
		}
		sb_add(&b, ")");
		if (s->state == 1) {
			s->ret_used_while_lowering = 1;
			if (!s->ret || s->ret->k == LT_BOT) {
				if (s == c->sp)
					c->changed = 1;  /* recursion: this spec's next iteration knows it */
				else if (s->iters == 0) {
					/* mutual recursion: an outer spec in progress, its return not
					 * known yet. Iterating this one cannot learn it; the outer one
					 * iterates again and lowers this one again then. */
					s->redo = 1;
					if (c->sp)
						c->sp->provisional = 1;
				}
				emit(c, "%s;", sb_take(&b));
				return CV("0", lt_k(LT_BOT));
			}
		}
		if (!s->ret || s->ret->k == LT_NONE || s->ret->k == LT_BOT || s->ret->k == LT_NIL) {
			emit(c, "%s;", sb_take(&b));
			if (s->ret && s->ret->k == LT_NIL)
				return CV("0", s->ret);
			return CV(NULL, lt_k(LT_NONE));
		}
		{
			char *e = sb_take(&b);
			/* calls have effects: evaluate now, keep order */
			char *t = newtmp(c, "c");
			int pa, pb;
			if (pg_info(fsym, &pa, &pb)) {
				/* a paged function: its table first, while a loop has its scope open */
				char *tab = fmt("pgt_%s", s->cname), *pe = newtmp(c, "pe"), *pk = newtmp(c, "pk");
				char *open = mangle("pgo_", fsym), *gen = mangle("pgg_", fsym), **an;
				const char *rt = lt_ctype(s->ret);
				sbuf hit = {0, 0, 0}, put = {0, 0, 0}, call = {0, 0, 0};
				if (pa >= n || s->ret->k != LT_INT || s->ret->bits > 64 || plt[pa]->k != LT_INT ||
				    plt[pa]->bits > 64)
					ctil_error(form, "DEFINE-PAGED %s: its argument %d and its result must be integers of "
							 "64 bits or fewer", SYM_NAME(fsym), pa);
				pg_declare(fsym);
				if (!s->pgtab) {
					s->pgtab = 1;
					sb_printf(&structs_out, "struct %s_e {\n\tuint64_t gen, key;\n\t%s val;\n", tab, rt);
					for (i = 0; i < n; i++)
						if (i != pa)
							sb_printf(&structs_out, "\t%s a%d;\n", lt_ctype(plt[i]), i);
					sb_printf(&structs_out, "};\nstatic __thread struct %s_e %s[1024] __attribute__((unused));\n\n", tab, tab);
				}
				an = ctil_alloc(sizeof(char *) * (size_t)n);
				emit(c, "%s %s;", rt, t);
				emit(c, "{");
				for (i = 0; i < n; i++) {
					an[i] = newtmp(c, "pa");
					emit(c, "%s %s = %s;", lt_ctype(plt[i]), an[i], conv(c, v[i], plt[i], form));
				}
				emit(c, "uint64_t %s = (uint64_t)%s >> %d;", pk, an[pa], pb);
				emit(c, "struct %s_e *%s = &%s[%s & 1023u];", tab, pe, tab, pk);
				sb_printf(&hit, "%s && %s->gen == %s && %s->key == %s", open, pe, gen, pe, pk);
				sb_printf(&call, "%s(", s->cname);
				for (i = 0; i < n; i++) {
					sb_printf(&call, "%s%s", i ? ", " : "", an[i]);
					if (i != pa) {
						sb_printf(&hit, " && %s->a%d == %s", pe, i, an[i]);
						sb_printf(&put, " %s->a%d = %s;", pe, i, an[i]);
					}
				}
				sb_add(&call, ")");
				emit(c, "if (%s)", sb_take(&hit));
				emit(c, "\t%s = (%s)(%s->val | ((%s)%s & UINT64_C(%llu)));", t, rt, pe, rt, an[pa],
				     (unsigned long long)((UINT64_C(1) << pb) - 1));
				emit(c, "else {");
				emit(c, "\t%s = %s;", t, sb_take(&call));
				emit(c, "\tif (%s) {", open);
				emit(c, "\t\t%s->gen = %s; %s->key = %s; %s->val = (%s)(%s & ~(%s)UINT64_C(%llu));%s", pe, gen, pe,
				     pk, pe, rt, t, rt, (unsigned long long)((UINT64_C(1) << pb) - 1), put.p ? put.p : "");
				emit(c, "\t}");
				emit(c, "}");
				emit(c, "}");
				free(hit.p);
				free(put.p);
				return CV(t, s->ret);
			}
			emit(c, "%s %s = %s;", lt_ctype(s->ret), t, e);
			return CV(t, s->ret);
		}
	}
}

/* ---- floats ------------------------------------------------------------------------ */

static int is_flt(cv v) { return v.t && (v.t->k == LT_F32 || v.t->k == LT_F64); }

static cv to_flt(cv v, int k)
{
	if (v.t->k == k)
		return v;
	/* a 64-bit unsigned integer through ctilrt.h's one rounding (the x87 converts it signed, plus 2^64) */
	if (is_int(v) && !v.t->sgn && v.t->bits == 64)
		return CV(fmt(k == LT_F64 ? PFX "bits_f64(" PFX "f64_from_u64(%s))" : PFX "bits_f32(" PFX "f32_from_u64(%s))",
			      v.e),
			  lt_k(k));
	/* a wide integer (an exact product or sum past 64 bits) through ctilrt.h's flt_from_128: one rounding */
	if (is_wide_t(v.t) && v.t->bits <= 128)
		return CV(fmt(k == LT_F64 ? PFX "bits_f64(" PFX "flt_from_128(%s, %d, 0))"
					  : PFX "bits_f32((uint32_t)" PFX "flt_from_128(%s, %d, 1))",
			      v.e, v.t->sgn ? 1 : 0),
			  lt_k(k));
	return CV(fmt("((%s)(%s))", k == LT_F64 ? "double" : "float", v.e), lt_k(k));
}

/* (x op y) of floats of kind K, rounded to K once (ctilrt.h's rf32, rf64, dmul and ddiv: the identity but
   on the x87, where a result is held at another precision until it is stored) */
static char *flt_op(int k, char op, const char *x, const char *y)
{
	if (k == LT_F64 && (op == '*' || op == '/'))
		return fmt(PFX "%s(%s, %s)", op == '*' ? "dmul" : "ddiv", x, y);
	return fmt(PFX "rf%d((%s) %c (%s))", k == LT_F64 ? 64 : 32, x, op, y);
}

static cv flt_arith(cv *v, int n, char op, L form)
{
	int k = LT_F32, i;
	for (i = 0; i < n; i++) {
		if (v[i].t->k == LT_F64)
			k = LT_F64;
		else if (!is_flt(v[i]) && !is_int(v[i]))
			ctil_error(form, "number expected");
	}
	if (n == 1 && op == '-')
		return CV(fmt("(-%s)", to_flt(v[0], k).e), lt_k(k));
	if (n == 1 && op == '/')
		return CV(flt_op(k, '/', k == LT_F64 ? "1.0" : "1.0f", to_flt(v[0], k).e), lt_k(k));
	if (n == 1)
		return CV(fmt("(%s)", to_flt(v[0], k).e), lt_k(k));
	{
		char *e = flt_op(k, op, to_flt(v[0], k).e, to_flt(v[1], k).e);
		for (i = 2; i < n; i++)
			e = flt_op(k, op, e, to_flt(v[i], k).e);
		return CV(e, lt_k(k));
	}
}

/* ---- the IEEE primitives (src/core/float.lisp, docs/float.md) --------------------------
 *
 * CORE's FADD, FSUB, FMUL, FDIV, FSQRT, FFMA, FCVT, INT-TO-F and the quiet
 * comparisons are macros that expand to an exact integer reference. On f32
 * and f64 in round to nearest even (a constant :RNE) they mean what the C
 * operators mean on the host's IEEE floats in the default rounding mode, so
 * they lower to the inline functions of ctilrt.h ("IEEE primitives") on the
 * bits, which return the kit's default NaN for a NaN result. The C is
 * compiled without contraction (ctilrt.h's FP_CONTRACT pragma, and
 * -ffp-contract=off). FADD, FSUB, FMUL, FFMA, FDIV and FSQRT in the other modes,
 * FCVT from f64 to f32 in them, and their FFLAGS, take the fdir helpers below.
 * Anything else expands to the reference. */

static int core_sym(L s, const char *name)
{
	return SYMBOLP(s) && SYM_HOME(s) && !strcmp(SYM_HOME(s)->name, "CORE") && !strcmp(SYM_NAME(s), name);
}

static int kw_is(L x, const char *name) { return SYMBOLP(x) && is_keyword(x) && !strcmp(SYM_NAME(x) + 1, name); }

/* 32 for :F32, 64 for :F64, else 0 */
static int ieee_width(L x) { return kw_is(x, "F32") ? 32 : kw_is(x, "F64") ? 64 : 0; }

/* FADD, FSUB, FMUL, FFMA, FDIV and FSQRT on f32 and f64, and FCVT from f64 to
 * f32 (a single-precision result of a double computation), in another mode than :RNE and :RNA
 * (a constant :RTZ, :RUP or :RDN, or a mode read from the state), and their
 * FFLAGS in those modes and :RNE, lower to ctilrt.h's fdir helpers: the result
 * and the flags from the host's round to nearest even result and the sign of
 * its exact error, where the helper can be sure of them, and the reference
 * where it cannot. The form is rewritten once into
 *   (let ((#:a a) ... [(#:rm rm)]) (%IEEE-DIR op w out rm #:a ... reference))
 * so that each operand is evaluated once and the reference, the primitive's
 * own expansion, runs on the same values. */

static L s_ieee_dir = ABSENT; /* %IEEE-DIR, uninterned: only ieee_dir_form makes it */

static const struct {
	const char *name, *cname;
	int nargs;
} ieee_dir_ops[] = {{"FADD", "add", 2}, {"FSUB", "sub", 2}, {"FMUL", "mul", 2},
		     {"FFMA", "fma", 3}, {"FDIV", "div", 2}, {"FSQRT", "sqrt", 1}, {"FCVT", "cvt", 1}};
#define IEEE_DIR_NOPS ((int)(sizeof ieee_dir_ops / sizeof ieee_dir_ops[0]))
#define IEEE_DIR_CVT 6 /* FCVT: (fcvt :f32 :f64 rm x), its operand of 64 bits, its result of 32 */

/* the code of the rounding mode keyword rm, -1 for an expression, -2 for
   another keyword (the reference's expansion names it) */
static int ieee_rm_code(L rm)
{
	static const char *names[] = {"RNE", "RNA", "RTZ", "RUP", "RDN"};
	int i;
	if (!SYMBOLP(rm) || !is_keyword(rm))
		return -1;
	for (i = 0; i < 5; i++)
		if (kw_is(rm, names[i]))
			return i;
	return -2;
}

/* the rewritten form of (op fmt rm args...) or (fflags op fmt rm args...
   [:tiny when]), FCVT's two formats in the place of fmt, or NULL when the
   fdir helpers do not apply */
static L ieee_dir_form(fctx *c, L form, int flags)
{
	static const char *gnames[] = {"A", "B", "C"};
	L a = flags ? CDR(CDR(form)) : CDR(form), op = flags ? car(CDR(form)) : CAR(form);
	L binds = NIL, gs = NIL, ref, rm, rmarg, dir, r, x, fmts;
	int k, w, n, code, out = 0, len, i;
	for (k = 0; k < IEEE_DIR_NOPS; k++)
		if (core_sym(op, ieee_dir_ops[k].name))
			break;
	if (k == IEEE_DIR_NOPS || !(w = ieee_width(car(a))))
		return ABSENT;
	/* the formats, then the mode and the operands */
	fmts = list1(car(a));
	if (k == IEEE_DIR_CVT) {
		if (w != 32 || ieee_width(car(CDR(a))) != 64)
			return ABSENT; /* a double as a single only: the other way is exact */
		fmts = list2(car(a), car(CDR(a)));
		a = CDR(a);
	}
	len = list_length(a);
	n = ieee_dir_ops[k].nargs;
	for (i = 0, x = a; i < n + 2 && CONSP(x); i++)
		x = CDR(x); /* x: the flags' options */
	if (flags && len == n + 4 && kw_is(car(x), "TINY"))
		out = kw_is(car(CDR(x)), "BEFORE") ? 2 : kw_is(car(CDR(x)), "AFTER") ? 1 : 0;
	else if (len == n + 2)
		out = flags ? 1 : 0;
	else
		return ABSENT;
	if (flags && !out)
		return ABSENT; /* the reference's expansion reports the option */
	rm = car(CDR(a));
	code = ieee_rm_code(rm);
	if (code == -2 || code == 1 || (code == 0 && !flags))
		return ABSENT;
	if (s_ieee_dir == ABSENT) {
		s_ieee_dir = make_symbol("%IEEE-DIR");
		gc_root(&s_ieee_dir);
	}
	rmarg = rm;
	if (code == -1) {
		rmarg = make_symbol("RM");
		binds = cons(list2(rmarg, rm), binds);
	}
	for (i = 0, x = CDR(CDR(a)); i < n; i++, x = CDR(x)) {
		L g = make_symbol(gnames[i]);
		binds = cons(list2(g, CAR(x)), binds);
		gs = cons(g, gs);
	}
	binds = nreverse(binds);
	gs = nreverse(gs);
	/* the reference on the bound values: the primitive's expansion */
	ref = cons(op, append2(fmts, cons(rmarg, gs)));
	if (flags)
		ref = cons(CAR(form), out == 2 ? append2(ref, list2(intern(":TINY"), intern(":BEFORE"))) : ref);
	ref = mexpand(ref, c->fenv);
	dir = cons(s_ieee_dir, cons(mk_int64(k), cons(mk_int64(w), cons(mk_int64(out),
		    cons(code == -1 ? rmarg : mk_int64(code), append2(gs, list1(ref)))))));
	r = list3(intern("LET"), binds, dir);
	OBJ_FILE(r) = OBJ_FILE(form);
	OBJ_LINE(r) = OBJ_LINE(form);
	return r;
}

/* (%IEEE-DIR op w out rm args... reference): the fdir helper, the reference
   where it answers 0 */
static cv lw_ieee_dir(fctx *c, L form)
{
	L a = CDR(form), x;
	int k = (int)iv_to_i64(INT_IV(car(a))), w = (int)iv_to_i64(INT_IV(car(CDR(a))));
	int out = (int)iv_to_i64(INT_IV(car(CDR(CDR(a))))), n = ieee_dir_ops[k].nargs, i;
	sbuf b = {0, 0, 0}, ref = {0, 0, 0}, *save = c->out;
	cv rm, v, fb;
	char *res, *bits, *fl;
	lt *rt;
	x = CDR(CDR(CDR(a)));
	rm = lw(c, CAR(x), 1);
	sb_printf(&b, PFX "fdir_%s%d(", ieee_dir_ops[k].cname, w);
	for (i = 0, x = CDR(x); i < n; i++, x = CDR(x)) {
		v = lw(c, CAR(x), 1);
		sb_printf(&b, "%s, ", conv(c, v, lt_int(0, k == IEEE_DIR_CVT ? 64 : w), form));
	}
	c->out = &ref;
	c->ind++;
	fb = lw(c, CAR(x), 1);
	c->ind--;
	c->out = save;
	rt = out ? lt_int(0, 5) : lt_int(0, w);
	res = newtmp(c, "r");
	bits = newtmp(c, "b");
	fl = newtmp(c, "f");
	emit(c, "%s %s;", lt_ctype(rt), res);
	emit(c, "uint%d_t %s;", w, bits);
	emit(c, "uint8_t %s;", fl);
	emit(c, "if (%s%s, &%s, &%s)) {", sb_take(&b), conv(c, rm, lt_int(0, 64), form), bits, fl);
	emit(c, "\t%s = %s;", res, out ? fl : bits);
	emit(c, "} else {");
	if (ref.n)
		sb_add(c->out, ref.p);
	emit(c, "\t%s = %s;", res, conv(c, fb, rt, form));
	emit(c, "}");
	free(ref.p);
	return CV(res, rt);
}

static cv lw_ieee(fctx *c, L form, int *handled)
{
	static const struct {
		const char *name, *cname;
		int nargs, rm; /* rm: the primitive has a rounding mode argument */
	} ops[] = {{"FADD", "fadd", 2, 1},  {"FSUB", "fsub", 2, 1},	{"FMUL", "fmul", 2, 1},
		   {"FDIV", "fdiv", 2, 1},  {"FSQRT", "fsqrt", 1, 1},	{"FFMA", "ffma", 3, 1},
		   {"FEQ", "feq", 2, 0},    {"FLT", "flt", 2, 0},	{"FLE", "fle", 2, 0},
		   {"FUNORD", "funord", 2, 0}};
	L op = CAR(form), a = CDR(form);
	int i, j, w;
	*handled = 0;
	{
		int flags = core_sym(op, "FFLAGS");
		L r = memo_get(form, 3);
		if (r == ABSENT && (flags || core_sym(op, "FADD") || core_sym(op, "FSUB") || core_sym(op, "FMUL") ||
			   core_sym(op, "FFMA") || core_sym(op, "FDIV") || core_sym(op, "FSQRT") ||
			   core_sym(op, "FCVT"))) {
			r = ieee_dir_form(c, form, flags);
			if (r != ABSENT)
				memo_put(form, 3, r);
		}
		if (r != ABSENT) {
			*handled = 1;
			return lw(c, r, 1);
		}
	}
	if (core_sym(op, "FCVT")) {
		/* (fcvt to from rm x): single to double is exact in every mode */
		int to = ieee_width(car(a)), from = ieee_width(car(CDR(a)));
		L rm = car(CDR(CDR(a)));
		cv x;
		if (!to || !from || to == from || !(kw_is(rm, "RNE") || (to == 64 && is_keyword(rm))) ||
		    list_length(a) != 4)
			return CV(NULL, NULL);
		x = lw(c, car(CDR(CDR(CDR(a)))), 1);
		*handled = 1;
		return CV(fmt(PFX "fcvt%d_%d(%s)", to, from, conv(c, x, lt_int(0, from), form)), lt_int(0, to));
	}
	if (core_sym(op, "INT-TO-F")) {
		/* (int-to-f fmt :rne i) of an integer of at most 64 bits */
		cv x;
		w = ieee_width(car(a));
		if (!w || !kw_is(car(CDR(a)), "RNE") || list_length(a) != 3)
			return CV(NULL, NULL);
		x = lw(c, car(CDR(CDR(a))), 1);
		need_int(x, form);
		if (is_wide(x))
			ctil_error(form, "INT-TO-F of more than 64 bits is not lowered natively yet");
		*handled = 1;
		return CV(fmt(PFX "f%d_from_%s((%s)(%s))", w, x.t->sgn ? "s64" : "u64", x.t->sgn ? "int64_t" : "uint64_t",
			      x.e),
			  lt_int(0, w));
	}
	for (i = 0; i < (int)(sizeof ops / sizeof ops[0]); i++)
		if (core_sym(op, ops[i].name))
			break;
	if (i == (int)(sizeof ops / sizeof ops[0]))
		return CV(NULL, NULL);
	w = ieee_width(car(a));
	if (!w || list_length(a) != 1 + ops[i].rm + ops[i].nargs || (ops[i].rm && !kw_is(car(CDR(a)), "RNE")))
		return CV(NULL, NULL);
	{
		sbuf b = {0, 0, 0};
		L args = ops[i].rm ? CDR(CDR(a)) : CDR(a);
		cv v[3];
		for (j = 0; j < ops[i].nargs; j++, args = CDR(args))
			v[j] = lw(c, CAR(args), 1);
		sb_printf(&b, PFX "%s%d(", ops[i].cname, w);
		for (j = 0; j < ops[i].nargs; j++)
			sb_printf(&b, "%s%s", j ? ", " : "", conv(c, v[j], lt_int(0, w), form));
		sb_add(&b, ")");
		*handled = 1;
		return CV(sb_take(&b), ops[i].rm ? lt_int(0, w) : lt_int(0, 1));
	}
}

/* ---- the dispatcher -------------------------------------------------------------- */

static cv lw_prim(fctx *c, L form, int want, int *handled);

static cv lw(fctx *c, L form, int want)
{
	L save = ctil_cur_form;
	cv r;
	if (OBJ_LINE(form))
		ctil_cur_form = form;
	if (KIND(form) == K_SYM)
		r = lw_symbol(c, form, form);
	else if (KIND(form) == K_INT) {
		r = int_lit(INT_IV(form));
		if (!r.e)
			ctil_error(form, "integer literal exceeds 64 bits outside a modular context");
	} else if (KIND(form) == K_FLT)
		r = CV(flt_lit(FLT_V(form), FLT_DBL(form)), lt_k(FLT_DBL(form) ? LT_F64 : LT_F32));
	else if (KIND(form) == K_STR)
		r = CV(c_string(form), lt_k(LT_STR));
	else if (KIND(form) != K_CONS)
		ctil_error(form, "this object has no runtime representation");
	else {
		int handled = 0;
		iv k;
		/* an integer expression of constants: its value (even when a step,
		   such as (ash 1 128) in (1- (ash 1 128)), would not fit at run time) */
		if (SYMBOLP(CAR(form)) && CAR(form) != intern("IF") && const_int(c, form, &k)) {
			r = int_lit(k);
			if (r.e) {
				ctil_cur_form = save;
				return r;
			}
		}
		r = lw_prim(c, form, want, &handled);
		if (!handled) {
			L op = CAR(form);
			L m = mexpand(form, c->fenv);
			if (m != form)
				r = lw(c, m, want);
			else if (SYMBOLP(op)) {
				L h = host_entry(op);
				if (h != ABSENT)
					r = lw_host_call(c, h, form);
				else
					r = lw_call(c, op, CDR(form), form);
			} else
				ctil_error(form, "illegal function call at run time");
		}
	}
	ctil_cur_form = save;
	if (!want && r.e && r.t && r.t->k != LT_NONE && r.t->k != LT_BOT) {
		/* a discarded value: emit it only if it may have effects */
		if (!pure_form(c, form, 0))
			emit(c, "(void)(%s);", r.e);
		return CV(NULL, lt_k(LT_NONE));
	}
	return r;
}

static cv lw_int_nary(fctx *c, L form, int op)
{
	int n, i;
	cv *v = lw_args(c, CDR(form), &n);
	cv r;
	for (i = 0; i < n; i++)
		if (is_flt(v[i]))
			return flt_arith(v, n, op == AR_ADD ? '+' : op == AR_SUB ? '-' : '*', form);
	if (n == 0)
		return op == AR_MUL ? CV("UINT64_C(1)", lt_int(0, 1)) : CV("UINT64_C(0)", lt_int(0, 1));
	if (n == 1) {
		if (op == AR_SUB)
			return arith2(c, AR_SUB, CV("UINT64_C(0)", lt_int(0, 1)), v[0], form);
		return need_int(v[0], form);
	}
	r = v[0];
	for (i = 1; i < n; i++) {
		r = arith2(c, op, r, v[i], form);
		if (i + 1 < n && r.t->bits > 64)
			r = materialise(c, r);
	}
	return r;
}

/* ---- byte gathers ------------------------------------------------------------------------------- */

/* A loop that gathers N bytes of a byte array big-endian, a byte at a time, wrapping at the array's end
 * (an SPU local store's load):
 *   (dotimes (i n) (setq v (wrap w (logior (ash v 8) BYTE))))
 * where BYTE expands to (aref a (logand (+ base i) m)), M = 2^k - 1 a constant and A a byte array of
 * M + 1 elements, is lowered as
 *   (let* ((#:n n) (#:b (logand base m)))
 *     (if (and (<= #:n 16) (<= (+ #:b #:n) (+ m 1)))
 *         (setq v (%be-gather w v a #:b #:n))    ; the bytes in one load and a byte swap
 *         (dotimes (i #:n) BODY)))               ; the loop, where they wrap
 * A and BASE (a symbol or an integer) are evaluated once: the loop changes only V. */

static int tree_has(L x, L s)
{
	for (; CONSP(x); x = CDR(x))
		if (tree_has(CAR(x), s))
			return 1;
	return x == s;
}

static L cl_sym(const char *name) { return pkg_intern(pkg_cl, name, strlen(name)); }

/* (OP X Y) with OP named NAME: X and Y in *X, *Y */
static int binop(L f, const char *name, L *x, L *y)
{
	if (!CONSP(f) || !sym_is(CAR(f), name) || list_length(CDR(f)) != 2)
		return 0;
	*x = car(CDR(f));
	*y = car(CDR(CDR(f)));
	return 1;
}

static L be_gather_rewrite(fctx *c, L form)
{
	L spec, body, i, n, set, v, wf, y, p, q, byte, arr, idx, s, mf, base, x1, x2, nn, bb, fallback;
	iv wv, mv;
	uint64_t m;
	int k;
	if (memo_get(form, 5) != ABSENT) /* a fallback loop this made */
		return ABSENT;
	/* the same form each time it is lowered (its gensyms keep their types) */
	if ((fallback = memo_get(form, 6)) != ABSENT)
		return fallback;
	spec = car(CDR(form));
	body = CDR(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)) || list_length(body) != 1)
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	set = CAR(body);
	if (!CONSP(set) || !sym_is(CAR(set), "SETQ") || list_length(CDR(set)) != 2 || !SYMBOLP(car(CDR(set))))
		return ABSENT;
	v = car(CDR(set));
	if (v == i || !binop(car(CDR(CDR(set))), "WRAP", &wf, &y) || !const_int(c, wf, &wv) || !iv_fits_u64(wv) ||
	    iv_lo(wv) == 0 || iv_lo(wv) > 128)
		return ABSENT;
	if (!binop(y, "LOGIOR", &p, &q))
		return ABSENT;
	if (binop(q, "ASH", &x1, &x2) && x1 == v && INTP(x2) && iv_eq(INT_IV(x2), iv_from_i64(8))) {
		L t = p; p = q; q = t;
	}
	if (!binop(p, "ASH", &x1, &x2) || x1 != v || !INTP(x2) || !iv_eq(INT_IV(x2), iv_from_i64(8)))
		return ABSENT;
	for (byte = q, k = 0; CONSP(byte) && !sym_is(CAR(byte), "AREF") && k < 8; k++)
		byte = mexpand(byte, c->fenv);
	if (!binop(byte, "AREF", &arr, &idx) || !binop(idx, "LOGAND", &s, &mf))
		return ABSENT;
	if (!const_int(c, mf, &mv)) {
		L t = s; s = mf; mf = t;
		if (!const_int(c, mf, &mv))
			return ABSENT;
	}
	if (!iv_fits_u64(mv) || (m = iv_lo(mv)) == 0 || ((m + 1) & m) != 0 || m > ((uint64_t)1 << 32))
		return ABSENT;
	if (!binop(s, "+", &x1, &x2))
		return ABSENT;
	if (x1 == i)
		base = x2;
	else if (x2 == i)
		base = x1;
	else
		return ABSENT;
	if (!(INTP(base) || (SYMBOLP(base) && base != v && base != i)) || tree_has(arr, v) || tree_has(arr, i) ||
	    tree_has(n, v))
		return ABSENT;
	{ /* the array's type: bytes, M + 1 of them (its code is made again by the form below) */
		sbuf scratch = {0, 0, 0};
		sbuf *save = c->out;
		cv at;
		c->out = &scratch;
		at = lw(c, arr, 1);
		c->out = save;
		free(scratch.p);
		if (at.t->k != LT_ARRAY || at.t->elem->k != LT_INT || at.t->elem->bits != 8 || at.t->elem->sgn ||
		    (uint64_t)at.t->n != m + 1)
			return ABSENT;
	}
	nn = make_symbol("N");
	bb = make_symbol("B");
	/* the loop where the bytes wrap: the same, marked so as not to be matched again */
	fallback = list3(cl_sym("DOTIMES"), list2(i, nn), set);
	OBJ_FILE(fallback) = OBJ_FILE(form);
	OBJ_LINE(fallback) = OBJ_LINE(form);
	memo_put(fallback, 5, T);
	{
		L m1 = mk_int(iv_add(mv, iv_from_i64(1), &k));
		L test = list3(cl_sym("AND"), list3(cl_sym("<="), nn, mk_int64(16)),
			       list3(cl_sym("<="), list3(cl_sym("+"), bb, nn), m1));
		L fast = list3(cl_sym("SETQ"), v,
			       cons(cl_sym("%BE-GATHER"), cons(wf, cons(v, cons(arr, list2(bb, nn))))));
		L r = list3(cl_sym("LET*"), list2(list2(nn, n), list2(bb, list3(cl_sym("LOGAND"), base, mf))),
			    list4(cl_sym("IF"), test, fast, fallback));
		OBJ_FILE(r) = OBJ_FILE(form);
		OBJ_LINE(r) = OBJ_LINE(form);
		memo_put(form, 6, r);
		return r;
	}
}

/* Its counterpart for stores:
 *   (dotimes (i n) (setf BYTE (ldb (byte 8 (* 8 (- n 1 i))) v)))
 * with BYTE as above and N the loop's count, is lowered as
 *   (let* ((#:n n) (#:b (logand base m)))
 *     (if (and (<= #:n 16) (<= (+ #:b #:n) (+ m 1)))
 *         (%be-scatter a #:b #:n v)              ; the bytes in one byte swap and one store
 *         (dotimes (i #:n) BODY)))
 * A, BASE and V are evaluated once: the loop changes only the array. */

/* (* 8 (- N 1 I)), either factor first */
static int be_byte_shift(L f, L n, L i)
{
	L x, y, d;
	if (!binop(f, "*", &x, &y))
		return 0;
	d = INTP(x) && iv_eq(INT_IV(x), iv_from_i64(8)) ? y : INTP(y) && iv_eq(INT_IV(y), iv_from_i64(8)) ? x : ABSENT;
	return d != ABSENT && CONSP(d) && sym_is(CAR(d), "-") && list_length(CDR(d)) == 3 && car(CDR(d)) == n &&
	       INTP(car(CDR(CDR(d)))) && iv_eq(INT_IV(car(CDR(CDR(d)))), iv_from_i64(1)) && car(CDR(CDR(CDR(d)))) == i;
}

static L be_scatter_rewrite(fctx *c, L form)
{
	L spec, body, i, n, set, place, val, bs, v, w, pos, arr, idx, s, mf, base, x1, x2, nn, bb, fallback;
	iv mv;
	uint64_t m;
	int k;
	if (memo_get(form, 5) != ABSENT)
		return ABSENT;
	if ((fallback = memo_get(form, 6)) != ABSENT)
		return fallback;
	spec = car(CDR(form));
	body = CDR(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)) || list_length(body) != 1)
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	set = CAR(body);
	if (!binop(set, "SETF", &place, &val) || !binop(val, "LDB", &bs, &v) || !binop(bs, "BYTE", &w, &pos) ||
	    !INTP(w) || !iv_eq(INT_IV(w), iv_from_i64(8)) || !SYMBOLP(n) || n == i || !be_byte_shift(pos, n, i) ||
	    tree_has(v, i))
		return ABSENT;
	for (k = 0; CONSP(place) && !sym_is(CAR(place), "AREF") && k < 8; k++)
		place = mexpand(place, c->fenv);
	if (!binop(place, "AREF", &arr, &idx) || !binop(idx, "LOGAND", &s, &mf))
		return ABSENT;
	if (!const_int(c, mf, &mv)) {
		L t = s; s = mf; mf = t;
		if (!const_int(c, mf, &mv))
			return ABSENT;
	}
	if (!iv_fits_u64(mv) || (m = iv_lo(mv)) == 0 || ((m + 1) & m) != 0 || m > ((uint64_t)1 << 32))
		return ABSENT;
	if (!binop(s, "+", &x1, &x2))
		return ABSENT;
	if (x1 == i)
		base = x2;
	else if (x2 == i)
		base = x1;
	else
		return ABSENT;
	if (!(INTP(base) || (SYMBOLP(base) && base != i)) || tree_has(arr, i))
		return ABSENT;
	{ /* bytes, M + 1 of them */
		sbuf scratch = {0, 0, 0};
		sbuf *save = c->out;
		cv at;
		c->out = &scratch;
		at = lw(c, arr, 1);
		c->out = save;
		free(scratch.p);
		if (at.t->k != LT_ARRAY || at.t->elem->k != LT_INT || at.t->elem->bits != 8 || at.t->elem->sgn ||
		    (uint64_t)at.t->n != m + 1)
			return ABSENT;
	}
	nn = make_symbol("N");
	bb = make_symbol("B");
	/* the loop as written, for where the bytes wrap; N there is the original count, which it does not change */
	fallback = list3(cl_sym("DOTIMES"), list2(i, nn), set);
	OBJ_FILE(fallback) = OBJ_FILE(form);
	OBJ_LINE(fallback) = OBJ_LINE(form);
	memo_put(fallback, 5, T);
	{
		L m1 = mk_int(iv_add(mv, iv_from_i64(1), &k));
		L test = list3(cl_sym("AND"), list3(cl_sym("<="), nn, mk_int64(16)),
			       list3(cl_sym("<="), list3(cl_sym("+"), bb, nn), m1));
		L fast = cons(cl_sym("%BE-SCATTER"), cons(arr, cons(bb, list2(nn, v))));
		L r = list3(cl_sym("LET*"), list2(list2(nn, n), list2(bb, list3(cl_sym("LOGAND"), base, mf))),
			    list4(cl_sym("IF"), test, fast, fallback));
		OBJ_FILE(r) = OBJ_FILE(form);
		OBJ_LINE(r) = OBJ_LINE(form);
		memo_put(form, 6, r);
		return r;
	}
}

/* ---- byte copies between a byte array and guest memory -----------------------------------------------
 *
 * A loop that copies N bytes between a byte array that wraps at M + 1 (an SPU local store) and guest memory
 * (an SPU's DMA), a byte at a time:
 *   (dotimes (i n) (setf (aref a (logand (+ b i) m)) (host-mem-read8 (ldb (byte 32 0) (+ e i)))))     ; get
 *   (dotimes (i n) (host-mem-write8 (ldb (byte 32 0) (+ e i)) (ldb (byte 8 0) (aref a (logand (+ b i) m)))))
 * (what (setf (ls-byte ...) (mem-read 8 ...)) and (mem-write 8 ... (ls-byte ...)) expand to), with A, B and E
 * evaluated once (symbols or integers), is lowered as
 *   (let* ((#:n n) (#:b (logand b m)))
 *     (if (<= (+ #:b #:n) (+ m 1))
 *         (%mem-get a #:b e #:n)     ; or %mem-put: one copy where guest memory has the range, else a byte at a time
 *         (dotimes (i #:n) BODY)))   ; the loop, where the array wraps */

static int addr_plus_i(L f, L i, L *base)
{
	L x1, x2;
	if (!binop(f, "+", &x1, &x2))
		return 0;
	*base = x1 == i ? x2 : x2 == i ? x1 : ABSENT;
	return *base != ABSENT && (INTP(*base) || (SYMBOLP(*base) && *base != i));
}

/* (aref A (logand (+ B i) M)) of a byte array of M + 1 elements, M = 2^k - 1: A, B, M in *a, *b, *m */
static int wrapped_byte(fctx *c, L place, L i, L *a, L *b, L *mf, uint64_t *m)
{
	L idx, s, mk;
	iv mv;
	int k;
	for (k = 0; CONSP(place) && !sym_is(CAR(place), "AREF") && k < 8; k++)
		place = mexpand(place, c->fenv);
	if (!binop(place, "AREF", a, &idx) || !binop(idx, "LOGAND", &s, &mk))
		return 0;
	if (!const_int(c, mk, &mv)) {
		L t = s; s = mk; mk = t;
		if (!const_int(c, mk, &mv))
			return 0;
	}
	if (!iv_fits_u64(mv) || (*m = iv_lo(mv)) == 0 || ((*m + 1) & *m) != 0 || *m > ((uint64_t)1 << 32) ||
	    !addr_plus_i(s, i, b) || tree_has(*a, i))
		return 0;
	*mf = mk;
	{
		sbuf scratch = {0, 0, 0};
		sbuf *save = c->out;
		cv at;
		c->out = &scratch;
		at = lw(c, *a, 1);
		c->out = save;
		free(scratch.p);
		return at.t->k == LT_ARRAY && at.t->elem->k == LT_INT && at.t->elem->bits == 8 && !at.t->elem->sgn &&
		       (uint64_t)at.t->n == *m + 1;
	}
}

/* (OP (ldb (byte 32 0) (+ E i)) ...) of the host function OP: E in *e */
static int guest_byte_at(L f, const char *op, L i, L *e)
{
	L bs, x, w, pos;
	if (!CONSP(f) || !sym_is(CAR(f), op) || !CONSP(CDR(f)) || !binop(car(CDR(f)), "LDB", &bs, &x) ||
	    !binop(bs, "BYTE", &w, &pos) || !INTP(w) || !iv_eq(INT_IV(w), iv_from_i64(32)) || !INTP(pos) ||
	    !iv_eq(INT_IV(pos), iv_from_i64(0)))
		return 0;
	return addr_plus_i(x, i, e);
}

static L byte_copy_rewrite(fctx *c, L form)
{
	L spec, body, i, n, f, place, val, a = ABSENT, b = ABSENT, mf = ABSENT, e = ABSENT, nn, bb, fallback, prim;
	uint64_t m;
	int k;
	if (memo_get(form, 5) != ABSENT)
		return ABSENT;
	if ((fallback = memo_get(form, 9)) != ABSENT)
		return fallback;
	spec = car(CDR(form));
	body = CDR(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)) || list_length(body) != 1)
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	f = CAR(body);
	for (k = 0; CONSP(f) && !sym_is(CAR(f), "SETF") && !sym_is(CAR(f), "HOST-MEM-WRITE8") && k < 8; k++)
		f = mexpand(f, c->fenv);
	if (binop(f, "SETF", &place, &val)) {
		for (k = 0; CONSP(val) && !sym_is(CAR(val), "HOST-MEM-READ8") && k < 8; k++)
			val = mexpand(val, c->fenv);
		if (!wrapped_byte(c, place, i, &a, &b, &mf, &m) || !guest_byte_at(val, "HOST-MEM-READ8", i, &e) ||
		    list_length(val) != 2)
			return ABSENT;
		prim = cl_sym("%MEM-GET");
	} else if (guest_byte_at(f, "HOST-MEM-WRITE8", i, &e) && list_length(f) == 3) {
		L bs, x, w, pos, v = car(CDR(CDR(f)));
		if (!binop(v, "LDB", &bs, &x) || !binop(bs, "BYTE", &w, &pos) || !INTP(w) ||
		    !iv_eq(INT_IV(w), iv_from_i64(8)) || !INTP(pos) || !iv_eq(INT_IV(pos), iv_from_i64(0)) ||
		    !wrapped_byte(c, x, i, &a, &b, &mf, &m))
			return ABSENT;
		prim = cl_sym("%MEM-PUT");
	} else
		return ABSENT;
	if (tree_has(n, i))
		return ABSENT;
	nn = make_symbol("N");
	bb = make_symbol("B");
	fallback = list3(cl_sym("DOTIMES"), list2(i, nn), CAR(body));
	OBJ_FILE(fallback) = OBJ_FILE(form);
	OBJ_LINE(fallback) = OBJ_LINE(form);
	memo_put(fallback, 5, T);
	{
		L m1 = mk_int(iv_add(iv_from_i64((int64_t)m), iv_from_i64(1), &k));
		L test = list3(cl_sym("<="), list3(cl_sym("+"), bb, nn), m1);
		L fast = cons(prim, cons(a, cons(bb, list2(e, nn))));
		L r = list3(cl_sym("LET*"), list2(list2(nn, n), list2(bb, list3(cl_sym("LOGAND"), b, mf))),
			    list4(cl_sym("IF"), test, fast, fallback));
		OBJ_FILE(r) = OBJ_FILE(form);
		OBJ_LINE(r) = OBJ_LINE(form);
		memo_put(form, 9, r);
		return r;
	}
}

/* ---- weak sections (src/core/lock.lisp) --------------------------------------------
 *
 * (weak-section (LOCK) form else) runs FORM without LOCK where the build
 * weakens it, so everything FORM reaches is walked first: outside a
 * (strongly ...) it may call only the host
 * functions CORE::*CTIL-LOCK-FREE-HOSTS* lists and refer only to the globals
 * CORE::*CTIL-WEAK-GLOBALS* declares, never assigning a :frozen one. The walk
 * takes every branch (a test that is constant for one caller is not folded),
 * and a function is walked once, by the first chain of calls that reaches it. */

typedef struct wchain {
	L fn;
	struct wchain *up;
} wchain;

static L weak_seen = ABSENT; /* the functions walked: a hash table */

static L core_value(const char *name)
{
	L s = sym_in("CORE", name);
	return s != ABSENT && (SYM_FLAGS(s) & SF_BOUND) ? SYM_VALUE(s) : NIL;
}

static char *weak_chain(wchain *ch)
{
	sbuf b = {0, 0, 0};
	wchain *stack[64];
	int n = 0;
	for (; ch && n < 64; ch = ch->up)
		stack[n++] = ch;
	while (n--)
		sb_printf(&b, "%s%s", SYM_NAME(stack[n]->fn), n ? " -> " : "");
	return sb_take(&b);
}

static const char *weak_lock_role(L lock, L host)
{
	L l, p;
	for (l = core_value("*CTIL-LOCKS*"); CONSP(l); l = CDR(l)) {
		if (strcmp(SYM_NAME(car(CAR(l))), SYM_NAME(lock)))
			continue;
		for (p = CDR(CAR(l)); CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
			L v = CAR(CDR(p)), w;
			if (v == host)
				return kw_is(CAR(p), "TAKE") ? "takes the lock" : "lets the lock go";
			for (w = v; CONSP(w); w = CDR(w))
				if (CAR(w) == host)
					return "waits on the lock";
		}
	}
	return NULL;
}

static void weak_global(L lock, L sym, L form, wchain *ch, int assigned)
{
	L g;
	for (g = core_value("*CTIL-WEAK-GLOBALS*"); CONSP(g); g = CDR(g))
		if (car(CAR(g)) == sym) {
			if (assigned && kw_is(cdr(CAR(g)), "FROZEN"))
				ctil_error(form, "a section that runs without the lock %s assigns the global %s, declared "
						 ":frozen (through %s): only inside STRONGLY",
					   SYM_NAME(lock), SYM_NAME(sym), weak_chain(ch));
			return;
		}
	ctil_error(form, "a section that runs without the lock %s %s the global %s, which no WEAK-GLOBALS "
			 "declares (through %s): only inside STRONGLY",
		   SYM_NAME(lock), assigned ? "assigns" : "refers to", SYM_NAME(sym), weak_chain(ch));
}

static int weak_is_global(L x) { return SYMBOLP(x) && (SYM_FLAGS(x) & SF_SPECIAL) && !(SYM_FLAGS(x) & SF_CONST); }

static void weak_walk(L lock, L form, L fenv, wchain *ch, int depth);

static void weak_walk_list(L lock, L forms, L fenv, wchain *ch, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		weak_walk(lock, CAR(forms), fenv, ch, depth);
}

static void weak_walk_fn(L lock, L fsym, wchain *ch, int depth)
{
	L fn = SYM_FN(fsym), save_pkg = code_pkg;
	wchain here;
	int found;
	if (weak_seen == ABSENT) {
		weak_seen = mk_hash(0);
		gc_root(&weak_seen);
	}
	hash_get(weak_seen, fsym, &found);
	if (found)
		return;
	hash_put(weak_seen, fsym, lock);
	here.fn = fsym;
	here.up = ch;
	code_pkg = FN_PKG(fn);
	weak_walk_list(lock, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), &here, depth + 1);
	code_pkg = save_pkg;
}

static void weak_walk(L lock, L form, L fenv, wchain *ch, int depth)
{
	L op, a, m;
	const char *n;
	if (depth > 4000)
		ctil_error(form, "a section that runs without the lock %s is too deep to check (through %s)",
			   SYM_NAME(lock), weak_chain(ch));
	if (weak_is_global(form)) {
		weak_global(lock, form, form, ch, 0);
		return;
	}
	if (!CONSP(form))
		return;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op)) {
		weak_walk_list(lock, form, fenv, ch, depth + 1);
		return;
	}
	n = SYM_NAME(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || !strcmp(n, "GO") || !strcmp(n, "%SLOT-OFFSET") ||
	    !strcmp(n, "%ENTRY-ADDRESS") || !strcmp(n, "LOAD-TIME-VALUE") || core_sym(op, "STRONGLY"))
		return;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (!strcmp(n, "LET") || !strcmp(n, "LET*")) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)))
					weak_walk(lock, car(CDR(CAR(b))), fenv, ch, depth + 1);
			weak_walk_list(lock, cdr(a), fenv, ch, depth + 1);
		} else if (!strcmp(n, "SETQ")) {
			for (; CONSP(a); a = cdr(CDR(a))) {
				if (weak_is_global(CAR(a)))
					weak_global(lock, CAR(a), form, ch, 1);
				weak_walk(lock, car(CDR(a)), fenv, ch, depth + 1);
			}
		} else if (!strcmp(n, "MACROLET"))
			weak_walk_list(lock, cdr(a), fenv_add_macrolet(car(a), fenv), ch, depth + 1);
		else if (!strcmp(n, "BLOCK") || !strcmp(n, "RETURN-FROM") || !strcmp(n, "THE") ||
			 !strcmp(n, "EVAL-WHEN") || !strcmp(n, "MULTIPLE-VALUE-BIND"))
			weak_walk_list(lock, cdr(a), fenv, ch, depth + 1);
		else if (!strcmp(n, "TAGBODY")) {
			for (; CONSP(a); a = CDR(a))
				if (CONSP(CAR(a)))
					weak_walk(lock, CAR(a), fenv, ch, depth + 1);
		} else
			weak_walk_list(lock, a, fenv, ch, depth + 1);
		return;
	}
	m = mexpand(form, fenv);
	if (m != form) {
		weak_walk(lock, m, fenv, ch, depth + 1);
		return;
	}
	if (!strcmp(n, "FUNCALL") && CONSP(a) && CONSP(CAR(a)) && CAR(CAR(a)) == S_FUNCTION &&
	    SYMBOLP(car(CDR(CAR(a))))) {
		op = car(CDR(CAR(a)));
		a = CDR(a);
	}
	if (host_entry(op) != ABSENT) {
		L f;
		const char *role = weak_lock_role(lock, op);
		if (role)
			ctil_error(form, "a section that runs without the lock %s %s, by %s (through %s)", SYM_NAME(lock),
				   role, SYM_NAME(op), weak_chain(ch));
		for (f = core_value("*CTIL-LOCK-FREE-HOSTS*"); CONSP(f); f = CDR(f))
			if (CAR(f) == op)
				break;
		if (!CONSP(f))
			ctil_error(form, "a section that runs without the lock %s calls the host function %s, which no "
					 "LOCK-FREE-HOSTS lists (through %s): only inside STRONGLY",
				   SYM_NAME(lock), SYM_NAME(op), weak_chain(ch));
	} else if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN)
		weak_walk_fn(lock, op, ch, depth);
	weak_walk_list(lock, a, fenv, ch, depth + 1);
}

/* (weak-section (LOCK) form else): the macro gives FORM where the build
 * weakens LOCK and ELSE elsewhere; here FORM is checked before it is lowered */
static cv lw_weak_section(fctx *c, L form, int want)
{
	L lock = car(car(CDR(form))), body = car(CDR(CDR(form)));
	L weakened = sym_in("CORE", "LOCK-WEAKENED-P");
	if (weakened == ABSENT ||
	    eval(list3(weakened, list2(S_QUOTE, lock), list2(S_QUOTE, form)), NIL, NIL) == NIL)
		return lw(c, car(CDR(CDR(CDR(form)))), want);
	if (memo_get(form, 7) == ABSENT) {
		wchain here;
		here.fn = c->sp->sym;
		here.up = NULL;
		weak_walk(lock, body, c->fenv, &here, 0);
		memo_put(form, 7, T);
	}
	return lw(c, body, want);
}

/* ---- independent loops: workers and lanes (docs/ctil.md, "Independent loops") ---------------------------
 *
 * (dotimes (i n) (declare (independent)) body): the description says that no iteration reads what another
 * writes, and that the body leaves only by its end. The planner maps such a loop onto the host:
 *
 *   lanes    a leaf body (no loop, no call of a Lisp function or a host function: arithmetic, arrays,
 *            slots) is one C loop that the C compiler is told to vectorise without a dependence check
 *            (CTIL_LANES, ctilrt.h: clang's vectorize(assume_safety), GCC's ivdep): the host's vector width
 *            from the build's -march (AVX2: 8 lanes of 32 bits, SSE2: 4, NEON: 4)
 *   workers  the outermost other one: the body becomes a C function of (context, i), the context a struct
 *            of the outer variables it reads, by value; the resolute's workers run the iterations
 *            (CTIL_PAR_FOR: the unix resolute's pool; without one, a C loop). (par-worker) in the body is
 *            the worker's number, below +par-workers-max+, for the state each worker keeps of its own
 *   serial   a non-leaf one inside another (lexically): the ordinary loop
 *
 * The body may not assign an outer variable (a copy would take the write) or leave the loop: both are
 * refused with the form. CTIL_INDEPENDENT=serial|workers|lanes|all (default all) limits the plans, to
 * measure each (the speed of a plan against the ordinary loop). */

static int pg_member(L x, L list);
static int pg_exits(L form, L fenv, L blocks, L tags, int depth);

static int indep_depth;      /* independent loops around the form being lowered, in this function */
static sbuf *par_out;        /* the outlined functions of the spec being lowered */
static int par_count;        /* outlined functions of the spec being lowered */

static int indep_decl(L body)
{
	L decls = NIL, d, s;
	parse_body(body, &decls, NULL);
	for (d = decls; CONSP(d); d = CDR(d))
		for (s = CDR(CAR(d)); CONSP(s); s = CDR(s))
			if (CONSP(CAR(s)) && sym_is(CAR(CAR(s)), "INDEPENDENT"))
				return 1;
	return 0;
}

static int indep_allows(const char *plan)
{
	const char *e = getenv("CTIL_INDEPENDENT");
	if (!e || !*e || !strcmp(e, "all"))
		return 1;
	return !strcmp(e, plan);
}

/* 1 when FORM has no loop and calls no Lisp function and no host function (a lanes body) */
static int indep_leaf(L form, L fenv, int depth)
{
	L op, a, m, p;
	const char *n;
	if (!CONSP(form))
		return 1;
	if (depth > 4000)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 0;
	n = SYM_NAME(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return 1;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (!strcmp(n, "TAGBODY") || !strcmp(n, "GO"))
			return 0;
		if (!strcmp(n, "MACROLET")) {
			fenv = fenv_add_macrolet(car(a), fenv);
			a = cdr(a);
		} else if (!strcmp(n, "LET") || !strcmp(n, "LET*")) {
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && !indep_leaf(car(CDR(CAR(p))), fenv, depth + 1))
					return 0;
			a = cdr(a);
		} else if (!strcmp(n, "BLOCK") || !strcmp(n, "RETURN-FROM"))
			a = cdr(a);
		for (p = a; CONSP(p); p = CDR(p))
			if (!indep_leaf(CAR(p), fenv, depth + 1))
				return 0;
		return 1;
	}
	m = mexpand(form, fenv);
	if (m != form)
		return indep_leaf(m, fenv, depth + 1);
	if (host_entry(op) != ABSENT)
		return 0;
	/* the CL functions the prelude defines (AREF, LOGAND...) are lowered in place */
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN && SYM_HOME(op) != pkg_cl) {
		if (getenv("CTIL_INDEP_DEBUG"))
			fprintf(stderr, "ctil: not a leaf: calls %s\n", SYM_NAME(op));
		return 0;
	}
	for (p = a; CONSP(p); p = CDR(p))
		if (!indep_leaf(CAR(p), fenv, depth + 1))
			return 0;
	return 1;
}

/* every symbol in FORM, once, into *SYMS */
static void indep_syms(L form, L *syms, int depth)
{
	if (depth > 4000)
		return;
	if (SYMBOLP(form) && form != NIL && form != T) {
		if (!pg_member(form, *syms))
			*syms = cons(form, *syms);
		return;
	}
	for (; CONSP(form); form = CDR(form))
		indep_syms(CAR(form), syms, depth + 1);
}

/* the first outer variable that FORM assigns (SETQ, SETF, INCF, DECF, PUSH, POP of a symbol in CAPT), or NIL */
static L indep_assigns(L form, L capt, int depth)
{
	L op, p, r;
	if (!CONSP(form) || depth > 4000)
		return NIL;
	op = CAR(form);
	if (op == S_QUOTE)
		return NIL;
	if (SYMBOLP(op) && (sym_is(op, "SETQ") || sym_is(op, "SETF") || sym_is(op, "PSETQ") || sym_is(op, "PSETF"))) {
		for (p = CDR(form); CONSP(p); p = cdr(CDR(p)))
			if (SYMBOLP(CAR(p)) && pg_member(CAR(p), capt))
				return CAR(p);
	} else if (SYMBOLP(op) && (sym_is(op, "INCF") || sym_is(op, "DECF") || sym_is(op, "POP"))) {
		if (SYMBOLP(car(CDR(form))) && pg_member(car(CDR(form)), capt))
			return car(CDR(form));
	} else if (SYMBOLP(op) && sym_is(op, "PUSH")) {
		if (SYMBOLP(car(CDR(CDR(form)))) && pg_member(car(CDR(CDR(form))), capt))
			return car(CDR(CDR(form)));
	}
	for (p = form; CONSP(p); p = CDR(p))
		if ((r = indep_assigns(CAR(p), capt, depth + 1)) != NIL)
			return r;
	return NIL;
}

static cv lw_independent(fctx *c, L form, int want)
{
	L spec = car(CDR(form)), lvar = car(spec), count = car(CDR(spec)), result = car(cdr(CDR(spec)));
	L body = parse_body(CDR(CDR(form)), NULL, NULL);
	int leaf = indep_leaf(cons(intern("PROGN"), body), c->fenv, 0);
	const char *plan = leaf ? "lanes" : indep_depth == 0 ? "workers" : "serial";
	lt *it = lt_int(0, 32);
	L capt = NIL;
	cv n;
	char *nv, *ivn;
	if (!SYMBOLP(lvar) || lvar == NIL)
		ctil_error(form, "an independent DOTIMES needs a variable");
	if (pg_exits(cons(intern("PROGN"), body), c->fenv, NIL, NIL, 0))
		ctil_error(form, "an independent loop's body leaves it (RETURN-FROM or GO out of it): its iterations are "
				 "not independent (docs/ctil.md, \"Independent loops\")");
	{
		/* the outer variables the body names; it may assign none, in any plan (a copy in a worker, a
		 * carried value in lanes) */
		L syms = NIL, bad;
		var *v;
		indep_syms(body, &syms, 0);
		for (v = c->vars; v; v = v->next) {
			var *w;
			int shadowed = 0;
			for (w = c->vars; w != v; w = w->next)
				if (w->sym == v->sym)
					shadowed = 1;
			if (!shadowed && pg_member(v->sym, syms) && v->sym != lvar)
				capt = cons(v->sym, capt);
		}
		if ((bad = indep_assigns(cons(intern("PROGN"), body), capt, 0)) != NIL)
			ctil_error(form, "an independent loop assigns the outer variable %s: each worker would change "
					 "a copy (docs/ctil.md, \"Independent loops\")", SYM_NAME(bad));
	}
	if (!indep_allows(plan))
		plan = "serial";
	n = lw(c, count, 1);
	if (!is_int(n))
		ctil_error(form, "the count of an independent DOTIMES is not an integer");
	nv = newtmp(c, "pn");
	emit(c, "uint32_t %s = (uint32_t)(%s);", nv, conv(c, n, it, form));
	{
		/* the variable as wide as the count (the prelude's (%below n)), so that ctil proves what it can */
		iv kk;
		int b = 32;
		if (const_int(c, count, &kk) && !iv_negp(kk))
			b = iv_length(kk) ? (int)iv_length(kk) : 1;
		else if (n.t->k == LT_INT)
			b = n.t->sgn ? (n.t->bits > 1 ? n.t->bits - 1 : 1) : n.t->bits;
		if (b < 32)
			it = lt_int(0, b);
	}
	if (!strcmp(plan, "workers")) {
		var *v, *iv2;
		fctx c2;
		sbuf fb = {0, 0, 0}, sb = {0, 0, 0}, *save_par = par_out;
		char *sname, *fname, *ctx;
		int k = ++par_count;
		sname = fmt("%s_par%d", c->sp->cname, k);
		fname = fmt("%s_parfn%d", c->sp->cname, k);
		ctx = newtmp(c, "pc");
		sb_printf(&sb, "struct %s {", sname);
		emit(c, "struct %s %s;", sname, ctx);
		memset(&c2, 0, sizeof c2);
		c2.out = &fb;
		c2.ind = 1;
		c2.sp = c->sp;
		c2.fenv = c->fenv;
		c2.vars = c->vars;
		c2.tmp = c->tmp;
		for (v = c->vars; v; v = v->next) {
			var *w;
			int shadowed = 0;
			for (w = c->vars; w != v; w = w->next)
				if (w->sym == v->sym)
					shadowed = 1;
			if (shadowed || !pg_member(v->sym, capt) || !strcmp(lt_ctype(v->t), "void"))
				continue;
			sb_printf(&sb, " %s %s;", lt_ctype(v->t), v->c);
			emit(c, "%s.%s = %s;", ctx, v->c, v->c);
			emit(&c2, "%s %s = x_->%s;", lt_ctype(v->t), v->c, v->c);
		}
		sb_printf(&sb, " int unused_; };\n");
		iv2 = bind_local(&c2, lvar, it, 1, form);
		emit(&c2, "%s %s = (%s)i_;", lt_ctype(it), iv2->c, lt_ctype(it));
		indep_depth++;
		(void)lw_progn(&c2, body, 0);
		indep_depth--;
		c->tmp = c2.tmp;
		c->changed |= c2.changed;
		par_out = save_par;
		if (par_out) {
			sb_add(par_out, sb.p);
			sb_printf(par_out, "static void %s(void *p_, uint32_t i_)\n{\n\tstruct %s *x_ = p_;\n", fname, sname);
			sb_add(par_out, fb.p ? fb.p : "");
			sb_add(par_out, "\t(void)x_;\n}\n\n");
		}
		free(fb.p);
		free(sb.p);
		emit(c, "CTIL_PAR_FOR(%s, &%s, %s);", fname, ctx, nv);
	} else {
		var *saved = c->vars, *lv;
		ivn = newtmp(c, "pi");
		if (!strcmp(plan, "lanes"))
			emit(c, "CTIL_LANES");
		emit(c, "for (uint32_t %s = 0; %s < %s; %s++) {", ivn, ivn, nv, ivn);
		c->ind++;
		lv = bind_local(c, lvar, it, 1, form);
		emit(c, "%s %s = (%s)%s;", lt_ctype(it), lv->c, lt_ctype(it), ivn);
		indep_depth++;
		(void)lw_progn(c, body, 0);
		indep_depth--;
		c->ind--;
		c->vars = saved;
		emit(c, "}");
	}
	if (result != NIL)
		return lw(c, result, want);
	return CV("0", lt_k(LT_NIL));
}

/* ---- the loops that open a paged function's scope (DEFINE-PAGED) -------------------------------------- */

static int pg_walk(L form, L fenv, L *calls, int depth);

static int pg_walk_list(L forms, L fenv, L *calls, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (pg_walk(CAR(forms), fenv, calls, depth))
			return 1;
	return 0;
}

static L pg_fns = ABSENT; /* function -> 1 stores (or not known), 0 stores nothing; T while walked */

static int pg_member(L x, L list)
{
	for (; CONSP(list); list = CDR(list))
		if (CAR(list) == x)
			return 1;
	return 0;
}

/* 1 when FORM may store into memory: a global's SETQ, a slot's or an element's store, a byte copy, a host
 * function that STORELESS-HOSTS does not list, a function that does so; the paged functions it calls (their
 * own effects are declared skippable) are added to *CALLS */
static int pg_walk(L form, L fenv, L *calls, int depth)
{
	L op, a, m, f;
	const char *n;
	int pa, pb, found;
	if (!CONSP(form))
		return 0;
	if (depth > 4000)
		return 1;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return pg_walk_list(form, fenv, calls, depth + 1);
	n = SYM_NAME(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || !strcmp(n, "GO") || !strcmp(n, "%SLOT-OFFSET") ||
	    !strcmp(n, "%ENTRY-ADDRESS") || !strcmp(n, "LOAD-TIME-VALUE"))
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (!strcmp(n, "LET") || !strcmp(n, "LET*")) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)) && pg_walk(car(CDR(CAR(b))), fenv, calls, depth + 1))
					return 1;
			return pg_walk_list(cdr(a), fenv, calls, depth + 1);
		}
		if (!strcmp(n, "SETQ")) {
			for (; CONSP(a); a = cdr(CDR(a))) {
				if (!SYMBOLP(CAR(a)) || (SYM_FLAGS(CAR(a)) & SF_SPECIAL))
					return 1;
				if (pg_walk(car(CDR(a)), fenv, calls, depth + 1))
					return 1;
			}
			return 0;
		}
		if (!strcmp(n, "MACROLET"))
			return pg_walk_list(cdr(a), fenv_add_macrolet(car(a), fenv), calls, depth + 1);
		if (!strcmp(n, "BLOCK") || !strcmp(n, "RETURN-FROM") || !strcmp(n, "THE") || !strcmp(n, "EVAL-WHEN") ||
		    !strcmp(n, "MULTIPLE-VALUE-BIND"))
			return pg_walk_list(cdr(a), fenv, calls, depth + 1);
		if (!strcmp(n, "TAGBODY")) {
			for (; CONSP(a); a = CDR(a))
				if (CONSP(CAR(a)) && pg_walk(CAR(a), fenv, calls, depth + 1))
					return 1;
			return 0;
		}
		return pg_walk_list(a, fenv, calls, depth + 1);
	}
	m = mexpand(form, fenv);
	if (m != form)
		return pg_walk(m, fenv, calls, depth + 1);
	if (!strcmp(n, "%STRUCT-SET") || !strcmp(n, "%SET-SVREF") || !strcmp(n, "%BE-SCATTER") ||
	    !strcmp(n, "%MEM-GET") || !strcmp(n, "%MEM-PUT"))
		return 1;
	if (!strcmp(n, "FUNCALL")) {
		L fn = car(a);
		if (!CONSP(fn) || (CAR(fn) != S_FUNCTION && CAR(fn) != S_QUOTE) || !SYMBOLP(car(CDR(fn))))
			return 1;
		op = car(CDR(fn));
		if (!strncmp(SYM_NAME(op), "(SETF ", 6))
			return 1;
		a = CDR(a);
	}
	if (pg_info(op, &pa, &pb)) {
		if (!pg_member(op, *calls))
			*calls = cons(op, *calls);
		return pg_walk_list(a, fenv, calls, depth + 1);
	}
	if (host_entry(op) != ABSENT) {
		if (!pg_member(op, core_value("*CTIL-STORELESS-HOSTS*")))
			return 1;
	} else if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		L r, fn = SYM_FN(op), mine = NIL;
		if (pg_fns == ABSENT) {
			pg_fns = mk_hash(0);
			gc_root(&pg_fns);
		}
		r = hash_get(pg_fns, op, &found);
		if (found && r == T)
			return 1; /* recursion: not known */
		if (!found) {
			int w;
			hash_put(pg_fns, op, T);
			w = pg_walk_list(parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), &mine, depth + 1);
			r = cons(w ? T : NIL, mine);
			hash_put(pg_fns, op, r);
		}
		if (CAR(r) != NIL)
			return 1;
		for (f = CDR(r); CONSP(f); f = CDR(f))
			if (!pg_member(CAR(f), *calls))
				*calls = cons(CAR(f), *calls);
	}
	return pg_walk_list(a, fenv, calls, depth + 1);
}

/* 1 when FORM leaves itself by a RETURN-FROM or GO to a block or tag that it does not make */
static int pg_exits(L form, L fenv, L blocks, L tags, int depth)
{
	L op, a, m, p;
	const char *n;
	if (!CONSP(form))
		return 0;
	if (depth > 4000)
		return 1;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op)) {
		for (p = form; CONSP(p); p = CDR(p))
			if (pg_exits(CAR(p), fenv, blocks, tags, depth + 1))
				return 1;
		return 0;
	}
	n = SYM_NAME(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (!strcmp(n, "GO"))
			return !pg_member(car(a), tags);
		if (!strcmp(n, "RETURN-FROM")) {
			if (!pg_member(car(a), blocks))
				return 1;
			a = cdr(a);
		} else if (!strcmp(n, "BLOCK")) {
			blocks = cons(car(a), blocks);
			a = cdr(a);
		} else if (!strcmp(n, "TAGBODY")) {
			for (p = a; CONSP(p); p = CDR(p))
				if (!CONSP(CAR(p)))
					tags = cons(CAR(p), tags);
		} else if (!strcmp(n, "MACROLET")) {
			fenv = fenv_add_macrolet(car(a), fenv);
			a = cdr(a);
		} else if (!strcmp(n, "LET") || !strcmp(n, "LET*")) {
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && pg_exits(car(CDR(CAR(p))), fenv, blocks, tags, depth + 1))
					return 1;
			a = cdr(a);
		}
		for (p = a; CONSP(p); p = CDR(p))
			if (pg_exits(CAR(p), fenv, blocks, tags, depth + 1))
				return 1;
		return 0;
	}
	m = mexpand(form, fenv);
	if (m != form)
		return pg_exits(m, fenv, blocks, tags, depth + 1);
	for (p = a; CONSP(p); p = CDR(p))
		if (pg_exits(CAR(p), fenv, blocks, tags, depth + 1))
			return 1;
	return 0;
}

static L pg_inner = ABSENT; /* the DOTIMES a %PAGED-SCOPE is lowering: not wrapped again */

/* (dotimes ...) -> (%paged-scope (FN...) (dotimes ...)) when it stores nothing, leaves only by its end and
 * calls paged functions FN...; ABSENT otherwise */
static L paged_scope_rewrite(fctx *c, L form)
{
	L calls = NIL, r;
	if (form == pg_inner) {
		pg_inner = ABSENT;
		return ABSENT;
	}
	if ((r = memo_get(form, 10)) != ABSENT)
		return r == NIL ? ABSENT : r;
	if (list_length(car(CDR(form))) > 2 || pg_exits(form, c->fenv, NIL, NIL, 0) ||
	    pg_walk(form, c->fenv, &calls, 0) || calls == NIL) {
		memo_put(form, 10, NIL);
		return ABSENT;
	}
	r = list3(cl_sym("%PAGED-SCOPE"), calls, form);
	memo_put(form, 10, r);
	return r;
}

static cv lw_prim(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form), a = CDR(form);
	const char *n;
	*handled = 1;
	if (!SYMBOLP(op)) {
		*handled = 0;
		return CV(NULL, NULL);
	}
	n = SYM_NAME(op);
	if (op == s_ieee_dir && s_ieee_dir != ABSENT)
		return lw_ieee_dir(c, form);
	/* the number of the worker that runs an independent loop's iteration (lw_independent); 0 outside */
	if (core_sym(op, "PAR-WORKER") && a == NIL)
		return CV("CTIL_PAR_WORKER()", lt_int(0, 5));
	/* local macros (macrolet) shadow everything below */
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (op == S_QUOTE) {
			L x = car(a);
			if (INTP(x) || KIND(x) == K_FLT)
				return lw(c, x, want);
			if (x == NIL)
				return CV("0", lt_k(LT_NIL));
			if (x == T)
				return CV("1", lt_k(LT_BOOL));
			ctil_error(form, "quoted %s has no runtime representation", print_to_string(x, 1));
		}
		if (!strcmp(n, "IF"))
			return lw_if(c, form, want);
		if (!strcmp(n, "PROGN"))
			return lw_progn(c, a, want);
		if (!strcmp(n, "LET"))
			return lw_let(c, form, 0);
		if (!strcmp(n, "LET*"))
			return lw_let(c, form, 1);
		if (!strcmp(n, "SETQ"))
			return lw_setq(c, form);
		if (!strcmp(n, "BLOCK"))
			return lw_block(c, form, want);
		if (!strcmp(n, "RETURN-FROM"))
			return lw_return_from(c, form);
		if (!strcmp(n, "TAGBODY"))
			return lw_tagbody(c, form);
		if (!strcmp(n, "GO"))
			return lw_go(c, form);
		if (!strcmp(n, "LOCALLY"))
			return lw_progn(c, parse_body(a, NULL, NULL), want);
		if (!strcmp(n, "EVAL-WHEN"))
			return lw_progn(c, CDR(a), want);
		if (!strcmp(n, "THE")) {
			lt *t = lt_parse(car(a), form);
			if (t && t->k == LT_INT)
				return lw_the_int(c, t, car(CDR(a)));
			return lw(c, car(CDR(a)), want);
		}
		if (!strcmp(n, "LOAD-TIME-VALUE"))
			return lw(c, eval(car(a), NIL, NIL), want);
		if (!strcmp(n, "MACROLET")) {
			L saved = c->fenv;
			cv r;
			c->fenv = fenv_add_macrolet(car(a), c->fenv);
			r = lw_progn(c, parse_body(CDR(a), NULL, NULL), want);
			c->fenv = saved;
			return r;
		}
		if (!strcmp(n, "MULTIPLE-VALUE-BIND")) {
			/* single-valued forms only: the first variable gets the value */
			L vars = car(a);
			if (memo_get(form, 2) != ABSENT)
				return lw(c, memo_get(form, 2), want);
			L f2 = list3(intern("LET"), list1(list2(car(vars), car(CDR(a)))), NIL);
			L rest = NIL, v;
			for (v = cdr(vars); CONSP(v); v = CDR(v))
				rest = cons(list2(CAR(v), NIL), rest);
			if (rest != NIL)
				ctil_error(form, "MULTIPLE-VALUE-BIND of more than one value is not supported at run time yet");
			CDR(CDR(f2)) = CDR(CDR(a));
			OBJ_FILE(f2) = OBJ_FILE(form);
			OBJ_LINE(f2) = OBJ_LINE(form);
			memo_put(form, 2, f2);
			return lw(c, f2, want);
		}
		ctil_error(form, "%s is not supported at run time", n);
	}
	if (SYM_FLAGS(op) & SF_MACRO) {
		/* a loop gathering bytes big-endian becomes one load (be_gather_rewrite) */
		if (!strcmp(n, "DOTIMES") && SYM_HOME(op) == pkg_cl) {
			L r;
			if (indep_decl(CDR(CDR(form))))
				return lw_independent(c, form, want);
			r = be_gather_rewrite(c, form);
			if (r == ABSENT)
				r = be_scatter_rewrite(c, form);
			if (r == ABSENT)
				r = byte_copy_rewrite(c, form);
			if (r == ABSENT)
				r = paged_scope_rewrite(c, form);
			if (r != ABSENT)
				return lw(c, r, want);
		}
		/* integer CASE becomes a C switch */
		if (!strcmp(n, "CASE") && SYM_HOME(op) == pkg_cl && case_lowerable(form))
			return lw_case(c, form, want);
		/* CORE's IEEE primitives on the host's floats where they can be */
		if (SYM_HOME(op) && !strcmp(SYM_HOME(op)->name, "CORE")) {
			int ieee = 0;
			cv r = lw_ieee(c, form, &ieee);
			if (ieee)
				return r;
		}
		if (core_sym(op, "WEAK-SECTION"))
			return lw_weak_section(c, form, want);
		/* a macro that is also one of our primitives is never expanded: the
		 * primitive table below lists functions only */
		*handled = 0;
		return CV(NULL, NULL);
	}
	if (!strcmp(n, "+"))
		return lw_int_nary(c, form, AR_ADD);
	if (!strcmp(n, "-"))
		return lw_int_nary(c, form, AR_SUB);
	if (!strcmp(n, "*"))
		return lw_int_nary(c, form, AR_MUL);
	if (!strcmp(n, "/")) {
		int cnt;
		cv *v = lw_args(c, a, &cnt);
		return flt_arith(v, cnt, '/', form);
	}
	if (!strcmp(n, "1+"))
		return lw(c, list3(intern("+"), car(a), mk_int64(1)), want);
	if (!strcmp(n, "1-"))
		return lw(c, list3(intern("-"), car(a), mk_int64(1)), want);
	if (!strcmp(n, "LOGAND") || !strcmp(n, "LOGIOR") || !strcmp(n, "LOGXOR")) {
		int cnt, i;
		cv *v;
		char o = n[3] == 'A' ? '&' : n[3] == 'I' ? '|' : '^';
		cv r;
		/* (logand MASK e): e is needed modulo 2^(integer-length MASK) */
		if (o == '&' && list_length(a) == 2) {
			iv m;
			L other = ABSENT;
			if (const_int(c, car(a), &m))
				other = car(CDR(a));
			else if (const_int(c, car(CDR(a)), &m))
				other = car(a);
			if (other != ABSENT && !iv_negp(m) && iv_length(m) <= 64) {
				int len = iv_length(m);
				char *e = lw_mod(c, other, len ? len : 1);
				return CV(fmt("(%s & %s)", e, u64_lit(iv_lo(m))), lt_int(0, len));
			}
		}
		v = lw_args(c, a, &cnt);
		if (cnt == 0)
			return o == '&' ? CV("INT64_C(-1)", lt_int(1, 1)) : CV("UINT64_C(0)", lt_int(0, 1));
		r = need_int(v[0], form);
		for (i = 1; i < cnt; i++)
			r = logop(o, r, v[i], form);
		return r;
	}
	if (!strcmp(n, "LOGNOT")) {
		cv v = need_int(lw(c, car(a), 1), form);
		if (is_wide(v) || (!v.t->sgn && v.t->bits >= 64)) {
			int w = wcls(v) == 256 ? 256 : 128;
			if (!v.t->sgn && v.t->bits >= w) /* exact when below 2^(w-1) */
				return CV(fmt("%s(%s(%s, %s))", WN(w, PFX "not128"), WN(w, PFX "u2s128"), v.e, where(form)), lt_int(1, w));
			return CV(fmt("%s(%s)", WN(w, PFX "not128"), tow(v, w)), lt_int(1, v.t->sgn ? v.t->bits : v.t->bits + 1));
		}
		if (v.t->sgn)
			return CV(fmt("(~(int64_t)(%s))", v.e), v.t);
		return CV(fmt("((int64_t)~(uint64_t)(%s))", v.e), lt_int(1, v.t->bits + 1));
	}
	if (!strcmp(n, "ASH")) {
		cv x = need_int(lw(c, car(a), 1), form);
		int k;
		int wx = wcls(x) == 256 ? 256 : 128;
		if (const_small(c, car(CDR(a)), &k) && (is_wide(x) || x.t->bits + k > 64) && k >= 0 && x.t->bits + k > wx) {
			/* the exact result may not fit 128 (a 256-bit x: 256) bits: checked */
			if (x.t->sgn)
				return CV(fmt("%s(%s, %d, %s)", WN(wx, PFX "shl128s_chk"), tow(x, wx), k, where(form)),
					  lt_int(1, wx));
			return CV(fmt("%s(%s, %d, %d, %s)", WN(wx, PFX "shl128_chk"), tow(x, wx), k, wx, where(form)),
				  lt_int(0, wx));
		}
		if (const_small(c, car(CDR(a)), &k) && (is_wide(x) || (x.t->bits + k > 64 && x.t->bits + k <= 128))) {
			int bits = x.t->bits + k, sg = x.t->sgn;
			char *e;
			if (bits < 1)
				bits = 1;
			e = k >= 0 ? fmt("%s(%s, %d)", WN(wx, PFX "shl128"), tow(x, wx), k)
			    : fmt("%s(%s, %d)", WN(wx, sg ? PFX "sar128" : PFX "shr128"), tow(x, wx), -k);
			if (bits <= 64)
				return CV(sg ? fmt("((int64_t)%s(%s))", LO64(wx), e) : fmt("%s(%s)", LO64(wx), e), lt_int(sg, bits));
			if (bits <= 128 && wx == 256) /* a 256-bit value shifted right into 128 bits */
				e = fmt(PFX "lo128_256(%s)", e);
			return CV(e, lt_int(sg, bits));
		}
		if (is_wide(x)) {
			/* a wide value shifted by a variable count: right shifts are
			 * exact, left shifts checked to stay within its class */
			cv kv = need_int(lw(c, car(CDR(a)), 1), form);
			char *t = newtmp(c, "k");
			x = materialise(c, x);
			emit(c, "int64_t %s = (int64_t)(%s);", t, kv.t->sgn ? cnt64(kv, form) : to_dom(kv, 1, form));
			if (x.t->sgn)
				return CV(fmt("(%s <= 0 ? %s(%s, (uint64_t)-%s) : %s(%s, (uint64_t)%s, %s))", t, WN(wx, PFX "sar128"),
					      x.e, t, WN(wx, PFX "shl128s_chk"), x.e, t, where(form)),
					  lt_int(1, wx));
			return CV(fmt("(%s <= 0 ? %s(%s, (uint64_t)-%s) : %s(%s, (uint64_t)%s, %d, %s))", t, WN(wx, PFX "shr128"),
				      x.e, t, WN(wx, PFX "shl128_chk"), x.e, t, x.t->bits, where(form)),
				  lt_int(x.t->sgn, wx));
		}
		if (const_small(c, car(CDR(a)), &k)) {
			if (k >= 0) {
				int bits = x.t->bits + k;
				if (bits <= 64 || (!x.t->sgn && bits <= 64))
					return CV(fmt("((%s)((uint64_t)(%s) << %d))", dom(x.t->sgn), x.e, k), lt_int(x.t->sgn, bits));
				return CV(fmt("%s((%s)(%s), %d, %s)", x.t->sgn ? PFX "ash_s" : PFX "ash_u", dom(x.t->sgn), x.e, k,
					      where(form)),
					  lt_int(x.t->sgn, 64));
			}
			if (x.t->sgn)
				return CV(fmt(PFX "sar((int64_t)(%s), %d)", x.e, -k), lt_int(1, x.t->bits + k < 1 ? 1 : x.t->bits + k));
			return CV(fmt(PFX "shr((uint64_t)(%s), %d)", x.e, -k), lt_int(0, x.t->bits + k < 1 ? 1 : x.t->bits + k));
		}
		{
			/* a run-time count of known unsigned width b shifts left by at
			 * most 2^b - 1: the result width is bounded */
			cv kv = need_int(lw(c, car(CDR(a)), 1), form);
			char *t;
			if (!kv.t->sgn && kv.t->bits <= 7 && !is_wide(x)) {
				int maxsh = (1 << kv.t->bits) - 1, bits = x.t->bits + maxsh;
				if (bits <= 64 && !x.t->sgn)
					return CV(fmt("((uint64_t)(%s) << (uint64_t)(%s))", x.e, kv.e), lt_int(0, bits));
				if (bits <= 64)
					return CV(fmt("((int64_t)((uint64_t)(int64_t)(%s) << (uint64_t)(%s)))", x.e, kv.e), lt_int(1, bits));
				if (bits <= 128)
					return CV(fmt(PFX "shl128(%s, (uint64_t)(%s))", to128(x), kv.e), lt_int(x.t->sgn, bits));
			}
			/* otherwise the exact result may need up to 128 bits */
			t = newtmp(c, "k");
			x = materialise(c, x);
			emit(c, "int64_t %s = (int64_t)(%s);", t, kv.t->sgn ? cnt64(kv, form) : to_dom(kv, 1, form));
			if (x.t->sgn)
				return CV(fmt("(%s <= 0 ? " PFX "sar128(%s, (uint64_t)-%s) : " PFX "shl128s_chk(%s, (uint64_t)%s, %s))", t,
					      to128(x), t, to128(x), t, where(form)),
					  lt_int(1, 128));
			return CV(fmt("(%s <= 0 ? " PFX "shr128(%s, (uint64_t)-%s) : " PFX "shl128_chk(%s, (uint64_t)%s, 128, %s))", t,
				      to128(x), t, to128(x), t, where(form)),
				  lt_int(x.t->sgn, 128));
		}
		{
			cv kv = need_int(lw(c, car(CDR(a)), 1), form);
			kv.e = cnt64(kv, form);
			return CV(fmt("%s((%s)(%s), (int64_t)(%s), %s)", x.t->sgn ? PFX "ash_s" : PFX "ash_u", dom(x.t->sgn),
				      x.e, kv.e, where(form)),
				  lt_int(x.t->sgn, 64));
		}
	}
	if (!strcmp(n, "LDB")) {
		int s, p;
		if (const_bytespec(c, car(a), &s, &p) && (p < 0 || s < 0))
			return CV(fmt("(" PFX "trap(\"negative byte specifier\", %s), UINT64_C(0))", where(form)), lt_int(0, 1));
		if (const_bytespec(c, car(a), &s, &p) && s <= 64) {
			char *e = lw_mod(c, form, s);
			return CV(s < 64 ? fmt("(%s & %s)", e, mask_lit(s)) : e, lt_int(0, s));
		}
		if (const_bytespec(c, car(a), &s, &p) && s <= 256) {
			int w = ncls(s);
			char *e = lw_modw(c, form, s);
			return CV(s < w ? fmt("%s(%s, %d)", WN(w, PFX "low128"), e, s) : e, lt_int(0, s));
		}
		{
			/* (ldb (byte s p) x) with a variable position */
			L bs = mexpand(car(a), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), "BYTE") && const_small(c, car(CDR(bs)), &s) && s <= 64) {
				cv pv = need_int(lw(c, car(CDR(CDR(bs))), 1), form);
				cv xv = need_int(lw(c, car(CDR(a)), 1), form);
				pv.e = cnt64(pv, form);
				char *sh = is_wide(xv) ? fmt("%s(%s(%s, (uint64_t)(%s)))", LO64(wcls(xv)),
							     WN(wcls(xv), xv.t->sgn ? PFX "sar128" : PFX "shr128"), xv.e, pv.e)
					   : xv.t->sgn ? fmt("(uint64_t)" PFX "sar((int64_t)(%s), (uint64_t)(%s))", xv.e, pv.e)
						     : fmt(PFX "shr((uint64_t)(%s), (uint64_t)(%s))", xv.e, pv.e);
				return CV(fmt("(%s & %s)", sh, mask_lit(s)), lt_int(0, s));
			}
		}
		{
			/* (ldb (byte s p) x) with a run-time size */
			L bs = mexpand(car(a), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), "BYTE")) {
				cv sv = need_int(lw(c, car(CDR(bs)), 1), form);
				cv pv, xv;
				sv = materialise(c, sv);
				pv = need_int(lw(c, car(CDR(CDR(bs))), 1), form);
				pv = materialise(c, pv);
				xv = need_int(lw(c, car(CDR(a)), 1), form);
				sv.e = cnt64(sv, form);
				pv.e = cnt64(pv, form);
				if (!xv.t->sgn) {
					int w = wcls(xv);
					char *size = sv.e;
					if (sv.t->sgn || sv.t->bits >= iv_length(iv_from_i64(w)))
						size = fmt("((uint64_t)(%s) > %d ? %d : (uint64_t)(%s))", sv.e, w, w, sv.e);
					if (is_wide(xv))
						return CV(fmt("%s(%s(%s, (uint64_t)(%s)), (unsigned)(%s))",
							      WN(w, PFX "low128"), WN(w, PFX "shr128"), xv.e, pv.e, size),
							  lt_int(0, xv.t->bits));
					return CV(fmt("(" PFX "shr((uint64_t)(%s), (uint64_t)(%s)) & " PFX "mask((unsigned)(%s)))",
						      xv.e, pv.e, size), lt_int(0, xv.t->bits));
				}
				if (is_wide(xv))
					return CV(fmt("%s(%s, (uint64_t)(%s), (uint64_t)(%s), %s)", WN(wcls(xv), PFX "ldb_s128"), xv.e, sv.e,
						      pv.e, where(form)),
						  lt_int(0, wcls(xv)));
				return CV(fmt(PFX "ldb_s((int64_t)(%s), (uint64_t)(%s), (uint64_t)(%s), %s)", xv.e, sv.e, pv.e, where(form)),
					  lt_int(0, 64));
			}
		}
		ctil_error(form, "LDB needs a byte specifier");
	}
	if (!strcmp(n, "DPB")) {
		int s, p;
		if (const_bytespec(c, car(CDR(a)), &s, &p) && (p < 0 || s < 0))
			return CV(fmt("(" PFX "trap(\"negative byte specifier\", %s), UINT64_C(0))", where(form)), lt_int(0, 1));
		if (const_bytespec(c, car(CDR(a)), &s, &p) && p + s <= 256) {
			cv x0 = need_int(lw(c, car(CDR(CDR(a))), 1), form);
			if (!x0.t->sgn && (is_wide(x0) || p + s > 64)) {
				int bits = x0.t->bits > p + s ? x0.t->bits : p + s, w = ncls(bits);
				char *nw = s > 64 ? lw_modc(c, car(a), s, w) : mcvt(lw_mod(c, car(a), s), 64, w);
				return CV(fmt("%s(%s, %s, %d, %d)", WN(w, PFX "dpb128"), tow(x0, w), nw, s, p), lt_int(0, bits));
			}
			if (p + s > 64)
				ctil_error(form, "DPB beyond 64 bits into a signed value");
		}
		if (const_bytespec(c, car(CDR(a)), &s, &p) && p + s <= 64) {
			cv x = need_int(lw(c, car(CDR(CDR(a))), 1), form);
			int bits = x.t->sgn ? (sbits(x.t) > p + s + 1 ? sbits(x.t) : p + s + 1)
					    : (x.t->bits > p + s ? x.t->bits : p + s);
			char *nw = lw_mod(c, car(a), s);
			char *m = fmt("(%s << %d)", mask_lit(s), p);
			char *e = fmt("(((uint64_t)(%s) & ~%s) | ((%s << %d) & %s))", x.e, m, nw, p, m);
			if (x.t->sgn)
				e = fmt("((int64_t)%s)", e);
			return CV(e, lt_int(x.t->sgn, bits));
		}
		{
			/* constant size, run-time position */
			L bs = mexpand(car(CDR(a)), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), "BYTE") && const_small(c, car(CDR(bs)), &s) && s <= 64) {
				char *nw = lw_mod(c, car(a), s);
				cv pv, x;
				char *t = newtmp(c, "m");
				emit(c, "uint64_t %s = %s;", t, nw);
				pv = need_int(lw(c, car(CDR(CDR(bs))), 1), form);
				pv = materialise(c, pv);
				x = need_int(lw(c, car(CDR(CDR(a))), 1), form);
				if (is_wide(x) && !x.t->sgn)
					return CV(fmt("%s(%s, %s, %d, (uint64_t)(%s), %s)", WN(wcls(x), PFX "dpb128_var"), x.e, t, s,
						      cnt64(pv, form), where(form)),
						  lt_int(0, wcls(x)));
				if (is_wide(x) || x.t->sgn)
					ctil_error(form, "DPB with a run-time position into a signed value");
				return CV(fmt(PFX "dpb_var((uint64_t)(%s), %s, %d, (uint64_t)(%s), %s)", x.e, t, s, cnt64(pv, form),
					      where(form)),
					  lt_int(0, 64));
			}
		}
		{
			/* run-time size and position, into an unsigned value of at most 64 bits (BZHI's
			 * (dpb 0 (byte (- 32 n) n) dest)): checked to stay within 64 bits */
			L bs = mexpand(car(CDR(a)), c->fenv);
			if (CONSP(bs) && sym_is(CAR(bs), "BYTE")) {
				char *nw = lw_mod(c, car(a), 64);
				char *t = newtmp(c, "m");
				cv sv, pv, x;
				emit(c, "uint64_t %s = %s;", t, nw);
				sv = materialise(c, need_int(lw(c, car(CDR(bs)), 1), form));
				pv = materialise(c, need_int(lw(c, car(CDR(CDR(bs))), 1), form));
				x = need_int(lw(c, car(CDR(CDR(a))), 1), form);
				if (!is_wide(x) && !x.t->sgn)
					return CV(fmt(PFX "dpb_vs((uint64_t)(%s), %s, (uint64_t)(%s), (uint64_t)(%s), %s)", x.e, t,
						      cnt64(sv, form), cnt64(pv, form), where(form)),
						  lt_int(0, 64));
			}
		}
		ctil_error(form, "DPB needs a byte specifier of constant size");
	}
	if (!strcmp(n, "LOGBITP")) {
		int k;
		cv x;
		if (const_small(c, car(a), &k) && k >= 0) {
			x = need_int(lw(c, car(CDR(a)), 1), form);
			if (wcls(x) == 256)
				return CV(k >= 256 ? (x.t->sgn ? fmt(PFX "neg256p(%s)", x.e) : "0")
						   : fmt("(" PFX "lo64_256(" PFX "shr256(%s, %d)) & 1)", x.e, k),
					  lt_k(LT_BOOL));
			if (is_wide(x))
				return CV(k >= 128 ? (x.t->sgn ? fmt(PFX "neg128p(%s)", x.e) : "0") : k >= 64 ? fmt("((%s.hi >> %d) & 1)", x.e, k - 64) : fmt("((%s.lo >> %d) & 1)", x.e, k),
					  lt_k(LT_BOOL));
			if (k >= 64)
				return CV(x.t->sgn ? fmt("((int64_t)(%s) < 0)", x.e) : "0", lt_k(LT_BOOL));
			return CV(fmt("((((uint64_t)(%s)) >> %d) & 1)", x.e, k), lt_k(LT_BOOL));
		}
		{
			cv kv = need_int(lw(c, car(a), 1), form);
			x = need_int(lw(c, car(CDR(a)), 1), form);
			kv.e = cnt64(kv, form);
			if (is_wide(x))
				return CV(fmt("(%s(%s(%s, (uint64_t)(%s))) & 1)", LO64(wcls(x)), WN(wcls(x), x.t->sgn ? PFX "sar128" : PFX "shr128"),
					      x.e, kv.e),
					  lt_k(LT_BOOL));
			return CV(fmt("((%s ? (uint64_t)" PFX "sar((int64_t)(%s), (uint64_t)(%s)) : " PFX "shr((uint64_t)(%s), "
				      "(uint64_t)(%s))) & 1)",
				      x.t->sgn ? "1" : "0", x.e, kv.e, x.e, kv.e),
				  lt_k(LT_BOOL));
		}
	}
	if (!strcmp(n, "INTEGER-LENGTH")) {
		cv x = need_int(lw(c, car(a), 1), form);
		if (is_wide(x))
			return CV(fmt("%s(%s)", WN(wcls(x), x.t->sgn ? PFX "integer_length_s128" : PFX "integer_length128"), x.e),
				  lt_int(0, wcls(x) == 256 ? 9 : 8));
		return CV(fmt("%s(%s)", x.t->sgn ? PFX "integer_length_s" : PFX "integer_length_u", x.e), lt_int(0, 7));
	}
	if (!strcmp(n, "LOGCOUNT")) {
		cv x = need_int(lw(c, car(a), 1), form);
		if (is_wide(x))
			return CV(fmt("%s(%s)", WN(wcls(x), x.t->sgn ? PFX "logcount_s128" : PFX "logcount128"), x.e),
				  lt_int(0, wcls(x) == 256 ? 9 : 8));
		if (x.t->sgn)
			return CV(fmt(PFX "logcount((int64_t)(%s) < 0 ? ~(uint64_t)(%s) : (uint64_t)(%s))", x.e, x.e, x.e),
				  lt_int(0, 7));
		return CV(fmt(PFX "logcount(%s)", x.e), lt_int(0, 7));
	}
	if (!strcmp(n, "=") || !strcmp(n, "EQL") || !strcmp(n, "EQ")) {
		if (n[0] != '=') {
			cv x = lw(c, car(a), 1), y;
			x = materialise(c, x);
			y = lw(c, car(CDR(a)), 1);
			if ((x.t->k == LT_BOOL || x.t->k == LT_NIL) && (y.t->k == LT_BOOL || y.t->k == LT_NIL))
				return CV(fmt("(!(%s) == !(%s))", x.e, y.e), lt_k(LT_BOOL));
			if (x.t->k == LT_STRUCT && y.t->k == LT_STRUCT)
				return CV(fmt("((void *)(%s) == (void *)(%s))", x.e, y.e), lt_k(LT_BOOL));
			if (is_int(x) && is_int(y))
				return CV(cmp2(x, y, "==", form), lt_k(LT_BOOL));
			if (x.t->k == y.t->k && is_flt(x))
				return CV(fmt("(%s == %s)", x.e, y.e), lt_k(LT_BOOL));
			return CV("0", lt_k(LT_BOOL));
		}
		return lw_compare(c, form, "==");
	}
	if (!strcmp(n, "/="))
		return lw_compare(c, form, "!=");
	if (!strcmp(n, "<"))
		return lw_compare(c, form, "<");
	if (!strcmp(n, ">"))
		return lw_compare(c, form, ">");
	if (!strcmp(n, "<="))
		return lw_compare(c, form, "<=");
	if (!strcmp(n, ">="))
		return lw_compare(c, form, ">=");
	if (!strcmp(n, "ZEROP"))
		return lw(c, list3(intern("="), car(a), mk_int64(0)), want);
	if (!strcmp(n, "PLUSP"))
		return lw(c, list3(intern(">"), car(a), mk_int64(0)), want);
	if (!strcmp(n, "MINUSP"))
		return lw(c, list3(intern("<"), car(a), mk_int64(0)), want);
	if (!strcmp(n, "ODDP"))
		return lw(c, list3(intern("LOGBITP"), mk_int64(0), car(a)), want);
	if (!strcmp(n, "EVENP"))
		return lw(c, list2(intern("NOT"), list3(intern("LOGBITP"), mk_int64(0), car(a))), want);
	if (!strcmp(n, "NOT") || !strcmp(n, "NULL")) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_BOOL || x.t->k == LT_NIL)
			return CV(fmt("(!(%s))", x.e), lt_k(LT_BOOL));
		return CV("0", lt_k(LT_BOOL)); /* any other value is non-nil */
	}
	if (!strcmp(n, "MIN") || !strcmp(n, "MAX")) {
		int cnt, i;
		cv *v = lw_args(c, a, &cnt);
		cv r = materialise(c, v[0]);
		for (i = 1; i < cnt; i++) {
			cv y = materialise(c, v[i]);
			lt *jt = lt_clamp(lt_join(r.t, y.t));
			char *t = newtmp(c, "t");
			emit(c, "%s %s = %s ? %s : %s;", lt_ctype(jt), t,
			     cmp2(y, r, n[1] == 'I' ? "<" : ">", form), conv(c, y, jt, form), conv(c, r, jt, form));
			r = CV(t, jt);
		}
		return r;
	}
	if (!strcmp(n, "ABS")) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_F32)
			return CV(fmt("fabsf(%s)", x.e), x.t);
		if (x.t->k == LT_F64)
			return CV(fmt("fabs(%s)", x.e), x.t);
		need_int(x, form);
		if (!x.t->sgn)
			return x;
		x = materialise(c, x);
		if (is_wide(x)) {
			int w = wcls(x);
			return CV(fmt("(%s(%s) ? %s(%s, %s) : %s)", WN(w, PFX "neg128p"), x.e, WN(w, PFX "sub128"), wzero(w),
				      x.e, x.e),
				  lt_int(0, x.t->bits));
		}
		return CV(fmt("((int64_t)(%s) < 0 ? (uint64_t)0 - (uint64_t)(%s) : (uint64_t)(%s))", x.e, x.e, x.e),
			  lt_int(0, x.t->bits));
	}
	if (!strcmp(n, "FLOOR") || !strcmp(n, "TRUNCATE") || !strcmp(n, "CEILING") || !strcmp(n, "MOD") ||
	    !strcmp(n, "REM")) {
		cv x = lw(c, car(a), 1), y;
		if (CDR(a) == NIL) {
			if (is_flt(x)) {
				const char *f = n[0] == 'F' ? "floor" : n[0] == 'T' ? "trunc" : "ceil";
				return CV(fmt("((int64_t)%s%s(%s))", f, x.t->k == LT_F32 ? "f" : "", x.e), lt_int(1, 64));
			}
			return need_int(x, form);
		}
		x = materialise(c, x);
		y = lw(c, car(CDR(a)), 1);
		need_int(x, form);
		need_int(y, form);
		/* a signed quotient of 64-bit operands needs 65 bits (-2^63 / -1 is
		 * 2^63): it is computed in the wide class, as a wider operand's is */
		if (is_wide(x) || is_wide(y) ||
		    ((x.t->sgn || y.t->sgn) && n[0] != 'M' && n[0] != 'R' &&
		     x.t->bits + (!x.t->sgn) >= 64)) {
			int sgn = x.t->sgn || y.t->sgn;
			int kind = n[0] == 'F' ? 0 : n[0] == 'T' ? 1 : n[0] == 'C' ? 2 : n[0] == 'M' ? 3 : 4;
			int bits = (x.t->bits > y.t->bits ? x.t->bits : y.t->bits) + (sgn ? 1 : 0);
			int w = wmax(x, y);
			char *xe = tow(x, w), *ye = tow(y, w);
			if (sgn && !x.t->sgn && x.t->bits >= w)
				xe = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), xe, where(form));
			if (sgn && !y.t->sgn && y.t->bits >= w)
				ye = fmt("%s(%s, %s)", WN(w, PFX "u2s128"), ye, where(form));
			return CV(fmt("%s(%s, %s, %d, %d, %s)", WN(w, PFX "div128"), xe, ye, sgn, kind, where(form)),
				  lt_int(sgn, bits > w ? w : bits));
		}
		{
			iv d;
			int sgn = x.t->sgn || y.t->sgn;
			int bits = x.t->bits + (sgn && !x.t->sgn);
			if (!strcmp(n, "MOD") && const_int(c, car(CDR(a)), &d) && iv_sign(d) > 0) {
				int o = 0;
				int rb = iv_length(iv_sub(d, iv_from_i64(1), &o));
				if (!x.t->sgn)
					return CV(fmt(PFX "rem_u((uint64_t)(%s), %s, %s)", x.e, y.e, where(form)), lt_int(0, rb));
				return CV(fmt("((uint64_t)" PFX "mod_s((int64_t)(%s), (int64_t)(%s), %s))", x.e, y.e, where(form)),
					  lt_int(0, rb));
			}
			if (!sgn) {
				if (n[0] == 'M' || n[0] == 'R')
					return CV(fmt(PFX "rem_u(%s, %s, %s)", x.e, y.e, where(form)), lt_int(0, y.t->bits));
				if (n[0] == 'C')
					/* ceiling(x/y) <= x for y >= 1 (y = 0 traps) */
					return CV(fmt("(" PFX "div_u(%s, %s, %s) + (%s %% %s != 0))", x.e, y.e, where(form), x.e,
						      y.e),
						  lt_int(0, x.t->bits));
				return CV(fmt(PFX "div_u(%s, %s, %s)", x.e, y.e, where(form)), lt_int(0, x.t->bits));
			}
			{
				const char *h = n[0] == 'F' ? PFX "floor_s" : n[0] == 'T' ? PFX "trunc_s"
							  : n[0] == 'C'                  ? PFX "ceil_s"
							  : n[0] == 'M'                  ? PFX "mod_s"
											 : PFX "rem_s";
				return CV(fmt("%s(%s, %s, %s)", h, to_dom(x, 1, form), to_dom(y, 1, form), where(form)),
					  lt_int(1, bits + 1 > 64 ? 64 : bits + 1));
			}
		}
	}
	if (!strcmp(n, "FLOAT")) {
		cv x = lw(c, car(a), 1);
		int k = LT_F32;
		if (CDR(a) != NIL) {
			L proto = car(CDR(a));
			if (KIND(proto) == K_FLT)
				k = FLT_DBL(proto) ? LT_F64 : LT_F32;
			else {
				cv pv = lw(c, proto, 1);
				k = pv.t->k;
			}
		} else if (is_flt(x))
			return x;
		return to_flt(x, k);
	}
	if (!strcmp(n, "ATAN") && CDR(a) != NIL) {
		/* (atan y x): C's atan2 */
		cv y = lw(c, car(a), 1), x = lw(c, car(CDR(a)), 1);
		int k = (x.t->k == LT_F64 || y.t->k == LT_F64) ? LT_F64 : LT_F32;
		return CV(fmt("atan2%s(%s, %s)", k == LT_F64 ? "" : "f", to_flt(y, k).e, to_flt(x, k).e), lt_k(k));
	}
	if (!strcmp(n, "EXP") || !strcmp(n, "SIN") || !strcmp(n, "COS") || !strcmp(n, "TAN") || !strcmp(n, "ASIN") ||
	    !strcmp(n, "ACOS") || !strcmp(n, "ATAN")) {
		cv x = lw(c, car(a), 1);
		const char *f = !strcmp(n, "EXP") ? "exp" : !strcmp(n, "SIN") ? "sin" : !strcmp(n, "COS") ? "cos"
			      : !strcmp(n, "TAN") ? "tan" : !strcmp(n, "ASIN") ? "asin" : !strcmp(n, "ACOS") ? "acos" : "atan";
		if (x.t->k == LT_F64)
			return CV(fmt("%s(%s)", f, x.e), x.t);
		return CV(fmt("%sf(%s)", f, to_flt(x, LT_F32).e), lt_k(LT_F32));
	}
	if (!strcmp(n, "LOG")) {
		cv x = lw(c, car(a), 1);
		int k = x.t->k == LT_F64 ? LT_F64 : LT_F32;
		const char *sf = k == LT_F64 ? "" : "f";
		if (CDR(a) == NIL)
			return CV(fmt("log%s(%s)", sf, to_flt(x, k).e), lt_k(k));
		{
			L b = car(CDR(a));
			if ((KIND(b) == K_FLT && FLT_V(b) == 2.0) || (INTP(b) && iv_to_i64(INT_IV(b)) == 2))
				return CV(fmt("log2%s(%s)", sf, to_flt(x, k).e), lt_k(k));
			/* base 10: C's log10, as base 2 is its log2; logf(x) / logf(10) is not always log10f(x) */
			if ((KIND(b) == K_FLT && FLT_V(b) == 10.0) || (INTP(b) && iv_to_i64(INT_IV(b)) == 10))
				return CV(fmt("log10%s(%s)", sf, to_flt(x, k).e), lt_k(k));
			{
				cv y = lw(c, b, 1);
				return CV(fmt("(log%s(%s) / log%s(%s))", sf, to_flt(x, k).e, sf, to_flt(y, k).e), lt_k(k));
			}
		}
	}
	if (!strcmp(n, "EXPT")) {
		cv x = lw(c, car(a), 1), y = lw(c, car(CDR(a)), 1);
		if (is_flt(x) || is_flt(y)) {
			int k = (x.t->k == LT_F64 || y.t->k == LT_F64) ? LT_F64 : LT_F32;
			return CV(fmt("pow%s(%s, %s)", k == LT_F64 ? "" : "f", to_flt(x, k).e, to_flt(y, k).e), lt_k(k));
		}
		ctil_error(form, "EXPT of integers is not lowered (fold it at transpile time)");
	}
	if (!strcmp(n, "SQRT")) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_F64)
			return CV(fmt(PFX "rf64(sqrt(%s))", x.e), x.t);
		return CV(fmt(PFX "rf32(sqrtf(%s))", to_flt(x, LT_F32).e), lt_k(LT_F32));
	}
	if (!strcmp(n, "%FLOAT-BITS")) {
		cv x = lw(c, car(a), 1);
		if (x.t->k == LT_F64)
			return CV(fmt(PFX "f64_bits(%s)", x.e), lt_int(0, 64));
		if (x.t->k == LT_F32)
			return CV(fmt(PFX "f32_bits(%s)", x.e), lt_int(0, 32));
		ctil_error(form, "%%FLOAT-BITS of a non-float");
	}
	if (!strcmp(n, "%BITS-FLOAT")) {
		cv x = need_int(lw(c, car(a), 1), form);
		if (car(CDR(a)) != NIL)
			return CV(fmt(PFX "bits_f64((uint64_t)(%s))", x.e), lt_k(LT_F64));
		return CV(fmt(PFX "bits_f32((uint32_t)(%s))", x.e), lt_k(LT_F32));
	}
	if (!strcmp(n, "%BE-GATHER")) { /* (%be-gather w v a b n): be_gather_rewrite's */
		iv wv;
		cv v, arr, b, nb;
		unsigned w;
		if (!const_int(c, car(a), &wv) || !iv_fits_u64(wv) || iv_lo(wv) == 0 || iv_lo(wv) > 128)
			ctil_error(form, "%%BE-GATHER's width is not a constant from 1 to 128");
		w = (unsigned)iv_lo(wv);
		v = need_int(lw(c, car(CDR(a)), 1), form);
		arr = lw(c, car(CDR(CDR(a))), 1);
		b = need_int(lw(c, car(CDR(CDR(CDR(a)))), 1), form);
		nb = need_int(lw(c, car(CDR(CDR(CDR(CDR(a))))), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%%BE-GATHER of %s, not a byte array", lt_str(arr.t));
		{
			char *e = fmt(PFX "be_gather(%s, (const uint8_t *)(%s), %ld, %s, %s, %u, %s)",
				      conv(c, v, lt_int(0, 128), form), arr.e, arr.t->n, to_dom(b, 0, form),
				      to_dom(nb, 0, form), w, where(form));
			return w > 64 ? CV(e, lt_int(0, w)) : CV(fmt(PFX "lo64(%s)", e), lt_int(0, w));
		}
	}
	if (!strcmp(n, "%BE-SCATTER")) { /* (%be-scatter a b n v): be_scatter_rewrite's */
		cv arr = lw(c, car(a), 1), b, nb, v;
		b = need_int(lw(c, car(CDR(a)), 1), form);
		nb = need_int(lw(c, car(CDR(CDR(a))), 1), form);
		v = need_int(lw(c, car(CDR(CDR(CDR(a)))), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%%BE-SCATTER into %s, not a byte array", lt_str(arr.t));
		emit(c, PFX "be_scatter((uint8_t *)(%s), %ld, %s, %s, %s, %s);", arr.e, arr.t->n, to_dom(b, 0, form),
		     to_dom(nb, 0, form), conv(c, v, lt_int(0, 128), form), where(form));
		return CV("0", lt_k(LT_NIL));
	}
	if (!strcmp(n, "%MEM-GET") || !strcmp(n, "%MEM-PUT")) { /* (%mem-get a b e n): byte_copy_rewrite's */
		int get = n[5] == 'G';
		cv arr = lw(c, car(a), 1), b, e, nb;
		b = need_int(lw(c, car(CDR(a)), 1), form);
		e = need_int(lw(c, car(CDR(CDR(a))), 1), form);
		nb = need_int(lw(c, car(CDR(CDR(CDR(a)))), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%s of %s, not a byte array", n, lt_str(arr.t));
		emit(c, PFX "host_mem_%s((uint8_t *)(%s) + (%s), (uint32_t)(%s), (uint32_t)(%s));", get ? "get" : "put",
		     arr.e, to_dom(b, 0, form), to_dom(e, 0, form), to_dom(nb, 0, form));
		return CV("0", lt_k(LT_NIL));
	}
	if (!strcmp(n, "%PAGED-SCOPE")) { /* (%paged-scope (fn...) loop): paged_scope_rewrite's */
		L f, saved = ABSENT;
		char **sv;
		int k = 0, i;
		for (f = car(a); CONSP(f); f = CDR(f))
			k++;
		sv = ctil_alloc(sizeof(char *) * (size_t)(k ? k : 1));
		for (f = car(a), i = 0; CONSP(f); f = CDR(f), i++) {
			char *open = mangle("pgo_", CAR(f));
			pg_declare(CAR(f));
			sv[i] = newtmp(c, "pgs");
			emit(c, "int %s = %s;", sv[i], open);
			emit(c, "if (!%s)", sv[i]);
			emit(c, "\t%s++;", mangle("pgg_", CAR(f)));
			emit(c, "%s = 1;", open);
		}
		saved = pg_inner;
		pg_inner = car(CDR(a));
		lw(c, car(CDR(a)), 0);
		pg_inner = saved;
		for (f = car(a), i = 0; CONSP(f); f = CDR(f), i++)
			emit(c, "%s = %s;", mangle("pgo_", CAR(f)), sv[i]);
		return CV("0", lt_k(LT_NIL));
	}
	if (!strcmp(n, "%STRUCT-REF"))
		return lw_struct_ref(c, form, 0);
	if (!strcmp(n, "%STRUCT-SET"))
		return lw_struct_ref(c, form, 1);
	if (!strcmp(n, "AREF") || !strcmp(n, "SVREF") || !strcmp(n, "ELT") || !strcmp(n, "ROW-MAJOR-AREF"))
		return lw_aref(c, form, 0);
	if (!strcmp(n, "%SET-SVREF"))
		return lw_aref(c, form, 1);
	if (!strcmp(n, "LENGTH") || !strcmp(n, "ARRAY-TOTAL-SIZE")) {
		cv x = lw(c, car(a), 1);
		if (x.t->k != LT_ARRAY)
			ctil_error(form, "LENGTH at run time needs an array");
		return int_lit(iv_from_i64(x.t->n));
	}
	if (!strcmp(n, "VALUES")) {
		if (a == NIL)
			return CV("0", lt_k(LT_NIL));
		if (CDR(a) != NIL)
			ctil_error(form, "multiple values are not supported at run time yet");
		return lw(c, car(a), want);
	}
	if (!strcmp(n, "FUNCALL")) {
		L f = car(a);
		L name = ABSENT;
		if (CONSP(f) && (CAR(f) == S_FUNCTION || CAR(f) == S_QUOTE))
			name = fn_name_sym(car(CDR(f)));
		if (name == ABSENT)
			ctil_error(form, "FUNCALL at run time needs a constant function name");
		if (!strcmp(SYM_NAME(name), "(SETF AREF)") || !strcmp(SYM_NAME(name), "(SETF SVREF)") ||
		    !strcmp(SYM_NAME(name), "(SETF ELT)"))
			return lw_aref(c, form, 2);
		{
			L h = host_entry(name);
			L f2 = cons(name, CDR(a));
			OBJ_FILE(f2) = OBJ_FILE(form);
			OBJ_LINE(f2) = OBJ_LINE(form);
			if (h != ABSENT)
				return lw_host_call(c, h, f2);
			return lw_call(c, name, CDR(a), f2);
		}
	}
	if (!strcmp(n, "%CALL-REQUIRED")) {
		/* a call whose &optional/&key arguments are all supplied positionally */
		L fsym = car(a);
		L fn = SYM_FN(fsym), p, req = NIL;
		/* strip lambda-list keywords into a positional list */
		for (p = FN_PARAMS(fn); CONSP(p); p = CDR(p))
			if (CAR(p) != S_OPTIONAL && CAR(p) != S_KEY && CAR(p) != S_ALLOW_OTHER_KEYS) {
				L x = CAR(p);
				L var = CONSP(x) ? CAR(x) : x;
				if (CONSP(var))
					var = car(CDR(var));
				req = cons(var, req);
			}
		req = nreverse(req);
		{
			/* lower via a positional twin of the function */
			L twin_name = getprop(fsym, "%POSITIONAL-TWIN");
			if (twin_name == NIL) {
				L clo = obj_clone(fn);
				char buf[600];
				FN_PARAMS(clo) = req;
				snprintf(buf, sizeof buf, "%s/POS", SYM_NAME(fsym));
				twin_name = make_symbol(buf);
				SYM_FN(twin_name) = clo;
				SYM_FLAGS(twin_name) |= SF_FBOUND;
				{
					L pl = SYM_PLIST(fsym);
					SYM_PLIST(fsym) = cons(intern("%POSITIONAL-TWIN"), cons(twin_name, pl));
				}
			}
			return lw_call(c, twin_name, CDR(a), form);
		}
	}
	if (!strcmp(n, "%SLOT-OFFSET")) {
		/* (%slot-offset 'type 'slot): the slot's byte offset in the C struct */
		L ts = car(a), sl = car(CDR(a)), s;
		int idx = 0;
		if (CONSP(ts) && CAR(ts) == S_QUOTE)
			ts = car(CDR(ts));
		if (CONSP(sl) && CAR(sl) == S_QUOTE)
			sl = car(CDR(sl));
		if (!is_struct_name(ts) || !SYMBOLP(sl))
			ctil_error(form, "%%SLOT-OFFSET needs a struct name and a slot name");
		for (s = struct_slots(ts); CONSP(s); s = CDR(s), idx++)
			if (!strcmp(SYM_NAME(car(CAR(s))), SYM_NAME(sl)))
				break;
		if (!CONSP(s))
			ctil_error(form, "%s has no slot %s", SYM_NAME(ts), SYM_NAME(sl));
		need_struct(ts);
		return CV(fmt("((uint32_t)offsetof(struct %s, %s))", mangle("s_", ts), slot_path(ts, idx)), lt_int(0, 32));
	}
	if (!strcmp(n, "%ENTRY-ADDRESS")) {
		/* (%entry-address 'name): the host address of an entry's C function */
		L name = car(a), entries = sym_in("CORE", "*CTIL-ENTRIES*"), e;
		if (CONSP(name) && CAR(name) == S_QUOTE)
			name = car(CDR(name));
		if (entries == ABSENT)
			entries = sym_in("COMMON-LISP-USER", "*CTIL-ENTRIES*");
		if (entries != ABSENT && (SYM_FLAGS(entries) & SF_BOUND))
			for (e = SYM_VALUE(entries); CONSP(e); e = CDR(e))
				if (car(CAR(e)) == name) {
					addr_entry_add(name);
					return CV(fmt("((uint64_t)(uintptr_t)&" PFX "%s)", STR_P(cdr(CAR(e)))), lt_int(0, 64));
				}
		ctil_error(form, "%%ENTRY-ADDRESS: %s is not an entry (define-entry)", SYMBOLP(name) ? SYM_NAME(name) : "?");
	}
	if (!strcmp(n, "%STRUCT-TYPEP")) {
		cv x = lw(c, car(a), 1);
		L ts = car(CDR(a));
		if (CONSP(ts))
			ts = car(CDR(ts));
		return CV(x.t->k == LT_STRUCT && struct_isa(x.t->sname, ts) ? "1" : "0", lt_k(LT_BOOL));
	}
	if (!strcmp(n, "ERROR"))
		ctil_error(form, "ERROR has no runtime representation (use a host trap)");
	*handled = 0;
	return CV(NULL, NULL);
}

/* ---- specialisations ---------------------------------------------------------------- */

static spec *get_spec(L sym, L fn, lt **plt, int n, L form)
{
	spec *s;
	sym_specs *mine = specs_of(sym, 0);
	int i, k;
	(void)form;
	for (k = 0; mine && k < mine->n; k++) {
		s = mine->v[k];
		if (s->nargs != n)
			continue;
		for (i = 0; i < n; i++)
			if (!lt_same(s->plt[i], plt[i]))
				break;
		if (i == n)
			return s;
	}
	mine = specs_of(sym, 1);
	if (mine->n == mine->cap) {
		int cap = mine->cap ? 2 * mine->cap : 4;
		spec **v = realloc(mine->v, sizeof *v * (size_t)cap);
		if (!v)
			ctil_error(form, "lowering: no memory for %d specs of %s", cap, SYM_NAME(sym));
		mine->v = v;
		mine->cap = cap;
	}
	for (i = 0; i < n; i++)
		if (plt[i]->k == LT_INT && plt[i]->isconst) {
			mine->nconst++;
			break;
		}
	s = ctil_alloc(sizeof *s);
	memset(s, 0, sizeof *s);
	s->sym = sym;
	s->fn = fn;
	s->nargs = n;
	s->plt = plt;
	s->ret = lt_k(LT_BOT);
	s->cname = fmt("%s_%d", mangle("f_", sym), ++spec_counter);
	s->next = specs;
	specs = s;
	mine->v[mine->n++] = s;
	return s;
}

static void lower_spec(spec *s)
{
	int iter;
	L params = FN_PARAMS(s->fn), body;
	L save_pkg = code_pkg;
	const char *save_fn = lowering_fn;
	sbuf *save_par = par_out;
	int save_count = par_count, save_depth = indep_depth;
	s->state = 1;
	code_pkg = FN_PKG(s->fn);
	lowering_fn = SYM_NAME(s->sym);
	for (iter = 0; iter < 32; iter++) {
		fctx c;
		sbuf out = {0, 0, 0}, proto = {0, 0, 0}, par = {0, 0, 0};
		par_out = &par;
		par_count = 0;
		indep_depth = 0;
		L p;
		int i;
		cv r;
		lt *ret;
		memset(&c, 0, sizeof c);
		c.out = &out;
		c.ind = 1;
		c.sp = s;
		c.fenv = FN_FENV(s->fn);
		s->ret_used_while_lowering = 0;
		s->redo = 0;
		s->provisional = 0;
		for (i = 0, p = params; i < s->nargs; i++, p = CDR(p)) {
			var *v = bind_local(&c, CAR(p), s->plt[i], 1, ABSENT);
			v->c = param_name(CAR(p), i);
			if (s->plt[i]->k == LT_INT && s->plt[i]->isconst) {
				v->has_const = 1;
				v->cval = s->plt[i]->cval;
			}
		}
		body = parse_body(FN_BODY(s->fn), NULL, NULL);
		r = lw_progn(&c, body, 1);
		ret = (r.e && r.t->k != LT_NONE) ? lt_clamp(r.t) : (r.t && r.t->k == LT_BOT ? lt_k(LT_BOT) : lt_k(LT_NONE));
		if (r.e && r.t->k != LT_NONE && r.t->k != LT_BOT && ret->k != LT_NONE && ret->k != LT_NIL)
			emit(&c, "return %s;", conv(&c, r, ret, s->fn));
		{
			int changed = c.changed || !lt_same(ret, s->ret) || s->redo;
			s->iters++;
			s->ret = ret;
			sb_printf(&proto, "static %s %s(", ret->k == LT_NONE || ret->k == LT_BOT || ret->k == LT_NIL ? "void" : lt_ctype(ret),
				  s->cname);
			for (i = 0, p = params; i < s->nargs; i++, p = CDR(p))
				sb_printf(&proto, "%s%s %s", i ? ", " : "", lt_ctype(s->plt[i]), param_name(CAR(p), i));
			if (!s->nargs)
				sb_add(&proto, "void");
			sb_add(&proto, ")");
			s->proto = sb_take(&proto);
			s->code = sb_take(&out);
			s->par = par.p ? sb_take(&par) : NULL;
			if (!changed)
				break;
		}
	}
	if (iter == 32)
		ctil_error(s->fn, "types of %s do not settle", SYM_NAME(s->sym));
	if (s->ret->k == LT_BOT && !s->provisional)
		s->ret = lt_k(LT_NONE);
	/* lowered with an outer spec's unknown return: lowered again at its next call
	 * (the outer spec's next iteration) or at the end (lower_pending) */
	s->state = s->provisional ? 0 : 2;
	code_pkg = save_pkg;
	lowering_fn = save_fn;
	par_out = save_par;
	par_count = save_count;
	indep_depth = save_depth;
}

/* ---- globals and data ------------------------------------------------------------- */

static lt *type_of_value(L v, L form)
{
	if (KIND(v) == K_STRUCT) {
		lt *t = lt_new(LT_STRUCT);
		t->sname = STRUCT_TYPE(v);
		return t;
	}
	if (KIND(v) == K_FLT)
		return lt_k(FLT_DBL(v) ? LT_F64 : LT_F32);
	if (v == T || v == NIL)
		return lt_k(LT_BOOL);
	if (INTP(v))
		return iv_negp(INT_IV(v)) ? lt_int(1, 64) : lt_int(0, 64);
	ctil_error(form, "declaim the type of this global: its value has no default runtime type");
}

static gvar *get_gvar(L sym, L form)
{
	gvar *g;
	L ty;
	for (g = gvars; g; g = g->next)
		if (g->sym == sym)
			return g;
	if (!(SYM_FLAGS(sym) & SF_BOUND))
		ctil_error(form, "global %s has no value", SYM_NAME(sym));
	g = ctil_alloc(sizeof *g);
	g->sym = sym;
	g->cname = mangle("g_", sym);
	ty = getprop(sym, "%TYPE");
	g->t = ty != NIL ? lt_parse(ty, form) : type_of_value(SYM_VALUE(sym), form);
	if (g->t->k == LT_STRUCT)
		need_struct(g->t->sname);
	if (g->t->k == LT_ARRAY && g->t->elem->k == LT_STRUCT)
		need_struct(g->t->elem->sname);
	g->next = gvars;
	gvars = g;
	return g;
}

static void need_struct(L name)
{
	sdef *d;
	L slots, s;
	int i;
	for (d = sdefs; d; d = d->next)
		if (d->name == name)
			return;
	d = ctil_alloc(sizeof *d);
	d->name = name;
	d->next = sdefs;
	sdefs = d;
	/* dependencies first: parent and embedded structs */
	if (struct_parent(name) != NIL)
		need_struct(struct_parent(name));
	slots = getprop(name, "%STRUCT-OWN-SLOTS");
	for (s = slots; CONSP(s); s = CDR(s)) {
		lt *t = lt_parse(car(CDR(CDR(CAR(s)))), CAR(s));
		if (t && t->k == LT_STRUCT)
			need_struct(t->sname);
		if (t && t->k == LT_ARRAY && t->elem->k == LT_STRUCT)
			need_struct(t->elem->sname);
	}
	sb_printf(&structs_out, "struct %s {\n", mangle("s_", name));
	if (struct_parent(name) != NIL)
		sb_printf(&structs_out, "\tstruct %s base;\n", mangle("s_", struct_parent(name)));
	for (i = 0, s = slots; CONSP(s); s = CDR(s), i++) {
		lt *t = lt_parse(car(CDR(CDR(CAR(s)))), CAR(s));
		char *f = mangle("f_", car(CAR(s)));
		if (!t)
			ctil_error(CAR(s), "slot %s of %s needs a :type for run time", SYM_NAME(car(CAR(s))), SYM_NAME(name));
		if (t->k == LT_STRUCT)
			sb_printf(&structs_out, "\tstruct %s %s;\n", mangle("s_", t->sname), f);
		else if (t->k == LT_ARRAY)
			sb_printf(&structs_out, "\t%s %s[%ld];\n",
				  t->elem->k == LT_STRUCT ? fmt("struct %s", mangle("s_", t->elem->sname)) : lt_ctype(t->elem),
				  f, t->n);
		else
			sb_printf(&structs_out, "\t%s %s;\n", lt_ctype(t), f);
	}
	if (i == 0 && struct_parent(name) == NIL)
		sb_add(&structs_out, "\tchar empty_;\n");
	sb_add(&structs_out, "};\n\n");
}

static void emit_init(sbuf *b, L v, lt *t, L form);

static void emit_struct_init(sbuf *b, L v, L sname, L form)
{
	L slots = struct_slots(sname), parent = struct_parent(sname);
	int np = parent != NIL ? list_length(struct_slots(parent)) : 0, i;
	L s;
	if (KIND(v) != K_STRUCT)
		ctil_error(form, "struct value expected in global initialiser");
	sb_add(b, "{");
	if (parent != NIL) {
		/* the parent's part, from the first np slots: SNAME, not V's type, says the layout */
		emit_struct_init(b, v, parent, form);
		sb_add(b, ", ");
	}
	for (i = 0, s = slots; CONSP(s); s = CDR(s), i++) {
		if (i < np)
			continue;
		if (i > np)
			sb_add(b, ", ");
		emit_init(b, STRUCT_SLOTS(v)[i], lt_parse(car(CDR(CDR(CAR(s)))), CAR(s)), form);
	}
	if (i == 0 && parent == NIL)
		sb_add(b, "0");
	sb_add(b, "}");
}

static void emit_init(sbuf *b, L v, lt *t, L form)
{
	switch (t->k) {
	case LT_INT:
		if (!INTP(v))
			ctil_error(form, "integer expected in initialiser, got %s", print_to_string(v, 1));
		if (wcls_t(t) == 256)
			sb_printf(b, "{{UINT64_C(0x%llx), UINT64_C(0x%llx)}, {UINT64_C(0x%llx), UINT64_C(0x%llx)}}",
				  (unsigned long long)INT_IV(v).w[0], (unsigned long long)INT_IV(v).w[1], (unsigned long long)INT_IV(v).w[2],
				  (unsigned long long)INT_IV(v).w[3]);
		else if (is_wide_t(t))
			sb_printf(b, "{UINT64_C(0x%llx), UINT64_C(0x%llx)}", (unsigned long long)INT_IV(v).w[0],
				  (unsigned long long)INT_IV(v).w[1]);
		else {
			cv lit = int_lit(INT_IV(v));
			if (!lit.e)
				ctil_error(form, "initial value exceeds 64 bits");
			sb_add(b, lit.e);
		}
		break;
	case LT_BOOL:
		sb_add(b, v == NIL ? "0" : "1");
		break;
	case LT_F32:
	case LT_F64:
		sb_add(b, flt_lit(KIND(v) == K_FLT ? FLT_V(v) : iv_to_double(INT_IV(v)), t->k == LT_F64));
		break;
	case LT_STRUCT:
		emit_struct_init(b, v, t->sname, form);
		break;
	case LT_ARRAY: {
		size_t i, n;
		if (KIND(v) != K_VEC && KIND(v) != K_STR)
			ctil_error(form, "vector expected in array initialiser");
		n = KIND(v) == K_VEC ? VEC_N(v) : STR_N(v);
		if ((long)n != t->n)
			ctil_error(form, "array initialiser has %zu elements, type says %ld", n, t->n);
		/* trailing zeros are implicit in C; a boolean's zero is NIL, so an
		   integer 0 in a boolean array is not one to drop (it reads as 1) */
		if (KIND(v) == K_VEC && t->elem->k == LT_INT)
			while (n > 0 && (VEC_P(v)[n - 1] == NIL ||
					 (INTP(VEC_P(v)[n - 1]) && iv_sign(INT_IV(VEC_P(v)[n - 1])) == 0)))
				n--;
		sb_add(b, "{");
		for (i = 0; i < n; i++) {
			if (i)
				sb_add(b, i % 16 ? ", " : ",\n\t");
			if (KIND(v) == K_STR)
				sb_printf(b, "%u", (unsigned char)STR_P(v)[i]);
			else
				emit_init(b, VEC_P(v)[i], t->elem, form);
		}
		if (!n) {
			/* A wide array element is itself an aggregate in C. */
			if (is_wide_t(t->elem))
				emit_init(b, mk_int(iv_from_i64(0)), t->elem, form);
			else
				sb_add(b, "0");
		}
		sb_add(b, "}");
		break;
	}
	default:
		ctil_error(form, "unsupported global initialiser type %s", lt_str(t));
	}
}

/* a value every leaf of which is zero: C takes one {0} for such a value, which no compiler
   asks for more braces around (an all-zero vector of structs asked for them, and -Werror makes
   the request an error) */
static int value_zero(L v, lt *t)
{
	size_t i;
	switch (t->k) {
	case LT_INT:
		return INTP(v) && iv_sign(INT_IV(v)) == 0;
	case LT_BOOL:
		return v == NIL;
	case LT_F32:
	case LT_F64: {
		/* a float leaf writes as 0.0 (or -0.0, which is not zero) */
		double d;
		if (KIND(v) == K_FLT)
			d = FLT_V(v);
		else if (INTP(v))
			d = iv_to_double(INT_IV(v));
		else
			return 0;
		return d == 0.0 && !signbit(d);
	}
	case LT_ARRAY:
		if (KIND(v) == K_VEC) {
			/* one {0} stands for a value only when emit_init writes every leaf as
			   zero, and it takes a vector of exactly the type's length: another
			   length is emit_init's to refuse, so this does not decide it */
			if ((long)VEC_N(v) != t->n)
				return 0;
			for (i = 0; i < VEC_N(v); i++)
				if (!value_zero(VEC_P(v)[i], t->elem))
					return 0;
			return 1;
		}
		if (KIND(v) != K_STR)
			return 0;
		if ((long)STR_N(v) != t->n)
			return 0;
		for (i = 0; i < STR_N(v); i++)
			if (STR_P(v)[i])
				return 0;
		return 1;
	case LT_STRUCT: {
		L sl;
		int i = 0;
		if (KIND(v) != K_STRUCT)
			return 0;
		for (sl = struct_slots(t->sname); CONSP(sl); sl = CDR(sl), i++)
			if (!value_zero(STRUCT_SLOTS(v)[i], lt_parse(car(CDR(CDR(CAR(sl)))), CAR(sl))))
				return 0;
		return 1;
	}
	default:
		return 0;
	}
}

/* A large global that is mostly zeros (a framebuffer, a table in a struct) is not written out
 * as an initialiser: C would put all its bytes in .data, in the binary and in memory at load.
 * It is zero (.bss), and a constructor stores its nonzero leaves. A run of GZERO_RUN or more
 * equal nonzero leaves of an array is one loop there, one store against GZERO_MAX: a table
 * filled with one value (a cache's empty tags, an erased memory card) would otherwise be one
 * initialiser per element, and the C file hundreds of megabytes. A shorter run, as in a
 * state's arrays of a few slots, stays single stores. */
#define GZERO_MIN 65536 /* leaves */
#define GZERO_MAX 4096	/* nonzero leaves */
#define GZERO_RUN 64	/* equal leaves */

/* the leaves of type T, at most LIMIT (then LIMIT) */
static long leaves_of(lt *t, long limit)
{
	long n = 0;
	if (t->k == LT_ARRAY) {
		long e = leaves_of(t->elem, limit);
		return e != 0 && t->n > limit / e ? limit : e * t->n;
	}
	if (t->k == LT_STRUCT) {
		L sl;
		for (sl = struct_slots(t->sname); CONSP(sl) && n < limit; sl = CDR(sl)) {
			lt *st = lt_parse(car(CDR(CDR(CAR(sl)))), CAR(sl));
			n += leaves_of(st, limit - n);
		}
		return n < limit ? n : limit;
	}
	return 1;
}

/* whether leaves A and B of scalar type T write the same C: two integers of one value, two
 * booleans both true or both false, two floats of one bit pattern. A value of another kind
 * equals nothing, so gzero_stores meets it alone and refuses it. */
static int leaf_same(L a, L b, lt *t)
{
	switch (t->k) {
	case LT_INT:
		return !is_wide_t(t) && INTP(a) && INTP(b) && (a == b || iv_eq(INT_IV(a), INT_IV(b)));
	case LT_BOOL:
		return (a == NIL) == (b == NIL);
	case LT_F32:
	case LT_F64: {
		double x, y;
		if ((KIND(a) != K_FLT && !INTP(a)) || (KIND(b) != K_FLT && !INTP(b)))
			return 0;
		x = KIND(a) == K_FLT ? FLT_V(a) : iv_to_double(INT_IV(a));
		y = KIND(b) == K_FLT ? FLT_V(b) : iv_to_double(INT_IV(b));
		return memcmp(&x, &y, sizeof x) == 0;
	}
	default:
		return 0;
	}
}

/* the stores of the nonzero leaves of value V of type T at LHS into B; -> their count, or -1
 * for a value this does not take (wide integers, a vector of another length than T's, more
 * than GZERO_MAX) */
static long gzero_stores(sbuf *b, const char *lhs, L v, lt *t, L sname, long count, L form)
{
	switch (t->k) {
	case LT_INT:
		if (!INTP(v) || is_wide_t(t))
			return -1;
		if (iv_sign(INT_IV(v)) == 0)
			return count;
		if (count >= GZERO_MAX)
			return -1;
		sb_printf(b, "\t%s = ", lhs);
		emit_init(b, v, t, form);
		sb_add(b, ";\n");
		return count + 1;
	case LT_BOOL:
		if (v == NIL)
			return count;
		if (count >= GZERO_MAX)
			return -1;
		sb_printf(b, "\t%s = 1;\n", lhs);
		return count + 1;
	case LT_F32:
	case LT_F64: {
		double d = KIND(v) == K_FLT ? FLT_V(v) : iv_to_double(INT_IV(v));
		if (d == 0.0 && !signbit(d))
			return count;
		if (count >= GZERO_MAX)
			return -1;
		sb_printf(b, "\t%s = ", lhs);
		emit_init(b, v, t, form);
		sb_add(b, ";\n");
		return count + 1;
	}
	case LT_STRUCT: {
		L slots, parent, sl;
		int np, i;
		if (sname == ABSENT)
			sname = t->sname;
		if (KIND(v) != K_STRUCT)
			return -1;
		slots = struct_slots(sname), parent = struct_parent(sname);
		np = parent != NIL ? list_length(struct_slots(parent)) : 0;
		if (parent != NIL) {
			/* the parent's part, from the first slots: SNAME, not V's type, says the layout */
			count = gzero_stores(b, fmt("%s.base", lhs), v, t, parent, count, form);
			if (count < 0)
				return -1;
		}
		for (i = 0, sl = slots; CONSP(sl); sl = CDR(sl), i++) {
			lt *st;
			L sv;
			if (i < np)
				continue;
			st = lt_parse(car(CDR(CDR(CAR(sl)))), CAR(sl));
			sv = STRUCT_SLOTS(v)[i];
			count = gzero_stores(b, fmt("%s.%s", lhs, mangle("f_", car(CAR(sl)))), sv, st,
					     st->k == LT_STRUCT ? st->sname : ABSENT, count, form);
			if (count < 0)
				return -1;
		}
		return count;
	}
	case LT_ARRAY: {
		long i, j, n;
		if (KIND(v) == K_STR) {
			/* another length is emit_init's to refuse */
			if ((long)STR_N(v) != t->n)
				return -1;
			for (i = 0; i < t->n; i = j) {
				unsigned char c = (unsigned char)STR_P(v)[i];
				for (j = i + 1; j < t->n && (unsigned char)STR_P(v)[j] == c; j++)
					;
				if (c == 0)
					continue;
				if (j - i >= GZERO_RUN) {
					if (count >= GZERO_MAX)
						return -1;
					sb_printf(b, "\tfor (size_t i = %ld; i < %ld; i++)\n\t\t%s[i] = %u;\n", i, j, lhs, c);
					count++;
					continue;
				}
				for (; i < j; i++) {
					if (count >= GZERO_MAX)
						return -1;
					sb_printf(b, "\t%s[%ld] = %u;\n", lhs, i, c);
					count++;
				}
			}
			return count;
		}
		if (KIND(v) != K_VEC || (long)VEC_N(v) != t->n)
			return -1;
		n = t->n;
		for (i = 0; i < n; i = j) {
			L e = VEC_P(v)[i];
			for (j = i + 1; j < n && leaf_same(e, VEC_P(v)[j], t->elem); j++)
				;
			/* a run of two or more is of scalar leaves (leaf_same joins no other kind),
			   and a run of zeros has nothing to store */
			if (j - i > 1 && value_zero(e, t->elem))
				continue;
			if (j - i >= GZERO_RUN) {
				if (count >= GZERO_MAX)
					return -1;
				sb_printf(b, "\tfor (size_t i = %ld; i < %ld; i++)\n\t\t%s[i] = ", i, j, lhs);
				emit_init(b, e, t->elem, form);
				sb_add(b, ";\n");
				count++;
				continue;
			}
			for (; i < j; i++) {
				count = gzero_stores(b, fmt("%s[%ld]", lhs, i), VEC_P(v)[i], t->elem,
						     t->elem->k == LT_STRUCT ? t->elem->sname : ABSENT, count, form);
				if (count < 0)
					return -1;
			}
		}
		return count;
	}
	default:
		return -1;
	}
}

/* ---- program ------------------------------------------------------------------------ */

/* the globals of the description's state (CORE::*CTIL-STATE*, set by
 * define-state: package names and symbols), less CORE::*CTIL-STATE-EXCEPT*'s,
 * as <prefix>_state[], ended by a null name, for a resolute's save states;
 * only the end when it is not set */
static int in_state(L sym, L parts)
{
	for (; CONSP(parts); parts = CDR(parts)) {
		L p = CAR(parts);
		if (p == sym)
			return 1;
		if (STRP(p) && SYM_HOME(sym) && !strcmp(SYM_HOME(sym)->name, STR_P(p)))
			return 1;
	}
	return 0;
}

static void emit_state(FILE *out)
{
	L st = sym_in("CORE", "*CTIL-STATE*"), ex = sym_in("CORE", "*CTIL-STATE-EXCEPT*");
	L parts = st != ABSENT && (SYM_FLAGS(st) & SF_BOUND) ? SYM_VALUE(st) : NIL;
	L except = ex != ABSENT && (SYM_FLAGS(ex) & SF_BOUND) ? SYM_VALUE(ex) : NIL;
	gvar *g;
	fprintf(out, "const struct ctil_state_var " PFX "state[] = {\n");
	for (g = gvars; g; g = g->next)
		if (in_state(g->sym, parts) && !in_state(g->sym, except))
			fprintf(out, "\t{\"%s\", &%s, sizeof %s},\n", g->cname, g->cname, g->cname);
	fprintf(out, "\t{0, 0, 0}\n};\n\n");
}

/* the Lisp objects the program state holds in malloc'd memory, which the collector's stack scan
 * doesn't see: the specialisations' names, closures and type stores (a store's key and variable:
 * the gensyms of macro expansions are often held by nothing else; a gensym collected and its cell
 * reused let another variable's entry match, and its type flow in), the globals, the structs */
static void lower_roots(void)
{
	spec *s;
	tstore *e;
	gvar *g;
	sdef *d;
	gc_mark(addr_entries);
	for (s = specs; s; s = s->next) {
		gc_mark(s->sym);
		gc_mark(s->fn);
		for (e = s->store; e; e = e->next) {
			gc_mark(e->key);
			gc_mark(e->var);
		}
	}
	for (g = gvars; g; g = g->next)
		gc_mark(g->sym);
	for (d = sdefs; d; d = d->next)
		gc_mark(d->name);
}

void lower_init(void) { gc_root_fn(lower_roots); }
void lower_note_toplevel(L form) { (void)form; }

/* the entries lower_program lowers: the kit's (CORE::*CTIL-ENTRIES*, define-entry), or engine ENGINE's
 * (CORE::*CTIL-ENGINES*, define-engine-entry), its name in any case */
static L program_entries(const char *engine)
{
	L var, e;
	sbuf known = {0, 0, 0};
	if (!engine) {
		var = sym_in("CORE", "*CTIL-ENTRIES*");
		if (var == ABSENT)
			var = sym_in("COMMON-LISP-USER", "*CTIL-ENTRIES*");
		if (var == ABSENT || !(SYM_FLAGS(var) & SF_BOUND) || SYM_VALUE(var) == NIL)
			ctil_error(ABSENT, "no entry points (define-entry)");
		return SYM_VALUE(var);
	}
	var = sym_in("CORE", "*CTIL-ENGINES*");
	if (var != ABSENT && (SYM_FLAGS(var) & SF_BOUND))
		for (e = SYM_VALUE(var); CONSP(e); e = CDR(e)) {
			const char *a, *b;
			if (!CONSP(CAR(e)) || !SYMBOLP(CAR(CAR(e))))
				continue;
			for (a = SYM_NAME(CAR(CAR(e))), b = engine; *a && toupper((unsigned char)*a) == toupper((unsigned char)*b);
			     a++, b++)
				;
			if (!*a && !*b && CDR(CAR(e)) != NIL)
				return CDR(CAR(e));
			sb_printf(&known, "%s%s", known.n ? ", " : "", SYM_NAME(CAR(CAR(e))));
		}
	ctil_error(ABSENT, "--engine %s: no engine of that name has entries (define-engine-entry); the files loaded have %s",
		   engine, known.n ? known.p : "none");
	return NIL;
}

/* after the entries of engine ENGINE (the N symbols SYMS, lowered as SPS, their arguments' types PLTS): the
 * trap of its lowered code and the table of its entries for ctil's evaluator (engine.h, engine.c) */
static void emit_engine(FILE *out, const char *engine, L *syms, L *cnames, spec **sps, lt ***plts, int n)
{
	char up[64], low[64], hex[65];
	int i, k, file;
	const char *path, *base;
	unsigned char *bytes, d[32];
	size_t nb;
	ctil_sha256 sh;
	for (i = 0; engine[i] && i < 63; i++) {
		if (!isalnum((unsigned char)engine[i]) && engine[i] != '-')
			ctil_error(ABSENT, "--engine %s: an engine's name is letters, digits and '-'", engine);
		up[i] = (char)toupper((unsigned char)engine[i]);
		low[i] = engine[i] == '-' ? '_' : (char)tolower((unsigned char)engine[i]);
	}
	if (engine[i])
		ctil_error(ABSENT, "--engine %s: an engine's name is 63 characters at most", engine);
	up[i] = low[i] = 0;
	file = engine_file(up);
	if (!file)
		ctil_error(ABSENT, "engine %s: no file loaded calls (%%engine '%s), which says where its entries are", up,
			   engine);
	path = ctil_file_name(file);
	base = strrchr(path, '/');
	bytes = ctil_read_whole(path, &nb);
	if (!bytes)
		ctil_error(syms[0], "engine %s: cannot read %s, the file of its entries", up, path);
	ctil_sha_init(&sh);
	ctil_sha_add(&sh, bytes, nb);
	ctil_sha_end(&sh, d);
	ctil_sha_hex(d, hex);
	free(bytes);
	fprintf(out, "/* engine %s: its trap, and its entries as ctil's evaluator calls them (engine.h) */\n", up);
	fprintf(out, "void " PFX "trap(const char *what, const char *where)\n{\n\tctil_engine_trap(\"%s\", what, where);\n}\n\n",
		up);
	for (k = 0; k < n; k++) {
		const lt *r = sps[k]->ret;
		if (r->k != LT_INT || r->bits > 64)
			ctil_error(syms[k], "engine %s: entry %s returns %s; the evaluator takes an integer of 64 bits at most",
				   up, SYM_NAME(syms[k]), lt_str(r));
		if (list_length(FN_PARAMS(SYM_FN(syms[k]))) > CTIL_ENGINE_ARGS)
			ctil_error(syms[k], "engine %s: entry %s takes %d arguments; an engine's entry takes %d at most", up,
				   SYM_NAME(syms[k]), list_length(FN_PARAMS(SYM_FN(syms[k]))), CTIL_ENGINE_ARGS);
		fprintf(out, "static uint64_t ctil_engine_call_%d(const uint64_t *a)\n{\n\t(void)a;\n\t", k);
		fprintf(out, r->sgn ? "return (uint64_t)(int64_t)" PFX "%s(" : "return (uint64_t)" PFX "%s(", STR_P(cnames[k]));
		for (i = 0; i < list_length(FN_PARAMS(SYM_FN(syms[k]))); i++) {
			const lt *t = plts[k][i];
			if (t->k != LT_INT || t->bits > 64)
				ctil_error(syms[k], "engine %s: argument %d of entry %s is %s; the evaluator gives an integer of 64 "
						    "bits at most",
					   up, i + 1, SYM_NAME(syms[k]), lt_str(t));
			fprintf(out, t->sgn ? "%s(%s)ctil_engine_signed(a[%d])" : "%s(%s)a[%d]", i ? ", " : "", lt_ctype(t), i);
		}
		fprintf(out, ");\n}\n\n");
	}
	fprintf(out, "static const struct ctil_engine_entry ctil_engine_entries[] = {\n");
	for (k = 0; k < n; k++) {
		int na = list_length(FN_PARAMS(SYM_FN(syms[k])));
		fprintf(out, "\t{\"%s\", \"%s\", %d, {", SYM_HOME(syms[k]) ? SYM_HOME(syms[k])->name : "", SYM_NAME(syms[k]), na);
		for (i = 0; i < na; i++)
			fprintf(out, "%s%d", i ? ", " : "", plts[k][i]->sgn ? -plts[k][i]->bits : plts[k][i]->bits);
		fprintf(out, "%s}, %d, ctil_engine_call_%d},\n", na ? "" : "0",
			sps[k]->ret->sgn ? -sps[k]->ret->bits : sps[k]->ret->bits, k);
	}
	fprintf(out, "};\n\nconst struct ctil_engine ctil_engine_%s = {\"%s\", \"%s\", \"%s\", %d, ctil_engine_entries};\n", low,
		up, base ? base + 1 : path, hex, n);
}

void lower_program(FILE *out, const char *resolutes, const char *engine)
{
	L entries = program_entries(engine), e;
	sbuf wrappers = {0, 0, 0}, wprotos = {0, 0, 0}, ginit = {0, 0, 0};
	spec *s;
	gvar *g;
	int nent = list_length(entries), k = 0;
	L *esyms = ctil_alloc(sizeof(L) * (size_t)(nent ? nent : 1)), *ecnames = ctil_alloc(sizeof(L) * (size_t)(nent ? nent : 1));
	spec **esps = ctil_alloc(sizeof(spec *) * (size_t)(nent ? nent : 1));
	lt ***eplts = ctil_alloc(sizeof(lt **) * (size_t)(nent ? nent : 1));
	addr_entries = NIL;
	for (e = entries; CONSP(e); e = CDR(e), k++) {
		L sym = car(CAR(e)), cname = cdr(CAR(e)), p, decls = NIL, types = NIL;
		L fn;
		int n, i;
		lt **plt;
		spec *sp;
		if (!(SYM_FLAGS(sym) & SF_FBOUND) || KIND(SYM_FN(sym)) != K_FN)
			ctil_error(sym, "entry %s is not a function", SYM_NAME(sym));
		fn = SYM_FN(sym);
		n = list_length(FN_PARAMS(fn));
		if (n < 0)
			ctil_error(fn, "entry with a non-simple lambda list");
		parse_body(FN_BODY(fn), &decls, NULL);
		decl_types(decls, &types);
		plt = ctil_alloc(sizeof(lt *) * (size_t)(n ? n : 1));
		for (i = 0, p = FN_PARAMS(fn); i < n; i++, p = CDR(p)) {
			L dt = decl_type_of(types, CAR(p));
			if (dt == ABSENT)
				ctil_error(fn, "entry parameter %s needs a declared type", SYM_NAME(CAR(p)));
			plt[i] = lt_parse(dt, fn);
		}
		sp = get_spec(sym, fn, plt, n, fn);
		if (sp->state == 0)
			lower_spec(sp);
		esyms[k] = sym, ecnames[k] = cname, esps[k] = sp, eplts[k] = plt;
	}
	/* specs left provisional (state 0) are lowered again, now that what they call is known */
	for (;;) {
		spec *q;
		for (q = specs; q && q->state != 0; q = q->next)
			;
		if (!q)
			break;
		lower_spec(q);
		if (q->state == 0)
			ctil_error(q->fn, "types of %s do not settle", SYM_NAME(q->sym));
	}
	for (k = 0; k < nent; k++) {
		spec *sp = esps[k];
		L cname = ecnames[k];
		lt **plt = eplts[k];
		int n = sp->nargs, i;
		int vd = sp->ret->k == LT_NONE || sp->ret->k == LT_NIL;
		const char *abi = !engine && addr_entry_has(esyms[k]) ? "CTIL_SYSV_ABI " : "";
		sb_printf(&wrappers, "%s%s " PFX "%s(", abi, vd ? "void" : lt_ctype(sp->ret), STR_P(cname));
		sb_printf(&wprotos, "%s%s " PFX "%s(", abi, vd ? "void" : lt_ctype(sp->ret), STR_P(cname));
		for (i = 0; i < n; i++) {
			sb_printf(&wrappers, "%s%s a%d", i ? ", " : "", lt_ctype(plt[i]), i);
			sb_printf(&wprotos, "%s%s", i ? ", " : "", lt_ctype(plt[i]));
		}
		sb_printf(&wprotos, "%s);\n", n ? "" : "void");
		sb_printf(&wrappers, "%s)\n{\n\t%s%s(", n ? "" : "void", vd ? "" : "return ", sp->cname);
		for (i = 0; i < n; i++)
			sb_printf(&wrappers, "%sa%d", i ? ", " : "", i);
		sb_add(&wrappers, ");\n}\n\n");
	}
	addr_entries = NIL;
	FILE *final = out;
	out = tmpfile();
	if (!out)
		ctil_error(ABSENT, "cannot make a temporary file");
	fprintf(out, "/* Generated by ctil from the description. Do not edit. */\n");
	fprintf(out, "#define CTIL_PREFIX %s\n#define CTIL_ENV_PREFIX \"", ctil_prefix);
	{
		const char *p;
		for (p = ctil_prefix; *p; p++)
			putc(toupper((unsigned char)*p), out);
	}
	fprintf(out, "_\"\n");
	fprintf(out, "#include <stddef.h>\n#include <stdint.h>\n#include <math.h>\n#include \"ctilrt.h\"\n");
	if (engine)
		fprintf(out, "#include \"engine.h\"\n");
	{
		char buf[256], *tok;
		snprintf(buf, sizeof buf, "%s", resolutes);
		for (tok = strtok(buf, ","); tok; tok = strtok(NULL, ","))
			fprintf(out, "#include \"%s.h\"\n", tok);
	}
	fprintf(out, "\n");
	/* independent loops' workers (lw_independent): a resolute with workers defines both; else a C loop */
	fprintf(out, "#ifndef CTIL_PAR_FOR\n#define CTIL_PAR_FOR(fn, ctx, n) do { uint32_t ctil_i_; "
		     "for (ctil_i_ = 0; ctil_i_ < (n); ctil_i_++) (fn)((ctx), ctil_i_); } while (0)\n#endif\n"
		     "#ifndef CTIL_PAR_WORKER\n#define CTIL_PAR_WORKER() 0u\n#endif\n\n");
	fputs(structs_out.p ? structs_out.p : "", out);
	/* the entries first: lowered code may take their addresses */
	fputs(wprotos.p ? wprotos.p : "", out);
	free(wprotos.p);
	for (s = specs; s; s = s->next)
		fprintf(out, "%s;\n", s->proto);
	fprintf(out, "\n");
	for (g = gvars; g; g = g->next) {
		sbuf b = {0, 0, 0};
		if ((g->t->k == LT_STRUCT || g->t->k == LT_ARRAY) && leaves_of(g->t, GZERO_MIN) >= GZERO_MIN) {
			sbuf z = {0, 0, 0};
			if (gzero_stores(&z, g->t->k == LT_ARRAY ? fmt("(%s)", g->cname) : g->cname, SYM_VALUE(g->sym),
					 g->t, ABSENT, 0, g->sym) >= 0) {
				if (g->t->k == LT_STRUCT)
					fprintf(out, "static struct %s %s;\n", mangle("s_", g->t->sname), g->cname);
				else
					fprintf(out, "static %s %s[%ld];\n",
						g->t->elem->k == LT_STRUCT ? fmt("struct %s", mangle("s_", g->t->elem->sname))
									   : lt_ctype(g->t->elem),
						g->cname, g->t->n);
				sb_add(&ginit, z.p ? z.p : "");
				free(z.p);
				continue;
			}
			free(z.p);
		}
		if ((g->t->k == LT_STRUCT || g->t->k == LT_ARRAY) && value_zero(SYM_VALUE(g->sym), g->t)) {
			/* one {0}: no compiler asks for more braces around an all-zero aggregate */
			if (g->t->k == LT_STRUCT)
				fprintf(out, "static struct %s %s = {0};\n", mangle("s_", g->t->sname), g->cname);
			else
				fprintf(out, "static %s %s[%ld] = {0};\n",
					g->t->elem->k == LT_STRUCT ? fmt("struct %s", mangle("s_", g->t->elem->sname))
								   : lt_ctype(g->t->elem),
					g->cname, g->t->n);
			continue;
		}
		emit_init(&b, SYM_VALUE(g->sym), g->t, g->sym);
		if (g->t->k == LT_STRUCT)
			fprintf(out, "static struct %s %s = %s;\n", mangle("s_", g->t->sname), g->cname, b.p);
		else if (g->t->k == LT_ARRAY)
			fprintf(out, "static %s %s[%ld] = %s;\n",
				g->t->elem->k == LT_STRUCT ? fmt("struct %s", mangle("s_", g->t->elem->sname))
							   : lt_ctype(g->t->elem),
				g->cname, g->t->n, b.p);
		else
			fprintf(out, "static %s %s = %s;\n", lt_ctype(g->t), g->cname, b.p);
		free(b.p);
	}
	if (ginit.p) {
		/* the nonzero leaves of the large globals (before main: ELF .init_array). The empty asm
		 * keeps LLVM's GlobalOpt from running the constructor at compile time, which would put
		 * the stores back into an initialiser in .data */
		fprintf(out, "\n__attribute__((constructor)) static void ctil_globals_init(void)\n{\n"
			     "\t__asm__ __volatile__(\"\");\n%s}\n", ginit.p);
		free(ginit.p);
	}
	fprintf(out, "\n");
	emit_state(out);
	for (s = specs; s; s = s->next) {
		if (s->par)
			fputs(s->par, out);
		fprintf(out, "%s\n{\n%s}\n\n", s->proto, s->code);
	}
	fputs(wrappers.p ? wrappers.p : "", out);
	free(wrappers.p);
	if (engine)
		emit_engine(out, engine, esyms, ecnames, esps, eplts, k);
	/* PFX -> "<prefix>_" */
	rewind(out);
	{
		int ch;
		while ((ch = getc(out)) != EOF) {
			if (ch == PFX[0])
				fprintf(final, "%s_", ctil_prefix);
			else
				putc(ch, final);
		}
	}
	fclose(out);
}
