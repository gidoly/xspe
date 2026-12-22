/* Lowering of the static runtime subset to C99: shared declarations.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_LOWER_H
#define CTIL_LOWER_H

#include "lisp.h"

/* ---- growable strings ---------------------------------------------------- */

typedef struct {
	char *p;
	size_t n, cap;
} sbuf;

void sb_add(sbuf *b, const char *s);
void sb_addn(sbuf *b, const char *s, size_t n);
void sb_printf(sbuf *b, const char *fmt, ...)
#if defined(__GNUC__)
    __attribute__((format(printf, 2, 3)))
#endif
    ;
char *sb_take(sbuf *b); /* arena copy; resets b */
char *fmt(const char *f, ...)
#if defined(__GNUC__)
    __attribute__((format(printf, 1, 2)))
#endif
    ;

/* ---- runtime types ----------------------------------------------------------- */

enum {
	LT_BOT,    /* unknown yet (fixpoint) */
	LT_INT,    /* exact integer of sgn/bits */
	LT_BOOL,   /* generalized boolean known to be t or nil */
	LT_NIL,    /* the constant nil */
	LT_F32,
	LT_F64,
	LT_STRUCT, /* pointer to struct sname */
	LT_ARRAY,  /* pointer to elem[n] */
	LT_STR,    /* string literal (host calls only) */
	LT_KW,     /* a keyword: its number (kw_id), never nil; isconst/cval when known */
	LT_MV,     /* multiple values (two or more): a struct of NV members of types VS */
	LT_NONE    /* no usable value (void, or incompatible join) */
};

typedef struct lt {
	int k;
	int sgn;   /* LT_INT: signed */
	int bits;  /* LT_INT: width (1..256); signed includes the sign bit */
	L sname;   /* LT_STRUCT */
	struct lt *elem; /* LT_ARRAY */
	long n;          /* LT_ARRAY */
	int local;       /* LT_ARRAY: a MAKE-ARRAY's storage in its C block, which must not leave its function */
	char *ne;        /* LT_ARRAY: a local array of a size known at run time alone (a C99 VLA): the C name of its
	                    size, n then -1 */
	int isconst;     /* LT_INT parameter: the specialisation's constant value */
	iv cval;
	int nv;          /* LT_MV */
	struct lt **vs;  /* LT_MV */
} lt;

lt *lt_int(int sgn, int bits);
lt *lt_k(int k);
int lt_same(const lt *a, const lt *b);
lt *lt_join(lt *a, lt *b);
lt *lt_parse(L spec, L form);        /* Lisp type specifier -> lt (NULL for T) */
L expand_deftype(L spec, L form);    /* expand deftype aliases (errors after 32 rounds) */
const char *lt_ctype(const lt *t);   /* storage C type */
char *lt_str(const lt *t);           /* for messages */

/* ---- entry ----------------------------------------------------------------- */

/* lower every function reachable from *CTIL-ENTRIES* into out; ENGINE not null: from engine ENGINE's
 * entries instead (*CTIL-ENGINES*), with its table for the evaluator (engine.h) */
void lower_program(FILE *out, const char *resolutes, const char *engine);
/* lower every function reachable from *CTIL-ENTRIES* directly to a CBCEXE04 binary image (lower_cbc.c) */
void lower_program_cbc(FILE *out, const char *resolutes, int native_mode);
/* ctil --gpu-calibrate FILE: this machine's GPU slots as the probes measured them, for --gpu-cal (lower.c) */
int ctil_gpu_calibrate(const char *path);

/* eval.c: the symbols a lambda may reference (an over-approximation) */
L lambda_refs(L params, L body, L fenv);

/* eval.c: a function environment with macrolet's local macros added */
L fenv_add_macrolet(L defs, L fenv);

#endif
