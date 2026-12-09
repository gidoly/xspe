/* ctil - xspe compiler: Common Lisp machine description -> C99.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compile-time object model. Everything here exists only while ctil runs;
 * nothing of it reaches the emulator binary. Memory is an arena that is
 * never freed (ctil is a short-lived build tool).
 */
#ifndef CTIL_LISP_H
#define CTIL_LISP_H

#include <setjmp.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>

#include "config.h"

/* ---- fixed-width (512-bit) two's complement integers (portable C99) ---- */

#define IV_WORDS 8
typedef struct {
	uint64_t w[IV_WORDS]; /* little-endian words */
} iv;

iv iv_from_i64(int64_t v);
iv iv_from_u64(uint64_t v);
int iv_sign(iv a); /* -1, 0, 1 */
int iv_negp(iv a);
int iv_cmp(iv a, iv b);
int iv_eq(iv a, iv b);
int iv_fits_i64(iv a);
int iv_fits_u64(iv a);
int64_t iv_to_i64(iv a);
uint64_t iv_lo(iv a); /* low 64 bits */
iv iv_neg(iv a, int *ovf);
iv iv_add(iv a, iv b, int *ovf);
iv iv_sub(iv a, iv b, int *ovf);
iv iv_mul(iv a, iv b, int *ovf);
/* floor = 0: truncate toward zero; floor = 1: toward -inf (CL floor) */
iv iv_div(iv a, iv b, int floor, iv *rem, int *ovf);
iv iv_and(iv a, iv b);
iv iv_or(iv a, iv b);
iv iv_xor(iv a, iv b);
iv iv_not(iv a);
iv iv_shl(iv a, int n, int *ovf); /* n >= 0 */
iv iv_sar(iv a, int n);           /* n >= 0 */
int iv_bit(iv a, int n);
/* CL integer-length: bits needed excluding sign */
int iv_length(iv a);
int iv_logcount(iv a);
/* write in radix 2..36 into buf (>= 270 bytes) */
char *iv_to_str(iv a, int radix, char *buf);
double iv_to_double(iv a);
float iv_to_float(iv a);

/* ---- objects ---------------------------------------------------------- */

enum kind {
	K_SYM,  /* first: a handle's kind 0, so that NIL, symbol 0, is the word 0 */
	K_CONS,
	K_INT,
	K_FLT,  /* single or double, see u.f.dbl */
	K_STR,
	K_CHR,
	K_PRIM, /* builtin function */
	K_FN,   /* interpreted closure or macro */
	K_VEC,  /* simple-vector */
	K_STRUCT, /* compile-time defstruct instance */
	K_HASH,   /* hash table (eq/eql/equal) */
	K_STREAM, /* string or file stream */
	K_PKG,    /* package */
	K_NKINDS
};

/* An object is a uint32_t handle: its top bit clear, bits 27..30 its kind, the low 27 its index in that
 * kind's container, one array per field (config.h bounds each); its top bit set, an integer immediate
 * (value.h). The word 0 is NIL, symbol 0. */
typedef uint32_t L;
#define CTIL_KIND_SHIFT 27
#define CTIL_INDEX_MASK 0x07FFFFFFu
#define H_KIND(x) ((int)((x) >> CTIL_KIND_SHIFT))
#define H_IDX(x) ((uint32_t)(x) & CTIL_INDEX_MASK)
#define H_MAKE(k, i) ((L)(((uint32_t)(k) << CTIL_KIND_SHIFT) | (uint32_t)(i)))
#define IMMP(x) (((x) & CTIL_IMM_BIT) != 0)

typedef L (*prim_fn)(L args, L form);
typedef struct pkg pkg;

/* symbol flags */
#define SF_SPECIAL 1u  /* defvar / defparameter */
#define SF_CONST 2u    /* defconstant, keywords, nil, t */
#define SF_BOUND 4u
#define SF_FBOUND 8u
#define SF_MACRO 16u   /* fn is a macro function */
#define SF_SPECOP 32u  /* special operator handled by eval */
#define SF_UNINTERNED 64u /* name is malloc'd, freed with the symbol */
#define SF_EXTERNAL 128u  /* external in its home package */
#define SF_NATIVE 256u    /* the evaluator calls a C version of the Lisp function it names (%NATIVE-EVAL) */

/* the objects' fields, by kind: index H_IDX(x) of each array of x's kind. Every array is static, sized at
 * its kind's bound (config.h): its address is fixed when ctil is linked, so an access loads no base, and the
 * pages a container never reaches are never touched. file and line: the source position of what the reader
 * made (and what took one from it) */
struct ctil_objs {
	struct {
		L car[CTIL_MAX_CONS], cdr[CTIL_MAX_CONS];
		unsigned short file[CTIL_MAX_CONS];
		unsigned line[CTIL_MAX_CONS];
	} cons;
	struct {
		const char *name[CTIL_MAX_SYMBOLS];
		L value[CTIL_MAX_SYMBOLS], fn[CTIL_MAX_SYMBOLS], plist[CTIL_MAX_SYMBOLS];
		unsigned flags[CTIL_MAX_SYMBOLS];
		unsigned id[CTIL_MAX_SYMBOLS]; /* stable order for emission */
		pkg *home[CTIL_MAX_SYMBOLS];   /* NULL: uninterned */
		unsigned short file[CTIL_MAX_SYMBOLS];
		unsigned line[CTIL_MAX_SYMBOLS];
	} sym;
	struct {
		iv v[CTIL_MAX_BIGNUMS]; /* the integers no immediate holds */
		unsigned short file[CTIL_MAX_BIGNUMS];
		unsigned line[CTIL_MAX_BIGNUMS];
	} i;
	struct {
		double v[CTIL_MAX_FLOATS];
		int dbl[CTIL_MAX_FLOATS];
		unsigned short file[CTIL_MAX_FLOATS];
		unsigned line[CTIL_MAX_FLOATS];
	} f;
	struct {
		char *p[CTIL_MAX_STRINGS];
		size_t n[CTIL_MAX_STRINGS];
		unsigned short file[CTIL_MAX_STRINGS];
		unsigned line[CTIL_MAX_STRINGS];
	} str;
	struct {
		int code[CTIL_MAX_CHARS];
		unsigned short file[CTIL_MAX_CHARS];
		unsigned line[CTIL_MAX_CHARS];
	} ch;
	struct {
		const char *name[CTIL_MAX_PRIMS];
		prim_fn fn[CTIL_MAX_PRIMS];
		int min[CTIL_MAX_PRIMS], max[CTIL_MAX_PRIMS]; /* max < 0: &rest */
		unsigned short file[CTIL_MAX_PRIMS];
		unsigned line[CTIL_MAX_PRIMS];
	} prim;
	struct {
		L name[CTIL_MAX_CLOSURES];
		L params[CTIL_MAX_CLOSURES]; /* lambda list */
		L body[CTIL_MAX_CLOSURES];
		L env[CTIL_MAX_CLOSURES];  /* lexical environment, see eval.c */
		L fenv[CTIL_MAX_CLOSURES]; /* lexical function environment */
		L pkg[CTIL_MAX_CLOSURES];  /* *PACKAGE* where it was defined: macros in the body expand there, as
					    * if compiled with its file */
		unsigned short file[CTIL_MAX_CLOSURES];
		unsigned line[CTIL_MAX_CLOSURES];
	} fn;
	struct {
		L *p[CTIL_MAX_VECTORS];
		size_t n[CTIL_MAX_VECTORS];
		unsigned short file[CTIL_MAX_VECTORS];
		unsigned line[CTIL_MAX_VECTORS];
	} vec;
	struct {
		L type[CTIL_MAX_STRUCTS]; /* symbol naming the defstruct */
		L *slots[CTIL_MAX_STRUCTS];
		size_t n[CTIL_MAX_STRUCTS];
		unsigned short file[CTIL_MAX_STRUCTS];
		unsigned line[CTIL_MAX_STRUCTS];
	} st;
	struct {
		L *keys[CTIL_MAX_HASHES], *vals[CTIL_MAX_HASHES];
		size_t cap[CTIL_MAX_HASHES], count[CTIL_MAX_HASHES], tombs[CTIL_MAX_HASHES]; /* tombs: removed
											   * slots, still
											   * probed */
		int test[CTIL_MAX_HASHES]; /* 0 eq, 1 eql, 2 equal, 3 equalp */
		unsigned short file[CTIL_MAX_HASHES];
		unsigned line[CTIL_MAX_HASHES];
	} h;
	struct {
		pkg *p[CTIL_MAX_PACKAGES];
		unsigned short file[CTIL_MAX_PACKAGES];
		unsigned line[CTIL_MAX_PACKAGES];
	} pk;
	struct {
		FILE *f[CTIL_MAX_STREAMS];   /* NULL: string stream */
		char *buf[CTIL_MAX_STREAMS]; /* string stream contents */
		size_t n[CTIL_MAX_STREAMS], cap[CTIL_MAX_STREAMS], pos[CTIL_MAX_STREAMS];
		int input[CTIL_MAX_STREAMS];
		unsigned short file[CTIL_MAX_STREAMS];
		unsigned line[CTIL_MAX_STREAMS];
	} sm;
};
extern struct ctil_objs g_objs;
/* each kind's file and line arrays, by kind */
extern unsigned short *const g_obj_file[K_NKINDS];
extern unsigned *const g_obj_line[K_NKINDS];

/* No object: what a lookup that found nothing returns, a slot never set. Not NIL, which is an object (the
 * empty list, false, the word 0): symbol 1, which is never made. */
#define ABSENT ((L)1)

/* Every field of an object is read and written through these, each an lvalue but KIND and INT_IV (an
 * immediate has neither a kind slot nor an iv slot). */
static inline int KIND(L o) { return IMMP(o) ? K_INT : H_KIND(o); }
static inline unsigned short *obj_file_p(L o)
{
	static unsigned short none;
	if (IMMP(o)) {
		none = 0;
		return &none;
	}
	return &g_obj_file[H_KIND(o)][H_IDX(o)];
}
static inline unsigned *obj_line_p(L o)
{
	static unsigned none;
	if (IMMP(o)) {
		none = 0;
		return &none;
	}
	return &g_obj_line[H_KIND(o)][H_IDX(o)];
}
#define OBJ_FILE(o) (*obj_file_p(o))
#define OBJ_LINE(o) (*obj_line_p(o))
#define CAR(x) (g_objs.cons.car[H_IDX(x)])
#define CDR(x) (g_objs.cons.cdr[H_IDX(x)])
#define SYM_NAME(o) (g_objs.sym.name[H_IDX(o)])
#define SYM_VALUE(o) (g_objs.sym.value[H_IDX(o)])
#define SYM_FN(o) (g_objs.sym.fn[H_IDX(o)])
#define SYM_PLIST(o) (g_objs.sym.plist[H_IDX(o)])
#define SYM_FLAGS(o) (g_objs.sym.flags[H_IDX(o)])
#define SYM_ID(o) (g_objs.sym.id[H_IDX(o)])
#define SYM_HOME(o) (g_objs.sym.home[H_IDX(o)])
#define FLT_V(o) (g_objs.f.v[H_IDX(o)])
#define FLT_DBL(o) (g_objs.f.dbl[H_IDX(o)])
#define STR_P(o) (g_objs.str.p[H_IDX(o)])
#define STR_N(o) (g_objs.str.n[H_IDX(o)])
#define CHR_CODE(o) (g_objs.ch.code[H_IDX(o)])
#define PRIM_NAME(o) (g_objs.prim.name[H_IDX(o)])
#define PRIM_FN(o) (g_objs.prim.fn[H_IDX(o)])
#define PRIM_MIN(o) (g_objs.prim.min[H_IDX(o)])
#define PRIM_MAX(o) (g_objs.prim.max[H_IDX(o)])
#define FN_NAME(o) (g_objs.fn.name[H_IDX(o)])
#define FN_PARAMS(o) (g_objs.fn.params[H_IDX(o)])
#define FN_BODY(o) (g_objs.fn.body[H_IDX(o)])
#define FN_ENV(o) (g_objs.fn.env[H_IDX(o)])
#define FN_FENV(o) (g_objs.fn.fenv[H_IDX(o)])
#define FN_PKG(o) (g_objs.fn.pkg[H_IDX(o)])
#define VEC_P(o) (g_objs.vec.p[H_IDX(o)])
#define VEC_N(o) (g_objs.vec.n[H_IDX(o)])
#define STRUCT_TYPE(o) (g_objs.st.type[H_IDX(o)])
#define STRUCT_SLOTS(o) (g_objs.st.slots[H_IDX(o)])
#define STRUCT_N(o) (g_objs.st.n[H_IDX(o)])
#define HASH_KEYS(o) (g_objs.h.keys[H_IDX(o)])
#define HASH_VALS(o) (g_objs.h.vals[H_IDX(o)])
#define HASH_CAP(o) (g_objs.h.cap[H_IDX(o)])
#define HASH_COUNT(o) (g_objs.h.count[H_IDX(o)])
#define HASH_TOMBS(o) (g_objs.h.tombs[H_IDX(o)])
#define HASH_TEST(o) (g_objs.h.test[H_IDX(o)])
#define PKG_P(o) (g_objs.pk.p[H_IDX(o)])
#define STREAM_F(o) (g_objs.sm.f[H_IDX(o)])
#define STREAM_BUF(o) (g_objs.sm.buf[H_IDX(o)])
#define STREAM_N(o) (g_objs.sm.n[H_IDX(o)])
#define STREAM_CAP(o) (g_objs.sm.cap[H_IDX(o)])
#define STREAM_POS(o) (g_objs.sm.pos[H_IDX(o)])
#define STREAM_INPUT(o) (g_objs.sm.input[H_IDX(o)])
iv int_iv(L o); /* an integer's value, immediate or not */
#define INT_IV(o) int_iv(o)

/* NIL is symbol 0, the word 0: a constant, so that a test of NIL loads nothing and C truth is Lisp truth
 * (lisp_init_symbols makes it first and checks) */
#define NIL ((L)0)
extern L T;
/* frequently used symbols */
extern L S_QUOTE, S_QUASI, S_UNQUOTE, S_UNQUOTE_SPLICING, S_FUNCTION,
    S_LAMBDA, S_OPTIONAL, S_REST, S_BODY, S_KEY, S_AUX, S_ALLOW_OTHER_KEYS,
    S_WHOLE, S_ENVIRONMENT, S_DECLARE;

/* ---- allocation and garbage collection ------------------------------------ */

/* Every Lisp object is a cell of a garbage-collected heap. Roots: the symbol
 * table, registered static variables and root functions, and a conservative
 * scan of the C stack and registers (the evaluator keeps objects in C
 * locals). Variable-size parts (strings, vectors, slots, hash arrays) are
 * malloc'd and freed with their cell. ctil_alloc is a never-freed arena for
 * C-side data (lowering) and must not hold the only reference to a cell. */
L obj_new(int kind);
L *absent_slots(size_t n); /* N objects, each ABSENT (zeroed memory would be N NILs) */
L obj_clone(L o);                 /* shallow copy of a cell (K_FN only) */

/* The evaluator's stack: the conses an evaluation needs only while it runs (a call's argument
 * list, the bindings of a lambda list, LET and MULTIPLE-VALUE-BIND, the entries of BLOCK and
 * TAGBODY) come from it and go back when their form returns or is left, so they cost the garbage
 * collector nothing. A form keeps estk_top before it pushes and gives back to it (estk_release) at
 * its end; a non-local exit gives back to its target frame's mark. Whatever could keep one of them
 * past that copies it to the heap first (estk_copy): a closure's environment, a &rest list, LIST,
 * VALUES. The collector stops ctil if a heap object or a root holds one. Its conses are a fixed range of the
 * cons container's (CTIL_MAX_FRAME_SLOTS of them), so a handle steps through them as an index does. */
extern L estk, estk_top, estk_end;
void estk_full(void);
/* under AddressSanitizer the conses given back are poisoned, so that a read of one is reported
 * where it happens */
#if defined(__SANITIZE_ADDRESS__)
#define CTIL_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define CTIL_ASAN 1
#endif
#endif
#ifdef CTIL_ASAN
#include <sanitizer/asan_interface.h>
#endif
/* the conses pushed since MARK go back */
static inline void estk_release(L mark)
{
#ifdef CTIL_ASAN
	if (estk_top > mark) {
		ASAN_POISON_MEMORY_REGION(&CAR(mark), (size_t)(estk_top - mark) * sizeof(L));
		ASAN_POISON_MEMORY_REGION(&CDR(mark), (size_t)(estk_top - mark) * sizeof(L));
	}
#endif
	estk_top = mark;
}
static inline int in_estk(L x) { return (uint32_t)(x - estk) < (uint32_t)(estk_end - estk); }
static inline L estk_cons(L a, L d)
{
	L c;
	if (estk_top == estk_end)
		estk_full();
	c = estk_top++;
#ifdef CTIL_ASAN
	ASAN_UNPOISON_MEMORY_REGION(&CAR(c), sizeof(L));
	ASAN_UNPOISON_MEMORY_REGION(&CDR(c), sizeof(L));
#endif
	g_objs.cons.file[H_IDX(c)] = 0;
	g_objs.cons.line[H_IDX(c)] = 0;
	CAR(c) = a;
	CDR(c) = d;
	return c;
}
L estk_copy(L x); /* X with every cons of the evaluator's stack it reaches copied to the heap */
void gc_init(void *stack_bottom);
void gc_root(L *p);               /* a static variable holding an object */
void gc_root_fn(void (*fn)(void)); /* called at mark time; uses gc_mark */
void gc_pre_fn(void (*fn)(void));  /* called before each collection (caches) */
void gc_mark(L o);
void gc_collect(void);
extern size_t ctil_made;  /* objects made since the last collection */
extern int ctil_cut_due;  /* CTIL_PHASE_OBJECTS were made, or a container used half the room it had left */
L gc_cut(L keep);         /* a collection, KEEP kept: what a call returns */
/* the end of a call: where a collection runs, once one is due */
static inline L phase_end(L r) { return ctil_cut_due ? gc_cut(r) : r; }
extern int gc_enabled;

void *ctil_alloc(size_t n);
char *ctil_strdup(const char *s, size_t n);

L cons(L a, L d);
L mk_int(iv v);
L mk_int64(int64_t v);
L mk_flt(double v, int dbl);
L mk_str(const char *p, size_t n);
L mk_chr(int c);
L mk_vec(size_t n, L init);
/* C-side interning: a name starting with ':' is a keyword, any other name a
 * COMMON-LISP symbol (ctil's own builtins live there) */
L intern(const char *name);          /* name is already in canonical case */
L intern_n(const char *name, size_t n);

/* ---- packages ---------------------------------------------------------- */

struct pkg {
	L obj;        /* the K_PKG object */
	char *name;
	L nicknames;  /* list of strings */
	L *tab;       /* present symbols, by name */
	size_t cap, count;
	pkg **use;
	int nuse, usecap;
	pkg *next;
};

extern pkg *pkg_cl, *pkg_user, *pkg_kw;
pkg *pkg_make(const char *name);
pkg *pkg_find(const char *name);       /* by name or nickname */
pkg *pkg_designator(L x, L form);      /* package, string or symbol */
pkg *cur_pkg(void);                    /* the value of *PACKAGE* */
/* status: 0 none, 1 internal, 2 external, 3 inherited */
L pkg_find_symbol(pkg *p, const char *name, size_t n, int *status);
L pkg_intern(pkg *p, const char *name, size_t n);
void pkg_import(pkg *p, L sym);
void pkg_export(pkg *p, L sym);
void pkg_use(pkg *p, pkg *u);
L pkg_all(void);                        /* list of package objects */
void pkg_seal_cl(L names);             /* strings: COMMON-LISP's external names */
L sym_in(const char *pkgname, const char *name); /* existing symbol or NULL */
L make_symbol(const char *name);     /* uninterned (gensym) */
L mk_prim(const char *name, prim_fn fn, int min, int max);
void defprim(const char *name, prim_fn fn, int min, int max);

#define CONSP(x) (KIND(x) == K_CONS)
#define SYMBOLP(x) (KIND(x) == K_SYM)
#define INTP(x) (KIND(x) == K_INT)
#define STRP(x) (KIND(x) == K_STR)
#define LISTP(x) ((x) == NIL || CONSP(x))

L car(L x);
L cdr(L x);
L nth(int n, L x);
L list1(L a);
L list2(L a, L b);
L list3(L a, L b, L c);
L list4(L a, L b, L c, L d);
int list_length(L x); /* -1 if not a proper list */
L nreverse(L x);
L append2(L a, L b);
int is_keyword(L x);

/* ---- source files & errors ---------------------------------------------- */

int ctil_add_file(const char *path);
const char *ctil_file_name(int id);

extern jmp_buf *ctil_err_jmp;
extern char ctil_err_msg[1024];
/* raise an error with a position taken from form (may be NULL) */
void ctil_error(L form, const char *fmt, ...)
#if defined(__GNUC__)
    __attribute__((noreturn, format(printf, 2, 3)))
#endif
    ;
extern L ctil_cur_form; /* innermost form with a source position */

/* ---- reader / printer --------------------------------------------------- */

typedef struct reader {
	const char *p, *end;
	const char *base;
	int file;
	unsigned line;
	int suppress; /* *READ-SUPPRESS*: skipping a #+/#- form */
	L labels;     /* #n= labels of the form: an EQL table n -> object (the table while it is read), or NIL */
} reader;

void reader_init(reader *r, const char *text, size_t n, int file);
/* returns 0 at end of input, 1 with *out set */
int read_form(reader *r, L *out);
/* reads a whole file; returns list of forms */
L read_file(const char *path);
L read_from_string(const char *s, size_t n, size_t *consumed);

/* features for #+ / #- */
void add_feature(const char *kw);

void prin1(FILE *f, L x);
void princ(FILE *f, L x);
/* to an allocated string */
char *print_to_string(L x, int escape);
char *print_lisp(L x, int escape); /* the same for PRIN1, PRINC and FORMAT: *PRINT-READABLY* */

/* ---- hash tables, equality, streams (builtin.c) ------------------------- */

L mk_hash(int test);
L hash_get(L h, L key, int *found);
void hash_put(L h, L key, L val);
int hash_rem(L h, L key);
int eql(L a, L b);
int equal(L a, L b);
L mk_string_stream(int input, const char *s, size_t n);
void stream_write(L s, const char *p, size_t n);
L stream_string(L s); /* string output stream contents */
void builtins_init(void);
void sat_init(void); /* sat.c: the AIG and CDCL primitives */
void mca_init(void); /* mca.c: the x86 block/DAG MCA cost primitives */
void feg_init(void); /* feg.c: the flat-array C e-graph primitives */
void fuse_init(void); /* fuse.c: DAG fusion cover, ranges, and demanded bits */
void rules_init(void); /* rules.c: Ruler-style rule inference primitives */
void poly_init(void); /* poly.c: exact modular polynomial identity prover mod 2^w */
void region_init(void); /* region.c: disjoint-region and non-alias queries */
void holes_init(void); /* holes.c: constant-hole templates, GF(2) affine, snippet DB */
void stoke_init(void); /* stoke.c: STOKE MCMC superoptimizer (CPU + Vulkan GPU) */
void worker_init(void); /* worker.c: worker processes for a search on all cores */
void digest_init(void); /* digest.c: the digest of what an evaluation read, for a search's cache */
/* digest.c: an input of %INPUT-DIGEST (its kind, then two parts) */
void ctil_note_input(const char *kind, const void *a, size_t na, const void *b, size_t nb);
/* ... and of the run cache: a file loaded (its bytes), opened for reading (read whole here), probed, an
 * environment value read (NULL: not set) */
void ctil_note_load(const char *path, const void *bytes, size_t n);
void ctil_note_file(const char *path);
void ctil_note_probe(const char *path, int there);
void ctil_note_env(const char *name, const char *value);
/* digest.c: SHA-256 (FIPS 180-4) */
typedef struct {
	uint32_t h[8];
	uint64_t n; /* bytes so far */
	unsigned char buf[64];
	unsigned used;
} ctil_sha256;
void ctil_sha_init(ctil_sha256 *s);
void ctil_sha_add(ctil_sha256 *s, const void *data, size_t n);
void ctil_sha_end(ctil_sha256 *s, unsigned char out[32]);
void ctil_sha_hex(const unsigned char d[32], char hex[65]);
unsigned char *ctil_read_whole(const char *path, size_t *n); /* a file in a buffer of its own, NULL: cannot be read */
int ctil_self_digest(unsigned char out[32]); /* of ctil's own binary; 0: it cannot be read */
/* paths.c: the prelude and the symbols' file, where this build's tree has them */
#define CTIL_LISP_PATH_MAX 4096
extern const char ctil_lisp_paths[2][CTIL_LISP_PATH_MAX];
/* runcache.c: a whole run kept in a cache outside the tree (ctil --cache DIR). runcache_take: 1 when a
 * kept run with the same inputs was taken (its output is out, the run is over), 0 when this run goes on, to
 * be kept by runcache_keep once it ended well */
int runcache_take(const char *dir, long max_mib, const char *mode, const char *out, const char *resolutes,
		  const char *prefix, int nfiles, char **files);
void runcache_keep(void);
void runcache_static_load(void); /* main.c: the next load is of a file ctil was started with */
int runcache_notes(void); /* whether this run's inputs are noted for the cache */
void runcache_note_load(const char *path, const void *bytes, size_t n, const char *hex);
void runcache_note(const char *kind, const char *name, const char *state);
void runcache_wrote(const char *path); /* the Lisp opened PATH for writing: the run is not kept */
void runcache_note_gpu(void); /* the Lisp asked STOKE's Vulkan device something: an input of the run */
const char *runcache_notes_path(void);
void runcache_attach_notes(const char *path);
extern const char *ctil_argv0; /* the path ctil was started by (main.c) */
void worker_boot(int argc, char **argv); /* main.c: save arguments, attach a Win32 worker child if spawned */
int worker_is_child(void);               /* 1 when running as a spawned worker child */
int worker_in_replay(void);              /* 1 while a spawned worker child replays setup before its map */
int worker_replay_cache_read(unsigned char **out, size_t *n); /* 1 if replayed (OUT/N set), 0 otherwise */
void worker_record_cache_read(const unsigned char *p, size_t n);
void worker_fail(const char *msg); /* in a worker: send MSG to ctil and end; else nothing */
L std_output(void);

/* ---- evaluator ----------------------------------------------------------- */

void eval_init(void);
L eval(L form, L env, L fenv);
L eval_toplevel(L form);
L eval_null_env(L form);
L apply_fn(L fn, L args);
/* the C versions of a few prelude functions the evaluator runs instead of their Lisp
 * definitions, which the lowering keeps using (builtin.c's natives) */
typedef L (*native_fn)(L fn, L args, L form);
native_fn native_of(L fn, int *values);
/* engine.c's: an engine's entry run as its C (%ENGINE), or NULL */
native_fn engine_native(L fn);
int engine_file(const char *name); /* the file that called (%engine 'NAME), 0: none did */
void engine_init(void);

/* synth.c's */
L synth_native_enumerate(L fn, L args, L form);
/* blast.c's: src/isel/prove.lisp's bit vectors and AIG gates */
L blast_native_aig_and(L fn, L args, L form);
L blast_native_aig_or(L fn, L args, L form);
L blast_native_aig_xor(L fn, L args, L form);
L blast_native_aig_mux(L fn, L args, L form);
L blast_native_bit(L fn, L args, L form);
L blast_native_const(L fn, L args, L form);
L blast_native_trim(L fn, L args, L form);
L blast_native_before(L fn, L args, L form);
L blast_native_unsigned(L fn, L args, L form);
L blast_native_input(L fn, L args, L form);
L blast_native_low(L fn, L args, L form);
L blast_native_sext(L fn, L args, L form);
L blast_native_not(L fn, L args, L form);
L blast_native_logic(L fn, L args, L form);
L blast_native_add(L fn, L args, L form);
L blast_native_neg(L fn, L args, L form);
L blast_native_sub(L fn, L args, L form);
L blast_native_mul(L fn, L args, L form);
L blast_native_mux(L fn, L args, L form);
L blast_native_eq(L fn, L args, L form);
L blast_native_lt(L fn, L args, L form);
L blast_native_zerop(L fn, L args, L form);
L blast_native_shl_const(L fn, L args, L form);
L blast_native_shr_const(L fn, L args, L form);
L blast_native_shl_var(L fn, L args, L form);
L blast_native_shr_var(L fn, L args, L form);
L blast_native_integer_length(L fn, L args, L form);
L blast_native_logcount(L fn, L args, L form);
L blast_native_lits_equal(L fn, L args, L form);
/* sat.c's graph, for blast.c */
int sat_lit_ok(int64_t v);
uint32_t sat_input(void);
uint32_t sat_and(uint32_t a, uint32_t b);
uint32_t sat_or(uint32_t a, uint32_t b);
uint32_t sat_xor(uint32_t a, uint32_t b);
uint32_t sat_mux(uint32_t s, uint32_t t, uint32_t e);
/* special bindings from C */
size_t special_mark(void);
void special_bind(L sym, L val);
void special_unbind_to(size_t mark);
L apply_lisp(L fn, L args);
L macroexpand_1(L form, L fenv, int *expanded);
L macroexpand(L form, L fenv);
L macro_key(L fenv);
int macro_key_eq(L key, L fenv);
void load_file(const char *path);
L parse_body(L body, L *decls, L *doc);
L fn_name_sym(L name); /* NAME or (SETF NAME) -> symbol */
extern L code_pkg;     /* package of the code being run or lowered (ABSENT: *PACKAGE*) */
L call_values(L list); /* set multiple values, return primary */
extern int mv_set;
extern L mv_list;
L qq_expand_eval(L x, L env, L fenv, int depth);
int truthy(L x);
#define BOOL(c) ((c) ? T : NIL)

/* emission hooks (lower.c) */
void lower_init(void);
void lower_note_toplevel(L form);

#endif
