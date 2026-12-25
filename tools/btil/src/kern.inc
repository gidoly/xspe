/* kern.inc - an independent loop's body as a multi-target GPU kernel: kernplan's graph of it, its calls inlined
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by lower.c, after the workers' plan (docs/ctil.md, "Independent loops", "GPU kernels").
 *
 * With a calibrated GPU (--gpu-plan) or --multi-target, plancore may plan an independent loop +PLNK-GPU+: its body
 * as a kernel, one invocation an iteration, that kernplan (tools/ctil/src/kernplan.lisp) compiles across all proved
 * compute targets in *KERN-TARGETS*. This file walks the body into kernplan's graph (the RVSDG of src/core/grv.lisp):
 *
 *   - a call of a function of the program is inlined: its parameters are bound to the arguments with the
 *     types of the specialisation the C lowering made for such arguments (kn_spec), and its body is walked in
 *     a scope of its own, where it reads that specialisation's types (the type store). A form the C lowered
 *     rewritten (a recognised loop, a fused LET*) is walked as the C lowered it (MEMO_LOWERED_AS). A function
 *     that calls itself, a host function, a closure and &optional, &key or &rest parameters are refused;
 *   - a DOTIMES, and a TAGBODY of a loop (a tag, the body, a GO back to it at its end, then an end tag:
 *     LOOP's and DO's expansions), become a θ of the variables the body assigns. A RETURN-FROM, and a GO to
 *     the end tag, set a flag of their target: the forms after one that may leave run under a γ of the
 *     flags, and a θ stops on them;
 *   - an array is a buffer: a global's, a slot of the struct a global holds (an engine's store), or a
 *     variable around the loop; a value the body only reads (a variable around the loop, a global, a
 *     counter of a store) is a parameter word;
 *   - every value is the one the C computes: an integer exact in 32 or 64 bits, or, under a modulus its
 *     consumer takes (LOGAND of a constant, LDB, THE, WRAP), its low bits. A sum or a difference of 65 bits
 *     traps (below) where it passes 64; another value that may need more than 64 bits where it is needed
 *     exactly is refused. Where the C checks (an index against its array, a narrowing into a variable, a
 *     parameter or an element, a divisor of 0), the kernel checks too: an iteration that fails a check sets
 *     bit 31 of the dispatch's counter word, and the dispatch then drops the GPU's results and runs the loop
 *     on the CPU, which traps as the C does (gpudisp.c's ctil_gpu_for). A check the C proved away costs the
 *     kernel a compare, never a different answer.
 *
 * The walk runs twice: first to learn the buffers and the parameters, and whether kernplan takes the body (the
 * facts plancore prices, kn_inspect), then with their final words for the kernel itself (kn_emit). A walk that
 * meets what it cannot lower says why (--plan-debug and the GPU's refusal print it); the loop stays on the
 * CPU. */

/* ---- kernplan's entries (tools/ctil/src/kernplan.lisp) ----------------------------------------------------- */

enum {
	GRVK_TY_U32 = 1,
	GRVK_TY_BOOL = 2,
	GRVK_TY_STATE = 3,
	GRVK_TY_U64 = 5
};

enum {
	GRVK_OP_ADD = 0, GRVK_OP_SUB = 1, GRVK_OP_MUL = 2,
	GRVK_OP_AND = 3, GRVK_OP_OR = 4, GRVK_OP_XOR = 5, GRVK_OP_NOT = 6,
	GRVK_OP_SHL = 7, GRVK_OP_SHR = 8, GRVK_OP_ASR = 9,
	GRVK_OP_UDIV = 10, GRVK_OP_UREM = 11, GRVK_OP_SDIV = 12, GRVK_OP_SREM = 13,
	GRVK_OP_EQ = 14, GRVK_OP_NE = 15, GRVK_OP_ULT = 16, GRVK_OP_ULE = 17,
	GRVK_OP_SLT = 18, GRVK_OP_SLE = 19, GRVK_OP_POPCNT = 20, GRVK_OP_CLZ = 21,
	GRVK_OP_SELECT = 22,
	GRVK_OP_BAND = 23, GRVK_OP_BOR = 24, GRVK_OP_BXOR = 25, GRVK_OP_BNOT = 26,
	GRVK_OP_FADD = 27, GRVK_OP_FSUB = 28, GRVK_OP_FMUL = 29,
	GRVK_OP_FDIV = 32, GRVK_OP_FSQRT = 33, GRVK_OP_FMIN = 34, GRVK_OP_FMAX = 35,
	GRVK_OP_FLT = 44, GRVK_OP_FLE = 45, GRVK_OP_FEQ = 46, GRVK_OP_FNE = 47,
	GRVK_OP_I2F = 50, GRVK_OP_U2F = 51,
	GRVK_OP_SEXT64 = 55, GRVK_OP_ZEXT64 = 56, GRVK_OP_TRUNC64 = 57, GRVK_OP_HI64 = 58,
	GRVK_OP_PACK64 = 59,
	GRVK_OP_ADD64 = 60, GRVK_OP_SUB64 = 61, GRVK_OP_MUL64 = 62,
	GRVK_OP_AND64 = 63, GRVK_OP_OR64 = 64, GRVK_OP_XOR64 = 65, GRVK_OP_NOT64 = 66,
	GRVK_OP_SHL64 = 67, GRVK_OP_SHR64 = 68, GRVK_OP_ASR64 = 69,
	GRVK_OP_UDIV64 = 70, GRVK_OP_UREM64 = 71, GRVK_OP_SDIV64 = 72, GRVK_OP_SREM64 = 73,
	GRVK_OP_EQ64 = 74, GRVK_OP_NE64 = 75, GRVK_OP_ULT64 = 76, GRVK_OP_ULE64 = 77,
	GRVK_OP_SLT64 = 78, GRVK_OP_SLE64 = 79, GRVK_OP_SELECT64 = 80
};

#define GRVK_ATOMIC_OR 2u
#define KN_TRAP_BIT UINT32_C(0x80000000) /* of the counter word: an iteration failed a check (gpudisp.c) */

/* the entry NAME of registered kernel engine ENG (NULL defaults to "KERNPLAN"), or NULL in a ctil built
 * without it (ctil1, ctil2); the (engine, entry) pairs asked are few */
static const struct ctil_engine_entry *kern_entry_on(const char *eng, const char *name)
{
	static const char *seen_eng[128];
	static const char *seen_name[128];
	static const struct ctil_engine_entry *found[128];
	static int nseen;
	int i, k;
	if (!eng)
		eng = "KERNPLAN";
	for (i = 0; i < nseen; i++)
		if ((seen_eng[i] == eng || !strcmp(seen_eng[i], eng)) &&
		    (seen_name[i] == name || !strcmp(seen_name[i], name)))
			return found[i];
	for (i = 0; ctil_engines[i]; i++)
		if (!strcmp(ctil_engines[i]->name, eng))
			for (k = 0; k < ctil_engines[i]->n; k++)
				if (!strcmp(ctil_engines[i]->entries[k].name, name)) {
					if (nseen < 128) {
						seen_eng[nseen] = ctil_engines[i]->name;
						seen_name[nseen] = name;
						found[nseen++] = &ctil_engines[i]->entries[k];
					}
					return &ctil_engines[i]->entries[k];
				}
	return NULL;
}

static uint64_t kern_call_on(const char *eng, const char *name, const uint64_t *a)
{
	const struct ctil_engine_entry *e = kern_entry_on(eng, name);
	if (!e)
		ctil_error(ABSENT, "kernel engine %s has no entry %s", eng ? eng : "KERNPLAN", name);
	return e->call(a);
}

static uint32_t kern_q_on(const char *eng, const char *name, uint64_t a0, uint64_t a1)
{
	uint64_t a[8];
	a[0] = a0, a[1] = a1, a[2] = a[3] = a[4] = a[5] = a[6] = a[7] = 0;
	return (uint32_t)kern_call_on(eng, name, a);
}

typedef struct {
	const char *eng;
	uint32_t local_tid;
} kern_target_ref;

/* enumerate all registered engines exposing KERN-RESET + KERN-TARGET-COUNT in ctil_engines[] order */
static uint32_t kern_collect_targets(kern_target_ref *out, uint32_t cap)
{
	uint32_t nt = 0, i, k, cnt;
	for (i = 0; ctil_engines[i] && nt < cap; i++) {
		const char *ename = ctil_engines[i]->name;
		if (!kern_entry_on(ename, "KERN-RESET") || !kern_entry_on(ename, "KERN-TARGET-COUNT"))
			continue;
		cnt = kern_q_on(ename, "KERN-TARGET-COUNT", 0, 0);
		for (k = 0; k < cnt && nt < cap; k++) {
			out[nt].eng = ename;
			out[nt].local_tid = k;
			nt++;
		}
	}
	return nt;
}

static void kern_target_name_on(const char *eng, uint32_t local_tid, char *buf, size_t cap)
{
	size_t i = 0;
	while (i + 1u < cap) {
		uint32_t ch = kern_q_on(eng, "KERN-TARGET-NAME-BYTE", local_tid, (uint64_t)i);
		if (!ch)
			break;
		buf[i++] = (char)ch;
	}
	buf[i] = '\0';
}

/* ---- the walk's values --------------------------------------------------------------------------------------- */

#define KN_VARS 1024   /* variables in scope at once, the inlined functions' included */
#define KN_EXITS 128   /* BLOCKs and loops' end tags in scope at once */
#define KN_CALLS 64    /* inlined calls nested */
#define KN_CARRY 224   /* values a γ or θ carries (kernplan: 239 a θ, 240 a γ) */

enum { KV_NIL, KV_BOOL, KV_INT, KV_F32, KV_ARR, KV_OBJ, KV_BOT };

/* a value: KV_NIL (NIL, or no value), KV_BOOL (T or NIL, a bool node), KV_INT (an integer: a u32 node, or a u64
 * one when W64; SGN when it may be negative, in two's complement; it fits BITS bits, its sign's included when
 * SGN; EXACT when the node holds it, else only its low 32 or 64 bits, which a consumer taking it modulo
 * 2^n wants), KV_F32 (a float's bits), KV_ARR (buffer BUF), KV_OBJ (the struct the global OBJ holds), KV_BOT
 * (the form leaves: a RETURN-FROM, a GO). KC: a constant, KV its bits */
typedef struct {
	uint32_t id;
	uint8_t k, w64, sgn, bits, exact, kc;
	int16_t buf;
	uint64_t kv;
	L obj;
	lt *t;
} kval;

/* a variable of the walk: its value is in its representation (REP64, its type's range) at every point, so
 * that a γ's arms and a θ's iterations agree on it. T: its C type, when the C has one (declared, or in the
 * type store); DECL: declared (an assignment narrows with a check). PSEUDO: a flag or a value of an exit, or
 * the trap: never found by name */
typedef struct {
	L sym;
	kval v;
	lt *t;
	uint8_t decl, pseudo, rep64, repsgn, repbits;
} kvar;

/* a target a form may leave to: a BLOCK (GO 0) or a loop's end tag (GO 1) of the scope FRAME; FLAG the
 * variable that says it was left to, RES the one of its value (-1: none wanted); RK the kind of value it is
 * given (learnt by a dry walk) */
typedef struct {
	L name;
	int go, frame, flag, res;
	kval rk;
} kexit;

typedef struct {
	const char *eng;     /* registered kernel engine name (e.g. "KERNPLAN", "KERNGFX9") */
	fctx *c;             /* the function of the loop: its variables around the loop */
	gpu_loop_info *gi;   /* the buffers and the parameters */
	int pass;            /* 1: learn them (no buffer is final); 2: the kernel */
	int dry;             /* a walk that learns the kinds of values only: no node is made */
	uint32_t spid;       /* the specialisation whose forms are walked: its type store */
	L fenv;
	int frame, base;     /* the scope (0 the loop's function, one per inlined call) and its first variable */
	int nframes;
	kvar vars[KN_VARS];
	int nvars;
	kexit exits[KN_EXITS];
	int nexits;
	int trap;            /* the variable of the trap flag */
	uint32_t gid_id;     /* grvk node id of the loop's iteration variable (exact 0..n-1) */
	L calls[KN_CALLS];
	int ncalls;
	uint32_t buf_off[GPU_MAX_BUFS];
	uint32_t sc_id[GPU_MAX_SCALARS];
	long budget;         /* forms walked */
	int failed;
	const char *why;
	L why_form;
	uint32_t why_flag;   /* PLNK_FLAG_... of the refusal (0: the kernel lowering's own) */
} kctx;

static kval kn_expr(kctx *k, L form, int want, int modw);
static kval kn_progn(kctx *k, L forms, int want, int modw);

static kval kv_mk(int kind)
{
	kval v;
	memset(&v, 0, sizeof v);
	v.k = (uint8_t)kind;
	v.buf = -1;
	v.obj = ABSENT;
	return v;
}

static void *kn_alloc(size_t n)
{
	void *p = calloc(1, n);
	if (!p)
		ctil_error(ABSENT, "out of memory lowering a GPU kernel");
	return p;
}

static kval kv_int(uint32_t id, int w64, int sgn, int bits, int exact)
{
	kval v = kv_mk(KV_INT);
	v.id = id;
	v.w64 = (uint8_t)(w64 != 0);
	v.sgn = (uint8_t)(sgn != 0);
	v.bits = (uint8_t)(bits < 1 ? 1 : bits > 64 ? 64 : bits);
	v.exact = (uint8_t)(exact != 0);
	return v;
}

static kval kv_bool(uint32_t id)
{
	kval v = kv_mk(KV_BOOL);
	v.id = id;
	return v;
}

static kval kn_fail(kctx *k, L form, const char *why, uint32_t flag)
{
	if (!k->failed) {
		k->failed = 1;
		k->why = why;
		k->why_form = form;
		k->why_flag = flag;
	}
	return kv_mk(KV_NIL);
}

/* ---- nodes ------------------------------------------------------------------------------------------------- */

static uint32_t kg(kctx *k, const char *name, uint64_t a0, uint64_t a1, uint64_t a2, uint64_t a3)
{
	uint64_t a[8];
	if (k->dry || k->failed)
		return 0;
	a[0] = a0, a[1] = a1, a[2] = a2, a[3] = a3, a[4] = a[5] = a[6] = a[7] = 0;
	return (uint32_t)kern_call_on(k->eng, name, a);
}

static uint32_t kc32(kctx *k, uint32_t v) { return kg(k, "KERN-CONST", v, GRVK_TY_U32, 0, 0); }
static uint32_t kcb(kctx *k, int b) { return kg(k, "KERN-CONST", b ? 1u : 0u, GRVK_TY_BOOL, 0, 0); }
static uint32_t kc64(kctx *k, uint64_t v) { return kg(k, "KERN-CONST64", v, 0, 0, 0); }
static uint32_t kop1(kctx *k, uint32_t op, uint32_t a) { return kg(k, "KERN-OP", op, a, 0, 0); }
static uint32_t kop2(kctx *k, uint32_t op, uint32_t a, uint32_t b) { return kg(k, "KERN-OP", op, a, b, 0); }
static uint32_t kop3(kctx *k, uint32_t op, uint32_t a, uint32_t b, uint32_t c) { return kg(k, "KERN-OP", op, a, b, c); }

/* the constant boolean B */
static kval kn_kbool(kctx *k, int b)
{
	kval v = kv_bool(kcb(k, b));
	v.kc = 1;
	v.kv = b != 0;
	return v;
}

/* the constant V (its bits; SGN: V is an int64_t) */
static kval kn_kint(kctx *k, uint64_t v, int sgn)
{
	int neg = sgn && (int64_t)v < 0, bits = 0;
	uint64_t m = neg ? ~v : v;
	kval r;
	while (m)
		bits++, m >>= 1;
	if (neg)
		bits++;
	if (bits < 1)
		bits = 1;
	if (bits <= 32)
		r = kv_int(kc32(k, (uint32_t)v), 0, neg, bits, 1);
	else
		r = kv_int(kc64(k, v), 1, neg, bits, 1);
	r.kc = 1;
	r.kv = v;
	return r;
}

/* the integer V of a form, when it has one that fits 64 bits */
static kval kn_kiv(kctx *k, iv v, L form)
{
	if (iv_fits_i64(v))
		return kn_kint(k, (uint64_t)iv_to_i64(v), 1);
	if (iv_fits_u64(v))
		return kn_kint(k, iv_lo(v), 0);
	return kn_fail(k, form, "an integer constant of more than 64 bits", 0);
}

/* V's node as 32 bits (its low half) */
static uint32_t kn_n32(kctx *k, kval v)
{
	if (v.k == KV_BOOL)
		return kop3(k, GRVK_OP_SELECT, v.id, kc32(k, 1), kc32(k, 0));
	if (v.k == KV_NIL)
		return kc32(k, 0);
	return v.w64 ? kop1(k, GRVK_OP_TRUNC64, v.id) : v.id;
}

/* V's node as 64 bits (extended by its sign) */
static uint32_t kn_n64(kctx *k, kval v)
{
	if (v.k != KV_INT)
		return kop1(k, GRVK_OP_ZEXT64, kn_n32(k, v));
	if (v.w64)
		return v.id;
	return kop1(k, v.sgn ? GRVK_OP_SEXT64 : GRVK_OP_ZEXT64, v.id);
}

/* V (an integer that fits its kind) as a node of 64 bits (W64) or 32 */
static uint32_t kn_nw(kctx *k, kval v, int w64) { return w64 ? kn_n64(k, v) : kn_n32(k, v); }

/* the truth of V in Lisp: NIL false, an integer, a float, an array always true */
static uint32_t kn_truth(kctx *k, kval v)
{
	if (v.k == KV_BOOL)
		return v.id;
	return kcb(k, v.k != KV_NIL);
}

/* ---- the trap: an iteration that fails a check the C makes ---------------------------------------------- */

/* NOTOK (a bool node): the iteration traps */
static void kn_trap_if(kctx *k, uint32_t notok)
{
	kvar *t = &k->vars[k->trap];
	if (k->dry)
		return;
	t->v.id = kop2(k, GRVK_OP_BOR, t->v.id, notok);
}

/* 1 when an integer of kind V always fits (SGN, BITS) */
static int kn_fits(kval v, int sgn, int bits)
{
	return v.sgn == sgn ? v.bits <= bits : (!v.sgn && v.bits < bits);
}

/* V (an exact integer) narrowed into (SGN, BITS), as C's conv does: checked unless it always fits; the result in
 * the representation of the type (64 bits past 32), of the type's range */
static kval kn_narrow(kctx *k, kval v, int sgn, int bits, L form)
{
	int w64 = bits > 32;
	uint32_t ok = 0;
	if (v.k != KV_INT)
		return kn_fail(k, form, "an integer expected", 0);
	if (!v.exact)
		return kn_fail(k, form, "a value that may need more than 64 bits narrowed", 0);
	if (!kn_fits(v, sgn, bits)) {
		if (!v.w64 && !w64 && !(v.sgn != sgn && (v.bits >= 32 || bits >= 32))) {
			uint32_t x = v.id;
			if (sgn) /* signed: X sign-extended from BITS is X; V is signed (an unsigned one of fewer bits fits) */
				ok = bits >= 32 ? kcb(k, 1)
						: kop2(k, GRVK_OP_EQ,
						       kop2(k, GRVK_OP_ASR, kop2(k, GRVK_OP_SHL, x, kc32(k, 32u - bits)), kc32(k, 32u - bits)), x);
			else if (v.sgn)
				ok = kop2(k, GRVK_OP_BAND, kop2(k, GRVK_OP_SLE, kc32(k, 0), x),
					  bits >= 31 ? kcb(k, 1) : kop2(k, GRVK_OP_ULT, x, kc32(k, 1u << bits)));
			else
				ok = bits >= 32 ? kcb(k, 1) : kop2(k, GRVK_OP_ULT, x, kc32(k, 1u << bits));
		} else {
			uint32_t x = kn_n64(k, v);
			if (sgn) {
				if (!v.sgn) /* below 2^(bits-1), unsigned */
					ok = bits >= 65 ? kcb(k, 1) : kop2(k, GRVK_OP_ULT64, x, kc64(k, UINT64_C(1) << (bits - 1)));
				else
					ok = bits >= 64 ? kcb(k, 1)
							: kop2(k, GRVK_OP_EQ64,
							       kop2(k, GRVK_OP_ASR64, kop2(k, GRVK_OP_SHL64, x, kc64(k, 64u - bits)),
								    kc64(k, 64u - bits)),
							       x);
			} else {
				uint32_t lt = bits >= 64 ? kcb(k, 1) : kop2(k, GRVK_OP_ULT64, x, kc64(k, UINT64_C(1) << bits));
				ok = v.sgn ? kop2(k, GRVK_OP_BAND, kop2(k, GRVK_OP_SLE64, kc64(k, 0), x), lt) : lt;
			}
		}
		kn_trap_if(k, kop1(k, GRVK_OP_BNOT, ok));
	}
	{
		kval r = kv_int(kn_nw(k, v, w64), w64, sgn, bits, 1);
		if (kn_fits(v, sgn, bits))
			r.sgn = v.sgn, r.bits = v.bits, r.kc = v.kc, r.kv = v.kv;
		return r;
	}
}

/* V's low BITS bits (SGN: sign-extended from them): a modulus the consumer takes */
static kval kn_mask(kctx *k, kval v, int sgn, int bits)
{
	int w64 = bits > 32;
	uint32_t id;
	if (v.k != KV_INT)
		return v;
	if (v.exact && kn_fits(v, sgn, bits)) {
		kval r = v;
		if (r.w64 != w64)
			r.id = kn_nw(k, v, w64), r.w64 = (uint8_t)w64;
		return r;
	}
	if (!w64) {
		id = kn_n32(k, v);
		if (bits < 32) {
			if (sgn)
				id = kop2(k, GRVK_OP_ASR, kop2(k, GRVK_OP_SHL, id, kc32(k, 32u - bits)), kc32(k, 32u - bits));
			else
				id = kop2(k, GRVK_OP_AND, id, kc32(k, (1u << bits) - 1u));
		}
	} else {
		id = kn_n64(k, v);
		if (bits < 64) {
			if (sgn)
				id = kop2(k, GRVK_OP_ASR64, kop2(k, GRVK_OP_SHL64, id, kc64(k, 64u - bits)), kc64(k, 64u - bits));
			else
				id = kop2(k, GRVK_OP_AND64, id, kc64(k, (UINT64_C(1) << bits) - 1u));
		}
	}
	return kv_int(id, w64, sgn, bits, 1);
}

/* ---- variables --------------------------------------------------------------------------------------------- */

/* the variable SYM of the scope, or -1 */
static int kn_var(kctx *k, L sym)
{
	int i;
	for (i = k->nvars - 1; i >= k->base; i--)
		if (!k->vars[i].pseudo && k->vars[i].sym == sym)
			return i;
	return -1;
}

/* the node type of variable I's representation */
static uint32_t kn_vty(const kvar *v)
{
	if (v->v.k == KV_BOOL || v->v.k == KV_NIL)
		return GRVK_TY_BOOL;
	if (v->v.k == KV_INT && v->rep64)
		return GRVK_TY_U64;
	return GRVK_TY_U32;
}

/* a new variable SYM of value V, its C type T (NULL: none) DECL declared; WIDE: it is assigned in its scope and
 * has no C type: 64 bits, so that what it is given fits */
static int kn_bind(kctx *k, L sym, kval v, lt *t, int decl, int wide, L form)
{
	kvar *x;
	if (k->nvars >= KN_VARS) {
		kn_fail(k, form, "more variables in scope than the kernel lowering keeps", 0);
		return -1;
	}
	x = &k->vars[k->nvars];
	memset(x, 0, sizeof *x);
	x->sym = sym;
	x->t = t;
	x->decl = (uint8_t)decl;
	if (v.k == KV_NIL && (!t || t->k == LT_BOOL || t->k == LT_NIL))
		v = kv_bool(kcb(k, 0));
	if (v.k == KV_INT) {
		if (t && t->k == LT_INT && t->bits <= 64) {
			v = kn_narrow(k, v, t->sgn, t->bits, form);
			x->rep64 = (uint8_t)(t->bits > 32), x->repsgn = (uint8_t)t->sgn, x->repbits = (uint8_t)t->bits;
		} else if (t && t->k == LT_INT) {
			kn_fail(k, form, "a variable of more than 64 bits", 0);
			return -1;
		} else if (wide) {
			if (!v.exact) {
				kn_fail(k, form, "a variable given a value of more than 64 bits", 0);
				return -1;
			}
			x->rep64 = 1, x->repsgn = v.sgn, x->repbits = 64;
			v = kv_int(kn_n64(k, v), 1, v.sgn, v.bits, 1);
		} else {
			if (!v.exact) {
				kn_fail(k, form, "a variable given a value of more than 64 bits", 0);
				return -1;
			}
			x->rep64 = v.w64, x->repsgn = v.sgn, x->repbits = v.bits;
		}
	} else if (v.k == KV_BOT) {
		kn_fail(k, form, "a variable bound to a form that leaves", 0);
		return -1;
	}
	x->v = v;
	return k->nvars++;
}

/* a flag or value of the walk itself: V */
static int kn_pseudo(kctx *k, kval v, L form)
{
	int i = kn_bind(k, NIL, v, NULL, 0, 1, form);
	if (i >= 0)
		k->vars[i].pseudo = 1;
	return i;
}

/* variable I given V (SETQ): narrowed to its type, checked when declared; refused when its representation
 * cannot hold V */
static void kn_assign(kctx *k, int i, kval v, L form)
{
	kvar *x = &k->vars[i];
	if (v.k == KV_BOT)
		return;
	if (x->v.k == KV_BOOL) {
		if (v.k != KV_BOOL && v.k != KV_NIL) {
			kn_fail(k, form, "a boolean variable given another value", 0);
			return;
		}
		x->v = kv_bool(kn_truth(k, v));
		return;
	}
	if (x->v.k == KV_INT) {
		kval r;
		if (v.k != KV_INT) {
			kn_fail(k, form, "an integer variable given another value", 0);
			return;
		}
		r = kn_narrow(k, v, x->repsgn, x->repbits, form);
		if (!x->rep64 && r.w64)
			r = kv_int(kn_n32(k, r), 0, r.sgn, r.bits, 1);
		x->v = r;
		if (x->repbits > 32 || x->rep64)
			x->v.w64 = 1, x->v.id = r.w64 ? r.id : kn_n64(k, r);
		return;
	}
	if (x->v.k == KV_F32 && v.k == KV_F32) {
		x->v = v;
		return;
	}
	if ((x->v.k == KV_ARR && v.k == KV_ARR && x->v.buf == v.buf) || (x->v.k == KV_OBJ && v.k == KV_OBJ && x->v.obj == v.obj))
		return;
	kn_fail(k, form, "a variable given a value of another kind", 0);
}

/* ---- the type store and the calls' sites of the C lowering ------------------------------------------------ */

/* the C type of SYM bound at FORM in the specialisation being walked, or NULL */
static lt *kn_store(kctx *k, L form, L sym)
{
	uint32_t e = ts_slot[ts_find(k->spid, form, sym)];
	return e ? ts_t[e] : NULL;
}

/* a declaration's type DT: (%below n) of a variable of the walk, else the type it names */
static lt *kn_decl(kctx *k, L dt, L form)
{
	if (CONSP(dt) && sym_is(CAR(dt), NV(pct_BELOW))) {
		int i = SYMBOLP(car(CDR(dt))) ? kn_var(k, car(CDR(dt))) : -1;
		if (i >= 0 && k->vars[i].v.k == KV_INT && !k->vars[i].v.sgn)
			return lt_int(0, k->vars[i].v.bits);
		return lt_int(0, 64);
	}
	return lt_parse(dt, form);
}

/* ---- buffers and parameters ------------------------------------------------------------------------------- */

/* the buffer of an array whose identity is (KIND, SYM, SNAME, SLOT), of type T and host C expression CEXPR:
 * learnt in pass 1, found in pass 2 */
static int kn_buffer(kctx *k, int kind, L sym, L sname, int slot, lt *t, const char *cexpr, L form)
{
	gpu_loop_info *gi = k->gi;
	gpu_buf_info *b;
	lt *et;
	int i;
	for (i = 0; i < gi->nbufs; i++)
		if (gi->bufs[i].kind == kind && gi->bufs[i].sym == sym && gi->bufs[i].sname == sname && gi->bufs[i].slot == slot)
			return i;
	if (k->pass == 2) {
		kn_fail(k, form, "an array the first walk did not meet", 0);
		return -1;
	}
	if (!t || t->k != LT_ARRAY) {
		kn_fail(k, form, "an array of no known type", PLNK_FLAG_INDIRECT);
		return -1;
	}
	if (t->ne || t->n <= 0 || t->n > 0x3FFFFFFF) {
		kn_fail(k, form, "an array of a size known at run time only", PLNK_FLAG_INDIRECT);
		return -1;
	}
	et = t->elem;
	if (et->k == LT_F64) {
		kn_fail(k, form, "an array of double-floats", PLNK_FLAG_F64);
		return -1;
	}
	if (et->k != LT_INT && et->k != LT_F32 && et->k != LT_BOOL) {
		kn_fail(k, form, "an array of structs, arrays or strings", PLNK_FLAG_STRUCT);
		return -1;
	}
	if (et->k == LT_INT && et->bits > 64) {
		kn_fail(k, form, "an array of integers of more than 64 bits", 0);
		return -1;
	}
	if (gi->nbufs >= GPU_MAX_BUFS) {
		kn_fail(k, form, "more arrays than a kernel binds", 0);
		return -1;
	}
	b = &gi->bufs[gi->nbufs];
	memset(b, 0, sizeof *b);
	b->kind = (uint8_t)kind;
	b->sym = sym;
	b->sname = sname;
	b->slot = slot;
	b->slice_n = 1;
	b->c_expr = ctil_strdup(cexpr, strlen(cexpr));
	b->arr_t = t;
	b->elem_t = et;
	b->is_float = et->k == LT_F32;
	b->signed_elem = et->k == LT_INT && et->sgn;
	b->elem_bytes = et->k == LT_INT ? (et->bits <= 8 ? 1 : et->bits <= 16 ? 2 : et->bits <= 32 ? 4 : 8) : et->k == LT_BOOL ? 1 : 4;
	return gi->nbufs++;
}

/* the parameter of a value the body reads and does not write, of type T: (KIND, SYM, SNAME, SLOT), its context
 * field CFIELD (KS_CAPT) or its address CADDR */
static int kn_scalar(kctx *k, int kind, L sym, L sname, int slot, lt *t, const char *cfield, const char *caddr, L form)
{
	gpu_loop_info *gi = k->gi;
	gpu_scalar_info *s;
	int i;
	for (i = 0; i < gi->nscalars; i++)
		if (gi->scalars[i].kind == kind && gi->scalars[i].sym == sym && gi->scalars[i].sname == sname &&
		    gi->scalars[i].slot == slot)
			return i;
	if (k->pass == 2) {
		kn_fail(k, form, "a value the first walk did not meet", 0);
		return -1;
	}
	if (!t || (t->k != LT_INT && t->k != LT_BOOL && t->k != LT_NIL && t->k != LT_F32)) {
		kn_fail(k, form, t && t->k == LT_F64 ? "a double-float" : "a value of a struct, string or other kind",
			t && t->k == LT_F64 ? PLNK_FLAG_F64 : PLNK_FLAG_STRUCT);
		return -1;
	}
	if (t->k == LT_INT && t->bits > 64) {
		kn_fail(k, form, "a value of more than 64 bits", 0);
		return -1;
	}
	if (gi->nscalars >= GPU_MAX_SCALARS) {
		kn_fail(k, form, "more values than a kernel's parameters hold", 0);
		return -1;
	}
	s = &gi->scalars[gi->nscalars];
	memset(s, 0, sizeof *s);
	s->kind = (uint8_t)kind;
	s->sym = sym;
	s->sname = sname;
	s->slot = slot;
	s->c_field = cfield ? ctil_strdup(cfield, strlen(cfield)) : NULL;
	s->c_addr = caddr ? ctil_strdup(caddr, strlen(caddr)) : NULL;
	s->t = t;
	s->size_bytes = (uint8_t)lt_bytes(t);
	s->is_bool = t->k == LT_BOOL || t->k == LT_NIL;
	s->is_float = t->k == LT_F32;
	s->signed_val = t->k == LT_INT && t->sgn;
	s->word_count = s->size_bytes == 8 ? 2 : 1;
	gi->scalar_words += s->word_count;
	return gi->nscalars++;
}

/* parameter word W: from the uniform block, or past 16 from the start of the storage (gpudisp.c's
 * pack_kernel_args) */
static uint32_t kn_param(kctx *k, uint32_t w)
{
	if (k->pass == 1 || !k->gi->spill)
		return kg(k, "KERN-PARAM", w, 0, 0, 0);
	return kg(k, "KERN-LOAD", 0, kc32(k, (w - 1u) * 4u), 0, 0);
}

/* the first word of the parameters of the scalars, then the buffers' offsets */
static uint32_t kn_param_word(kctx *k, int scalar, int i)
{
	uint32_t w = 2;
	int j;
	if (k->pass == 1) /* the layout is not known yet: a word of its own for each */
		return 2u + (scalar ? 0u : 2u * GPU_MAX_SCALARS) + 2u * (uint32_t)i;
	for (j = 0; j < (scalar ? i : k->gi->nscalars); j++)
		w += k->gi->scalars[j].word_count;
	return scalar ? w : w + (uint32_t)i;
}

/* the value of scalar I */
static kval kn_scalar_val(kctx *k, int i)
{
	const gpu_scalar_info *s = &k->gi->scalars[i];
	uint32_t w = kn_param_word(k, 1, i);
	if (k->pass == 1 || !k->sc_id[i]) {
		uint32_t lo = kn_param(k, w);
		if (s->size_bytes == 8)
			k->sc_id[i] = kop2(k, GRVK_OP_PACK64, lo, kn_param(k, w + 1));
		else if (s->is_bool)
			k->sc_id[i] = kop2(k, GRVK_OP_NE, lo, kc32(k, 0));
		else
			k->sc_id[i] = lo;
	}
	if (s->is_bool)
		return kv_bool(k->sc_id[i]);
	if (s->is_float) {
		kval r = kv_mk(KV_F32);
		r.id = k->sc_id[i];
		return r;
	}
	return kv_int(k->sc_id[i], s->size_bytes == 8, s->signed_val, s->t->bits, 1);
}

/* the byte offset of buffer B in the storage */
static uint32_t kn_buf_off(kctx *k, int b)
{
	if (k->pass == 1 || !k->buf_off[b])
		k->buf_off[b] = kn_param(k, kn_param_word(k, 0, b));
	return k->buf_off[b];
}

/* the value of the array of type T at the global SYM */
static kval kn_arr(kctx *k, int b, lt *t)
{
	kval r = kv_mk(KV_ARR);
	r.buf = (int16_t)b;
	r.t = t;
	return r;
}

/* ---- what a form assigns and where it may leave ------------------------------------------------------------- */

/* the variables FORM assigns (SETQ), the BLOCKs it returns from and the tags it goes to, each once; its calls
 * are not followed (their scopes are their own) */
static void kn_scan(L form, L fenv, L *setqs, L *rfs, L *gos, int depth)
{
	L op, a, m, p;
	if (!CONSP(form) || depth > 4000)
		return;
	op = CAR(form);
	a = CDR(form);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return;
	if (SYMBOLP(op) && (SYM_FLAGS(op) & SF_SPECOP)) {
		nview nv = SYM_NV(op);
		if (NV_EQ(nv, NV(SETQ))) {
			for (p = a; CONSP(p); p = cdr(CDR(p))) {
				if (SYMBOLP(CAR(p)) && !pg_member(CAR(p), *setqs))
					*setqs = cons(CAR(p), *setqs);
				kn_scan(car(CDR(p)), fenv, setqs, rfs, gos, depth + 1);
			}
			return;
		}
		if (NV_EQ(nv, NV(RETURN_FROM))) {
			if (!pg_member(car(a), *rfs))
				*rfs = cons(car(a), *rfs);
			kn_scan(car(CDR(a)), fenv, setqs, rfs, gos, depth + 1);
			return;
		}
		if (NV_EQ(nv, NV(GO))) {
			if (!pg_member(car(a), *gos))
				*gos = cons(car(a), *gos);
			return;
		}
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(TAGBODY))) {
			/* a RETURN-FROM its BLOCK, a GO to a tag of its own, stays inside it */
			L in = NIL, q;
			int blk = NV_EQ(nv, NV(BLOCK));
			for (p = blk ? cdr(a) : a; CONSP(p); p = CDR(p))
				kn_scan(CAR(p), fenv, setqs, blk ? &in : rfs, blk ? gos : &in, depth + 1);
			for (q = in; CONSP(q); q = CDR(q)) {
				L *to = blk ? rfs : gos;
				if (blk ? CAR(q) == car(a) : pg_member(CAR(q), a))
					continue;
				if (!pg_member(CAR(q), *to))
					*to = cons(CAR(q), *to);
			}
			return;
		}
		if (NV_EQ(nv, NV(MACROLET))) {
			fenv = fenv_add_macrolet(car(a), fenv);
			a = cdr(a);
		}
		for (p = a; CONSP(p); p = CDR(p))
			kn_scan(CAR(p), fenv, setqs, rfs, gos, depth + 1);
		return;
	}
	if (SYMBOLP(op) && (SYM_FLAGS(op) & SF_MACRO)) {
		m = mexpand1(form, fenv);
		if (m != form) {
			kn_scan(m, fenv, setqs, rfs, gos, depth + 1);
			return;
		}
	}
	for (p = a; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), fenv, setqs, rfs, gos, depth + 1);
}

/* the exits of this scope FORM may leave to, as their flags ORed (0: none) */
static uint32_t kn_leaves(kctx *k, L forms, int *any)
{
	L setqs = NIL, rfs = NIL, gos = NIL, p;
	uint32_t pred = 0;
	int e;
	*any = 0;
	for (p = forms; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), k->fenv, &setqs, &rfs, &gos, 0);
	for (e = 0; e < k->nexits; e++) {
		kexit *x = &k->exits[e];
		if (x->frame != k->frame || !pg_member(x->name, x->go ? gos : rfs))
			continue;
		*any = 1;
		pred = pred ? kop2(k, GRVK_OP_BOR, pred, k->vars[x->flag].v.id) : k->vars[x->flag].v.id;
	}
	return pred;
}

/* the variables a γ or θ around FORMS carries: those of this scope they assign, the flags and values of the
 * exits they may leave to, the trap; into CARRY, their number */
static int kn_carried(kctx *k, L forms, int *carry, L form)
{
	L setqs = NIL, rfs = NIL, gos = NIL, p;
	int n = 0, i, e;
	for (p = forms; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), k->fenv, &setqs, &rfs, &gos, 0);
	for (i = k->base; i < k->nvars; i++)
		if (!k->vars[i].pseudo && pg_member(k->vars[i].sym, setqs) &&
		    (k->vars[i].v.k == KV_INT || k->vars[i].v.k == KV_BOOL || k->vars[i].v.k == KV_F32)) {
			if (n >= KN_CARRY - 2)
				return kn_fail(k, form, "more variables assigned in a branch or loop than kernplan carries", 0), 0;
			carry[n++] = i;
		}
	for (e = 0; e < k->nexits; e++) {
		kexit *x = &k->exits[e];
		if (x->frame != k->frame || !pg_member(x->name, x->go ? gos : rfs))
			continue;
		if (n >= KN_CARRY - 3)
			return kn_fail(k, form, "more variables assigned in a branch or loop than kernplan carries", 0), 0;
		carry[n++] = x->flag;
		if (x->res >= 0)
			carry[n++] = x->res;
	}
	carry[n++] = k->trap;
	return n;
}

/* ---- the dry walk: the kinds of values only ------------------------------------------------------------------ */

typedef struct {
	int nvars, nexits, trap, failed;
	kval vals[KN_VARS];
	int calls;
} ksnap;

static void kn_save(kctx *k, ksnap *s)
{
	int i;
	s->nvars = k->nvars, s->nexits = k->nexits, s->failed = k->failed, s->calls = k->ncalls;
	for (i = 0; i < k->nvars; i++)
		s->vals[i] = k->vars[i].v;
}

static void kn_restore(kctx *k, const ksnap *s)
{
	int i;
	k->nvars = s->nvars, k->nexits = s->nexits, k->ncalls = s->calls;
	for (i = 0; i < k->nvars; i++)
		k->vars[i].v = s->vals[i];
}

/* the kind FORM's value has (a dry walk) */
static kval kn_kind(kctx *k, L form, int modw)
{
	ksnap *s = kn_alloc(sizeof *s);
	int dry = k->dry;
	kval r;
	kn_save(k, s);
	k->dry = 1;
	r = kn_expr(k, form, 1, modw);
	k->dry = dry;
	kn_restore(k, s);
	free(s);
	return r;
}

/* the kind of A and B together (a γ's value), or KV_BOT with the walk failed */
static kval kn_join(kctx *k, kval a, kval b, L form)
{
	if (a.k == KV_BOT)
		return b;
	if (b.k == KV_BOT)
		return a;
	if ((a.k == KV_NIL || a.k == KV_BOOL) && (b.k == KV_NIL || b.k == KV_BOOL))
		return a.k == KV_NIL && b.k == KV_NIL ? a : kv_bool(0);
	if (a.k == KV_INT && b.k == KV_INT) {
		int sgn = a.sgn || b.sgn, bits;
		int ba = a.sgn || !sgn ? a.bits : a.bits + 1, bb = b.sgn || !sgn ? b.bits : b.bits + 1;
		if (!a.exact || !b.exact)
			return kn_fail(k, form, "a branch's value that may need more than 64 bits", 0), kv_mk(KV_BOT);
		bits = ba > bb ? ba : bb;
		if (bits > 64)
			return kn_fail(k, form, "a branch's value that may need more than 64 bits", 0), kv_mk(KV_BOT);
		return kv_int(0, bits > 32, sgn, bits, 1);
	}
	if (a.k == KV_F32 && b.k == KV_F32)
		return a;
	if (a.k == KV_ARR && b.k == KV_ARR && a.buf == b.buf)
		return a;
	if (a.k == KV_OBJ && b.k == KV_OBJ && a.obj == b.obj)
		return a;
	kn_fail(k, form, "a value that is an integer in one branch and another kind in the other", 0);
	return kv_mk(KV_BOT);
}

/* V as a γ's result of kind R: its node, extended to R's width */
static uint32_t kn_as(kctx *k, kval v, kval r)
{
	if (r.k == KV_INT)
		return v.k == KV_BOT ? (r.w64 ? kc64(k, 0) : kc32(k, 0)) : kn_nw(k, v, r.w64);
	if (r.k == KV_BOOL)
		return v.k == KV_BOT ? kcb(k, 0) : kn_truth(k, v);
	if (r.k == KV_F32)
		return v.k == KV_BOT ? kc32(k, 0) : v.id;
	return 0;
}

/* the node type of a result of kind R, or 0 when it has no node */
static uint32_t kn_rty(kval r)
{
	return r.k == KV_INT ? (r.w64 ? GRVK_TY_U64 : GRVK_TY_U32)
	       : r.k == KV_BOOL ? GRVK_TY_BOOL
	       : r.k == KV_F32 ? GRVK_TY_U32
			       : 0;
}

/* ---- γ and θ ------------------------------------------------------------------------------------------------- */

static void kn_stage(kctx *k, uint32_t i, uint32_t node) { (void)kg(k, "KERN-STAGE", i, node, 0, 0); }

/* variable X's value is NODE, out of a γ or θ: any of its type's (its representation's) */
static void kn_merged(kctx *k, kvar *x, uint32_t node)
{
	(void)k;
	x->v.id = node;
	x->v.kc = 0;
	if (x->v.k == KV_INT)
		x->v.w64 = x->rep64, x->v.sgn = x->repsgn, x->v.bits = x->repbits ? x->repbits : 64, x->v.exact = 1;
}

/* stage the carried variables from slot AT */
static void kn_stage_carry(kctx *k, const int *carry, int n, uint32_t at)
{
	int i;
	for (i = 0; i < n; i++)
		kn_stage(k, at + (uint32_t)i, k->vars[carry[i]].v.id);
}

/* the carried variables, the outputs of NODE from slot AT */
static void kn_out_carry(kctx *k, uint32_t node, const int *carry, int n, uint32_t at)
{
	int i;
	for (i = 0; i < n; i++) {
		kvar *x = &k->vars[carry[i]];
		kn_merged(k, x, kg(k, "KERN-OUT", node, at + (uint32_t)i, kn_vty(x), 0));
	}
}

/* (if TEST THENF ELSEF) */
static kval kn_if(kctx *k, L form, int want, int modw)
{
	L a = CDR(form), testf = car(a), thenf = car(CDR(a)), elsef = car(CDR(CDR(a)));
	int carry[KN_CARRY], n, i, any;
	uint32_t pred, g, at;
	kval test, tv, ev, r = kv_mk(KV_NIL), rk;
	ksnap *s;
	(void)kn_leaves(k, cons(testf, NIL), &any);
	if (any)
		return kn_fail(k, form, "a test that may leave its block", 0);
	test = kn_expr(k, testf, 1, 0);
	if (k->failed || test.k == KV_BOT)
		return test;
	if (test.k != KV_BOOL || test.kc) /* NIL, never NIL, or a constant: the live branch only, as the C */
		return kn_expr(k, test.k == KV_NIL || (test.k == KV_BOOL && !test.kv) ? elsef : thenf, want, modw);
	pred = test.id;
	n = kn_carried(k, cons(thenf, cons(elsef, NIL)), carry, form);
	if (k->failed)
		return r;
	if (k->dry) {
		s = kn_alloc(sizeof *s);
		kn_save(k, s);
		tv = kn_expr(k, thenf, want, modw);
		kn_restore(k, s);
		free(s);
		ev = kn_expr(k, elsef, want, modw);
		return want ? kn_join(k, tv, ev, form) : r;
	}
	rk = want ? kn_kind(k, elsef, modw) : kv_mk(KV_NIL);
	at = want && kn_rty(rk) ? 1u : 0u;
	(void)kg(k, "KERN-GAMMA-OPEN", 0, 0, 0, 0);
	{
		kval saved[KN_CARRY];
		for (i = 0; i < n; i++)
			saved[i] = k->vars[carry[i]].v;
		tv = kn_expr(k, thenf, want, modw);
		if (want) {
			rk = kn_join(k, tv, rk, form);
			at = kn_rty(rk) ? 1u : 0u;
			if (at)
				kn_stage(k, 0, kn_as(k, tv, rk));
		}
		kn_stage_carry(k, carry, n, at);
		(void)kg(k, "KERN-GAMMA-SPLIT", at + (uint32_t)n, 0, 0, 0);
		for (i = 0; i < n; i++)
			k->vars[carry[i]].v = saved[i];
	}
	ev = kn_expr(k, elsef, want, modw);
	if (want && at) {
		kval j = kn_join(k, ev, rk, form);
		if (!k->failed && (j.k != rk.k || (j.k == KV_INT && j.w64 != rk.w64)))
			return kn_fail(k, form, "a branch's value the first walk of the other branch did not foresee", 0);
		kn_stage(k, 0, kn_as(k, ev, rk));
	}
	kn_stage_carry(k, carry, n, at);
	g = kg(k, "KERN-GAMMA-CLOSE", pred, at + (uint32_t)n, 0, 0);
	kn_out_carry(k, g, carry, n, at);
	if (!want)
		return r;
	if (tv.k == KV_BOT && ev.k == KV_BOT)
		return kv_mk(KV_BOT);
	if (!at)
		return rk;
	r = rk;
	r.id = kg(k, "KERN-OUT", g, 0, kn_rty(rk), 0);
	r.kc = 0;
	return r;
}

/* FORMS, which run when PRED (a bool node: an exit was taken) is false: a γ whose then-arm walks them */
static kval kn_guard(kctx *k, uint32_t pred, L forms, int want, int modw, L form)
{
	int carry[KN_CARRY], n, i;
	uint32_t g, at, run;
	kval v, rk = kv_mk(KV_NIL), saved[KN_CARRY];
	n = kn_carried(k, forms, carry, form);
	if (k->failed)
		return rk;
	if (k->dry)
		return kn_progn(k, forms, want, modw);
	for (i = 0; i < n; i++)
		saved[i] = k->vars[carry[i]].v;
	run = kop1(k, GRVK_OP_BNOT, pred); /* the γ's predicate, made around it */
	(void)kg(k, "KERN-GAMMA-OPEN", 0, 0, 0, 0);
	v = kn_progn(k, forms, want, modw);
	if (want)
		rk = v.k == KV_BOT ? kv_mk(KV_NIL) : v;
	at = want && kn_rty(rk) ? 1u : 0u;
	if (at)
		kn_stage(k, 0, kn_as(k, v, rk));
	kn_stage_carry(k, carry, n, at);
	(void)kg(k, "KERN-GAMMA-SPLIT", at + (uint32_t)n, 0, 0, 0);
	{
		kval now[KN_CARRY];
		for (i = 0; i < n; i++)
			now[i] = k->vars[carry[i]].v, k->vars[carry[i]].v = saved[i];
		if (at)
			kn_stage(k, 0, kn_as(k, kv_mk(KV_BOT), rk));
		kn_stage_carry(k, carry, n, at);
		for (i = 0; i < n; i++)
			k->vars[carry[i]].v = now[i];
	}
	g = kg(k, "KERN-GAMMA-CLOSE", run, at + (uint32_t)n, 0, 0);
	kn_out_carry(k, g, carry, n, at);
	if (v.k == KV_BOT) /* the forms leave, and the other arm is taken only when an exit was */
		return v;
	if (!at)
		return rk;
	rk.id = kg(k, "KERN-OUT", g, 0, kn_rty(rk), 0);
	rk.kc = 0;
	return rk;
}

/* a θ: its region open, the carried variables its arguments (CARRY, N, from slot AT; slots below AT are the
 * caller's, staged already) */
static uint32_t kn_theta_open(kctx *k, const int *carry, int n, uint32_t at, uint32_t nall)
{
	uint32_t reg;
	int i;
	kn_stage_carry(k, carry, n, at);
	reg = kg(k, "KERN-THETA-OPEN", nall, 0, 0, 0);
	for (i = 0; i < n; i++) {
		kvar *x = &k->vars[carry[i]];
		kn_merged(k, x, kg(k, "KERN-ARG", reg, at + (uint32_t)i, kn_vty(x), 0));
	}
	return reg;
}

/* the θ closed with CONT (a bool node) its predicate: the carried variables its outputs */
static void kn_theta_close(kctx *k, uint32_t reg, const int *carry, int n, uint32_t at, uint32_t nall, uint32_t cont)
{
	uint32_t th;
	kn_stage_carry(k, carry, n, at);
	kn_stage(k, nall, cont);
	th = kg(k, "KERN-THETA-CLOSE", reg, nall, 0, 0);
	kn_out_carry(k, th, carry, n, at);
}

/* the predicate of a θ's next iteration: COND, and no trap, and no exit of CARRY's taken */
static uint32_t kn_continue(kctx *k, uint32_t cond, const int *carry, int n)
{
	int i, e;
	uint32_t p = kop2(k, GRVK_OP_BAND, cond, kop1(k, GRVK_OP_BNOT, k->vars[k->trap].v.id));
	for (e = 0; e < k->nexits; e++)
		for (i = 0; i < n; i++)
			if (carry[i] == k->exits[e].flag)
				p = kop2(k, GRVK_OP_BAND, p, kop1(k, GRVK_OP_BNOT, k->vars[carry[i]].v.id));
	return p;
}

/* ---- exits ----------------------------------------------------------------------------------------------- */

/* a target of NAME (GO: a loop's end tag) whose value, when WANT, has kind RK */
static int kn_exit_push(kctx *k, L name, int go, int want, kval rk, L form)
{
	kexit *x;
	if (k->nexits >= KN_EXITS) {
		kn_fail(k, form, "more BLOCKs nested than the kernel lowering keeps", 0);
		return -1;
	}
	x = &k->exits[k->nexits];
	memset(x, 0, sizeof *x);
	x->name = name;
	x->go = go;
	x->frame = k->frame;
	x->rk = kv_mk(KV_BOT);
	x->flag = kn_pseudo(k, kv_bool(kcb(k, 0)), form);
	x->res = -1;
	if (want && kn_rty(rk)) {
		kval z = rk;
		z.id = kn_as(k, kv_mk(KV_BOT), rk);
		z.kc = 0;
		x->res = kn_pseudo(k, z, form);
		if (x->res >= 0 && rk.k == KV_INT)
			k->vars[x->res].rep64 = rk.w64, k->vars[x->res].repsgn = rk.sgn, k->vars[x->res].repbits = rk.bits,
			k->vars[x->res].v.sgn = rk.sgn, k->vars[x->res].v.bits = rk.bits;
	}
	if (k->failed)
		return -1;
	return k->nexits++;
}

/* the exit of NAME (GO: a tag) of this scope, or -1 */
static int kn_exit_find(kctx *k, L name, int go)
{
	int e;
	for (e = k->nexits - 1; e >= 0; e--)
		if (k->exits[e].frame == k->frame && k->exits[e].go == go && k->exits[e].name == name)
			return e;
	return -1;
}

/* (block NAME body...) */
static kval kn_block(kctx *k, L form, int want, int modw)
{
	L name = car(CDR(form)), body = cdr(CDR(form)), setqs = NIL, rfs = NIL, gos = NIL, p;
	int e, flag, res;
	kval v, rk = kv_mk(KV_NIL), r;
	for (p = body; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), k->fenv, &setqs, &rfs, &gos, 0);
	if (!pg_member(name, rfs))
		return kn_progn(k, body, want, modw);
	if (want && !k->dry) {
		/* its value's kind: of the C's block, or what a dry walk gives it */
		lt *t = kn_store(k, form, NIL);
		if (t && t->k == LT_INT && t->bits <= 64)
			rk = kv_int(0, t->bits > 32, t->sgn, t->bits, 1);
		else if (t && (t->k == LT_BOOL || t->k == LT_NIL))
			rk = kv_bool(0);
		else {
			ksnap *s = kn_alloc(sizeof *s);
			kn_save(k, s);
			k->dry = 1;
			e = kn_exit_push(k, name, 0, 0, rk, form);
			v = kn_progn(k, body, 1, modw);
			rk = e >= 0 ? kn_join(k, v, k->exits[e].rk, form) : v;
			k->dry = 0;
			kn_restore(k, s);
			free(s);
			if (rk.k == KV_ARR || rk.k == KV_OBJ)
				return kn_fail(k, form, "a BLOCK whose value is an array or a struct", 0);
		}
	}
	e = kn_exit_push(k, name, 0, want, rk, form);
	if (e < 0)
		return kv_mk(KV_NIL);
	v = kn_progn(k, body, want, modw);
	flag = k->exits[e].flag;
	res = k->exits[e].res;
	if (k->dry) {
		r = want ? kn_join(k, v, k->exits[e].rk, form) : kv_mk(KV_NIL);
	} else if (!want || !kn_rty(rk)) {
		r = want ? rk : kv_mk(KV_NIL);
	} else {
		uint32_t f = k->vars[flag].v.id;
		kval j = kn_join(k, v, rk, form);
		if (!k->failed && (j.k != rk.k || (j.k == KV_INT && j.w64 != rk.w64)))
			return kn_fail(k, form, "a BLOCK's value the C's type does not hold", 0);
		r = rk;
		r.kc = 0;
		if (rk.k == KV_BOOL)
			r.id = kop2(k, GRVK_OP_BOR, kop2(k, GRVK_OP_BAND, f, k->vars[res].v.id),
				    kop2(k, GRVK_OP_BAND, kop1(k, GRVK_OP_BNOT, f), kn_as(k, v, rk)));
		else
			r.id = kop3(k, rk.k == KV_INT && rk.w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, f, k->vars[res].v.id,
				    kn_as(k, v, rk));
	}
	/* the exit and its variables leave scope (they are the last made in it) */
	k->nexits = e;
	k->nvars = flag;
	return r;
}

/* (return-from NAME value) */
static kval kn_return_from(kctx *k, L form)
{
	L name = car(CDR(form)), valf = car(CDR(CDR(form)));
	int e = kn_exit_find(k, name, 0);
	kval v;
	if (e < 0)
		return kn_fail(k, form, "a RETURN-FROM out of the kernel's scope", 0);
	v = kn_expr(k, valf, k->exits[e].res >= 0 || k->dry, 0);
	if (k->failed || v.k == KV_BOT)
		return v;
	if (k->dry)
		k->exits[e].rk = kn_join(k, k->exits[e].rk, v, form);
	else if (k->exits[e].res >= 0) {
		kvar *x = &k->vars[k->exits[e].res];
		if (x->v.k == KV_INT) {
			kn_assign(k, k->exits[e].res, v, form);
		} else if (x->v.k == KV_BOOL) {
			if (v.k != KV_BOOL && v.k != KV_NIL)
				return kn_fail(k, form, "a BLOCK's value of another kind", 0);
			x->v.id = kn_truth(k, v);
		} else
			x->v.id = v.id;
	}
	k->vars[k->exits[e].flag].v = kv_bool(kcb(k, 1));
	return kv_mk(KV_BOT);
}

/* the forms of a body: after one that may leave to an exit of the scope, the rest under a γ of its flags */
static kval kn_progn(kctx *k, L forms, int want, int modw)
{
	kval v = kv_mk(KV_NIL);
	for (; CONSP(forms); forms = CDR(forms)) {
		int last = CDR(forms) == NIL, any;
		uint32_t pred;
		v = kn_expr(k, CAR(forms), last ? want : 0, last ? modw : 0);
		if (k->failed)
			return v;
		if (last)
			break;
		if (v.k == KV_BOT)
			return v; /* the rest is never reached */
		pred = kn_leaves(k, cons(CAR(forms), NIL), &any);
		if (any)
			return kn_guard(k, pred, CDR(forms), want, modw, CAR(forms));
	}
	return v;
}

/* ---- loops ---------------------------------------------------------------------------------------------------- */


/* (dotimes (v count result) body...): a θ under a γ of the count above 0 */
static kval kn_dotimes(kctx *k, L form, int want, int modw)
{
	L spec = car(CDR(form)), lv = car(spec), countf = car(CDR(spec)), resf = car(cdr(CDR(spec)));
	L body = parse_body(cdr(CDR(form)), NULL, NULL), setqs = NIL, rfs = NIL, gos = NIL, p;
	int carry[KN_CARRY + 1], n, w64, e = -1, vi, top = k->nvars, i;
	uint32_t cnt, pos, g, reg;
	kval count, r = kv_mk(KV_NIL), before[KN_CARRY + 1];
	count = kn_expr(k, countf, 1, 0);
	if (k->failed || count.k == KV_BOT)
		return count;
	if (count.k != KV_INT || !count.exact)
		return kn_fail(k, form, "a DOTIMES count that is not an exact integer", 0);
	if (count.sgn) { /* a count below 0 runs it no time */
		uint32_t z = count.w64 ? kc64(k, 0) : kc32(k, 0);
		count = kv_int(kop3(k, count.w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT,
				     kop2(k, count.w64 ? GRVK_OP_SLT64 : GRVK_OP_SLT, count.id, z), z, count.id),
			       count.w64, 0, count.bits > 1 ? count.bits - 1 : 1, 1);
	}
	w64 = count.bits > 32;
	cnt = kn_nw(k, count, w64);
	for (p = body; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), k->fenv, &setqs, &rfs, &gos, 0);
	if (pg_member(NIL, rfs)) {
		/* (return) in the body: DOTIMES's own BLOCK NIL */
		if (want)
			return kn_fail(k, form, "a DOTIMES whose value a RETURN may give", 0);
		e = kn_exit_push(k, NIL, 0, 0, kv_mk(KV_NIL), form);
		if (e < 0)
			return r;
	}
	/* the counter: slot 0 of the θ; found by name in the body only */
	vi = kn_bind(k, lv, kv_int(w64 ? kc64(k, 0) : kc32(k, 0), w64, 0, count.bits, 1), lt_int(0, count.bits), 1, 0, form);
	if (vi < 0)
		return r;
	k->vars[vi].pseudo = 1;
	n = kn_carried(k, body, carry + 1, form);
	if (k->failed)
		return r;
	carry[0] = vi;
	if (k->dry) {
		k->vars[vi].pseudo = 0;
		(void)kn_progn(k, body, 0, 0);
	} else {
		for (i = 1; i <= n; i++)
			before[i] = k->vars[carry[i]].v;
		pos = kop2(k, w64 ? GRVK_OP_ULT64 : GRVK_OP_ULT, w64 ? kc64(k, 0) : kc32(k, 0), cnt);
		(void)kg(k, "KERN-GAMMA-OPEN", 0, 0, 0, 0);
		reg = kn_theta_open(k, carry, n + 1, 0, (uint32_t)n + 1u);
		k->vars[vi].pseudo = 0;
		(void)kn_progn(k, body, 0, 0);
		k->vars[vi].pseudo = 1;
		if (k->failed)
			return r;
		{
			kvar *x = &k->vars[vi];
			uint32_t next = kop2(k, w64 ? GRVK_OP_ADD64 : GRVK_OP_ADD, x->v.id, w64 ? kc64(k, 1) : kc32(k, 1));
			uint32_t cont = kn_continue(k, kop2(k, w64 ? GRVK_OP_ULT64 : GRVK_OP_ULT, next, cnt), carry + 1, n);
			x->v.id = next;
			kn_theta_close(k, reg, carry, n + 1, 0, (uint32_t)n + 1u, cont);
		}
		kn_stage_carry(k, carry + 1, n, 0);
		(void)kg(k, "KERN-GAMMA-SPLIT", (uint32_t)n, 0, 0, 0);
		for (i = 1; i <= n; i++)
			k->vars[carry[i]].v = before[i];
		kn_stage_carry(k, carry + 1, n, 0);
		g = kg(k, "KERN-GAMMA-CLOSE", pos, (uint32_t)n, 0, 0);
		kn_out_carry(k, g, carry + 1, n, 0);
	}
	/* the counter and the exit leave scope */
	k->nvars = top;
	if (e >= 0)
		k->nexits = e, k->nvars = k->exits[e].flag;
	if (want && resf != NIL) {
		int ri = kn_bind(k, lv, count, NULL, 0, 0, form);
		if (ri < 0)
			return r;
		r = kn_expr(k, resf, want, modw);
		k->nvars = ri;
	}
	return r;
}

/* (tagbody ...): no tag, its forms; else a loop: [forms] TAG1 body... (GO TAG1) [TAG2 forms...], the body going
 * to TAG2 to end it (LOOP's and DO's expansions): a θ */
static kval kn_tagbody(kctx *k, L form)
{
	L items = CDR(form), p, pre = NIL, body = NIL, post = NIL, t1 = ABSENT, t2 = ABSENT, setqs = NIL, rfs = NIL, gos = NIL;
	int stage = 0, carry[KN_CARRY], n, e = -1, any, i, outer = 0;
	uint32_t reg, leave = 0;
	kval v;
	for (p = items; CONSP(p); p = CDR(p)) {
		L x = CAR(p);
		if (!CONSP(x)) { /* a tag */
			if (stage == 0)
				t1 = x, stage = 1;
			else if (stage == 1)
				t2 = x, stage = 2;
			else
				return kn_fail(k, form, "a TAGBODY of more tags than a loop's start and end", 0);
			continue;
		}
		if (stage == 0)
			pre = cons(x, pre);
		else if (stage == 1)
			body = cons(x, body);
		else
			post = cons(x, post);
	}
	pre = nreverse(pre), body = nreverse(body), post = nreverse(post);
	if (stage == 0) {
		v = kn_progn(k, pre, 0, 0);
		return v.k == KV_BOT ? v : kv_mk(KV_NIL);
	}
	/* the body ends with (GO TAG1), and goes to TAG1 nowhere else */
	{
		L last = ABSENT, q;
		for (q = body; CONSP(q); q = CDR(q))
			last = CAR(q);
		if (last == ABSENT || !CONSP(last) || !sym_is(CAR(last), NV(GO)) || car(CDR(last)) != t1)
			return kn_fail(k, form, "a TAGBODY that is not a loop (its body does not end going back to its start)", 0);
		{
			L nb = NIL;
			for (q = body; CONSP(q) && CONSP(CDR(q)); q = CDR(q))
				nb = cons(CAR(q), nb);
			body = nreverse(nb);
		}
	}
	for (p = body; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), k->fenv, &setqs, &rfs, &gos, 0);
	if (pg_member(t1, gos))
		return kn_fail(k, form, "a GO back to a loop's start inside its body", 0);
	(void)kn_leaves(k, pre, &any);
	if (any)
		return kn_fail(k, form, "a loop whose first forms may leave it", 0);
	v = kn_progn(k, pre, 0, 0);
	if (k->failed || v.k == KV_BOT)
		return v;
	if (t2 != ABSENT && pg_member(t2, gos)) {
		e = kn_exit_push(k, t2, 1, 0, kv_mk(KV_NIL), form);
		if (e < 0)
			return kv_mk(KV_NIL);
	}
	n = kn_carried(k, body, carry, form);
	if (k->failed)
		return kv_mk(KV_NIL);
	if (k->dry)
		(void)kn_progn(k, body, 0, 0);
	else {
		reg = kn_theta_open(k, carry, n, 0, (uint32_t)n);
		(void)kn_progn(k, body, 0, 0);
		if (k->failed)
			return kv_mk(KV_NIL);
		kn_theta_close(k, reg, carry, n, 0, (uint32_t)n, kn_continue(k, kcb(k, 1), carry, n));
	}
	/* the exits of the scope the loop may have been left to, but its end: the forms after it are not run */
	for (i = 0; i < n; i++) {
		int x;
		for (x = 0; x < k->nexits; x++)
			if (x != e && k->exits[x].flag == carry[i]) {
				leave = outer ? kop2(k, GRVK_OP_BOR, leave, k->vars[carry[i]].v.id) : k->vars[carry[i]].v.id;
				outer = 1;
			}
	}
	if (e >= 0)
		k->nexits = e, k->nvars = k->exits[e].flag;
	if (t2 == ABSENT) /* no end: only an exit leaves it */
		return kv_mk(KV_BOT);
	v = outer ? kn_guard(k, leave, post, 1, 0, form) : kn_progn(k, post, 1, 0);
	return v.k == KV_BOT ? v : kv_mk(KV_NIL);
}

/* ---- variables, arrays and slots ------------------------------------------------------------------------- */

static kval kn_symbol(kctx *k, L sym, L form)
{
	int i;
	if (sym == NIL)
		return kv_mk(KV_NIL);
	if (sym == T)
		return kn_kbool(k, 1);
	if (is_keyword(sym))
		return kn_fail(k, form, "a keyword", 0);
	if ((i = kn_var(k, sym)) >= 0)
		return k->vars[i].v;
	if ((SYM_FLAGS(sym) & SF_CONST) && (SYM_FLAGS(sym) & SF_BOUND)) {
		L val = SYM_VALUE(sym);
		if (INTP(val))
			return kn_kiv(k, INT_IV(val), form);
		if (val == T)
			return kn_kbool(k, 1);
		if (val == NIL)
			return kv_mk(KV_NIL);
		if (KIND(val) == K_FLT && !FLT_DBL(val)) {
			float f = (float)FLT_V(val);
			uint32_t bits;
			kval r = kv_mk(KV_F32);
			memcpy(&bits, &f, 4);
			r.id = kc32(k, bits);
			return r;
		}
		return kn_fail(k, form, KIND(val) == K_FLT ? "a double-float constant" : "a constant of no kernel value",
			       KIND(val) == K_FLT ? PLNK_FLAG_F64 : 0);
	}
	if (k->frame == 0) {
		/* a variable around the loop: a parameter (an array: a buffer) */
		var *v = find_var(k->c, sym);
		if (v) {
			if (v->has_const && v->t->k == LT_INT)
				return kn_kiv(k, *v->cval, form);
			if (v->t->k == LT_ARRAY) {
				int b = kn_buffer(k, KB_LOCAL, sym, NIL, -1, v->t, v->c, form);
				return b < 0 ? kv_mk(KV_NIL) : kn_arr(k, b, v->t);
			}
			i = kn_scalar(k, KS_CAPT, sym, NIL, -1, v->t, v->c, NULL, form);
			return i < 0 ? kv_mk(KV_NIL) : kn_scalar_val(k, i);
		}
	}
	if (SYM_FLAGS(sym) & SF_SPECIAL) {
		gvar *g = get_gvar(sym, form);
		if (g->t->k == LT_ARRAY) {
			int b = kn_buffer(k, KB_GLOBAL, sym, NIL, -1, g->t, g->expr, form);
			return b < 0 ? kv_mk(KV_NIL) : kn_arr(k, b, g->t);
		}
		if (g->t->k == LT_STRUCT) {
			kval r = kv_mk(KV_OBJ);
			r.obj = sym;
			r.t = g->t;
			return r;
		}
		i = kn_scalar(k, KS_GLOBAL, sym, NIL, -1, g->t, NULL, fmt("&%s", g->expr), form);
		return i < 0 ? kv_mk(KV_NIL) : kn_scalar_val(k, i);
	}
	return kn_fail(k, form, "a variable out of the kernel's scope", 0);
}

/* (let ...) and (let* ...) (SEQ) */
static kval kn_let(kctx *k, L form, int seq, int want, int modw)
{
	L bnds = car(CDR(form)), decls = NIL, types = NIL, body = parse_body(cdr(CDR(form)), &decls, NULL), p;
	L setqs = NIL, rfs = NIL, gos = NIL;
	int top = k->nvars, n = list_length(bnds), i, any;
	kval *vals = kn_alloc(sizeof(kval) * (size_t)(n ? n : 1)), r;
	L *syms = kn_alloc(sizeof(L) * (size_t)(n ? n : 1));
	decl_types(decls, &types);
	for (p = body; CONSP(p); p = CDR(p))
		kn_scan(CAR(p), k->fenv, &setqs, &rfs, &gos, 0);
	for (i = 0, p = bnds; CONSP(p) && !k->failed; p = CDR(p), i++) {
		L x = CAR(p), init = CONSP(x) ? car(CDR(x)) : NIL;
		syms[i] = CONSP(x) ? CAR(x) : x;
		if (!SYMBOLP(syms[i]) || (SYM_FLAGS(syms[i]) & SF_SPECIAL)) {
			r = kn_fail(k, form, "a binding of a special variable", PLNK_FLAG_GLOBAL);
			goto out;
		}
		(void)kn_leaves(k, cons(init, NIL), &any);
		if (any) {
			r = kn_fail(k, form, "a binding whose value may leave its block", 0);
			goto out;
		}
		vals[i] = kn_expr(k, init, 1, 0);
		if (vals[i].k == KV_BOT) {
			r = vals[i];
			goto out;
		}
		if (seq) {
			L dt = decl_type_of(types, syms[i]);
			lt *t = dt != ABSENT ? kn_decl(k, dt, form) : kn_store(k, form, syms[i]);
			(void)kn_bind(k, syms[i], vals[i], t, dt != ABSENT, !t && pg_member(syms[i], setqs), form);
		}
	}
	if (!seq)
		for (i = 0; i < n && !k->failed; i++) {
			L dt = decl_type_of(types, syms[i]);
			lt *t = dt != ABSENT ? kn_decl(k, dt, form) : kn_store(k, form, syms[i]);
			(void)kn_bind(k, syms[i], vals[i], t, dt != ABSENT, !t && pg_member(syms[i], setqs), form);
		}
	r = k->failed ? kv_mk(KV_NIL) : kn_progn(k, body, want, modw);
out:
	k->nvars = top;
	free(vals);
	free(syms);
	return r;
}

static kval kn_setq(kctx *k, L form)
{
	L p;
	kval v = kv_mk(KV_NIL);
	for (p = CDR(form); CONSP(p) && CONSP(CDR(p)) && !k->failed; p = CDR(CDR(p))) {
		L sym = CAR(p);
		int i;
		v = kn_expr(k, car(CDR(p)), 1, 0);
		if (k->failed || v.k == KV_BOT)
			return v;
		i = SYMBOLP(sym) ? kn_var(k, sym) : -1;
		if (i < 0)
			return kn_fail(k, form,
				       SYMBOLP(sym) && (SYM_FLAGS(sym) & SF_SPECIAL) ? "writes a global" : "assigns a variable around the loop",
				       PLNK_FLAG_GLOBAL);
		kn_assign(k, i, v, form);
		v = k->vars[i].v;
	}
	return v;
}

/* IDX (an exact integer) as a word index into buffer B's elements: checked against its length unless it is
 * always below it; out of it, the trap, and element 0 */
static uint32_t kn_index(kctx *k, const gpu_buf_info *b, kval idx, L form)
{
	uint64_t len = (uint64_t)b->arr_t->n;
	if (idx.k != KV_INT || !idx.exact) {
		kn_fail(k, form, "an index that is not an exact integer", 0);
		return 0;
	}
	if (idx.kc) {
		if ((idx.sgn && (int64_t)idx.kv < 0) || idx.kv >= len) {
			kn_trap_if(k, kcb(k, 1));
			return kc32(k, 0);
		}
		return kc32(k, (uint32_t)idx.kv);
	}
	if (!idx.sgn && idx.bits < 40 && (UINT64_C(1) << idx.bits) <= len)
		return kn_n32(k, idx);
	{
		int w64 = idx.w64 || idx.bits > 32;
		uint32_t x = kn_nw(k, idx, w64);
		uint32_t ok = kop2(k, w64 ? GRVK_OP_ULT64 : GRVK_OP_ULT, x, w64 ? kc64(k, len) : kc32(k, (uint32_t)len));
		uint32_t x32 = w64 ? kop1(k, GRVK_OP_TRUNC64, x) : x;
		/* a negative index, as unsigned, is above any length */
		kn_trap_if(k, kop1(k, GRVK_OP_BNOT, ok));
		return kop3(k, GRVK_OP_SELECT, ok, x32, kc32(k, 0));
	}
}

/* an element of ARRF at IDXF: read, or (WRITE) given VALF's value (VAL, when already walked) */
static kval kn_elem(kctx *k, L arrf, L idxf, int write, L valf, const kval *val, L form)
{
	kval arr, idx, v;
	gpu_buf_info *b;
	uint32_t ix, off, addr;
	arr = kn_expr(k, arrf, 1, 0);
	if (k->failed || arr.k == KV_BOT)
		return arr;
	if (arr.k != KV_ARR)
		return kn_fail(k, form, "an element of an array the kernel does not know", PLNK_FLAG_INDIRECT);
	idx = kn_expr(k, idxf, 1, 0);
	if (k->failed || idx.k == KV_BOT)
		return idx;
	b = &k->gi->bufs[arr.buf];
	if (write && k->pass == 2 && !b->write)
		return kn_fail(k, form, "an array the first walk did not see written", 0);
	if (k->pass == 1 && !k->dry) {
		if (write)
			b->write = 1;
		else
			b->read = 1;
		if (idx.k != KV_INT || idx.id != k->gid_id || idx.w64 || idx.sgn || idx.kc)
			b->slice_n = 0;
	}
	ix = kn_index(k, b, idx, form);
	off = kn_buf_off(k, arr.buf);
	if (!write) {
		lt *et = b->elem_t;
		if (b->elem_bytes == 8) {
			uint32_t lo_a = kop2(k, GRVK_OP_ADD, off, kop2(k, GRVK_OP_SHL, ix, kc32(k, 3)));
			uint32_t lo = kg(k, "KERN-LOAD", 0, lo_a, 0, 0);
			uint32_t hi = kg(k, "KERN-LOAD", 0, kop2(k, GRVK_OP_ADD, lo_a, kc32(k, 4)), 0, 0);
			return kv_int(kop2(k, GRVK_OP_PACK64, lo, hi), 1, et->sgn, et->bits, 1);
		}
		if (b->write || b->elem_bytes == 4) {
			uint32_t w = kg(k, "KERN-LOAD", 0, kop2(k, GRVK_OP_ADD, off, kop2(k, GRVK_OP_SHL, ix, kc32(k, 2))), 0, 0);
			if (b->is_float) {
				v = kv_mk(KV_F32);
				v.id = w;
				return v;
			}
			if (et->k == LT_BOOL)
				return kv_bool(kop2(k, GRVK_OP_NE, w, kc32(k, 0)));
			return kn_mask(k, kv_int(w, 0, 0, 32, 0), et->sgn, et->bits);
		}
		{
			/* a packed array of bytes or halves the kernel only reads */
			int sh = b->elem_bytes == 1 ? 2 : 1;
			uint32_t wi = kop2(k, GRVK_OP_SHR, ix, kc32(k, (uint32_t)sh));
			uint32_t lane = kop2(k, GRVK_OP_AND, ix, kc32(k, b->elem_bytes == 1 ? 3u : 1u));
			uint32_t bit = kop2(k, GRVK_OP_SHL, lane, kc32(k, b->elem_bytes == 1 ? 3u : 4u));
			uint32_t w = kg(k, "KERN-LOAD", 0, kop2(k, GRVK_OP_ADD, off, kop2(k, GRVK_OP_SHL, wi, kc32(k, 2))), 0, 0);
			uint32_t raw = kop2(k, GRVK_OP_SHR, w, bit);
			if (et->k == LT_BOOL)
				return kv_bool(kop2(k, GRVK_OP_NE, kop2(k, GRVK_OP_AND, raw, kc32(k, 0xFFu)), kc32(k, 0)));
			return kn_mask(k, kv_int(raw, 0, 0, 32, 0), et->sgn, et->bits);
		}
	}
	v = val ? *val : kn_expr(k, valf, 1, 0);
	if (k->failed || v.k == KV_BOT)
		return v;
	{
		lt *et = b->elem_t;
		uint32_t store;
		if (et->k == LT_INT)
			v = kn_narrow(k, v, et->sgn, et->bits, form);
		else if (et->k == LT_BOOL) {
			if (v.k != KV_BOOL && v.k != KV_NIL)
				return kn_fail(k, form, "a boolean element given another value", 0);
			v = kv_bool(kn_truth(k, v));
		} else if (v.k != KV_F32)
			return kn_fail(k, form, "a float element given another value", 0);
		if (k->failed)
			return v;
		if (b->elem_bytes == 8) {
			uint32_t x = kn_n64(k, v);
			addr = kop2(k, GRVK_OP_ADD, off, kop2(k, GRVK_OP_SHL, ix, kc32(k, 3)));
			(void)kg(k, "KERN-STORE", 0, addr, kop1(k, GRVK_OP_TRUNC64, x), 0);
			(void)kg(k, "KERN-STORE", 0, kop2(k, GRVK_OP_ADD, addr, kc32(k, 4)), kop1(k, GRVK_OP_HI64, x), 0);
			return v;
		}
		store = v.k == KV_F32 ? v.id : kn_n32(k, v);
		addr = kop2(k, GRVK_OP_ADD, off, kop2(k, GRVK_OP_SHL, ix, kc32(k, 2)));
		(void)kg(k, "KERN-STORE", 0, addr, store, 0);
		return v;
	}
}

/* (%struct-ref obj 'sname idx): a slot of the struct a global holds */
static kval kn_struct_ref(kctx *k, L form)
{
	L a = CDR(form), qt = car(CDR(a)), sname, ixf = car(CDR(CDR(a)));
	kval obj = kn_expr(k, car(a), 1, 0);
	gvar *g;
	lt *st;
	int idx;
	char *e, *lv;
	if (k->failed || obj.k == KV_BOT)
		return obj;
	if (obj.k != KV_OBJ)
		return kn_fail(k, form, "a slot of a struct that is not a global's", PLNK_FLAG_STRUCT);
	if (!CONSP(qt) || CAR(qt) != S_QUOTE || !SYMBOLP(car(CDR(qt))) || !INTP(ixf))
		return kn_fail(k, form, "a struct slot not known when lowered", PLNK_FLAG_STRUCT);
	sname = car(CDR(qt));
	idx = (int)iv_to_i64(INT_IV(ixf));
	if (!struct_isa(obj.t->sname, sname))
		return kn_fail(k, form, "a slot of another struct", PLNK_FLAG_STRUCT);
	g = get_gvar(obj.obj, form);
	st = slot_type(sname, idx, form);
	e = fmt("(&%s)", g->expr);
	{
		L s = obj.t->sname;
		while (s != sname) {
			e = fmt("(&(%s)->base)", e);
			s = struct_parent(s);
		}
	}
	lv = fmt("(%s)->%s", e, slot_path(sname, idx));
	if (st->k == LT_ARRAY) {
		int b = kn_buffer(k, KB_SLOT, obj.obj, sname, idx, st, lv, form);
		return b < 0 ? kv_mk(KV_NIL) : kn_arr(k, b, st);
	}
	if (st->k == LT_STRUCT)
		return kn_fail(k, form, "a struct in a struct's slot", PLNK_FLAG_STRUCT);
	{
		int i = kn_scalar(k, KS_SLOT, obj.obj, sname, idx, st, NULL, fmt("&%s", lv), form);
		return i < 0 ? kv_mk(KV_NIL) : kn_scalar_val(k, i);
	}
}

/* the specialisation of OP the C made for a call of arguments ARGS (n): of their kinds, constant where it
 * specialised a constant argument; of several, the one of most constants, then of the widest integers (the
 * values are exact whatever the type; a narrower one's checks are the C's, which passed) */
static spec *kn_spec(L op, int n, const kval *args)
{
	sym_specs *mine = specs_of(op, 0);
	spec *best = NULL;
	int bk = -1, bw = -1, j, i;
	for (j = 0; mine && j < mine->n; j++) {
		spec *s = mine->v[j];
		int ok = s->state == 2 && s->nargs == n, nk = 0, w = 0;
		for (i = 0; ok && i < n; i++) {
			lt *t = s->plt[i];
			kval v = args[i];
			if (t->k == LT_INT && t->isconst) {
				ok = v.k == KV_INT && v.kc && iv_eq(*t->cval, v.sgn ? iv_from_i64((int64_t)v.kv) : iv_from_u64(v.kv));
				nk++;
			} else if (t->k == LT_INT)
				ok = v.k == KV_INT && t->bits <= 64, w += t->bits;
			else if (t->k == LT_BOOL || t->k == LT_NIL)
				ok = v.k == KV_BOOL || v.k == KV_NIL;
			else if (t->k == LT_F32)
				ok = v.k == KV_F32;
			else if (t->k == LT_STRUCT)
				ok = v.k == KV_OBJ && struct_isa(v.t->sname, t->sname);
			else if (t->k == LT_ARRAY)
				ok = v.k == KV_ARR && lt_same(t, v.t);
			else
				ok = 0;
		}
		if (ok && (nk > bk || (nk == bk && w > bw)))
			best = s, bk = nk, bw = w;
	}
	return best;
}

/* a call of OP, a function of the program, with ARGFORMS: inlined, its parameters of the types of the C's
 * specialisation for its arguments (as the C converts them) */
static kval kn_call(kctx *k, L op, L argforms, L form, int want, int modw)
{
	L fn = SYM_FN(op), p, body;
	spec *s;
	int n = 0, i, top = k->nvars, base = k->base, frame = k->frame, any;
	uint32_t spid = k->spid;
	L fenv = k->fenv;
	kval *args, r;
	if (FN_ENV(fn) != NIL)
		return kn_fail(k, form, "a call of a closure", 0);
	for (i = 0; i < k->ncalls; i++)
		if (k->calls[i] == op)
			return kn_fail(k, form, "a function that calls itself", 0);
	if (k->ncalls >= KN_CALLS)
		return kn_fail(k, form, "calls nested deeper than the kernel lowering inlines", 0);
	for (p = FN_PARAMS(fn); CONSP(p); p = CDR(p)) {
		if (CAR(p) == S_OPTIONAL || CAR(p) == S_KEY || CAR(p) == S_REST || CAR(p) == S_AUX || !SYMBOLP(CAR(p)))
			return kn_fail(k, form, "a call of a function of &optional, &key or &rest parameters", 0);
		n++;
	}
	if (list_length(argforms) != n)
		return kn_fail(k, form, "a call of another number of arguments", 0);
	(void)kn_leaves(k, argforms, &any);
	if (any)
		return kn_fail(k, form, "an argument that may leave its block", 0);
	args = kn_alloc(sizeof(kval) * (size_t)(n ? n : 1));
	for (i = 0, p = argforms; i < n; i++, p = CDR(p)) {
		args[i] = kn_expr(k, CAR(p), 1, 0);
		if (k->failed || args[i].k == KV_BOT) {
			r = args[i];
			free(args);
			return r;
		}
	}
	if (!(s = kn_spec(op, n, args))) {
		free(args);
		return kn_fail(k, form, fmt("a call of %s of arguments no specialisation of the C takes", SYM_NAME(op)), 0);
	}
	k->base = k->nvars;
	k->frame = ++k->nframes;
	for (i = 0, p = FN_PARAMS(fn); i < n && !k->failed; i++, p = CDR(p)) {
		lt *t = s->plt[i];
		kval v = args[i];
		if (t->k == LT_KW) {
			kn_fail(k, form, "a keyword parameter value", 0);
			break;
		}
		if (t->k == LT_INT && t->isconst)
			v = kn_kiv(k, *t->cval, form);
		(void)kn_bind(k, CAR(p), v, t, 1, 0, form);
	}
	free(args);
	k->spid = s->id;
	k->fenv = FN_FENV(fn);
	k->calls[k->ncalls++] = op;
	body = parse_body(FN_BODY(fn), NULL, NULL);
	r = k->failed ? kv_mk(KV_NIL) : kn_progn(k, body, want, modw);
	k->ncalls--;
	k->spid = spid;
	k->fenv = fenv;
	k->base = base;
	k->frame = frame;
	k->nvars = top;
	return r;
}

/* ---- integers ------------------------------------------------------------------------------------------------ */

/* the bits V needs as a signed value */
static int kn_sbits(kval v) { return v.sgn ? v.bits : v.bits + 1; }

/* portable 128-bit signed two's-complement integer for exact constant folding (no GNU __int128) */
typedef struct {
	uint64_t lo;
	int64_t hi;
} kn_i128;

/* a constant's value, exact, as a 128-bit integer */
static kn_i128 kn_k128(kval v)
{
	kn_i128 r;
	r.lo = v.kv;
	r.hi = (v.sgn && (int64_t)v.kv < 0) ? -1 : 0;
	return r;
}

static kn_i128 kn_i128_add(kn_i128 a, kn_i128 b)
{
	kn_i128 r;
	r.lo = a.lo + b.lo;
	r.hi = (int64_t)((uint64_t)a.hi + (uint64_t)b.hi + (r.lo < a.lo ? 1u : 0u));
	return r;
}

static kn_i128 kn_i128_sub(kn_i128 a, kn_i128 b)
{
	kn_i128 r;
	r.lo = a.lo - b.lo;
	r.hi = (int64_t)((uint64_t)a.hi - (uint64_t)b.hi - (a.lo < b.lo ? 1u : 0u));
	return r;
}

static kn_i128 kn_i128_mul(kn_i128 a, kn_i128 b)
{
	uint64_t a0 = (uint32_t)a.lo, a1 = a.lo >> 32;
	uint64_t b0 = (uint32_t)b.lo, b1 = b.lo >> 32;
	uint64_t p00 = a0 * b0, p01 = a0 * b1, p10 = a1 * b0, p11 = a1 * b1;
	uint64_t mid = (p00 >> 32) + (uint32_t)p01 + (uint32_t)p10;
	uint64_t hi = p11 + (p01 >> 32) + (p10 >> 32) + (mid >> 32);
	kn_i128 r;
	r.lo = (p00 & UINT64_C(0xffffffff)) | (mid << 32);
	r.hi = (int64_t)(hi + (uint64_t)a.hi * b.lo + a.lo * (uint64_t)b.hi);
	return r;
}

static kn_i128 kn_i128_and(kn_i128 a, kn_i128 b)
{
	kn_i128 r;
	r.lo = a.lo & b.lo;
	r.hi = (int64_t)((uint64_t)a.hi & (uint64_t)b.hi);
	return r;
}

static kn_i128 kn_i128_or(kn_i128 a, kn_i128 b)
{
	kn_i128 r;
	r.lo = a.lo | b.lo;
	r.hi = (int64_t)((uint64_t)a.hi | (uint64_t)b.hi);
	return r;
}

static kn_i128 kn_i128_xor(kn_i128 a, kn_i128 b)
{
	kn_i128 r;
	r.lo = a.lo ^ b.lo;
	r.hi = (int64_t)((uint64_t)a.hi ^ (uint64_t)b.hi);
	return r;
}

static kn_i128 kn_i128_not(kn_i128 a)
{
	kn_i128 r;
	r.lo = ~a.lo;
	r.hi = (int64_t)(~(uint64_t)a.hi);
	return r;
}

static kn_i128 kn_i128_shl(kn_i128 a, int s)
{
	kn_i128 r;
	if (s == 0)
		return a;
	if (s >= 64) {
		r.hi = (int64_t)(a.lo << (s - 64));
		r.lo = 0;
	} else {
		r.hi = (int64_t)(((uint64_t)a.hi << s) | (a.lo >> (64 - s)));
		r.lo = a.lo << s;
	}
	return r;
}

static kn_i128 kn_i128_shr(kn_i128 a, int s)
{
	kn_i128 r;
	uint64_t sign = a.hi < 0 ? ~UINT64_C(0) : 0u;
	if (s == 0)
		return a;
	if (s >= 64) {
		int k = s - 64;
		r.lo = k == 0 ? (uint64_t)a.hi : (((uint64_t)a.hi >> k) | (sign << (64 - k)));
		r.hi = (int64_t)sign;
	} else {
		r.lo = (a.lo >> s) | ((uint64_t)a.hi << (64 - s));
		r.hi = (int64_t)(((uint64_t)a.hi >> s) | (sign << (64 - s)));
	}
	return r;
}

static int kn_i128_cmp(kn_i128 a, kn_i128 b)
{
	if (a.hi != b.hi)
		return a.hi < b.hi ? -1 : 1;
	return a.lo < b.lo ? -1 : a.lo > b.lo ? 1 : 0;
}

/* the constant R, when it fits 64 bits, else its low bits (only a modulus wants them) */
static kval kn_kfold(kctx *k, kn_i128 r, int modw, L form)
{
	if ((r.hi == 0 && r.lo <= (uint64_t)INT64_MAX) || (r.hi == -1 && r.lo >= (uint64_t)INT64_MIN))
		return kn_kint(k, r.lo, 1);
	if (r.hi == 0)
		return kn_kint(k, r.lo, 0);
	if (modw > 0 && modw <= 64) {
		kval v = kn_kint(k, r.lo, 0);
		v.exact = 0, v.kc = 0;
		return v;
	}
	return kn_fail(k, form, "a constant of more than 64 bits", 0);
}

/* the operands of a binary integer operation agree with the width it is done in: in 64 bits, both exact
 * or of 64 bits; in 32, any */
static int kn_ok_in(kctx *k, kval a, kval b, int w64, L form)
{
	if (a.k != KV_INT || b.k != KV_INT) {
		kn_fail(k, form, "an integer expected", 0);
		return 0;
	}
	if (w64 && ((!a.exact && !a.w64) || (!b.exact && !b.w64))) {
		kn_fail(k, form, "a value of 32 bits taken modulo its 32 bits where 64 are needed", 0);
		return 0;
	}
	return 1;
}

/* A + B, A - B (OP '-'), A * B (OP '*') */
static kval kn_arith(kctx *k, int op, kval a, kval b, int modw, L form)
{
	int sgn, bits, exact, w64;
	uint32_t id;
	if (a.k != KV_INT || b.k != KV_INT)
		return kn_fail(k, form, "an integer expected", 0);
	if (a.kc && b.kc && (op != '*' || (a.bits < 63 && b.bits < 63)))
		return kn_kfold(k, op == '+' ? kn_i128_add(kn_k128(a), kn_k128(b))
				   : op == '-' ? kn_i128_sub(kn_k128(a), kn_k128(b))
					       : kn_i128_mul(kn_k128(a), kn_k128(b)),
				modw, form);
	if (op == '*') {
		sgn = a.sgn || b.sgn;
		bits = sgn ? kn_sbits(a) + kn_sbits(b) : a.bits + b.bits;
	} else {
		sgn = op == '-' || a.sgn || b.sgn;
		bits = (sgn ? (kn_sbits(a) > kn_sbits(b) ? kn_sbits(a) : kn_sbits(b)) : (a.bits > b.bits ? a.bits : b.bits)) + 1;
	}
	exact = a.exact && b.exact && bits <= 64;
	if (!exact && !(modw > 0 && modw <= 64)) {
		/* a sum or difference of 65 bits needed exactly: its 64 bits, and the trap when it passes them (the C
		 * then holds it in 128; such a run is the CPU's) */
		if (op != '*' && a.exact && b.exact && bits == 65 && (a.sgn == b.sgn || kn_sbits(a.sgn ? b : a) <= 64)) {
			uint32_t x = kn_n64(k, a), y = kn_n64(k, b), r = kop2(k, op == '+' ? GRVK_OP_ADD64 : GRVK_OP_SUB64, x, y), ovf;
			uint32_t z = kc64(k, 0);
			if (!sgn) /* unsigned + unsigned: the carry */
				ovf = kop2(k, GRVK_OP_ULT64, r, x);
			else if (!a.sgn && !b.sgn) /* unsigned - unsigned: below 0 exactly when r's sign says not */
				ovf = kop2(k, GRVK_OP_BXOR, kop2(k, GRVK_OP_ULE64, y, x), kop2(k, GRVK_OP_SLE64, z, r));
			else if (op == '+') /* signed: operands of one sign, the sum of the other */
				ovf = kop2(k, GRVK_OP_SLT64, kop2(k, GRVK_OP_AND64, kop2(k, GRVK_OP_XOR64, x, r), kop2(k, GRVK_OP_XOR64, y, r)), z);
			else
				ovf = kop2(k, GRVK_OP_SLT64, kop2(k, GRVK_OP_AND64, kop2(k, GRVK_OP_XOR64, x, y), kop2(k, GRVK_OP_XOR64, x, r)), z);
			kn_trap_if(k, ovf);
			return kv_int(r, 1, sgn, 64, 1);
		}
		return kn_fail(k, form, "a value that may need more than 64 bits where it is needed exactly", 0);
	}
	w64 = !(modw > 0 && modw <= 32) && (bits > 32 || a.w64 || b.w64);
	if (!kn_ok_in(k, a, b, w64, form))
		return kv_mk(KV_NIL);
	id = kop2(k, w64 ? (op == '+' ? GRVK_OP_ADD64 : op == '-' ? GRVK_OP_SUB64 : GRVK_OP_MUL64)
			 : (op == '+' ? GRVK_OP_ADD : op == '-' ? GRVK_OP_SUB : GRVK_OP_MUL),
		  kn_nw(k, a, w64), kn_nw(k, b, w64));
	return kv_int(id, w64, sgn, bits > 64 ? 64 : bits, exact && (w64 || bits <= 32));
}

/* LOGAND (OP '&'), LOGIOR ('|'), LOGXOR ('^') of A and B */
static kval kn_logop(kctx *k, int op, kval a, kval b, int modw, L form)
{
	int sgn, bits, exact, w64;
	if (a.k != KV_INT || b.k != KV_INT)
		return kn_fail(k, form, "an integer expected", 0);
	if (a.kc && b.kc) {
		kn_i128 x = kn_k128(a), y = kn_k128(b);
		return kn_kfold(k, op == '&' ? kn_i128_and(x, y) : op == '|' ? kn_i128_or(x, y) : kn_i128_xor(x, y), modw, form);
	}
	if (op == '&' && (!a.sgn || !b.sgn)) {
		/* below the unsigned one's bits */
		sgn = 0;
		bits = !a.sgn && !b.sgn ? (a.bits < b.bits ? a.bits : b.bits) : !a.sgn ? a.bits : b.bits;
		/* exact when the unsigned one is, and the other's low bits it keeps are right */
		exact = (!a.sgn && a.exact && (b.exact || a.bits <= (b.w64 ? 64 : 32))) ||
			(!b.sgn && b.exact && (a.exact || b.bits <= (a.w64 ? 64 : 32)));
	} else {
		sgn = a.sgn || b.sgn;
		bits = sgn ? (kn_sbits(a) > kn_sbits(b) ? kn_sbits(a) : kn_sbits(b)) : (a.bits > b.bits ? a.bits : b.bits);
		exact = a.exact && b.exact;
	}
	if (!exact && !(modw > 0 && modw <= 64))
		return kn_fail(k, form, "a value that may need more than 64 bits where it is needed exactly", 0);
	w64 = !(modw > 0 && modw <= 32) && (bits > 32 || a.w64 || b.w64);
	if (!kn_ok_in(k, a, b, w64, form))
		return kv_mk(KV_NIL);
	return kv_int(kop2(k, w64 ? (op == '&' ? GRVK_OP_AND64 : op == '|' ? GRVK_OP_OR64 : GRVK_OP_XOR64)
				  : (op == '&' ? GRVK_OP_AND : op == '|' ? GRVK_OP_OR : GRVK_OP_XOR),
			   kn_nw(k, a, w64), kn_nw(k, b, w64)),
		      w64, sgn, bits, exact && (w64 || bits <= 32));
}

/* X shifted left by the constant S (right when below 0) */
static kval kn_ashk(kctx *k, kval x, int s, int modw, L form)
{
	if (x.k != KV_INT)
		return kn_fail(k, form, "an integer expected", 0);
	if (s >= 0) {
		int bits = x.bits + s, exact = x.exact && bits <= 64, w64 = !(modw > 0 && modw <= 32) && (bits > 32 || x.w64);
		if (x.kc && s + x.bits < 126)
			return kn_kfold(k, kn_i128_shl(kn_k128(x), s), modw, form);
		if (!exact && !(modw > 0 && modw <= 64))
			return kn_fail(k, form, "a value that may need more than 64 bits where it is needed exactly", 0);
		if (w64 && !x.exact && !x.w64)
			return kn_fail(k, form, "a value of 32 bits taken modulo its 32 bits where 64 are needed", 0);
		if (s >= (w64 ? 64 : 32))
			return kv_int(w64 ? kc64(k, 0) : kc32(k, 0), w64, 0, 1, 0);
		return kv_int(kop2(k, w64 ? GRVK_OP_SHL64 : GRVK_OP_SHL, kn_nw(k, x, w64), w64 ? kc64(k, (uint64_t)s) : kc32(k, (uint32_t)s)),
			      w64, x.sgn, bits > 64 ? 64 : bits, exact && (w64 || bits <= 32));
	}
	if (!x.exact)
		return kn_fail(k, form, "a right shift of a value known only modulo 2^n", 0);
	{
		int r = -s, w64 = x.w64, bits = x.bits - r;
		if (x.kc) {
			kn_i128 v;
			if (r >= 64) {
				int neg = x.sgn && (int64_t)x.kv < 0;
				v.lo = neg ? ~UINT64_C(0) : 0u;
				v.hi = neg ? -1 : 0;
			} else {
				v = kn_i128_shr(kn_k128(x), r);
			}
			return kn_kfold(k, v, modw, form);
		}
		if (r >= (w64 ? 64 : 32))
			r = w64 ? 63 : 31;
		if (!x.sgn && s <= -(w64 ? 64 : 32))
			return kv_int(w64 ? kc64(k, 0) : kc32(k, 0), w64, 0, 1, 1);
		return kv_int(kop2(k, w64 ? (x.sgn ? GRVK_OP_ASR64 : GRVK_OP_SHR64) : (x.sgn ? GRVK_OP_ASR : GRVK_OP_SHR), x.id,
				   w64 ? kc64(k, (uint64_t)r) : kc32(k, (uint32_t)r)),
			      w64, x.sgn, bits < 1 ? 1 : bits, 1);
	}
}

/* X shifted right by R (an exact non-negative integer); past the width, its sign */
static kval kn_shr_var(kctx *k, kval x, kval r, L form)
{
	int w64 = x.w64;
	uint32_t rn, inr, sh;
	if (!x.exact || r.k != KV_INT || !r.exact)
		return kn_fail(k, form, "a right shift of a value known only modulo 2^n", 0);
	rn = kn_nw(k, r, w64);
	inr = r.bits < (w64 ? 6 : 5) && !r.sgn ? kcb(k, 1) : kop2(k, w64 ? GRVK_OP_ULT64 : GRVK_OP_ULT, rn, w64 ? kc64(k, 64) : kc32(k, 32));
	if (r.w64 && !w64)
		rn = kn_n32(k, r), inr = kop2(k, GRVK_OP_ULT64, r.id, kc64(k, 32));
	if (x.sgn) {
		sh = kop2(k, w64 ? GRVK_OP_ASR64 : GRVK_OP_ASR, x.id,
			  kop3(k, w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, inr, rn, w64 ? kc64(k, 63) : kc32(k, 31)));
		return kv_int(sh, w64, 1, x.bits, 1);
	}
	sh = kop3(k, w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, inr, kop2(k, w64 ? GRVK_OP_SHR64 : GRVK_OP_SHR, x.id, rn),
		  w64 ? kc64(k, 0) : kc32(k, 0));
	return kv_int(sh, w64, 0, x.bits, 1);
}

/* X shifted left by S (an exact non-negative integer); past the width, 0 */
static kval kn_shl_var(kctx *k, kval x, kval s, int modw, L form)
{
	int maxs = s.bits >= 7 ? 127 : (1 << s.bits) - 1, bits = x.bits + maxs, exact = x.exact && bits <= 64;
	int w64 = !(modw > 0 && modw <= 32) && (bits > 32 || x.w64);
	uint32_t sn, inr;
	if (!exact && !(modw > 0 && modw <= 64))
		return kn_fail(k, form, "a left shift that may need more than 64 bits where it is needed exactly", 0);
	if (w64 && !x.exact && !x.w64)
		return kn_fail(k, form, "a value of 32 bits taken modulo its 32 bits where 64 are needed", 0);
	sn = kn_nw(k, s, w64);
	inr = kop2(k, w64 ? GRVK_OP_ULT64 : GRVK_OP_ULT, sn, w64 ? kc64(k, 64) : kc32(k, 32));
	if (s.w64 && !w64)
		inr = kop2(k, GRVK_OP_ULT64, s.id, kc64(k, 32));
	return kv_int(kop3(k, w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, inr, kop2(k, w64 ? GRVK_OP_SHL64 : GRVK_OP_SHL, kn_nw(k, x, w64), sn),
			   w64 ? kc64(k, 0) : kc32(k, 0)),
		      w64, x.sgn, bits > 64 ? 64 : bits, exact && (w64 || bits <= 32));
}

/* (ash x s) */
static kval kn_ash(kctx *k, L form, int modw)
{
	L a = CDR(form), sf = car(CDR(a));
	kval x, s;
	/* (ash x (- e)): a right shift by E */
	if (CONSP(sf) && sym_is(CAR(sf), NV(minus)) && CONSP(CDR(sf)) && CDR(CDR(sf)) == NIL) {
		kval e = kn_expr(k, car(CDR(sf)), 1, 0);
		if (k->failed)
			return e;
		if (e.k == KV_INT && !e.sgn && !e.kc) {
			x = kn_expr(k, car(a), 1, 0);
			if (k->failed)
				return x;
			return kn_shr_var(k, x, e, form);
		}
	}
	s = kn_expr(k, sf, 1, 0);
	if (k->failed)
		return s;
	if (s.k != KV_INT || !s.exact)
		return kn_fail(k, form, "an ASH by a count that is not an exact integer", 0);
	if (s.kc) {
		int64_t c = s.sgn ? (int64_t)s.kv : (s.kv > 1000 ? 1000 : (int64_t)s.kv);
		if (c > 1000)
			c = 1000;
		if (c < -1000)
			c = -1000;
		x = kn_expr(k, car(a), 1, c >= 0 ? modw : 0);
		if (k->failed)
			return x;
		return kn_ashk(k, x, (int)c, modw, form);
	}
	/* a count of either sign: X is needed exactly, for the right shift */
	x = kn_expr(k, car(a), 1, s.sgn ? 0 : modw);
	if (k->failed || x.k != KV_INT)
		return x.k == KV_INT ? x : kn_fail(k, form, "an integer expected", 0);
	if (!s.sgn)
		return kn_shl_var(k, x, s, modw, form);
	{
		/* below 0 right by -S, else left by S: both made, one taken */
		int sw = s.w64;
		uint32_t z = sw ? kc64(k, 0) : kc32(k, 0);
		uint32_t neg = kop2(k, sw ? GRVK_OP_SLT64 : GRVK_OP_SLT, s.id, z);
		kval rs = kv_int(kop3(k, sw ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, neg, kop2(k, sw ? GRVK_OP_SUB64 : GRVK_OP_SUB, z, s.id), z), sw, 0,
				 s.bits, 1);
		kval ls = kv_int(kop3(k, sw ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, neg, z, s.id), sw, 0, s.bits > 1 ? s.bits - 1 : 1, 1);
		kval r = kn_shr_var(k, x, rs, form), l, j;
		if (k->failed)
			return r;
		l = kn_shl_var(k, x, ls, modw, form);
		if (k->failed)
			return l;
		j = kv_int(0, r.w64 || l.w64, x.sgn, l.bits > r.bits ? l.bits : r.bits, l.exact);
		j.id = kop3(k, j.w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, neg, kn_nw(k, r, j.w64), kn_nw(k, l, j.w64));
		return j;
	}
}

/* the constant integer FORM has, without making a node: a literal, a constant, a variable of the walk that is
 * one, or a foldable function of them */
static int kn_constp(kctx *k, L form, iv *out, int depth)
{
	if (INTP(form)) {
		*out = INT_IV(form);
		return 1;
	}
	if (SYMBOLP(form)) {
		int i = kn_var(k, form);
		if (i >= 0) {
			kval v = k->vars[i].v;
			if (v.k == KV_INT && v.kc) {
				*out = v.sgn ? iv_from_i64((int64_t)v.kv) : iv_from_u64(v.kv);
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
	if (!CONSP(form) || depth > 30 || !SYMBOLP(CAR(form)))
		return 0;
	if (CAR(form) == S_QUOTE && INTP(car(CDR(form)))) {
		*out = INT_IV(car(CDR(form)));
		return 1;
	}
	{
		static const char *foldable[] = {"+", "-", "*", "ASH", "LOGAND", "LOGIOR", "LOGXOR", "LOGNOT", "1+", "1-", "MIN", "MAX",
						 "ABS", "INTEGER-LENGTH", "LOGCOUNT", NULL};
		static nview foldable_nv[sizeof foldable / sizeof *foldable];
		L op = CAR(form), a, vals = NIL;
		if (SYM_FLAGS(op) & SF_MACRO) {
			L e = mexpand1(form, k->fenv);
			return e != form && kn_constp(k, e, out, depth + 1);
		}
		if (!nv_member(SYM_NV(op), foldable, foldable_nv) || !(SYM_FLAGS(op) & SF_FBOUND))
			return 0;
		for (a = CDR(form); CONSP(a); a = CDR(a)) {
			iv v;
			if (!kn_constp(k, CAR(a), &v, depth + 1))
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
}

/* (byte s p) with each constant (-1 when not) */
static void kn_bytespec(kctx *k, L bs, L *sf, L *pf, int *s, int *p)
{
	iv v;
	*s = *p = -1;
	*sf = *pf = ABSENT;
	while (CONSP(bs) && SYMBOLP(CAR(bs)) && (SYM_FLAGS(CAR(bs)) & SF_MACRO) && !sym_is(CAR(bs), NV(BYTE))) {
		L e = mexpand1(bs, k->fenv);
		if (e == bs)
			break;
		bs = e;
	}
	if (!CONSP(bs) || !sym_is(CAR(bs), NV(BYTE)))
		return;
	*sf = car(CDR(bs));
	*pf = car(CDR(CDR(bs)));
	if (kn_constp(k, *sf, &v, 0) && iv_fits_i64(v) && iv_to_i64(v) >= 0 && iv_to_i64(v) <= 4096)
		*s = (int)iv_to_i64(v);
	if (kn_constp(k, *pf, &v, 0) && iv_fits_i64(v) && iv_to_i64(v) >= 0 && iv_to_i64(v) <= 4096)
		*p = (int)iv_to_i64(v);
}

/* the mask of S's low bits, S (an exact integer of 64 bits) clamped to 64 */
static uint32_t kn_mask_var(kctx *k, kval s)
{
	uint32_t s64 = kn_n64(k, s), big = kop2(k, GRVK_OP_ULT64, kc64(k, 63), s64); /* S above 63, or below 0 */
	uint32_t m = kop2(k, GRVK_OP_SUB64, kop2(k, GRVK_OP_SHL64, kc64(k, 1), kop3(k, GRVK_OP_SELECT64, big, kc64(k, 0), s64)), kc64(k, 1));
	return kop3(k, GRVK_OP_SELECT64, big, kc64(k, UINT64_MAX), m);
}

/* (ldb (byte s p) x) */
static kval kn_ldb(kctx *k, L form)
{
	L a = CDR(form), sf, pf;
	int s, p;
	kval x;
	kn_bytespec(k, car(a), &sf, &pf, &s, &p);
	if (sf == ABSENT)
		return kn_fail(k, form, "LDB of no byte specifier", 0);
	if (s >= 0 && p >= 0 && s + p <= 64) {
		int w = s + p, w64 = w > 32;
		uint32_t id;
		x = kn_expr(k, car(CDR(a)), 1, w ? w : 1);
		if (k->failed || x.k != KV_INT)
			return x.k == KV_INT ? x : kn_fail(k, form, "an integer expected", 0);
		if (x.kc) {
			kn_i128 one = { 1u, 0 }, m = kn_i128_sub(kn_i128_shl(one, s), one);
			return kn_kfold(k, kn_i128_and(kn_i128_shr(kn_k128(x), p), m), 0, form);
		}
		if (w64 && !x.exact && !x.w64)
			return kn_fail(k, form, "a value of 32 bits taken modulo its 32 bits where 64 are needed", 0);
		id = kn_nw(k, x, w64);
		if (p)
			id = kop2(k, w64 ? GRVK_OP_SHR64 : GRVK_OP_SHR, id, w64 ? kc64(k, (uint64_t)p) : kc32(k, (uint32_t)p));
		if (s < (w64 ? 64 : 32))
			id = kop2(k, w64 ? GRVK_OP_AND64 : GRVK_OP_AND, id,
				  w64 ? kc64(k, (UINT64_C(1) << s) - 1u) : kc32(k, (uint32_t)((UINT64_C(1) << s) - 1u)));
		{
			kval r = kv_int(id, w64, 0, s ? s : 1, 1);
			if (s <= 32 && w64)
				r = kv_int(kop1(k, GRVK_OP_TRUNC64, id), 0, 0, s ? s : 1, 1);
			return r;
		}
	}
	{
		/* a run-time position or size (or a field past 64 bits): X exact, shifted right, masked */
		kval pv = p >= 0 ? kn_kint(k, (uint64_t)p, 0) : kn_expr(k, pf, 1, 0);
		kval sv = s >= 0 ? kn_kint(k, (uint64_t)(s > 64 ? 64 : s), 0) : kn_expr(k, sf, 1, 0);
		kval sh;
		x = kn_expr(k, car(CDR(a)), 1, 0);
		if (k->failed)
			return x;
		if (x.k != KV_INT || !x.exact || pv.k != KV_INT || !pv.exact || sv.k != KV_INT || !sv.exact)
			return kn_fail(k, form, "LDB of values that are not exact integers", 0);
		if (x.sgn && s < 0)
			return kn_fail(k, form, "LDB of a run-time size of a value of either sign", 0);
		if (pv.sgn)
			return kn_fail(k, form, "LDB of a position that may be negative", 0);
		/* a size past 64, or below 0 (as the C's unsigned count), is 64 (kn_mask_var) */
		x = kv_int(kn_n64(k, x), 1, x.sgn, x.bits, 1);
		sh = kn_shr_var(k, x, pv, form);
		if (k->failed)
			return sh;
		return kv_int(kop2(k, GRVK_OP_AND64, sh.id, kn_mask_var(k, sv)), 1, 0, s >= 0 && s < 64 ? (s ? s : 1) : x.bits, 1);
	}
}

/* A < B (OP '<'), A <= B ('l'), A = B ('=') of exact integers, as bool nodes */
static uint32_t kn_cmp(kctx *k, int op, kval a, kval b, L form)
{
	int w64;
	if (a.k != KV_INT || b.k != KV_INT || !a.exact || !b.exact) {
		kn_fail(k, form, "a comparison of values that are not exact integers", 0);
		return 0;
	}
	if (a.kc && b.kc) {
		int c = kn_i128_cmp(kn_k128(a), kn_k128(b));
		return kcb(k, op == '<' ? c < 0 : op == 'l' ? c <= 0 : c == 0);
	}
	if (a.sgn != b.sgn && ((a.sgn ? b.bits : a.bits) >= 64)) {
		/* a signed value against an unsigned one of 64 bits: the signed one below 0 is below it */
		kval s = a.sgn ? a : b, u = a.sgn ? b : a;
		uint32_t s64 = kn_n64(k, s), u64 = u.id, neg = kop2(k, GRVK_OP_SLT64, s64, kc64(k, 0));
		if (op == '=')
			return kop2(k, GRVK_OP_BAND, kop1(k, GRVK_OP_BNOT, neg), kop2(k, GRVK_OP_EQ64, s64, u64));
		if (a.sgn) /* s < u: below 0, or below it unsigned */
			return kop2(k, GRVK_OP_BOR, neg, kop2(k, op == '<' ? GRVK_OP_ULT64 : GRVK_OP_ULE64, s64, u64));
		/* u < s: s not below 0 and u below it */
		return kop2(k, GRVK_OP_BAND, kop1(k, GRVK_OP_BNOT, neg), kop2(k, op == '<' ? GRVK_OP_ULT64 : GRVK_OP_ULE64, u64, s64));
	}
	{
		int sgn = a.sgn || b.sgn, need = sgn ? (kn_sbits(a) > kn_sbits(b) ? kn_sbits(a) : kn_sbits(b))
						      : (a.bits > b.bits ? a.bits : b.bits);
		w64 = need > 32 || a.w64 || b.w64;
		if (op == '=')
			return kop2(k, w64 ? GRVK_OP_EQ64 : GRVK_OP_EQ, kn_nw(k, a, w64), kn_nw(k, b, w64));
		return kop2(k, w64 ? (op == '<' ? (sgn ? GRVK_OP_SLT64 : GRVK_OP_ULT64) : (sgn ? GRVK_OP_SLE64 : GRVK_OP_ULE64))
				   : (op == '<' ? (sgn ? GRVK_OP_SLT : GRVK_OP_ULT) : (sgn ? GRVK_OP_SLE : GRVK_OP_ULE)),
			    kn_nw(k, a, w64), kn_nw(k, b, w64));
	}
}

/* the select of C (a bool node) between A and B, of kind R */
static kval kn_select(kctx *k, uint32_t c, kval a, kval b, kval r)
{
	r.id = r.k == KV_BOOL ? kop2(k, GRVK_OP_BOR, kop2(k, GRVK_OP_BAND, c, kn_as(k, a, r)),
				      kop2(k, GRVK_OP_BAND, kop1(k, GRVK_OP_BNOT, c), kn_as(k, b, r)))
			      : kop3(k, r.k == KV_INT && r.w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, c, kn_as(k, a, r), kn_as(k, b, r));
	r.kc = 0;
	return r;
}

/* (op x y) of TRUNCATE, FLOOR, MOD, REM: the divisor checked against 0 */
static kval kn_divide(kctx *k, L form, const char *op, kval x, kval y)
{
	int w64, sgn, quot = !strcmp(op, "TRUNCATE") || !strcmp(op, "FLOOR");
	uint32_t xn, yn, nz;
	if (x.k != KV_INT || y.k != KV_INT || !x.exact || !y.exact)
		return kn_fail(k, form, "a division of values that are not exact integers", 0);
	if (x.sgn && x.bits >= 64 && y.sgn)
		return kn_fail(k, form, "a division whose quotient may need 65 bits", 0);
	sgn = x.sgn || y.sgn;
	w64 = x.w64 || y.w64 || x.bits > 32 || y.bits > 32 || (sgn && (kn_sbits(x) > 32 || kn_sbits(y) > 32));
	xn = kn_nw(k, x, w64);
	yn = kn_nw(k, y, w64);
	if (!(y.kc && y.kv != 0)) {
		nz = kop2(k, w64 ? GRVK_OP_NE64 : GRVK_OP_NE, yn, w64 ? kc64(k, 0) : kc32(k, 0));
		kn_trap_if(k, kop1(k, GRVK_OP_BNOT, nz));
		yn = kop3(k, w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, nz, yn, w64 ? kc64(k, 1) : kc32(k, 1));
	}
	if (!sgn) {
		uint32_t r = kop2(k, w64 ? (quot ? GRVK_OP_UDIV64 : GRVK_OP_UREM64) : (quot ? GRVK_OP_UDIV : GRVK_OP_UREM), xn, yn);
		return kv_int(r, w64, 0, quot ? x.bits : y.bits, 1);
	}
	if (!x.sgn || !y.sgn) {
		/* one of them unsigned: in signed arithmetic of a width that holds it */
		if (!w64 && (kn_sbits(x) > 32 || kn_sbits(y) > 32))
			w64 = 1, xn = kn_n64(k, x), yn = kn_n64(k, y);
	}
	{
		uint32_t q = kop2(k, w64 ? GRVK_OP_SDIV64 : GRVK_OP_SDIV, xn, yn);
		uint32_t r = kop2(k, w64 ? GRVK_OP_SREM64 : GRVK_OP_SREM, xn, yn);
		int qbits = kn_sbits(x) + 1 > 64 ? 64 : kn_sbits(x) + 1, rbits = kn_sbits(y);
		if (!strcmp(op, "TRUNCATE"))
			return kv_int(q, w64, 1, qbits, 1);
		if (!strcmp(op, "REM"))
			return kv_int(r, w64, 1, rbits, 1);
		{
			/* FLOOR and MOD: a remainder of the divisor's other sign moves one down */
			uint32_t z = w64 ? kc64(k, 0) : kc32(k, 0);
			uint32_t adj = kop2(k, GRVK_OP_BAND, kop2(k, w64 ? GRVK_OP_NE64 : GRVK_OP_NE, r, z),
					    kop2(k, w64 ? GRVK_OP_SLT64 : GRVK_OP_SLT, kop2(k, w64 ? GRVK_OP_XOR64 : GRVK_OP_XOR, r, yn), z));
			if (!strcmp(op, "FLOOR"))
				return kv_int(kop3(k, w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, adj,
						   kop2(k, w64 ? GRVK_OP_SUB64 : GRVK_OP_SUB, q, w64 ? kc64(k, 1) : kc32(k, 1)), q),
					      w64, 1, qbits, 1);
			return kv_int(kop3(k, w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, adj, kop2(k, w64 ? GRVK_OP_ADD64 : GRVK_OP_ADD, r, yn), r),
				      w64, y.sgn, y.bits, 1);
		}
	}
}

/* V's bits counted (LOGCOUNT) or its length (INTEGER-LENGTH), of an exact integer; below 0, of its complement */
static kval kn_count(kctx *k, kval v, int length, L form)
{
	uint32_t x, lo, hi, r;
	if (v.k != KV_INT || !v.exact)
		return kn_fail(k, form, "a count of a value that is not an exact integer", 0);
	if (v.w64) {
		x = v.id;
		if (v.sgn)
			x = kop3(k, GRVK_OP_SELECT64, kop2(k, GRVK_OP_SLT64, x, kc64(k, 0)), kop1(k, GRVK_OP_NOT64, x), x);
		lo = kop1(k, GRVK_OP_TRUNC64, x);
		hi = kop1(k, GRVK_OP_HI64, x);
		if (length)
			r = kop3(k, GRVK_OP_SELECT, kop2(k, GRVK_OP_NE, hi, kc32(k, 0)),
				 kop2(k, GRVK_OP_SUB, kc32(k, 64), kop1(k, GRVK_OP_CLZ, hi)),
				 kop2(k, GRVK_OP_SUB, kc32(k, 32), kop1(k, GRVK_OP_CLZ, lo)));
		else
			r = kop2(k, GRVK_OP_ADD, kop1(k, GRVK_OP_POPCNT, lo), kop1(k, GRVK_OP_POPCNT, hi));
	} else {
		x = v.id;
		if (v.sgn)
			x = kop3(k, GRVK_OP_SELECT, kop2(k, GRVK_OP_SLT, x, kc32(k, 0)), kop1(k, GRVK_OP_NOT, x), x);
		r = length ? kop2(k, GRVK_OP_SUB, kc32(k, 32), kop1(k, GRVK_OP_CLZ, x)) : kop1(k, GRVK_OP_POPCNT, x);
	}
	return kv_int(r, 0, 0, 7, 1);
}

/* (logbitp i x) */
static kval kn_logbitp(kctx *k, L form)
{
	L a = CDR(form);
	iv ki;
	kval x, i;
	if (kn_constp(k, car(a), &ki, 0) && iv_fits_i64(ki) && iv_to_i64(ki) >= 0 && iv_to_i64(ki) < 64) {
		int b = (int)iv_to_i64(ki), w64 = b >= 32;
		x = kn_expr(k, car(CDR(a)), 1, b + 1);
		if (k->failed || x.k != KV_INT)
			return x.k == KV_INT ? x : kn_fail(k, form, "an integer expected", 0);
		if (w64 && !x.exact && !x.w64)
			return kn_fail(k, form, "a value of 32 bits taken modulo its 32 bits where 64 are needed", 0);
		if (w64)
			return kv_bool(kop2(k, GRVK_OP_NE64, kop2(k, GRVK_OP_AND64, kn_n64(k, x), kc64(k, UINT64_C(1) << b)), kc64(k, 0)));
		return kv_bool(kop2(k, GRVK_OP_NE, kop2(k, GRVK_OP_AND, kn_n32(k, x), kc32(k, 1u << b)), kc32(k, 0)));
	}
	i = kn_expr(k, car(a), 1, 0);
	x = kn_expr(k, car(CDR(a)), 1, 0);
	if (k->failed)
		return x;
	if (i.k != KV_INT || !i.exact || x.k != KV_INT || !x.exact)
		return kn_fail(k, form, "LOGBITP of values that are not exact integers", 0);
	{
		/* past bit 63 the sign; an unsigned value of 64 bits has none. An index below 0 is, as the C's unsigned
		 * count, past them */
		uint32_t x64 = kn_n64(k, x), i64 = kn_n64(k, i), in = kop2(k, GRVK_OP_ULT64, i64, kc64(k, 64));
		uint32_t bit = kop2(k, GRVK_OP_NE64,
				    kop2(k, GRVK_OP_AND64, kop2(k, GRVK_OP_SHR64, x64, kop3(k, GRVK_OP_SELECT64, in, i64, kc64(k, 63))),
					 kc64(k, 1)),
				    kc64(k, 0));
		return kv_bool(x.sgn || x.bits < 64 ? bit : kop2(k, GRVK_OP_BAND, in, bit));
	}
}

/* ---- floats (single-float bits in a u32 node) ---------------------------------------------------------------- */

static uint32_t kn_fbits(kctx *k, kval v, L form)
{
	if (v.k == KV_F32)
		return v.id;
	if (v.k == KV_INT && v.exact && kn_sbits(v) <= 32)
		return kop1(k, v.sgn ? GRVK_OP_I2F : GRVK_OP_U2F, kn_n32(k, v));
	kn_fail(k, form, "a float of a value the kernel does not convert", 0);
	return 0;
}

static kval kn_f32(uint32_t id)
{
	kval r = kv_mk(KV_F32);
	r.id = id;
	return r;
}

/* ---- the forms ------------------------------------------------------------------------------------------------ */

/* the values of ARGS, at most MAX */
static int kn_args(kctx *k, L args, kval *v, int max, L form)
{
	int n = 0, any;
	(void)kn_leaves(k, args, &any);
	if (any) {
		kn_fail(k, form, "an argument that may leave its block", 0);
		return 0;
	}
	for (; CONSP(args) && !k->failed; args = CDR(args)) {
		if (n >= max) {
			kn_fail(k, form, "too many arguments", 0);
			return 0;
		}
		v[n] = kn_expr(k, CAR(args), 1, 0);
		if (v[n].k == KV_BOT) {
			kn_fail(k, form, "an argument that leaves", 0);
			return 0;
		}
		n++;
	}
	return n;
}

/* a function form of the CL builtins the kernel lowers in place; *DONE 0 when OP is not one */
static kval kn_builtin(kctx *k, L form, L op, int want, int modw, int *done)
{
	const char *n = SYM_NAME(op);
	L a = CDR(form);
	kval v[16], r;
	int c, i;
	*done = 1;
	if (!strcmp(n, "+") || !strcmp(n, "-") || !strcmp(n, "*")) {
		int o = n[0];
		/* their operands under the same modulus (a sum's low bits are its operands' low bits') */
		int any;
		(void)kn_leaves(k, a, &any);
		if (any)
			return kn_fail(k, form, "an argument that may leave its block", 0);
		c = 0;
		for (L p = a; CONSP(p) && !k->failed; p = CDR(p)) {
			if (c >= 16)
				return kn_fail(k, form, "too many arguments", 0);
			v[c++] = kn_expr(k, CAR(p), 1, modw);
		}
		if (k->failed)
			return kv_mk(KV_NIL);
		for (i = 0; i < c; i++)
			if (v[i].k == KV_F32) {
				uint32_t acc = kn_fbits(k, v[0], form);
				if (c == 1)
					return o == '-' ? kn_f32(kop2(k, GRVK_OP_XOR, acc, kc32(k, 0x80000000u))) : v[0];
				for (i = 1; i < c; i++)
					acc = kop2(k, o == '+' ? GRVK_OP_FADD : o == '-' ? GRVK_OP_FSUB : GRVK_OP_FMUL, acc, kn_fbits(k, v[i], form));
				return kn_f32(acc);
			}
		if (c == 0)
			return kn_kint(k, o == '*' ? 1 : 0, 0);
		if (c == 1)
			return o == '-' ? kn_arith(k, '-', kn_kint(k, 0, 0), v[0], modw, form) : v[0];
		r = v[0];
		for (i = 1; i < c && !k->failed; i++)
			r = kn_arith(k, o, r, v[i], modw, form);
		return r;
	}
	if (!strcmp(n, "1+") || !strcmp(n, "1-")) {
		r = kn_expr(k, car(a), 1, modw);
		if (k->failed)
			return r;
		return kn_arith(k, n[1] == '+' ? '+' : '-', r, kn_kint(k, 1, 0), modw, form);
	}
	if (!strcmp(n, "LOGAND") || !strcmp(n, "LOGIOR") || !strcmp(n, "LOGXOR")) {
		int o = n[3] == 'A' ? '&' : n[3] == 'I' ? '|' : '^', any;
		iv m;
		if (o == '&' && list_length(a) == 2) {
			/* (logand MASK e): E modulo 2^(integer-length MASK) */
			L other = ABSENT;
			if (kn_constp(k, car(a), &m, 0))
				other = car(CDR(a));
			else if (kn_constp(k, car(CDR(a)), &m, 0))
				other = car(a);
			if (other != ABSENT && !iv_negp(m) && iv_length(m) <= 64) {
				int len = iv_length(m) ? iv_length(m) : 1;
				kval e = kn_expr(k, other, 1, len);
				if (k->failed)
					return e;
				if (e.k != KV_INT)
					return kn_fail(k, form, "an integer expected", 0);
				r = kn_mask(k, e, 0, len);
				if (len < 64 && iv_lo(m) != (UINT64_C(1) << len) - 1u) {
					int w64 = len > 32;
					r = kv_int(kop2(k, w64 ? GRVK_OP_AND64 : GRVK_OP_AND, r.id, w64 ? kc64(k, iv_lo(m)) : kc32(k, (uint32_t)iv_lo(m))), w64, 0, len, 1);
				} else if (len == 64 && iv_lo(m) != UINT64_MAX)
					r = kv_int(kop2(k, GRVK_OP_AND64, r.id, kc64(k, iv_lo(m))), 1, 0, 64, 1);
				return r;
			}
		}
		(void)kn_leaves(k, a, &any);
		if (any)
			return kn_fail(k, form, "an argument that may leave its block", 0);
		c = 0;
		for (L p = a; CONSP(p) && !k->failed; p = CDR(p)) {
			if (c >= 16)
				return kn_fail(k, form, "too many arguments", 0);
			v[c++] = kn_expr(k, CAR(p), 1, modw);
		}
		if (k->failed)
			return kv_mk(KV_NIL);
		if (c == 0)
			return kn_kint(k, o == '&' ? UINT64_MAX : 0, o == '&');
		r = v[0];
		for (i = 1; i < c && !k->failed; i++)
			r = kn_logop(k, o, r, v[i], modw, form);
		return r;
	}
	if (!strcmp(n, "LOGNOT")) {
		r = kn_expr(k, car(a), 1, modw);
		if (k->failed || r.k != KV_INT)
			return r.k == KV_INT ? r : kn_fail(k, form, "an integer expected", 0);
		if (r.kc)
			return kn_kfold(k, kn_i128_not(kn_k128(r)), modw, form);
		return kv_int(kop1(k, r.w64 ? GRVK_OP_NOT64 : GRVK_OP_NOT, r.id), r.w64, 1, kn_sbits(r) > 64 ? 64 : kn_sbits(r),
			      r.exact && kn_sbits(r) <= (r.w64 ? 64 : 32));
	}
	if (!strcmp(n, "ASH"))
		return kn_ash(k, form, modw);
	if (!strcmp(n, "LDB"))
		return kn_ldb(k, form);
	if (!strcmp(n, "LOGBITP"))
		return kn_logbitp(k, form);
	if (!strcmp(n, "LOGCOUNT") || !strcmp(n, "INTEGER-LENGTH")) {
		r = kn_expr(k, car(a), 1, 0);
		return k->failed ? r : kn_count(k, r, n[0] == 'I', form);
	}
	if (!strcmp(n, "LOGTEST")) {
		c = kn_args(k, a, v, 2, form);
		if (k->failed || c != 2)
			return kn_fail(k, form, "LOGTEST of two integers", 0);
		r = kn_logop(k, '&', v[0], v[1], 0, form);
		if (k->failed)
			return r;
		return kv_bool(kop1(k, GRVK_OP_BNOT, kn_cmp(k, '=', r, kn_kint(k, 0, 0), form)));
	}
	if (!strcmp(n, "=") || !strcmp(n, "/=") || !strcmp(n, "<") || !strcmp(n, ">") || !strcmp(n, "<=") || !strcmp(n, ">=") ||
	    !strcmp(n, "EQ") || !strcmp(n, "EQL")) {
		uint32_t res = 0;
		c = kn_args(k, a, v, 16, form);
		if (k->failed)
			return kv_mk(KV_NIL);
		if (c < 2)
			return kn_fail(k, form, "a comparison of fewer than two values", 0);
		if ((n[0] == 'E') && (v[0].k != KV_INT || v[1].k != KV_INT)) {
			/* EQ, EQL of booleans (or of T and NIL) */
			if ((v[0].k == KV_BOOL || v[0].k == KV_NIL) && (v[1].k == KV_BOOL || v[1].k == KV_NIL))
				return kv_bool(kop1(k, GRVK_OP_BNOT, kop2(k, GRVK_OP_BXOR, kn_truth(k, v[0]), kn_truth(k, v[1]))));
			if (v[0].k != v[1].k && v[0].k != KV_F32 && v[1].k != KV_F32)
				return kv_mk(KV_NIL); /* an integer is never NIL or T */
			return kn_fail(k, form, "EQ of values of no kernel identity", 0);
		}
		{
			/* of constants: a constant, so that a test of them takes the live branch only (as the C) */
			int allk = 1, r1;
			for (i = 0; i < c; i++)
				allk &= v[i].k == KV_INT && v[i].kc;
			if (allk && c == 2) {
				int cmp = kn_i128_cmp(kn_k128(v[0]), kn_k128(v[1]));
				r1 = !strcmp(n, "=") || n[0] == 'E' ? cmp == 0 : !strcmp(n, "/=") ? cmp != 0 : !strcmp(n, "<") ? cmp < 0
				     : !strcmp(n, ">") ? cmp > 0 : !strcmp(n, "<=") ? cmp <= 0 : cmp >= 0;
				return kn_kbool(k, r1);
			}
		}
		for (i = 0; i + 1 < c; i++) {
			kval x = v[i], y = v[i + 1];
			uint32_t t;
			if (x.k == KV_F32 || y.k == KV_F32) {
				uint32_t fx = kn_fbits(k, x, form), fy = kn_fbits(k, y, form);
				t = !strcmp(n, "=") || n[0] == 'E' ? kop2(k, GRVK_OP_FEQ, fx, fy)
				    : !strcmp(n, "/=")	 ? kop2(k, GRVK_OP_FNE, fx, fy)
				    : !strcmp(n, "<")	 ? kop2(k, GRVK_OP_FLT, fx, fy)
				    : !strcmp(n, ">")	 ? kop2(k, GRVK_OP_FLT, fy, fx)
				    : !strcmp(n, "<=")	 ? kop2(k, GRVK_OP_FLE, fx, fy)
							 : kop2(k, GRVK_OP_FLE, fy, fx);
			} else if (!strcmp(n, "=") || n[0] == 'E')
				t = kn_cmp(k, '=', x, y, form);
			else if (!strcmp(n, "/="))
				t = kop1(k, GRVK_OP_BNOT, kn_cmp(k, '=', x, y, form));
			else if (!strcmp(n, "<"))
				t = kn_cmp(k, '<', x, y, form);
			else if (!strcmp(n, ">"))
				t = kn_cmp(k, '<', y, x, form);
			else if (!strcmp(n, "<="))
				t = kn_cmp(k, 'l', x, y, form);
			else
				t = kn_cmp(k, 'l', y, x, form);
			res = i ? kop2(k, GRVK_OP_BAND, res, t) : t;
			if (!strcmp(n, "/=") && c > 2)
				return kn_fail(k, form, "/= of more than two values", 0);
		}
		return kv_bool(res);
	}
	if (!strcmp(n, "ZEROP") || !strcmp(n, "PLUSP") || !strcmp(n, "MINUSP")) {
		r = kn_expr(k, car(a), 1, 0);
		if (k->failed)
			return r;
		if (r.k == KV_F32) {
			uint32_t z = kc32(k, 0), f = r.id;
			return kv_bool(n[0] == 'Z' ? kop2(k, GRVK_OP_FEQ, f, z) : n[0] == 'P' ? kop2(k, GRVK_OP_FLT, z, f) : kop2(k, GRVK_OP_FLT, f, z));
		}
		{
			kval z = kn_kint(k, 0, 0);
			return kv_bool(n[0] == 'Z' ? kn_cmp(k, '=', r, z, form) : n[0] == 'P' ? kn_cmp(k, '<', z, r, form) : kn_cmp(k, '<', r, z, form));
		}
	}
	if (!strcmp(n, "ODDP") || !strcmp(n, "EVENP")) {
		r = kn_expr(k, car(a), 1, 1);
		if (k->failed || r.k != KV_INT)
			return r.k == KV_INT ? r : kn_fail(k, form, "an integer expected", 0);
		return kv_bool(kop2(k, n[0] == 'O' ? GRVK_OP_NE : GRVK_OP_EQ, kop2(k, GRVK_OP_AND, kn_n32(k, r), kc32(k, 1)), kc32(k, 0)));
	}
	if (!strcmp(n, "MIN") || !strcmp(n, "MAX")) {
		c = kn_args(k, a, v, 16, form);
		if (k->failed || c < 1)
			return kn_fail(k, form, "MIN or MAX of no value", 0);
		r = v[0];
		for (i = 1; i < c && !k->failed; i++) {
			if (r.k == KV_F32 || v[i].k == KV_F32) {
				r = kn_f32(kop2(k, n[1] == 'I' ? GRVK_OP_FMIN : GRVK_OP_FMAX, kn_fbits(k, r, form), kn_fbits(k, v[i], form)));
				continue;
			}
			{
				kval j = kn_join(k, r, v[i], form);
				uint32_t lt = kn_cmp(k, '<', r, v[i], form);
				if (k->failed)
					return kv_mk(KV_NIL);
				r = n[1] == 'I' ? kn_select(k, lt, r, v[i], j) : kn_select(k, lt, v[i], r, j);
			}
		}
		return r;
	}
	if (!strcmp(n, "ABS")) {
		r = kn_expr(k, car(a), 1, 0);
		if (k->failed)
			return r;
		if (r.k == KV_F32)
			return kn_f32(kop2(k, GRVK_OP_AND, r.id, kc32(k, 0x7FFFFFFFu)));
		if (r.k != KV_INT || !r.exact)
			return kn_fail(k, form, "ABS of a value that is not an exact integer", 0);
		if (!r.sgn)
			return r;
		{
			uint32_t z = r.w64 ? kc64(k, 0) : kc32(k, 0);
			uint32_t neg = kop2(k, r.w64 ? GRVK_OP_SLT64 : GRVK_OP_SLT, r.id, z);
			if (r.bits >= (r.w64 ? 64 : 32) && !r.w64)
				r = kv_int(kn_n64(k, r), 1, 1, r.bits, 1), z = kc64(k, 0), neg = kop2(k, GRVK_OP_SLT64, r.id, z);
			return kv_int(kop3(k, r.w64 ? GRVK_OP_SELECT64 : GRVK_OP_SELECT, neg, kop2(k, r.w64 ? GRVK_OP_SUB64 : GRVK_OP_SUB, z, r.id), r.id),
				      r.w64, 0, r.bits, 1);
		}
	}
	if (!strcmp(n, "TRUNCATE") || !strcmp(n, "FLOOR") || !strcmp(n, "MOD") || !strcmp(n, "REM")) {
		c = kn_args(k, a, v, 2, form);
		if (k->failed)
			return kv_mk(KV_NIL);
		if (c == 1 && (n[0] == 'T' || n[0] == 'F') && v[0].k == KV_INT)
			return v[0];
		if (c != 2)
			return kn_fail(k, form, "a division of other than two values", 0);
		return kn_divide(k, form, n, v[0], v[1]);
	}
	if (!strcmp(n, "NOT") || !strcmp(n, "NULL")) {
		r = kn_expr(k, car(a), 1, 0);
		if (k->failed || r.k == KV_BOT)
			return r;
		if (r.k == KV_NIL)
			return kn_kbool(k, 1);
		if (r.k == KV_BOOL)
			return r.kc ? kn_kbool(k, !r.kv) : kv_bool(kop1(k, GRVK_OP_BNOT, r.id));
		return kv_mk(KV_NIL);
	}
	*done = 0;
	(void)want;
	return kv_mk(KV_NIL);
}

/* FORM's value: WANT it (else only its effects), MODW: its consumer takes it modulo 2^MODW (0: exactly) */
static kval kn_expr(kctx *k, L form, int want, int modw)
{
	L op, a, m;
	nview nv;
	if (k->failed)
		return kv_mk(KV_NIL);
	if (++k->budget > 4000000L)
		return kn_fail(k, form, "a body larger than the kernel lowering walks", 0);
	if (INTP(form))
		return kn_kiv(k, INT_IV(form), form);
	if (KIND(form) == K_FLT) {
		float f;
		uint32_t bits;
		if (FLT_DBL(form))
			return kn_fail(k, form, "a double-float", PLNK_FLAG_F64);
		f = (float)FLT_V(form);
		memcpy(&bits, &f, 4);
		return kn_f32(kc32(k, bits));
	}
	if (SYMBOLP(form))
		return kn_symbol(k, form, form);
	if (!CONSP(form))
		return kn_fail(k, form, "a string or another object of no kernel value", PLNK_FLAG_STRUCT);
	if ((m = memo_get(form, MEMO_LOWERED_AS)) != ABSENT)
		return kn_expr(k, m, want, modw); /* the C lowered a rewrite of it: its calls' sites and types are those */
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return kn_fail(k, form, "a call of a LAMBDA form", 0);
	nv = SYM_NV(op);
	if (op == S_QUOTE) {
		L q = car(a);
		if (INTP(q))
			return kn_kiv(k, INT_IV(q), form);
		if (q == NIL)
			return kv_mk(KV_NIL);
		if (q == T)
			return kn_kbool(k, 1);
		return kn_fail(k, form, "a quoted object of no kernel value", 0);
	}
	if (op == S_DECLARE)
		return kv_mk(KV_NIL);
	if (op == S_FUNCTION)
		return kn_fail(k, form, "a function as a value", 0);
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(IF)))
			return kn_if(k, form, want, modw);
		if (NV_EQ(nv, NV(PROGN)))
			return kn_progn(k, a, want, modw);
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star)))
			return kn_let(k, form, NV_EQ(nv, NV(LET_star)), want, modw);
		if (NV_EQ(nv, NV(SETQ)))
			return kn_setq(k, form);
		if (NV_EQ(nv, NV(BLOCK)))
			return kn_block(k, form, want, modw);
		if (NV_EQ(nv, NV(RETURN_FROM)))
			return kn_return_from(k, form);
		if (NV_EQ(nv, NV(TAGBODY)))
			return kn_tagbody(k, form);
		if (NV_EQ(nv, NV(GO))) {
			int e = kn_exit_find(k, car(a), 1);
			if (e < 0)
				return kn_fail(k, form, "a GO the kernel lowering does not take (not to a loop's end)", 0);
			k->vars[k->exits[e].flag].v = kv_bool(kcb(k, 1));
			return kv_mk(KV_BOT);
		}
		if (NV_EQ(nv, NV(LOCALLY)))
			return kn_progn(k, parse_body(a, NULL, NULL), want, modw);
		if (NV_EQ(nv, NV(EVAL_WHEN)))
			return kn_progn(k, CDR(a), want, modw);
		if (NV_EQ(nv, NV(THE))) {
			lt *t = lt_parse(car(a), form);
			if (t && t->k == LT_INT && t->bits <= 64) {
				int w = t->bits;
				kval v = kn_expr(k, car(CDR(a)), want, w);
				if (k->failed || v.k != KV_INT)
					return v;
				return kn_mask(k, v, t->sgn, t->bits); /* trusted, as the C's cast */
			}
			return kn_expr(k, car(CDR(a)), want, modw);
		}
		if (NV_EQ(nv, NV(MACROLET))) {
			L fenv = k->fenv;
			kval v;
			k->fenv = fenv_add_macrolet(car(a), fenv);
			v = kn_progn(k, parse_body(CDR(a), NULL, NULL), want, modw);
			k->fenv = fenv;
			return v;
		}
		return kn_fail(k, form, "a special form the kernel lowering does not take (FLET, LABELS, MULTIPLE-VALUE-...)", 0);
	}
	if (SYM_FLAGS(op) & SF_MACRO) {
		if (NV_EQ(nv, NV(DOTIMES)) && SYM_HOME(op) == pkg_cl && CONSP(a) && CONSP(CAR(a)))
			return kn_dotimes(k, form, want, modw);
		if (SYM_HOME(op) && NV_EQ(SYM_HOME(op)->nv, NV(CORE))) {
			if (core_sym(op, NV(FADD)) || core_sym(op, NV(FSUB)) || core_sym(op, NV(FMUL)) || core_sym(op, NV(FDIV))) {
				/* (fadd 32 :rne x y) or (fadd x y) */
				L x0 = car(a), x1 = car(CDR(a)), x2 = car(CDR(CDR(a))), x3 = car(cdr(CDR(CDR(a))));
				kval fa = kn_expr(k, x2 != NIL ? x2 : x0, 1, 0), fb = kn_expr(k, x2 != NIL ? x3 : x1, 1, 0);
				uint32_t fop = core_sym(op, NV(FADD)) ? GRVK_OP_FADD : core_sym(op, NV(FSUB)) ? GRVK_OP_FSUB
							   : core_sym(op, NV(FMUL)) ? GRVK_OP_FMUL : GRVK_OP_FDIV;
				return kn_f32(kop2(k, fop, kn_n32(k, fa), kn_n32(k, fb)));
			}
			if (core_sym(op, NV(FSQRT))) {
				L fa = CDR(a) != NIL && CDR(CDR(a)) != NIL ? car(CDR(CDR(a))) : car(a);
				return kn_f32(kop1(k, GRVK_OP_FSQRT, kn_n32(k, kn_expr(k, fa, 1, 0))));
			}
			if (core_sym(op, NV(FEQ)) || core_sym(op, NV(FLT)) || core_sym(op, NV(FLE))) {
				kval fa = kn_expr(k, car(a), 1, 0), fb = kn_expr(k, car(CDR(a)), 1, 0);
				return kv_bool(kop2(k, core_sym(op, NV(FEQ)) ? GRVK_OP_FEQ : core_sym(op, NV(FLT)) ? GRVK_OP_FLT : GRVK_OP_FLE,
						    kn_n32(k, fa), kn_n32(k, fb)));
			}
		}
		m = mexpand1(form, k->fenv);
		if (m != form)
			return kn_expr(k, m, want, modw);
	}
	if (host_entry(op) != ABSENT)
		return kn_fail(k, form, "a call of a host function", 0);
	if (core_sym(op, NV(PAR_WORKER)) || sym_is(op, NV(MAKE_ARRAY)))
		return kn_fail(k, form, "(par-worker) or a MAKE-ARRAY", 0);
	if (NV_EQ(nv, NV(AREF)) || NV_EQ(nv, NV(SVREF)) || NV_EQ(nv, NV(ROW_MAJOR_AREF)) || !strcmp(SYM_NAME(op), "%AREF")) {
		if (CONSP(CDR(CDR(a))))
			return kn_fail(k, form, "an element of more than one subscript", PLNK_FLAG_INDIRECT);
		return kn_elem(k, car(a), car(CDR(a)), 0, NIL, NULL, form);
	}
	if (!strcmp(SYM_NAME(op), "%SET-AREF") || NV_EQ(nv, NV(pct_SET_SVREF)))
		return kn_elem(k, car(a), car(CDR(a)), 1, car(CDR(CDR(a))), NULL, form);
	if (NV_EQ(nv, NV(FUNCALL))) {
		L f = car(a), name = ABSENT;
		if (CONSP(f) && (CAR(f) == S_FUNCTION || CAR(f) == S_QUOTE))
			name = fn_name_sym(car(CDR(f)));
		if (name != ABSENT && (NV_EQ(SYM_NV(name), NV(setf_AREF)) || NV_EQ(SYM_NV(name), NV(setf_SVREF)))) {
			/* (funcall #'(setf aref) new array index), each evaluated in that order */
			kval nv0 = kn_expr(k, car(CDR(a)), 1, 0);
			if (k->failed || nv0.k == KV_BOT)
				return nv0;
			if (CONSP(cdr(CDR(CDR(CDR(a))))))
				return kn_fail(k, form, "an element of more than one subscript", PLNK_FLAG_INDIRECT);
			return kn_elem(k, car(CDR(CDR(a))), car(CDR(CDR(CDR(a)))), 1, NIL, &nv0, form);
		}
		if (name == ABSENT || !SYMBOLP(name) || !(SYM_FLAGS(name) & SF_FBOUND) || KIND(SYM_FN(name)) != K_FN ||
		    SYM_HOME(name) == pkg_cl)
			return kn_fail(k, form, "a FUNCALL of a function not known when lowered", 0);
		return kn_call(k, name, CDR(a), form, want, modw);
	}
	if (NV_EQ(nv, NV(pct_STRUCT_REF)))
		return kn_struct_ref(k, form);
	if (NV_EQ(nv, NV(pct_STRUCT_SET)))
		return kn_fail(k, form, "writes a slot of a global's struct", PLNK_FLAG_GLOBAL);
	if (core_sym(op, NV(WRAP))) {
		iv w;
		if (!kn_constp(k, car(a), &w, 0) || !iv_fits_i64(w) || iv_to_i64(w) < 1 || iv_to_i64(w) > 64)
			return kn_fail(k, form, "a WRAP of a width other than 1 to 64", 0);
		{
			kval v = kn_expr(k, car(CDR(a)), 1, (int)iv_to_i64(w));
			return k->failed || v.k != KV_INT ? v : kn_mask(k, v, 0, (int)iv_to_i64(w));
		}
	}
	{
		int done;
		kval v = kn_builtin(k, form, op, want, modw, &done);
		if (done)
			return v;
	}
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN && SYM_HOME(op) != pkg_cl)
		return kn_call(k, op, a, form, want, modw);
	return kn_fail(k, form, fmt("%s, which the kernel lowering does not take", SYM_NAME(op)), 0);
}

/* ---- the kernel ------------------------------------------------------------------------------------------------- */

static void kn_init(kctx *k, fctx *c, gpu_loop_info *gi, int pass)
{
	memset(k, 0, sizeof *k);
	k->eng = "KERNPLAN";
	k->c = c;
	k->gi = gi;
	k->pass = pass;
	k->spid = c->sp ? c->sp->id : 0;
	k->fenv = c->fenv;
}

/* BODY, the iteration of LVAR (of type IT) of the loop, as kernplan's graph: invocation GID runs iteration GID
 * when it is below the count (parameter word 0); the first of each work group counts the group in the counter
 * word (word 0 of the storage), and an iteration that traps sets the counter's bit 31 */
static int kn_walk(kctx *k, L lvar, lt *it, L body)
{
	uint32_t is_l0, gid, inb;
	int i;
	(void)kg(k, "KERN-RESET", 0, 0, 0, 0);
	if (k->pass == 2) {
		/* the parameters first, in region 0: past 16 words they are loads */
		for (i = 0; i < k->gi->nscalars; i++)
			(void)kn_scalar_val(k, i);
		for (i = 0; i < k->gi->nbufs; i++)
			(void)kn_buf_off(k, i);
	}
	is_l0 = kop2(k, GRVK_OP_EQ, kg(k, "KERN-LID", 0, 0, 0, 0), kc32(k, 0));
	(void)kg(k, "KERN-GAMMA-OPEN", 0, 0, 0, 0);
	(void)kg(k, "KERN-ATOMIC", 0, 0, kc32(k, 0), kc32(k, 1));
	(void)kg(k, "KERN-GAMMA-SPLIT", 0, 0, 0, 0);
	(void)kg(k, "KERN-GAMMA-CLOSE", is_l0, 0, 0, 0);
	gid = kop2(k, GRVK_OP_ADD, kop2(k, GRVK_OP_MUL, kg(k, "KERN-GID", 0, 0, 0, 0), kg(k, "KERN-PARAM", 1, 0, 0, 0)),
		   kg(k, "KERN-LID", 0, 0, 0, 0));
	k->gid_id = gid;
	inb = kop2(k, GRVK_OP_ULT, gid, kg(k, "KERN-PARAM", 0, 0, 0, 0));
	(void)kg(k, "KERN-GAMMA-OPEN", 0, 0, 0, 0);
	k->trap = kn_pseudo(k, kv_bool(kcb(k, 0)), lvar);
	/* the iteration's index, below the count (of IT's bits) */
	if (kn_bind(k, lvar, kv_int(gid, 0, 0, it->k == LT_INT && it->bits < 32 ? it->bits : 32, 1), it, 1, 0, lvar) < 0)
		return 0;
	(void)kn_progn(k, body, 0, 0);
	if (k->failed)
		return 0;
	(void)kg(k, "KERN-GAMMA-OPEN", 0, 0, 0, 0);
	(void)kg(k, "KERN-ATOMIC", GRVK_ATOMIC_OR, 0, kc32(k, 0), kc32(k, KN_TRAP_BIT));
	(void)kg(k, "KERN-GAMMA-SPLIT", 0, 0, 0, 0);
	(void)kg(k, "KERN-GAMMA-CLOSE", k->vars[k->trap].v.id, 0, 0, 0);
	(void)kg(k, "KERN-GAMMA-SPLIT", 0, 0, 0, 0);
	(void)kg(k, "KERN-GAMMA-CLOSE", inb, 0, 0, 0);
	return !k->failed;
}

/* k->eng compiles the graph for target LOCAL_TID: its blob's u32 words, or 0 (when REQUIRED, records the failure) */
static uint32_t kn_compile_target(kctx *k, L form, uint32_t local_tid, int required)
{
	/* Under --multi-target (without --gpu-plan/--gpu-cal), keep the SPIR-V workgroup SpecId 0 default
	 * machine-independent (64); runtime gpudisp overrides SpecId 0 to the runtime device's probed wg_size. */
	uint32_t wg = (ctil_opt.multi_target && !ctil_opt.gpu_plan) ? 64u : gpu_cal_wg_size;
	uint32_t w = kg(k, "KERN-COMPILE-TARGET", local_tid, 1, wg, 0);
	if (!w || kg(k, "KERN-WHY", 0, 0, 0, 0)) {
		if (required)
			kn_fail(k, form, fmt("%s refused the graph (why %u, kind %u)",
					     k->eng ? k->eng : "KERNPLAN",
					     kg(k, "KERN-WHY", 0, 0, 0, 0),
					     kg(k, "KERN-WHY-KIND", 0, 0, 0, 0)), 0);
		return 0;
	}
	return w;
}

/* the facts of the GPU of the independent loop FORM of LVAR (type IT) and BODY, into GI: its buffers and
 * parameters, PLNK_FLAG_KERNEL when kernplan compiles the required target (with PLNK_FLAG_INT64 when it needs
 * 64-bit integers), else PLNK_FLAG_NO_KERNEL and why. Nothing when neither calibrated nor --multi-target. */
static void kn_inspect(fctx *c, L form, L lvar, lt *it, L body, gpu_loop_info *gi)
{
	kern_target_ref trefs[GPU_MAX_TARGETS];
	kctx *k;
	int i, local = 0, written = 0;
	uint32_t nt, t, req_t = 0, wcnt = 0;
	memset(gi, 0, sizeof *gi);
	if (!plan_gpu_ok() && !ctil_opt.multi_target)
		return;
	nt = kern_collect_targets(trefs, GPU_MAX_TARGETS);
	if (nt == 0) {
		gi->flags |= PLNK_FLAG_NO_KERNEL;
		gi->why = "this ctil has no kernplan (the third stage's has)";
		gi->why_form = form;
		return;
	}
	for (t = 0; t < nt; t++) {
		kern_target_name_on(trefs[t].eng, trefs[t].local_tid, gi->target_name[t], sizeof gi->target_name[t]);
		if (kern_q_on(trefs[t].eng, "KERN-TARGET-REQUIRED", trefs[t].local_tid, 0))
			req_t = t;
	}
	gi->ntargets = (int)nt;
	k = kn_alloc(sizeof *k);
	kn_init(k, c, gi, 1);
	k->eng = trefs[req_t].eng;
	if (kn_walk(k, lvar, it, body))
		wcnt = kn_compile_target(k, form, trefs[req_t].local_tid, 1);
	for (i = 0; i < gi->nbufs; i++) {
		local |= gi->bufs[i].kind == KB_LOCAL;
		written |= gi->bufs[i].write;
	}
	if (!k->failed && local && written && gi->nbufs > 1)
		kn_fail(k, form, "an array around the loop may share another's elements", PLNK_FLAG_INDIRECT);
	if (k->failed) {
		gi->flags |= PLNK_FLAG_NO_KERNEL | k->why_flag;
		gi->why = k->why;
		gi->why_form = k->why_form;
	} else {
		gi->flags |= PLNK_FLAG_KERNEL;
		if (kg(k, "KERN-INT64-P", 0, 0, 0, 0))
			gi->flags |= PLNK_FLAG_INT64;
	}
	{
		uint32_t req_mp = kern_q_on(trefs[req_t].eng, "KERN-TARGET-MAX-PARAMS", trefs[req_t].local_tid, 0);
		gi->spill = 2 + gi->scalar_words + gi->nbufs > (int)req_mp;
	}
	/* Per-target keys & eligibility for calibration (--gpu-cal) and runtime passplan (--multi-target):
	 * each target across all registered kernel engines is compiled uniformly with its declared max push
	 * parameter budget. */
	if (!k->failed && wcnt && (gpu_cal_nkernels > 0 || gpu_cal_nslots > 0 || ctil_opt.multi_target)) {
		int saved_spill = gi->spill;
		for (t = 0; t < nt; t++) {
			uint32_t mp = kern_q_on(trefs[t].eng, "KERN-TARGET-MAX-PARAMS", trefs[t].local_tid, 0);
			int req = kern_q_on(trefs[t].eng, "KERN-TARGET-REQUIRED", trefs[t].local_tid, 0) != 0;
			kctx *kt;
			uint32_t tw;
			if (!req && gpu_cal_nslots == 0 && !ctil_opt.multi_target)
				continue;
			kt = kn_alloc(sizeof *kt);
			gi->spill = (2 + gi->scalar_words + gi->nbufs > (int)mp);
			kn_init(kt, c, gi, 2);
			kt->eng = trefs[t].eng;
			if (kn_walk(kt, lvar, it, body) && (tw = kn_compile_target(kt, form, trefs[t].local_tid, 0)) != 0) {
				uint32_t *w = kn_alloc((size_t)tw * sizeof *w), j;
				for (j = 0; j < tw; j++)
					w[j] = kg(kt, "KERN-WORD", j, 0, 0, 0);
				gi->target_ok[t] = 1;
				gi->target_key[t] = ctil_gpu_kernel_key(w, tw);
				if (req)
					gi->key = gi->target_key[t];
				free(w);
			}
			free(kt);
		}
		gi->spill = saved_spill;
	}
	free(k);
}

/* the GPU plan (or machine-independent multi-target runtime passplan) of the independent loop FORM:
 * emits the compiled target blobs from all registered kernel engines' declarative target tables, its buffers'
 * and parameters' descriptors, and either CTIL_GPU_FOR_KERNEL (when multi_target == 0) or CTIL_PASSPLAN_PICK. */
static void kn_emit_core(fctx *c, L form, L lvar, L body, L capt, lt *it, const char *nv, gpu_loop_info *gi,
			 const pfacts *pf, uint64_t gpu_launch, uint64_t gpu_per, uint64_t gpu_lat, uint64_t cpu_per,
			 int multi_target, const char *serial_c, int base_ind, int small_plan,
			 uint64_t cpu_small_mc, uint64_t cpu_wrk_start_mc, uint64_t cpu_wrk_per_mc, uint32_t wrk_avail)
{
	kern_target_ref trefs[GPU_MAX_TARGETS];
	char *fname, *ctx, *sname;
	uint32_t nt, t, i;
	int needs_int64 = 0, nblobs = 0, saved_spill = gi->spill;
	struct {
		char backend[24];
		uint32_t tid;
		uint32_t nwords;
		uint32_t max_params;
	} blobs[GPU_MAX_TARGETS];
	indep_outline(c, form, lvar, body, capt, it, &fname, &ctx, &sname);
	nt = kern_collect_targets(trefs, GPU_MAX_TARGETS);
	for (t = 0; t < nt; t++) {
		char bname[24];
		uint32_t mp = kern_q_on(trefs[t].eng, "KERN-TARGET-MAX-PARAMS", trefs[t].local_tid, 0);
		int req = kern_q_on(trefs[t].eng, "KERN-TARGET-REQUIRED", trefs[t].local_tid, 0) != 0;
		kctx *kt = kn_alloc(sizeof *kt);
		uint32_t tw = 0;
		kern_target_name_on(trefs[t].eng, trefs[t].local_tid, bname, sizeof bname);
		gi->spill = (2 + gi->scalar_words + gi->nbufs > (int)mp);
		kn_init(kt, c, gi, 2);
		kt->eng = trefs[t].eng;
		if (!kn_walk(kt, lvar, it, body) || !(tw = kn_compile_target(kt, form, trefs[t].local_tid, req))) {
			if (req)
				ctil_error(kt->why_form != ABSENT ? kt->why_form : form,
					   "the GPU kernel of a loop plancore planned on the GPU (%s): %s", bname,
					   kt->why ? kt->why : "refused");
			free(kt);
			continue;
		}
		if (req)
			needs_int64 = (int)kg(kt, "KERN-INT64-P", 0, 0, 0, 0);
		if (par_out) {
			sb_printf(par_out, "static const uint32_t %s_t%u[] = {", fname, t);
			for (i = 0; i < tw; i++) {
				if ((i % 8u) == 0)
					sb_add(par_out, "\n\t");
				sb_printf(par_out, "0x%08xu%s", kg(kt, "KERN-WORD", i, 0, 0, 0),
					  i + 1u < tw ? ", " : "");
			}
			sb_add(par_out, "};\n");
		}
		snprintf(blobs[nblobs].backend, sizeof blobs[nblobs].backend, "%s", bname);
		blobs[nblobs].tid = t;
		blobs[nblobs].nwords = tw;
		blobs[nblobs].max_params = mp;
		nblobs++;
		free(kt);
	}
	gi->spill = saved_spill;
	if (par_out) {
		if (gi->nscalars > 0) {
			sb_printf(par_out, "static const struct ctil_gpu_scalar_desc %s_sc[] = {\n", fname);
			for (i = 0; i < (uint32_t)gi->nscalars; i++) {
				const gpu_scalar_info *sc = &gi->scalars[i];
				if (sc->kind == KS_CAPT)
					sb_printf(par_out, "\t{ (uint32_t)offsetof(struct %s, %s), %uu, %uu, %uu, %uu, NULL }%s\n", sname,
						  sc->c_field, sc->size_bytes, sc->signed_val, sc->is_bool, sc->is_float,
						  i + 1u < (uint32_t)gi->nscalars ? "," : "");
				else
					sb_printf(par_out, "\t{ 0u, %uu, %uu, %uu, %uu, (const void *)(%s) }%s\n", sc->size_bytes,
						  sc->signed_val, sc->is_bool, sc->is_float, sc->c_addr,
						  i + 1u < (uint32_t)gi->nscalars ? "," : "");
			}
			sb_add(par_out, "};\n");
		}
		sb_printf(par_out, "static const struct ctil_gpu_kernel_blob %s_blobs[] = {\n", fname);
		for (i = 0; i < (uint32_t)nblobs; i++)
			sb_printf(par_out, "\t{ \"%s\", %s_t%u, %uu * (uint32_t)sizeof(uint32_t), %du, 1u, %uu }%s\n",
				  blobs[i].backend, fname, blobs[i].tid, blobs[i].nwords, needs_int64,
				  blobs[i].max_params, i + 1u < (uint32_t)nblobs ? "," : "");
		sb_add(par_out, "};\n\n");
	}
	emit(c, "{");
	c->ind++;
	if (gi->nbufs > 0) {
		emit(c, "struct ctil_gpu_buf_desc ctil_bufs_[%d] = {", gi->nbufs);
		c->ind++;
		for (i = 0; i < (uint32_t)gi->nbufs; i++) {
			const gpu_buf_info *b = &gi->bufs[i];
			uint8_t flags = (uint8_t)((b->read ? CTIL_GPU_BUF_READ : 0u) | (b->write ? CTIL_GPU_BUF_WRITE : 0u) |
						  (b->slice_n && (b->read || b->write) ? CTIL_GPU_BUF_SLICE_N : 0u));
			const char *ep_expr = "NULL";
			if (gpu_epoch_enabled() && !b->write && !b->slice_n &&
			    (b->kind == KB_GLOBAL || b->kind == KB_SLOT)) {
				const char *ep = gpu_epoch_for(b->sym, b->kind == KB_SLOT ? b->slot : -1, form);
				if (ep)
					ep_expr = fmt("&%s", ep);
			}
			emit(c, "{ (void *)(%s), UINT32_C(%ld), %uu, %uu, %uu, %uu, %s }%s", b->c_expr, b->arr_t->n, b->elem_bytes,
			     b->signed_elem, flags, b->is_float, ep_expr, i + 1u < (uint32_t)gi->nbufs ? "," : "");
		}
		c->ind--;
		emit(c, "};");
	}
	emit(c, "struct ctil_gpu_kernel_desc ctil_kd_ = { %s, %du, %s, %du, %s, 1u, %du, 1u, %s_blobs, %du, %s };",
	     gi->nbufs > 0 ? "ctil_bufs_" : "NULL", gi->nbufs, gi->nscalars > 0 ? fmt("%s_sc", fname) : "NULL", gi->nscalars,
	     u_dec_lit(pf_sum_ops(pf)), needs_int64, fname, nblobs, u_lit(multi_target ? 0 : gpu_lat));
	if (multi_target) {
		emit(c, "switch (CTIL_PASSPLAN_PICK(%s, &ctil_kd_, %s, %s, %s, %uu)) {",
		     nv, u_dec_lit(cpu_small_mc), u_dec_lit(cpu_wrk_start_mc), u_dec_lit(cpu_wrk_per_mc), wrk_avail);
		emit(c, "case 0: {");
		c->ind++;
		if (small_plan == PLAN_LANES)
			emit(c, "CTIL_LANES");
		sb_add_depth(c->out, serial_c ? serial_c : "", c->ind - base_ind);
		c->ind--;
		emit(c, "} break;");
		emit(c, "case 1:");
		c->ind++;
		emit(c, "CTIL_PAR_FOR(%s, &%s, %s);", fname, ctx, nv);
		emit(c, "break;");
		c->ind--;
		emit(c, "default:");
		c->ind++;
		emit(c, "CTIL_GPU_FOR_KERNEL(%s, &%s, %s, &ctil_kd_, 0u, 0u, UINT64_MAX);",
		     fname, ctx, nv);
		emit(c, "break;");
		c->ind--;
		emit(c, "}");
	} else {
		emit(c, "CTIL_GPU_FOR_KERNEL(%s, &%s, %s, &ctil_kd_, %s, %s, %s);",
		     fname, ctx, nv, u_lit(gpu_launch), u_lit(gpu_per), u_lit(cpu_per));
	}
	c->ind--;
	emit(c, "}");
}

static void kn_emit(fctx *c, L form, L lvar, L body, L capt, lt *it, const char *nv, gpu_loop_info *gi, const pfacts *pf,
		    uint64_t gpu_launch, uint64_t gpu_per, uint64_t gpu_lat, uint64_t cpu_per)
{
	kn_emit_core(c, form, lvar, body, capt, it, nv, gi, pf, gpu_launch, gpu_per, gpu_lat, cpu_per,
		     0, NULL, 0, PLAN_SERIAL, 0, 0, 0, 0);
}
