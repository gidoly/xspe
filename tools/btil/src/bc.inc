/* Compact bytecode compiler and direct stack VM for btil K_FN closures.
 * Included by eval.c so it shares evaluator state (special stack, frames,
 * multiple values, profiler, GC roots) directly with zero ABI overhead.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */

#define BC_MAX_PROTOS 32768u
#define BC_UNCOMPILABLE 0xFFFFFFFFu
#define BC_STK_SIZE 131072u
#define BC_MAX_FRAMES 16384u
#define BC_MAX_LOCALS 256
#define BC_MAX_BLOCKS 64
#define BC_MAX_TAGS 256
#define BC_MAX_CAPS 64
#define BC_MAX_MV_SAVE 256
#define BC_BODY_CACHE_SZ 16384u
#define BC_MAX_SP_DEPTH 64

enum bc_op {
	OP_NOP = 0,
	OP_CONST,
	OP_NIL,
	OP_T,
	OP_POP,
	OP_DUP,
	OP_GET_LOCAL,
	OP_SET_LOCAL,
	OP_SET_LOCAL_POP,
	OP_BOX_LOCAL,
	OP_GET_BOX,
	OP_SET_BOX,
	OP_GET_UPVAL,
	OP_SET_UPVAL,
	OP_GET_GLOBAL,
	OP_SET_GLOBAL,
	OP_GET_FN,
	OP_SAVE_SP,
	OP_BIND_SPECIAL,
	OP_UNBIND_SP,
	OP_JMP,
	OP_JMP_NIL,
	OP_JMP_NOT_NIL,
	OP_RESET_SP,
	OP_RESET_SP_KEEP,
	OP_RETURN,
	OP_SUB_END,
	OP_CLR_MV,
	OP_MV_UNPACK,
	OP_MV_LIST,
	OP_MV_SAVE,
	OP_MV_RESTORE,
	OP_VALUES_N,
	OP_CALL_SYM,
	OP_TAIL_CALL_SYM,
	OP_CALL_LOCAL,
	OP_CALL_BOX,
	OP_CALL_UPVAL,
	OP_FUNCALL,
	OP_MAKE_CLOSURE,
	/* fused local / branch superinstructions */
	OP_LOCAL_CAR,
	OP_LOCAL_CDR,
	OP_BOX_CAR,
	OP_BOX_CDR,
	OP_JMP_LOCAL_NIL,
	OP_JMP_LOCAL_NOT_NIL,
	OP_JMP_BOX_NIL,
	OP_JMP_BOX_NOT_NIL,
	OP_JMP_EQ_NIL,
	OP_JMP_CONSP_NIL,
	/* inline builtin primitives */
	OP_CAR,
	OP_CDR,
	OP_CAAR,
	OP_CADR,
	OP_CDAR,
	OP_CDDR,
	OP_CADDR,
	OP_CDDDR,
	OP_CADDDR,
	OP_ENDP,
	OP_NULL,
	OP_CONSP,
	OP_SYMBOLP,
	OP_INTEGERP,
	OP_ATOM,
	OP_LISTP,
	OP_1P,
	OP_1M,
	OP_ZEROP,
	OP_CONS,
	OP_EQ,
	OP_EQL,
	OP_EQUAL,
	OP_ADD2,
	OP_SUB2,
	OP_MUL2,
	OP_MIN2,
	OP_MAX2,
	OP_NUMEQ2,
	OP_LT2,
	OP_LE2,
	OP_GT2,
	OP_GE2,
	OP_LOGAND2,
	OP_LOGIOR2,
	OP_LOGXOR2,
	OP_LOGNOT,
	OP_LOGBITP,
	OP_ASH2,
	OP_LDB2,
	OP_LDB3,
	OP_DPB4,
	OP_SVREF,
	OP_SET_SVREF,
	OP_AREF,
	OP_SET_AREF,
	OP_STRUCT_REF,
	OP_STRUCT_SET,
	OP_STRUCT_TYPEP,
	OP_STRING_EQ,
	OP_GETHASH2,
	OP_GETHASH3,
	OP_GETHASH2_1,
	OP_GETHASH3_1,
	OP_PUTHASH,
	OP_SETF_GETHASH,
	OP_SETF_CAR,
	OP_SETF_CDR,
	OP_SETF_SVREF,
	OP_MAKE_HASH,
	OP_MAKE_HASH_TEST,
	OP_NTH,
	OP_LENGTH,
	OP_REVERSE,
	OP_NREVERSE,
	OP_MEMBER2,
	OP_ASSOC2,
	OP_GETF2,
	OP_GETF3,
	OP_LIST_N,
	OP_APPEND2,
	/* dynamic / checked forms */
	OP_CHECK_THE,
	OP_CATCH,
	OP_THROW,
	OP_UNWIND_PROTECT,
	OP_LTV,
	OP_ERR_IF,
	OP_ERR_CONST
};

typedef struct {
	uint8_t op;
	uint8_t a;
	uint16_t b;
	uint32_t c;
} bc_ins;

enum {
	BCP_REQ = 0,
	BCP_OPT = 1,
	BCP_REST = 2,
	BCP_KEY = 3,
	BCP_AUX = 4
};

typedef struct {
	L var;
	L kw;
	L svar;
	L init_const;
	uint32_t init_pc;
	uint16_t slot;
	uint16_t svar_slot;
	uint8_t kind;
	uint8_t boxed;
	uint8_t svar_boxed;
	uint8_t is_special;
	uint8_t svar_special;
	uint8_t has_init_code;
} bc_param;

typedef struct {
	L var;
	L type;
	uint16_t slot;
	uint8_t is_special;
	uint8_t boxed;
} bc_tcheck;

typedef struct {
	L name;
	L params;
	L body;
	L pkg;
	L macro_fenv;
	uint32_t sub_proto_id;
	uint16_t ncaps;
	uint16_t cap_slots[BC_MAX_CAPS];
	uint8_t cap_is_fn[BC_MAX_CAPS];
} bc_closure_desc;

typedef struct {
	uint32_t epoch;
	uint32_t gc_gen;
	uint8_t in_use;
	uint8_t fast_entry;
	uint8_t upval_from_alist;
	uint8_t has_rest;
	uint8_t has_key;
	uint8_t allow_other;
	uint8_t has_special_param;
	uint8_t rest_boxed;
	uint8_t rest_special;
	uint16_t nreq;
	uint16_t nopt;
	uint16_t nkey;
	uint16_t nparams;
	uint16_t nupvals;
	uint16_t upval_base;
	uint16_t nframeslots;
	uint16_t rest_slot;
	uint16_t ntchecks;
	uint16_t nclosures;
	L rest_var;
	uint32_t body_pc;
	uint32_t ncode;
	uint32_t ngc_refs;
	bc_ins *code;
	L *forms;
	L *upval_syms;
	uint8_t *upval_is_fn;
	bc_param *params;
	bc_tcheck *tchecks;
	bc_closure_desc *closures;
	L *gc_refs;
} bc_proto;

typedef struct {
	uint32_t proto_id;
	uint32_t pc;
	uint32_t fp;
	size_t sp_mark;
	L fn;
	L save_pkg;
	L save_cur_form;
	int save_pn;
} bc_frame;

/* ---- VM global state ---------------------------------------------------- */

static bc_proto bc_protos[BC_MAX_PROTOS];
static uint32_t bc_nprotos = 1; /* 0 = uncompiled */
static uint32_t bc_free_ids[BC_MAX_PROTOS];
static uint32_t bc_nfree;
static uint32_t bc_gc_gen = 1;
static uint32_t bc_cache_gen = 1;

static L vm_stk[BC_STK_SIZE];
static uint32_t vm_vsp;
static bc_frame vm_frames[BC_MAX_FRAMES];
static uint32_t vm_csp;

static int vm_mv_saved_set[BC_MAX_MV_SAVE];
static L vm_mv_saved_list[BC_MAX_MV_SAVE];
static uint32_t vm_mv_sp;

/* body -> proto_id cache for closures with no captured env/fenv, invalidated in O(1) via bc_cache_gen */
static struct {
	L body;
	L params;
	L pkg;
	uint32_t proto_id;
	uint32_t gen;
} bc_body_cache[BC_BODY_CACHE_SZ];

/* Cached builtin & prelude symbols for inline opcodes */
static L B_CAR, B_CDR, B_CONS, B_NULL, B_NOT, B_CONSP, B_SYMBOLP, B_INTEGERP, B_ATOM, B_LISTP;
static L B_EQ, B_EQL, B_EQUAL, B_ADD, B_SUB, B_MUL, B_MIN, B_MAX, B_1P, B_1M;
static L B_NUMEQ, B_LT, B_LE, B_GT, B_GE, B_ZEROP;
static L B_LOGAND, B_LOGIOR, B_LOGXOR, B_LOGNOT, B_LOGBITP, B_ASH, B_LDB, B_DPB, B_BYTE;
static L B_SVREF, B_SET_SVREF, B_AREF, B_SET_AREF;
static L B_STRUCT_REF, B_STRUCT_SET, B_STRUCT_TYPEP, B_STRING_EQ;
static L B_GETHASH, B_PUTHASH, B_SETF_GETHASH, B_SETF_CAR, B_SETF_CDR, B_SETF_SVREF, B_MAKE_HASH, B_KW_TEST;
static L B_NTH, B_LENGTH, B_REVERSE, B_NREVERSE;
static L B_FIRST, B_REST, B_SECOND, B_THIRD, B_FOURTH;
static L B_CAAR, B_CADR, B_CDAR, B_CDDR, B_CADDR, B_CDDDR, B_ENDP;
static L B_MEMBER, B_ASSOC, B_GETF;
static L B_LIST, B_VALUES, B_FUNCALL;

/* ---- Compiler state ----------------------------------------------------- */

typedef struct {
	L sym;
	uint16_t slot;
	uint8_t boxed;
	uint8_t is_fn;
	uint8_t is_upval;
	uint32_t bind_pc; /* pc of OP_SET_LOCAL_POP, or UINT32_MAX if param/upval/boxed */
	int param_idx;
} bc_local;

typedef struct {
	L name;
	uint16_t target_eval_sp;
	int sp_depth;
	int catch_depth;
	uint32_t *patches;
	uint32_t npatches, patch_cap;
} bc_block;

typedef struct {
	L tag;
	uint32_t pc; /* UINT32_MAX if not yet placed */
	uint16_t target_eval_sp;
	int sp_depth;
	int catch_depth;
	int tagbody_id;
	uint32_t *patches;
	uint32_t npatches, patch_cap;
} bc_tag;

typedef struct bc_comp {
	struct bc_comp *parent;
	L body;
	L params;
	L fenv;
	L pkg;
	int failed;
	int catch_depth;
	int special_depth;
	uint16_t sp_slots[BC_MAX_SP_DEPTH]; /* sp_slots[d] = slot saved when special_depth transitioned from d to d+1 */
	int next_tagbody_id;

	bc_ins *code;
	L *forms;
	uint32_t ncode, code_cap;

	L *gc_refs;
	uint32_t ngc_refs, gc_cap;

	bc_local locals[BC_MAX_LOCALS];
	int nlocals;
	uint16_t next_slot;
	uint16_t max_slots;
	uint16_t eval_sp;

	L upval_syms[BC_MAX_CAPS];
	uint8_t upval_is_fn[BC_MAX_CAPS];
	uint16_t upval_parent_slots[BC_MAX_CAPS]; /* high bit 0x8000 = parent upval index */
	uint16_t nupvals;
	uint8_t upval_from_alist;

	bc_param *pdesc;
	uint16_t npdesc, pdesc_cap;
	bc_tcheck *tchecks;
	uint16_t ntchecks, tchecks_cap;
	bc_closure_desc *closures;
	uint16_t nclosures, closures_cap;

	bc_block blocks[BC_MAX_BLOCKS];
	int nblocks;
	bc_tag tags[BC_MAX_TAGS];
	int ntags;
} bc_comp;

#define BC_MAX_ACTIVE_COMP 64
static bc_comp *bc_active_comp[BC_MAX_ACTIVE_COMP];
static int bc_nactive_comp;

/* ---- Proto memory & GC integration -------------------------------------- */

static void bc_proto_free(bc_proto *p)
{
	free(p->code);
	free(p->forms);
	free(p->upval_syms);
	free(p->upval_is_fn);
	free(p->params);
	free(p->tchecks);
	free(p->closures);
	free(p->gc_refs);
	memset(p, 0, sizeof *p);
}

void bc_mark_proto(uint32_t id)
{
	bc_proto *p;
	uint32_t i;
	if (id == 0 || id == BC_UNCOMPILABLE || id >= bc_nprotos)
		return;
	p = &bc_protos[id];
	if (!p->in_use || p->gc_gen == bc_gc_gen)
		return;
	p->gc_gen = bc_gc_gen;
	for (i = 0; i < p->ngc_refs; i++)
		gc_mark(p->gc_refs[i]);
	for (i = 0; i < p->nclosures; i++)
		bc_mark_proto(p->closures[i].sub_proto_id);
}

static void bc_pre_gc(void)
{
	bc_gc_gen++;
	bc_cache_gen++;
}

void bc_post_gc(void)
{
	uint32_t i;
	for (i = 1; i < bc_nprotos; i++) {
		if (bc_protos[i].in_use && bc_protos[i].gc_gen != bc_gc_gen) {
			bc_proto_free(&bc_protos[i]);
			bc_free_ids[bc_nfree++] = i;
		}
	}
}

static void bc_mark_roots(void)
{
	uint32_t i;
	int k;
	for (i = 0; i < vm_vsp; i++)
		gc_mark(vm_stk[i]);
	for (i = 0; i < vm_csp; i++) {
		gc_mark(vm_frames[i].fn);
		gc_mark(vm_frames[i].save_pkg);
		gc_mark(vm_frames[i].save_cur_form);
		bc_mark_proto(vm_frames[i].proto_id);
	}
	for (i = 0; i < vm_mv_sp; i++)
		gc_mark(vm_mv_saved_list[i]);
	for (k = 0; k < bc_nactive_comp; k++) {
		bc_comp *c = bc_active_comp[k];
		uint32_t j;
		gc_mark(c->body);
		gc_mark(c->params);
		gc_mark(c->fenv);
		gc_mark(c->pkg);
		for (j = 0; j < c->ngc_refs; j++)
			gc_mark(c->gc_refs[j]);
		for (j = 0; j < c->nclosures; j++)
			bc_mark_proto(c->closures[j].sub_proto_id);
	}
}

static uint32_t bc_alloc_proto(void)
{
	uint32_t id;
	if (bc_nfree > 0) {
		id = bc_free_ids[--bc_nfree];
	} else if (bc_nprotos < BC_MAX_PROTOS) {
		id = bc_nprotos++;
	} else {
		return 0;
	}
	memset(&bc_protos[id], 0, sizeof bc_protos[id]);
	bc_protos[id].in_use = 1;
	bc_protos[id].gc_gen = bc_gc_gen;
	return id;
}

/* ---- Compiler helpers --------------------------------------------------- */

static void bc_add_ref(bc_comp *c, L x)
{
	if (x == NIL || x == ABSENT || IMMP(x))
		return;
	if (SYMBOLP(x) && !(SYM_FLAGS(x) & SF_UNINTERNED))
		return;
	if (c->ngc_refs == c->gc_cap) {
		c->gc_cap = c->gc_cap ? c->gc_cap * 2 : 32;
		c->gc_refs = realloc(c->gc_refs, c->gc_cap * sizeof(L));
	}
	c->gc_refs[c->ngc_refs++] = x;
}

static int bc_l_cmp(const void *a, const void *b)
{
	L x = *(const L *)a, y = *(const L *)b;
	return x < y ? -1 : x > y;
}

static void bc_dedup_refs(bc_comp *c)
{
	uint32_t i, k;
	if (c->ngc_refs <= 1)
		return;
	qsort(c->gc_refs, c->ngc_refs, sizeof(L), bc_l_cmp);
	for (i = k = 0; i < c->ngc_refs; i++)
		if (k == 0 || c->gc_refs[k - 1] != c->gc_refs[i])
			c->gc_refs[k++] = c->gc_refs[i];
	c->ngc_refs = k;
}

static uint32_t bc_emit(bc_comp *c, uint8_t op, uint8_t a, uint16_t b, uint32_t imm, L form)
{
	uint32_t pc = c->ncode;
	if (c->ncode == c->code_cap) {
		c->code_cap = c->code_cap ? c->code_cap * 2 : 64;
		c->code = realloc(c->code, c->code_cap * sizeof(bc_ins));
		c->forms = realloc(c->forms, c->code_cap * sizeof(L));
	}
	c->code[pc].op = op;
	c->code[pc].a = a;
	c->code[pc].b = b;
	c->code[pc].c = imm;
	c->forms[pc] = form;
	if (form != ABSENT && form != NIL)
		bc_add_ref(c, form);
	c->ncode++;
	return pc;
}

static uint16_t bc_alloc_slot(bc_comp *c)
{
	uint16_t s = c->next_slot++;
	if (c->next_slot > c->max_slots)
		c->max_slots = c->next_slot;
	if (c->max_slots >= BC_MAX_LOCALS)
		c->failed = 1;
	return s;
}

static void bc_patch_add(uint32_t **arr, uint32_t *n, uint32_t *cap, uint32_t pc)
{
	if (*n == *cap) {
		*cap = *cap ? *cap * 2 : 8;
		*arr = realloc(*arr, *cap * sizeof(uint32_t));
	}
	(*arr)[(*n)++] = pc;
}

static int bc_find_local(bc_comp *c, L sym, int is_fn)
{
	int i;
	for (i = c->nlocals - 1; i >= 0; i--)
		if (c->locals[i].sym == sym && c->locals[i].is_fn == is_fn)
			return i;
	return -1;
}

/* Mark a local variable/function at index IDX in C as boxed, patching any already-emitted reads/writes */
static void bc_box_local(bc_comp *c, int idx)
{
	bc_local *loc = &c->locals[idx];
	uint16_t slot = loc->slot;
	uint32_t pc;
	if (loc->boxed)
		return;
	loc->boxed = 1;
	if (loc->param_idx >= 0) {
		bc_param *p = &c->pdesc[loc->param_idx];
		if (p->slot == slot)
			p->boxed = 1;
		else if (p->svar != ABSENT && p->svar_slot == slot)
			p->svar_boxed = 1;
	}
	if (loc->bind_pc != UINT32_MAX) {
		if (c->code[loc->bind_pc].op == OP_SET_LOCAL_POP && c->code[loc->bind_pc].b == slot) {
			c->code[loc->bind_pc].op = OP_BOX_LOCAL;
			c->code[loc->bind_pc].c = loc->sym;
			bc_add_ref(c, loc->sym);
		} else {
			c->failed = 1;
			return;
		}
	}
	for (pc = (loc->bind_pc != UINT32_MAX ? loc->bind_pc + 1 : 0); pc < c->ncode; pc++) {
		if (c->code[pc].b == slot) {
			if (c->code[pc].op == OP_GET_LOCAL)
				c->code[pc].op = OP_GET_BOX;
			else if (c->code[pc].op == OP_SET_LOCAL)
				c->code[pc].op = OP_SET_BOX;
			else if (c->code[pc].op == OP_CALL_LOCAL)
				c->code[pc].op = OP_CALL_BOX;
			else if (c->code[pc].op == OP_LOCAL_CAR)
				c->code[pc].op = OP_BOX_CAR;
			else if (c->code[pc].op == OP_LOCAL_CDR)
				c->code[pc].op = OP_BOX_CDR;
			else if (c->code[pc].op == OP_JMP_LOCAL_NIL)
				c->code[pc].op = OP_JMP_BOX_NIL;
			else if (c->code[pc].op == OP_JMP_LOCAL_NOT_NIL)
				c->code[pc].op = OP_JMP_BOX_NOT_NIL;
		}
	}
}

static int bc_find_upval(bc_comp *c, L sym, int is_fn)
{
	uint16_t i;
	for (i = 0; i < c->nupvals; i++)
		if (c->upval_syms[i] == sym && c->upval_is_fn[i] == (uint8_t)is_fn)
			return (int)i;
	return -1;
}

/* Resolve SYM (variable if is_fn==0, local function if is_fn==1) in C or its enclosing compilers.
 * Sets *out_kind: 0=not found, 1=local unboxed (slot=*out_slot), 2=local boxed (slot=*out_slot),
 * 3=upvalue (index=*out_slot). */
static int bc_resolve(bc_comp *c, L sym, int is_fn, uint16_t *out_slot)
{
	int idx = bc_find_local(c, sym, is_fn);
	if (idx >= 0) {
		*out_slot = c->locals[idx].slot;
		return c->locals[idx].boxed ? 2 : 1;
	}
	idx = bc_find_upval(c, sym, is_fn);
	if (idx >= 0) {
		*out_slot = (uint16_t)idx;
		return 3;
	}
	if (!c->parent)
		return 0;
	{
		uint16_t pslot = 0;
		int pkind = bc_resolve(c->parent, sym, is_fn, &pslot);
		uint16_t cap_spec;
		if (pkind == 0)
			return 0;
		if (pkind == 1) {
			int pidx = bc_find_local(c->parent, sym, is_fn);
			bc_box_local(c->parent, pidx);
			if (c->parent->failed) {
				c->failed = 1;
				return 0;
			}
			cap_spec = pslot;
		} else if (pkind == 2) {
			cap_spec = pslot;
		} else {
			cap_spec = (uint16_t)(0x8000u | pslot);
		}
		if (c->nupvals >= BC_MAX_CAPS) {
			c->failed = 1;
			return 0;
		}
		idx = c->nupvals++;
		c->upval_syms[idx] = sym;
		c->upval_is_fn[idx] = (uint8_t)is_fn;
		c->upval_parent_slots[idx] = cap_spec;
		bc_add_ref(c, sym);
		*out_slot = (uint16_t)idx;
		return 3;
	}
}

/* Forward declarations */
static void bc_compile_expr(bc_comp *c, L form);
static void bc_compile_body(bc_comp *c, L body);
static uint32_t bc_compile_fn_inner(L name, L params, L body, L env, L fenv, L pkg, bc_comp *parent,
				    bc_closure_desc *out_desc);

static int bc_try_compile_builtin(bc_comp *c, L op, L args, L form)
{
	int argc = 0;
	unsigned fl = SYM_FLAGS(op);
	int is_builtin = (fl & SF_BUILTIN) != 0;
	int is_prelude = btil_natives_on && ((fl & SF_PRELUDE) != 0);
	L p;
	if (!is_builtin && !is_prelude)
		return 0;
	for (p = args; CONSP(p); p = CDR(p))
		argc++;
	if (p != NIL)
		return 0;
	if (is_prelude) {
		if (argc == 0 && op == B_MAKE_HASH) {
			bc_emit(c, OP_MAKE_HASH, 0, 0, 0, form);
			c->eval_sp++;
			return 1;
		}
		if (argc == 1) {
			uint8_t uop = 0;
			if (op == B_FIRST) {
				L arg = CAR(args);
				uint16_t sl = 0;
				if (SYMBOLP(arg) && arg != NIL && arg != T && !(SYM_FLAGS(arg) & (SF_CONST | SF_SPECIAL)) &&
				    bc_resolve(c, arg, 0, &sl) == 1) {
					bc_emit(c, OP_LOCAL_CAR, 0, sl, 0, form);
					c->eval_sp++;
					return 1;
				}
				uop = OP_CAR;
			} else if (op == B_REST) {
				L arg = CAR(args);
				uint16_t sl = 0;
				if (SYMBOLP(arg) && arg != NIL && arg != T && !(SYM_FLAGS(arg) & (SF_CONST | SF_SPECIAL)) &&
				    bc_resolve(c, arg, 0, &sl) == 1) {
					bc_emit(c, OP_LOCAL_CDR, 0, sl, 0, form);
					c->eval_sp++;
					return 1;
				}
				uop = OP_CDR;
			} else if (op == B_CAAR) uop = OP_CAAR;
			else if (op == B_SECOND || op == B_CADR) uop = OP_CADR;
			else if (op == B_CDAR) uop = OP_CDAR;
			else if (op == B_CDDR) uop = OP_CDDR;
			else if (op == B_THIRD || op == B_CADDR) uop = OP_CADDR;
			else if (op == B_CDDDR) uop = OP_CDDDR;
			else if (op == B_FOURTH) uop = OP_CADDDR;
			else if (op == B_ENDP) uop = OP_ENDP;
			if (uop) {
				bc_compile_expr(c, CAR(args));
				bc_emit(c, uop, 0, 0, 0, form);
				return 1;
			}
		}
		if (argc == 2) {
			if (op == B_MAKE_HASH && CAR(args) == B_KW_TEST) {
				bc_compile_expr(c, CAR(CDR(args)));
				bc_emit(c, OP_MAKE_HASH_TEST, 0, 0, 0, form);
				return 1;
			}
			if (op == B_MEMBER || op == B_ASSOC || op == B_GETF || op == B_SETF_CAR || op == B_SETF_CDR) {
				uint8_t bop = op == B_MEMBER ? OP_MEMBER2 : op == B_ASSOC ? OP_ASSOC2 :
					      op == B_GETF ? OP_GETF2 : op == B_SETF_CAR ? OP_SETF_CAR : OP_SETF_CDR;
				bc_compile_expr(c, CAR(args));
				bc_compile_expr(c, CAR(CDR(args)));
				bc_emit(c, bop, 0, 0, 0, form);
				c->eval_sp--;
				return 1;
			}
		}
		if (argc == 3) {
			if (op == B_GETF || op == B_SETF_GETHASH || op == B_SETF_SVREF) {
				uint8_t top_op = op == B_GETF ? OP_GETF3 :
						 op == B_SETF_GETHASH ? OP_SETF_GETHASH : OP_SETF_SVREF;
				bc_compile_expr(c, CAR(args));
				bc_compile_expr(c, CAR(CDR(args)));
				bc_compile_expr(c, CAR(CDR(CDR(args))));
				bc_emit(c, top_op, 0, 0, 0, form);
				c->eval_sp -= 2;
				return 1;
			}
		}
		if (!is_builtin)
			return 0;
	}
	if (argc == 1) {
		uint8_t uop = 0;
		if (op == B_CAR) {
			L arg = CAR(args);
			uint16_t sl = 0;
			if (SYMBOLP(arg) && arg != NIL && arg != T && !(SYM_FLAGS(arg) & (SF_CONST | SF_SPECIAL)) &&
			    bc_resolve(c, arg, 0, &sl) == 1) {
				bc_emit(c, OP_LOCAL_CAR, 0, sl, 0, form);
				c->eval_sp++;
				return 1;
			}
			uop = OP_CAR;
		} else if (op == B_CDR) {
			L arg = CAR(args);
			uint16_t sl = 0;
			if (SYMBOLP(arg) && arg != NIL && arg != T && !(SYM_FLAGS(arg) & (SF_CONST | SF_SPECIAL)) &&
			    bc_resolve(c, arg, 0, &sl) == 1) {
				bc_emit(c, OP_LOCAL_CDR, 0, sl, 0, form);
				c->eval_sp++;
				return 1;
			}
			uop = OP_CDR;
		} else if (op == B_NULL || op == B_NOT) uop = OP_NULL;
		else if (op == B_CONSP) uop = OP_CONSP;
		else if (op == B_SYMBOLP) uop = OP_SYMBOLP;
		else if (op == B_INTEGERP) uop = OP_INTEGERP;
		else if (op == B_ATOM) uop = OP_ATOM;
		else if (op == B_LISTP) uop = OP_LISTP;
		else if (op == B_1P) uop = OP_1P;
		else if (op == B_1M) uop = OP_1M;
		else if (op == B_ZEROP) uop = OP_ZEROP;
		else if (op == B_LOGNOT) uop = OP_LOGNOT;
		else if (op == B_LENGTH) uop = OP_LENGTH;
		else if (op == B_REVERSE) uop = OP_REVERSE;
		else if (op == B_NREVERSE) uop = OP_NREVERSE;
		if (uop) {
			bc_compile_expr(c, CAR(args));
			bc_emit(c, uop, 0, 0, 0, form);
			return 1;
		}
	}
	if (argc == 2) {
		uint8_t bop = 0;
		if (op == B_CONS) bop = OP_CONS;
		else if (op == B_EQ) bop = OP_EQ;
		else if (op == B_EQL) bop = OP_EQL;
		else if (op == B_EQUAL) bop = OP_EQUAL;
		else if (op == B_ADD) bop = OP_ADD2;
		else if (op == B_SUB) bop = OP_SUB2;
		else if (op == B_MUL) bop = OP_MUL2;
		else if (op == B_MIN) bop = OP_MIN2;
		else if (op == B_MAX) bop = OP_MAX2;
		else if (op == B_NUMEQ) bop = OP_NUMEQ2;
		else if (op == B_LT) bop = OP_LT2;
		else if (op == B_LE) bop = OP_LE2;
		else if (op == B_GT) bop = OP_GT2;
		else if (op == B_GE) bop = OP_GE2;
		else if (op == B_LOGAND) bop = OP_LOGAND2;
		else if (op == B_LOGIOR) bop = OP_LOGIOR2;
		else if (op == B_LOGXOR) bop = OP_LOGXOR2;
		else if (op == B_LOGBITP) bop = OP_LOGBITP;
		else if (op == B_ASH) bop = OP_ASH2;
		else if (op == B_NTH) bop = OP_NTH;
		else if (op == B_SVREF) bop = OP_SVREF;
		else if (op == B_AREF) bop = OP_AREF;
		else if (op == B_STRUCT_TYPEP) bop = OP_STRUCT_TYPEP;
		else if (op == B_STRING_EQ) bop = OP_STRING_EQ;
		else if (op == B_GETHASH) bop = OP_GETHASH2;
		if (op == B_LDB) {
			L bs = CAR(args);
			if (CONSP(bs) && CAR(bs) == B_BYTE && (SYM_FLAGS(B_BYTE) & SF_BUILTIN) &&
			    fenv_lookup(c->fenv, B_BYTE) == ABSENT && CONSP(CDR(bs)) && CONSP(CDR(CDR(bs))) &&
			    CDR(CDR(CDR(bs))) == NIL) {
				SYM_FLAGS(B_BYTE) |= SF_CALLED_FN;
				bc_compile_expr(c, CAR(CDR(bs)));
				bc_compile_expr(c, CAR(CDR(CDR(bs))));
				bc_compile_expr(c, CAR(CDR(args)));
				bc_emit(c, OP_LDB3, 0, 0, 0, form);
				c->eval_sp -= 2;
				return 1;
			}
			bc_compile_expr(c, bs);
			bc_compile_expr(c, CAR(CDR(args)));
			bc_emit(c, OP_LDB2, 0, 0, 0, form);
			c->eval_sp--;
			return 1;
		}
		if (bop) {
			bc_compile_expr(c, CAR(args));
			bc_compile_expr(c, CAR(CDR(args)));
			bc_emit(c, bop, 0, 0, 0, form);
			c->eval_sp--;
			return 1;
		}
	}
	if (argc == 3) {
		uint8_t top_op = 0;
		if (op == B_SET_SVREF) top_op = OP_SET_SVREF;
		else if (op == B_SET_AREF) top_op = OP_SET_AREF;
		else if (op == B_STRUCT_REF) top_op = OP_STRUCT_REF;
		else if (op == B_GETHASH) top_op = OP_GETHASH3;
		else if (op == B_PUTHASH) top_op = OP_PUTHASH;
		if (op == B_DPB) {
			L bs = CAR(CDR(args));
			if (CONSP(bs) && CAR(bs) == B_BYTE && (SYM_FLAGS(B_BYTE) & SF_BUILTIN) &&
			    fenv_lookup(c->fenv, B_BYTE) == ABSENT && CONSP(CDR(bs)) && CONSP(CDR(CDR(bs))) &&
			    CDR(CDR(CDR(bs))) == NIL) {
				SYM_FLAGS(B_BYTE) |= SF_CALLED_FN;
				bc_compile_expr(c, CAR(args));
				bc_compile_expr(c, CAR(CDR(bs)));
				bc_compile_expr(c, CAR(CDR(CDR(bs))));
				bc_compile_expr(c, CAR(CDR(CDR(args))));
				bc_emit(c, OP_DPB4, 0, 0, 0, form);
				c->eval_sp -= 3;
				return 1;
			}
		}
		if (top_op) {
			bc_compile_expr(c, CAR(args));
			bc_compile_expr(c, CAR(CDR(args)));
			bc_compile_expr(c, CAR(CDR(CDR(args))));
			bc_emit(c, top_op, 0, 0, 0, form);
			c->eval_sp -= 2;
			return 1;
		}
	}
	if (argc == 4 && op == B_STRUCT_SET) {
		bc_compile_expr(c, CAR(args));
		bc_compile_expr(c, CAR(CDR(args)));
		bc_compile_expr(c, CAR(CDR(CDR(args))));
		bc_compile_expr(c, CAR(CDR(CDR(CDR(args)))));
		bc_emit(c, OP_STRUCT_SET, 0, 0, 0, form);
		c->eval_sp -= 3;
		return 1;
	}
	if (op == B_LIST && argc <= 255) {
		if (argc == 0) {
			bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
			c->eval_sp++;
			return 1;
		}
		for (p = args; CONSP(p); p = CDR(p))
			bc_compile_expr(c, CAR(p));
		bc_emit(c, OP_LIST_N, (uint8_t)argc, 0, 0, form);
		c->eval_sp = (uint16_t)(c->eval_sp - argc + 1);
		return 1;
	}
	if (op == B_VALUES && argc <= 255) {
		for (p = args; CONSP(p); p = CDR(p))
			bc_compile_expr(c, CAR(p));
		bc_emit(c, OP_VALUES_N, (uint8_t)argc, 0, 0, form);
		c->eval_sp = (uint16_t)(c->eval_sp - argc + 1);
		return 1;
	}
	if (op == B_FUNCALL && argc >= 1 && argc <= 255) {
		L fn_form = CAR(args);
		if (CONSP(fn_form) && CAR(fn_form) == S_FUNCTION && CONSP(CDR(fn_form)) && CDR(CDR(fn_form)) == NIL) {
			L target = CAR(CDR(fn_form));
			if (SYMBOLP(target) ||
			    (CONSP(target) && CAR(target) == S_SETF && CONSP(CDR(target)) && SYMBOLP(CAR(CDR(target))) &&
			     CDR(CDR(target)) == NIL)) {
				L sym = fn_name_sym(target);
				L local = c->fenv != NIL ? fenv_lookup(c->fenv, sym) : ABSENT;
				if (local == ABSENT) {
					SYM_FLAGS(sym) |= SF_CALLED_FN;
					if (bc_try_compile_builtin(c, sym, CDR(args), form))
						return 1;
					bc_add_ref(c, sym);
					for (p = CDR(args); CONSP(p); p = CDR(p))
						bc_compile_expr(c, CAR(p));
					bc_emit(c, OP_CALL_SYM, (uint8_t)(argc - 1), 0, sym, form);
					c->eval_sp = (uint16_t)(c->eval_sp - (argc - 1) + 1);
					return 1;
				}
			}
		}
		for (p = args; CONSP(p); p = CDR(p))
			bc_compile_expr(c, CAR(p));
		bc_emit(c, OP_FUNCALL, (uint8_t)(argc - 1), 0, 0, form);
		c->eval_sp = (uint16_t)(c->eval_sp - argc + 1);
		return 1;
	}
	if (argc >= 3 && (op == B_ADD || op == B_MUL || op == B_LOGAND || op == B_LOGIOR || op == B_LOGXOR)) {
		uint8_t bop = op == B_ADD ? OP_ADD2 : op == B_MUL ? OP_MUL2 :
			      op == B_LOGAND ? OP_LOGAND2 : op == B_LOGIOR ? OP_LOGIOR2 : OP_LOGXOR2;
		bc_compile_expr(c, CAR(args));
		for (p = CDR(args); CONSP(p); p = CDR(p)) {
			bc_compile_expr(c, CAR(p));
			bc_emit(c, bop, 0, 0, 0, form);
			c->eval_sp--;
		}
		return 1;
	}
	return 0;
}

static void bc_compile_qq(bc_comp *c, L x, int depth, L form)
{
	if (c->failed)
		return;
	if (KIND(x) == K_VEC) {
		c->failed = 1;
		return;
	}
	if (!CONSP(x)) {
		if (x == NIL)
			bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
		else if (x == T)
			bc_emit(c, OP_T, 0, 0, 0, ABSENT);
		else {
			bc_add_ref(c, x);
			bc_emit(c, OP_CONST, 0, 0, x, ABSENT);
		}
		c->eval_sp++;
		return;
	}
	if (CAR(x) == S_UNQUOTE) {
		if (depth == 1) {
			bc_compile_expr(c, car(CDR(x)));
			return;
		}
		bc_add_ref(c, S_UNQUOTE);
		bc_emit(c, OP_CONST, 0, 0, S_UNQUOTE, ABSENT);
		c->eval_sp++;
		bc_compile_qq(c, car(CDR(x)), depth - 1, form);
		bc_emit(c, OP_LIST_N, 2, 0, 0, form);
		c->eval_sp--;
		return;
	}
	if (CAR(x) == S_QUASI) {
		bc_add_ref(c, S_QUASI);
		bc_emit(c, OP_CONST, 0, 0, S_QUASI, ABSENT);
		c->eval_sp++;
		bc_compile_qq(c, car(CDR(x)), depth + 1, form);
		bc_emit(c, OP_LIST_N, 2, 0, 0, form);
		c->eval_sp--;
		return;
	}
	{
		L e = CAR(x), rest = CDR(x);
		if (CONSP(e) && CAR(e) == S_UNQUOTE_SPLICING && depth == 1) {
			bc_compile_expr(c, car(CDR(e)));
			bc_compile_qq(c, rest, depth, form);
			bc_emit(c, OP_APPEND2, 0, 0, 0, form);
			c->eval_sp--;
			return;
		}
		if (CONSP(e) && CAR(e) == S_UNQUOTE_SPLICING) {
			bc_add_ref(c, S_UNQUOTE_SPLICING);
			bc_emit(c, OP_CONST, 0, 0, S_UNQUOTE_SPLICING, ABSENT);
			c->eval_sp++;
			bc_compile_qq(c, car(CDR(e)), depth - 1, form);
			bc_emit(c, OP_LIST_N, 2, 0, 0, form);
			c->eval_sp--;
		} else {
			bc_compile_qq(c, e, depth, form);
		}
		bc_compile_qq(c, rest, depth, form);
		bc_emit(c, OP_CONS, 0, 0, 0, form);
		c->eval_sp--;
	}
}

static L bc_extract_macro_fenv(L fenv)
{
	L rev = NIL, out = NIL, e;
	for (e = fenv; CONSP(e); e = CDR(e)) {
		L entry = CAR(e);
		if (CONSP(entry) && CONSP(CDR(entry)) && CAR(CDR(entry)) == S_MACRO_MARK &&
		    fenv_lookup(fenv, CAR(entry)) == CDR(entry))
			rev = cons(entry, rev);
	}
	for (; CONSP(rev); rev = CDR(rev))
		out = cons(CAR(rev), out);
	return out;
}

static void bc_emit_closure(bc_comp *c, L name, L params, L body, L form)
{
	bc_closure_desc desc;
	L macro_fenv = bc_extract_macro_fenv(c->fenv);
	uint32_t sub_id;
	uint16_t idx;
	bc_add_ref(c, macro_fenv);
	sub_id = bc_compile_fn_inner(name, params, body, NIL, c->fenv, c->pkg, c, &desc);
	if (sub_id == BC_UNCOMPILABLE || c->failed) {
		c->failed = 1;
		return;
	}
	desc.macro_fenv = macro_fenv;
	if (c->nclosures == c->closures_cap) {
		c->closures_cap = c->closures_cap ? c->closures_cap * 2 : 8;
		c->closures = realloc(c->closures, c->closures_cap * sizeof(bc_closure_desc));
	}
	idx = c->nclosures++;
	c->closures[idx] = desc;
	bc_add_ref(c, desc.name);
	bc_add_ref(c, desc.params);
	bc_add_ref(c, desc.body);
	bc_add_ref(c, desc.pkg);
	bc_emit(c, OP_MAKE_CLOSURE, 0, idx, sub_id, form);
	c->eval_sp++;
}

static void bc_compile_let(bc_comp *c, L form, int seq)
{
	L bindings = car(CDR(form)), body = parse_body(CDR(CDR(form)), NULL, NULL), b;
	int saved_nlocals = c->nlocals;
	uint16_t saved_slot = c->next_slot;
	int saved_sp_depth = c->special_depth;
	int has_special = 0;
	uint16_t sp_slot = 0xFFFF;
	int nb = 0, i;
	L vars[64], inits[64];
	uint16_t slots[64];
	uint8_t is_sp[64];
	for (b = bindings; CONSP(b); b = CDR(b)) {
		L x = CAR(b), v, init;
		if (nb >= 64) {
			c->failed = 1;
			return;
		}
		if (CONSP(x)) {
			v = CAR(x);
			init = CONSP(CDR(x)) ? CAR(CDR(x)) : NIL;
		} else {
			v = x;
			init = NIL;
		}
		if (!SYMBOLP(v)) {
			c->failed = 1;
			return;
		}
		vars[nb] = v;
		inits[nb] = init;
		is_sp[nb] = (SYM_FLAGS(v) & SF_SPECIAL) ? 1 : 0;
		if (is_sp[nb])
			has_special = 1;
		nb++;
	}
	if (has_special) {
		if (c->special_depth >= BC_MAX_SP_DEPTH) {
			c->failed = 1;
			return;
		}
		sp_slot = bc_alloc_slot(c);
		bc_emit(c, OP_SAVE_SP, 0, sp_slot, 0, ABSENT);
		c->sp_slots[c->special_depth] = sp_slot;
	}
	if (seq) {
		for (i = 0; i < nb && !c->failed; i++) {
			bc_compile_expr(c, inits[i]);
			if (SYM_FLAGS(vars[i]) & SF_CONST) {
				bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
				c->eval_sp--;
				bc_add_ref(c, vars[i]);
				bc_emit(c, OP_ERR_CONST, 0, 0, vars[i], form);
				continue;
			}
			if (is_sp[i]) {
				bc_add_ref(c, vars[i]);
				bc_emit(c, OP_BIND_SPECIAL, 0, 0, vars[i], form);
				c->eval_sp--;
				if (c->special_depth < BC_MAX_SP_DEPTH)
					c->sp_slots[c->special_depth] = sp_slot;
				c->special_depth++;
			} else {
				uint16_t s = bc_alloc_slot(c);
				uint32_t bpc = bc_emit(c, OP_SET_LOCAL_POP, 0, s, 0, ABSENT);
				c->eval_sp--;
				if (c->nlocals >= BC_MAX_LOCALS) {
					c->failed = 1;
					return;
				}
				SYM_FLAGS(vars[i]) |= SF_LEX_BOUND;
				c->locals[c->nlocals].sym = vars[i];
				c->locals[c->nlocals].slot = s;
				c->locals[c->nlocals].boxed = 0;
				c->locals[c->nlocals].is_fn = 0;
				c->locals[c->nlocals].is_upval = 0;
				c->locals[c->nlocals].bind_pc = bpc;
				c->locals[c->nlocals].param_idx = -1;
				c->nlocals++;
			}
		}
	} else {
		uint16_t tmp_sp[64];
		for (i = 0; i < nb && !c->failed; i++)
			bc_compile_expr(c, inits[i]);
		for (i = 0; i < nb; i++) {
			slots[i] = is_sp[i] ? 0 : bc_alloc_slot(c);
			tmp_sp[i] = is_sp[i] ? bc_alloc_slot(c) : 0;
		}
		for (i = nb - 1; i >= 0; i--) {
			if (SYM_FLAGS(vars[i]) & SF_CONST) {
				bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
				c->eval_sp--;
				bc_add_ref(c, vars[i]);
				bc_emit(c, OP_ERR_CONST, 0, 0, vars[i], form);
			} else if (is_sp[i]) {
				bc_emit(c, OP_SET_LOCAL_POP, 0, tmp_sp[i], 0, ABSENT);
				c->eval_sp--;
			} else {
				uint32_t bpc = bc_emit(c, OP_SET_LOCAL_POP, 0, slots[i], 0, ABSENT);
				c->eval_sp--;
				if (c->nlocals >= BC_MAX_LOCALS) {
					c->failed = 1;
					return;
				}
				SYM_FLAGS(vars[i]) |= SF_LEX_BOUND;
				c->locals[c->nlocals].sym = vars[i];
				c->locals[c->nlocals].slot = slots[i];
				c->locals[c->nlocals].boxed = 0;
				c->locals[c->nlocals].is_fn = 0;
				c->locals[c->nlocals].is_upval = 0;
				c->locals[c->nlocals].bind_pc = bpc;
				c->locals[c->nlocals].param_idx = -1;
				c->nlocals++;
			}
		}
		if (has_special) {
			for (i = 0; i < nb; i++) {
				if (is_sp[i] && !(SYM_FLAGS(vars[i]) & SF_CONST)) {
					bc_emit(c, OP_GET_LOCAL, 0, tmp_sp[i], 0, ABSENT);
					bc_add_ref(c, vars[i]);
					bc_emit(c, OP_BIND_SPECIAL, 0, 0, vars[i], form);
					if (c->special_depth < BC_MAX_SP_DEPTH)
						c->sp_slots[c->special_depth] = sp_slot;
					c->special_depth++;
				}
			}
		}
	}
	bc_compile_body(c, body);
	if (has_special)
		bc_emit(c, OP_UNBIND_SP, 0, sp_slot, 0, ABSENT);
	c->special_depth = saved_sp_depth;
	c->nlocals = saved_nlocals;
	c->next_slot = saved_slot;
}

static void bc_compile_flet(bc_comp *c, L form, int labels)
{
	L defs = car(CDR(form)), body = parse_body(CDR(CDR(form)), NULL, NULL), d;
	L saved_fenv = c->fenv, inner_fenv = c->fenv;
	int saved_nlocals = c->nlocals;
	uint16_t saved_slot = c->next_slot;
	L names[32], params[32], bodies[32];
	uint16_t slots[32];
	uint32_t bind_pcs[32];
	int nd = 0, i;
	for (d = defs; CONSP(d); d = CDR(d)) {
		L def = CAR(d), decls, fbody, bname;
		if (nd >= 32 || !CONSP(def)) {
			c->failed = 1;
			return;
		}
		names[nd] = fn_name_sym(CAR(def));
		params[nd] = car(CDR(def));
		fbody = parse_body(CDR(CDR(def)), &decls, NULL);
		bname = SYMBOLP(CAR(def)) ? names[nd] : car(CDR(CAR(def)));
		bodies[nd] = append2(decls, list1(cons(S_BLOCK, cons(bname, fbody))));
		bc_add_ref(c, bodies[nd]);
		slots[nd] = bc_alloc_slot(c);
		inner_fenv = cons(cons(names[nd], T), inner_fenv); /* shadow any outer macro of this name */
		nd++;
	}
	bc_add_ref(c, inner_fenv);
	if (labels) {
		c->fenv = inner_fenv;
		for (i = 0; i < nd; i++) {
			bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
			bc_add_ref(c, names[i]);
			bc_emit(c, OP_BOX_LOCAL, 0, slots[i], names[i], form);
			if (c->nlocals >= BC_MAX_LOCALS) {
				c->failed = 1;
				return;
			}
			c->locals[c->nlocals].sym = names[i];
			c->locals[c->nlocals].slot = slots[i];
			c->locals[c->nlocals].boxed = 1;
			c->locals[c->nlocals].is_fn = 1;
			c->locals[c->nlocals].is_upval = 0;
			c->locals[c->nlocals].bind_pc = UINT32_MAX;
			c->locals[c->nlocals].param_idx = -1;
			c->nlocals++;
		}
		for (i = 0; i < nd && !c->failed; i++) {
			bc_emit_closure(c, names[i], params[i], bodies[i], form);
			bc_emit(c, OP_SET_BOX, 0, slots[i], 0, ABSENT);
			bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
			c->eval_sp--;
		}
	} else {
		for (i = 0; i < nd && !c->failed; i++) {
			bc_emit_closure(c, names[i], params[i], bodies[i], form);
			bind_pcs[i] = bc_emit(c, OP_SET_LOCAL_POP, 0, slots[i], 0, ABSENT);
			c->eval_sp--;
		}
		c->fenv = inner_fenv;
		for (i = 0; i < nd; i++) {
			if (c->nlocals >= BC_MAX_LOCALS) {
				c->failed = 1;
				return;
			}
			c->locals[c->nlocals].sym = names[i];
			c->locals[c->nlocals].slot = slots[i];
			c->locals[c->nlocals].boxed = 0;
			c->locals[c->nlocals].is_fn = 1;
			c->locals[c->nlocals].is_upval = 0;
			c->locals[c->nlocals].bind_pc = bind_pcs[i];
			c->locals[c->nlocals].param_idx = -1;
			c->nlocals++;
		}
	}
	bc_compile_body(c, body);
	c->fenv = saved_fenv;
	c->nlocals = saved_nlocals;
	c->next_slot = saved_slot;
}

static void bc_compile_mvb(bc_comp *c, L form)
{
	L vars = car(CDR(form)), vform = car(CDR(CDR(form)));
	L body = parse_body(CDR(CDR(CDR(form))), NULL, NULL), v;
	int saved_nlocals = c->nlocals;
	uint16_t saved_slot = c->next_slot;
	int saved_sp_depth = c->special_depth;
	int has_special = 0, nv = 0, i;
	uint16_t sp_slot = 0xFFFF;
	L vnames[32];
	uint16_t slots[32];
	uint8_t is_sp[32];
	for (v = vars; CONSP(v); v = CDR(v)) {
		if (nv >= 32 || !SYMBOLP(CAR(v))) {
			c->failed = 1;
			return;
		}
		vnames[nv] = CAR(v);
		is_sp[nv] = (SYM_FLAGS(vnames[nv]) & SF_SPECIAL) ? 1 : 0;
		if (is_sp[nv])
			has_special = 1;
		nv++;
	}
	bc_compile_expr(c, vform);
	if (has_special) {
		if (c->special_depth >= BC_MAX_SP_DEPTH) {
			c->failed = 1;
			return;
		}
		sp_slot = bc_alloc_slot(c);
		bc_emit(c, OP_SAVE_SP, 0, sp_slot, 0, ABSENT);
		c->sp_slots[c->special_depth] = sp_slot;
	}
	/* OP_MV_UNPACK pops 1 value (primary) and pushes nv values in reverse (v_{nv-1} ... v_0, so v_0 is on top!) */
	bc_emit(c, OP_MV_UNPACK, (uint8_t)nv, 0, 0, ABSENT);
	c->eval_sp = (uint16_t)(c->eval_sp - 1 + nv);
	for (i = 0; i < nv; i++) {
		if (SYM_FLAGS(vnames[i]) & SF_CONST) {
			bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
			c->eval_sp--;
			bc_add_ref(c, vnames[i]);
			bc_emit(c, OP_ERR_CONST, 0, 0, vnames[i], form);
		} else if (is_sp[i]) {
			bc_add_ref(c, vnames[i]);
			bc_emit(c, OP_BIND_SPECIAL, 0, 0, vnames[i], form);
			c->eval_sp--;
			if (c->special_depth < BC_MAX_SP_DEPTH)
				c->sp_slots[c->special_depth] = sp_slot;
			c->special_depth++;
		} else {
			uint32_t bpc;
			slots[i] = bc_alloc_slot(c);
			bpc = bc_emit(c, OP_SET_LOCAL_POP, 0, slots[i], 0, ABSENT);
			c->eval_sp--;
			if (c->nlocals >= BC_MAX_LOCALS) {
				c->failed = 1;
				return;
			}
			SYM_FLAGS(vnames[i]) |= SF_LEX_BOUND;
			c->locals[c->nlocals].sym = vnames[i];
			c->locals[c->nlocals].slot = slots[i];
			c->locals[c->nlocals].boxed = 0;
			c->locals[c->nlocals].is_fn = 0;
			c->locals[c->nlocals].is_upval = 0;
			c->locals[c->nlocals].bind_pc = bpc;
			c->locals[c->nlocals].param_idx = -1;
			c->nlocals++;
		}
	}
	bc_compile_body(c, body);
	if (has_special)
		bc_emit(c, OP_UNBIND_SP, 0, sp_slot, 0, ABSENT);
	c->special_depth = saved_sp_depth;
	c->nlocals = saved_nlocals;
	c->next_slot = saved_slot;
}

static void bc_compile_block(bc_comp *c, L form)
{
	L name = car(CDR(form)), body = CDR(CDR(form));
	int bidx;
	uint32_t i, end_pc;
	if (c->nblocks >= BC_MAX_BLOCKS) {
		c->failed = 1;
		return;
	}
	bidx = c->nblocks++;
	c->blocks[bidx].name = name;
	c->blocks[bidx].target_eval_sp = c->eval_sp;
	c->blocks[bidx].sp_depth = c->special_depth;
	c->blocks[bidx].catch_depth = c->catch_depth;
	c->blocks[bidx].patches = NULL;
	c->blocks[bidx].npatches = 0;
	c->blocks[bidx].patch_cap = 0;
	bc_compile_body(c, body);
	end_pc = c->ncode;
	for (i = 0; i < c->blocks[bidx].npatches; i++)
		c->code[c->blocks[bidx].patches[i]].c = end_pc;
	free(c->blocks[bidx].patches);
	c->nblocks--;
}

static void bc_compile_tagbody(bc_comp *c, L form)
{
	L body = CDR(form), p;
	int saved_ntags = c->ntags;
	int tbid = ++c->next_tagbody_id;
	int i;
	uint32_t j;
	/* First pass: register all tags */
	for (p = body; CONSP(p); p = CDR(p)) {
		if (!CONSP(CAR(p))) {
			if (c->ntags >= BC_MAX_TAGS) {
				c->failed = 1;
				return;
			}
			c->tags[c->ntags].tag = CAR(p);
			c->tags[c->ntags].pc = UINT32_MAX;
			c->tags[c->ntags].target_eval_sp = c->eval_sp;
			c->tags[c->ntags].sp_depth = c->special_depth;
			c->tags[c->ntags].catch_depth = c->catch_depth;
			c->tags[c->ntags].tagbody_id = tbid;
			c->tags[c->ntags].patches = NULL;
			c->tags[c->ntags].npatches = 0;
			c->tags[c->ntags].patch_cap = 0;
			c->ntags++;
		}
	}
	/* Second pass: emit statements & record tag PCs */
	for (p = body; CONSP(p) && !c->failed; p = CDR(p)) {
		if (!CONSP(CAR(p))) {
			for (i = saved_ntags; i < c->ntags; i++)
				if (c->tags[i].tagbody_id == tbid && eql(c->tags[i].tag, CAR(p)) &&
				    c->tags[i].pc == UINT32_MAX) {
					c->tags[i].pc = c->ncode;
					break;
				}
		} else {
			bc_compile_expr(c, CAR(p));
			bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
			c->eval_sp--;
		}
	}
	/* Patch forward jumps to tags of this tagbody */
	for (i = saved_ntags; i < c->ntags; i++) {
		for (j = 0; j < c->tags[i].npatches; j++)
			c->code[c->tags[i].patches[j]].c = c->tags[i].pc;
		free(c->tags[i].patches);
	}
	c->ntags = saved_ntags;
	bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
	bc_emit(c, OP_CLR_MV, 0, 0, 0, ABSENT);
	c->eval_sp++;
}

static void bc_compile_body(bc_comp *c, L body)
{
	if (!CONSP(body)) {
		bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
		bc_emit(c, OP_CLR_MV, 0, 0, 0, ABSENT);
		c->eval_sp++;
		return;
	}
	for (; CONSP(body) && !c->failed; body = CDR(body)) {
		bc_compile_expr(c, CAR(body));
		if (CONSP(CDR(body))) {
			bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
			c->eval_sp--;
		}
	}
}

static void bc_compile_expr(bc_comp *c, L form)
{
	L op;
	if (c->failed)
		return;
	if (KIND(form) == K_SYM) {
		if (form == NIL) {
			bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
			c->eval_sp++;
			return;
		}
		if (form == T) {
			bc_emit(c, OP_T, 0, 0, 0, ABSENT);
			c->eval_sp++;
			return;
		}
		if (SYM_FLAGS(form) & SF_CONST) {
			L v = SYM_VALUE(form);
			bc_add_ref(c, v);
			bc_emit(c, OP_CONST, 0, 0, v, ABSENT);
			c->eval_sp++;
			return;
		}
		if (!(SYM_FLAGS(form) & SF_SPECIAL)) {
			uint16_t sl = 0;
			int rk = bc_resolve(c, form, 0, &sl);
			if (rk > 0) {
				bc_emit(c, rk == 1 ? OP_GET_LOCAL : rk == 2 ? OP_GET_BOX : OP_GET_UPVAL, 0, sl, 0,
					ABSENT);
				c->eval_sp++;
				return;
			}
		}
		bc_add_ref(c, form);
		bc_emit(c, OP_GET_GLOBAL, 0, 0, form, form);
		c->eval_sp++;
		return;
	}
	if (KIND(form) != K_CONS) {
		bc_add_ref(c, form);
		bc_emit(c, OP_CONST, 0, 0, form, ABSENT);
		c->eval_sp++;
		return;
	}
	op = CAR(form);
	if (SYMBOLP(op) && (SYM_FLAGS(op) & SF_SPECOP)) {
		if (op == S_QUOTE) {
			L v = car(CDR(form));
			if (v == NIL)
				bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
			else if (v == T)
				bc_emit(c, OP_T, 0, 0, 0, ABSENT);
			else {
				bc_add_ref(c, v);
				bc_emit(c, OP_CONST, 0, 0, v, ABSENT);
			}
			c->eval_sp++;
			return;
		}
		if (op == S_IF) {
			L a1 = CDR(form), a2, a3, cond;
			uint32_t j_else, j_end;
			uint16_t sl = 0;
			if (!CONSP(a1) || !CONSP(a2 = CDR(a1)) ||
			    ((a3 = CDR(a2)) != NIL && (!CONSP(a3) || CDR(a3) != NIL))) {
				bc_emit(c, OP_ERR_IF, 0, 0, form, form);
				c->eval_sp++;
				return;
			}
			cond = CAR(a1);
			if (SYMBOLP(cond) && cond != NIL && cond != T && !(SYM_FLAGS(cond) & (SF_CONST | SF_SPECIAL)) &&
			    bc_resolve(c, cond, 0, &sl) == 1) {
				j_else = bc_emit(c, OP_JMP_LOCAL_NIL, 0, sl, 0, ABSENT);
			} else if (CONSP(cond) && (CAR(cond) == B_NULL || CAR(cond) == B_NOT) &&
				   (SYM_FLAGS(CAR(cond)) & SF_BUILTIN) &&
				   (c->fenv == NIL || fenv_lookup(c->fenv, CAR(cond)) == ABSENT) &&
				   CONSP(CDR(cond)) && CDR(CDR(cond)) == NIL) {
				L sub = CAR(CDR(cond));
				SYM_FLAGS(CAR(cond)) |= SF_CALLED_FN;
				if (SYMBOLP(sub) && sub != NIL && sub != T &&
				    !(SYM_FLAGS(sub) & (SF_CONST | SF_SPECIAL)) && bc_resolve(c, sub, 0, &sl) == 1) {
					j_else = bc_emit(c, OP_JMP_LOCAL_NOT_NIL, 0, sl, 0, ABSENT);
				} else {
					bc_compile_expr(c, sub);
					j_else = bc_emit(c, OP_JMP_NOT_NIL, 0, 0, 0, ABSENT);
					c->eval_sp--;
				}
			} else if (CONSP(cond) && CAR(cond) == B_CONSP && (SYM_FLAGS(B_CONSP) & SF_BUILTIN) &&
				   (c->fenv == NIL || fenv_lookup(c->fenv, B_CONSP) == ABSENT) &&
				   CONSP(CDR(cond)) && CDR(CDR(cond)) == NIL) {
				SYM_FLAGS(B_CONSP) |= SF_CALLED_FN;
				bc_compile_expr(c, CAR(CDR(cond)));
				j_else = bc_emit(c, OP_JMP_CONSP_NIL, 0, 0, 0, ABSENT);
				c->eval_sp--;
			} else if (CONSP(cond) && CAR(cond) == B_EQ && (SYM_FLAGS(B_EQ) & SF_BUILTIN) &&
				   (c->fenv == NIL || fenv_lookup(c->fenv, B_EQ) == ABSENT) &&
				   CONSP(CDR(cond)) && CONSP(CDR(CDR(cond))) && CDR(CDR(CDR(cond))) == NIL) {
				SYM_FLAGS(B_EQ) |= SF_CALLED_FN;
				bc_compile_expr(c, CAR(CDR(cond)));
				bc_compile_expr(c, CAR(CDR(CDR(cond))));
				j_else = bc_emit(c, OP_JMP_EQ_NIL, 0, 0, 0, ABSENT);
				c->eval_sp -= 2;
			} else {
				bc_compile_expr(c, cond);
				j_else = bc_emit(c, OP_JMP_NIL, 0, 0, 0, ABSENT);
				c->eval_sp--;
			}
			bc_compile_expr(c, CAR(a2));
			j_end = bc_emit(c, OP_JMP, 0, 0, 0, ABSENT);
			c->eval_sp--;
			c->code[j_else].c = c->ncode;
			if (a3 != NIL)
				bc_compile_expr(c, CAR(a3));
			else {
				bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
				bc_emit(c, OP_CLR_MV, 0, 0, 0, ABSENT);
				c->eval_sp++;
			}
			c->code[j_end].c = c->ncode;
			return;
		}
		if (op == S_PROGN) {
			bc_compile_body(c, CDR(form));
			return;
		}
		if (op == S_LET || op == S_LETX) {
			bc_compile_let(c, form, op == S_LETX);
			return;
		}
		if (op == S_SETQ) {
			L p = CDR(form);
			if (!CONSP(p)) {
				bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
				bc_emit(c, OP_CLR_MV, 0, 0, 0, ABSENT);
				c->eval_sp++;
				return;
			}
			for (; CONSP(p) && !c->failed; p = CDR(CDR(p))) {
				L var = CAR(p);
				uint16_t sl = 0;
				int rk;
				if (!CONSP(CDR(p)) || !SYMBOLP(var)) {
					c->failed = 1;
					return;
				}
				bc_compile_expr(c, CAR(CDR(p)));
				if (!(SYM_FLAGS(var) & SF_SPECIAL) && (rk = bc_resolve(c, var, 0, &sl)) > 0) {
					bc_emit(c, rk == 1 ? OP_SET_LOCAL : rk == 2 ? OP_SET_BOX : OP_SET_UPVAL, 0, sl,
						0, form);
				} else {
					bc_add_ref(c, var);
					bc_emit(c, OP_SET_GLOBAL, 0, 0, var, form);
				}
				if (CONSP(CDR(CDR(p)))) {
					bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
					c->eval_sp--;
				}
			}
			bc_emit(c, OP_CLR_MV, 0, 0, 0, ABSENT);
			return;
		}
		if (op == S_FUNCTION) {
			L name = car(CDR(form));
			if (CONSP(name) && CAR(name) == S_LAMBDA) {
				bc_emit_closure(c, NIL, car(CDR(name)), CDR(CDR(name)), form);
				return;
			}
			{
				L sym = fn_name_sym(name);
				uint16_t sl = 0;
				int rk;
				L local = c->fenv != NIL ? fenv_lookup(c->fenv, sym) : ABSENT;
				if (local != ABSENT && !(CONSP(local) && CAR(local) == S_MACRO_MARK) &&
				    (rk = bc_resolve(c, sym, 1, &sl)) > 0) {
					bc_emit(c, rk == 1 ? OP_GET_LOCAL : rk == 2 ? OP_GET_BOX : OP_GET_UPVAL, 0, sl,
						0, ABSENT);
					c->eval_sp++;
					return;
				}
				bc_add_ref(c, sym);
				bc_emit(c, OP_GET_FN, 0, 0, sym, form);
				c->eval_sp++;
				return;
			}
		}
		if (op == S_LAMBDA) {
			bc_emit_closure(c, NIL, car(CDR(form)), CDR(CDR(form)), form);
			return;
		}
		if (op == S_FLET || op == S_LABELS) {
			bc_compile_flet(c, form, op == S_LABELS);
			return;
		}
		if (op == S_MACROLET) {
			L saved_fenv = c->fenv;
			c->fenv = fenv_add_macrolet(car(CDR(form)), c->fenv);
			bc_add_ref(c, c->fenv);
			bc_compile_body(c, parse_body(CDR(CDR(form)), NULL, NULL));
			c->fenv = saved_fenv;
			return;
		}
		if (op == S_BLOCK) {
			bc_compile_block(c, form);
			return;
		}
		if (op == S_RETURN_FROM) {
			L name = car(CDR(form));
			int i;
			uint32_t jpc;
			for (i = c->nblocks - 1; i >= 0; i--)
				if (c->blocks[i].name == name)
					break;
			if (i < 0 || c->blocks[i].catch_depth != c->catch_depth) {
				/* Unknown block, or non-local return from inside a closure, or crosses catch/unwind */
				c->failed = 1;
				return;
			}
			if (CONSP(CDR(CDR(form))))
				bc_compile_expr(c, CAR(CDR(CDR(form))));
			else {
				bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
				bc_emit(c, OP_CLR_MV, 0, 0, 0, ABSENT);
				c->eval_sp++;
			}
			if (c->special_depth > c->blocks[i].sp_depth) {
				if (c->blocks[i].sp_depth >= BC_MAX_SP_DEPTH) {
					c->failed = 1;
					return;
				}
				bc_emit(c, OP_UNBIND_SP, 0, c->sp_slots[c->blocks[i].sp_depth], 0, ABSENT);
			}
			if (c->eval_sp - 1 != c->blocks[i].target_eval_sp)
				bc_emit(c, OP_RESET_SP_KEEP, 0, c->blocks[i].target_eval_sp, 0, ABSENT);
			jpc = bc_emit(c, OP_JMP, 0, 0, 0, ABSENT);
			bc_patch_add(&c->blocks[i].patches, &c->blocks[i].npatches, &c->blocks[i].patch_cap, jpc);
			/* Keep compiler eval_sp balanced for dead code following return-from */
			return;
		}
		if (op == S_TAGBODY) {
			bc_compile_tagbody(c, form);
			return;
		}
		if (op == S_GO) {
			L tag = car(CDR(form));
			int i;
			uint32_t jpc;
			for (i = c->ntags - 1; i >= 0; i--)
				if (eql(c->tags[i].tag, tag))
					break;
			if (i < 0 || c->tags[i].catch_depth != c->catch_depth) {
				c->failed = 1;
				return;
			}
			if (c->special_depth > c->tags[i].sp_depth) {
				if (c->tags[i].sp_depth >= BC_MAX_SP_DEPTH) {
					c->failed = 1;
					return;
				}
				bc_emit(c, OP_UNBIND_SP, 0, c->sp_slots[c->tags[i].sp_depth], 0, ABSENT);
			}
			if (c->eval_sp != c->tags[i].target_eval_sp)
				bc_emit(c, OP_RESET_SP, 0, c->tags[i].target_eval_sp, 0, ABSENT);
			jpc = bc_emit(c, OP_JMP, 0, 0, c->tags[i].pc, ABSENT);
			if (c->tags[i].pc == UINT32_MAX)
				bc_patch_add(&c->tags[i].patches, &c->tags[i].npatches, &c->tags[i].patch_cap, jpc);
			bc_emit(c, OP_NIL, 0, 0, 0, ABSENT);
			c->eval_sp++;
			return;
		}
		if (op == S_CATCH) {
			uint32_t cpc;
			bc_compile_expr(c, car(CDR(form)));
			cpc = bc_emit(c, OP_CATCH, 0, 0, 0, form);
			c->eval_sp--;
			c->catch_depth++;
			bc_compile_body(c, CDR(CDR(form)));
			bc_emit(c, OP_SUB_END, 0, 0, 0, ABSENT);
			c->catch_depth--;
			c->code[cpc].c = c->ncode;
			return;
		}
		if (op == S_THROW) {
			bc_compile_expr(c, car(CDR(form)));
			bc_compile_expr(c, car(CDR(CDR(form))));
			bc_emit(c, OP_THROW, 0, 0, 0, form);
			c->eval_sp--;
			return;
		}
		if (op == S_UNWIND_PROTECT) {
			uint32_t upc, cleanup_pc;
			upc = bc_emit(c, OP_UNWIND_PROTECT, 0, 0, 0, form);
			c->catch_depth++;
			bc_compile_expr(c, car(CDR(form)));
			bc_emit(c, OP_SUB_END, 0, 0, 0, ABSENT);
			c->catch_depth--;
			cleanup_pc = c->ncode;
			if (cleanup_pc - upc > 65535u) {
				c->failed = 1;
				return;
			}
			c->code[upc].b = (uint16_t)(cleanup_pc - upc);
			c->eval_sp--;
			bc_compile_body(c, CDR(CDR(form)));
			bc_emit(c, OP_SUB_END, 0, 0, 0, ABSENT);
			c->code[upc].c = c->ncode;
			return;
		}
		if (op == S_THE) {
			L ty = car(CDR(form));
			bc_compile_expr(c, car(CDR(CDR(form))));
			bc_add_ref(c, ty);
			bc_emit(c, OP_CHECK_THE, 0, 0, ty, form);
			return;
		}
		if (op == S_LOCALLY) {
			bc_compile_body(c, parse_body(CDR(form), NULL, NULL));
			return;
		}
		if (op == S_EVAL_WHEN) {
			bc_compile_body(c, CDR(CDR(form)));
			return;
		}
		if (op == S_MVB) {
			bc_compile_mvb(c, form);
			return;
		}
		if (op == S_MVL) {
			bc_compile_expr(c, car(CDR(form)));
			bc_emit(c, OP_MV_LIST, 0, 0, 0, ABSENT);
			return;
		}
		if (op == S_MVPROG1) {
			bc_compile_expr(c, car(CDR(form)));
			bc_emit(c, OP_MV_SAVE, 0, 0, 0, ABSENT);
			if (CONSP(CDR(CDR(form)))) {
				bc_compile_body(c, CDR(CDR(form)));
				bc_emit(c, OP_POP, 0, 0, 0, ABSENT);
				c->eval_sp--;
			}
			bc_emit(c, OP_MV_RESTORE, 0, 0, 0, ABSENT);
			return;
		}
		if (op == S_LOAD_TIME_VALUE) {
			L sub = car(CDR(form));
			bc_add_ref(c, sub);
			bc_emit(c, OP_LTV, 0, 0, sub, form);
			c->eval_sp++;
			return;
		}
		if (op == S_QUASI) {
			bc_compile_qq(c, car(CDR(form)), 1, form);
			return;
		}
		/* S_MVCALL, S_DEFUN_, S_DEFMACRO_, S_SYMBOL_MACROLET: bail cleanly to tree-walk eval */
		c->failed = 1;
		return;
	}
	/* Macro expansion or function call */
	if (SYMBOLP(op)) {
		L local = c->fenv != NIL ? fenv_lookup(c->fenv, op) : ABSENT;
		uint16_t sl = 0;
		int rk;
		if (local != ABSENT) {
			if (CONSP(local) && CAR(local) == S_MACRO_MARK) {
				int exp_ok = 0;
				L exp = macroexpand_1(form, c->fenv, &exp_ok);
				bc_add_ref(c, exp);
				bc_compile_expr(c, exp);
				return;
			}
			/* Local flet/labels function */
			rk = bc_resolve(c, op, 1, &sl);
			if (rk > 0) {
				int argc = 0;
				L p;
				for (p = CDR(form); CONSP(p); p = CDR(p)) {
					if (argc >= 255) {
						c->failed = 1;
						return;
					}
					bc_compile_expr(c, CAR(p));
					argc++;
				}
				if (p != NIL) {
					c->failed = 1;
					return;
				}
				bc_emit(c, rk == 1 ? OP_CALL_LOCAL : rk == 2 ? OP_CALL_BOX : OP_CALL_UPVAL,
					(uint8_t)argc, sl, 0, form);
				c->eval_sp = (uint16_t)(c->eval_sp - argc + 1);
				return;
			}
		} else if (SYM_FLAGS(op) & SF_MACRO) {
			L exp = expand_form(form, c->fenv);
			SYM_FLAGS(op) |= SF_CALLED_FN;
			bc_add_ref(c, exp);
			bc_compile_expr(c, exp);
			return;
		}
		SYM_FLAGS(op) |= SF_CALLED_FN;
		/* Check inline builtin fast path */
		if (bc_try_compile_builtin(c, op, CDR(form), form))
			return;
		/* Normal global symbol call */
		{
			int argc = 0;
			L p;
			for (p = CDR(form); CONSP(p); p = CDR(p)) {
				if (argc >= 255) {
					c->failed = 1;
					return;
				}
				bc_compile_expr(c, CAR(p));
				argc++;
			}
			if (p != NIL) {
				c->failed = 1;
				return;
			}
			bc_add_ref(c, op);
			bc_emit(c, OP_CALL_SYM, (uint8_t)argc, 0, op, form);
			c->eval_sp = (uint16_t)(c->eval_sp - argc + 1);
			return;
		}
	}
	if (CONSP(op) && CAR(op) == S_LAMBDA) {
		int argc = 0;
		L p;
		bc_emit_closure(c, NIL, car(CDR(op)), CDR(CDR(op)), op);
		for (p = CDR(form); CONSP(p); p = CDR(p)) {
			if (argc >= 255) {
				c->failed = 1;
				return;
			}
			bc_compile_expr(c, CAR(p));
			argc++;
		}
		if (p != NIL) {
			c->failed = 1;
			return;
		}
		bc_emit(c, OP_FUNCALL, (uint8_t)argc, 0, 0, form);
		c->eval_sp = (uint16_t)(c->eval_sp - argc);
		return;
	}
	c->failed = 1;
}

static int bc_is_const_init(L init, L *out_val)
{
	if (init == NIL || init == T || IMMP(init) || KIND(init) == K_INT || KIND(init) == K_FLT ||
	    KIND(init) == K_STR || KIND(init) == K_CHR) {
		*out_val = init;
		return 1;
	}
	if (SYMBOLP(init) && (SYM_FLAGS(init) & SF_CONST)) {
		*out_val = SYM_VALUE(init);
		return 1;
	}
	if (CONSP(init) && CAR(init) == S_QUOTE && CONSP(CDR(init)) && CDR(CDR(init)) == NIL) {
		*out_val = CAR(CDR(init));
		return 1;
	}
	return 0;
}

/* Compile the lambda list and the body of a K_FN into CP and a new bc_proto: the proto's id, or 0 when
 * cp->failed says it cannot. bc_compile_fn_inner holds the setjmp of a compile error; this function's state is
 * all set after it, so an error's longjmp leaves no local that a caller reads and that the longjmp clobbered */
static uint32_t bc_compile_fn_proto(bc_comp *cp, L name, L params, L body, L env, L pkg,
				    bc_closure_desc *out_desc)
{
	L p, b, rest_var = ABSENT;
	uint16_t rest_slot = 0;
	uint8_t rest_special = 0;
	int rest_loc_idx = -1;
	int has_rest = 0, has_key = 0, allow_other = 0, has_special_param = 0;
	uint16_t nreq = 0, nopt = 0, nkey = 0;
	enum { ST_REQ, ST_OPT, ST_REST, ST_KEY, ST_AUX } state = ST_REQ;
	int seen_doc = 0;
	uint32_t body_pc = 0, pid = 0;
	uint16_t i;

#define c (*cp)
	/* 1. Parse lambda list and allocate parameter slots (params ALWAYS start at slot 0!) */
	for (p = params; CONSP(p); p = CDR(p)) {
		L x = CAR(p);
		if (x == S_OPTIONAL) {
			state = ST_OPT;
			continue;
		}
		if (x == S_REST || x == S_BODY) {
			p = CDR(p);
			if (!CONSP(p) || !SYMBOLP(CAR(p)) || (SYM_FLAGS(CAR(p)) & SF_CONST)) {
				c.failed = 1;
				return 0;
			}
			rest_var = CAR(p);
			bc_add_ref(&c, rest_var);
			has_rest = 1;
			rest_special = (SYM_FLAGS(rest_var) & SF_SPECIAL) ? 1 : 0;
			if (rest_special)
				has_special_param = 1;
			else {
				rest_slot = bc_alloc_slot(&c);
				if (c.nlocals >= BC_MAX_LOCALS) {
					c.failed = 1;
					return 0;
				}
				SYM_FLAGS(rest_var) |= SF_LEX_BOUND;
				rest_loc_idx = c.nlocals++;
				c.locals[rest_loc_idx].sym = rest_var;
				c.locals[rest_loc_idx].slot = rest_slot;
				c.locals[rest_loc_idx].boxed = 0;
				c.locals[rest_loc_idx].is_fn = 0;
				c.locals[rest_loc_idx].is_upval = 0;
				c.locals[rest_loc_idx].bind_pc = UINT32_MAX;
				c.locals[rest_loc_idx].param_idx = -1;
			}
			state = ST_REST;
			continue;
		}
		if (x == S_KEY) {
			state = ST_KEY;
			has_key = 1;
			continue;
		}
		if (x == S_ALLOW_OTHER_KEYS) {
			allow_other = 1;
			continue;
		}
		if (x == S_AUX) {
			state = ST_AUX;
			continue;
		}
		if (x == S_WHOLE || x == S_ENVIRONMENT) {
			c.failed = 1;
			return 0;
		}
		if (state == ST_REST) {
			c.failed = 1;
			return 0;
		}
		{
			bc_param pd;
			L var = x, init = NIL, svar = ABSENT, kw = ABSENT;
			int pidx;
			memset(&pd, 0, sizeof pd);
			pd.kw = ABSENT;
			pd.svar = ABSENT;
			pd.init_const = NIL;
			if (state == ST_REQ) {
				if (!SYMBOLP(var) || (SYM_FLAGS(var) & SF_CONST)) {
					c.failed = 1;
					return 0;
				}
				pd.kind = BCP_REQ;
				nreq++;
			} else {
				if (CONSP(x)) {
					var = CAR(x);
					init = car(CDR(x));
					if (state != ST_AUX && CONSP(CDR(x)) && CONSP(CDR(CDR(x))))
						svar = CAR(CDR(CDR(x)));
				}
				if (state == ST_KEY) {
					if (CONSP(var)) {
						kw = CAR(var);
						var = car(CDR(var));
					} else {
						if (!SYMBOLP(var)) {
							c.failed = 1;
							return 0;
						}
						kw = keyword_of(var);
					}
					bc_add_ref(&c, kw);
					pd.kw = kw;
					pd.kind = BCP_KEY;
					nkey++;
				} else if (state == ST_OPT) {
					pd.kind = BCP_OPT;
					nopt++;
				} else {
					pd.kind = BCP_AUX;
				}
				if (!SYMBOLP(var) || (SYM_FLAGS(var) & SF_CONST)) {
					c.failed = 1;
					return 0;
				}
				if (svar != ABSENT && (!SYMBOLP(svar) || (SYM_FLAGS(svar) & SF_CONST))) {
					c.failed = 1;
					return 0;
				}
			}
			pd.var = var;
			pd.svar = svar;
			bc_add_ref(&c, var);
			if (svar != ABSENT)
				bc_add_ref(&c, svar);
			pd.is_special = (SYM_FLAGS(var) & SF_SPECIAL) ? 1 : 0;
			if (pd.is_special)
				has_special_param = 1;
			/* Compile init expr for opt/key/aux BEFORE adding this param to locals (CLHS: init sees prior params!) */
			if (state != ST_REQ) {
				L cval = NIL;
				if (bc_is_const_init(init, &cval)) {
					pd.has_init_code = 0;
					pd.init_const = cval;
					bc_add_ref(&c, cval);
				} else {
					pd.has_init_code = 1;
					pd.init_pc = c.ncode;
					c.eval_sp = 0;
					bc_compile_expr(&c, init);
					bc_emit(&c, OP_SUB_END, 0, 0, 0, ABSENT);
					c.eval_sp = 0;
				}
			}
			if (c.npdesc == c.pdesc_cap) {
				c.pdesc_cap = c.pdesc_cap ? c.pdesc_cap * 2 : 8;
				c.pdesc = realloc(c.pdesc, c.pdesc_cap * sizeof(bc_param));
			}
			pidx = c.npdesc++;
			if (!pd.is_special) {
				pd.slot = bc_alloc_slot(&c);
				if (c.nlocals >= BC_MAX_LOCALS) {
					c.failed = 1;
					return 0;
				}
				SYM_FLAGS(var) |= SF_LEX_BOUND;
				c.locals[c.nlocals].sym = var;
				c.locals[c.nlocals].slot = pd.slot;
				c.locals[c.nlocals].boxed = 0;
				c.locals[c.nlocals].is_fn = 0;
				c.locals[c.nlocals].is_upval = 0;
				c.locals[c.nlocals].bind_pc = UINT32_MAX;
				c.locals[c.nlocals].param_idx = pidx;
				c.nlocals++;
			}
			if (svar != ABSENT) {
				pd.svar_special = (SYM_FLAGS(svar) & SF_SPECIAL) ? 1 : 0;
				if (pd.svar_special)
					has_special_param = 1;
				else {
					pd.svar_slot = bc_alloc_slot(&c);
					if (c.nlocals >= BC_MAX_LOCALS) {
						c.failed = 1;
						return 0;
					}
					SYM_FLAGS(svar) |= SF_LEX_BOUND;
					c.locals[c.nlocals].sym = svar;
					c.locals[c.nlocals].slot = pd.svar_slot;
					c.locals[c.nlocals].boxed = 0;
					c.locals[c.nlocals].is_fn = 0;
					c.locals[c.nlocals].is_upval = 0;
					c.locals[c.nlocals].bind_pc = UINT32_MAX;
					c.locals[c.nlocals].param_idx = pidx;
					c.nlocals++;
				}
			}
			c.pdesc[pidx] = pd;
		}
	}
	if (p != NIL) { /* dotted rest: (a b . rest) */
		if (!SYMBOLP(p) || (SYM_FLAGS(p) & SF_CONST)) {
			c.failed = 1;
			return 0;
		}
		rest_var = p;
		bc_add_ref(&c, rest_var);
		has_rest = 1;
		rest_special = (SYM_FLAGS(rest_var) & SF_SPECIAL) ? 1 : 0;
		if (rest_special)
			has_special_param = 1;
		else {
			rest_slot = bc_alloc_slot(&c);
			if (c.nlocals >= BC_MAX_LOCALS) {
				c.failed = 1;
				return 0;
			}
			rest_loc_idx = c.nlocals++;
			c.locals[rest_loc_idx].sym = rest_var;
			c.locals[rest_loc_idx].slot = rest_slot;
			c.locals[rest_loc_idx].boxed = 0;
			c.locals[rest_loc_idx].is_fn = 0;
			c.locals[rest_loc_idx].is_upval = 0;
			c.locals[rest_loc_idx].bind_pc = UINT32_MAX;
			c.locals[rest_loc_idx].param_idx = -1;
		}
	}

	/* 2. If top-level closure had a heap env alist from tree-walk eval, register its vars as upvalues
	 *    BEFORE body (shadowed by params of the same name if any, since bc_find_local searches backwards!) */
	if (c.upval_from_alist) {
		L e;
		for (e = env; CONSP(e); e = CDR(e)) {
			L sym = CAR(CAR(e));
			if (bc_find_local(&c, sym, 0) >= 0 || bc_find_upval(&c, sym, 0) >= 0)
				continue;
			if (c.nupvals >= BC_MAX_CAPS) {
				c.failed = 1;
				return 0;
			}
			c.upval_syms[c.nupvals] = sym;
			c.upval_is_fn[c.nupvals] = 0;
			c.upval_parent_slots[c.nupvals] = 0;
			bc_add_ref(&c, sym);
			c.nupvals++;
		}
	}

	/* 3. Parse leading declarations and docstring (exact match with check_fn_param_types) */
	for (b = body; CONSP(b); b = CDR(b)) {
		L item = CAR(b);
		if (CONSP(item) && CAR(item) == S_DECLARE) {
			L s;
			for (s = CDR(item); CONSP(s); s = CDR(s)) {
				L spec = CAR(s), ty, vs;
				if (!CONSP(spec))
					continue;
				if (CAR(spec) == S_TYPE) {
					if (!CONSP(CDR(spec)))
						continue;
					ty = CAR(CDR(spec));
					vs = CDR(CDR(spec));
				} else if (non_type_decl_p(CAR(spec))) {
					continue;
				} else {
					ty = CAR(spec);
					vs = CDR(spec);
				}
				if (ty == T)
					continue;
				for (; CONSP(vs); vs = CDR(vs)) {
					L var = CAR(vs);
					int lidx;
					bc_tcheck tc;
					if (!SYMBOLP(var))
						continue;
					memset(&tc, 0, sizeof tc);
					tc.var = var;
					tc.type = ty;
					if (SYM_FLAGS(var) & SF_SPECIAL) {
						/* check if bound as a special parameter */
						int found_sp = 0;
						for (i = 0; i < c.npdesc; i++)
							if (c.pdesc[i].var == var && c.pdesc[i].is_special)
								found_sp = 1;
							else if (c.pdesc[i].svar == var && c.pdesc[i].svar_special)
								found_sp = 1;
						if (has_rest && rest_var == var && rest_special)
							found_sp = 1;
						if (!found_sp)
							continue;
						tc.is_special = 1;
					} else {
						lidx = bc_find_local(&c, var, 0);
						if (lidx < 0 || c.locals[lidx].is_upval)
							continue;
						tc.slot = c.locals[lidx].slot;
					}
					bc_add_ref(&c, var);
					bc_add_ref(&c, ty);
					if (c.ntchecks == c.tchecks_cap) {
						c.tchecks_cap = c.tchecks_cap ? c.tchecks_cap * 2 : 4;
						c.tchecks = realloc(c.tchecks, c.tchecks_cap * sizeof(bc_tcheck));
					}
					c.tchecks[c.ntchecks++] = tc;
				}
			}
			continue;
		}
		if (STRP(item) && CDR(b) != NIL && !seen_doc) {
			seen_doc = 1;
			continue;
		}
		break;
	}

	/* 4. Compile function body */
	body_pc = c.ncode;
	c.eval_sp = 0;
	bc_compile_body(&c, b);
	bc_emit(&c, OP_RETURN, 0, 0, 0, ABSENT);

	if (c.failed)
		return 0;

	/* Update boxed flags on tchecks & rest_boxed in case a nested lambda captured a parameter! */
	for (i = 0; i < c.ntchecks; i++) {
		if (!c.tchecks[i].is_special) {
			int lidx = bc_find_local(&c, c.tchecks[i].var, 0);
			if (lidx >= 0)
				c.tchecks[i].boxed = c.locals[lidx].boxed;
		}
	}

	bc_dedup_refs(cp);
	pid = bc_alloc_proto();
	if (pid == 0) {
		c.failed = 1;
		return 0;
	}
	{
		bc_proto *pr = &bc_protos[pid];
		int any_boxed_param = 0, has_fn_upvals = 0;
		for (i = 0; i < c.npdesc; i++)
			if (c.pdesc[i].boxed || c.pdesc[i].svar_boxed)
				any_boxed_param = 1;
		for (i = 0; i < c.nupvals; i++)
			if (c.upval_is_fn[i])
				has_fn_upvals = 1;
		pr->epoch = g_eval_epoch;
		pr->nupvals = c.nupvals;
		pr->upval_from_alist = c.upval_from_alist;
		pr->nreq = nreq;
		pr->nopt = nopt;
		pr->nkey = nkey;
		pr->nparams = c.npdesc;
		pr->has_rest = (uint8_t)has_rest;
		pr->has_key = (uint8_t)has_key;
		pr->allow_other = (uint8_t)allow_other;
		pr->has_special_param = (uint8_t)has_special_param;
		pr->rest_var = rest_var;
		pr->rest_slot = rest_slot;
		pr->rest_special = rest_special;
		pr->rest_boxed = (rest_loc_idx >= 0 && c.locals[rest_loc_idx].boxed) ? 1 : 0;
		pr->upval_base = c.max_slots;
		pr->nframeslots = (uint16_t)(c.max_slots + c.nupvals);
		pr->body_pc = body_pc;
		pr->ncode = c.ncode;
		pr->code = c.code;
		pr->forms = c.forms;
		pr->params = c.pdesc;
		pr->tchecks = c.tchecks;
		pr->ntchecks = c.ntchecks;
		pr->closures = c.closures;
		pr->nclosures = c.nclosures;
		pr->gc_refs = c.gc_refs;
		pr->ngc_refs = c.ngc_refs;
		if (c.nupvals > 0) {
			pr->upval_syms = malloc(c.nupvals * sizeof(L));
			memcpy(pr->upval_syms, c.upval_syms, c.nupvals * sizeof(L));
			pr->upval_is_fn = malloc(c.nupvals * sizeof(uint8_t));
			memcpy(pr->upval_is_fn, c.upval_is_fn, c.nupvals * sizeof(uint8_t));
		}
		{
			int all_const_optkey = (!has_rest && !has_special_param && !any_boxed_param &&
						!c.upval_from_alist && !has_fn_upvals && c.ntchecks == 0);
			if (all_const_optkey) {
				for (i = 0; i < c.npdesc; i++) {
					if (c.pdesc[i].kind == BCP_REQ)
						continue;
					if ((c.pdesc[i].kind != BCP_KEY && c.pdesc[i].kind != BCP_OPT) ||
					    c.pdesc[i].has_init_code || c.pdesc[i].svar != ABSENT) {
						all_const_optkey = 0;
						break;
					}
				}
			}
			if (nopt == 0 && !has_rest && !has_key && c.npdesc == nreq && !has_special_param &&
			    !any_boxed_param && !has_fn_upvals && c.ntchecks == 0) {
				if (c.nupvals == 0)
					pr->fast_entry = 1;
				else if (!c.upval_from_alist)
					pr->fast_entry = 2;
				else
					pr->fast_entry = 0;
			} else if (all_const_optkey) {
				pr->fast_entry = (c.nupvals == 0) ? 3 : 4;
			} else {
				pr->fast_entry = 0;
			}
		}
		/* Peephole pass: single-value gethash (zero cons) + tail-call optimization */
		{
			uint32_t pc;
			for (pc = 0; pc + 1 < c.ncode; pc++) {
				uint8_t op = c.code[pc].op;
				uint8_t nx = c.code[pc + 1].op;
				if (op == OP_GETHASH2 || op == OP_GETHASH3) {
					if (nx != OP_MV_UNPACK && nx != OP_MV_LIST && nx != OP_MV_SAVE &&
					    nx != OP_RETURN && nx != OP_SUB_END && nx != OP_JMP &&
					    nx != OP_UNBIND_SP && nx != OP_RESET_SP_KEEP && nx != OP_CHECK_THE)
						c.code[pc].op = (op == OP_GETHASH2) ? OP_GETHASH2_1 : OP_GETHASH3_1;
				} else if (op == OP_CALL_SYM && nx == OP_RETURN) {
					c.code[pc].op = OP_TAIL_CALL_SYM;
				}
			}
		}
		/* Ownership transferred to bc_protos[pid] */
		c.code = NULL;
		c.forms = NULL;
		c.pdesc = NULL;
		c.tchecks = NULL;
		c.closures = NULL;
		c.nclosures = 0;
		c.gc_refs = NULL;
		c.ngc_refs = 0;
	}

	if (out_desc) {
		out_desc->name = name;
		out_desc->params = params;
		out_desc->body = body;
		out_desc->pkg = pkg;
		out_desc->macro_fenv = NIL;
		out_desc->sub_proto_id = pid;
		out_desc->ncaps = c.nupvals;
		for (i = 0; i < c.nupvals; i++) {
			out_desc->cap_slots[i] = c.upval_parent_slots[i];
			out_desc->cap_is_fn[i] = c.upval_is_fn[i];
		}
	}
	return pid;
#undef c
}

/* Compile a K_FN (either top-level or nested inside PARENT) into a bc_proto. Returns proto_id or BC_UNCOMPILABLE. */
static uint32_t bc_compile_fn_inner(L name, L params, L body, L env, L fenv, L pkg, bc_comp *parent,
				    bc_closure_desc *out_desc)
{
	/* set once, before the setjmp, and read by the cleanup after a compile error's longjmp: volatile, as GCC's
	 * -Wclobbered cannot see that it does not change; the compile works through bc_compile_fn_proto's copy */
	bc_comp *volatile cp;
	L save_pkg = code_pkg;
	L save_star_pkg = SYM_VALUE(S_STAR_PACKAGE);
	jmp_buf *save_err = ctil_err_jmp;
	jmp_buf comp_err;
	uint32_t pid;
	int failed;

	if (bc_nactive_comp >= BC_MAX_ACTIVE_COMP)
		return BC_UNCOMPILABLE;

	/* If top-level compile with non-NIL fenv (e.g. closure created inside tree-walk macrolet/flet), skip */
	if (!parent && fenv != NIL)
		return BC_UNCOMPILABLE;

	/* If top-level compile with non-empty heap env from tree-walk eval, check if it has exit marks */
	if (!parent && env != NIL && env != closed_env) {
		L e;
		for (e = env; CONSP(e); e = CDR(e)) {
			L entry = CAR(e);
			if (!CONSP(entry) || !SYMBOLP(CAR(entry)))
				return BC_UNCOMPILABLE;
			if (CAR(entry) == S_FRAME_MARK || CAR(entry) == S_FRAME_FWD)
				return BC_UNCOMPILABLE;
		}
	}

	/* Heap-allocate bc_comp so conservative C stack GC scanning doesn't scan 20 KiB of compiler state */
	cp = calloc(1, sizeof *cp);
	if (!cp)
		return BC_UNCOMPILABLE;
#define c (*cp)
	c.parent = parent;
	c.body = body;
	c.params = params;
	c.fenv = fenv;
	c.pkg = pkg;
	if (!parent && env != NIL && env != closed_env)
		c.upval_from_alist = 1;

	bc_active_comp[bc_nactive_comp++] = cp;
	code_pkg = pkg;
	ctil_err_jmp = &comp_err;
	if (CTIL_SETJMP(comp_err)) {
		c.failed = 1;
		pid = 0;
	} else
		pid = bc_compile_fn_proto(cp, name, params, body, env, pkg, out_desc);

	ctil_err_jmp = save_err;
	code_pkg = save_pkg;
	SYM_VALUE(S_STAR_PACKAGE) = save_star_pkg;
	bc_nactive_comp--;
	failed = c.failed;
	free(c.code);
	free(c.forms);
	free(c.pdesc);
	free(c.tchecks);
	free(c.closures);
	free(c.gc_refs);
#undef c
	free(cp);
	return failed ? BC_UNCOMPILABLE : pid;
}

static uint32_t bc_get_or_compile(L fn)
{
	uint32_t id = FN_BC(fn);
	if (id != 0) {
		if (id == BC_UNCOMPILABLE)
			return BC_UNCOMPILABLE;
		if (id < bc_nprotos && bc_protos[id].in_use && bc_protos[id].epoch == g_eval_epoch)
			return id;
		/* Epoch changed: recompile if safe (no internal labels boxes that couldn't be re-bound) */
		FN_BC(fn) = 0;
	}
	/* Check body cache for closures with FN_FENV == NIL (including tree-walk alist closures!) */
	if (FN_FENV(fn) == NIL) {
		uint32_t h = (FN_BODY(fn) * 2654435761u) & (BC_BODY_CACHE_SZ - 1);
		int has_alist = (FN_ENV(fn) != NIL && FN_ENV(fn) != closed_env) ? 1 : 0;
		if (bc_body_cache[h].gen == bc_cache_gen && bc_body_cache[h].body == FN_BODY(fn) &&
		    bc_body_cache[h].params == FN_PARAMS(fn) && bc_body_cache[h].pkg == FN_PKG(fn) &&
		    bc_body_cache[h].proto_id != 0) {
			uint32_t cid = bc_body_cache[h].proto_id;
			if (cid == BC_UNCOMPILABLE) {
				FN_BC(fn) = cid;
				return cid;
			}
			if (cid < bc_nprotos && bc_protos[cid].in_use && bc_protos[cid].epoch == g_eval_epoch &&
			    bc_protos[cid].upval_from_alist == (uint8_t)has_alist) {
				int ok = 1;
				if (has_alist) {
					uint16_t k;
					for (k = 0; k < bc_protos[cid].nupvals; k++)
						if (env_lookup_cell(FN_ENV(fn), bc_protos[cid].upval_syms[k]) == ABSENT) {
							ok = 0;
							break;
						}
				}
				if (ok) {
					FN_BC(fn) = cid;
					return cid;
				}
			}
		}
		id = bc_compile_fn_inner(FN_NAME(fn), FN_PARAMS(fn), FN_BODY(fn), FN_ENV(fn), FN_FENV(fn), FN_PKG(fn),
					 NULL, NULL);
		FN_BC(fn) = id;
		bc_body_cache[h].body = FN_BODY(fn);
		bc_body_cache[h].params = FN_PARAMS(fn);
		bc_body_cache[h].pkg = FN_PKG(fn);
		bc_body_cache[h].proto_id = id;
		bc_body_cache[h].gen = bc_cache_gen;
		return id;
	}
	id = bc_compile_fn_inner(FN_NAME(fn), FN_PARAMS(fn), FN_BODY(fn), FN_ENV(fn), FN_FENV(fn), FN_PKG(fn), NULL,
				 NULL);
	FN_BC(fn) = id;
	return id;
}

/* ---- VM Execution Engine ------------------------------------------------ */

static L vm_run(uint32_t stop_csp, uint32_t sub_start_pc);

static L vm_run_catch(L tag, uint32_t body_pc)
{
	frame fr;
	volatile L r;
	fr.kind = FR_CATCH;
	fr.prev = top_frame;
	fr.sp = sp;
	fr.pn = prof_n;
	fr.ents = fr.ents_end = NIL;
	fr.tag = tag;
	fr.stk = estk_top;
	fr.vsp = vm_vsp;
	fr.csp = vm_csp;
	fr.pkg = code_pkg;
	fr.cur_form = ctil_cur_form;
	top_frame = &fr;
	if (CTIL_SETJMP(fr.jb)) {
		top_frame = fr.prev;
		unbind_to(fr.sp);
		prof_n = fr.pn;
		estk_release(fr.stk);
		vm_vsp = fr.vsp;
		vm_csp = fr.csp;
		code_pkg = fr.pkg;
		ctil_cur_form = fr.cur_form;
		if (pending_target != &fr)
			continue_unwind();
		return pending_val;
	}
	r = vm_run(UINT32_MAX, body_pc);
	top_frame = fr.prev;
	return r;
}

static L vm_run_unwind(uint32_t prot_pc, uint32_t clean_pc)
{
	frame fr;
	volatile L r;
	fr.kind = FR_UNWIND;
	fr.prev = top_frame;
	fr.sp = sp;
	fr.pn = prof_n;
	fr.stk = estk_top;
	fr.tag = NIL;
	fr.ents = fr.ents_end = NIL;
	fr.vsp = vm_vsp;
	fr.csp = vm_csp;
	fr.pkg = code_pkg;
	fr.cur_form = ctil_cur_form;
	top_frame = &fr;
	if (CTIL_SETJMP(fr.jb)) {
		frame *target = pending_target;
		L val = pending_val;
		int ms = mv_set;
		L ml = mv_list;
		top_frame = fr.prev;
		unbind_to(fr.sp);
		prof_n = fr.pn;
		estk_release(fr.stk);
		vm_vsp = fr.vsp;
		vm_csp = fr.csp;
		code_pkg = fr.pkg;
		ctil_cur_form = fr.cur_form;
		(void)vm_run(UINT32_MAX, clean_pc);
		pending_target = target;
		pending_val = val;
		mv_set = ms;
		mv_list = ml;
		continue_unwind();
	}
	r = vm_run(UINT32_MAX, prot_pc);
	top_frame = fr.prev;
	{
		int ms = mv_set;
		L ml = mv_list;
		(void)vm_run(UINT32_MAX, clean_pc);
		mv_set = ms;
		mv_list = ml;
	}
	return r;
}

static inline void bc_set_cur(L f)
{
	if (f != ABSENT && OBJ_LINE(f))
		ctil_cur_form = f;
}

/* Slow-path entry binding for closures with &optional/&key/&rest/upvals/specials/boxes/tchecks.
 * Args are already on vm_stk[arg_base .. arg_base + argc - 1]. Sets up frame & vm_vsp. */
static void vm_enter_slow(L fn, uint32_t pid, uint32_t arg_base, uint32_t argc, L call_form, int push_prof)
{
	bc_proto *p = &bc_protos[pid];
	L extra_buf[64];
	L *extra = extra_buf;
	uint32_t n_extra = argc > p->nreq ? argc - p->nreq : 0;
	L req_buf[32];
	L *req_vals = req_buf;
	uint32_t i, j;
	uint32_t kw_start = 0, n_kw_args = 0;

	if (argc < p->nreq)
		ctil_error(call_form, "too few arguments");
	if (!p->has_rest && !p->has_key && argc > (uint32_t)(p->nreq + p->nopt))
		ctil_error(call_form, "too many arguments");

	if (p->nreq > 32)
		req_vals = malloc(p->nreq * sizeof(L));
	for (i = 0; i < p->nreq; i++)
		req_vals[i] = vm_stk[arg_base + i];
	if (n_extra > 64)
		extra = malloc(n_extra * sizeof(L));
	for (i = 0; i < n_extra; i++)
		extra[i] = vm_stk[arg_base + p->nreq + i];

	if (arg_base + p->nframeslots + 256 >= BC_STK_SIZE)
		ctil_error(call_form, "evaluator value stack overflow");
	if (vm_csp >= BC_MAX_FRAMES)
		ctil_error(call_form, "evaluator call stack overflow");

	/* Push frame before evaluating any init thunks so thunks can read earlier params & upvals! */
	{
		bc_frame *fr = &vm_frames[vm_csp++];
		fr->proto_id = pid;
		fr->pc = p->body_pc;
		fr->fp = arg_base;
		fr->sp_mark = sp;
		fr->fn = fn;
		fr->save_pkg = code_pkg;
		fr->save_cur_form = ctil_cur_form;
		fr->save_pn = prof_n;
		bc_set_cur(call_form);
		code_pkg = FN_PKG(fn);
		if (push_prof && prof_on) {
			L nm = FN_NAME(fn);
			if (nm != ABSENT && SYMBOLP(nm) && nm != NIL && prof_n < PROF_DEPTH) {
				prof_stack[prof_n] = nm;
				prof_n++;
			}
		}
	}
	memset(&vm_stk[arg_base], 0, p->nframeslots * sizeof(L));
	vm_vsp = arg_base + p->nframeslots;

	/* 1. Populate upvalues from FN_ENV(fn) / FN_FENV(fn) at fp[p->upval_base + i] */
	if (p->nupvals > 0) {
		if (!p->upval_from_alist) {
			L ve = FN_ENV(fn), fe = FN_FENV(fn);
			for (i = 0; i < p->nupvals; i++) {
				if (p->upval_is_fn[i]) {
					vm_stk[arg_base + p->upval_base + i] = CAR(fe);
					fe = CDR(fe);
				} else {
					vm_stk[arg_base + p->upval_base + i] = CAR(ve);
					ve = CDR(ve);
				}
			}
		} else {
			L env = FN_ENV(fn);
			for (i = 0; i < p->nupvals; i++)
				vm_stk[arg_base + p->upval_base + i] = env_lookup_cell(env, p->upval_syms[i]);
		}
	}

	/* 2. Bind required, optional, rest, key, aux params in exact CLHS order */
	{
		uint32_t req_i = 0, opt_i = 0;
		int bound_rest = 0;
		for (i = 0; i < p->nparams; i++) {
			bc_param *pd = &p->params[i];
			if (pd->kind == BCP_REQ) {
				L val = req_vals[req_i++];
				if (pd->is_special)
					bind_special(pd->var, val);
				else if (pd->boxed)
					vm_stk[arg_base + pd->slot] = cons(pd->var, val);
				else
					vm_stk[arg_base + pd->slot] = val;
			} else if (pd->kind == BCP_OPT) {
				int supplied = opt_i < n_extra;
				L val;
				if (supplied)
					val = extra[opt_i++];
				else if (pd->has_init_code)
					val = vm_run(UINT32_MAX, pd->init_pc);
				else
					val = pd->init_const;
				if (pd->is_special)
					bind_special(pd->var, val);
				else if (pd->boxed)
					vm_stk[arg_base + pd->slot] = cons(pd->var, val);
				else
					vm_stk[arg_base + pd->slot] = val;
				if (pd->svar != ABSENT) {
					L sv = BOOL(supplied);
					if (pd->svar_special)
						bind_special(pd->svar, sv);
					else if (pd->svar_boxed)
						vm_stk[arg_base + pd->svar_slot] = cons(pd->svar, sv);
					else
						vm_stk[arg_base + pd->svar_slot] = sv;
				}
			} else {
				/* Before first KEY/AUX, bind &rest if present and not yet bound */
				if (p->has_rest && !bound_rest) {
					L rlist = NIL;
					uint32_t k;
					for (k = n_extra; k > opt_i; k--)
						rlist = cons(extra[k - 1], rlist);
					if (p->rest_special)
						bind_special(p->rest_var, rlist);
					else if (p->rest_boxed)
						vm_stk[arg_base + p->rest_slot] = cons(p->rest_var, rlist);
					else
						vm_stk[arg_base + p->rest_slot] = rlist;
					bound_rest = 1;
					kw_start = opt_i;
					n_kw_args = n_extra - opt_i;
				}
				if (pd->kind == BCP_KEY) {
					int found = 0;
					L val = NIL;
					if (!bound_rest) {
						kw_start = opt_i;
						n_kw_args = n_extra - opt_i;
						bound_rest = 1;
					}
					if (n_kw_args > 0) {
						for (j = kw_start; j + 1 < n_extra; j += 2)
							if (extra[j] == pd->kw) {
								found = 1;
								val = extra[j + 1];
								break;
							}
					}
					if (!found)
						val = pd->has_init_code ? vm_run(UINT32_MAX, pd->init_pc) : pd->init_const;
					if (pd->is_special)
						bind_special(pd->var, val);
					else if (pd->boxed)
						vm_stk[arg_base + pd->slot] = cons(pd->var, val);
					else
						vm_stk[arg_base + pd->slot] = val;
					if (pd->svar != ABSENT) {
						L sv = BOOL(found);
						if (pd->svar_special)
							bind_special(pd->svar, sv);
						else if (pd->svar_boxed)
							vm_stk[arg_base + pd->svar_slot] = cons(pd->svar, sv);
						else
							vm_stk[arg_base + pd->svar_slot] = sv;
					}
				} else if (pd->kind == BCP_AUX) {
					L val = pd->has_init_code ? vm_run(UINT32_MAX, pd->init_pc) : pd->init_const;
					if (pd->is_special)
						bind_special(pd->var, val);
					else if (pd->boxed)
						vm_stk[arg_base + pd->slot] = cons(pd->var, val);
					else
						vm_stk[arg_base + pd->slot] = val;
				}
			}
		}
		if (p->has_rest && !bound_rest) {
			L rlist = NIL;
			uint32_t k;
			for (k = n_extra; k > opt_i; k--)
				rlist = cons(extra[k - 1], rlist);
			if (p->rest_special)
				bind_special(p->rest_var, rlist);
			else if (p->rest_boxed)
				vm_stk[arg_base + p->rest_slot] = cons(p->rest_var, rlist);
			else
				vm_stk[arg_base + p->rest_slot] = rlist;
			kw_start = opt_i;
			n_kw_args = n_extra - opt_i;
		} else if (p->has_key && !bound_rest) {
			kw_start = opt_i;
			n_kw_args = n_extra - opt_i;
		}
	}

	/* 3. Validate keyword args if any were passed */
	if (p->has_key && n_kw_args > 0) {
		if (!p->allow_other) {
			int has_aok = 0;
			for (j = kw_start; j + 1 < n_extra; j += 2)
				if (extra[j] == S_K_ALLOW_OTHER_KEYS) {
					has_aok = 1;
					break;
				}
			if (!has_aok) {
				for (j = kw_start; j < n_extra; j += 2) {
					L k = extra[j];
					int ok = 0;
					for (i = 0; i < p->nparams; i++)
						if (p->params[i].kind == BCP_KEY && p->params[i].kw == k) {
							ok = 1;
							break;
						}
					if (!ok) {
						if (req_vals != req_buf) free(req_vals);
						if (extra != extra_buf) free(extra);
						ctil_error(call_form, "unknown keyword argument %s",
							   SYMBOLP(k) ? SYM_NAME(k) : "?");
					}
				}
			}
		}
		if (n_kw_args & 1u) {
			if (req_vals != req_buf) free(req_vals);
			if (extra != extra_buf) free(extra);
			ctil_error(call_form, "odd number of keyword arguments");
		}
	}

	if (req_vals != req_buf)
		free(req_vals);
	if (extra != extra_buf)
		free(extra);

	vm_frames[vm_csp - 1].pc = p->body_pc;

	/* 4. Check declared parameter types */
	for (i = 0; i < p->ntchecks; i++) {
		bc_tcheck *tc = &p->tchecks[i];
		L val = tc->is_special ? SYM_VALUE(tc->var)
				       : tc->boxed ? CDR(vm_stk[arg_base + tc->slot]) : vm_stk[arg_base + tc->slot];
		if (!val_has_type(val, tc->type, call_form)) {
			char fn_buf[128], par_buf[128], val_buf[256], ty_buf[256];
			L fn_nm = FN_NAME(fn);
			snprintf(fn_buf, sizeof fn_buf, "%s",
				 (fn_nm != ABSENT && fn_nm != NIL) ? print_to_string(fn_nm, 1) : "<lambda>");
			snprintf(par_buf, sizeof par_buf, "%s", print_to_string(tc->var, 1));
			snprintf(val_buf, sizeof val_buf, "%s", print_to_string(val, 1));
			snprintf(ty_buf, sizeof ty_buf, "%s", print_to_string(tc->type, 1));
			ctil_error(call_form, "%s: parameter %s is %s, not of declared type %s", fn_buf, par_buf,
				   val_buf, ty_buf);
		}
	}
}

/* Build estk list from vm_stk[arg_base .. arg_base + argc - 1] for C primitives / natives / fallback */
static inline L vm_args_to_estk(uint32_t arg_base, uint32_t argc)
{
	L head = NIL;
	uint32_t i;
	for (i = argc; i > 0; i--)
		head = estk_cons(vm_stk[arg_base + i - 1], head);
	return head;
}

static L vm_run(uint32_t stop_csp, uint32_t sub_start_pc)
{
	bc_frame *fr;
	bc_proto *pr;
	bc_ins *code, *ip;
	L *fp;
	uint32_t vsp;
	bc_ins ins;

#if (defined(__GNUC__) || defined(__clang__)) && !defined(__xspe_cc__)
#define BC_THREADED 1
	static const void *const dispatch_tab[] = {
	    [OP_NOP] = &&L_OP_NOP,
	    [OP_CONST] = &&L_OP_CONST,
	    [OP_NIL] = &&L_OP_NIL,
	    [OP_T] = &&L_OP_T,
	    [OP_POP] = &&L_OP_POP,
	    [OP_DUP] = &&L_OP_DUP,
	    [OP_GET_LOCAL] = &&L_OP_GET_LOCAL,
	    [OP_SET_LOCAL] = &&L_OP_SET_LOCAL,
	    [OP_SET_LOCAL_POP] = &&L_OP_SET_LOCAL_POP,
	    [OP_BOX_LOCAL] = &&L_OP_BOX_LOCAL,
	    [OP_GET_BOX] = &&L_OP_GET_BOX,
	    [OP_SET_BOX] = &&L_OP_SET_BOX,
	    [OP_GET_UPVAL] = &&L_OP_GET_UPVAL,
	    [OP_SET_UPVAL] = &&L_OP_SET_UPVAL,
	    [OP_GET_GLOBAL] = &&L_OP_GET_GLOBAL,
	    [OP_SET_GLOBAL] = &&L_OP_SET_GLOBAL,
	    [OP_GET_FN] = &&L_OP_GET_FN,
	    [OP_SAVE_SP] = &&L_OP_SAVE_SP,
	    [OP_BIND_SPECIAL] = &&L_OP_BIND_SPECIAL,
	    [OP_UNBIND_SP] = &&L_OP_UNBIND_SP,
	    [OP_JMP] = &&L_OP_JMP,
	    [OP_JMP_NIL] = &&L_OP_JMP_NIL,
	    [OP_JMP_NOT_NIL] = &&L_OP_JMP_NOT_NIL,
	    [OP_RESET_SP] = &&L_OP_RESET_SP,
	    [OP_RESET_SP_KEEP] = &&L_OP_RESET_SP_KEEP,
	    [OP_RETURN] = &&L_OP_RETURN,
	    [OP_SUB_END] = &&L_OP_SUB_END,
	    [OP_CLR_MV] = &&L_OP_CLR_MV,
	    [OP_MV_UNPACK] = &&L_OP_MV_UNPACK,
	    [OP_MV_LIST] = &&L_OP_MV_LIST,
	    [OP_MV_SAVE] = &&L_OP_MV_SAVE,
	    [OP_MV_RESTORE] = &&L_OP_MV_RESTORE,
	    [OP_VALUES_N] = &&L_OP_VALUES_N,
	    [OP_CALL_SYM] = &&L_OP_CALL_SYM,
	    [OP_TAIL_CALL_SYM] = &&L_OP_TAIL_CALL_SYM,
	    [OP_CALL_LOCAL] = &&L_OP_CALL_LOCAL,
	    [OP_CALL_BOX] = &&L_OP_CALL_BOX,
	    [OP_CALL_UPVAL] = &&L_OP_CALL_UPVAL,
	    [OP_FUNCALL] = &&L_OP_FUNCALL,
	    [OP_MAKE_CLOSURE] = &&L_OP_MAKE_CLOSURE,
	    [OP_LOCAL_CAR] = &&L_OP_LOCAL_CAR,
	    [OP_LOCAL_CDR] = &&L_OP_LOCAL_CDR,
	    [OP_BOX_CAR] = &&L_OP_BOX_CAR,
	    [OP_BOX_CDR] = &&L_OP_BOX_CDR,
	    [OP_JMP_LOCAL_NIL] = &&L_OP_JMP_LOCAL_NIL,
	    [OP_JMP_LOCAL_NOT_NIL] = &&L_OP_JMP_LOCAL_NOT_NIL,
	    [OP_JMP_BOX_NIL] = &&L_OP_JMP_BOX_NIL,
	    [OP_JMP_BOX_NOT_NIL] = &&L_OP_JMP_BOX_NOT_NIL,
	    [OP_JMP_EQ_NIL] = &&L_OP_JMP_EQ_NIL,
	    [OP_JMP_CONSP_NIL] = &&L_OP_JMP_CONSP_NIL,
	    [OP_CAR] = &&L_OP_CAR,
	    [OP_CDR] = &&L_OP_CDR,
	    [OP_CAAR] = &&L_OP_CAAR,
	    [OP_CADR] = &&L_OP_CADR,
	    [OP_CDAR] = &&L_OP_CDAR,
	    [OP_CDDR] = &&L_OP_CDDR,
	    [OP_CADDR] = &&L_OP_CADDR,
	    [OP_CDDDR] = &&L_OP_CDDDR,
	    [OP_CADDDR] = &&L_OP_CADDDR,
	    [OP_ENDP] = &&L_OP_ENDP,
	    [OP_NULL] = &&L_OP_NULL,
	    [OP_CONSP] = &&L_OP_CONSP,
	    [OP_SYMBOLP] = &&L_OP_SYMBOLP,
	    [OP_INTEGERP] = &&L_OP_INTEGERP,
	    [OP_ATOM] = &&L_OP_ATOM,
	    [OP_LISTP] = &&L_OP_LISTP,
	    [OP_1P] = &&L_OP_1P,
	    [OP_1M] = &&L_OP_1M,
	    [OP_ZEROP] = &&L_OP_ZEROP,
	    [OP_CONS] = &&L_OP_CONS,
	    [OP_EQ] = &&L_OP_EQ,
	    [OP_EQL] = &&L_OP_EQL,
	    [OP_EQUAL] = &&L_OP_EQUAL,
	    [OP_ADD2] = &&L_OP_ADD2,
	    [OP_SUB2] = &&L_OP_SUB2,
	    [OP_MUL2] = &&L_OP_MUL2,
	    [OP_MIN2] = &&L_OP_MIN2,
	    [OP_MAX2] = &&L_OP_MAX2,
	    [OP_NUMEQ2] = &&L_OP_NUMEQ2,
	    [OP_LT2] = &&L_OP_LT2,
	    [OP_LE2] = &&L_OP_LE2,
	    [OP_GT2] = &&L_OP_GT2,
	    [OP_GE2] = &&L_OP_GE2,
	    [OP_LOGAND2] = &&L_OP_LOGAND2,
	    [OP_LOGIOR2] = &&L_OP_LOGIOR2,
	    [OP_LOGXOR2] = &&L_OP_LOGXOR2,
	    [OP_LOGNOT] = &&L_OP_LOGNOT,
	    [OP_LOGBITP] = &&L_OP_LOGBITP,
	    [OP_ASH2] = &&L_OP_ASH2,
	    [OP_LDB2] = &&L_OP_LDB2,
	    [OP_LDB3] = &&L_OP_LDB3,
	    [OP_DPB4] = &&L_OP_DPB4,
	    [OP_SVREF] = &&L_OP_SVREF,
	    [OP_SET_SVREF] = &&L_OP_SET_SVREF,
	    [OP_AREF] = &&L_OP_AREF,
	    [OP_SET_AREF] = &&L_OP_SET_AREF,
	    [OP_STRUCT_REF] = &&L_OP_STRUCT_REF,
	    [OP_STRUCT_SET] = &&L_OP_STRUCT_SET,
	    [OP_STRUCT_TYPEP] = &&L_OP_STRUCT_TYPEP,
	    [OP_STRING_EQ] = &&L_OP_STRING_EQ,
	    [OP_GETHASH2] = &&L_OP_GETHASH2,
	    [OP_GETHASH3] = &&L_OP_GETHASH3,
	    [OP_GETHASH2_1] = &&L_OP_GETHASH2_1,
	    [OP_GETHASH3_1] = &&L_OP_GETHASH3_1,
	    [OP_PUTHASH] = &&L_OP_PUTHASH,
	    [OP_SETF_GETHASH] = &&L_OP_SETF_GETHASH,
	    [OP_SETF_CAR] = &&L_OP_SETF_CAR,
	    [OP_SETF_CDR] = &&L_OP_SETF_CDR,
	    [OP_SETF_SVREF] = &&L_OP_SETF_SVREF,
	    [OP_MAKE_HASH] = &&L_OP_MAKE_HASH,
	    [OP_MAKE_HASH_TEST] = &&L_OP_MAKE_HASH_TEST,
	    [OP_NTH] = &&L_OP_NTH,
	    [OP_LENGTH] = &&L_OP_LENGTH,
	    [OP_REVERSE] = &&L_OP_REVERSE,
	    [OP_NREVERSE] = &&L_OP_NREVERSE,
	    [OP_MEMBER2] = &&L_OP_MEMBER2,
	    [OP_ASSOC2] = &&L_OP_ASSOC2,
	    [OP_GETF2] = &&L_OP_GETF2,
	    [OP_GETF3] = &&L_OP_GETF3,
	    [OP_LIST_N] = &&L_OP_LIST_N,
	    [OP_APPEND2] = &&L_OP_APPEND2,
	    [OP_CHECK_THE] = &&L_OP_CHECK_THE,
	    [OP_CATCH] = &&L_OP_CATCH,
	    [OP_THROW] = &&L_OP_THROW,
	    [OP_UNWIND_PROTECT] = &&L_OP_UNWIND_PROTECT,
	    [OP_LTV] = &&L_OP_LTV,
	    [OP_ERR_IF] = &&L_OP_ERR_IF,
	    [OP_ERR_CONST] = &&L_OP_ERR_CONST,
	};
#define VM_DISPATCH() do { ins = *ip++; goto *dispatch_tab[ins.op]; } while (0)
#define VM_CASE(name) L_##name:
#else
#define BC_THREADED 0
#define VM_DISPATCH() break
#define VM_CASE(name) case name:
#endif

#define VM_CUR_PC() ((uint32_t)(ip - code))
#define VM_CUR_FORM() (pr->forms[(uint32_t)(ip - code) - 1])
#define VM_CLR_MV() do { if (mv_set) mv_set = 0; } while (0)
#define VM_BACK_EDGE(_target)                                                                                          \
	do {                                                                                                           \
		if (ctil_cut_due && (_target) < (uint32_t)(ip - code)) {                                               \
			int _ms = mv_set;                                                                              \
			L _ml = mv_list;                                                                               \
			fr->pc = (_target);                                                                            \
			vm_vsp = vsp;                                                                                  \
			gc_collect();                                                                                  \
			mv_set = _ms;                                                                                  \
			mv_list = _ml;                                                                                 \
		}                                                                                                      \
	} while (0)

#define VM_LOAD_FRAME()                                \
	do {                                           \
		fr = &vm_frames[vm_csp - 1];           \
		pr = &bc_protos[fr->proto_id];         \
		code = pr->code;                       \
		fp = &vm_stk[fr->fp];                  \
		ip = code + fr->pc;                    \
		vsp = vm_vsp;                          \
	} while (0)

#define VM_ENTER_FAST(_fn, _fnm, _pid, _np, _arg_base, _argc)                                                          \
	do {                                                                                                           \
		uint32_t _z;                                                                                           \
		if (_arg_base + _np->nframeslots + 256 >= BC_STK_SIZE || vm_csp >= BC_MAX_FRAMES)                      \
			ctil_error(_cform, "evaluator stack overflow");                                                \
		fr->pc = VM_CUR_PC();                                                                                  \
		{                                                                                                      \
			bc_frame *_nfr = &vm_frames[vm_csp++];                                                         \
			_nfr->proto_id = _pid;                                                                         \
			_nfr->pc = _np->body_pc;                                                                       \
			_nfr->fp = _arg_base;                                                                          \
			_nfr->sp_mark = sp;                                                                            \
			_nfr->fn = _fn;                                                                                \
			_nfr->save_pkg = code_pkg;                                                                     \
			_nfr->save_cur_form = ctil_cur_form;                                                           \
			_nfr->save_pn = prof_n;                                                                        \
			bc_set_cur(_cform);                                                                            \
			code_pkg = FN_PKG(_fn);                                                                        \
			if (prof_on && _fnm != ABSENT && SYMBOLP(_fnm) && _fnm != NIL && prof_n < PROF_DEPTH)          \
				prof_stack[prof_n++] = _fnm;                                                           \
		}                                                                                                      \
		for (_z = _argc; _z < _np->nframeslots; _z++)                                                          \
			vm_stk[_arg_base + _z] = NIL;                                                                  \
		if (_np->fast_entry == 2 || _np->fast_entry == 4) {                                                    \
			L _e = FN_ENV(_fn);                                                                            \
			uint32_t _u;                                                                                   \
			for (_u = 0; _u < _np->nupvals; _u++, _e = CDR(_e))                                            \
				vm_stk[_arg_base + _np->upval_base + _u] = CAR(_e);                                    \
		}                                                                                                      \
		if (_np->fast_entry == 3 || _np->fast_entry == 4) {                                                    \
			uint32_t _u;                                                                                   \
			for (_u = _argc; _u < _np->nparams; _u++)                                                      \
				vm_stk[_arg_base + _np->params[_u].slot] = _np->params[_u].init_const;                 \
		}                                                                                                      \
		vm_vsp = _arg_base + _np->nframeslots;                                                                 \
		VM_LOAD_FRAME();                                                                                       \
	} while (0)

#define VM_CALL_FN(fn_val, argc_val, call_form_val)                                                                    \
	do {                                                                                                           \
		L _fn = (fn_val);                                                                                      \
		uint32_t _argc = (argc_val);                                                                           \
		uint32_t _arg_base = vsp - _argc;                                                                      \
		L _cform = (call_form_val);                                                                            \
		if (KIND(_fn) == K_FN) {                                                                               \
			L _fnm = FN_NAME(_fn);                                                                         \
			if (_fnm != ABSENT && SYMBOLP(_fnm) && (SYM_FLAGS(_fnm) & SF_NATIVE)) {                        \
				int _vals;                                                                             \
				native_fn _nf = native_of(_fn, &_vals);                                                \
				if (_nf) {                                                                             \
					L _stk = estk_top, _al, _r;                                                    \
					L _sc = cur_call_form;                                                         \
					L _sf = ctil_cur_form;                                                         \
					fr->pc = VM_CUR_PC();                                                          \
					vm_vsp = _arg_base;                                                            \
					_al = vm_args_to_estk(_arg_base, _argc);                                       \
					cur_call_form = _cform != ABSENT ? _cform : _fn;                               \
					bc_set_cur(_cform);                                                            \
					if (prof_on) {                                                                 \
						int _pn = prof_n;                                                      \
						if (_pn < PROF_DEPTH) {                                                \
							prof_stack[_pn] = _fnm;                                        \
							prof_n = _pn + 1;                                              \
						}                                                                      \
						_r = _nf(_fn, _al, cur_call_form);                                     \
						prof_n = _pn;                                                          \
					} else                                                                         \
						_r = _nf(_fn, _al, cur_call_form);                                     \
					if (!_vals)                                                                    \
						VM_CLR_MV();                                                           \
					estk_release(_stk);                                                            \
					cur_call_form = _sc;                                                           \
					ctil_cur_form = _sf;                                                           \
					if (ctil_cut_due) {                                                            \
						int _ms = mv_set;                                                      \
						L _ml = mv_list;                                                       \
						_r = gc_cut(_r);                                                       \
						mv_set = _ms;                                                          \
						mv_list = _ml;                                                         \
					}                                                                              \
					vm_stk[_arg_base] = _r;                                                        \
					vsp = vm_vsp = _arg_base + 1;                                                  \
					break;                                                                         \
				}                                                                                      \
			}                                                                                              \
			{                                                                                              \
				uint32_t _pid = FN_BC(_fn);                                                            \
				if (_pid != 0 && _pid != BC_UNCOMPILABLE && bc_protos[_pid].epoch == g_eval_epoch) {   \
					bc_proto *_np = &bc_protos[_pid];                                              \
					if ((_np->fast_entry == 1 || _np->fast_entry == 2) ||                          \
					    ((_np->fast_entry == 3 || _np->fast_entry == 4) &&                         \
					     (_argc == _np->nreq ||                                                    \
					      (!_np->has_key && _argc > _np->nreq && _argc <= _np->nparams)))) {       \
						if ((_np->fast_entry == 1 || _np->fast_entry == 2) &&                  \
						    _argc != _np->nreq)                                                \
							ctil_error(_cform != ABSENT ? _cform : _fn,                    \
								   _argc < _np->nreq ? "too few arguments"             \
										     : "too many arguments");          \
						VM_ENTER_FAST(_fn, _fnm, _pid, _np, _arg_base, _argc);                 \
						break;                                                                 \
					}                                                                              \
					fr->pc = VM_CUR_PC();                                                          \
					vm_vsp = vsp;                                                                  \
					vm_enter_slow(_fn, _pid, _arg_base, _argc, _cform != ABSENT ? _cform : _fn, 1);\
					VM_LOAD_FRAME();                                                               \
					break;                                                                         \
				}                                                                                      \
				fr->pc = VM_CUR_PC();                                                                  \
				vm_vsp = vsp;                                                                          \
				_pid = bc_get_or_compile(_fn);                                                         \
				if (_pid != BC_UNCOMPILABLE) {                                                         \
					bc_proto *_np = &bc_protos[_pid];                                              \
					if ((_np->fast_entry == 1 || _np->fast_entry == 2) ||                          \
					    ((_np->fast_entry == 3 || _np->fast_entry == 4) &&                         \
					     (_argc == _np->nreq ||                                                    \
					      (!_np->has_key && _argc > _np->nreq && _argc <= _np->nparams)))) {       \
						if ((_np->fast_entry == 1 || _np->fast_entry == 2) &&                  \
						    _argc != _np->nreq)                                                \
							ctil_error(_cform != ABSENT ? _cform : _fn,                    \
								   _argc < _np->nreq ? "too few arguments"             \
										     : "too many arguments");          \
						VM_ENTER_FAST(_fn, _fnm, _pid, _np, _arg_base, _argc);                 \
						break;                                                                 \
					}                                                                              \
					vm_enter_slow(_fn, _pid, _arg_base, _argc, _cform != ABSENT ? _cform : _fn, 1);\
					VM_LOAD_FRAME();                                                               \
					break;                                                                         \
				}                                                                                      \
				{                                                                                      \
					L _stk = estk_top, _al, _r, _sc = cur_call_form;                               \
					vm_vsp = _arg_base;                                                            \
					_al = vm_args_to_estk(_arg_base, _argc);                                       \
					cur_call_form = _cform != ABSENT ? _cform : _fn;                               \
					_r = apply_fn(_fn, _al);                                                       \
					estk_release(_stk);                                                            \
					cur_call_form = _sc;                                                           \
					vm_stk[_arg_base] = _r;                                                        \
					vsp = vm_vsp = _arg_base + 1;                                                  \
					VM_LOAD_FRAME();                                                               \
					break;                                                                         \
				}                                                                                      \
			}                                                                                              \
		} else if (KIND(_fn) == K_PRIM) {                                                                      \
			L _stk = estk_top, _al, _r, _sc = cur_call_form, _sf = ctil_cur_form;                          \
			if ((int)_argc < PRIM_MIN(_fn) || (PRIM_MAX(_fn) >= 0 && (int)_argc > PRIM_MAX(_fn)))          \
				ctil_error(_cform, "%s: wrong number of arguments (%u)", PRIM_NAME(_fn), _argc);       \
			fr->pc = VM_CUR_PC();                                                                          \
			vm_vsp = _arg_base;                                                                            \
			_al = vm_args_to_estk(_arg_base, _argc);                                                       \
			cur_call_form = _cform;                                                                        \
			bc_set_cur(_cform);                                                                            \
			VM_CLR_MV();                                                                                   \
			_r = phase_end(PRIM_FN(_fn)(_al, _cform));                                                     \
			estk_release(_stk);                                                                            \
			cur_call_form = _sc;                                                                           \
			ctil_cur_form = _sf;                                                                           \
			vm_stk[_arg_base] = _r;                                                                        \
			vsp = vm_vsp = _arg_base + 1;                                                                  \
			break;                                                                                         \
		} else {                                                                                               \
			ctil_error(_fn, "not a function");                                                             \
		}                                                                                                      \
	} while (0)

	VM_LOAD_FRAME();
	if (sub_start_pc != UINT32_MAX)
		ip = code + sub_start_pc;

#if BC_THREADED
	VM_DISPATCH();
#else
	for (;;) {
		ins = *ip++;
		switch (ins.op) {
#endif
		VM_CASE(OP_NOP)
			VM_DISPATCH();
		VM_CASE(OP_CONST)
			vm_stk[vsp++] = ins.c;
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_NIL)
			vm_stk[vsp++] = NIL;
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_T)
			vm_stk[vsp++] = T;
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_POP)
			vsp--;
			VM_DISPATCH();
		VM_CASE(OP_DUP)
			vm_stk[vsp] = vm_stk[vsp - 1];
			vsp++;
			VM_DISPATCH();
		VM_CASE(OP_GET_LOCAL)
			vm_stk[vsp++] = fp[ins.b];
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_SET_LOCAL)
			fp[ins.b] = vm_stk[vsp - 1];
			VM_DISPATCH();
		VM_CASE(OP_SET_LOCAL_POP)
			fp[ins.b] = vm_stk[--vsp];
			VM_DISPATCH();
		VM_CASE(OP_BOX_LOCAL)
			vm_vsp = vsp;
			fp[ins.b] = cons(ins.c, vm_stk[vsp - 1]);
			vsp--;
			VM_DISPATCH();
		VM_CASE(OP_GET_BOX)
			vm_stk[vsp++] = CDR(fp[ins.b]);
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_SET_BOX)
			CDR(fp[ins.b]) = vm_stk[vsp - 1];
			VM_DISPATCH();
		VM_CASE(OP_GET_UPVAL)
			vm_stk[vsp++] = CDR(fp[pr->upval_base + ins.b]);
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_SET_UPVAL)
			CDR(fp[pr->upval_base + ins.b]) = vm_stk[vsp - 1];
			VM_DISPATCH();
		VM_CASE(OP_GET_GLOBAL)
			VM_CLR_MV();
			if (!(SYM_FLAGS(ins.c) & SF_BOUND)) {
				L f = VM_CUR_FORM();
				ctil_error(f != ABSENT ? f : ins.c, "unbound variable");
			}
			vm_stk[vsp++] = SYM_VALUE(ins.c);
			VM_DISPATCH();
		VM_CASE(OP_SET_GLOBAL)
			if (SYM_FLAGS(ins.c) & SF_CONST)
				ctil_error(VM_CUR_FORM(), "cannot set constant %s", SYM_NAME(ins.c));
			SYM_VALUE(ins.c) = vm_stk[vsp - 1];
			SYM_FLAGS(ins.c) |= SF_BOUND;
			VM_DISPATCH();
		VM_CASE(OP_GET_FN)
			VM_CLR_MV();
			if ((SYM_FLAGS(ins.c) & SF_FBOUND) && !(SYM_FLAGS(ins.c) & SF_MACRO))
				vm_stk[vsp++] = SYM_FN(ins.c);
			else
				ctil_error(VM_CUR_FORM(), "undefined function %s", SYM_NAME(ins.c));
			VM_DISPATCH();
		VM_CASE(OP_SAVE_SP)
			fp[ins.b] = ctil_imm_encode((int64_t)sp);
			VM_DISPATCH();
		VM_CASE(OP_BIND_SPECIAL)
			bind_special(ins.c, vm_stk[--vsp]);
			VM_DISPATCH();
		VM_CASE(OP_UNBIND_SP)
			unbind_to((size_t)ctil_imm_decode(fp[ins.b]));
			VM_DISPATCH();
		VM_CASE(OP_JMP)
			VM_BACK_EDGE(ins.c);
			ip = code + ins.c;
			VM_DISPATCH();
		VM_CASE(OP_JMP_NIL)
			if (vm_stk[--vsp] == NIL) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		VM_CASE(OP_JMP_NOT_NIL)
			if (vm_stk[--vsp] != NIL) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		VM_CASE(OP_RESET_SP)
			vsp = fr->fp + pr->nframeslots + ins.b;
			VM_DISPATCH();
		VM_CASE(OP_RESET_SP_KEEP) {
			L v = vm_stk[vsp - 1];
			vsp = fr->fp + pr->nframeslots + ins.b;
			vm_stk[vsp++] = v;
			VM_DISPATCH();
		}
		VM_CASE(OP_CLR_MV)
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_RETURN) {
			L r = vm_stk[vsp - 1];
			int ms = mv_set;
			L ml = mv_list;
			uint32_t ret_fp = fr->fp;
			if (sp != fr->sp_mark)
				unbind_to(fr->sp_mark);
			code_pkg = fr->save_pkg;
			ctil_cur_form = fr->save_cur_form;
			if (prof_on)
				prof_n = fr->save_pn;
			vm_csp--;
			vm_vsp = ret_fp;
			if (ms) {
				mv_set = ms;
				mv_list = ml;
			}
			if (ctil_cut_due) {
				r = gc_cut(r);
				mv_set = ms;
				mv_list = ml;
			}
			if (vm_csp == stop_csp)
				return r;
			vm_stk[ret_fp] = r;
			vm_vsp = ret_fp + 1;
			VM_LOAD_FRAME();
			VM_DISPATCH();
		}
		VM_CASE(OP_SUB_END) {
			L r = vm_stk[--vsp];
			vm_vsp = vsp;
			return r;
		}
		VM_CASE(OP_MV_UNPACK) {
			L primary = vm_stk[--vsp];
			uint32_t nv = ins.a;
			L vals = mv_set ? mv_list : NIL;
			int ms = mv_set;
			uint32_t k;
			VM_CLR_MV();
			if (nv > 0) {
				L tmp[32];
				if (ms) {
					for (k = 0; k < nv; k++) {
						tmp[k] = CONSP(vals) ? CAR(vals) : NIL;
						vals = CONSP(vals) ? CDR(vals) : NIL;
					}
				} else {
					tmp[0] = primary;
					for (k = 1; k < nv; k++)
						tmp[k] = NIL;
				}
				for (k = nv; k > 0; k--)
					vm_stk[vsp++] = tmp[k - 1];
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_MV_LIST) {
			L r = vm_stk[vsp - 1];
			vm_vsp = vsp;
			if (mv_set) {
				vm_stk[vsp - 1] = mv_list;
				mv_set = 0;
			} else {
				vm_stk[vsp - 1] = cons(r, NIL);
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_MV_SAVE)
			if (vm_mv_sp >= BC_MAX_MV_SAVE)
				ctil_error(ABSENT, "multiple-value-prog1 nesting overflow");
			vm_mv_saved_set[vm_mv_sp] = mv_set;
			vm_mv_saved_list[vm_mv_sp] = mv_list;
			vm_mv_sp++;
			VM_DISPATCH();
		VM_CASE(OP_MV_RESTORE)
			vm_mv_sp--;
			mv_set = vm_mv_saved_set[vm_mv_sp];
			mv_list = vm_mv_saved_list[vm_mv_sp];
			VM_DISPATCH();
		VM_CASE(OP_VALUES_N) {
			uint32_t n = ins.a;
			L list = NIL;
			uint32_t k;
			vm_vsp = vsp;
			for (k = 0; k < n; k++)
				list = cons(vm_stk[vsp - 1 - k], list);
			vsp -= n;
			vm_stk[vsp++] = call_values(list);
			VM_DISPATCH();
		}
		VM_CASE(OP_CALL_SYM) {
			L sym = ins.c;
			unsigned fl = SYM_FLAGS(sym);
			if (!(fl & SF_FBOUND) || (fl & SF_MACRO))
				ctil_error(VM_CUR_FORM(), "undefined function %s", SYM_NAME(sym));
			VM_CALL_FN(SYM_FN(sym), ins.a, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_TAIL_CALL_SYM) {
			L sym = ins.c;
			unsigned fl = SYM_FLAGS(sym);
			if (!(fl & SF_FBOUND) || (fl & SF_MACRO))
				ctil_error(VM_CUR_FORM(), "undefined function %s", SYM_NAME(sym));
			{
				L fn = SYM_FN(sym);
				uint32_t argc = ins.a;
				if (!prof_on && !ctil_cut_due && sp == fr->sp_mark && KIND(fn) == K_FN) {
					L fnm = FN_NAME(fn);
					if (!(fnm != ABSENT && SYMBOLP(fnm) && (SYM_FLAGS(fnm) & SF_NATIVE))) {
						uint32_t pid = FN_BC(fn);
						if (pid != 0 && pid != BC_UNCOMPILABLE &&
						    bc_protos[pid].epoch == g_eval_epoch) {
							bc_proto *np = &bc_protos[pid];
							if (((np->fast_entry == 1 || np->fast_entry == 2) &&
							     argc == np->nreq) ||
							    ((np->fast_entry == 3 || np->fast_entry == 4) &&
							     (argc == np->nreq ||
							      (!np->has_key && argc > np->nreq &&
							       argc <= np->nparams)))) {
							    if (fr->fp + np->nframeslots + 256 < BC_STK_SIZE) {
								uint32_t base = fr->fp, src = vsp - argc, z;
								if (src != base) {
									for (z = 0; z < argc; z++)
										vm_stk[base + z] = vm_stk[src + z];
								}
								for (z = argc; z < np->nframeslots; z++)
									vm_stk[base + z] = NIL;
								if (np->fast_entry == 2 || np->fast_entry == 4) {
									L e = FN_ENV(fn);
									uint32_t u;
									for (u = 0; u < np->nupvals; u++, e = CDR(e))
										vm_stk[base + np->upval_base + u] = CAR(e);
								}
								if (np->fast_entry == 3 || np->fast_entry == 4) {
									uint32_t u;
									for (u = argc; u < np->nparams; u++)
										vm_stk[base + np->params[u].slot] =
										    np->params[u].init_const;
								}
								fr->proto_id = pid;
								fr->pc = np->body_pc;
								fr->fn = fn;
								code_pkg = FN_PKG(fn);
								vm_vsp = base + np->nframeslots;
								VM_LOAD_FRAME();
								VM_DISPATCH();
							    }
							}
						}
					}
				}
				VM_CALL_FN(fn, argc, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_CALL_LOCAL) {
			L fn = fp[ins.b];
			VM_CALL_FN(fn, ins.a, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_CALL_BOX) {
			L fn = CDR(fp[ins.b]);
			VM_CALL_FN(fn, ins.a, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_CALL_UPVAL) {
			L fn = CDR(fp[pr->upval_base + ins.b]);
			VM_CALL_FN(fn, ins.a, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_FUNCALL) {
			uint32_t argc = ins.a;
			L fn = vm_stk[vsp - 1 - argc];
			L cform = VM_CUR_FORM();
			if (SYMBOLP(fn)) {
				if (!(SYM_FLAGS(fn) & SF_FBOUND) || (SYM_FLAGS(fn) & SF_MACRO))
					ctil_error(cform, "undefined function %s", SYM_NAME(fn));
				fn = SYM_FN(fn);
			}
			if (argc > 0)
				memmove(&vm_stk[vsp - 1 - argc], &vm_stk[vsp - argc], argc * sizeof(L));
			vsp--;
			VM_CALL_FN(fn, argc, cform);
			VM_DISPATCH();
		}
		VM_CASE(OP_MAKE_CLOSURE) {
			bc_closure_desc *d = &pr->closures[ins.b];
			L env = closed_env, fenv = d->macro_fenv, clo, sf = ctil_cur_form;
			uint32_t k;
			int has_var_cap = 0;
			vm_vsp = vsp;
			bc_set_cur(VM_CUR_FORM());
			if (d->ncaps > 0) {
				for (k = d->ncaps; k > 0; k--) {
					uint16_t cs = d->cap_slots[k - 1];
					uint16_t rs = (cs & 0x8000u) ? (uint16_t)(pr->upval_base + (cs & 0x7FFFu)) : cs;
					if (d->cap_is_fn[k - 1]) {
						fenv = cons(fp[rs], fenv);
					} else {
						if (!has_var_cap) {
							env = NIL;
							has_var_cap = 1;
						}
						env = cons(fp[rs], env);
					}
				}
			}
			clo = obj_new(K_FN);
			if (ctil_cur_form != ABSENT) {
				OBJ_FILE(clo) = OBJ_FILE(ctil_cur_form);
				OBJ_LINE(clo) = OBJ_LINE(ctil_cur_form);
			}
			ctil_cur_form = sf;
			FN_PKG(clo) = d->pkg;
			FN_NAME(clo) = d->name;
			FN_PARAMS(clo) = d->params;
			FN_BODY(clo) = d->body;
			FN_ENV(clo) = env;
			FN_FENV(clo) = fenv;
			FN_BC(clo) = d->sub_proto_id;
			vm_stk[vsp++] = clo;
			VM_CLR_MV();
			VM_DISPATCH();
		}
		/* ---- Fused Local / Branch Superinstructions ---- */
		VM_CASE(OP_LOCAL_CAR) {
			L x = fp[ins.b];
			VM_CLR_MV();
			if (CONSP(x))
				vm_stk[vsp++] = CAR(x);
			else if (x == NIL)
				vm_stk[vsp++] = NIL;
			else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "CAR of non-list");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LOCAL_CDR) {
			L x = fp[ins.b];
			VM_CLR_MV();
			if (CONSP(x))
				vm_stk[vsp++] = CDR(x);
			else if (x == NIL)
				vm_stk[vsp++] = NIL;
			else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "CDR of non-list");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_BOX_CAR) {
			L x = CDR(fp[ins.b]);
			VM_CLR_MV();
			if (CONSP(x))
				vm_stk[vsp++] = CAR(x);
			else if (x == NIL)
				vm_stk[vsp++] = NIL;
			else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "CAR of non-list");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_BOX_CDR) {
			L x = CDR(fp[ins.b]);
			VM_CLR_MV();
			if (CONSP(x))
				vm_stk[vsp++] = CDR(x);
			else if (x == NIL)
				vm_stk[vsp++] = NIL;
			else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "CDR of non-list");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_JMP_LOCAL_NIL)
			if (fp[ins.b] == NIL) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		VM_CASE(OP_JMP_LOCAL_NOT_NIL)
			if (fp[ins.b] != NIL) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		VM_CASE(OP_JMP_BOX_NIL)
			if (CDR(fp[ins.b]) == NIL) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		VM_CASE(OP_JMP_BOX_NOT_NIL)
			if (CDR(fp[ins.b]) != NIL) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		VM_CASE(OP_JMP_EQ_NIL) {
			L b = vm_stk[--vsp], a = vm_stk[--vsp];
			int same;
			if (a == b)
				same = 1;
			else if (IMMP(a) || IMMP(b))
				same = 0;
			else
				same = (H_KIND(a) == K_INT && H_KIND(b) == K_INT &&
					iv_eq(g_objs.i.v[H_IDX(a)], g_objs.i.v[H_IDX(b)])) ||
				       (H_KIND(a) == K_CHR && H_KIND(b) == K_CHR && CHR_CODE(a) == CHR_CODE(b));
			if (!same) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_JMP_CONSP_NIL)
			if (!CONSP(vm_stk[--vsp])) {
				VM_BACK_EDGE(ins.c);
				ip = code + ins.c;
			}
			VM_DISPATCH();
		/* ---- Inline Builtin Opcodes ---- */
		VM_CASE(OP_CAR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (CONSP(x))
				vm_stk[vsp - 1] = CAR(x);
			else if (x != NIL) {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "CAR of non-list");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_CDR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (CONSP(x))
				vm_stk[vsp - 1] = CDR(x);
			else if (x != NIL) {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "CDR of non-list");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_CAAR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CAR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(x));
			vm_stk[vsp - 1] = CONSP(x) ? CAR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_CADR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			vm_stk[vsp - 1] = CONSP(x) ? CAR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_CDAR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CAR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(x));
			vm_stk[vsp - 1] = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_CDDR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			vm_stk[vsp - 1] = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_CADDR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			vm_stk[vsp - 1] = CONSP(x) ? CAR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_CDDDR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			vm_stk[vsp - 1] = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_CADDDR) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			x = CONSP(x) ? CDR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), cdr(x));
			vm_stk[vsp - 1] = CONSP(x) ? CAR(x) : x == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(x));
			VM_DISPATCH();
		}
		VM_CASE(OP_ENDP) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (x == NIL)
				vm_stk[vsp - 1] = T;
			else if (CONSP(x))
				vm_stk[vsp - 1] = NIL;
			else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "%s is not a list", print_to_string(x, 1));
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_NULL)
			vm_stk[vsp - 1] = BOOL(vm_stk[vsp - 1] == NIL);
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_CONSP)
			vm_stk[vsp - 1] = BOOL(CONSP(vm_stk[vsp - 1]));
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_SYMBOLP)
			vm_stk[vsp - 1] = BOOL(SYMBOLP(vm_stk[vsp - 1]));
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_INTEGERP)
			vm_stk[vsp - 1] = BOOL(INTP(vm_stk[vsp - 1]));
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_ATOM)
			vm_stk[vsp - 1] = BOOL(!CONSP(vm_stk[vsp - 1]));
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_LISTP)
			vm_stk[vsp - 1] = BOOL(LISTP(vm_stk[vsp - 1]));
			VM_CLR_MV();
			VM_DISPATCH();
		VM_CASE(OP_1P) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(x) && x != 0xFFFFFFFFu)
				vm_stk[vsp - 1] = x + 1u;
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_arith2(0, x, ctil_imm_encode(1), VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_1M) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(x) && x != CTIL_IMM_BIT)
				vm_stk[vsp - 1] = x - 1u;
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_arith2(1, x, ctil_imm_encode(1), VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_ZEROP) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(x))
				vm_stk[vsp - 1] = BOOL(x == CTIL_IMM_BIT);
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = BOOL(btil_num_cmp(x, CTIL_IMM_BIT, VM_CUR_FORM()) == 0);
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_CONS) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1], sf = ctil_cur_form;
			vm_vsp = vsp;
			VM_CLR_MV();
			bc_set_cur(VM_CUR_FORM());
			vm_stk[vsp - 1] = cons(a, b);
			ctil_cur_form = sf;
			VM_DISPATCH();
		}
		VM_CASE(OP_EQ) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (a == b)
				vm_stk[vsp - 1] = T;
			else if (IMMP(a) || IMMP(b))
				vm_stk[vsp - 1] = NIL;
			else
				vm_stk[vsp - 1] = BOOL(
				    (H_KIND(a) == K_INT && H_KIND(b) == K_INT &&
				     iv_eq(g_objs.i.v[H_IDX(a)], g_objs.i.v[H_IDX(b)])) ||
				    (H_KIND(a) == K_CHR && H_KIND(b) == K_CHR && CHR_CODE(a) == CHR_CODE(b)));
			VM_DISPATCH();
		}
		VM_CASE(OP_EQL) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (a == b)
				vm_stk[vsp - 1] = T;
			else if (IMMP(a) || IMMP(b))
				vm_stk[vsp - 1] = NIL;
			else
				vm_stk[vsp - 1] = BOOL(eql(a, b));
			VM_DISPATCH();
		}
		VM_CASE(OP_EQUAL) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_stk[vsp - 1] = (a == b) ? T : BOOL(equal(a, b));
			VM_DISPATCH();
		}
		VM_CASE(OP_ADD2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b)) {
				uint32_t s = (a & CTIL_HANDLE_MASK) + (b & CTIL_HANDLE_MASK);
				if (s <= CTIL_HANDLE_MASK)
					vm_stk[vsp - 1] = CTIL_IMM_BIT | s;
				else {
					vm_vsp = vsp;
					vm_stk[vsp - 1] = mk_int64((int64_t)s);
				}
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_arith2(0, a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_SUB2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b)) {
				if (a >= b)
					vm_stk[vsp - 1] = CTIL_IMM_BIT | (a - b);
				else {
					vm_vsp = vsp;
					vm_stk[vsp - 1] =
					    mk_int64((int64_t)(a & CTIL_HANDLE_MASK) - (int64_t)(b & CTIL_HANDLE_MASK));
				}
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_arith2(1, a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_MUL2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b)) {
				uint64_t p = (uint64_t)(a & CTIL_HANDLE_MASK) * (uint64_t)(b & CTIL_HANDLE_MASK);
				if (p <= (uint64_t)CTIL_HANDLE_MASK)
					vm_stk[vsp - 1] = CTIL_IMM_BIT | (uint32_t)p;
				else {
					vm_vsp = vsp;
					vm_stk[vsp - 1] = mk_int64((int64_t)p);
				}
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_arith2(2, a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_MIN2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = a <= b ? a : b;
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_min2(a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_MAX2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = a >= b ? a : b;
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_max2(a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_NUMEQ2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_stk[vsp - 1] = (IMMP(a) && IMMP(b)) ? BOOL(a == b)
							       : BOOL(btil_num_cmp(a, b, VM_CUR_FORM()) == 0);
			VM_DISPATCH();
		}
		VM_CASE(OP_LT2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_stk[vsp - 1] = (IMMP(a) && IMMP(b)) ? BOOL(a < b)
							       : BOOL(btil_num_cmp(a, b, VM_CUR_FORM()) == -1);
			VM_DISPATCH();
		}
		VM_CASE(OP_LE2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = BOOL(a <= b);
			else {
				int r = btil_num_cmp(a, b, VM_CUR_FORM());
				vm_stk[vsp - 1] = BOOL(r == -1 || r == 0);
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_GT2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_stk[vsp - 1] = (IMMP(a) && IMMP(b)) ? BOOL(a > b)
							       : BOOL(btil_num_cmp(a, b, VM_CUR_FORM()) == 1);
			VM_DISPATCH();
		}
		VM_CASE(OP_GE2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = BOOL(a >= b);
			else {
				int r = btil_num_cmp(a, b, VM_CUR_FORM());
				vm_stk[vsp - 1] = BOOL(r == 1 || r == 0);
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LOGAND2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = a & b;
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_logand2(a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LOGIOR2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = a | b;
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_logior2(a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LOGXOR2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b))
				vm_stk[vsp - 1] = CTIL_IMM_BIT | (a ^ b);
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_logxor2(a, b, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LOGNOT) {
			L a = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_lognot(a, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_LOGBITP) {
			L x = vm_stk[--vsp], n = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(n) && IMMP(x)) {
				uint32_t bit = n & CTIL_HANDLE_MASK;
				vm_stk[vsp - 1] = BOOL(bit < 31u && (((x & CTIL_HANDLE_MASK) >> bit) & 1u));
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_logbitp(n, x, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_ASH2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(a) && IMMP(b)) {
				uint32_t n = b & CTIL_HANDLE_MASK;
				if (n <= 31) {
					uint64_t r = (uint64_t)(a & CTIL_HANDLE_MASK) << n;
					if (r <= (uint64_t)CTIL_HANDLE_MASK) {
						vm_stk[vsp - 1] = CTIL_IMM_BIT | (uint32_t)r;
						VM_DISPATCH();
					}
				}
			}
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_ash2(a, b, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_LDB2) {
			L x = vm_stk[--vsp], bs = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (CONSP(bs)) {
				L sz_o = CAR(bs), pos_o = CDR(bs);
				if (IMMP(x) && IMMP(sz_o) && IMMP(pos_o)) {
					uint32_t size = sz_o & CTIL_HANDLE_MASK;
					uint32_t pos = pos_o & CTIL_HANDLE_MASK;
					if (size <= 31) {
						uint32_t v = pos >= 31 ? 0u : ((x & CTIL_HANDLE_MASK) >> pos);
						uint32_t m = size == 31 ? 0x7FFFFFFFu : ((1u << size) - 1u);
						vm_stk[vsp - 1] = CTIL_IMM_BIT | (v & m);
						VM_DISPATCH();
					}
				}
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_ldb3(sz_o, pos_o, x, VM_CUR_FORM());
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_ldb3(car(bs), cdr(bs), x, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LDB3) {
			L x = vm_stk[--vsp], pos_o = vm_stk[--vsp], sz_o = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(x) && IMMP(sz_o) && IMMP(pos_o)) {
				uint32_t size = sz_o & CTIL_HANDLE_MASK;
				uint32_t pos = pos_o & CTIL_HANDLE_MASK;
				if (size <= 31) {
					uint32_t v = pos >= 31 ? 0u : ((x & CTIL_HANDLE_MASK) >> pos);
					uint32_t m = size == 31 ? 0x7FFFFFFFu : ((1u << size) - 1u);
					vm_stk[vsp - 1] = CTIL_IMM_BIT | (v & m);
					VM_DISPATCH();
				}
			}
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_ldb3(sz_o, pos_o, x, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_DPB4) {
			L x = vm_stk[--vsp], pos_o = vm_stk[--vsp], sz_o = vm_stk[--vsp], nv_o = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(nv_o) && IMMP(x) && IMMP(sz_o) && IMMP(pos_o)) {
				uint32_t size = sz_o & CTIL_HANDLE_MASK;
				uint32_t pos = pos_o & CTIL_HANDLE_MASK;
				if (size + pos <= 31) {
					uint32_t m = size == 31 ? 0x7FFFFFFFu : ((1u << size) - 1u);
					uint32_t bits = ((nv_o & CTIL_HANDLE_MASK) & m) << pos;
					uint32_t res = ((x & CTIL_HANDLE_MASK) & ~(m << pos)) | bits;
					vm_stk[vsp - 1] = CTIL_IMM_BIT | res;
					VM_DISPATCH();
				}
			}
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_dpb4(nv_o, sz_o, pos_o, x, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_SVREF) {
			L idx = vm_stk[--vsp], v = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(v) == K_VEC && IMMP(idx) && (size_t)(idx & CTIL_HANDLE_MASK) < VEC_N(v))
				vm_stk[vsp - 1] = VEC_P(v)[idx & CTIL_HANDLE_MASK];
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_svref(v, idx, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_SET_SVREF) {
			L val = vm_stk[--vsp], idx = vm_stk[--vsp], v = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(v) == K_VEC && IMMP(idx) && (size_t)(idx & CTIL_HANDLE_MASK) < VEC_N(v)) {
				VEC_P(v)[idx & CTIL_HANDLE_MASK] = val;
				vm_stk[vsp - 1] = val;
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_set_svref(v, idx, val, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_AREF) {
			L idx = vm_stk[--vsp], v = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(v) == K_VEC && IMMP(idx) && (size_t)(idx & CTIL_HANDLE_MASK) < VEC_N(v))
				vm_stk[vsp - 1] = VEC_P(v)[idx & CTIL_HANDLE_MASK];
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_aref(v, idx, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_SET_AREF) {
			L val = vm_stk[--vsp], idx = vm_stk[--vsp], v = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(v) == K_VEC && IMMP(idx) && (size_t)(idx & CTIL_HANDLE_MASK) < VEC_N(v)) {
				VEC_P(v)[idx & CTIL_HANDLE_MASK] = val;
				vm_stk[vsp - 1] = val;
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_set_aref(v, idx, val, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_STRUCT_REF) {
			L idx = vm_stk[--vsp], ty = vm_stk[--vsp], o = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(o) == K_STRUCT && (ty == NIL || STRUCT_TYPE(o) == ty) && IMMP(idx))
				vm_stk[vsp - 1] = STRUCT_SLOTS(o)[idx & CTIL_HANDLE_MASK];
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_struct_ref(o, ty, idx, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_STRUCT_SET) {
			L val = vm_stk[--vsp], idx = vm_stk[--vsp], ty = vm_stk[--vsp], o = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(o) == K_STRUCT && (ty == NIL || STRUCT_TYPE(o) == ty) && IMMP(idx)) {
				STRUCT_SLOTS(o)[idx & CTIL_HANDLE_MASK] = val;
				vm_stk[vsp - 1] = val;
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_struct_set(o, ty, idx, val, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_STRUCT_TYPEP) {
			L ty = vm_stk[--vsp], o = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_stk[vsp - 1] = (KIND(o) == K_STRUCT && STRUCT_TYPE(o) == ty) ? T : btil_struct_typep(o, ty);
			VM_DISPATCH();
		}
		VM_CASE(OP_STRING_EQ) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_stk[vsp - 1] = btil_string_eq(a, b, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_GETHASH2) {
			L ht = vm_stk[--vsp], k = vm_stk[vsp - 1];
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_gethash(k, ht, NIL, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_GETHASH3) {
			L def = vm_stk[--vsp], ht = vm_stk[--vsp], k = vm_stk[vsp - 1];
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_gethash(k, ht, def, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_GETHASH2_1) {
			L ht = vm_stk[--vsp], k = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_gethash_one(k, ht, NIL, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_GETHASH3_1) {
			L def = vm_stk[--vsp], ht = vm_stk[--vsp], k = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_gethash_one(k, ht, def, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_PUTHASH) {
			L val = vm_stk[--vsp], ht = vm_stk[--vsp], k = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_puthash(k, ht, val, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_SETF_GETHASH) {
			L ht = vm_stk[--vsp], k = vm_stk[--vsp], val = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_puthash(k, ht, val, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_SETF_CAR) {
			L x = vm_stk[--vsp], val = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (CONSP(x)) {
				CAR(x) = val;
				vm_stk[vsp - 1] = val;
			} else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "RPLACA of non-cons");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_SETF_CDR) {
			L x = vm_stk[--vsp], val = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (CONSP(x)) {
				CDR(x) = val;
				vm_stk[vsp - 1] = val;
			} else {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(x, "RPLACD of non-cons");
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_SETF_SVREF) {
			L idx = vm_stk[--vsp], a = vm_stk[--vsp], val = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (KIND(a) == K_VEC && IMMP(idx)) {
				uint32_t i = idx & CTIL_HANDLE_MASK;
				if (i < VEC_N(a)) {
					VEC_P(a)[i] = val;
					vm_stk[vsp - 1] = val;
					VM_DISPATCH();
				}
			}
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_set_svref(a, idx, val, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_MAKE_HASH)
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp++] = mk_hash(1);
			VM_DISPATCH();
		VM_CASE(OP_MAKE_HASH_TEST) {
			L t = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_make_hash_test(t, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_NTH) {
			L l = vm_stk[--vsp], idx = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (IMMP(idx)) {
				uint32_t n = idx & CTIL_HANDLE_MASK;
				while (n-- > 0 && CONSP(l))
					l = CDR(l);
				vm_stk[vsp - 1] = CONSP(l) ? CAR(l) : l == NIL ? NIL : (bc_set_cur(VM_CUR_FORM()), car(l));
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_nth(idx, l, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_LENGTH) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (x == NIL)
				vm_stk[vsp - 1] = CTIL_IMM_BIT;
			else if (KIND(x) == K_VEC)
				vm_stk[vsp - 1] = CTIL_IMM_BIT | (uint32_t)VEC_N(x);
			else if (STRP(x))
				vm_stk[vsp - 1] = CTIL_IMM_BIT | (uint32_t)STR_N(x);
			else if (CONSP(x)) {
				uint32_t n = 0;
				L p = x;
				while (CONSP(p)) {
					n++;
					p = CDR(p);
				}
				if (p == NIL)
					vm_stk[vsp - 1] = CTIL_IMM_BIT | n;
				else {
					vm_vsp = vsp;
					vm_stk[vsp - 1] = btil_length(x, VM_CUR_FORM());
				}
			} else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_length(x, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_REVERSE) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			vm_vsp = vsp;
			vm_stk[vsp - 1] = btil_reverse(x, VM_CUR_FORM());
			VM_DISPATCH();
		}
		VM_CASE(OP_NREVERSE) {
			L x = vm_stk[vsp - 1];
			VM_CLR_MV();
			if (CONSP(x) || x == NIL)
				vm_stk[vsp - 1] = nreverse(x);
			else {
				vm_vsp = vsp;
				vm_stk[vsp - 1] = btil_nreverse(x, VM_CUR_FORM());
			}
			VM_DISPATCH();
		}
		VM_CASE(OP_MEMBER2) {
			L l = vm_stk[--vsp], item = vm_stk[vsp - 1], res = NIL;
			VM_CLR_MV();
			for (; CONSP(l); l = CDR(l)) {
				L e = CAR(l);
				if (item == e || (!(IMMP(item) || IMMP(e)) && eql(item, e))) {
					res = l;
					break;
				}
			}
			if (res == NIL && l != NIL) {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(l, "%s is not a list", print_to_string(l, 1));
			}
			vm_stk[vsp - 1] = res;
			VM_DISPATCH();
		}
		VM_CASE(OP_ASSOC2) {
			L l = vm_stk[--vsp], item = vm_stk[vsp - 1], res = NIL;
			VM_CLR_MV();
			for (; CONSP(l); l = CDR(l)) {
				L p = CAR(l);
				if (p == NIL)
					continue;
				{
					L k = CONSP(p) ? CAR(p) : (bc_set_cur(VM_CUR_FORM()), car(p));
					if (item == k || (!(IMMP(item) || IMMP(k)) && eql(item, k))) {
						res = p;
						break;
					}
				}
			}
			if (res == NIL && l != NIL) {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(l, "%s is not a list", print_to_string(l, 1));
			}
			vm_stk[vsp - 1] = res;
			VM_DISPATCH();
		}
		VM_CASE(OP_GETF2) {
			L ind = vm_stk[--vsp], p = vm_stk[vsp - 1], res = NIL;
			VM_CLR_MV();
			for (; CONSP(p); p = CDR(CDR(p))) {
				if (CAR(p) == ind) {
					if (CONSP(CDR(p))) {
						res = CAR(CDR(p));
						p = NIL;
						break;
					}
					if (CDR(p) == NIL) {
						p = NIL;
						break;
					}
					bc_set_cur(VM_CUR_FORM());
					ctil_error(CDR(p), "CDR of non-list");
				}
				if (!CONSP(CDR(p))) {
					if (CDR(p) == NIL) {
						p = NIL;
						break;
					}
					bc_set_cur(VM_CUR_FORM());
					ctil_error(CDR(p), "CDR of non-list");
				}
			}
			if (p != NIL) {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(p, "CAR of non-list");
			}
			vm_stk[vsp - 1] = res;
			VM_DISPATCH();
		}
		VM_CASE(OP_GETF3) {
			L def = vm_stk[--vsp], ind = vm_stk[--vsp], p = vm_stk[vsp - 1], res = def;
			VM_CLR_MV();
			for (; CONSP(p); p = CDR(CDR(p))) {
				if (CAR(p) == ind) {
					if (CONSP(CDR(p))) {
						res = CAR(CDR(p));
						p = NIL;
						break;
					}
					if (CDR(p) == NIL) {
						res = NIL;
						p = NIL;
						break;
					}
					bc_set_cur(VM_CUR_FORM());
					ctil_error(CDR(p), "CDR of non-list");
				}
				if (!CONSP(CDR(p))) {
					if (CDR(p) == NIL) {
						p = NIL;
						break;
					}
					bc_set_cur(VM_CUR_FORM());
					ctil_error(CDR(p), "CDR of non-list");
				}
			}
			if (p != NIL) {
				bc_set_cur(VM_CUR_FORM());
				ctil_error(p, "CAR of non-list");
			}
			vm_stk[vsp - 1] = res;
			VM_DISPATCH();
		}
		VM_CASE(OP_LIST_N) {
			uint32_t n = ins.a, k;
			L list = NIL, sf = ctil_cur_form;
			vm_vsp = vsp;
			VM_CLR_MV();
			bc_set_cur(VM_CUR_FORM());
			for (k = 0; k < n; k++)
				list = cons(vm_stk[vsp - 1 - k], list);
			ctil_cur_form = sf;
			vsp -= n;
			vm_stk[vsp++] = list;
			VM_DISPATCH();
		}
		VM_CASE(OP_APPEND2) {
			L b = vm_stk[--vsp], a = vm_stk[vsp - 1], sf = ctil_cur_form;
			vm_vsp = vsp;
			VM_CLR_MV();
			bc_set_cur(VM_CUR_FORM());
			vm_stk[vsp - 1] = append2(a, b);
			ctil_cur_form = sf;
			VM_DISPATCH();
		}
		VM_CASE(OP_CHECK_THE) {
			L r = vm_stk[vsp - 1];
			int ms = mv_set;
			L ml = mv_list;
			L stk = estk_top;
			vm_vsp = vsp;
			check_the_type(r, ms, ml, ins.c, VM_CUR_FORM());
			estk_release(stk);
			mv_set = ms;
			mv_list = ml;
			VM_DISPATCH();
		}
		VM_CASE(OP_CATCH) {
			L tag = vm_stk[--vsp], r;
			uint32_t body_pc = VM_CUR_PC();
			fr->pc = ins.c;
			vm_vsp = vsp;
			r = vm_run_catch(tag, body_pc);
			vm_stk[vsp++] = r;
			vm_vsp = vsp;
			ip = code + ins.c;
			VM_DISPATCH();
		}
		VM_CASE(OP_THROW) {
			L val = vm_stk[--vsp], tag = vm_stk[--vsp];
			frame *f;
			vm_vsp = vsp;
			for (f = top_frame; f; f = f->prev)
				if (f->kind == FR_CATCH && eql(f->tag, tag))
					throw_to(f, val);
			ctil_error(VM_CUR_FORM(), "THROW to a tag with no CATCH");
			VM_DISPATCH();
		}
		VM_CASE(OP_UNWIND_PROTECT) {
			L r;
			uint32_t prot_pc = VM_CUR_PC();
			uint32_t clean_pc = (prot_pc - 1) + ins.b;
			fr->pc = ins.c;
			vm_vsp = vsp;
			r = vm_run_unwind(prot_pc, clean_pc);
			vm_stk[vsp++] = r;
			vm_vsp = vsp;
			ip = code + ins.c;
			VM_DISPATCH();
		}
		VM_CASE(OP_LTV)
			vm_vsp = vsp;
			vm_stk[vsp++] = eval(ins.c, NIL, NIL);
			VM_DISPATCH();
		VM_CASE(OP_ERR_IF)
			bc_set_cur(ins.c);
			ctil_check_if(ins.c);
			VM_DISPATCH();
		VM_CASE(OP_ERR_CONST)
			bc_set_cur(VM_CUR_FORM());
			ctil_error(ins.c, "cannot bind a constant");
			VM_DISPATCH();
#if !BC_THREADED
		}
	}
#endif
#undef BC_THREADED
#undef VM_DISPATCH
#undef VM_CASE
#undef VM_CUR_PC
#undef VM_CUR_FORM
#undef VM_CLR_MV
#undef VM_LOAD_FRAME
#undef VM_ENTER_FAST
#undef VM_CALL_FN
}

/* External entry point from apply_lisp(fn, args): returns 1 if executed in VM (*out_r set), 0 if uncompilable */
static int bc_apply_lisp(L fn, L args, L call_form, L *out_r)
{
	uint32_t pid = bc_get_or_compile(fn);
	bc_proto *p;
	uint32_t arg_base, argc = 0;
	L a;
	if (pid == BC_UNCOMPILABLE)
		return 0;
	p = &bc_protos[pid];
	arg_base = vm_vsp;
	for (a = args; CONSP(a); a = CDR(a)) {
		if (arg_base + argc + 256 >= BC_STK_SIZE)
			ctil_error(call_form, "evaluator value stack overflow");
		vm_stk[arg_base + argc++] = CAR(a);
	}
	if (a != NIL)
		return 0; /* dotted arg list: let tree-walk error */
	vm_vsp = arg_base + argc;
	if (p->fast_entry == 1 || p->fast_entry == 2 ||
	    ((p->fast_entry == 3 || p->fast_entry == 4) &&
	     (argc == p->nreq || (!p->has_key && argc > p->nreq && argc <= p->nparams)))) {
		bc_frame *nfr;
		uint32_t z;
		if ((p->fast_entry == 1 || p->fast_entry == 2) && argc != p->nreq) {
			vm_vsp = arg_base;
			ctil_error(call_form, argc < p->nreq ? "too few arguments" : "too many arguments");
		}
		if (arg_base + p->nframeslots + 256 >= BC_STK_SIZE || vm_csp >= BC_MAX_FRAMES) {
			vm_vsp = arg_base;
			ctil_error(call_form, "evaluator stack overflow");
		}
		nfr = &vm_frames[vm_csp++];
		nfr->proto_id = pid;
		nfr->pc = p->body_pc;
		nfr->fp = arg_base;
		nfr->sp_mark = sp;
		nfr->fn = fn;
		nfr->save_pkg = code_pkg;
		nfr->save_cur_form = ctil_cur_form;
		nfr->save_pn = prof_n;
		bc_set_cur(call_form);
		code_pkg = FN_PKG(fn);
		for (z = argc; z < p->nframeslots; z++)
			vm_stk[arg_base + z] = NIL;
		if (p->fast_entry == 2 || p->fast_entry == 4) {
			L e = FN_ENV(fn);
			uint32_t u;
			for (u = 0; u < p->nupvals; u++, e = CDR(e))
				vm_stk[arg_base + p->upval_base + u] = CAR(e);
		}
		if (p->fast_entry == 3 || p->fast_entry == 4) {
			uint32_t u;
			for (u = argc; u < p->nparams; u++)
				vm_stk[arg_base + p->params[u].slot] = p->params[u].init_const;
		}
		vm_vsp = arg_base + p->nframeslots;
	} else {
		vm_enter_slow(fn, pid, arg_base, argc, call_form, 0);
	}
	*out_r = vm_run(vm_csp - 1, UINT32_MAX);
	return 1;
}

static int bc_call_vec(L fn, uint32_t argc, const L *argv, L call_form, L *out_r)
{
	uint32_t pid = bc_get_or_compile(fn);
	bc_proto *p;
	uint32_t arg_base, i;
	if (pid == BC_UNCOMPILABLE)
		return 0;
	p = &bc_protos[pid];
	arg_base = vm_vsp;
	if (arg_base + argc + 256 >= BC_STK_SIZE)
		ctil_error(call_form, "evaluator value stack overflow");
	for (i = 0; i < argc; i++)
		vm_stk[arg_base + i] = argv[i];
	vm_vsp = arg_base + argc;
	if (p->fast_entry == 1 || p->fast_entry == 2 ||
	    ((p->fast_entry == 3 || p->fast_entry == 4) &&
	     (argc == p->nreq || (!p->has_key && argc > p->nreq && argc <= p->nparams)))) {
		bc_frame *nfr;
		uint32_t z;
		if ((p->fast_entry == 1 || p->fast_entry == 2) && argc != p->nreq) {
			vm_vsp = arg_base;
			ctil_error(call_form, argc < p->nreq ? "too few arguments" : "too many arguments");
		}
		if (arg_base + p->nframeslots + 256 >= BC_STK_SIZE || vm_csp >= BC_MAX_FRAMES) {
			vm_vsp = arg_base;
			ctil_error(call_form, "evaluator stack overflow");
		}
		nfr = &vm_frames[vm_csp++];
		nfr->proto_id = pid;
		nfr->pc = p->body_pc;
		nfr->fp = arg_base;
		nfr->sp_mark = sp;
		nfr->fn = fn;
		nfr->save_pkg = code_pkg;
		nfr->save_cur_form = ctil_cur_form;
		nfr->save_pn = prof_n;
		bc_set_cur(call_form);
		code_pkg = FN_PKG(fn);
		for (z = argc; z < p->nframeslots; z++)
			vm_stk[arg_base + z] = NIL;
		if (p->fast_entry == 2 || p->fast_entry == 4) {
			L e = FN_ENV(fn);
			uint32_t u;
			for (u = 0; u < p->nupvals; u++, e = CDR(e))
				vm_stk[arg_base + p->upval_base + u] = CAR(e);
		}
		if (p->fast_entry == 3 || p->fast_entry == 4) {
			uint32_t u;
			for (u = argc; u < p->nparams; u++)
				vm_stk[arg_base + p->params[u].slot] = p->params[u].init_const;
		}
		vm_vsp = arg_base + p->nframeslots;
	} else {
		vm_enter_slow(fn, pid, arg_base, argc, call_form, 0);
	}
	*out_r = vm_run(vm_csp - 1, UINT32_MAX);
	return 1;
}

static void bc_init(void)
{
	B_CAR = intern("CAR");
	B_CDR = intern("CDR");
	B_CONS = intern("CONS");
	B_NULL = intern("NULL");
	B_NOT = intern("NOT");
	B_CONSP = intern("CONSP");
	B_SYMBOLP = intern("SYMBOLP");
	B_INTEGERP = intern("INTEGERP");
	B_ATOM = intern("ATOM");
	B_LISTP = intern("LISTP");
	B_EQ = intern("EQ");
	B_EQL = intern("EQL");
	B_EQUAL = intern("EQUAL");
	B_ADD = intern("+");
	B_SUB = intern("-");
	B_MUL = intern("*");
	B_MIN = intern("MIN");
	B_MAX = intern("MAX");
	B_1P = intern("1+");
	B_1M = intern("1-");
	B_NUMEQ = intern("=");
	B_LT = intern("<");
	B_LE = intern("<=");
	B_GT = intern(">");
	B_GE = intern(">=");
	B_ZEROP = intern("ZEROP");
	B_LOGAND = intern("LOGAND");
	B_LOGIOR = intern("LOGIOR");
	B_LOGXOR = intern("LOGXOR");
	B_LOGNOT = intern("LOGNOT");
	B_LOGBITP = intern("LOGBITP");
	B_ASH = intern("ASH");
	B_LDB = intern("LDB");
	B_DPB = intern("DPB");
	B_BYTE = intern("BYTE");
	B_SVREF = intern("SVREF");
	B_SET_SVREF = intern("%SET-SVREF");
	B_AREF = intern("%AREF");
	B_SET_AREF = intern("%SET-AREF");
	B_STRUCT_REF = intern("%STRUCT-REF");
	B_STRUCT_SET = intern("%STRUCT-SET");
	B_STRUCT_TYPEP = intern("%STRUCT-TYPEP");
	B_STRING_EQ = intern("%STRING=");
	B_GETHASH = intern("GETHASH");
	B_PUTHASH = intern("%PUTHASH");
	B_SETF_GETHASH = pkg_intern(pkg_cl, "(SETF GETHASH)", 14);
	B_SETF_CAR = pkg_intern(pkg_cl, "(SETF CAR)", 10);
	B_SETF_CDR = pkg_intern(pkg_cl, "(SETF CDR)", 10);
	B_SETF_SVREF = pkg_intern(pkg_cl, "(SETF SVREF)", 12);
	B_MAKE_HASH = intern("MAKE-HASH-TABLE");
	B_KW_TEST = intern(":TEST");
	B_NTH = intern("NTH");
	B_LENGTH = intern("LENGTH");
	B_REVERSE = intern("REVERSE");
	B_NREVERSE = intern("NREVERSE");
	B_FIRST = intern("FIRST");
	B_REST = intern("REST");
	B_SECOND = intern("SECOND");
	B_THIRD = intern("THIRD");
	B_FOURTH = intern("FOURTH");
	B_CAAR = intern("CAAR");
	B_CADR = intern("CADR");
	B_CDAR = intern("CDAR");
	B_CDDR = intern("CDDR");
	B_CADDR = intern("CADDR");
	B_CDDDR = intern("CDDDR");
	B_ENDP = intern("ENDP");
	B_MEMBER = intern("MEMBER");
	B_ASSOC = intern("ASSOC");
	B_GETF = intern("GETF");
	B_LIST = intern("LIST");
	B_VALUES = intern("VALUES");
	B_FUNCALL = intern("FUNCALL");
	gc_root_fn(bc_mark_roots);
	gc_pre_fn(bc_pre_gc);
}
