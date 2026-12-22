/* Direct lowering of the static Lisp subset to CBC (CBCEXE04) bitcode.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Bypasses the C99 text emission + xcc lex/parse roundtrip by compiling
 * reachable Lisp definitions directly to 64-bit CBC instructions and
 * writing a CBCEXE04 binary image compatible with src/isa/cbc, src/sys/cbc,
 * tools/xcc, and tools/cbcaot.
 */
#include "lower.h"

#include <ctype.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

extern const char *ctil_prefix;

/* ---- CBC ISA constants (src/isa/cbc/{state,int,flow,sys}.lisp) ---------- */

#define CBC_MAGIC       0x3430455845434243ULL /* "CBCEXE04" */
#define CBC_BASE        0x10000ULL
#define CBC_HEADER_WORDS 14

/* Width codes */
#define W8  0
#define W16 1
#define W32 2
#define W64 3

/* Opcodes */
#define OP_ADD   0x01
#define OP_SUB   0x02
#define OP_MUL   0x03
#define OP_DIVU  0x04
#define OP_DIVS  0x05
#define OP_REMU  0x06
#define OP_REMS  0x07
#define OP_AND   0x08
#define OP_OR    0x09
#define OP_XOR   0x0A
#define OP_SHL   0x0B
#define OP_SHRU  0x0C
#define OP_SHRS  0x0D
#define OP_EQ    0x10
#define OP_NE    0x11
#define OP_LTU   0x12
#define OP_LTS   0x13
#define OP_LEU   0x14
#define OP_LES   0x15
#define OP_ZEXT  0x18
#define OP_SEXT  0x19
#define OP_LI    0x1A
#define OP_LIH   0x1B
#define OP_ADDI  0x1C
#define OP_LD    0x20
#define OP_ST    0x21
#define OP_BR    0x30
#define OP_BNZ   0x31
#define OP_BZ    0x32
#define OP_CALL  0x33
#define OP_CALLR 0x34
#define OP_JR    0x35
#define OP_SYS   0x36
#define OP_HCALL 0x37
#define OP_HALT  0x3F

/* Register convention (matches tools/xcc) */
#define REG_TEMP_BASE 16
#define REG_TEMP_MAX  48 /* r16..r63 expression stack (48 slots) */
#define REG_SCR0      240
#define REG_SCR1      241
#define REG_SCR2      242
#define REG_SCR3      243
#define REG_SCR4      244
#define REG_FP_SCR    253
#define REG_LR        254
#define REG_SP        255

#define MAX_CALL_ARGS 8
#define SPILL_BASE    8
#define LOCAL_BASE    (SPILL_BASE + REG_TEMP_MAX * 8) /* 392 */

/* ---- Instruction encoders (op:8 w:4 0:4 d:16 a:16 b:16) ----------------- */

static uint64_t enc_dab(int op, int w, int rd, int ra, int rb)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(w & 0xF) << 52) |
	       ((uint64_t)(rd & 0xFF) << 32) |
	       ((uint64_t)(ra & 0xFF) << 16) |
	       (uint64_t)(rb & 0xFF);
}

static uint64_t enc_da(int op, int w, int rd, int ra)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(w & 0xF) << 52) |
	       ((uint64_t)(rd & 0xFF) << 32) |
	       ((uint64_t)(ra & 0xFF) << 16);
}

static uint64_t enc_dai(int op, int w, int rd, int ra, int16_t imm)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(w & 0xF) << 52) |
	       ((uint64_t)(rd & 0xFF) << 32) |
	       ((uint64_t)(ra & 0xFF) << 16) |
	       (uint64_t)(uint16_t)imm;
}

static uint64_t enc_iab(int op, int w, int16_t imm, int ra, int rb)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(w & 0xF) << 52) |
	       ((uint64_t)(uint16_t)imm << 32) |
	       ((uint64_t)(ra & 0xFF) << 16) |
	       (uint64_t)(rb & 0xFF);
}

static uint64_t enc_di(int op, int rd, int32_t imm)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(rd & 0xFF) << 32) |
	       (uint64_t)(uint32_t)imm;
}

static uint64_t enc_ai(int op, int ra, int32_t imm)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(ra & 0xFF) << 32) |
	       (uint64_t)(uint32_t)imm;
}

static uint64_t enc_i(int op, int32_t imm)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       (uint64_t)(uint32_t)imm;
}

static uint64_t enc_a(int op, int ra)
{
	return ((uint64_t)(op & 0xFF) << 56) |
	       ((uint64_t)(ra & 0xFF) << 16);
}

static uint64_t enc_none(int op)
{
	return ((uint64_t)(op & 0xFF) << 56);
}

/* ---- Module & function compiler state ----------------------------------- */

typedef struct {
	L sym;
	L fn;
	char *cname;      /* exported C name (NULL for non-entry helper) */
	int is_entry;
	int nargs;
	size_t word_idx;  /* start word index in code[] */
	int compiled;
} cbc_fn;

typedef struct {
	L sym;
	uint64_t data_off; /* byte offset from data_base */
	int is_array;
	int elem_bytes;    /* 1, 2, 4, 8 */
	int elem_signed;
	size_t arr_len;
} cbc_global;

typedef struct {
	L sym;
	char *cname;
	char *sig;
	int nargs;
	uint64_t name_off;
	uint64_t sig_off;
} cbc_host;

typedef struct {
	size_t word_idx;
	int fn_idx;
} cbc_call_reloc;

typedef struct {
	size_t word_idx;
	int rd;
	uint64_t data_off;
} cbc_data_reloc;

typedef struct {
	uint64_t addr;
	uint64_t flags; /* bit 0: func, bit 1: static/local */
	char *name;
	char *sig;
} cbc_sym;

typedef struct {
	int native_mode;

	/* code words */
	uint64_t *code;
	size_t ncode, cap_code;

	/* data bytes */
	unsigned char *data;
	size_t ndata, cap_data;

	/* functions */
	cbc_fn *fns;
	int nfns, cap_fns;

	/* globals */
	cbc_global *globs;
	int nglobs, cap_globs;

	/* host calls (defhost in native_mode) */
	cbc_host *hosts;
	int nhosts, cap_hosts;

	/* relocations */
	cbc_call_reloc *crelocs;
	size_t ncrelocs, cap_crelocs;

	cbc_data_reloc *drelocs;
	size_t ndrelocs, cap_drelocs;

	/* symbol table */
	cbc_sym *syms;
	size_t nsyms, cap_syms;
} cbc_mod;

/* Per-function state */
typedef struct {
	L sym;
	int32_t frame_off;
	int is_array;
	int elem_bytes;
	int elem_signed;
	size_t arr_len;
} cbc_local;

typedef struct {
	L name;
	int end_lbl;
	int dst_reg;
} cbc_block;

typedef struct {
	L tag;
	int lbl;
} cbc_tag;

typedef struct {
	size_t word_idx;
	int op; /* OP_BR, OP_BNZ, OP_BZ */
	int ra;
	int lbl;
} cbc_br_patch;

typedef struct {
	cbc_mod *m;
	L fn_sym;
	L fenv;

	cbc_local *locals;
	int nlocals, cap_locals;

	cbc_block *blocks;
	int nblocks, cap_blocks;

	cbc_tag *tags;
	int ntags, cap_tags;

	/* labels: target word index, or (size_t)-1 if unbound */
	size_t *lbl_pos;
	int nlbls, cap_lbls;

	cbc_br_patch *patches;
	int npatches, cap_patches;

	int32_t frame_size; /* next free byte offset in frame */
} cbc_fn_ctx;

/* ---- Allocation & vector helpers ---------------------------------------- */

static void *xrealloc(void *p, size_t n)
{
	void *r = realloc(p, n ? n : 1);
	if (!r)
		ctil_error(ABSENT, "cbc: out of memory");
	return r;
}

static char *xstrdup(const char *s)
{
	size_t n = strlen(s);
	char *r = xrealloc(NULL, n + 1);
	memcpy(r, s, n + 1);
	return r;
}

static size_t emit_word(cbc_mod *m, uint64_t w)
{
	if (m->ncode == m->cap_code) {
		m->cap_code = m->cap_code ? m->cap_code * 2 : 256;
		m->code = xrealloc(m->code, m->cap_code * sizeof(uint64_t));
	}
	m->code[m->ncode] = w;
	return m->ncode++;
}

static void emit_const64(cbc_mod *m, int rd, uint64_t val)
{
	int64_t sval = (int64_t)val;
	emit_word(m, enc_di(OP_LI, rd, (int32_t)(uint32_t)val));
	if (sval < INT32_MIN || sval > INT32_MAX)
		emit_word(m, enc_di(OP_LIH, rd, (int32_t)(uint32_t)(val >> 32)));
}

static void emit_mov(cbc_mod *m, int rd, int ra)
{
	if (rd != ra)
		emit_word(m, enc_da(OP_ZEXT, W64, rd, ra));
}

static void emit_data_addr(cbc_mod *m, int rd, uint64_t data_off)
{
	size_t idx = emit_word(m, enc_di(OP_LI, rd, 0));
	emit_word(m, enc_di(OP_LIH, rd, 0));
	if (m->ndrelocs == m->cap_drelocs) {
		m->cap_drelocs = m->cap_drelocs ? m->cap_drelocs * 2 : 64;
		m->drelocs = xrealloc(m->drelocs, m->cap_drelocs * sizeof(cbc_data_reloc));
	}
	m->drelocs[m->ndrelocs].word_idx = idx;
	m->drelocs[m->ndrelocs].rd = rd;
	m->drelocs[m->ndrelocs].data_off = data_off;
	m->ndrelocs++;
}

static void emit_call_fn(cbc_mod *m, int fn_idx)
{
	size_t idx = emit_word(m, enc_i(OP_CALL, 0));
	if (m->ncrelocs == m->cap_crelocs) {
		m->cap_crelocs = m->cap_crelocs ? m->cap_crelocs * 2 : 64;
		m->crelocs = xrealloc(m->crelocs, m->cap_crelocs * sizeof(cbc_call_reloc));
	}
	m->crelocs[m->ncrelocs].word_idx = idx;
	m->crelocs[m->ncrelocs].fn_idx = fn_idx;
	m->ncrelocs++;
}

static uint64_t data_alloc(cbc_mod *m, size_t nbytes, size_t align)
{
	size_t off;
	if (align < 1)
		align = 1;
	off = (m->ndata + align - 1) & ~(align - 1);
	if (off + nbytes > m->cap_data) {
		size_t ncap = m->cap_data ? m->cap_data * 2 : 512;
		while (ncap < off + nbytes)
			ncap *= 2;
		m->data = xrealloc(m->data, ncap);
		m->cap_data = ncap;
	}
	if (off > m->ndata)
		memset(m->data + m->ndata, 0, off - m->ndata);
	memset(m->data + off, 0, nbytes);
	m->ndata = off + nbytes;
	return (uint64_t)off;
}

static void data_put_le(cbc_mod *m, uint64_t off, uint64_t val, int nbytes)
{
	int i;
	for (i = 0; i < nbytes; i++)
		m->data[off + (uint64_t)i] = (unsigned char)((val >> (8 * i)) & 0xFFu);
}

static uint64_t data_add_cstr(cbc_mod *m, const char *s)
{
	size_t n = strlen(s) + 1;
	uint64_t off = data_alloc(m, n, 1);
	memcpy(m->data + off, s, n);
	return off;
}

static void add_sym(cbc_mod *m, uint64_t addr, uint64_t flags, const char *name, const char *sig)
{
	if (m->nsyms == m->cap_syms) {
		m->cap_syms = m->cap_syms ? m->cap_syms * 2 : 64;
		m->syms = xrealloc(m->syms, m->cap_syms * sizeof(cbc_sym));
	}
	m->syms[m->nsyms].addr = addr;
	m->syms[m->nsyms].flags = flags;
	m->syms[m->nsyms].name = xstrdup(name);
	m->syms[m->nsyms].sig = sig ? xstrdup(sig) : NULL;
	m->nsyms++;
}

/* ---- Labels & branches -------------------------------------------------- */

static int new_label(cbc_fn_ctx *fc)
{
	if (fc->nlbls == fc->cap_lbls) {
		fc->cap_lbls = fc->cap_lbls ? fc->cap_lbls * 2 : 32;
		fc->lbl_pos = xrealloc(fc->lbl_pos, (size_t)fc->cap_lbls * sizeof(size_t));
	}
	fc->lbl_pos[fc->nlbls] = (size_t)-1;
	return fc->nlbls++;
}

static void bind_label(cbc_fn_ctx *fc, int lbl)
{
	fc->lbl_pos[lbl] = fc->m->ncode;
}

static void emit_branch(cbc_fn_ctx *fc, int op, int ra, int lbl)
{
	size_t idx;
	if (op == OP_BR)
		idx = emit_word(fc->m, enc_i(OP_BR, 0));
	else
		idx = emit_word(fc->m, enc_ai(op, ra, 0));
	if (fc->npatches == fc->cap_patches) {
		fc->cap_patches = fc->cap_patches ? fc->cap_patches * 2 : 32;
		fc->patches = xrealloc(fc->patches, (size_t)fc->cap_patches * sizeof(cbc_br_patch));
	}
	fc->patches[fc->npatches].word_idx = idx;
	fc->patches[fc->npatches].op = op;
	fc->patches[fc->npatches].ra = ra;
	fc->patches[fc->npatches].lbl = lbl;
	fc->npatches++;
}

static void patch_branches(cbc_fn_ctx *fc)
{
	int i;
	for (i = 0; i < fc->npatches; i++) {
		cbc_br_patch *p = &fc->patches[i];
		size_t target = fc->lbl_pos[p->lbl];
		int32_t rel;
		if (target == (size_t)-1)
			ctil_error(fc->fn_sym, "cbc: unbound branch label in %s", SYM_NAME(fc->fn_sym));
		rel = (int32_t)(((int64_t)target - (int64_t)p->word_idx) * 8);
		if (p->op == OP_BR)
			fc->m->code[p->word_idx] = enc_i(OP_BR, rel);
		else
			fc->m->code[p->word_idx] = enc_ai(p->op, p->ra, rel);
	}
}

/* ---- Frame memory helpers ----------------------------------------------- */

static int32_t frame_alloc(cbc_fn_ctx *fc, int32_t nbytes, int32_t align)
{
	int32_t off;
	if (align < 1)
		align = 1;
	off = (fc->frame_size + align - 1) & ~(align - 1);
	fc->frame_size = off + nbytes;
	return off;
}

static void emit_frame_ld(cbc_mod *m, int rd, int32_t off)
{
	if (off >= -32768 && off <= 32767) {
		emit_word(m, enc_dai(OP_LD, W64, rd, REG_SP, (int16_t)off));
	} else {
		emit_const64(m, REG_FP_SCR, (uint64_t)(int64_t)off);
		emit_word(m, enc_dab(OP_ADD, W64, REG_FP_SCR, REG_SP, REG_FP_SCR));
		emit_word(m, enc_dai(OP_LD, W64, rd, REG_FP_SCR, 0));
	}
}

static void emit_frame_st(cbc_mod *m, int rb, int32_t off)
{
	if (off >= -32768 && off <= 32767) {
		emit_word(m, enc_iab(OP_ST, W64, (int16_t)off, REG_SP, rb));
	} else {
		emit_const64(m, REG_FP_SCR, (uint64_t)(int64_t)off);
		emit_word(m, enc_dab(OP_ADD, W64, REG_FP_SCR, REG_SP, REG_FP_SCR));
		emit_word(m, enc_iab(OP_ST, W64, 0, REG_FP_SCR, rb));
	}
}

static void emit_frame_addr(cbc_mod *m, int rd, int32_t off)
{
	if (off >= -32768 && off <= 32767) {
		emit_word(m, enc_dai(OP_ADDI, 0, rd, REG_SP, (int16_t)off));
	} else {
		emit_const64(m, REG_FP_SCR, (uint64_t)(int64_t)off);
		emit_word(m, enc_dab(OP_ADD, W64, rd, REG_SP, REG_FP_SCR));
	}
}

static int width_code(int elem_bytes)
{
	switch (elem_bytes) {
	case 1: return W8;
	case 2: return W16;
	case 4: return W32;
	default: return W64;
	}
}

/* ---- Symbol & name helpers ---------------------------------------------- */

static int sym_is_cl(L sym, const char *name)
{
	if (!SYMBOLP(sym))
		return 0;
	return strcmp(SYM_NAME(sym), name) == 0;
}

static int kw_is_name(L sym, const char *name)
{
	const char *s;
	if (!SYMBOLP(sym))
		return 0;
	s = SYM_NAME(sym);
	if (*s == ':')
		s++;
	return strcmp(s, name) == 0;
}

static char *mangle_cname(const char *prefix, L sym)
{
	const char *s = SYM_NAME(sym);
	size_t plen = prefix ? strlen(prefix) : 0;
	size_t slen = strlen(s);
	char *out = xrealloc(NULL, plen + slen + 2);
	size_t i, j = 0;
	if (prefix && plen) {
		memcpy(out, prefix, plen);
		j = plen;
		out[j++] = '_';
	}
	for (i = 0; i < slen; i++) {
		unsigned char c = (unsigned char)s[i];
		if (isalnum(c))
			out[j++] = (char)tolower(c);
		else
			out[j++] = '_';
	}
	out[j] = '\0';
	return out;
}

static int parse_int_type_spec(L spec, int *out_bits, int *out_sgn)
{
	if (CONSP(spec) && CAR(spec) == S_QUOTE && CONSP(CDR(spec)))
		spec = CAR(CDR(spec));
	if (SYMBOLP(spec)) {
		const char *n = SYM_NAME(spec);
		if (!strcmp(n, "BIT") || !strcmp(n, "U1")) { *out_bits = 1; *out_sgn = 0; return 1; }
		if (!strcmp(n, "U8"))  { *out_bits = 8;  *out_sgn = 0; return 1; }
		if (!strcmp(n, "U16")) { *out_bits = 16; *out_sgn = 0; return 1; }
		if (!strcmp(n, "U32")) { *out_bits = 32; *out_sgn = 0; return 1; }
		if (!strcmp(n, "U64")) { *out_bits = 64; *out_sgn = 0; return 1; }
		if (!strcmp(n, "S8"))  { *out_bits = 8;  *out_sgn = 1; return 1; }
		if (!strcmp(n, "S16")) { *out_bits = 16; *out_sgn = 1; return 1; }
		if (!strcmp(n, "S32")) { *out_bits = 32; *out_sgn = 1; return 1; }
		if (!strcmp(n, "S64") || !strcmp(n, "FIXNUM")) { *out_bits = 64; *out_sgn = 1; return 1; }
		return 0;
	}
	if (CONSP(spec) && SYMBOLP(CAR(spec)) && CONSP(CDR(spec)) && INTP(CAR(CDR(spec)))) {
		const char *n = SYM_NAME(CAR(spec));
		int64_t bits = (int64_t)iv_lo(INT_IV(CAR(CDR(spec))));
		if (bits < 1 || bits > 64)
			return 0;
		if (!strcmp(n, "UNSIGNED-BYTE")) { *out_bits = (int)bits; *out_sgn = 0; return 1; }
		if (!strcmp(n, "SIGNED-BYTE"))   { *out_bits = (int)bits; *out_sgn = 1; return 1; }
	}
	return 0;
}

static char sig_char_for_type(L spec, int is_ret)
{
	int bits = 0, sgn = 0;
	if (spec == NIL)
		return is_ret ? 'v' : 'i';
	if (SYMBOLP(spec)) {
		const char *n = SYM_NAME(spec);
		if (!strcmp(n, "SINGLE-FLOAT") || !strcmp(n, "SHORT-FLOAT") || !strcmp(n, "F32"))
			return 'f';
		if (!strcmp(n, "DOUBLE-FLOAT") || !strcmp(n, "LONG-FLOAT") || !strcmp(n, "F64"))
			return 'd';
		if (!strcmp(n, "NULL"))
			return is_ret ? 'v' : 'i';
	}
	if (parse_int_type_spec(spec, &bits, &sgn) && is_ret) {
		if (bits <= 8)
			return sgn ? 'b' : 'B';
		if (bits <= 16)
			return sgn ? 'h' : 'H';
		if (bits <= 32)
			return sgn ? 'w' : 'W';
	}
	return 'i';
}

/* ---- Lookup tables (functions, globals, hosts) -------------------------- */

static int find_or_add_fn(cbc_mod *m, L sym, const char *cname, int is_entry)
{
	int i;
	L fn;
	int nargs;
	for (i = 0; i < m->nfns; i++) {
		if (m->fns[i].sym == sym) {
			if (is_entry && !m->fns[i].is_entry) {
				m->fns[i].is_entry = 1;
				if (cname && !m->fns[i].cname)
					m->fns[i].cname = xstrdup(cname);
			}
			return i;
		}
	}
	if (!(SYM_FLAGS(sym) & SF_FBOUND) || KIND(SYM_FN(sym)) != K_FN)
		ctil_error(sym, "cbc: %s is not a defined Lisp function", SYM_NAME(sym));
	fn = SYM_FN(sym);
	nargs = list_length(FN_PARAMS(fn));
	if (nargs < 0 || nargs > MAX_CALL_ARGS)
		ctil_error(fn, "cbc: function %s has unsupported lambda list (0..%d simple args)",
			   SYM_NAME(sym), MAX_CALL_ARGS);
	if (m->nfns == m->cap_fns) {
		m->cap_fns = m->cap_fns ? m->cap_fns * 2 : 32;
		m->fns = xrealloc(m->fns, (size_t)m->cap_fns * sizeof(cbc_fn));
	}
	i = m->nfns++;
	m->fns[i].sym = sym;
	m->fns[i].fn = fn;
	m->fns[i].cname = cname ? xstrdup(cname) : NULL;
	m->fns[i].is_entry = is_entry;
	m->fns[i].nargs = nargs;
	m->fns[i].word_idx = 0;
	m->fns[i].compiled = 0;
	return i;
}

static L lookup_defhost(L sym)
{
	L var = sym_in("CORE", "*CTIL-HOSTS*");
	L e;
	if (var == ABSENT || !(SYM_FLAGS(var) & SF_BOUND))
		return ABSENT;
	for (e = SYM_VALUE(var); CONSP(e); e = CDR(e)) {
		if (CONSP(CAR(e)) && CAR(CAR(e)) == sym)
			return CAR(e);
	}
	return ABSENT;
}

static int find_or_add_host(cbc_mod *m, L sym, L entry, L form)
{
	int i, nargs;
	L params, res, p;
	char sigbuf[32];
	int si = 0;

	if (!m->native_mode)
		ctil_error(form, "cbc: defhost call %s requires --cbc-native", SYM_NAME(sym));

	for (i = 0; i < m->nhosts; i++)
		if (m->hosts[i].sym == sym)
			return i;

	params = nth(1, entry);
	res = nth(2, entry);
	nargs = list_length(params);
	if (nargs < 0 || nargs > MAX_CALL_ARGS)
		ctil_error(form, "cbc: defhost %s has unsupported argument count (%d)", SYM_NAME(sym), nargs);

	sigbuf[si++] = sig_char_for_type(res, 1);
	sigbuf[si++] = ':';
	for (p = params; CONSP(p); p = CDR(p)) {
		L spec = CONSP(CAR(p)) ? nth(1, CAR(p)) : NIL;
		sigbuf[si++] = sig_char_for_type(spec, 0);
	}
	sigbuf[si] = '\0';

	if (m->nhosts == m->cap_hosts) {
		m->cap_hosts = m->cap_hosts ? m->cap_hosts * 2 : 16;
		m->hosts = xrealloc(m->hosts, (size_t)m->cap_hosts * sizeof(cbc_host));
	}
	i = m->nhosts++;
	m->hosts[i].sym = sym;
	m->hosts[i].cname = mangle_cname(ctil_prefix, sym);
	m->hosts[i].sig = xstrdup(sigbuf);
	m->hosts[i].nargs = nargs;
	m->hosts[i].name_off = 0;
	m->hosts[i].sig_off = 0;
	return i;
}

static int find_or_add_global(cbc_mod *m, L sym, L form)
{
	int i;
	L val;
	for (i = 0; i < m->nglobs; i++)
		if (m->globs[i].sym == sym)
			return i;

	if (!(SYM_FLAGS(sym) & SF_BOUND))
		ctil_error(form, "cbc: unbound variable %s", SYM_NAME(sym));

	val = SYM_VALUE(sym);
	if (m->nglobs == m->cap_globs) {
		m->cap_globs = m->cap_globs ? m->cap_globs * 2 : 32;
		m->globs = xrealloc(m->globs, (size_t)m->cap_globs * sizeof(cbc_global));
	}
	i = m->nglobs++;
	m->globs[i].sym = sym;

	if (arrp(val)) {
		size_t n = arr_n(val);
		size_t k;
		int ebytes = 8;
		int esgn = 1;
		if (KIND(val) == K_PVEC) {
			int pt = PVEC_TYPE(val);
			if (pt == PV_SINGLE || pt == PV_DOUBLE)
				ctil_error(form, "cbc: float global array %s not supported in Slice 1", SYM_NAME(sym));
			ebytes = (int)pv_size(pt);
			esgn = pt < 0;
		}
		m->globs[i].is_array = 1;
		m->globs[i].elem_bytes = ebytes;
		m->globs[i].elem_signed = esgn;
		m->globs[i].arr_len = n;
		m->globs[i].data_off = data_alloc(m, n * (size_t)ebytes, (size_t)ebytes > 8 ? 8 : (size_t)ebytes);
		for (k = 0; k < n; k++) {
			L el = arr_ref(val, k);
			uint64_t ev = 0;
			if (INTP(el))
				ev = iv_lo(INT_IV(el));
			else if (el == T)
				ev = 1;
			else if (el != NIL)
				ctil_error(form, "cbc: non-integer initial element in global array %s", SYM_NAME(sym));
			data_put_le(m, m->globs[i].data_off + k * (uint64_t)ebytes, ev, ebytes);
		}
	} else {
		uint64_t initv = 0;
		if (INTP(val))
			initv = iv_lo(INT_IV(val));
		else if (val == T)
			initv = 1;
		else if (val != NIL)
			ctil_error(form, "cbc: global %s has unsupported initial value type", SYM_NAME(sym));
		m->globs[i].is_array = 0;
		m->globs[i].elem_bytes = 8;
		m->globs[i].elem_signed = 1;
		m->globs[i].arr_len = 0;
		m->globs[i].data_off = data_alloc(m, 8, 8);
		data_put_le(m, m->globs[i].data_off, initv, 8);
	}
	return i;
}

/* ---- Local variable / type helpers -------------------------------------- */

static cbc_local *find_local(cbc_fn_ctx *fc, L sym)
{
	int i;
	for (i = fc->nlocals - 1; i >= 0; i--)
		if (fc->locals[i].sym == sym)
			return &fc->locals[i];
	return NULL;
}

static cbc_local *push_local(cbc_fn_ctx *fc, L sym, int32_t off)
{
	if (fc->nlocals == fc->cap_locals) {
		fc->cap_locals = fc->cap_locals ? fc->cap_locals * 2 : 32;
		fc->locals = xrealloc(fc->locals, (size_t)fc->cap_locals * sizeof(cbc_local));
	}
	cbc_local *loc = &fc->locals[fc->nlocals++];
	loc->sym = sym;
	loc->frame_off = off;
	loc->is_array = 0;
	loc->elem_bytes = 8;
	loc->elem_signed = 1;
	loc->arr_len = 0;
	return loc;
}

static void apply_type_decls(cbc_fn_ctx *fc, L decls, int from_local)
{
	L d, item, vs;
	for (d = decls; CONSP(d); d = CDR(d)) {
		if (!CONSP(CAR(d)) || CAR(CAR(d)) != S_DECLARE)
			continue;
		for (item = CDR(CAR(d)); CONSP(item); item = CDR(item)) {
			L spec = CAR(item);
			L typespec, elem_spec;
			int bits = 0, sgn = 0;
			size_t alen = 0;
			if (!CONSP(spec) || !sym_is_cl(CAR(spec), "TYPE"))
				continue;
			typespec = nth(1, spec);
			if (!CONSP(typespec) || !SYMBOLP(CAR(typespec)))
				continue;
			if (!sym_is_cl(CAR(typespec), "SIMPLE-ARRAY") &&
			    !sym_is_cl(CAR(typespec), "ARRAY") &&
			    !sym_is_cl(CAR(typespec), "VECTOR"))
				continue;
			if (!CONSP(CDR(typespec)))
				continue;
			elem_spec = CAR(CDR(typespec));
			if (!parse_int_type_spec(elem_spec, &bits, &sgn))
				continue;
			if (CONSP(CDR(CDR(typespec)))) {
				L dims = CAR(CDR(CDR(typespec)));
				if (sym_is_cl(CAR(typespec), "VECTOR") && INTP(dims))
					alen = (size_t)iv_lo(INT_IV(dims));
				else if (CONSP(dims) && INTP(CAR(dims)))
					alen = (size_t)iv_lo(INT_IV(CAR(dims)));
			}
			for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs)) {
				int i;
				L vsym = CAR(vs);
				for (i = fc->nlocals - 1; i >= from_local; i--) {
					if (fc->locals[i].sym == vsym) {
						fc->locals[i].is_array = 1;
						fc->locals[i].elem_bytes = bits <= 8 ? 1 : bits <= 16 ? 2 : bits <= 32 ? 4 : 8;
						fc->locals[i].elem_signed = sgn;
						if (alen > 0)
							fc->locals[i].arr_len = alen;
						break;
					}
				}
			}
		}
	}
}

static void query_array_info(cbc_fn_ctx *fc, L arr_expr, int *elem_bytes, int *elem_signed, size_t *arr_len)
{
	*elem_bytes = 8;
	*elem_signed = 1;
	if (arr_len)
		*arr_len = 0;
	if (SYMBOLP(arr_expr)) {
		cbc_local *loc = find_local(fc, arr_expr);
		if (loc && loc->is_array) {
			*elem_bytes = loc->elem_bytes;
			*elem_signed = loc->elem_signed;
			if (arr_len)
				*arr_len = loc->arr_len;
			return;
		}
		if (!loc && (SYM_FLAGS(arr_expr) & SF_BOUND) && arrp(SYM_VALUE(arr_expr))) {
			int gi = find_or_add_global(fc->m, arr_expr, arr_expr);
			*elem_bytes = fc->m->globs[gi].elem_bytes;
			*elem_signed = fc->m->globs[gi].elem_signed;
			if (arr_len)
				*arr_len = fc->m->globs[gi].arr_len;
		}
	}
}

static int parse_const_int(L form, int64_t *out)
{
	if (INTP(form)) {
		*out = (int64_t)iv_lo(INT_IV(form));
		return 1;
	}
	if (SYMBOLP(form) && form != NIL && form != T &&
	    (SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND) && INTP(SYM_VALUE(form))) {
		*out = (int64_t)iv_lo(INT_IV(SYM_VALUE(form)));
		return 1;
	}
	return 0;
}

static int parse_elem_type_spec(L spec, int *elem_bytes, int *elem_signed)
{
	int bits = 0, sgn = 0;
	if (!parse_int_type_spec(spec, &bits, &sgn))
		return 0;
	*elem_bytes = bits <= 8 ? 1 : bits <= 16 ? 2 : bits <= 32 ? 4 : 8;
	*elem_signed = sgn;
	return 1;
}

/* ---- Expression compiler ------------------------------------------------ */

static void compile_expr(cbc_fn_ctx *fc, L form, int dst, int depth);

static int temp_reg(int depth, L form)
{
	if (depth >= REG_TEMP_MAX)
		ctil_error(form, "cbc: expression nesting exceeds %d temporaries", REG_TEMP_MAX);
	return REG_TEMP_BASE + depth;
}

static void compile_progn(cbc_fn_ctx *fc, L forms, int dst, int depth)
{
	if (!CONSP(forms)) {
		emit_const64(fc->m, dst, 0);
		return;
	}
	for (; CONSP(forms); forms = CDR(forms))
		compile_expr(fc, CAR(forms), dst, depth);
}

static void emit_array_load(cbc_fn_ctx *fc, L arr_expr, L idx_expr, int dst, int depth, L form)
{
	int ebytes = 8, esgn = 1;
	int r_arr = temp_reg(depth, form);
	int r_idx = temp_reg(depth + 1, form);
	int w;

	query_array_info(fc, arr_expr, &ebytes, &esgn, NULL);
	compile_expr(fc, arr_expr, r_arr, depth);
	compile_expr(fc, idx_expr, r_idx, depth + 1);

	if (ebytes > 1) {
		int sh = ebytes == 2 ? 1 : ebytes == 4 ? 2 : 3;
		emit_const64(fc->m, REG_SCR0, (uint64_t)sh);
		emit_word(fc->m, enc_dab(OP_SHL, W64, r_idx, r_idx, REG_SCR0));
	}
	emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR0, r_arr, r_idx));
	w = width_code(ebytes);
	emit_word(fc->m, enc_dai(OP_LD, w, dst, REG_SCR0, 0));
	if (esgn && ebytes < 8)
		emit_word(fc->m, enc_da(OP_SEXT, w, dst, dst));
}

static void emit_array_store(cbc_fn_ctx *fc, L arr_expr, L idx_expr, L val_expr, int dst, int depth, L form)
{
	int ebytes = 8, esgn = 1;
	int r_arr = temp_reg(depth, form);
	int r_idx = temp_reg(depth + 1, form);
	int r_val = temp_reg(depth + 2, form);
	int w;

	query_array_info(fc, arr_expr, &ebytes, &esgn, NULL);
	compile_expr(fc, arr_expr, r_arr, depth);
	compile_expr(fc, idx_expr, r_idx, depth + 1);
	compile_expr(fc, val_expr, r_val, depth + 2);

	if (ebytes > 1) {
		int sh = ebytes == 2 ? 1 : ebytes == 4 ? 2 : 3;
		emit_const64(fc->m, REG_SCR0, (uint64_t)sh);
		emit_word(fc->m, enc_dab(OP_SHL, W64, r_idx, r_idx, REG_SCR0));
	}
	emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR0, r_arr, r_idx));
	w = width_code(ebytes);
	emit_word(fc->m, enc_iab(OP_ST, w, 0, REG_SCR0, r_val));
	emit_mov(fc->m, dst, r_val);
}

static void emit_make_array(cbc_fn_ctx *fc, L args, int dst, int depth, L form,
			    int *out_ebytes, int *out_esgn, size_t *out_len)
{
	int64_t n = 0;
	int ebytes = 8, esgn = 1;
	L init_expr = ABSENT;
	L p;
	int32_t arr_off;
	int w;

	if (!CONSP(args) || !parse_const_int(CAR(args), &n) || n < 0 || n > 65536)
		ctil_error(form, "cbc: make-array size must be a constant integer 0..65536");

	for (p = CDR(args); CONSP(p); p = CDR(CDR(p))) {
		L kw = CAR(p);
		if (!CONSP(CDR(p)))
			ctil_error(form, "cbc: odd keyword arguments to make-array");
		L kv = CAR(CDR(p));
		if (kw_is_name(kw, "ELEMENT-TYPE")) {
			if (!parse_elem_type_spec(kv, &ebytes, &esgn))
				ctil_error(form, "cbc: unsupported make-array :element-type");
		} else if (kw_is_name(kw, "INITIAL-ELEMENT")) {
			init_expr = kv;
		} else {
			ctil_error(form, "cbc: unsupported make-array keyword %s", SYMBOLP(kw) ? SYM_NAME(kw) : "?");
		}
	}

	arr_off = frame_alloc(fc, (int32_t)(n * ebytes), 8);
	if (out_ebytes) *out_ebytes = ebytes;
	if (out_esgn) *out_esgn = esgn;
	if (out_len) *out_len = (size_t)n;

	w = width_code(ebytes);
	if (n > 0) {
		int r_val = temp_reg(depth, form);
		int lbl_loop = new_label(fc);
		int lbl_done = new_label(fc);

		if (init_expr != ABSENT)
			compile_expr(fc, init_expr, r_val, depth);
		else
			emit_const64(fc->m, r_val, 0);

		emit_frame_addr(fc->m, REG_SCR0, arr_off);
		emit_const64(fc->m, REG_SCR1, (uint64_t)n);
		emit_const64(fc->m, REG_SCR2, (uint64_t)ebytes);
		emit_const64(fc->m, REG_SCR3, 1);

		bind_label(fc, lbl_loop);
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_done);
		emit_word(fc->m, enc_iab(OP_ST, w, 0, REG_SCR0, r_val));
		emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR0, REG_SCR0, REG_SCR2));
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR3));
		emit_branch(fc, OP_BR, 0, lbl_loop);
		bind_label(fc, lbl_done);
	}

	emit_frame_addr(fc->m, dst, arr_off);
}

static void emit_ash(cbc_fn_ctx *fc, L x_expr, L c_expr, int dst, int depth, L form)
{
	int64_t k = 0;
	int r_x = temp_reg(depth, form);

	compile_expr(fc, x_expr, r_x, depth);
	if (parse_const_int(c_expr, &k)) {
		if (k == 0) {
			emit_mov(fc->m, dst, r_x);
		} else if (k > 0 && k < 64) {
			emit_const64(fc->m, REG_SCR0, (uint64_t)k);
			emit_word(fc->m, enc_dab(OP_SHL, W64, dst, r_x, REG_SCR0));
		} else if (k >= 64) {
			emit_const64(fc->m, dst, 0);
		} else if (k > -64) {
			emit_const64(fc->m, REG_SCR0, (uint64_t)(-k));
			emit_word(fc->m, enc_dab(OP_SHRS, W64, dst, r_x, REG_SCR0));
		} else {
			emit_const64(fc->m, REG_SCR0, 63);
			emit_word(fc->m, enc_dab(OP_SHRS, W64, dst, r_x, REG_SCR0));
		}
		return;
	}

	/* Dynamic shift count */
	{
		int r_c = temp_reg(depth + 1, form);
		int lbl_neg = new_label(fc);
		int lbl_lbig = new_label(fc);
		int lbl_rbig = new_label(fc);
		int lbl_done = new_label(fc);

		compile_expr(fc, c_expr, r_c, depth + 1);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, r_c, REG_SCR0));
		emit_branch(fc, OP_BNZ, REG_SCR1, lbl_neg);

		/* c >= 0: if c >= 64 -> 0 else shl64 */
		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, r_c, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_lbig);
		emit_word(fc->m, enc_dab(OP_SHL, W64, dst, r_x, r_c));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_lbig);
		emit_const64(fc->m, dst, 0);
		emit_branch(fc, OP_BR, 0, lbl_done);

		/* c < 0: neg_c = -c; if neg_c >= 64 -> shrs64(x, 63) else shrs64(x, neg_c) */
		bind_label(fc, lbl_neg);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR2, REG_SCR0, r_c));
		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, REG_SCR2, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_rbig);
		emit_word(fc->m, enc_dab(OP_SHRS, W64, dst, r_x, REG_SCR2));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_rbig);
		emit_const64(fc->m, REG_SCR0, 63);
		emit_word(fc->m, enc_dab(OP_SHRS, W64, dst, r_x, REG_SCR0));

		bind_label(fc, lbl_done);
	}
}

static void emit_ldb(cbc_fn_ctx *fc, L sz_expr, L pos_expr, L x_expr, int dst, int depth, L form)
{
	int64_t sz = 0, pos = 0;
	int r_x = temp_reg(depth, form);
	compile_expr(fc, x_expr, r_x, depth);

	if (parse_const_int(sz_expr, &sz) && parse_const_int(pos_expr, &pos)) {
		if (sz <= 0 || pos >= 64) {
			emit_const64(fc->m, dst, 0);
			return;
		}
		if (pos > 0) {
			emit_const64(fc->m, REG_SCR0, (uint64_t)pos);
			emit_word(fc->m, enc_dab(OP_SHRU, W64, dst, r_x, REG_SCR0));
		} else {
			emit_mov(fc->m, dst, r_x);
		}
		if (sz == 8)
			emit_word(fc->m, enc_da(OP_ZEXT, W8, dst, dst));
		else if (sz == 16)
			emit_word(fc->m, enc_da(OP_ZEXT, W16, dst, dst));
		else if (sz == 32)
			emit_word(fc->m, enc_da(OP_ZEXT, W32, dst, dst));
		else if (sz < 64) {
			uint64_t mask = (1ULL << (unsigned)sz) - 1ULL;
			emit_const64(fc->m, REG_SCR0, mask);
			emit_word(fc->m, enc_dab(OP_AND, W64, dst, dst, REG_SCR0));
		}
		return;
	}

	/* Dynamic byte spec */
	{
		int r_sz = temp_reg(depth + 1, form);
		int r_pos = temp_reg(depth + 2, form);
		int lbl_zero = new_label(fc);
		int lbl_full = new_label(fc);
		int lbl_done = new_label(fc);

		compile_expr(fc, sz_expr, r_sz, depth + 1);
		compile_expr(fc, pos_expr, r_pos, depth + 2);

		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_pos, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_zero);
		emit_branch(fc, OP_BZ, r_sz, lbl_zero);

		emit_word(fc->m, enc_dab(OP_SHRU, W64, dst, r_x, r_pos));
		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_sz, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_full);

		emit_const64(fc->m, REG_SCR0, 1);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR1, REG_SCR0, r_sz));
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR0));
		emit_word(fc->m, enc_dab(OP_AND, W64, dst, dst, REG_SCR1));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_zero);
		emit_const64(fc->m, dst, 0);
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_full);
		bind_label(fc, lbl_done);
	}
}

static void emit_floor_or_mod(cbc_fn_ctx *fc, L a_expr, L b_expr, int is_mod, int dst, int depth, L form)
{
	int r_a = temp_reg(depth, form);
	int r_b = temp_reg(depth + 1, form);
	int lbl_done = new_label(fc);

	compile_expr(fc, a_expr, r_a, depth);
	compile_expr(fc, b_expr, r_b, depth + 1);

	/* r = rems64(a, b) */
	emit_word(fc->m, enc_dab(OP_REMS, W64, REG_SCR0, r_a, r_b));
	if (!is_mod)
		emit_word(fc->m, enc_dab(OP_DIVS, W64, dst, r_a, r_b));
	else
		emit_mov(fc->m, dst, REG_SCR0);

	/* if r == 0 -> done */
	emit_branch(fc, OP_BZ, REG_SCR0, lbl_done);
	/* if (r ^ b) >= 0 -> done */
	emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR1, REG_SCR0, r_b));
	emit_const64(fc->m, REG_SCR2, 0);
	emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, REG_SCR1, REG_SCR2));
	emit_branch(fc, OP_BZ, REG_SCR1, lbl_done);

	/* adjust toward -infinity */
	if (!is_mod) {
		emit_const64(fc->m, REG_SCR2, 1);
		emit_word(fc->m, enc_dab(OP_SUB, W64, dst, dst, REG_SCR2));
	} else {
		emit_word(fc->m, enc_dab(OP_ADD, W64, dst, dst, r_b));
	}
	bind_label(fc, lbl_done);
}

static void emit_cmp_chain(cbc_fn_ctx *fc, int op, int swap, L args, int dst, int depth, L form)
{
	int n = list_length(args);
	L p;
	if (n < 2)
		ctil_error(form, "cbc: comparison requires at least 2 arguments");
	if (n == 2) {
		int r_a = temp_reg(depth, form);
		int r_b = temp_reg(depth + 1, form);
		compile_expr(fc, CAR(args), r_a, depth);
		compile_expr(fc, CAR(CDR(args)), r_b, depth + 1);
		if (swap)
			emit_word(fc->m, enc_dab(op, W64, dst, r_b, r_a));
		else
			emit_word(fc->m, enc_dab(op, W64, dst, r_a, r_b));
		return;
	}
	/* Multi-argument comparison: evaluate all args once, then pairwise check */
	{
		int i = 0;
		int lbl_false = new_label(fc);
		int lbl_done = new_label(fc);
		for (p = args; CONSP(p); p = CDR(p), i++)
			compile_expr(fc, CAR(p), temp_reg(depth + i, form), depth + i);
		for (i = 0; i < n - 1; i++) {
			int ra = temp_reg(depth + i, form);
			int rb = temp_reg(depth + i + 1, form);
			if (swap)
				emit_word(fc->m, enc_dab(op, W64, REG_SCR0, rb, ra));
			else
				emit_word(fc->m, enc_dab(op, W64, REG_SCR0, ra, rb));
			emit_branch(fc, OP_BZ, REG_SCR0, lbl_false);
		}
		emit_const64(fc->m, dst, 1);
		emit_branch(fc, OP_BR, 0, lbl_done);
		bind_label(fc, lbl_false);
		emit_const64(fc->m, dst, 0);
		bind_label(fc, lbl_done);
	}
}

static void emit_call_common(cbc_fn_ctx *fc, int is_host, int target_idx, int expected_nargs,
			     L args, int dst, int depth, L form)
{
	int nargs = list_length(args);
	int i;
	L p;

	if (nargs != expected_nargs)
		ctil_error(form, "cbc: wrong number of arguments (%d, expected %d)", nargs, expected_nargs);

	/* 1. Evaluate all arguments into temp regs above current depth */
	for (i = 0, p = args; i < nargs; i++, p = CDR(p))
		compile_expr(fc, CAR(p), temp_reg(depth + i, form), depth + i);

	/* 2. Save live caller temporaries r16..r(16+depth-1) into frame spill area */
	for (i = 0; i < depth; i++)
		emit_frame_st(fc->m, REG_TEMP_BASE + i, SPILL_BASE + i * 8);

	/* 3. Move argument values into r0..r(nargs-1) */
	for (i = 0; i < nargs; i++)
		emit_mov(fc->m, i, temp_reg(depth + i, form));

	/* 4. Emit call or hcall */
	if (is_host)
		emit_word(fc->m, enc_i(OP_HCALL, target_idx));
	else
		emit_call_fn(fc->m, target_idx);

	/* 5. Restore live caller temporaries */
	for (i = 0; i < depth; i++)
		emit_frame_ld(fc->m, REG_TEMP_BASE + i, SPILL_BASE + i * 8);

	/* 6. Move result from r0 into dst */
	emit_mov(fc->m, dst, 0);
}

static void compile_expr(cbc_fn_ctx *fc, L form, int dst, int depth)
{
	/* Self-evaluating atoms */
	if (form == NIL) {
		emit_const64(fc->m, dst, 0);
		return;
	}
	if (form == T) {
		emit_const64(fc->m, dst, 1);
		return;
	}
	if (INTP(form)) {
		emit_const64(fc->m, dst, iv_lo(INT_IV(form)));
		return;
	}
	if (SYMBOLP(form)) {
		cbc_local *loc = find_local(fc, form);
		if (loc) {
			emit_frame_ld(fc->m, dst, loc->frame_off);
			return;
		}
		if ((SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND)) {
			L v = SYM_VALUE(form);
			if (INTP(v)) {
				emit_const64(fc->m, dst, iv_lo(INT_IV(v)));
				return;
			}
			if (v == NIL) {
				emit_const64(fc->m, dst, 0);
				return;
			}
			if (v == T) {
				emit_const64(fc->m, dst, 1);
				return;
			}
		}
		{
			int gi = find_or_add_global(fc->m, form, form);
			if (fc->m->globs[gi].is_array) {
				emit_data_addr(fc->m, dst, fc->m->globs[gi].data_off);
			} else {
				emit_data_addr(fc->m, REG_SCR0, fc->m->globs[gi].data_off);
				emit_word(fc->m, enc_dai(OP_LD, W64, dst, REG_SCR0, 0));
			}
		}
		return;
	}
	if (!CONSP(form))
		ctil_error(form, "cbc: unsupported literal form");

	/* Intercept (setf (aref ...) ...) before macroexpansion for direct lowering */
	if (SYMBOLP(CAR(form)) && sym_is_cl(CAR(form), "SETF")) {
		L rest = CDR(form);
		if (CONSP(rest) && CONSP(CDR(rest)) && CDR(CDR(rest)) == NIL) {
			L place = CAR(rest);
			L val = CAR(CDR(rest));
			if (CONSP(place) && SYMBOLP(CAR(place)) &&
			    (sym_is_cl(CAR(place), "AREF") || sym_is_cl(CAR(place), "SVREF")) &&
			    list_length(CDR(place)) == 2) {
				emit_array_store(fc, nth(1, place), nth(2, place), val, dst, depth, form);
				return;
			}
		}
	}

	/* Intercept (wrap n x) directly (in case core:wrap macro isn't loaded) */
	if (SYMBOLP(CAR(form)) && sym_is_cl(CAR(form), "WRAP") && list_length(CDR(form)) == 2) {
		emit_ldb(fc, nth(1, form), mk_int64(0), nth(2, form), dst, depth, form);
		return;
	}

	/* Macroexpand user/prelude macros */
	form = macroexpand(form, fc->fenv);
	if (!CONSP(form)) {
		compile_expr(fc, form, dst, depth);
		return;
	}

	L op = CAR(form);
	L args = CDR(form);

	if (!SYMBOLP(op))
		ctil_error(form, "cbc: non-symbol operator in call");

	/* ---- Special forms ---- */

	if (op == S_QUOTE) {
		L q = CAR(args);
		if (q == NIL)
			emit_const64(fc->m, dst, 0);
		else if (q == T)
			emit_const64(fc->m, dst, 1);
		else if (INTP(q))
			emit_const64(fc->m, dst, iv_lo(INT_IV(q)));
		else
			ctil_error(form, "cbc: unsupported quoted datum");
		return;
	}

	if (op == S_DECLARE) {
		emit_const64(fc->m, dst, 0);
		return;
	}

	if (sym_is_cl(op, "PROGN")) {
		compile_progn(fc, args, dst, depth);
		return;
	}

	if (sym_is_cl(op, "LOCALLY")) {
		L decls = NIL;
		L body = parse_body(args, &decls, NULL);
		compile_progn(fc, body, dst, depth);
		return;
	}

	if (sym_is_cl(op, "THE")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: malformed THE form");
		compile_expr(fc, CAR(CDR(args)), dst, depth);
		return;
	}

	if (sym_is_cl(op, "VALUES")) {
		if (!CONSP(args))
			emit_const64(fc->m, dst, 0);
		else
			compile_expr(fc, CAR(args), dst, depth);
		return;
	}

	if (sym_is_cl(op, "MACROLET")) {
		L saved_fenv = fc->fenv;
		L decls = NIL;
		L body = parse_body(CDR(args), &decls, NULL);
		fc->fenv = fenv_add_macrolet(CAR(args), fc->fenv);
		compile_progn(fc, body, dst, depth);
		fc->fenv = saved_fenv;
		return;
	}

	if (sym_is_cl(op, "IF")) {
		int n = list_length(args);
		int lbl_else = new_label(fc);
		int lbl_end = new_label(fc);
		if (n != 2 && n != 3)
			ctil_error(form, "cbc: malformed IF form");
		compile_expr(fc, CAR(args), dst, depth);
		emit_branch(fc, OP_BZ, dst, lbl_else);
		compile_expr(fc, CAR(CDR(args)), dst, depth);
		emit_branch(fc, OP_BR, 0, lbl_end);
		bind_label(fc, lbl_else);
		if (n == 3)
			compile_expr(fc, CAR(CDR(CDR(args))), dst, depth);
		else
			emit_const64(fc->m, dst, 0);
		bind_label(fc, lbl_end);
		return;
	}

	if (sym_is_cl(op, "LET") || sym_is_cl(op, "LET*")) {
		int seq = sym_is_cl(op, "LET*");
		int saved_locals = fc->nlocals;
		L binds = CAR(args);
		L decls = NIL;
		L body = parse_body(CDR(args), &decls, NULL);
		int nbinds = list_length(binds);
		L b;

		if (nbinds < 0)
			ctil_error(form, "cbc: malformed LET bindings");

		if (seq) {
			for (b = binds; CONSP(b); b = CDR(b)) {
				L spec = CAR(b);
				L var = CONSP(spec) ? CAR(spec) : spec;
				L init = (CONSP(spec) && CONSP(CDR(spec))) ? CAR(CDR(spec)) : NIL;
				int32_t off = frame_alloc(fc, 8, 8);
				int r_tmp = temp_reg(depth, form);
				int is_arr = 0, eb = 8, es = 1;
				size_t alen = 0;

				if (!SYMBOLP(var))
					ctil_error(form, "cbc: LET* binding is not a symbol");
				if (CONSP(init) && SYMBOLP(CAR(init)) && sym_is_cl(CAR(init), "MAKE-ARRAY")) {
					emit_make_array(fc, CDR(init), r_tmp, depth, init, &eb, &es, &alen);
					is_arr = 1;
				} else {
					compile_expr(fc, init, r_tmp, depth);
				}
				emit_frame_st(fc->m, r_tmp, off);
				{
					cbc_local *loc = push_local(fc, var, off);
					if (is_arr) {
						loc->is_array = 1;
						loc->elem_bytes = eb;
						loc->elem_signed = es;
						loc->arr_len = alen;
					}
				}
			}
		} else {
			/* Parallel LET: evaluate all inits before adding bindings to env */
			cbc_local *pending = nbinds ? xrealloc(NULL, (size_t)nbinds * sizeof(cbc_local)) : NULL;
			int idx = 0;
			for (b = binds; CONSP(b); b = CDR(b), idx++) {
				L spec = CAR(b);
				L var = CONSP(spec) ? CAR(spec) : spec;
				L init = (CONSP(spec) && CONSP(CDR(spec))) ? CAR(CDR(spec)) : NIL;
				int32_t off = frame_alloc(fc, 8, 8);
				int r_tmp = temp_reg(depth, form);
				int is_arr = 0, eb = 8, es = 1;
				size_t alen = 0;

				if (!SYMBOLP(var)) {
					free(pending);
					ctil_error(form, "cbc: LET binding is not a symbol");
				}
				if (CONSP(init) && SYMBOLP(CAR(init)) && sym_is_cl(CAR(init), "MAKE-ARRAY")) {
					emit_make_array(fc, CDR(init), r_tmp, depth, init, &eb, &es, &alen);
					is_arr = 1;
				} else {
					compile_expr(fc, init, r_tmp, depth);
				}
				emit_frame_st(fc->m, r_tmp, off);
				pending[idx].sym = var;
				pending[idx].frame_off = off;
				pending[idx].is_array = is_arr;
				pending[idx].elem_bytes = eb;
				pending[idx].elem_signed = es;
				pending[idx].arr_len = alen;
			}
			for (idx = 0; idx < nbinds; idx++) {
				cbc_local *loc = push_local(fc, pending[idx].sym, pending[idx].frame_off);
				loc->is_array = pending[idx].is_array;
				loc->elem_bytes = pending[idx].elem_bytes;
				loc->elem_signed = pending[idx].elem_signed;
				loc->arr_len = pending[idx].arr_len;
			}
			free(pending);
		}

		apply_type_decls(fc, decls, saved_locals);
		compile_progn(fc, body, dst, depth);
		fc->nlocals = saved_locals;
		return;
	}

	if (sym_is_cl(op, "SETQ")) {
		L p = args;
		if (!CONSP(p)) {
			emit_const64(fc->m, dst, 0);
			return;
		}
		while (CONSP(p)) {
			L var = CAR(p);
			L val;
			cbc_local *loc;
			if (!SYMBOLP(var) || !CONSP(CDR(p)))
				ctil_error(form, "cbc: malformed SETQ");
			val = CAR(CDR(p));
			compile_expr(fc, val, dst, depth);
			loc = find_local(fc, var);
			if (loc) {
				emit_frame_st(fc->m, dst, loc->frame_off);
			} else {
				int gi = find_or_add_global(fc->m, var, form);
				if (fc->m->globs[gi].is_array)
					ctil_error(form, "cbc: cannot SETQ global array %s", SYM_NAME(var));
				emit_data_addr(fc->m, REG_SCR0, fc->m->globs[gi].data_off);
				emit_word(fc->m, enc_iab(OP_ST, W64, 0, REG_SCR0, dst));
			}
			p = CDR(CDR(p));
		}
		return;
	}

	if (sym_is_cl(op, "BLOCK")) {
		L name = CAR(args);
		int end_lbl = new_label(fc);
		if (!SYMBOLP(name))
			ctil_error(form, "cbc: BLOCK name must be a symbol");
		if (fc->nblocks == fc->cap_blocks) {
			fc->cap_blocks = fc->cap_blocks ? fc->cap_blocks * 2 : 16;
			fc->blocks = xrealloc(fc->blocks, (size_t)fc->cap_blocks * sizeof(cbc_block));
		}
		fc->blocks[fc->nblocks].name = name;
		fc->blocks[fc->nblocks].end_lbl = end_lbl;
		fc->blocks[fc->nblocks].dst_reg = dst;
		fc->nblocks++;

		compile_progn(fc, CDR(args), dst, depth);
		bind_label(fc, end_lbl);
		fc->nblocks--;
		return;
	}

	if (sym_is_cl(op, "RETURN-FROM")) {
		L name = CAR(args);
		L val = CONSP(CDR(args)) ? CAR(CDR(args)) : NIL;
		int i;
		for (i = fc->nblocks - 1; i >= 0; i--) {
			if (fc->blocks[i].name == name) {
				compile_expr(fc, val, fc->blocks[i].dst_reg, depth);
				emit_branch(fc, OP_BR, 0, fc->blocks[i].end_lbl);
				return;
			}
		}
		ctil_error(form, "cbc: RETURN-FROM unknown block %s", SYMBOLP(name) ? SYM_NAME(name) : "?");
		return;
	}

	if (sym_is_cl(op, "TAGBODY")) {
		int saved_tags = fc->ntags;
		L p;
		/* Pass 1: register all tags */
		for (p = args; CONSP(p); p = CDR(p)) {
			L item = CAR(p);
			if (!CONSP(item)) {
				if (fc->ntags == fc->cap_tags) {
					fc->cap_tags = fc->cap_tags ? fc->cap_tags * 2 : 16;
					fc->tags = xrealloc(fc->tags, (size_t)fc->cap_tags * sizeof(cbc_tag));
				}
				fc->tags[fc->ntags].tag = item;
				fc->tags[fc->ntags].lbl = new_label(fc);
				fc->ntags++;
			}
		}
		/* Pass 2: emit tags and statements */
		for (p = args; CONSP(p); p = CDR(p)) {
			L item = CAR(p);
			if (!CONSP(item)) {
				int i;
				for (i = fc->ntags - 1; i >= saved_tags; i--) {
					if (eql(fc->tags[i].tag, item)) {
						bind_label(fc, fc->tags[i].lbl);
						break;
					}
				}
			} else {
				compile_expr(fc, item, temp_reg(depth, item), depth);
			}
		}
		fc->ntags = saved_tags;
		emit_const64(fc->m, dst, 0);
		return;
	}

	if (sym_is_cl(op, "GO")) {
		L tag = CAR(args);
		int i;
		for (i = fc->ntags - 1; i >= 0; i--) {
			if (eql(fc->tags[i].tag, tag)) {
				emit_branch(fc, OP_BR, 0, fc->tags[i].lbl);
				return;
			}
		}
		ctil_error(form, "cbc: GO to unknown tag");
		return;
	}

	/* ---- Arithmetic & bitwise primitives ---- */

	if (sym_is_cl(op, "+")) {
		int n = list_length(args);
		if (n == 0) {
			emit_const64(fc->m, dst, 0);
		} else if (n == 1) {
			compile_expr(fc, CAR(args), dst, depth);
		} else {
			int r_acc = temp_reg(depth, form);
			int r_rhs = temp_reg(depth + 1, form);
			L p = CDR(args);
			compile_expr(fc, CAR(args), r_acc, depth);
			for (; CONSP(p); p = CDR(p)) {
				compile_expr(fc, CAR(p), r_rhs, depth + 1);
				emit_word(fc->m, enc_dab(OP_ADD, W64, r_acc, r_acc, r_rhs));
			}
			emit_mov(fc->m, dst, r_acc);
		}
		return;
	}

	if (sym_is_cl(op, "-")) {
		int n = list_length(args);
		if (n == 1) {
			int r_a = temp_reg(depth, form);
			compile_expr(fc, CAR(args), r_a, depth);
			emit_const64(fc->m, REG_SCR0, 0);
			emit_word(fc->m, enc_dab(OP_SUB, W64, dst, REG_SCR0, r_a));
		} else if (n >= 2) {
			int r_acc = temp_reg(depth, form);
			int r_rhs = temp_reg(depth + 1, form);
			L p = CDR(args);
			compile_expr(fc, CAR(args), r_acc, depth);
			for (; CONSP(p); p = CDR(p)) {
				compile_expr(fc, CAR(p), r_rhs, depth + 1);
				emit_word(fc->m, enc_dab(OP_SUB, W64, r_acc, r_acc, r_rhs));
			}
			emit_mov(fc->m, dst, r_acc);
		} else {
			ctil_error(form, "cbc: '-' requires at least 1 argument");
		}
		return;
	}

	if (sym_is_cl(op, "*")) {
		int n = list_length(args);
		if (n == 0) {
			emit_const64(fc->m, dst, 1);
		} else if (n == 1) {
			compile_expr(fc, CAR(args), dst, depth);
		} else {
			int r_acc = temp_reg(depth, form);
			int r_rhs = temp_reg(depth + 1, form);
			L p = CDR(args);
			compile_expr(fc, CAR(args), r_acc, depth);
			for (; CONSP(p); p = CDR(p)) {
				compile_expr(fc, CAR(p), r_rhs, depth + 1);
				emit_word(fc->m, enc_dab(OP_MUL, W64, r_acc, r_acc, r_rhs));
			}
			emit_mov(fc->m, dst, r_acc);
		}
		return;
	}

	if (sym_is_cl(op, "1+")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_word(fc->m, enc_dai(OP_ADDI, 0, dst, dst, 1));
		return;
	}

	if (sym_is_cl(op, "1-")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_word(fc->m, enc_dai(OP_ADDI, 0, dst, dst, -1));
		return;
	}

	if (sym_is_cl(op, "TRUNCATE")) {
		int n = list_length(args);
		if (n == 1) {
			compile_expr(fc, CAR(args), dst, depth);
		} else if (n == 2) {
			int r_a = temp_reg(depth, form);
			int r_b = temp_reg(depth + 1, form);
			compile_expr(fc, CAR(args), r_a, depth);
			compile_expr(fc, CAR(CDR(args)), r_b, depth + 1);
			emit_word(fc->m, enc_dab(OP_DIVS, W64, dst, r_a, r_b));
		} else {
			ctil_error(form, "cbc: TRUNCATE requires 1 or 2 arguments");
		}
		return;
	}

	if (sym_is_cl(op, "REM")) {
		int r_a = temp_reg(depth, form);
		int r_b = temp_reg(depth + 1, form);
		if (list_length(args) != 2)
			ctil_error(form, "cbc: REM requires 2 arguments");
		compile_expr(fc, CAR(args), r_a, depth);
		compile_expr(fc, CAR(CDR(args)), r_b, depth + 1);
		emit_word(fc->m, enc_dab(OP_REMS, W64, dst, r_a, r_b));
		return;
	}

	if (sym_is_cl(op, "FLOOR")) {
		int n = list_length(args);
		if (n == 1)
			compile_expr(fc, CAR(args), dst, depth);
		else if (n == 2)
			emit_floor_or_mod(fc, CAR(args), CAR(CDR(args)), 0, dst, depth, form);
		else
			ctil_error(form, "cbc: FLOOR requires 1 or 2 arguments");
		return;
	}

	if (sym_is_cl(op, "MOD")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: MOD requires 2 arguments");
		emit_floor_or_mod(fc, CAR(args), CAR(CDR(args)), 1, dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "LOGAND") || sym_is_cl(op, "LOGIOR") || sym_is_cl(op, "LOGXOR")) {
		int opc = sym_is_cl(op, "LOGAND") ? OP_AND : sym_is_cl(op, "LOGIOR") ? OP_OR : OP_XOR;
		uint64_t ident = sym_is_cl(op, "LOGAND") ? UINT64_MAX : 0ULL;
		int n = list_length(args);
		if (n == 0) {
			emit_const64(fc->m, dst, ident);
		} else if (n == 1) {
			compile_expr(fc, CAR(args), dst, depth);
		} else {
			int r_acc = temp_reg(depth, form);
			int r_rhs = temp_reg(depth + 1, form);
			L p = CDR(args);
			compile_expr(fc, CAR(args), r_acc, depth);
			for (; CONSP(p); p = CDR(p)) {
				compile_expr(fc, CAR(p), r_rhs, depth + 1);
				emit_word(fc->m, enc_dab(opc, W64, r_acc, r_acc, r_rhs));
			}
			emit_mov(fc->m, dst, r_acc);
		}
		return;
	}

	if (sym_is_cl(op, "LOGNOT")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, UINT64_MAX);
		emit_word(fc->m, enc_dab(OP_XOR, W64, dst, dst, REG_SCR0));
		return;
	}

	if (sym_is_cl(op, "ASH")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: ASH requires 2 arguments");
		emit_ash(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "LDB")) {
		L bspec = CAR(args);
		L x = CAR(CDR(args));
		if (list_length(args) != 2 || !CONSP(bspec) || !sym_is_cl(CAR(bspec), "BYTE") ||
		    list_length(CDR(bspec)) != 2)
			ctil_error(form, "cbc: LDB requires (ldb (byte size pos) x)");
		emit_ldb(fc, nth(1, bspec), nth(2, bspec), x, dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "LOGBITP")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: LOGBITP requires 2 arguments");
		emit_ldb(fc, mk_int64(1), CAR(args), CAR(CDR(args)), dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "LOGTEST")) {
		int r_a = temp_reg(depth, form);
		int r_b = temp_reg(depth + 1, form);
		if (list_length(args) != 2)
			ctil_error(form, "cbc: LOGTEST requires 2 arguments");
		compile_expr(fc, CAR(args), r_a, depth);
		compile_expr(fc, CAR(CDR(args)), r_b, depth + 1);
		emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR0, r_a, r_b));
		emit_const64(fc->m, REG_SCR1, 0);
		emit_word(fc->m, enc_dab(OP_NE, W64, dst, REG_SCR0, REG_SCR1));
		return;
	}

	/* ---- Comparisons & predicates ---- */

	if (sym_is_cl(op, "=") || sym_is_cl(op, "EQ") || sym_is_cl(op, "EQL")) {
		emit_cmp_chain(fc, OP_EQ, 0, args, dst, depth, form);
		return;
	}
	if (sym_is_cl(op, "/=")) {
		emit_cmp_chain(fc, OP_NE, 0, args, dst, depth, form);
		return;
	}
	if (sym_is_cl(op, "<")) {
		emit_cmp_chain(fc, OP_LTS, 0, args, dst, depth, form);
		return;
	}
	if (sym_is_cl(op, "<=")) {
		emit_cmp_chain(fc, OP_LES, 0, args, dst, depth, form);
		return;
	}
	if (sym_is_cl(op, ">")) {
		emit_cmp_chain(fc, OP_LTS, 1, args, dst, depth, form);
		return;
	}
	if (sym_is_cl(op, ">=")) {
		emit_cmp_chain(fc, OP_LES, 1, args, dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "ZEROP") || sym_is_cl(op, "NOT") || sym_is_cl(op, "NULL")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_EQ, W64, dst, dst, REG_SCR0));
		return;
	}

	if (sym_is_cl(op, "PLUSP")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_LTS, W64, dst, REG_SCR0, dst));
		return;
	}

	if (sym_is_cl(op, "MINUSP")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_LTS, W64, dst, dst, REG_SCR0));
		return;
	}

	if (sym_is_cl(op, "ABS")) {
		int lbl_pos = new_label(fc);
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, dst, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_pos);
		emit_word(fc->m, enc_dab(OP_SUB, W64, dst, REG_SCR0, dst));
		bind_label(fc, lbl_pos);
		return;
	}

	if (sym_is_cl(op, "MIN") || sym_is_cl(op, "MAX")) {
		int is_min = sym_is_cl(op, "MIN");
		int n = list_length(args);
		int r_acc = temp_reg(depth, form);
		int r_rhs = temp_reg(depth + 1, form);
		L p;
		if (n < 1)
			ctil_error(form, "cbc: %s requires at least 1 argument", SYM_NAME(op));
		compile_expr(fc, CAR(args), r_acc, depth);
		for (p = CDR(args); CONSP(p); p = CDR(p)) {
			int lbl_keep = new_label(fc);
			compile_expr(fc, CAR(p), r_rhs, depth + 1);
			if (is_min)
				emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR0, r_rhs, r_acc));
			else
				emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR0, r_acc, r_rhs));
			emit_branch(fc, OP_BZ, REG_SCR0, lbl_keep);
			emit_mov(fc->m, r_acc, r_rhs);
			bind_label(fc, lbl_keep);
		}
		emit_mov(fc->m, dst, r_acc);
		return;
	}

	/* ---- Array primitives ---- */

	if (sym_is_cl(op, "MAKE-ARRAY")) {
		emit_make_array(fc, args, dst, depth, form, NULL, NULL, NULL);
		return;
	}

	if (sym_is_cl(op, "AREF") || sym_is_cl(op, "SVREF") || sym_is_cl(op, "%AREF")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: 1D %s requires 2 arguments", SYM_NAME(op));
		emit_array_load(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "%SET-AREF") || sym_is_cl(op, "%SET-SVREF")) {
		if (list_length(args) != 3)
			ctil_error(form, "cbc: %s requires 3 arguments", SYM_NAME(op));
		emit_array_store(fc, nth(0, args), nth(1, args), nth(2, args), dst, depth, form);
		return;
	}

	if (sym_is_cl(op, "FUNCALL")) {
		/* Handle (funcall #'(setf aref) val arr idx) from SETF expansion */
		L target = CAR(args);
		if (CONSP(target) && CAR(target) == S_FUNCTION && CONSP(CDR(target))) {
			L fnref = CAR(CDR(target));
			if (CONSP(fnref) && sym_is_cl(CAR(fnref), "SETF") && CONSP(CDR(fnref)) &&
			    (sym_is_cl(CAR(CDR(fnref)), "AREF") || sym_is_cl(CAR(CDR(fnref)), "SVREF")) &&
			    list_length(CDR(args)) == 3) {
				L val = nth(1, args);
				L arr = nth(2, args);
				L idx = nth(3, args);
				emit_array_store(fc, arr, idx, val, dst, depth, form);
				return;
			}
		}
		ctil_error(form, "cbc: unsupported FUNCALL form");
		return;
	}

	if (sym_is_cl(op, "LENGTH")) {
		int eb = 8, es = 1;
		size_t alen = 0;
		if (list_length(args) != 1)
			ctil_error(form, "cbc: LENGTH requires 1 argument");
		query_array_info(fc, CAR(args), &eb, &es, &alen);
		if (alen == 0)
			ctil_error(form, "cbc: LENGTH requires an array with statically known size");
		emit_const64(fc->m, dst, (uint64_t)alen);
		return;
	}

	/* ---- Host calls (defhost -> hcall K) ---- */
	{
		L hentry = lookup_defhost(op);
		if (hentry != ABSENT) {
			int hi = find_or_add_host(fc->m, op, hentry, form);
			emit_call_common(fc, 1, hi, fc->m->hosts[hi].nargs, args, dst, depth, form);
			return;
		}
	}

	/* ---- User function calls ---- */
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		int fi = find_or_add_fn(fc->m, op, NULL, 0);
		emit_call_common(fc, 0, fi, fc->m->fns[fi].nargs, args, dst, depth, form);
		return;
	}

	ctil_error(form, "cbc: unsupported form or undefined function %s", SYM_NAME(op));
}

/* ---- Function compilation ----------------------------------------------- */

static void compile_function(cbc_mod *m, int fn_idx)
{
	cbc_fn *f = &m->fns[fn_idx];
	cbc_fn_ctx fc;
	L saved_pkg = code_pkg;
	L decls = NIL;
	L body, p;
	int i;
	size_t pro_li_idx;
	int epilogue_lbl;
	int32_t aligned_frame;

	memset(&fc, 0, sizeof fc);
	fc.m = m;
	fc.fn_sym = f->sym;
	fc.fenv = FN_FENV(f->fn);
	fc.frame_size = LOCAL_BASE;

	if (FN_PKG(f->fn) != ABSENT)
		code_pkg = FN_PKG(f->fn);

	f->word_idx = m->ncode;

	/* Prologue:
	 *   li r253, -frame_size    (patched after body)
	 *   add64 r255, r255, r253
	 *   st64 r254, 0(r255)
	 */
	pro_li_idx = emit_word(m, enc_di(OP_LI, REG_FP_SCR, 0));
	emit_word(m, enc_dab(OP_ADD, W64, REG_SP, REG_SP, REG_FP_SCR));
	emit_word(m, enc_iab(OP_ST, W64, 0, REG_SP, REG_LR));

	/* Spill incoming arguments r0..r(nargs-1) to frame slots */
	for (i = 0, p = FN_PARAMS(f->fn); i < f->nargs; i++, p = CDR(p)) {
		L psym = CAR(p);
		int32_t off = frame_alloc(&fc, 8, 8);
		if (!SYMBOLP(psym))
			ctil_error(f->fn, "cbc: non-symbol parameter in %s", SYM_NAME(f->sym));
		emit_frame_st(m, i, off);
		push_local(&fc, psym, off);
	}

	body = parse_body(FN_BODY(f->fn), &decls, NULL);
	apply_type_decls(&fc, decls, 0);

	/* Implicit (block <fn_sym> ...) around function body */
	epilogue_lbl = new_label(&fc);
	fc.cap_blocks = 16;
	fc.blocks = xrealloc(NULL, (size_t)fc.cap_blocks * sizeof(cbc_block));
	fc.blocks[0].name = f->sym;
	fc.blocks[0].end_lbl = epilogue_lbl;
	fc.blocks[0].dst_reg = 0; /* return value in r0 */
	fc.nblocks = 1;

	compile_progn(&fc, body, 0, 0);

	bind_label(&fc, epilogue_lbl);
	patch_branches(&fc);

	/* Finalize 16-byte aligned frame size */
	aligned_frame = (fc.frame_size + 15) & ~15;
	m->code[pro_li_idx] = enc_di(OP_LI, REG_FP_SCR, -aligned_frame);

	/* Epilogue:
	 *   ld64 r254, 0(r255)
	 *   li r253, +frame_size
	 *   add64 r255, r255, r253
	 *   jr r254
	 */
	emit_word(m, enc_dai(OP_LD, W64, REG_LR, REG_SP, 0));
	emit_word(m, enc_di(OP_LI, REG_FP_SCR, aligned_frame));
	emit_word(m, enc_dab(OP_ADD, W64, REG_SP, REG_SP, REG_FP_SCR));
	emit_word(m, enc_a(OP_JR, REG_LR));

	f->compiled = 1;
	code_pkg = saved_pkg;

	free(fc.locals);
	free(fc.blocks);
	free(fc.tags);
	free(fc.lbl_pos);
	free(fc.patches);
}

/* ---- Binary CBCEXE04 serialization -------------------------------------- */

static void write_le64(FILE *out, uint64_t v)
{
	unsigned char b[8];
	int i;
	for (i = 0; i < 8; i++)
		b[i] = (unsigned char)((v >> (8 * i)) & 0xFFu);
	if (fwrite(b, 1, 8, out) != 8)
		ctil_error(ABSENT, "cbc: write failed");
}

static void write_padded8(FILE *out, const char *s, size_t n)
{
	static const unsigned char zeros[8] = {0, 0, 0, 0, 0, 0, 0, 0};
	size_t pad = (8 - (n & 7)) & 7;
	if (n && fwrite(s, 1, n, out) != n)
		ctil_error(ABSENT, "cbc: write failed");
	if (pad && fwrite(zeros, 1, pad, out) != pad)
		ctil_error(ABSENT, "cbc: write failed");
}

static L cbc_program_entries(void)
{
	L var = sym_in("CORE", "*CTIL-ENTRIES*");
	if (var == ABSENT)
		var = sym_in("COMMON-LISP-USER", "*CTIL-ENTRIES*");
	if (var == ABSENT || !(SYM_FLAGS(var) & SF_BOUND) || SYM_VALUE(var) == NIL)
		ctil_error(ABSENT, "cbc: no entry points (define-entry)");
	return SYM_VALUE(var);
}

void lower_program_cbc(FILE *out, const char *resolutes, int native_mode)
{
	cbc_mod m;
	L entries, e;
	int main_idx = -1;
	int has_stub = 0;
	int fi;
	size_t i;
	uint64_t data_base, host_table_addr = 0;
	uint64_t pad_words = 0, data_words = 0, total_words = 0;
	uint64_t entry_addr = 0;
	uint64_t flags = native_mode ? 3ULL : 0ULL;

	(void)resolutes;
	memset(&m, 0, sizeof m);
	m.native_mode = native_mode;

	entries = cbc_program_entries();

	/* Collect all entry points */
	for (e = entries; CONSP(e); e = CDR(e)) {
		L pair = CAR(e);
		L sym = car(pair);
		L cname_obj = cdr(pair);
		const char *cname = STRP(cname_obj) ? STR_P(cname_obj) : SYM_NAME(sym);
		int idx = find_or_add_fn(&m, sym, cname, 1);
		if (strcmp(cname, "main") == 0)
			main_idx = idx;
	}
	if (main_idx < 0 && m.nfns > 0)
		main_idx = 0;

	/* Emit 2-word _start stub (call main; halt) if main takes 0 args */
	if (main_idx >= 0 && m.fns[main_idx].nargs == 0) {
		has_stub = 1;
		emit_call_fn(&m, main_idx);
		emit_word(&m, enc_none(OP_HALT));
	}

	/* Compile all reachable functions */
	for (fi = 0; fi < m.nfns; fi++)
		compile_function(&m, fi);

	/* Compute data_base (page-aligned in native_mode, contiguous otherwise) */
	if (native_mode) {
		uint64_t code_end = CBC_BASE + (uint64_t)m.ncode * 8ULL;
		data_base = (code_end + 4095ULL) & ~4095ULL;
		pad_words = (data_base - code_end) / 8ULL;
	} else {
		data_base = CBC_BASE + (uint64_t)m.ncode * 8ULL;
		pad_words = 0;
	}

	/* Emit host table into data segment (native_mode with defhost calls) */
	if (m.nhosts > 0) {
		uint64_t htab_off;
		int hi;
		for (hi = 0; hi < m.nhosts; hi++) {
			m.hosts[hi].name_off = data_add_cstr(&m, m.hosts[hi].cname);
			m.hosts[hi].sig_off = data_add_cstr(&m, m.hosts[hi].sig);
		}
		htab_off = data_alloc(&m, (size_t)m.nhosts * 24, 8);
		host_table_addr = data_base + htab_off;
		for (hi = 0; hi < m.nhosts; hi++) {
			uint64_t eoff = htab_off + (uint64_t)hi * 24ULL;
			data_put_le(&m, eoff + 0, data_base + m.hosts[hi].name_off, 8);
			data_put_le(&m, eoff + 8, data_base + m.hosts[hi].sig_off, 8);
			data_put_le(&m, eoff + 16, 0, 8);
		}
	}

	/* Patch call relocations */
	for (i = 0; i < m.ncrelocs; i++) {
		size_t widx = m.crelocs[i].word_idx;
		size_t target = m.fns[m.crelocs[i].fn_idx].word_idx;
		int32_t rel = (int32_t)(((int64_t)target - (int64_t)widx) * 8);
		m.code[widx] = enc_i(OP_CALL, rel);
	}

	/* Patch data address relocations */
	for (i = 0; i < m.ndrelocs; i++) {
		size_t widx = m.drelocs[i].word_idx;
		int rd = m.drelocs[i].rd;
		uint64_t addr = data_base + m.drelocs[i].data_off;
		m.code[widx] = enc_di(OP_LI, rd, (int32_t)(uint32_t)addr);
		m.code[widx + 1] = enc_di(OP_LIH, rd, (int32_t)(uint32_t)(addr >> 32));
	}

	/* Build symbol table */
	if (has_stub)
		add_sym(&m, CBC_BASE, 1, "__xcc_start", "i:");
	for (fi = 0; fi < m.nfns; fi++) {
		uint64_t faddr = CBC_BASE + (uint64_t)m.fns[fi].word_idx * 8ULL;
		char sigbuf[16];
		int a;
		sigbuf[0] = 'i';
		sigbuf[1] = ':';
		for (a = 0; a < m.fns[fi].nargs; a++)
			sigbuf[2 + a] = 'i';
		sigbuf[2 + m.fns[fi].nargs] = '\0';
		if (m.fns[fi].is_entry) {
			add_sym(&m, faddr, 1, m.fns[fi].cname, sigbuf);
		} else {
			char *nm = mangle_cname("fn", m.fns[fi].sym);
			add_sym(&m, faddr, 3, nm, sigbuf);
			free(nm);
		}
	}

	/* Entry address */
	if (has_stub)
		entry_addr = CBC_BASE;
	else if (main_idx >= 0 && !native_mode)
		entry_addr = CBC_BASE + (uint64_t)m.fns[main_idx].word_idx * 8ULL;
	else
		entry_addr = 0;

	/* Pad data to 8-byte word boundary */
	if (m.ndata & 7)
		data_alloc(&m, 8 - (m.ndata & 7), 1);
	data_words = (uint64_t)(m.ndata / 8);
	total_words = (uint64_t)m.ncode + pad_words + data_words;

	if (out) {
		uint64_t symoff = (uint64_t)CBC_HEADER_WORDS * 8ULL + total_words * 8ULL;

		/* 14-word CBCEXE04 header */
		write_le64(out, CBC_MAGIC);            /* 0: magic */
		write_le64(out, CBC_BASE);             /* 1: base */
		write_le64(out, entry_addr);           /* 2: entry */
		write_le64(out, total_words);          /* 3: img_nword */
		write_le64(out, flags);                /* 4: flags */
		write_le64(out, 0);                    /* 5: tls_size */
		write_le64(out, 0);                    /* 6: tls_init */
		write_le64(out, 0);                    /* 7: tls_init_size */
		write_le64(out, 0);                    /* 8: bss */
		write_le64(out, host_table_addr);      /* 9: img_hosts */
		write_le64(out, (uint64_t)m.nhosts);   /* 10: nhost */
		write_le64(out, (uint64_t)m.ncode);    /* 11: img_ncode */
		write_le64(out, symoff);               /* 12: symoff */
		write_le64(out, (uint64_t)m.nsyms);    /* 13: nisy */

		/* Code words */
		for (i = 0; i < m.ncode; i++)
			write_le64(out, m.code[i]);

		/* Page-alignment padding words (native_mode) */
		for (i = 0; i < (size_t)pad_words; i++)
			write_le64(out, 0);

		/* Data bytes */
		if (m.ndata && fwrite(m.data, 1, m.ndata, out) != m.ndata)
			ctil_error(ABSENT, "cbc: write failed");

		/* Symbol table */
		for (i = 0; i < m.nsyms; i++) {
			size_t nlen = strlen(m.syms[i].name);
			size_t slen = m.syms[i].sig ? strlen(m.syms[i].sig) : 0;
			write_le64(out, m.syms[i].addr);
			write_le64(out, m.syms[i].flags);
			write_le64(out, (uint64_t)nlen);
			write_le64(out, (uint64_t)slen);
			write_padded8(out, m.syms[i].name, nlen);
			if (slen)
				write_padded8(out, m.syms[i].sig, slen);
		}
	}

	/* Cleanup */
	for (fi = 0; fi < m.nfns; fi++)
		free(m.fns[fi].cname);
	free(m.fns);
	free(m.globs);
	for (fi = 0; fi < m.nhosts; fi++) {
		free(m.hosts[fi].cname);
		free(m.hosts[fi].sig);
	}
	free(m.hosts);
	free(m.crelocs);
	free(m.drelocs);
	for (i = 0; i < m.nsyms; i++) {
		free(m.syms[i].name);
		free(m.syms[i].sig);
	}
	free(m.syms);
	free(m.code);
	free(m.data);
}
