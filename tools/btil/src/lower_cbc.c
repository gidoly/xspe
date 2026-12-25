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
#define OP_FADD  0x40
#define OP_FSUB  0x41
#define OP_FMUL  0x42
#define OP_FDIV  0x43
#define OP_FSQRT 0x44
#define OP_FEQ   0x48
#define OP_FNE   0x49
#define OP_FLT   0x4A
#define OP_FLE   0x4B
#define OP_FCVT  0x4C
#define OP_ITOF  0x4D
#define OP_UTOF  0x4E
#define OP_FTOI  0x4F
#define OP_FTOU  0x50

/* Value kind tracked across expressions, locals, globals, and struct fields */
enum {
	VK_INT = 0,
	VK_F32 = 1,
	VK_F64 = 2
};

/* Register convention (matches tools/xcc) */
#define REG_ARGC      8  /* actual arg count for &optional callees */
#define REG_TEMP_BASE 16
#define REG_TEMP_MAX  48 /* r16..r63 expression stack (48 slots) */
#define REG_SCR0      240
#define REG_SCR1      241
#define REG_SCR2      242
#define REG_SCR3      243
#define REG_SCR4      244
#define REG_TP        252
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
	int fn_idx;
} cbc_local_fn;

typedef struct {
	L sym;
	L fn;
	char *cname;      /* exported C name (or unique local name for flet/labels) */
	int is_entry;
	int nargs;        /* max positional args (nreq + nopt) */
	int min_args;     /* required args (nreq) */
	int nopt;         /* number of &optional args */
	int ret_kind;     /* VK_INT, VK_F32, VK_F64 */
	unsigned taken;   /* the kinds that callers were compiled with, a bit each (take_ret_kind) */
	size_t word_idx;  /* start word index in code[] */
	int compiled;
	/* Non-capturing local helper (flet/labels/lambda) overrides */
	int is_local_fn;
	L params_override;
	L body_override;
	L fenv_override;
	L pkg_override;
	cbc_local_fn *init_local_fns;
	int ninit_local_fns;
} cbc_fn;

typedef struct {
	L sym;
	uint64_t data_off; /* byte offset from data_base (or TLS base if is_tls) */
	int is_array;
	int is_struct;
	int is_tls;
	int val_kind;      /* VK_INT, VK_F32, VK_F64 */
	int elem_bytes;    /* 1, 2, 4, 8 */
	int elem_signed;
	size_t arr_len;
	L struct_type;
} cbc_global;

typedef struct {
	L name;
	L initform;
	uint32_t offset;
	uint32_t size;
	uint32_t align;
	int val_kind;      /* VK_INT, VK_F32, VK_F64 */
	int is_array;
	int elem_bytes;    /* 1, 2, 4, 8 */
	int elem_signed;
	int int_signed;    /* -1 unknown, 0 declared unsigned, 1 declared signed */
	int int_bits;      /* 1..64; 64 if unknown */
	size_t arr_len;
	L struct_type;     /* non-NIL if field holds a nested defstruct pointer */
} cbc_struct_field;

typedef struct {
	L sym;
	L parent;          /* :include parent struct symbol, or NIL */
	cbc_struct_field *fields;
	int nfields;
	uint32_t size;
	uint32_t align;
} cbc_struct_def;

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
	size_t word_idx;
	int rd;
	int fn_idx;
} cbc_fn_reloc;

typedef struct {
	uint64_t data_off;
	int is_tls;
	int fn_idx;
} cbc_data_fn_reloc;

typedef struct {
	uint64_t data_off;
	int is_tls;
	uint64_t target_off;
} cbc_data_ptr_reloc;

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

	/* TLS initial image bytes (define-tls -> r252 + offset) */
	unsigned char *tls_data;
	size_t ntls, cap_tls;

	/* functions */
	cbc_fn *fns;
	int nfns, cap_fns;
	const int *seed;  /* each function's return kind as the round before compiled it (lower_program_cbc) */
	int nseed;

	/* globals */
	cbc_global *globs;
	int nglobs, cap_globs;

	/* struct layouts (defstruct) */
	cbc_struct_def *structs;
	int nstructs, cap_structs;

	/* host calls (defhost in native_mode) */
	cbc_host *hosts;
	int nhosts, cap_hosts;

	/* relocations */
	cbc_call_reloc *crelocs;
	size_t ncrelocs, cap_crelocs;

	cbc_data_reloc *drelocs;
	size_t ndrelocs, cap_drelocs;

	cbc_fn_reloc *frelocs;
	size_t nfrelocs, cap_frelocs;

	cbc_data_fn_reloc *dfrelocs;
	size_t ndfrelocs, cap_dfrelocs;

	cbc_data_ptr_reloc *dprelocs;
	size_t ndprelocs, cap_dprelocs;

	/* symbol table */
	cbc_sym *syms;
	size_t nsyms, cap_syms;
} cbc_mod;

/* Per-function state */
typedef struct {
	L sym;
	int32_t frame_off;
	int is_array;
	int val_kind;
	int elem_bytes;
	int elem_signed;
	int int_signed;    /* -1 unknown, 0 declared unsigned, 1 declared signed */
	int int_bits;      /* 1..64; 64 if unknown */
	int has_len;
	size_t arr_len;
	L struct_type;
} cbc_local;

typedef struct {
	L name;
	int end_lbl;
	int dst_reg;
	int ret_vk;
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

	cbc_local_fn *local_fns;
	int nlocal_fns, cap_local_fns;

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

static void emit_fn_addr(cbc_mod *m, int rd, int fn_idx)
{
	size_t idx = emit_word(m, enc_di(OP_LI, rd, 0));
	emit_word(m, enc_di(OP_LIH, rd, 0));
	if (m->nfrelocs == m->cap_frelocs) {
		m->cap_frelocs = m->cap_frelocs ? m->cap_frelocs * 2 : 32;
		m->frelocs = xrealloc(m->frelocs, m->cap_frelocs * sizeof(cbc_fn_reloc));
	}
	m->frelocs[m->nfrelocs].word_idx = idx;
	m->frelocs[m->nfrelocs].rd = rd;
	m->frelocs[m->nfrelocs].fn_idx = fn_idx;
	m->nfrelocs++;
}

static void add_data_fn_reloc(cbc_mod *m, int is_tls, uint64_t data_off, int fn_idx)
{
	if (m->ndfrelocs == m->cap_dfrelocs) {
		m->cap_dfrelocs = m->cap_dfrelocs ? m->cap_dfrelocs * 2 : 32;
		m->dfrelocs = xrealloc(m->dfrelocs, m->cap_dfrelocs * sizeof(cbc_data_fn_reloc));
	}
	m->dfrelocs[m->ndfrelocs].data_off = data_off;
	m->dfrelocs[m->ndfrelocs].is_tls = is_tls;
	m->dfrelocs[m->ndfrelocs].fn_idx = fn_idx;
	m->ndfrelocs++;
}

static void add_data_ptr_reloc(cbc_mod *m, int is_tls, uint64_t data_off, uint64_t target_off)
{
	if (m->ndprelocs == m->cap_dprelocs) {
		m->cap_dprelocs = m->cap_dprelocs ? m->cap_dprelocs * 2 : 32;
		m->dprelocs = xrealloc(m->dprelocs, m->cap_dprelocs * sizeof(cbc_data_ptr_reloc));
	}
	m->dprelocs[m->ndprelocs].data_off = data_off;
	m->dprelocs[m->ndprelocs].is_tls = is_tls;
	m->dprelocs[m->ndprelocs].target_off = target_off;
	m->ndprelocs++;
}

static uint32_t f32_to_bits(float v)
{
	uint32_t u;
	memcpy(&u, &v, sizeof u);
	return u;
}

static uint64_t f64_to_bits(double v)
{
	uint64_t u;
	memcpy(&u, &v, sizeof u);
	return u;
}

static int query_int_info(cbc_fn_ctx *fc, L expr, int depth, int *out_bits);
static int query_int_signedness(cbc_fn_ctx *fc, L expr, int depth);

static void emit_coerce_val_signed(cbc_mod *m, int reg, int from_k, int to_k, int is_unsigned)
{
	if (from_k == to_k)
		return;
	if (from_k == VK_INT && to_k == VK_F32)
		emit_word(m, enc_da(is_unsigned ? OP_UTOF : OP_ITOF, W32, reg, reg));
	else if (from_k == VK_INT && to_k == VK_F64)
		emit_word(m, enc_da(is_unsigned ? OP_UTOF : OP_ITOF, W64, reg, reg));
	else if (from_k == VK_F32 && to_k == VK_F64)
		emit_word(m, enc_da(OP_FCVT, W64, reg, reg));
	else if (from_k == VK_F64 && to_k == VK_F32)
		emit_word(m, enc_da(OP_FCVT, W32, reg, reg));
	else if (from_k == VK_F32 && to_k == VK_INT)
		emit_word(m, enc_da(OP_FTOI, W32, reg, reg));
	else if (from_k == VK_F64 && to_k == VK_INT)
		emit_word(m, enc_da(OP_FTOI, W64, reg, reg));
}

static void emit_coerce_val(cbc_mod *m, int reg, int from_k, int to_k)
{
	emit_coerce_val_signed(m, reg, from_k, to_k, 0);
}

static void emit_coerce_val_expr(cbc_fn_ctx *fc, L expr, int reg, int from_k, int to_k)
{
	int is_u = (from_k == VK_INT && (to_k == VK_F32 || to_k == VK_F64))
		   ? (query_int_signedness(fc, expr, 0) == 0)
		   : 0;
	emit_coerce_val_signed(fc->m, reg, from_k, to_k, is_u);
}

static uint64_t tls_alloc(cbc_mod *m, size_t nbytes, size_t align)
{
	size_t off;
	if (align < 1)
		align = 1;
	off = (m->ntls + align - 1) & ~(align - 1);
	if (off + nbytes > m->cap_tls) {
		size_t ncap = m->cap_tls ? m->cap_tls * 2 : 256;
		while (ncap < off + nbytes)
			ncap *= 2;
		m->tls_data = xrealloc(m->tls_data, ncap);
		m->cap_tls = ncap;
	}
	if (off > m->ntls)
		memset(m->tls_data + m->ntls, 0, off - m->ntls);
	memset(m->tls_data + off, 0, nbytes);
	m->ntls = off + nbytes;
	return (uint64_t)off;
}

static void tls_put_le(cbc_mod *m, uint64_t off, uint64_t val, int nbytes)
{
	int i;
	for (i = 0; i < nbytes; i++)
		m->tls_data[off + (uint64_t)i] = (unsigned char)((val >> (8 * i)) & 0xFFu);
}

static void emit_tls_addr(cbc_mod *m, int rd, uint64_t tls_off)
{
	if (tls_off <= 32767ULL) {
		emit_word(m, enc_dai(OP_ADDI, 0, rd, REG_TP, (int16_t)tls_off));
	} else {
		emit_const64(m, REG_FP_SCR, tls_off);
		emit_word(m, enc_dab(OP_ADD, W64, rd, REG_TP, REG_FP_SCR));
	}
}

static void emit_base_ld(cbc_mod *m, int w, int rd, int base_reg, uint64_t off)
{
	if (off <= 32767ULL) {
		emit_word(m, enc_dai(OP_LD, w, rd, base_reg, (int16_t)off));
	} else {
		emit_const64(m, REG_FP_SCR, off);
		emit_word(m, enc_dab(OP_ADD, W64, REG_FP_SCR, base_reg, REG_FP_SCR));
		emit_word(m, enc_dai(OP_LD, w, rd, REG_FP_SCR, 0));
	}
}

static void emit_base_st(cbc_mod *m, int w, int rb, int base_reg, uint64_t off)
{
	if (off <= 32767ULL) {
		emit_word(m, enc_iab(OP_ST, w, (int16_t)off, base_reg, rb));
	} else {
		emit_const64(m, REG_FP_SCR, off);
		emit_word(m, enc_dab(OP_ADD, W64, REG_FP_SCR, base_reg, REG_FP_SCR));
		emit_word(m, enc_iab(OP_ST, w, 0, REG_FP_SCR, rb));
	}
}

static void emit_base_addr(cbc_mod *m, int rd, int base_reg, uint64_t off)
{
	if (off == 0) {
		emit_mov(m, rd, base_reg);
	} else if (off <= 32767ULL) {
		emit_word(m, enc_dai(OP_ADDI, 0, rd, base_reg, (int16_t)off));
	} else {
		emit_const64(m, REG_FP_SCR, off);
		emit_word(m, enc_dab(OP_ADD, W64, rd, base_reg, REG_FP_SCR));
	}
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

static uint64_t data_add_str(cbc_mod *m, const char *s, size_t n)
{
	uint64_t off = data_alloc(m, n + 1, 1);
	if (n)
		memcpy(m->data + off, s, n);
	m->data[off + n] = '\0';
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
	spec = expand_deftype(spec, spec);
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

static int parse_float_type_spec(L spec)
{
	spec = expand_deftype(spec, spec);
	if (SYMBOLP(spec)) {
		const char *n = SYM_NAME(spec);
		if (!strcmp(n, "SINGLE-FLOAT") || !strcmp(n, "SHORT-FLOAT") || !strcmp(n, "F32"))
			return VK_F32;
		if (!strcmp(n, "DOUBLE-FLOAT") || !strcmp(n, "LONG-FLOAT") || !strcmp(n, "F64"))
			return VK_F64;
	}
	return VK_INT;
}

static L cbc_sym_getprop(L sym, const char *prop_name)
{
	L p;
	if (!SYMBOLP(sym))
		return NIL;
	for (p = SYM_PLIST(sym); CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
		if (SYMBOLP(CAR(p)) && strcmp(SYM_NAME(CAR(p)), prop_name) == 0)
			return CAR(CDR(p));
	}
	return NIL;
}

static int is_tls_global(L sym)
{
	L var = sym_in("CORE", "*CTIL-TLS-GLOBALS*");
	L p;
	if (var == ABSENT || !(SYM_FLAGS(var) & SF_BOUND))
		return 0;
	for (p = SYM_VALUE(var); CONSP(p); p = CDR(p)) {
		if (CAR(p) == sym)
			return 1;
	}
	return 0;
}

static int fn_is_struct_accessor(L fsym, L *tsym_out, int *slot_out, int *is_set_out)
{
	L fn, body, e, tsym, idxf;
	int is_set = 0;
	if (!SYMBOLP(fsym) || !(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		return 0;
	fn = SYM_FN(fsym);
	body = parse_body(FN_BODY(fn), NULL, NULL);
	if (!CONSP(body) || CDR(body) != NIL)
		return 0;
	e = CAR(body);
	for (;;) {
		if (CONSP(e) && SYMBOLP(CAR(e)) && sym_is_cl(CAR(e), "BLOCK") &&
		    CONSP(CDR(e)) && CONSP(CDR(CDR(e))) && CDR(CDR(CDR(e))) == NIL) {
			e = CAR(CDR(CDR(e)));
			continue;
		}
		if (CONSP(e) && SYMBOLP(CAR(e)) && sym_is_cl(CAR(e), "THE") &&
		    CONSP(CDR(e)) && CONSP(CDR(CDR(e)))) {
			e = CAR(CDR(CDR(e)));
			continue;
		}
		break;
	}
	if (!CONSP(e) || !SYMBOLP(CAR(e)))
		return 0;
	if (sym_is_cl(CAR(e), "%STRUCT-REF"))
		is_set = 0;
	else if (sym_is_cl(CAR(e), "%STRUCT-SET"))
		is_set = 1;
	else
		return 0;
	if (list_length(CDR(e)) < 3)
		return 0;
	tsym = nth(2, e);
	idxf = nth(3, e);
	if (CONSP(tsym) && CAR(tsym) == S_QUOTE && CONSP(CDR(tsym)))
		tsym = CAR(CDR(tsym));
	if (!SYMBOLP(tsym) || !INTP(idxf))
		return 0;
	if (tsym_out)
		*tsym_out = tsym;
	if (slot_out)
		*slot_out = (int)iv_lo(INT_IV(idxf));
	if (is_set_out)
		*is_set_out = is_set;
	return 1;
}

static int fn_is_struct_ctor(L fsym, L *tsym_out, L *make_form_out)
{
	L fn, body, e, tsym;
	if (!SYMBOLP(fsym) || !(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		return 0;
	fn = SYM_FN(fsym);
	body = parse_body(FN_BODY(fn), NULL, NULL);
	if (!CONSP(body) || CDR(body) != NIL)
		return 0;
	e = CAR(body);
	for (;;) {
		if (CONSP(e) && SYMBOLP(CAR(e)) && sym_is_cl(CAR(e), "BLOCK") &&
		    CONSP(CDR(e)) && CONSP(CDR(CDR(e))) && CDR(CDR(CDR(e))) == NIL) {
			e = CAR(CDR(CDR(e)));
			continue;
		}
		if (CONSP(e) && SYMBOLP(CAR(e)) && sym_is_cl(CAR(e), "THE") &&
		    CONSP(CDR(e)) && CONSP(CDR(CDR(e)))) {
			e = CAR(CDR(CDR(e)));
			continue;
		}
		break;
	}
	if (!CONSP(e) || !SYMBOLP(CAR(e)) || !sym_is_cl(CAR(e), "%MAKE-STRUCT"))
		return 0;
	if (!CONSP(CDR(e)))
		return 0;
	tsym = CAR(CDR(e));
	if (CONSP(tsym) && CAR(tsym) == S_QUOTE && CONSP(CDR(tsym)))
		tsym = CAR(CDR(tsym));
	if (!SYMBOLP(tsym))
		return 0;
	if (tsym_out)
		*tsym_out = tsym;
	if (make_form_out)
		*make_form_out = e;
	return 1;
}

static int parse_const_int(L form, int64_t *out);

static int parse_elem_type_spec_ex(L spec, int *elem_bytes, int *elem_signed, int *val_kind)
{
	int bits = 0, sgn = 0;
	int fk;
	spec = expand_deftype(spec, spec);
	fk = parse_float_type_spec(spec);
	if (fk != VK_INT) {
		*elem_bytes = (fk == VK_F64) ? 8 : 4;
		*elem_signed = 0;
		if (val_kind)
			*val_kind = fk;
		return 1;
	}
	if (SYMBOLP(spec) &&
	    (sym_is_cl(spec, "CHARACTER") || sym_is_cl(spec, "BASE-CHAR") || sym_is_cl(spec, "STANDARD-CHAR"))) {
		*elem_bytes = 1;
		*elem_signed = 0;
		if (val_kind)
			*val_kind = VK_INT;
		return 1;
	}
	if (spec == T ||
	    (SYMBOLP(spec) && sym_is_cl(spec, "FUNCTION")) ||
	    (CONSP(spec) && SYMBOLP(CAR(spec)) && sym_is_cl(CAR(spec), "FUNCTION"))) {
		*elem_bytes = 8;
		*elem_signed = 0;
		if (val_kind)
			*val_kind = VK_INT;
		return 1;
	}
	if (!parse_int_type_spec(spec, &bits, &sgn))
		return 0;
	*elem_bytes = bits <= 8 ? 1 : bits <= 16 ? 2 : bits <= 32 ? 4 : 8;
	*elem_signed = sgn;
	if (val_kind)
		*val_kind = VK_INT;
	return 1;
}

static L parse_struct_type_spec(L spec)
{
	spec = expand_deftype(spec, spec);
	if (SYMBOLP(spec) && spec != NIL && spec != T && cbc_sym_getprop(spec, "%STRUCT-SLOTS") != NIL)
		return spec;
	if (CONSP(spec) && SYMBOLP(CAR(spec)) && sym_is_cl(CAR(spec), "OR")) {
		L p;
		for (p = CDR(spec); CONSP(p); p = CDR(p)) {
			L s = parse_struct_type_spec(CAR(p));
			if (s != NIL)
				return s;
		}
	}
	return NIL;
}

static cbc_struct_def *get_or_build_struct(cbc_mod *m, L sname, L form)
{
	int i, nslots, start_i = 0, parent_idx = -1, sd_idx;
	L slots, parent, p;
	cbc_struct_def *sd;
	uint32_t off = 0, max_align = 1;

	for (i = 0; i < m->nstructs; i++)
		if (m->structs[i].sym == sname)
			return &m->structs[i];

	slots = cbc_sym_getprop(sname, "%STRUCT-SLOTS");
	if (slots == NIL)
		ctil_error(form, "cbc: unknown defstruct type %s", SYMBOLP(sname) ? SYM_NAME(sname) : "?");

	nslots = list_length(slots);
	if (nslots < 0)
		ctil_error(form, "cbc: malformed %%STRUCT-SLOTS for %s", SYM_NAME(sname));

	/* Build :include parent layout first (before growing m->structs) */
	parent = cbc_sym_getprop(sname, "%STRUCT-INCLUDE");
	if (parent != NIL && SYMBOLP(parent) && parent != sname) {
		cbc_struct_def *psd = get_or_build_struct(m, parent, form);
		parent_idx = (int)(psd - m->structs);
	}

	if (m->nstructs == m->cap_structs) {
		m->cap_structs = m->cap_structs ? m->cap_structs * 2 : 16;
		m->structs = xrealloc(m->structs, (size_t)m->cap_structs * sizeof(cbc_struct_def));
	}
	sd_idx = m->nstructs++;
	sd = &m->structs[sd_idx];
	sd->sym = sname;
	sd->parent = (parent_idx >= 0) ? parent : NIL;
	sd->nfields = nslots;
	sd->fields = nslots ? xrealloc(NULL, (size_t)nslots * sizeof(cbc_struct_field)) : NULL;

	p = slots;
	if (parent_idx >= 0) {
		cbc_struct_def *psd = &m->structs[parent_idx];
		int pn = psd->nfields < nslots ? psd->nfields : nslots;
		for (i = 0; i < pn; i++, p = CDR(p)) {
			L slot = CAR(p);
			L initform = CONSP(CDR(slot)) ? CAR(CDR(slot)) : NIL;
			sd->fields[i] = psd->fields[i];
			/* Derived (:include base (slot new-init)) may override the default initform */
			sd->fields[i].initform = initform;
		}
		start_i = pn;
		off = psd->size;
		max_align = psd->align;
	}

	for (i = start_i; i < nslots; i++, p = CDR(p)) {
		L slot = CAR(p);
		L fname = CAR(slot);
		L initform = CONSP(CDR(slot)) ? CAR(CDR(slot)) : NIL;
		L tspec = (CONSP(CDR(slot)) && CONSP(CDR(CDR(slot)))) ? CAR(CDR(CDR(slot))) : T;
		cbc_struct_field *f = &sd->fields[i];
		int bits = 0, sgn = 0, fk = VK_INT;
		L stype = NIL;

		memset(f, 0, sizeof *f);
		f->name = fname;
		f->initform = initform;
		f->val_kind = VK_INT;
		f->elem_bytes = 8;
		f->elem_signed = 1;
		f->int_signed = -1;
		f->int_bits = 64;
		f->size = 8;
		f->align = 8;
		f->struct_type = NIL;

		/* Fixed-size array slot type: (simple-array ET (N)) / (array ET (N)) / (vector ET N) */
		if (CONSP(tspec) && SYMBOLP(CAR(tspec)) &&
		    (sym_is_cl(CAR(tspec), "SIMPLE-ARRAY") || sym_is_cl(CAR(tspec), "ARRAY") ||
		     sym_is_cl(CAR(tspec), "VECTOR"))) {
			int eb = 8, es = 1, evk = VK_INT;
			size_t alen = 0;
			if (CONSP(CDR(tspec)))
				parse_elem_type_spec_ex(CAR(CDR(tspec)), &eb, &es, &evk);
			if (CONSP(CDR(tspec)) && CONSP(CDR(CDR(tspec)))) {
				L dims = CAR(CDR(CDR(tspec)));
				int64_t dn = 0;
				if (sym_is_cl(CAR(tspec), "VECTOR") && parse_const_int(dims, &dn) && dn >= 0)
					alen = (size_t)dn;
				else if (CONSP(dims) && parse_const_int(CAR(dims), &dn) && dn >= 0)
					alen = (size_t)dn;
			}
			if (alen == 0 && CONSP(initform) && SYMBOLP(CAR(initform)) &&
			    sym_is_cl(CAR(initform), "MAKE-ARRAY") && CONSP(CDR(initform))) {
				int64_t dn = 0;
				if (parse_const_int(CAR(CDR(initform)), &dn) && dn >= 0)
					alen = (size_t)dn;
			}
			f->is_array = 1;
			f->val_kind = evk;
			f->elem_bytes = eb;
			f->elem_signed = es;
			f->arr_len = alen;
			f->align = (uint32_t)(eb > 8 ? 8 : eb);
			f->size = (uint32_t)(alen * (size_t)eb);
		} else if ((fk = parse_float_type_spec(tspec)) != VK_INT) {
			f->val_kind = fk;
			f->elem_bytes = (fk == VK_F64) ? 8 : 4;
			f->elem_signed = 0;
			f->size = (uint32_t)f->elem_bytes;
			f->align = (uint32_t)f->elem_bytes;
		} else if (parse_int_type_spec(tspec, &bits, &sgn)) {
			int eb = bits <= 8 ? 1 : bits <= 16 ? 2 : bits <= 32 ? 4 : 8;
			f->val_kind = VK_INT;
			f->elem_bytes = eb;
			f->elem_signed = sgn;
			f->int_signed = sgn;
			f->int_bits = bits;
			f->size = (uint32_t)eb;
			f->align = (uint32_t)eb;
		} else if ((stype = parse_struct_type_spec(tspec)) != NIL) {
			f->struct_type = stype;
			f->val_kind = VK_INT;
			f->elem_bytes = 8;
			f->elem_signed = 0;
			f->size = 8;
			f->align = 8;
		} else if (KIND(initform) == K_FLT) {
			fk = FLT_DBL(initform) ? VK_F64 : VK_F32;
			f->val_kind = fk;
			f->elem_bytes = (fk == VK_F64) ? 8 : 4;
			f->elem_signed = 0;
			f->size = (uint32_t)f->elem_bytes;
			f->align = (uint32_t)f->elem_bytes;
		} else if (CONSP(initform) && SYMBOLP(CAR(initform)) &&
			   fn_is_struct_ctor(CAR(initform), &stype, NULL)) {
			f->struct_type = stype;
			f->val_kind = VK_INT;
			f->elem_bytes = 8;
			f->elem_signed = 0;
			f->size = 8;
			f->align = 8;
		} else if (CONSP(initform) && SYMBOLP(CAR(initform)) && sym_is_cl(CAR(initform), "MAKE-ARRAY") &&
			   CONSP(CDR(initform))) {
			int64_t dn = 0;
			if (parse_const_int(CAR(CDR(initform)), &dn) && dn >= 0) {
				int eb = 8, es = 1, evk = VK_INT;
				size_t alen = (size_t)dn;
				L kp;
				for (kp = CDR(CDR(initform)); CONSP(kp) && CONSP(CDR(kp)); kp = CDR(CDR(kp))) {
					if (kw_is_name(CAR(kp), "ELEMENT-TYPE"))
						parse_elem_type_spec_ex(CAR(CDR(kp)), &eb, &es, &evk);
				}
				f->is_array = 1;
				f->val_kind = evk;
				f->elem_bytes = eb;
				f->elem_signed = es;
				f->arr_len = alen;
				f->align = (uint32_t)(eb > 8 ? 8 : eb);
				f->size = (uint32_t)(alen * (size_t)eb);
			}
		}

		if (f->align < 1u)
			f->align = 1u;
		off = (off + f->align - 1u) & ~(f->align - 1u);
		f->offset = off;
		off += f->size;
		if (f->align > max_align)
			max_align = f->align;
	}

	sd->align = max_align < 1u ? 1u : max_align;
	sd->size = (off + sd->align - 1u) & ~(sd->align - 1u);
	if (sd->size == 0u)
		sd->size = 8u;
	return sd;
}

static int cbc_host_word_bits(void)
{
	L ws;
	if (ctil_opt.host_word_bits >= 8 && ctil_opt.host_word_bits <= 64)
		return ctil_opt.host_word_bits;
	ws = sym_in("CORE", "*CTIL-HOST-WORD-BITS*");
	if (ws != ABSENT && (SYM_FLAGS(ws) & SF_BOUND) && INTP(SYM_VALUE(ws)) && iv_fits_i64(INT_IV(SYM_VALUE(ws)))) {
		int64_t n = iv_to_i64(INT_IV(SYM_VALUE(ws)));
		if (n >= 8 && n <= 64)
			return (int)n;
	}
	return 64;
}

static char sig_char_for_type(L spec, int is_ret, int wb)
{
	int bits = 0, sgn = 0;
	if (spec == NIL)
		return is_ret ? 'v' : 'i';
	if (is_keyword(spec)) {
		const char *kn = SYM_NAME(spec);
		if (!strcmp(kn, ":UWORD") || !strcmp(kn, ":ADDR") || !strcmp(kn, ":COUNT") || !strcmp(kn, ":TIME")) {
			bits = wb, sgn = 0;
			goto int_sig;
		}
		if (!strcmp(kn, ":SWORD") || !strcmp(kn, ":SCOUNT")) {
			bits = wb, sgn = 1;
			goto int_sig;
		}
	}
	if (SYMBOLP(spec) && SYM_HOME(spec) && NV_EQ(SYM_HOME(spec)->nv, NV(CORE))) {
		const char *sn = SYM_NAME(spec);
		if (!strcmp(sn, "UWORD")) {
			bits = wb, sgn = 0;
			goto int_sig;
		}
		if (!strcmp(sn, "SWORD")) {
			bits = wb, sgn = 1;
			goto int_sig;
		}
	}
	spec = expand_deftype(spec, spec);
	if (SYMBOLP(spec)) {
		const char *n = SYM_NAME(spec);
		if (!strcmp(n, "SINGLE-FLOAT") || !strcmp(n, "SHORT-FLOAT") || !strcmp(n, "F32"))
			return 'f';
		if (!strcmp(n, "DOUBLE-FLOAT") || !strcmp(n, "LONG-FLOAT") || !strcmp(n, "F64"))
			return 'd';
		if (!strcmp(n, "NULL"))
			return is_ret ? 'v' : 'i';
	}
	if (parse_int_type_spec(spec, &bits, &sgn)) {
int_sig:
		if (is_ret) {
			if (bits <= 8)
				return sgn ? 'b' : 'B';
			if (bits <= 16)
				return sgn ? 'h' : 'H';
			if (bits <= 32)
				return sgn ? 'w' : 'W';
		}
	}
	return 'i';
}

/* ---- Lookup tables (functions, globals, hosts) -------------------------- */

static int infer_expr_kind_static(cbc_mod *m, L form, L decls, int depth)
{
	if (depth > 16)
		return VK_INT;
	if (KIND(form) == K_FLT)
		return FLT_DBL(form) ? VK_F64 : VK_F32;
	if (SYMBOLP(form)) {
		L d, item, vs;
		for (d = decls; CONSP(d); d = CDR(d)) {
			if (!CONSP(CAR(d)) || CAR(CAR(d)) != S_DECLARE)
				continue;
			for (item = CDR(CAR(d)); CONSP(item); item = CDR(item)) {
				L spec = CAR(item);
				int fk;
				if (!CONSP(spec) || !sym_is_cl(CAR(spec), "TYPE"))
					continue;
				fk = parse_float_type_spec(nth(1, spec));
				if (fk == VK_INT)
					continue;
				for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs))
					if (CAR(vs) == form)
						return fk;
			}
		}
		if ((SYM_FLAGS(form) & SF_BOUND) && KIND(SYM_VALUE(form)) == K_FLT)
			return FLT_DBL(SYM_VALUE(form)) ? VK_F64 : VK_F32;
		return VK_INT;
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return VK_INT;
	{
		L op = CAR(form), a = CDR(form);
		if (sym_is_cl(op, "THE") && CONSP(a)) {
			int fk = parse_float_type_spec(CAR(a));
			int bits = 0, sgn = 0;
			if (fk != VK_INT)
				return fk;
			if (parse_int_type_spec(CAR(a), &bits, &sgn))
				return VK_INT;
			return infer_expr_kind_static(m, nth(1, a), decls, depth + 1);
		}
		if (sym_is_cl(op, "PROG1") && CONSP(a))
			return infer_expr_kind_static(m, CAR(a), decls, depth + 1);
		if (sym_is_cl(op, "PROG2") && CONSP(a) && CONSP(CDR(a)))
			return infer_expr_kind_static(m, CAR(CDR(a)), decls, depth + 1);
		if (sym_is_cl(op, "LOCALLY")) {
			L ldecls = NIL, lbody = parse_body(a, &ldecls, NULL), p, last = NIL;
			for (p = lbody; CONSP(p); p = CDR(p))
				last = CAR(p);
			return infer_expr_kind_static(m, last, ldecls != NIL ? ldecls : decls, depth + 1);
		}
		if (sym_is_cl(op, "BITS-F32") || sym_is_cl(op, "FCVT32"))
			return VK_F32;
		if (sym_is_cl(op, "BITS-F64") || sym_is_cl(op, "FCVT64"))
			return VK_F64;
		if (sym_is_cl(op, "FLOAT")) {
			if (CONSP(a) && CONSP(CDR(a)) && KIND(CAR(CDR(a))) == K_FLT)
				return FLT_DBL(CAR(CDR(a))) ? VK_F64 : VK_F32;
			return CONSP(a) && infer_expr_kind_static(m, CAR(a), decls, depth + 1) == VK_F64 ? VK_F64 : VK_F32;
		}
		if (sym_is_cl(op, "SQRT") || (sym_is_cl(op, "FSQRT") && list_length(a) == 1))
			return (CONSP(a) && infer_expr_kind_static(m, CAR(a), decls, depth + 1) == VK_F64) ? VK_F64 : VK_F32;
		if (sym_is_cl(op, "+") || sym_is_cl(op, "-") || sym_is_cl(op, "*") || sym_is_cl(op, "/")) {
			int mk = VK_INT;
			L p;
			for (p = a; CONSP(p); p = CDR(p)) {
				int k = infer_expr_kind_static(m, CAR(p), decls, depth + 1);
				if (k > mk)
					mk = k;
			}
			return mk;
		}
		if (sym_is_cl(op, "PROGN") || sym_is_cl(op, "BLOCK")) {
			L p = sym_is_cl(op, "BLOCK") ? CDR(a) : a;
			L last = NIL;
			for (; CONSP(p); p = CDR(p))
				last = CAR(p);
			return infer_expr_kind_static(m, last, decls, depth + 1);
		}
		if ((sym_is_cl(op, "LET") || sym_is_cl(op, "LET*")) && CONSP(a)) {
			L ldecls = NIL, lbody = parse_body(CDR(a), &ldecls, NULL), p, last = NIL;
			for (p = lbody; CONSP(p); p = CDR(p))
				last = CAR(p);
			return infer_expr_kind_static(m, last, ldecls != NIL ? ldecls : decls, depth + 1);
		}
		if (sym_is_cl(op, "IF") && CONSP(a) && CONSP(CDR(a))) {
			int k1 = infer_expr_kind_static(m, nth(1, a), decls, depth + 1);
			int k2 = CONSP(CDR(CDR(a))) ? infer_expr_kind_static(m, nth(2, a), decls, depth + 1) : VK_INT;
			return k1 > k2 ? k1 : k2;
		}
		{
			L tsym = NIL;
			int sidx = -1, is_set = 0;
			if (list_length(a) == 1 && fn_is_struct_accessor(op, &tsym, &sidx, &is_set) && !is_set) {
				cbc_struct_def *sd = get_or_build_struct(m, tsym, form);
				if (sidx >= 0 && sidx < sd->nfields && !sd->fields[sidx].is_array)
					return sd->fields[sidx].val_kind;
			}
		}
	}
	return VK_INT;
}

static int decls_have_type_for(L decls, L sym)
{
	L d, item, vs;
	for (d = decls; CONSP(d); d = CDR(d)) {
		if (!CONSP(CAR(d)) || CAR(CAR(d)) != S_DECLARE)
			continue;
		for (item = CDR(CAR(d)); CONSP(item); item = CDR(item)) {
			L spec = CAR(item);
			if (!CONSP(spec) || !sym_is_cl(CAR(spec), "TYPE"))
				continue;
			for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs))
				if (CAR(vs) == sym)
					return 1;
		}
	}
	return 0;
}

static L augment_decls_with_opt_defaults(cbc_mod *m, L params, L decls)
{
	L p = params;
	L cur = decls;
	int in_opt = 0;
	for (; CONSP(p); p = CDR(p)) {
		L item = CAR(p);
		if (item == S_OPTIONAL) {
			in_opt = 1;
			continue;
		}
		if (!in_opt)
			continue;
		if (CONSP(item)) {
			int olen = list_length(item);
			L psym = CAR(item);
			if (olen >= 2 && SYMBOLP(psym) && !decls_have_type_for(cur, psym)) {
				int fk = infer_expr_kind_static(m, nth(1, item), cur, 0);
				if (fk != VK_INT) {
					L tsym = sym_in("CL", fk == VK_F64 ? "DOUBLE-FLOAT" : "SINGLE-FLOAT");
					L type_sym = sym_in("CL", "TYPE");
					if (tsym != ABSENT && type_sym != ABSENT) {
						L tspec = cons(type_sym, cons(tsym, cons(psym, NIL)));
						L decl_form = cons(S_DECLARE, cons(tspec, NIL));
						cur = cons(decl_form, cur);
					}
				}
			}
		}
	}
	return cur;
}

static int infer_fn_ret_kind(cbc_mod *m, L sym, L fn)
{
	L ftype = cbc_sym_getprop(sym, "%FTYPE");
	L decls = NIL, body = parse_body(FN_BODY(fn), &decls, NULL);
	L p, last = NIL;
	if (CONSP(ftype) && sym_is_cl(CAR(ftype), "FUNCTION") &&
	    CONSP(CDR(ftype)) && CONSP(CDR(CDR(ftype)))) {
		int fk = parse_float_type_spec(CAR(CDR(CDR(ftype))));
		if (fk != VK_INT)
			return fk;
	}
	decls = augment_decls_with_opt_defaults(m, FN_PARAMS(fn), decls);
	for (p = body; CONSP(p); p = CDR(p))
		last = CAR(p);
	return infer_expr_kind_static(m, last, decls, 0);
}

static void parse_lambda_list_counts(L params, int *out_nreq, int *out_nopt, L form, const char *ctx)
{
	int nreq = 0, nopt = 0, in_opt = 0;
	L p;
	for (p = params; CONSP(p); p = CDR(p)) {
		L item = CAR(p);
		if (item == S_OPTIONAL) {
			if (in_opt)
				ctil_error(form, "cbc: duplicate &optional in %s", ctx);
			in_opt = 1;
			continue;
		}
		if (item == S_REST || item == S_KEY || item == S_BODY ||
		    item == S_AUX || item == S_ALLOW_OTHER_KEYS)
			ctil_error(form, "cbc: unsupported lambda-list keyword %s in %s",
				   SYMBOLP(item) ? SYM_NAME(item) : "?", ctx);
		if (!in_opt) {
			if (!SYMBOLP(item))
				ctil_error(form, "cbc: non-symbol required parameter in %s", ctx);
			nreq++;
		} else {
			if (SYMBOLP(item)) {
				ctil_error(form,
					   "cbc: &optional parameter %s in %s has default NIL without supplied-p "
					   "(NIL and 0 are indistinguishable in CBC; provide a non-NIL default or supplied-p)",
					   SYM_NAME(item), ctx);
			} else if (CONSP(item)) {
				int olen = list_length(item);
				L var = CAR(item);
				L init_expr = (olen >= 2) ? nth(1, item) : NIL;
				L sup_sym = (olen >= 3) ? nth(2, item) : NIL;
				if (olen < 1 || olen > 3 || !SYMBOLP(var))
					ctil_error(form, "cbc: malformed &optional parameter in %s", ctx);
				if (olen == 3 && sup_sym != NIL && !SYMBOLP(sup_sym))
					ctil_error(form, "cbc: non-symbol supplied-p parameter in %s", ctx);
				if (sup_sym == NIL &&
				    (init_expr == NIL ||
				     (CONSP(init_expr) && CAR(init_expr) == S_QUOTE &&
				      CONSP(CDR(init_expr)) && CAR(CDR(init_expr)) == NIL)))
					ctil_error(form,
						   "cbc: &optional parameter %s in %s has default NIL without supplied-p "
						   "(NIL and 0 are indistinguishable in CBC; provide a non-NIL default or supplied-p)",
						   SYM_NAME(var), ctx);
				nopt++;
			} else {
				ctil_error(form, "cbc: malformed &optional parameter in %s", ctx);
			}
		}
	}
	if (p != NIL)
		ctil_error(form, "cbc: dotted lambda list in %s", ctx);
	if (nreq + nopt > MAX_CALL_ARGS)
		ctil_error(form, "cbc: function %s has too many parameters (%d > %d)",
			   ctx, nreq + nopt, MAX_CALL_ARGS);
	*out_nreq = nreq;
	*out_nopt = nopt;
}

/* the return kind that a call of FI is compiled with: the callee's, or a guess while it is not compiled */
static int take_ret_kind(cbc_mod *m, int fi)
{
	m->fns[fi].taken |= 1u << m->fns[fi].ret_kind;
	return m->fns[fi].ret_kind;
}

static int find_or_add_fn(cbc_mod *m, L sym, const char *cname, int is_entry)
{
	int i;
	L fn;
	int nreq = 0, nopt = 0;
	for (i = 0; i < m->nfns; i++) {
		if (!m->fns[i].is_local_fn && m->fns[i].sym == sym) {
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
	parse_lambda_list_counts(FN_PARAMS(fn), &nreq, &nopt, fn, SYM_NAME(sym));
	if (m->nfns == m->cap_fns) {
		m->cap_fns = m->cap_fns ? m->cap_fns * 2 : 32;
		m->fns = xrealloc(m->fns, (size_t)m->cap_fns * sizeof(cbc_fn));
	}
	i = m->nfns++;
	memset(&m->fns[i], 0, sizeof m->fns[i]);
	m->fns[i].sym = sym;
	m->fns[i].fn = fn;
	m->fns[i].cname = cname ? xstrdup(cname) : NULL;
	m->fns[i].is_entry = is_entry;
	m->fns[i].nargs = nreq + nopt;
	m->fns[i].min_args = nreq;
	m->fns[i].nopt = nopt;
	m->fns[i].ret_kind = i < m->nseed ? m->seed[i] : infer_fn_ret_kind(m, sym, fn);
	return i;
}

static int add_local_fn(cbc_mod *m, L sym, L params, L raw_body, L fenv, L pkg,
			const cbc_local_fn *visible, int nvisible, L form)
{
	int i, nreq = 0, nopt = 0;
	L decls = NIL, body, p, last = NIL;
	char prefix[32];

	parse_lambda_list_counts(params, &nreq, &nopt, form,
				 (sym != NIL && SYMBOLP(sym)) ? SYM_NAME(sym) : "lambda");
	if (m->nfns == m->cap_fns) {
		m->cap_fns = m->cap_fns ? m->cap_fns * 2 : 32;
		m->fns = xrealloc(m->fns, (size_t)m->cap_fns * sizeof(cbc_fn));
	}
	i = m->nfns++;
	memset(&m->fns[i], 0, sizeof m->fns[i]);
	m->fns[i].sym = sym;
	m->fns[i].is_local_fn = 1;
	m->fns[i].nargs = nreq + nopt;
	m->fns[i].min_args = nreq;
	m->fns[i].nopt = nopt;
	m->fns[i].params_override = params;
	m->fns[i].body_override = raw_body;
	m->fns[i].fenv_override = fenv;
	m->fns[i].pkg_override = pkg;

	snprintf(prefix, sizeof prefix, "lfn_%d", i);
	if (sym != NIL && SYMBOLP(sym)) {
		m->fns[i].cname = mangle_cname(prefix, sym);
	} else {
		m->fns[i].cname = xstrdup(prefix);
	}

	if (nvisible > 0 && visible) {
		m->fns[i].init_local_fns = xrealloc(NULL, (size_t)nvisible * sizeof(cbc_local_fn));
		memcpy(m->fns[i].init_local_fns, visible, (size_t)nvisible * sizeof(cbc_local_fn));
		m->fns[i].ninit_local_fns = nvisible;
	}

	body = parse_body(raw_body, &decls, NULL);
	decls = augment_decls_with_opt_defaults(m, params, decls);
	for (p = body; CONSP(p); p = CDR(p))
		last = CAR(p);
	m->fns[i].ret_kind = i < m->nseed ? m->seed[i] : infer_expr_kind_static(m, last, decls, 0);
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

static L cbc_plist_get(L plist, const char *kw)
{
	for (; CONSP(plist) && CONSP(CDR(plist)); plist = CDR(CDR(plist)))
		if (is_keyword(CAR(plist)) && !strcmp(SYM_NAME(CAR(plist)), kw))
			return car(CDR(plist));
	return NIL;
}

static L lookup_defhost_abi(L sym)
{
	L var = sym_in("CORE", "*CTIL-HOST-ABI*");
	L e;
	if (var == ABSENT || !(SYM_FLAGS(var) & SF_BOUND))
		return ABSENT;
	for (e = SYM_VALUE(var); CONSP(e); e = CDR(e)) {
		if (CONSP(CAR(e)) && CAR(CAR(e)) == sym)
			return CDR(CAR(e));
	}
	return ABSENT;
}

static int find_or_add_host(cbc_mod *m, L sym, L entry, L form)
{
	int i, nargs, wb;
	L params, res, meta, abi_pl, abi_params, abi_cname, p;
	char sigbuf[32];
	int si = 0;

	if (!m->native_mode)
		ctil_error(form, "cbc: defhost call %s requires --cbc-native", SYM_NAME(sym));

	for (i = 0; i < m->nhosts; i++)
		if (m->hosts[i].sym == sym)
			return i;

	params = nth(1, entry);
	res = nth(2, entry);
	meta = CONSP(CDR(CDR(CDR(entry)))) ? nth(3, entry) : NIL;
	abi_pl = lookup_defhost_abi(sym);
	abi_params = abi_pl != ABSENT ? cbc_plist_get(abi_pl, ":PARAMS") : NIL;
	abi_cname = abi_pl != ABSENT ? cbc_plist_get(abi_pl, ":C-NAME") : NIL;
	wb = cbc_host_word_bits();
	if (meta != NIL) {
		L mw = cbc_plist_get(meta, ":WIDTH");
		if (INTP(mw) && iv_fits_i64(INT_IV(mw))) {
			int64_t v = iv_to_i64(INT_IV(mw));
			if (v >= 8 && v <= 64)
				wb = (int)v;
		}
	}
	if (abi_pl != ABSENT) {
		L aw = cbc_plist_get(abi_pl, ":WORD-BITS");
		if (INTP(aw) && iv_fits_i64(INT_IV(aw))) {
			int64_t v = iv_to_i64(INT_IV(aw));
			if (v >= 8 && v <= 64)
				wb = (int)v;
		}
		if (cbc_plist_get(abi_pl, ":HAS-RESULT") != NIL)
			res = cbc_plist_get(abi_pl, ":RESULT");
	}
	nargs = list_length(params);
	if (nargs < 0 || nargs > MAX_CALL_ARGS)
		ctil_error(form, "cbc: defhost %s has unsupported argument count (%d)", SYM_NAME(sym), nargs);

	sigbuf[si++] = sig_char_for_type(res, 1, wb);
	sigbuf[si++] = ':';
	if (abi_params != NIL) {
		if (list_length(abi_params) != nargs)
			ctil_error(form, "cbc: defhost-abi %s has %d parameters, expected %d", SYM_NAME(sym),
				   list_length(abi_params), nargs);
		for (p = abi_params; CONSP(p); p = CDR(p))
			sigbuf[si++] = sig_char_for_type(CAR(p), 0, wb);
	} else {
		for (p = params; CONSP(p); p = CDR(p)) {
			L spec = CONSP(CAR(p)) ? nth(1, CAR(p)) : NIL;
			sigbuf[si++] = sig_char_for_type(spec, 0, wb);
		}
	}
	sigbuf[si] = '\0';

	if (m->nhosts == m->cap_hosts) {
		m->cap_hosts = m->cap_hosts ? m->cap_hosts * 2 : 16;
		m->hosts = xrealloc(m->hosts, (size_t)m->cap_hosts * sizeof(cbc_host));
	}
	i = m->nhosts++;
	m->hosts[i].sym = sym;
	if (abi_cname != NIL && KIND(abi_cname) == K_STR) {
		size_t plen = strlen(ctil_prefix), clen = strlen(STR_P(abi_cname));
		char *buf = xrealloc(NULL, plen + 1 + clen + 1);
		memcpy(buf, ctil_prefix, plen);
		buf[plen] = '_';
		memcpy(buf + plen + 1, STR_P(abi_cname), clen + 1);
		m->hosts[i].cname = buf;
	} else {
		m->hosts[i].cname = mangle_cname(ctil_prefix, sym);
	}
	m->hosts[i].sig = xstrdup(sigbuf);
	m->hosts[i].nargs = nargs;
	m->hosts[i].name_off = 0;
	m->hosts[i].sig_off = 0;
	return i;
}

static uint64_t encode_const_datum(L el, int val_kind, L form, const char *ctx_name)
{
	if (val_kind == VK_F32) {
		if (KIND(el) == K_FLT)
			return (uint64_t)f32_to_bits((float)FLT_V(el));
		if (INTP(el))
			return (uint64_t)f32_to_bits((float)(int64_t)iv_lo(INT_IV(el)));
		if (el == NIL)
			return 0;
		ctil_error(form, "cbc: non-numeric initial f32 value in %s", ctx_name);
	}
	if (val_kind == VK_F64) {
		if (KIND(el) == K_FLT)
			return f64_to_bits(FLT_V(el));
		if (INTP(el))
			return f64_to_bits((double)(int64_t)iv_lo(INT_IV(el)));
		if (el == NIL)
			return 0;
		ctil_error(form, "cbc: non-numeric initial f64 value in %s", ctx_name);
	}
	if (INTP(el))
		return iv_lo(INT_IV(el));
	if (KIND(el) == K_CHR)
		return (uint64_t)(unsigned int)CHR_CODE(el);
	if (el == T)
		return 1;
	if (el == NIL)
		return 0;
	if (KIND(el) == K_FLT)
		return FLT_DBL(el) ? f64_to_bits(FLT_V(el)) : (uint64_t)f32_to_bits((float)FLT_V(el));
	ctil_error(form, "cbc: unsupported initial element in %s", ctx_name);
	return 0;
}

static void seg_put_le(cbc_mod *m, int is_tls, uint64_t off, uint64_t val, int nbytes)
{
	if (is_tls)
		tls_put_le(m, off, val, nbytes);
	else
		data_put_le(m, off, val, nbytes);
}

static uint64_t seg_alloc(cbc_mod *m, int is_tls, size_t nbytes, size_t align)
{
	return is_tls ? tls_alloc(m, nbytes, align) : data_alloc(m, nbytes, align);
}

static uint64_t emit_global_struct_data(cbc_mod *m, int is_tls, L val, L form, const char *ctx_name)
{
	L sname = STRUCT_TYPE(val);
	cbc_struct_def *sd = get_or_build_struct(m, sname, form);
	int sd_idx = (int)(sd - m->structs);
	uint64_t base_off = seg_alloc(m, is_tls, sd->size, sd->align > 8 ? 8 : sd->align);
	int fi, nfields = sd->nfields;

	for (fi = 0; fi < nfields && fi < (int)STRUCT_N(val); fi++) {
		cbc_struct_field f = m->structs[sd_idx].fields[fi];
		L sv = STRUCT_SLOTS(val)[fi];
		if (f.is_array) {
			if (arrp(sv)) {
				size_t k, n = arr_n(sv);
				if (n > f.arr_len)
					n = f.arr_len;
				for (k = 0; k < n; k++) {
					L el = arr_ref(sv, k);
					uint64_t eoff = base_off + f.offset + k * (uint64_t)f.elem_bytes;
					if (KIND(el) == K_FN && f.elem_bytes == 8 && SYMBOLP(FN_NAME(el)) && FN_NAME(el) != NIL) {
						int fn_i = find_or_add_fn(m, FN_NAME(el), NULL, 0);
						seg_put_le(m, is_tls, eoff, 0, 8);
						add_data_fn_reloc(m, is_tls, eoff, fn_i);
					} else {
						uint64_t ev = encode_const_datum(el, f.val_kind, form, ctx_name);
						seg_put_le(m, is_tls, eoff, ev, f.elem_bytes);
					}
				}
			}
		} else if (KIND(sv) == K_STRUCT && f.elem_bytes == 8) {
			uint64_t sub_off = emit_global_struct_data(m, 0, sv, form, ctx_name);
			seg_put_le(m, is_tls, base_off + f.offset, 0, 8);
			add_data_ptr_reloc(m, is_tls, base_off + f.offset, sub_off);
		} else if (KIND(sv) == K_FN && f.elem_bytes == 8 && SYMBOLP(FN_NAME(sv)) && FN_NAME(sv) != NIL) {
			int fn_i = find_or_add_fn(m, FN_NAME(sv), NULL, 0);
			seg_put_le(m, is_tls, base_off + f.offset, 0, 8);
			add_data_fn_reloc(m, is_tls, base_off + f.offset, fn_i);
		} else {
			uint64_t ev = encode_const_datum(sv, f.val_kind, form, ctx_name);
			seg_put_le(m, is_tls, base_off + f.offset, ev, f.elem_bytes);
		}
	}
	return base_off;
}

static int find_or_add_global(cbc_mod *m, L sym, L form)
{
	int i;
	L val;
	int is_tls;
	for (i = 0; i < m->nglobs; i++)
		if (m->globs[i].sym == sym)
			return i;

	if (!(SYM_FLAGS(sym) & SF_BOUND))
		ctil_error(form, "cbc: unbound variable %s", SYM_NAME(sym));

	val = SYM_VALUE(sym);
	is_tls = is_tls_global(sym);
	if (m->nglobs == m->cap_globs) {
		m->cap_globs = m->cap_globs ? m->cap_globs * 2 : 32;
		m->globs = xrealloc(m->globs, (size_t)m->cap_globs * sizeof(cbc_global));
	}
	i = m->nglobs++;
	memset(&m->globs[i], 0, sizeof m->globs[i]);
	m->globs[i].sym = sym;
	m->globs[i].is_tls = is_tls;

	if (KIND(val) == K_STRUCT) {
		L sname = STRUCT_TYPE(val);
		uint64_t base_off = emit_global_struct_data(m, is_tls, val, form, SYM_NAME(sym));
		m->globs[i].is_struct = 1;
		m->globs[i].struct_type = sname;
		m->globs[i].data_off = base_off;
	} else if (arrp(val)) {
		size_t n = arr_n(val);
		size_t k;
		int ebytes = 8;
		int esgn = 1;
		int evk = VK_INT;
		if (KIND(val) == K_PVEC) {
			int pt = PVEC_TYPE(val);
			if (pt == PV_SINGLE) {
				ebytes = 4;
				esgn = 0;
				evk = VK_F32;
			} else if (pt == PV_DOUBLE) {
				ebytes = 8;
				esgn = 0;
				evk = VK_F64;
			} else {
				ebytes = (int)pv_size(pt);
				esgn = pt < 0;
			}
		}
		m->globs[i].is_array = 1;
		m->globs[i].val_kind = evk;
		m->globs[i].elem_bytes = ebytes;
		m->globs[i].elem_signed = esgn;
		m->globs[i].arr_len = n;
		m->globs[i].data_off = seg_alloc(m, is_tls, n * (size_t)ebytes, (size_t)ebytes > 8 ? 8 : (size_t)ebytes);
		for (k = 0; k < n; k++) {
			L el = arr_ref(val, k);
			uint64_t eoff = m->globs[i].data_off + k * (uint64_t)ebytes;
			if (KIND(el) == K_FN && ebytes == 8 && SYMBOLP(FN_NAME(el)) && FN_NAME(el) != NIL) {
				int fn_i = find_or_add_fn(m, FN_NAME(el), NULL, 0);
				seg_put_le(m, is_tls, eoff, 0, 8);
				add_data_fn_reloc(m, is_tls, eoff, fn_i);
			} else {
				uint64_t ev = encode_const_datum(el, evk, form, SYM_NAME(sym));
				seg_put_le(m, is_tls, eoff, ev, ebytes);
			}
		}
	} else if (STRP(val)) {
		size_t n = STR_N(val);
		size_t k;
		m->globs[i].is_array = 1;
		m->globs[i].val_kind = VK_INT;
		m->globs[i].elem_bytes = 1;
		m->globs[i].elem_signed = 0;
		m->globs[i].arr_len = n;
		m->globs[i].data_off = seg_alloc(m, is_tls, n + 1, 1);
		for (k = 0; k < n; k++)
			seg_put_le(m, is_tls, m->globs[i].data_off + (uint64_t)k, (unsigned char)STR_P(val)[k], 1);
		seg_put_le(m, is_tls, m->globs[i].data_off + (uint64_t)n, 0, 1);
	} else {
		int vk = VK_INT;
		uint64_t initv = 0;
		int fn_reloc_idx = -1;
		L gtype = cbc_sym_getprop(sym, "%TYPE");
		if (gtype != NIL) {
			int fk = parse_float_type_spec(gtype);
			if (fk != VK_INT)
				vk = fk;
		}
		if (KIND(val) == K_FN && SYMBOLP(FN_NAME(val)) && FN_NAME(val) != NIL) {
			fn_reloc_idx = find_or_add_fn(m, FN_NAME(val), NULL, 0);
		} else if (KIND(val) == K_FLT) {
			if (vk == VK_INT)
				vk = FLT_DBL(val) ? VK_F64 : VK_F32;
			initv = vk == VK_F64 ? f64_to_bits(FLT_V(val)) : (uint64_t)f32_to_bits((float)FLT_V(val));
		} else if (INTP(val)) {
			if (vk == VK_F64)
				initv = f64_to_bits((double)(int64_t)iv_lo(INT_IV(val)));
			else if (vk == VK_F32)
				initv = (uint64_t)f32_to_bits((float)(int64_t)iv_lo(INT_IV(val)));
			else
				initv = iv_lo(INT_IV(val));
		} else if (KIND(val) == K_CHR) {
			initv = (uint64_t)(unsigned int)CHR_CODE(val);
		} else if (val == T) {
			initv = 1;
		} else if (val != NIL) {
			ctil_error(form, "cbc: global %s has unsupported initial value type", SYM_NAME(sym));
		}
		m->globs[i].is_array = 0;
		m->globs[i].val_kind = vk;
		m->globs[i].elem_bytes = 8;
		m->globs[i].elem_signed = (vk == VK_INT);
		m->globs[i].arr_len = 0;
		m->globs[i].data_off = seg_alloc(m, is_tls, 8, 8);
		seg_put_le(m, is_tls, m->globs[i].data_off, initv, 8);
		if (fn_reloc_idx >= 0)
			add_data_fn_reloc(m, is_tls, m->globs[i].data_off, fn_reloc_idx);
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
	loc->val_kind = VK_INT;
	loc->elem_bytes = 8;
	loc->elem_signed = 1;
	loc->int_signed = -1;
	loc->int_bits = 64;
	loc->has_len = 0;
	loc->arr_len = 0;
	loc->struct_type = NIL;
	return loc;
}

static cbc_local_fn *find_local_fn(cbc_fn_ctx *fc, L sym)
{
	int i;
	for (i = fc->nlocal_fns - 1; i >= 0; i--)
		if (fc->local_fns[i].sym == sym)
			return &fc->local_fns[i];
	return NULL;
}

static void push_local_fn(cbc_fn_ctx *fc, L sym, int fn_idx)
{
	if (fc->nlocal_fns == fc->cap_local_fns) {
		fc->cap_local_fns = fc->cap_local_fns ? fc->cap_local_fns * 2 : 16;
		fc->local_fns = xrealloc(fc->local_fns, (size_t)fc->cap_local_fns * sizeof(cbc_local_fn));
	}
	fc->local_fns[fc->nlocal_fns].sym = sym;
	fc->local_fns[fc->nlocal_fns].fn_idx = fn_idx;
	fc->nlocal_fns++;
}

static void apply_type_decls(cbc_fn_ctx *fc, L decls, int from_local)
{
	L d, item, vs;
	for (d = decls; CONSP(d); d = CDR(d)) {
		if (!CONSP(CAR(d)) || CAR(CAR(d)) != S_DECLARE)
			continue;
		for (item = CDR(CAR(d)); CONSP(item); item = CDR(item)) {
			L spec = CAR(item);
			L typespec;
			int fk;
			if (!CONSP(spec) || !sym_is_cl(CAR(spec), "TYPE"))
				continue;
			typespec = nth(1, spec);
			if (CONSP(typespec) && SYMBOLP(CAR(typespec)) &&
			    strcmp(SYM_NAME(CAR(typespec)), "%BELOW") == 0 && CONSP(CDR(typespec))) {
				/* DOTIMES' index: 0 to the limit, so unsigned where the limit's sign is known */
				cbc_local *lim = find_local(fc, CAR(CDR(typespec)));
				for (vs = CDR(CDR(spec)); lim && lim->int_signed >= 0 && CONSP(vs); vs = CDR(vs)) {
					cbc_local *ix = find_local(fc, CAR(vs));
					if (ix && ix - fc->locals >= from_local && ix->int_signed == -1) {
						ix->int_signed = 0;
						ix->int_bits = lim->int_signed ? 63 : lim->int_bits;
					}
				}
				continue;
			}
			typespec = expand_deftype(typespec, spec);
			fk = parse_float_type_spec(typespec);
			if (fk != VK_INT) {
				for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs)) {
					int i;
					L vsym = CAR(vs);
					for (i = fc->nlocals - 1; i >= from_local; i--) {
						if (fc->locals[i].sym == vsym) {
							fc->locals[i].val_kind = fk;
							fc->locals[i].int_signed = -1;
							fc->locals[i].int_bits = 64;
							break;
						}
					}
				}
				continue;
			}
			{
				int ibits = 0, isgn = 0;
				if (parse_int_type_spec(typespec, &ibits, &isgn)) {
					for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs)) {
						int i;
						L vsym = CAR(vs);
						for (i = fc->nlocals - 1; i >= from_local; i--) {
							if (fc->locals[i].sym == vsym) {
								fc->locals[i].val_kind = VK_INT;
								fc->locals[i].int_signed = isgn;
								fc->locals[i].int_bits = ibits;
								break;
							}
						}
					}
					continue;
				}
			}
			if (SYMBOLP(typespec) &&
			    (sym_is_cl(typespec, "STRING") || sym_is_cl(typespec, "SIMPLE-STRING") ||
			     sym_is_cl(typespec, "BASE-STRING") || sym_is_cl(typespec, "SIMPLE-BASE-STRING"))) {
				for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs)) {
					int i;
					L vsym = CAR(vs);
					for (i = fc->nlocals - 1; i >= from_local; i--) {
						if (fc->locals[i].sym == vsym) {
							fc->locals[i].is_array = 1;
							fc->locals[i].val_kind = VK_INT;
							fc->locals[i].elem_bytes = 1;
							fc->locals[i].elem_signed = 0;
							break;
						}
					}
				}
				continue;
			}
			if (SYMBOLP(typespec) && cbc_sym_getprop(typespec, "%STRUCT-SLOTS") != NIL) {
				for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs)) {
					int i;
					L vsym = CAR(vs);
					for (i = fc->nlocals - 1; i >= from_local; i--) {
						if (fc->locals[i].sym == vsym) {
							fc->locals[i].struct_type = typespec;
							break;
						}
					}
				}
				continue;
			}
			if (!CONSP(typespec) || !SYMBOLP(CAR(typespec)))
				continue;
			if (!sym_is_cl(CAR(typespec), "SIMPLE-ARRAY") &&
			    !sym_is_cl(CAR(typespec), "ARRAY") &&
			    !sym_is_cl(CAR(typespec), "VECTOR"))
				continue;
			if (!CONSP(CDR(typespec)))
				continue;
			{
				L elem_spec = CAR(CDR(typespec));
				int eb = 8, es = 1, evk = VK_INT;
				size_t alen = 0;
				int has_len = 0;
				if (!parse_elem_type_spec_ex(elem_spec, &eb, &es, &evk))
					continue;
				if (CONSP(CDR(CDR(typespec)))) {
					L dims = CAR(CDR(CDR(typespec)));
					int64_t dn = 0;
					if (sym_is_cl(CAR(typespec), "VECTOR") && parse_const_int(dims, &dn) && dn >= 0) {
						alen = (size_t)dn;
						has_len = 1;
					} else if (CONSP(dims) && parse_const_int(CAR(dims), &dn) && dn >= 0) {
						alen = (size_t)dn;
						has_len = 1;
					}
				}
				for (vs = CDR(CDR(spec)); CONSP(vs); vs = CDR(vs)) {
					int i;
					L vsym = CAR(vs);
					for (i = fc->nlocals - 1; i >= from_local; i--) {
						if (fc->locals[i].sym == vsym) {
							fc->locals[i].is_array = 1;
							fc->locals[i].val_kind = evk;
							fc->locals[i].elem_bytes = eb;
							fc->locals[i].elem_signed = es;
							if (has_len) {
								fc->locals[i].arr_len = alen;
								fc->locals[i].has_len = 1;
							}
							break;
						}
					}
				}
			}
		}
	}
}

static int expr_assigns_var(L form, L var, L fenv);

static int expr_list_assigns_var(L forms, L var, L fenv)
{
	L p;
	for (p = forms; CONSP(p); p = CDR(p)) {
		if (expr_assigns_var(CAR(p), var, fenv))
			return 1;
	}
	return 0;
}

static int sym_in_list(L lst, L sym)
{
	L p;
	for (p = lst; CONSP(p); p = CDR(p)) {
		if (CAR(p) == sym)
			return 1;
	}
	return 0;
}

/* 1 when FORM may assign VAR. A macro's expansion is what is read, so SETF, INCF, DOTIMES and the program's own
 * macros all end in the special forms below. */
static int expr_assigns_var(L form, L var, L fenv)
{
	L op, args, p;
	if (!CONSP(form))
		return 0;
	op = CAR(form);
	args = CDR(form);
	if (!SYMBOLP(op))
		return expr_list_assigns_var(form, var, fenv);
	if (op == S_QUOTE || sym_is_cl(op, "DECLARE"))
		return 0;
	if (sym_is_cl(op, "FUNCTION")) {
		L f = CONSP(args) ? CAR(args) : NIL;
		return CONSP(f) && sym_is_cl(CAR(f), "LAMBDA") ? expr_assigns_var(f, var, fenv) : 0;
	}
	if (sym_is_cl(op, "SETQ")) {
		for (p = args; CONSP(p); p = CONSP(CDR(p)) ? CDR(CDR(p)) : NIL) {
			if (CAR(p) == var || (CONSP(CDR(p)) && expr_assigns_var(CAR(CDR(p)), var, fenv)))
				return 1;
		}
		return 0;
	}
	if (sym_is_cl(op, "MULTIPLE-VALUE-SETQ") && CONSP(args))
		return sym_in_list(CAR(args), var) || expr_list_assigns_var(CDR(args), var, fenv);
	if (sym_is_cl(op, "LET") || sym_is_cl(op, "LET*")) {
		int seq = sym_is_cl(op, "LET*");
		int shadowed = 0;
		if (!CONSP(args))
			return 0;
		for (p = CAR(args); CONSP(p); p = CDR(p)) {
			L spec = CAR(p);
			L bvar = CONSP(spec) ? CAR(spec) : spec;
			L binit = (CONSP(spec) && CONSP(CDR(spec))) ? CAR(CDR(spec)) : NIL;
			if ((!seq || !shadowed) && expr_assigns_var(binit, var, fenv))
				return 1;
			if (bvar == var)
				shadowed = 1;
		}
		return shadowed ? 0 : expr_list_assigns_var(CDR(args), var, fenv);
	}
	if (sym_is_cl(op, "MULTIPLE-VALUE-BIND")) {
		if (!CONSP(args) || !CONSP(CDR(args)))
			return 0;
		if (expr_assigns_var(CAR(CDR(args)), var, fenv))
			return 1;
		return sym_in_list(CAR(args), var) ? 0 : expr_list_assigns_var(CDR(CDR(args)), var, fenv);
	}
	if (sym_is_cl(op, "LAMBDA"))
		return !CONSP(args) || sym_in_list(CAR(args), var) ? 0 : expr_list_assigns_var(CDR(args), var, fenv);
	if (sym_is_cl(op, "FLET") || sym_is_cl(op, "LABELS")) {
		if (!CONSP(args))
			return 0;
		for (p = CAR(args); CONSP(p); p = CDR(p)) {
			L def = CAR(p);
			if (CONSP(def) && CONSP(CDR(def)) && expr_list_assigns_var(CDR(CDR(def)), var, fenv))
				return 1;
		}
		return expr_list_assigns_var(CDR(args), var, fenv);
	}
	if (sym_is_cl(op, "MACROLET"))
		return CONSP(args) ? expr_list_assigns_var(CDR(args), var, fenv_add_macrolet(CAR(args), fenv)) : 0;
	if (sym_is_cl(op, "SYMBOL-MACROLET"))
		return 1;
	{
		L e = macroexpand(form, fenv);
		if (e != form)
			return expr_assigns_var(e, var, fenv);
	}
	return expr_list_assigns_var(args, var, fenv);
}

static int let_star_inits_assign_var(L rest_binds, L var, L fenv)
{
	L p;
	for (p = rest_binds; CONSP(p); p = CDR(p)) {
		L spec = CAR(p);
		L bvar = CONSP(spec) ? CAR(spec) : spec;
		L binit = (CONSP(spec) && CONSP(CDR(spec))) ? CAR(CDR(spec)) : NIL;
		if (expr_assigns_var(binit, var, fenv))
			return 1;
		if (bvar == var)
			return 0;
	}
	return 0;
}

static int query_array_info(cbc_fn_ctx *fc, L arr_expr, int *elem_bytes, int *elem_signed,
			    size_t *arr_len, int *has_len, int *val_kind)
{
	*elem_bytes = 8;
	*elem_signed = 1;
	if (arr_len)
		*arr_len = 0;
	if (has_len)
		*has_len = 0;
	if (val_kind)
		*val_kind = VK_INT;
	while (CONSP(arr_expr) && SYMBOLP(CAR(arr_expr)) && sym_is_cl(CAR(arr_expr), "THE") &&
	       list_length(CDR(arr_expr)) == 2)
		arr_expr = nth(2, arr_expr);
	if (STRP(arr_expr)) {
		*elem_bytes = 1;
		*elem_signed = 0;
		if (arr_len)
			*arr_len = STR_N(arr_expr);
		if (has_len)
			*has_len = 1;
		if (val_kind)
			*val_kind = VK_INT;
		return 1;
	}
	if (arrp(arr_expr)) {
		int eb = 8, es = 1, evk = VK_INT;
		if (KIND(arr_expr) == K_PVEC) {
			int pt = PVEC_TYPE(arr_expr);
			if (pt == PV_SINGLE) {
				eb = 4; es = 0; evk = VK_F32;
			} else if (pt == PV_DOUBLE) {
				eb = 8; es = 0; evk = VK_F64;
			} else {
				eb = (int)pv_size(pt);
				es = pt < 0;
			}
		}
		*elem_bytes = eb;
		*elem_signed = es;
		if (arr_len)
			*arr_len = arr_n(arr_expr);
		if (has_len)
			*has_len = 1;
		if (val_kind)
			*val_kind = evk;
		return 1;
	}
	if (SYMBOLP(arr_expr)) {
		cbc_local *loc = find_local(fc, arr_expr);
		if (loc && loc->is_array) {
			*elem_bytes = loc->elem_bytes;
			*elem_signed = loc->elem_signed;
			if (arr_len)
				*arr_len = loc->arr_len;
			if (has_len)
				*has_len = loc->has_len;
			if (val_kind)
				*val_kind = loc->val_kind;
			return 1;
		}
		if (!loc && (SYM_FLAGS(arr_expr) & SF_BOUND) &&
		    (arrp(SYM_VALUE(arr_expr)) || STRP(SYM_VALUE(arr_expr)))) {
			int gi = find_or_add_global(fc->m, arr_expr, arr_expr);
			*elem_bytes = fc->m->globs[gi].elem_bytes;
			*elem_signed = fc->m->globs[gi].elem_signed;
			if (arr_len)
				*arr_len = fc->m->globs[gi].arr_len;
			if (has_len)
				*has_len = 1;
			if (val_kind)
				*val_kind = fc->m->globs[gi].val_kind;
			return 1;
		}
	}
	if (CONSP(arr_expr) && SYMBOLP(CAR(arr_expr))) {
		L tsym = NIL;
		int slot_idx = -1, is_set = 0;
		if (sym_is_cl(CAR(arr_expr), "%STRUCT-REF") && list_length(CDR(arr_expr)) == 3) {
			L qt = nth(2, arr_expr), idxf = nth(3, arr_expr);
			if (CONSP(qt) && CAR(qt) == S_QUOTE && CONSP(CDR(qt)))
				qt = CAR(CDR(qt));
			if (SYMBOLP(qt) && INTP(idxf)) {
				tsym = qt;
				slot_idx = (int)iv_lo(INT_IV(idxf));
			}
		} else if (list_length(CDR(arr_expr)) == 1 &&
			   fn_is_struct_accessor(CAR(arr_expr), &tsym, &slot_idx, &is_set) && !is_set) {
			/* matched */
		}
		if (tsym != NIL && slot_idx >= 0) {
			cbc_struct_def *sd = get_or_build_struct(fc->m, tsym, arr_expr);
			if (slot_idx < sd->nfields && sd->fields[slot_idx].is_array) {
				cbc_struct_field *f = &sd->fields[slot_idx];
				*elem_bytes = f->elem_bytes;
				*elem_signed = f->elem_signed;
				if (arr_len)
					*arr_len = f->arr_len;
				if (has_len)
					*has_len = 1;
				if (val_kind)
					*val_kind = f->val_kind;
				return 1;
			}
		}
	}
	return 0;
}

static int try_const_iv(L expr, iv *out, int depth)
{
	if (depth > 16)
		return 0;
	if (INTP(expr)) {
		*out = INT_IV(expr);
		return 1;
	}
	if (SYMBOLP(expr) && expr != NIL && expr != T &&
	    (SYM_FLAGS(expr) & SF_CONST) && (SYM_FLAGS(expr) & SF_BOUND) &&
	    INTP(SYM_VALUE(expr))) {
		*out = INT_IV(SYM_VALUE(expr));
		return 1;
	}
	if (CONSP(expr) && SYMBOLP(CAR(expr))) {
		L op = CAR(expr), a = CDR(expr);
		int n = list_length(a);
		if (op == S_QUOTE && n == 1)
			return try_const_iv(CAR(a), out, depth + 1);
		if (sym_is_cl(op, "THE") && n == 2)
			return try_const_iv(CAR(CDR(a)), out, depth + 1);
	}
	return 0;
}

static int parse_const_int_rec(L form, int64_t *out, int depth)
{
	if (depth > 32)
		return 0;
	if (INTP(form)) {
		*out = (int64_t)iv_lo(INT_IV(form));
		return 1;
	}
	if (KIND(form) == K_CHR) {
		*out = (int64_t)(unsigned int)CHR_CODE(form);
		return 1;
	}
	if (SYMBOLP(form) && form != NIL && form != T &&
	    (SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND)) {
		L v = SYM_VALUE(form);
		if (INTP(v)) {
			*out = (int64_t)iv_lo(INT_IV(v));
			return 1;
		}
		if (KIND(v) == K_CHR) {
			*out = (int64_t)(unsigned int)CHR_CODE(v);
			return 1;
		}
		if (CONSP(v) && INTP(CAR(v)) && INTP(CDR(v))) {
			uint64_t sz = iv_lo(INT_IV(CAR(v))) & 0xFFFFFFFFULL;
			uint64_t pos = iv_lo(INT_IV(CDR(v))) & 0xFFFFFFFFULL;
			*out = (int64_t)((pos << 32) | sz);
			return 1;
		}
	}
	if (CONSP(form) && SYMBOLP(CAR(form))) {
		L op = CAR(form), a = CDR(form);
		int n = list_length(a);
		int64_t v0 = 0, v1 = 0;
		if (op == S_QUOTE && n == 1)
			return parse_const_int_rec(CAR(a), out, depth + 1);
		if (sym_is_cl(op, "THE") && n == 2)
			return parse_const_int_rec(CAR(CDR(a)), out, depth + 1);
		if ((sym_is_cl(op, "CHAR-CODE") || sym_is_cl(op, "CODE-CHAR")) && n == 1)
			return parse_const_int_rec(CAR(a), out, depth + 1);
		if (sym_is_cl(op, "LENGTH") && n == 1) {
			L target = CAR(a);
			if (STRP(target)) {
				*out = (int64_t)STR_N(target);
				return 1;
			}
			if (arrp(target)) {
				*out = (int64_t)arr_n(target);
				return 1;
			}
			if (SYMBOLP(target) && (SYM_FLAGS(target) & SF_BOUND)) {
				L tv = SYM_VALUE(target);
				if (STRP(tv)) {
					*out = (int64_t)STR_N(tv);
					return 1;
				}
				if (arrp(tv)) {
					*out = (int64_t)arr_n(tv);
					return 1;
				}
			}
			return 0;
		}
		if (sym_is_cl(op, "1+") && n == 1 && parse_const_int_rec(CAR(a), &v0, depth + 1)) {
			*out = (int64_t)((uint64_t)v0 + 1ULL);
			return 1;
		}
		if (sym_is_cl(op, "1-") && n == 1 && parse_const_int_rec(CAR(a), &v0, depth + 1)) {
			*out = (int64_t)((uint64_t)v0 - 1ULL);
			return 1;
		}
		if (sym_is_cl(op, "LOGNOT") && n == 1 && parse_const_int_rec(CAR(a), &v0, depth + 1)) {
			*out = (int64_t)(~(uint64_t)v0);
			return 1;
		}
		if (sym_is_cl(op, "INTEGER-LENGTH") && n == 1) {
			iv iv0;
			if (try_const_iv(CAR(a), &iv0, 0)) {
				*out = (int64_t)iv_length(iv0);
				return 1;
			}
			if (CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a))) && sym_is_cl(CAR(CAR(a)), "THE") &&
			    list_length(CDR(CAR(a))) == 2) {
				int bits = 0, sgn = 0;
				if (parse_int_type_spec(nth(1, CAR(a)), &bits, &sgn) &&
				    parse_const_int_rec(nth(2, CAR(a)), &v0, depth + 1)) {
					uint64_t u = (sgn && v0 < 0) ? ~(uint64_t)v0 : (uint64_t)v0;
					int64_t len = 0;
					while (u) {
						u >>= 1;
						len++;
					}
					*out = len;
					return 1;
				}
			}
			return 0;
		}
		if (sym_is_cl(op, "LOGCOUNT") && n == 1) {
			iv iv0;
			if (try_const_iv(CAR(a), &iv0, 0)) {
				*out = (int64_t)iv_logcount(iv0);
				return 1;
			}
			if (CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a))) && sym_is_cl(CAR(CAR(a)), "THE") &&
			    list_length(CDR(CAR(a))) == 2) {
				int bits = 0, sgn = 0;
				if (parse_int_type_spec(nth(1, CAR(a)), &bits, &sgn) &&
				    parse_const_int_rec(nth(2, CAR(a)), &v0, depth + 1)) {
					uint64_t u = (sgn && v0 < 0) ? ~(uint64_t)v0 : (uint64_t)v0;
					int64_t cnt = 0;
					while (u) {
						u &= (u - 1ULL);
						cnt++;
					}
					*out = cnt;
					return 1;
				}
			}
			return 0;
		}
		if (sym_is_cl(op, "BYTE") && n == 2 &&
		    parse_const_int_rec(CAR(a), &v0, depth + 1) &&
		    parse_const_int_rec(CAR(CDR(a)), &v1, depth + 1)) {
			uint64_t sz = (uint64_t)(uint32_t)v0;
			uint64_t pos = (uint64_t)(uint32_t)v1;
			*out = (int64_t)((pos << 32) | sz);
			return 1;
		}
		if (sym_is_cl(op, "BYTE-SIZE") && n == 1 && parse_const_int_rec(CAR(a), &v0, depth + 1)) {
			*out = (int64_t)(uint32_t)((uint64_t)v0 & 0xFFFFFFFFULL);
			return 1;
		}
		if (sym_is_cl(op, "BYTE-POSITION") && n == 1 && parse_const_int_rec(CAR(a), &v0, depth + 1)) {
			*out = (int64_t)(uint32_t)(((uint64_t)v0 >> 32) & 0xFFFFFFFFULL);
			return 1;
		}
		if ((sym_is_cl(op, "LDB") || sym_is_cl(op, "LDB-TEST") || sym_is_cl(op, "MASK-FIELD")) && n == 2 &&
		    parse_const_int_rec(CAR(a), &v0, depth + 1) &&
		    parse_const_int_rec(CAR(CDR(a)), &v1, depth + 1)) {
			int64_t sz = (int64_t)(uint32_t)((uint64_t)v0 & 0xFFFFFFFFULL);
			int64_t pos = (int64_t)(uint32_t)(((uint64_t)v0 >> 32) & 0xFFFFFFFFULL);
			uint64_t x = (uint64_t)v1;
			if (sz <= 0 || pos >= 64) {
				*out = 0;
			} else if (sym_is_cl(op, "MASK-FIELD")) {
				int64_t eff = (sz > 64 - pos) ? (64 - pos) : sz;
				uint64_t lm = (eff >= 64) ? UINT64_MAX : ((1ULL << (unsigned)eff) - 1ULL);
				*out = (int64_t)(x & (lm << (unsigned)pos));
			} else {
				uint64_t r = x >> (unsigned)pos;
				if (sz < 64)
					r &= (1ULL << (unsigned)sz) - 1ULL;
				*out = sym_is_cl(op, "LDB-TEST") ? (r != 0 ? 1 : 0) : (int64_t)r;
			}
			return 1;
		}
		if ((sym_is_cl(op, "DPB") || sym_is_cl(op, "DEPOSIT-FIELD")) && n == 3) {
			int64_t v2 = 0;
			if (parse_const_int_rec(nth(0, a), &v0, depth + 1) &&
			    parse_const_int_rec(nth(1, a), &v1, depth + 1) &&
			    parse_const_int_rec(nth(2, a), &v2, depth + 1)) {
				int64_t sz = (int64_t)(uint32_t)((uint64_t)v1 & 0xFFFFFFFFULL);
				int64_t pos = (int64_t)(uint32_t)(((uint64_t)v1 >> 32) & 0xFFFFFFFFULL);
				uint64_t nv = (uint64_t)v0;
				uint64_t x = (uint64_t)v2;
				if (sz <= 0 || pos >= 64) {
					*out = (int64_t)x;
				} else {
					int64_t eff = (sz > 64 - pos) ? (64 - pos) : sz;
					uint64_t lm = (eff >= 64) ? UINT64_MAX : ((1ULL << (unsigned)eff) - 1ULL);
					uint64_t pm = lm << (unsigned)pos;
					uint64_t ins = sym_is_cl(op, "DPB") ? ((nv & lm) << (unsigned)pos) : (nv & pm);
					*out = (int64_t)((x & ~pm) | ins);
				}
				return 1;
			}
		}
		if ((sym_is_cl(op, "LOGANDC1") || sym_is_cl(op, "LOGANDC2") ||
		     sym_is_cl(op, "LOGORC1") || sym_is_cl(op, "LOGORC2") ||
		     sym_is_cl(op, "LOGNAND") || sym_is_cl(op, "LOGNOR")) && n == 2 &&
		    parse_const_int_rec(CAR(a), &v0, depth + 1) &&
		    parse_const_int_rec(CAR(CDR(a)), &v1, depth + 1)) {
			uint64_t ua = (uint64_t)v0, ub = (uint64_t)v1;
			if (sym_is_cl(op, "LOGANDC1"))      *out = (int64_t)((~ua) & ub);
			else if (sym_is_cl(op, "LOGANDC2")) *out = (int64_t)(ua & (~ub));
			else if (sym_is_cl(op, "LOGORC1"))  *out = (int64_t)((~ua) | ub);
			else if (sym_is_cl(op, "LOGORC2"))  *out = (int64_t)(ua | (~ub));
			else if (sym_is_cl(op, "LOGNAND"))  *out = (int64_t)(~(ua & ub));
			else                                *out = (int64_t)(~(ua | ub));
			return 1;
		}
		if (sym_is_cl(op, "LOGEQV")) {
			L p = a;
			uint64_t acc = UINT64_MAX;
			if (n == 0) {
				*out = -1;
				return 1;
			}
			if (!parse_const_int_rec(CAR(p), &v0, depth + 1))
				return 0;
			acc = (uint64_t)v0;
			for (p = CDR(p); CONSP(p); p = CDR(p)) {
				if (!parse_const_int_rec(CAR(p), &v1, depth + 1))
					return 0;
				acc = ~(acc ^ (uint64_t)v1);
			}
			*out = (int64_t)acc;
			return 1;
		}
		if (sym_is_cl(op, "ASH") && n == 2 &&
		    parse_const_int_rec(CAR(a), &v0, depth + 1) &&
		    parse_const_int_rec(CAR(CDR(a)), &v1, depth + 1)) {
			iv iv0;
			int is_u = try_const_iv(CAR(a), &iv0, 0) && !iv_negp(iv0);
			if (v1 >= 0 && v1 < 64)
				*out = (int64_t)((uint64_t)v0 << (unsigned int)v1);
			else if (v1 < 0 && v1 > -64)
				*out = is_u ? (int64_t)((uint64_t)v0 >> (unsigned int)(-v1))
					    : (v0 >> (unsigned int)(-v1));
			else
				*out = (!is_u && v1 < 0 && v0 < 0) ? -1 : 0;
			return 1;
		}
		if (sym_is_cl(op, "+") || sym_is_cl(op, "*") || sym_is_cl(op, "-") ||
		    sym_is_cl(op, "LOGIOR") || sym_is_cl(op, "LOGAND") || sym_is_cl(op, "LOGXOR")) {
			L p = a;
			uint64_t acc = 0;
			if (n == 0) {
				if (sym_is_cl(op, "+") || sym_is_cl(op, "LOGIOR") || sym_is_cl(op, "LOGXOR")) {
					*out = 0;
					return 1;
				}
				if (sym_is_cl(op, "*")) {
					*out = 1;
					return 1;
				}
				if (sym_is_cl(op, "LOGAND")) {
					*out = -1;
					return 1;
				}
				return 0;
			}
			if (!parse_const_int_rec(CAR(p), &v0, depth + 1))
				return 0;
			acc = (uint64_t)v0;
			if (n == 1) {
				*out = sym_is_cl(op, "-") ? (int64_t)(0ULL - acc) : (int64_t)acc;
				return 1;
			}
			for (p = CDR(p); CONSP(p); p = CDR(p)) {
				if (!parse_const_int_rec(CAR(p), &v1, depth + 1))
					return 0;
				if (sym_is_cl(op, "+"))
					acc += (uint64_t)v1;
				else if (sym_is_cl(op, "-"))
					acc -= (uint64_t)v1;
				else if (sym_is_cl(op, "*"))
					acc *= (uint64_t)v1;
				else if (sym_is_cl(op, "LOGIOR"))
					acc |= (uint64_t)v1;
				else if (sym_is_cl(op, "LOGAND"))
					acc &= (uint64_t)v1;
				else
					acc ^= (uint64_t)v1;
			}
			*out = (int64_t)acc;
			return 1;
		}
	}
	return 0;
}

static int parse_const_int(L form, int64_t *out)
{
	return parse_const_int_rec(form, out, 0);
}

/* ---- Expression compiler ------------------------------------------------ */

static int compile_expr(cbc_fn_ctx *fc, L form, int dst, int depth);

static int temp_reg(int depth, L form)
{
	if (depth >= REG_TEMP_MAX)
		ctil_error(form, "cbc: expression nesting exceeds %d temporaries", REG_TEMP_MAX);
	return REG_TEMP_BASE + depth;
}

static int compile_progn(cbc_fn_ctx *fc, L forms, int dst, int depth)
{
	int vk = VK_INT;
	if (!CONSP(forms)) {
		emit_const64(fc->m, dst, 0);
		return VK_INT;
	}
	for (; CONSP(forms); forms = CDR(forms))
		vk = compile_expr(fc, CAR(forms), dst, depth);
	return vk;
}

static int emit_array_load(cbc_fn_ctx *fc, L arr_expr, L idx_expr, int dst, int depth, L form, int force_u8)
{
	int ebytes = 8, esgn = 1, evk = VK_INT;
	int r_arr = temp_reg(depth, form);
	int r_idx = temp_reg(depth + 1, form);
	int w;

	if (force_u8) {
		ebytes = 1;
		esgn = 0;
		evk = VK_INT;
	} else {
		query_array_info(fc, arr_expr, &ebytes, &esgn, NULL, NULL, &evk);
	}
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
	if (evk == VK_INT && esgn && ebytes < 8)
		emit_word(fc->m, enc_da(OP_SEXT, w, dst, dst));
	return evk;
}

static int emit_array_store(cbc_fn_ctx *fc, L arr_expr, L idx_expr, L val_expr, int dst, int depth, L form, int force_u8)
{
	int ebytes = 8, esgn = 1, evk = VK_INT;
	int r_arr = temp_reg(depth, form);
	int r_idx = temp_reg(depth + 1, form);
	int r_val = temp_reg(depth + 2, form);
	int w, vk;

	if (force_u8) {
		ebytes = 1;
		esgn = 0;
		evk = VK_INT;
	} else {
		query_array_info(fc, arr_expr, &ebytes, &esgn, NULL, NULL, &evk);
	}
	compile_expr(fc, arr_expr, r_arr, depth);
	compile_expr(fc, idx_expr, r_idx, depth + 1);
	vk = compile_expr(fc, val_expr, r_val, depth + 2);
	if (evk != VK_INT)
		emit_coerce_val_expr(fc, val_expr, r_val, vk, evk);

	if (ebytes > 1) {
		int sh = ebytes == 2 ? 1 : ebytes == 4 ? 2 : 3;
		emit_const64(fc->m, REG_SCR0, (uint64_t)sh);
		emit_word(fc->m, enc_dab(OP_SHL, W64, r_idx, r_idx, REG_SCR0));
	}
	emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR0, r_arr, r_idx));
	w = width_code(ebytes);
	emit_word(fc->m, enc_iab(OP_ST, w, 0, REG_SCR0, r_val));
	emit_mov(fc->m, dst, r_val);
	return evk;
}

static void emit_init_array_contents(cbc_fn_ctx *fc, int32_t base_off, int64_t n, int ebytes, int evk,
				     L init_contents, int depth, L form)
{
	int w = width_code(ebytes);
	int64_t k;
	L ic = init_contents;

	if (CONSP(ic) && CAR(ic) == S_QUOTE && CONSP(CDR(ic))) {
		L q = CAR(CDR(ic));
		if (q == NIL || CONSP(q)) {
			L p = q;
			if (list_length(q) != (int)n)
				ctil_error(form, "cbc: :initial-contents length mismatch");
			for (k = 0; k < n; k++, p = CDR(p)) {
				uint64_t ev = encode_const_datum(CAR(p), evk, form, "make-array");
				emit_const64(fc->m, REG_SCR0, ev);
				emit_base_st(fc->m, w, REG_SCR0, REG_SP, (uint64_t)(base_off + k * ebytes));
			}
			return;
		}
		ic = q;
	}

	if (SYMBOLP(ic) && ic != NIL && (SYM_FLAGS(ic) & SF_BOUND))
		ic = SYM_VALUE(ic);

	if (arrp(ic)) {
		if ((int64_t)arr_n(ic) != n)
			ctil_error(form, "cbc: :initial-contents array length mismatch");
		for (k = 0; k < n; k++) {
			uint64_t ev = encode_const_datum(arr_ref(ic, (size_t)k), evk, form, "make-array");
			emit_const64(fc->m, REG_SCR0, ev);
			emit_base_st(fc->m, w, REG_SCR0, REG_SP, (uint64_t)(base_off + k * ebytes));
		}
		return;
	}

	if (STRP(ic)) {
		if ((int64_t)STR_N(ic) != n)
			ctil_error(form, "cbc: :initial-contents string length mismatch");
		for (k = 0; k < n; k++) {
			emit_const64(fc->m, REG_SCR0, (uint64_t)(unsigned char)STR_P(ic)[k]);
			emit_base_st(fc->m, w, REG_SCR0, REG_SP, (uint64_t)(base_off + k * ebytes));
		}
		return;
	}

	if (CONSP(ic) && SYMBOLP(CAR(ic)) && (sym_is_cl(CAR(ic), "LIST") || sym_is_cl(CAR(ic), "VECTOR"))) {
		L p = CDR(ic);
		int r_val = temp_reg(depth, form);
		if (list_length(p) != (int)n)
			ctil_error(form, "cbc: :initial-contents length mismatch");
		for (k = 0; k < n; k++, p = CDR(p)) {
			int ivk = compile_expr(fc, CAR(p), r_val, depth);
			if (evk != VK_INT)
				emit_coerce_val_expr(fc, CAR(p), r_val, ivk, evk);
			emit_base_st(fc->m, w, r_val, REG_SP, (uint64_t)(base_off + k * ebytes));
		}
		return;
	}

	if (ic == NIL || CONSP(ic)) {
		L p = ic;
		if (list_length(ic) != (int)n)
			ctil_error(form, "cbc: :initial-contents list length mismatch");
		for (k = 0; k < n; k++, p = CDR(p)) {
			uint64_t ev = encode_const_datum(CAR(p), evk, form, "make-array");
			emit_const64(fc->m, REG_SCR0, ev);
			emit_base_st(fc->m, w, REG_SCR0, REG_SP, (uint64_t)(base_off + k * ebytes));
		}
		return;
	}

	ctil_error(form, "cbc: unsupported make-array :initial-contents form");
}

static void emit_make_array(cbc_fn_ctx *fc, L args, int dst, int depth, L form,
			    int *out_ebytes, int *out_esgn, size_t *out_len, int *out_vk)
{
	int64_t n = 0;
	int ebytes = 8, esgn = 1, evk = VK_INT;
	L init_expr = ABSENT;
	L init_contents = ABSENT;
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
			if (!parse_elem_type_spec_ex(kv, &ebytes, &esgn, &evk))
				ctil_error(form, "cbc: unsupported make-array :element-type");
		} else if (kw_is_name(kw, "INITIAL-ELEMENT")) {
			init_expr = kv;
		} else if (kw_is_name(kw, "INITIAL-CONTENTS")) {
			init_contents = kv;
		} else {
			ctil_error(form, "cbc: unsupported make-array keyword %s", SYMBOLP(kw) ? SYM_NAME(kw) : "?");
		}
	}

	if (init_expr != ABSENT && init_contents != ABSENT)
		ctil_error(form, "cbc: make-array cannot specify both :initial-element and :initial-contents");

	arr_off = frame_alloc(fc, (int32_t)(n * ebytes), 8);
	if (out_ebytes) *out_ebytes = ebytes;
	if (out_esgn) *out_esgn = esgn;
	if (out_len) *out_len = (size_t)n;
	if (out_vk) *out_vk = evk;

	w = width_code(ebytes);
	if (init_contents != ABSENT) {
		emit_init_array_contents(fc, arr_off, n, ebytes, evk, init_contents, depth, form);
	} else if (n > 0) {
		int r_val = temp_reg(depth, form);
		int lbl_loop = new_label(fc);
		int lbl_done = new_label(fc);

		if (init_expr != ABSENT) {
			int ivk = compile_expr(fc, init_expr, r_val, depth);
			if (evk != VK_INT)
				emit_coerce_val_expr(fc, init_expr, r_val, ivk, evk);
		} else {
			emit_const64(fc->m, r_val, 0);
		}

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

static int emit_struct_ref(cbc_fn_ctx *fc, L obj_expr, L tsym, int slot_idx, int dst, int depth, L form)
{
	cbc_struct_def *sd = get_or_build_struct(fc->m, tsym, form);
	cbc_struct_field f;
	int r_obj = temp_reg(depth, form);
	int w;

	if (slot_idx < 0 || slot_idx >= sd->nfields)
		ctil_error(form, "cbc: struct slot index %d out of range for %s", slot_idx, SYM_NAME(tsym));
	f = sd->fields[slot_idx];
	compile_expr(fc, obj_expr, r_obj, depth);
	if (f.is_array) {
		emit_base_addr(fc->m, dst, r_obj, (uint64_t)f.offset);
		return VK_INT;
	}
	w = width_code(f.elem_bytes);
	emit_base_ld(fc->m, w, dst, r_obj, (uint64_t)f.offset);
	if (f.val_kind == VK_INT && f.elem_signed && f.elem_bytes < 8)
		emit_word(fc->m, enc_da(OP_SEXT, w, dst, dst));
	return f.val_kind;
}

static int emit_struct_set(cbc_fn_ctx *fc, L obj_expr, L tsym, int slot_idx, L val_expr, int dst, int depth, L form)
{
	cbc_struct_def *sd = get_or_build_struct(fc->m, tsym, form);
	cbc_struct_field f;
	int r_obj = temp_reg(depth, form);
	int r_val = temp_reg(depth + 1, form);
	int w, vk;

	if (slot_idx < 0 || slot_idx >= sd->nfields)
		ctil_error(form, "cbc: struct slot index %d out of range for %s", slot_idx, SYM_NAME(tsym));
	f = sd->fields[slot_idx];
	if (f.is_array)
		ctil_error(form, "cbc: cannot assign whole array field %s of %s", SYM_NAME(f.name), SYM_NAME(tsym));
	compile_expr(fc, obj_expr, r_obj, depth);
	vk = compile_expr(fc, val_expr, r_val, depth + 1);
	if (f.val_kind != VK_INT)
		emit_coerce_val_expr(fc, val_expr, r_val, vk, f.val_kind);
	w = width_code(f.elem_bytes);
	emit_base_st(fc->m, w, r_val, r_obj, (uint64_t)f.offset);
	emit_mov(fc->m, dst, r_val);
	return f.val_kind;
}

static void emit_make_struct(cbc_fn_ctx *fc, L sname, L ctor_sym, L make_form, L args, int dst, int depth, L form)
{
	cbc_struct_def *sd = get_or_build_struct(fc->m, sname, form);
	int sd_idx = (int)(sd - fc->m->structs);
	int nfields = sd->nfields;
	L *slot_exprs = nfields ? xrealloc(NULL, (size_t)nfields * sizeof(L)) : NULL;
	L fn = SYM_FN(ctor_sym);
	L params = FN_PARAMS(fn);
	int i;
	int32_t soff;

	for (i = 0; i < nfields; i++)
		slot_exprs[i] = sd->fields[i].initform;

	if (CONSP(params) && SYMBOLP(CAR(params)) && sym_is_cl(CAR(params), "&KEY")) {
		L p;
		for (p = args; CONSP(p); p = CDR(CDR(p))) {
			L kw = CAR(p), kv;
			int matched = 0;
			if (!CONSP(CDR(p))) {
				free(slot_exprs);
				ctil_error(form, "cbc: odd keyword arguments to %s", SYM_NAME(ctor_sym));
			}
			kv = CAR(CDR(p));
			for (i = 0; i < nfields; i++) {
				if (kw_is_name(kw, SYM_NAME(sd->fields[i].name))) {
					slot_exprs[i] = kv;
					matched = 1;
					break;
				}
			}
			if (!matched) {
				free(slot_exprs);
				ctil_error(form, "cbc: unknown keyword %s in %s",
					   SYMBOLP(kw) ? SYM_NAME(kw) : "?", SYM_NAME(ctor_sym));
			}
		}
	} else {
		/* BOA constructor: map positional args through (%make-struct 'name e0 e1 ...) */
		int nparams = list_length(params);
		int nargs = list_length(args);
		L ma = CDR(CDR(make_form));
		if (nargs != nparams) {
			free(slot_exprs);
			ctil_error(form, "cbc: wrong number of arguments to %s (%d, expected %d)",
				   SYM_NAME(ctor_sym), nargs, nparams);
		}
		for (i = 0; i < nfields && CONSP(ma); i++, ma = CDR(ma)) {
			L me = CAR(ma);
			L pp = params, ap = args;
			int bound = 0;
			for (; CONSP(pp) && CONSP(ap); pp = CDR(pp), ap = CDR(ap)) {
				if (CAR(pp) == me) {
					slot_exprs[i] = CAR(ap);
					bound = 1;
					break;
				}
			}
			if (!bound)
				slot_exprs[i] = me;
		}
	}

	soff = frame_alloc(fc, (int32_t)sd->size, (int32_t)(sd->align < 8 ? 8 : sd->align));

	for (i = 0; i < nfields; i++) {
		cbc_struct_field f = fc->m->structs[sd_idx].fields[i];
		L expr = slot_exprs[i];
		int r_val = temp_reg(depth, form);
		if (f.is_array) {
			if (f.arr_len > 0) {
				int w = width_code(f.elem_bytes);
				L init_el = ABSENT;
				L init_contents = ABSENT;
				if (CONSP(expr) && SYMBOLP(CAR(expr)) && sym_is_cl(CAR(expr), "MAKE-ARRAY")) {
					L kp;
					for (kp = CDR(CDR(expr)); CONSP(kp) && CONSP(CDR(kp)); kp = CDR(CDR(kp))) {
						if (kw_is_name(CAR(kp), "INITIAL-ELEMENT"))
							init_el = CAR(CDR(kp));
						else if (kw_is_name(CAR(kp), "INITIAL-CONTENTS"))
							init_contents = CAR(CDR(kp));
					}
				}
				if (init_contents != ABSENT) {
					emit_init_array_contents(fc, soff + (int32_t)f.offset, (int64_t)f.arr_len,
								 f.elem_bytes, f.val_kind, init_contents, depth, form);
				} else {
					int lbl_loop = new_label(fc);
					int lbl_done = new_label(fc);
					if (init_el != ABSENT) {
						int ivk = compile_expr(fc, init_el, r_val, depth);
						if (f.val_kind != VK_INT)
							emit_coerce_val_expr(fc, init_el, r_val, ivk, f.val_kind);
					} else {
						emit_const64(fc->m, r_val, 0);
					}
					emit_frame_addr(fc->m, REG_SCR0, soff + (int32_t)f.offset);
					emit_const64(fc->m, REG_SCR1, (uint64_t)f.arr_len);
					emit_const64(fc->m, REG_SCR2, (uint64_t)f.elem_bytes);
					emit_const64(fc->m, REG_SCR3, 1);
					bind_label(fc, lbl_loop);
					emit_branch(fc, OP_BZ, REG_SCR1, lbl_done);
					emit_word(fc->m, enc_iab(OP_ST, w, 0, REG_SCR0, r_val));
					emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR0, REG_SCR0, REG_SCR2));
					emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR3));
					emit_branch(fc, OP_BR, 0, lbl_loop);
					bind_label(fc, lbl_done);
				}
			}
		} else {
			int vk = compile_expr(fc, expr, r_val, depth);
			int w = width_code(f.elem_bytes);
			if (f.val_kind != VK_INT)
				emit_coerce_val_expr(fc, expr, r_val, vk, f.val_kind);
			emit_base_st(fc->m, w, r_val, REG_SP, (uint64_t)(soff + (int32_t)f.offset));
		}
	}

	free(slot_exprs);
	emit_frame_addr(fc->m, dst, soff);
}

static void emit_ash(cbc_fn_ctx *fc, L x_expr, L c_expr, int dst, int depth, L form)
{
	int64_t k = 0;
	int r_x = temp_reg(depth, form);
	int is_unsigned = (query_int_signedness(fc, x_expr, 0) == 0);
	int shr_op = is_unsigned ? OP_SHRU : OP_SHRS;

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
			emit_word(fc->m, enc_dab(shr_op, W64, dst, r_x, REG_SCR0));
		} else if (is_unsigned) {
			emit_const64(fc->m, dst, 0);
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

		/* c < 0: neg_c = -c; if neg_c >= 64 -> (unsigned ? 0 : shrs64(x, 63)) else shr(x, neg_c) */
		bind_label(fc, lbl_neg);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR2, REG_SCR0, r_c));
		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, REG_SCR2, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_rbig);
		emit_word(fc->m, enc_dab(shr_op, W64, dst, r_x, REG_SCR2));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_rbig);
		if (is_unsigned) {
			emit_const64(fc->m, dst, 0);
		} else {
			emit_const64(fc->m, REG_SCR0, 63);
			emit_word(fc->m, enc_dab(OP_SHRS, W64, dst, r_x, REG_SCR0));
		}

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

		emit_word(fc->m, enc_dab(OP_SHRU, W64, REG_SCR2, r_x, r_pos));
		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_sz, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_full);

		emit_const64(fc->m, REG_SCR0, 1);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR1, REG_SCR0, r_sz));
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR0));
		emit_word(fc->m, enc_dab(OP_AND, W64, dst, REG_SCR2, REG_SCR1));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_zero);
		emit_const64(fc->m, dst, 0);
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_full);
		emit_mov(fc->m, dst, REG_SCR2);

		bind_label(fc, lbl_done);
	}
}

static int is_literal_byte_form(L bspec, L *sz_out, L *pos_out)
{
	if (CONSP(bspec) && SYMBOLP(CAR(bspec)) && sym_is_cl(CAR(bspec), "BYTE") &&
	    list_length(CDR(bspec)) == 2) {
		*sz_out = nth(1, bspec);
		*pos_out = nth(2, bspec);
		return 1;
	}
	return 0;
}

static int parse_const_bytespec(L bspec, int64_t *sz_out, int64_t *pos_out)
{
	L sz_e = NIL, pos_e = NIL;
	int64_t packed = 0;
	if (is_literal_byte_form(bspec, &sz_e, &pos_e))
		return parse_const_int(sz_e, sz_out) && parse_const_int(pos_e, pos_out);
	if (parse_const_int(bspec, &packed)) {
		*sz_out = (int64_t)(uint32_t)((uint64_t)packed & 0xFFFFFFFFULL);
		*pos_out = (int64_t)(uint32_t)(((uint64_t)packed >> 32) & 0xFFFFFFFFULL);
		return 1;
	}
	return 0;
}

static void emit_unpack_bytespec(cbc_fn_ctx *fc, L bspec, int r_sz, int r_pos, int depth, L form)
{
	L sz_e = NIL, pos_e = NIL;
	(void)form;
	if (is_literal_byte_form(bspec, &sz_e, &pos_e)) {
		compile_expr(fc, sz_e, r_sz, depth);
		compile_expr(fc, pos_e, r_pos, depth + 1);
		return;
	}
	compile_expr(fc, bspec, r_sz, depth);
	emit_const64(fc->m, REG_SCR0, 32);
	emit_word(fc->m, enc_dab(OP_SHRU, W64, r_pos, r_sz, REG_SCR0));
	emit_word(fc->m, enc_da(OP_ZEXT, W32, r_sz, r_sz));
}

static void emit_byte(cbc_fn_ctx *fc, L sz_expr, L pos_expr, int dst, int depth, L form)
{
	int64_t sz = 0, pos = 0;
	if (parse_const_int(sz_expr, &sz) && parse_const_int(pos_expr, &pos)) {
		uint64_t packed = ((uint64_t)(uint32_t)pos << 32) | (uint64_t)(uint32_t)sz;
		emit_const64(fc->m, dst, packed);
		return;
	}
	{
		int r_sz = temp_reg(depth, form);
		int r_pos = temp_reg(depth + 1, form);
		compile_expr(fc, sz_expr, r_sz, depth);
		compile_expr(fc, pos_expr, r_pos, depth + 1);
		emit_word(fc->m, enc_da(OP_ZEXT, W32, REG_SCR0, r_sz));
		emit_const64(fc->m, REG_SCR1, 32);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR2, r_pos, REG_SCR1));
		emit_word(fc->m, enc_dab(OP_OR, W64, dst, REG_SCR0, REG_SCR2));
	}
}

static void emit_ldb_bspec(cbc_fn_ctx *fc, L bspec, L x_expr, int dst, int depth, L form)
{
	int64_t sz = 0, pos = 0;
	if (parse_const_bytespec(bspec, &sz, &pos)) {
		emit_ldb(fc, mk_int64(sz), mk_int64(pos), x_expr, dst, depth, form);
		return;
	}
	{
		int r_sz = temp_reg(depth, form);
		int r_pos = temp_reg(depth + 1, form);
		int r_x = temp_reg(depth + 2, form);
		int lbl_zero = new_label(fc);
		int lbl_full = new_label(fc);
		int lbl_done = new_label(fc);

		emit_unpack_bytespec(fc, bspec, r_sz, r_pos, depth, form);
		compile_expr(fc, x_expr, r_x, depth + 2);

		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_pos, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_zero);
		emit_branch(fc, OP_BZ, r_sz, lbl_zero);

		emit_word(fc->m, enc_dab(OP_SHRU, W64, REG_SCR2, r_x, r_pos));
		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_sz, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_full);

		emit_const64(fc->m, REG_SCR0, 1);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR1, REG_SCR0, r_sz));
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR0));
		emit_word(fc->m, enc_dab(OP_AND, W64, dst, REG_SCR2, REG_SCR1));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_zero);
		emit_const64(fc->m, dst, 0);
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_full);
		emit_mov(fc->m, dst, REG_SCR2);

		bind_label(fc, lbl_done);
	}
}

static void emit_dpb_or_deposit(cbc_fn_ctx *fc, L nv_expr, L bspec, L x_expr, int is_deposit,
				int dst, int depth, L form)
{
	int64_t sz = 0, pos = 0;
	int r_nv = temp_reg(depth, form);
	compile_expr(fc, nv_expr, r_nv, depth);

	if (parse_const_bytespec(bspec, &sz, &pos)) {
		int r_x = temp_reg(depth + 1, form);
		compile_expr(fc, x_expr, r_x, depth + 1);
		if (sz <= 0 || pos >= 64) {
			emit_mov(fc->m, dst, r_x);
			return;
		}
		{
			int64_t eff = (sz > 64 - pos) ? (64 - pos) : sz;
			uint64_t lmask = (eff >= 64) ? UINT64_MAX : ((1ULL << (unsigned)eff) - 1ULL);
			uint64_t pmask = lmask << (unsigned)pos;
			if (pmask == UINT64_MAX) {
				emit_mov(fc->m, dst, r_nv);
				return;
			}
			if (is_deposit) {
				emit_const64(fc->m, REG_SCR0, pmask);
				emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR1, r_nv, REG_SCR0));
			} else {
				if (lmask == UINT64_MAX) {
					emit_mov(fc->m, REG_SCR1, r_nv);
				} else {
					emit_const64(fc->m, REG_SCR0, lmask);
					emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR1, r_nv, REG_SCR0));
				}
				if (pos > 0) {
					emit_const64(fc->m, REG_SCR0, (uint64_t)pos);
					emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR1, REG_SCR1, REG_SCR0));
				}
			}
			emit_const64(fc->m, REG_SCR0, ~pmask);
			emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR2, r_x, REG_SCR0));
			emit_word(fc->m, enc_dab(OP_OR, W64, dst, REG_SCR2, REG_SCR1));
			return;
		}
	}

	/* Dynamic bytespec */
	{
		int r_sz = temp_reg(depth + 1, form);
		int r_pos = temp_reg(depth + 2, form);
		int r_x = temp_reg(depth + 3, form);
		int lbl_unchanged = new_label(fc);
		int lbl_full = new_label(fc);
		int lbl_havemask = new_label(fc);
		int lbl_done = new_label(fc);

		emit_unpack_bytespec(fc, bspec, r_sz, r_pos, depth + 1, form);
		compile_expr(fc, x_expr, r_x, depth + 3);

		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_pos, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_unchanged);
		emit_branch(fc, OP_BZ, r_sz, lbl_unchanged);

		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR2, r_sz, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR2, lbl_full);

		emit_const64(fc->m, REG_SCR0, 1);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR1, REG_SCR0, r_sz));
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR0));
		emit_branch(fc, OP_BR, 0, lbl_havemask);

		bind_label(fc, lbl_full);
		emit_const64(fc->m, REG_SCR1, UINT64_MAX);

		bind_label(fc, lbl_havemask);
		/* REG_SCR1 = lmask, REG_SCR2 = pmask = lmask << r_pos */
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR2, REG_SCR1, r_pos));
		if (is_deposit) {
			emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR0, r_nv, REG_SCR2));
		} else {
			emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR0, r_nv, REG_SCR1));
			emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR0, REG_SCR0, r_pos));
		}
		emit_const64(fc->m, REG_SCR3, UINT64_MAX);
		emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR2, REG_SCR2, REG_SCR3));
		emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR2, r_x, REG_SCR2));
		emit_word(fc->m, enc_dab(OP_OR, W64, dst, REG_SCR2, REG_SCR0));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_unchanged);
		emit_mov(fc->m, dst, r_x);

		bind_label(fc, lbl_done);
	}
}

static void emit_mask_field(cbc_fn_ctx *fc, L bspec, L x_expr, int dst, int depth, L form)
{
	int64_t sz = 0, pos = 0;
	if (parse_const_bytespec(bspec, &sz, &pos)) {
		int r_x = temp_reg(depth, form);
		compile_expr(fc, x_expr, r_x, depth);
		if (sz <= 0 || pos >= 64) {
			emit_const64(fc->m, dst, 0);
			return;
		}
		{
			int64_t eff = (sz > 64 - pos) ? (64 - pos) : sz;
			uint64_t lmask = (eff >= 64) ? UINT64_MAX : ((1ULL << (unsigned)eff) - 1ULL);
			uint64_t pmask = lmask << (unsigned)pos;
			if (pmask == UINT64_MAX) {
				emit_mov(fc->m, dst, r_x);
				return;
			}
			emit_const64(fc->m, REG_SCR0, pmask);
			emit_word(fc->m, enc_dab(OP_AND, W64, dst, r_x, REG_SCR0));
			return;
		}
	}
	{
		int r_sz = temp_reg(depth, form);
		int r_pos = temp_reg(depth + 1, form);
		int r_x = temp_reg(depth + 2, form);
		int lbl_zero = new_label(fc);
		int lbl_full = new_label(fc);
		int lbl_havemask = new_label(fc);
		int lbl_done = new_label(fc);

		emit_unpack_bytespec(fc, bspec, r_sz, r_pos, depth, form);
		compile_expr(fc, x_expr, r_x, depth + 2);

		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR1, r_pos, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_zero);
		emit_branch(fc, OP_BZ, r_sz, lbl_zero);

		emit_const64(fc->m, REG_SCR0, 64);
		emit_word(fc->m, enc_dab(OP_LTU, W64, REG_SCR2, r_sz, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR2, lbl_full);

		emit_const64(fc->m, REG_SCR0, 1);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR1, REG_SCR0, r_sz));
		emit_word(fc->m, enc_dab(OP_SUB, W64, REG_SCR1, REG_SCR1, REG_SCR0));
		emit_branch(fc, OP_BR, 0, lbl_havemask);

		bind_label(fc, lbl_full);
		emit_const64(fc->m, REG_SCR1, UINT64_MAX);

		bind_label(fc, lbl_havemask);
		emit_word(fc->m, enc_dab(OP_SHL, W64, REG_SCR2, REG_SCR1, r_pos));
		emit_word(fc->m, enc_dab(OP_AND, W64, dst, r_x, REG_SCR2));
		emit_branch(fc, OP_BR, 0, lbl_done);

		bind_label(fc, lbl_zero);
		emit_const64(fc->m, dst, 0);

		bind_label(fc, lbl_done);
	}
}

static int query_int_info(cbc_fn_ctx *fc, L expr, int depth, int *out_bits)
{
	if (out_bits)
		*out_bits = 64;
	if (depth > 16)
		return -1;
	if (INTP(expr)) {
		iv v = INT_IV(expr);
		if (iv_negp(v)) {
			if (out_bits)
				*out_bits = 64;
			return 1;
		}
		if (out_bits)
			*out_bits = (iv_length(v) <= 63) ? 63 : 64;
		return 0;
	}
	if (SYMBOLP(expr)) {
		cbc_local *loc = find_local(fc, expr);
		if (loc) {
			if (out_bits)
				*out_bits = loc->int_bits;
			return loc->int_signed;
		}
		if (expr != NIL && expr != T &&
		    (SYM_FLAGS(expr) & SF_CONST) && (SYM_FLAGS(expr) & SF_BOUND) &&
		    INTP(SYM_VALUE(expr))) {
			iv v = INT_IV(SYM_VALUE(expr));
			if (iv_negp(v)) {
				if (out_bits)
					*out_bits = 64;
				return 1;
			}
			if (out_bits)
				*out_bits = (iv_length(v) <= 63) ? 63 : 64;
			return 0;
		}
		{
			L gtype = cbc_sym_getprop(expr, "%TYPE");
			int bits = 0, sgn = 0;
			if (gtype != NIL && parse_int_type_spec(gtype, &bits, &sgn)) {
				if (out_bits)
					*out_bits = bits;
				return sgn;
			}
		}
		return -1;
	}
	if (!CONSP(expr) || !SYMBOLP(CAR(expr)))
		return -1;
	{
		L op = CAR(expr), a = CDR(expr);
		int n = list_length(a);
		if (op == S_QUOTE && n == 1)
			return query_int_info(fc, CAR(a), depth + 1, out_bits);
		if (sym_is_cl(op, "THE") && n == 2) {
			int bits = 0, sgn = 0;
			if (parse_int_type_spec(CAR(a), &bits, &sgn)) {
				if (out_bits)
					*out_bits = bits;
				return sgn;
			}
			return query_int_info(fc, CAR(CDR(a)), depth + 1, out_bits);
		}
		if (sym_is_cl(op, "PROGN") && n >= 1) {
			L p, last = NIL;
			for (p = a; CONSP(p); p = CDR(p))
				last = CAR(p);
			return query_int_info(fc, last, depth + 1, out_bits);
		}
		if (sym_is_cl(op, "PROG1") && n >= 1)
			return query_int_info(fc, CAR(a), depth + 1, out_bits);
		if (sym_is_cl(op, "PROG2") && n >= 2)
			return query_int_info(fc, CAR(CDR(a)), depth + 1, out_bits);
		if ((sym_is_cl(op, "LDB") || sym_is_cl(op, "MASK-FIELD")) && n == 2) {
			int bits = 64;
			L bs = CAR(a);
			int64_t bsv = 0;
			if (CONSP(bs) && SYMBOLP(CAR(bs)) && sym_is_cl(CAR(bs), "BYTE") &&
			    list_length(CDR(bs)) == 2) {
				int64_t sz = 0;
				if (parse_const_int(CAR(CDR(bs)), &sz) && sz >= 0 && sz < 64)
					bits = (int)(sz > 0 ? sz : 1);
			} else if (parse_const_int(bs, &bsv)) {
				uint32_t sz = (uint32_t)((uint64_t)bsv & 0xFFFFFFFFULL);
				if (sz < 64)
					bits = (int)(sz > 0 ? sz : 1);
			}
			if (out_bits)
				*out_bits = bits;
			return 0;
		}
		if (sym_is_cl(op, "BYTE-SIZE") || sym_is_cl(op, "BYTE-POSITION") ||
		    sym_is_cl(op, "INTEGER-LENGTH") || sym_is_cl(op, "LOGCOUNT") ||
		    sym_is_cl(op, "CHAR-CODE") || sym_is_cl(op, "LENGTH") ||
		    sym_is_cl(op, "ARRAY-TOTAL-SIZE") || sym_is_cl(op, "ARRAY-DIMENSION")) {
			if (out_bits)
				*out_bits = 63;
			return 0;
		}
		if (sym_is_cl(op, "F32-BITS") && n == 1) {
			if (out_bits)
				*out_bits = 32;
			return 0;
		}
		if ((sym_is_cl(op, "F64-BITS") || sym_is_cl(op, "%FLOAT-BITS")) && n == 1) {
			if (out_bits)
				*out_bits = 64;
			return 0;
		}
		if (sym_is_cl(op, "ABS") && n == 1) {
			int bx = 64;
			int sx = query_int_info(fc, CAR(a), depth + 1, &bx);
			if (sx == 0 && out_bits)
				*out_bits = bx;
			return 0;
		}
		if (sym_is_cl(op, "ASH") && n == 2) {
			int bx = 64;
			int sx = query_int_info(fc, CAR(a), depth + 1, &bx);
			if (sx == 0) {
				int64_t k = 0;
				if (out_bits) {
					if (parse_const_int(CAR(CDR(a)), &k) && k > -64 && k < 64)
						*out_bits = bx + k < 1 ? 1 : bx + k > 64 ? 64 : (int)(bx + k);
					else
						*out_bits = 64;
				}
				return 0;
			}
			return sx;
		}
		if (sym_is_cl(op, "LOGAND") && n >= 1) {
			L p;
			int any_u = 0, min_b = 64;
			for (p = a; CONSP(p); p = CDR(p)) {
				int bi = 64;
				int si = query_int_info(fc, CAR(p), depth + 1, &bi);
				if (si == 0) {
					any_u = 1;
					if (bi < min_b)
						min_b = bi;
				}
			}
			if (any_u) {
				if (out_bits)
					*out_bits = min_b;
				return 0;
			}
		}
		if ((sym_is_cl(op, "LOGIOR") || sym_is_cl(op, "LOGXOR") ||
		     sym_is_cl(op, "MIN") || sym_is_cl(op, "MAX")) && n >= 1) {
			L p;
			int all_u = 1, max_b = 1;
			for (p = a; CONSP(p); p = CDR(p)) {
				int bi = 64;
				int si = query_int_info(fc, CAR(p), depth + 1, &bi);
				if (si != 0) {
					all_u = 0;
					break;
				}
				if (bi > max_b)
					max_b = bi;
			}
			if (all_u) {
				if (out_bits)
					*out_bits = max_b;
				return 0;
			}
		}
		if ((sym_is_cl(op, "FLOOR") || sym_is_cl(op, "TRUNCATE") ||
		     sym_is_cl(op, "MOD") || sym_is_cl(op, "REM") || sym_is_cl(op, "/")) && n == 2) {
			int ba = 64, bb = 64;
			int sa = query_int_info(fc, CAR(a), depth + 1, &ba);
			int sb = query_int_info(fc, CAR(CDR(a)), depth + 1, &bb);
			if (sa == 0 && sb == 0) {
				if (out_bits)
					*out_bits = (sym_is_cl(op, "MOD") || sym_is_cl(op, "REM"))
						    ? (ba < bb ? ba : bb) : ba;
				return 0;
			}
		}
		if (sym_is_cl(op, "IF") && n == 3) {
			int bt = 64, be = 64;
			int st = query_int_info(fc, nth(1, a), depth + 1, &bt);
			int se = query_int_info(fc, nth(2, a), depth + 1, &be);
			if (st == 0 && se == 0) {
				if (out_bits)
					*out_bits = (bt > be) ? bt : be;
				return 0;
			}
			if (st == 1 && se == 1)
				return 1;
		}
		if ((sym_is_cl(op, "AREF") || sym_is_cl(op, "SVREF") || sym_is_cl(op, "ROW-MAJOR-AREF")) &&
		    n >= 2) {
			int eb = 8, es = 1, evk = VK_INT;
			if (query_array_info(fc, CAR(a), &eb, &es, NULL, NULL, &evk) && evk == VK_INT) {
				if (out_bits)
					*out_bits = eb * 8;
				return es ? 1 : 0;
			}
			return -1;
		}
		{
			L tsym = NIL;
			int slot_idx = -1, is_set = 0;
			if (n == 1 && fn_is_struct_accessor(op, &tsym, &slot_idx, &is_set) &&
			    !is_set && slot_idx >= 0) {
				cbc_struct_def *sd = get_or_build_struct(fc->m, tsym, expr);
				if (slot_idx < sd->nfields && !sd->fields[slot_idx].is_array) {
					if (out_bits)
						*out_bits = sd->fields[slot_idx].int_bits;
					return sd->fields[slot_idx].int_signed;
				}
			}
		}
		{
			L ftype = cbc_sym_getprop(op, "%FTYPE");
			if (CONSP(ftype) && sym_is_cl(CAR(ftype), "FUNCTION") &&
			    CONSP(CDR(ftype)) && CONSP(CDR(CDR(ftype)))) {
				int bits = 0, sgn = 0;
				if (parse_int_type_spec(CAR(CDR(CDR(ftype))), &bits, &sgn)) {
					if (out_bits)
						*out_bits = bits;
					return sgn;
				}
			}
		}
	}
	return -1;
}

static int query_int_signedness(cbc_fn_ctx *fc, L expr, int depth)
{
	return query_int_info(fc, expr, depth, NULL);
}

/*
 * Signedness resolution rule for sign-sensitive 64-bit binary integer ops
 * (<, <=, >, >=, min, max, floor, truncate, mod, rem, /):
 *
 *  1. Both operands known unsigned (sgn == 0): emit unsigned 64-bit ops
 *     (OP_LTU, OP_LEU, OP_DIVU, OP_REMU).
 *  2. Neither operand can have bit 63 set as an unsigned value (i.e., neither
 *     is unsigned with width >= 64; unsigned widths < 64 and literals in
 *     [0, 2^63-1] fit in signed 64-bit): emit signed 64-bit ops (OP_LTS,
 *     OP_LES, OP_DIVS, OP_REMS). Undeclared (unknown-signedness) variables
 *     default to signed 64-bit here when not mixed with unsigned 64-bit.
 *  3. Mixed 64-bit signed/unsigned (one operand is unsigned 64-bit — e.g.,
 *     (unsigned-byte 64), (ldb (byte 64 0) ...), or literal >= 2^63 — and the
 *     other is signed or unknown-signedness): refuse cleanly with ctil_error
 *     rather than silently misinterpreting bit 63.
 */
static int resolve_binary_int_unsigned(cbc_fn_ctx *fc, L a_expr, L b_expr,
				       const char *op_name, L form)
{
	int ba = 64, bb = 64;
	int sa = query_int_info(fc, a_expr, 0, &ba);
	int sb = query_int_info(fc, b_expr, 0, &bb);
	int a_u64 = (sa == 0 && ba >= 64);
	int b_u64 = (sb == 0 && bb >= 64);
	if (sa == 0 && sb == 0)
		return 1;
	if (a_u64 || b_u64) {
		ctil_error(form,
			   "cbc: %s mixes an unsigned 64-bit operand with a %s operand; "
			   "declare both operands' types explicitly or convert to a common sign",
			   op_name, (sa == 1 || sb == 1) ? "signed" : "unknown-signedness");
	}
	return 0;
}

/*
 * For = and /=, refuse mixing an unsigned 64-bit operand with an explicitly
 * signed operand (where -1 and 2^64-1 share the same 64-bit bit pattern).
 */
static void check_eq_mixed_sign(cbc_fn_ctx *fc, L a_expr, L b_expr,
				const char *op_name, L form)
{
	int ba = 64, bb = 64;
	int sa = query_int_info(fc, a_expr, 0, &ba);
	int sb = query_int_info(fc, b_expr, 0, &bb);
	if ((sa == 0 && ba >= 64 && sb == 1) || (sb == 0 && bb >= 64 && sa == 1)) {
		ctil_error(form,
			   "cbc: %s mixes an unsigned 64-bit operand with a signed operand; "
			   "convert to a common sign",
			   op_name);
	}
}

static void emit_integer_length(cbc_fn_ctx *fc, L x_expr, int dst, int depth, L form)
{
	iv iv0;
	int sgn;
	int r_v;
	int lbl_done;
	static const uint64_t shifts[6] = { 32, 16, 8, 4, 2, 1 };
	int i;

	if (try_const_iv(x_expr, &iv0, 0)) {
		emit_const64(fc->m, dst, (uint64_t)iv_length(iv0));
		return;
	}
	sgn = query_int_signedness(fc, x_expr, 0);
	if (sgn < 0)
		ctil_error(form, "cbc: INTEGER-LENGTH requires operand with known signedness (literal, (the ...), or declared signed/unsigned type)");

	r_v = temp_reg(depth, form);
	lbl_done = new_label(fc);
	compile_expr(fc, x_expr, r_v, depth);
	if (sgn == 1) {
		int lbl_nonneg = new_label(fc);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, r_v, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_nonneg);
		emit_const64(fc->m, REG_SCR0, UINT64_MAX);
		emit_word(fc->m, enc_dab(OP_XOR, W64, r_v, r_v, REG_SCR0));
		bind_label(fc, lbl_nonneg);
	}

	emit_const64(fc->m, REG_SCR2, 0);
	emit_branch(fc, OP_BZ, r_v, lbl_done);

	for (i = 0; i < 6; i++) {
		int lbl_skip = new_label(fc);
		emit_const64(fc->m, REG_SCR0, shifts[i]);
		emit_word(fc->m, enc_dab(OP_SHRU, W64, REG_SCR1, r_v, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_skip);
		emit_mov(fc->m, r_v, REG_SCR1);
		emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR2, REG_SCR2, REG_SCR0));
		bind_label(fc, lbl_skip);
	}
	emit_const64(fc->m, REG_SCR0, 1);
	emit_word(fc->m, enc_dab(OP_ADD, W64, REG_SCR2, REG_SCR2, REG_SCR0));

	bind_label(fc, lbl_done);
	emit_mov(fc->m, dst, REG_SCR2);
}

static void emit_logcount(cbc_fn_ctx *fc, L x_expr, int dst, int depth, L form)
{
	iv iv0;
	int sgn;
	int r_v;

	if (try_const_iv(x_expr, &iv0, 0)) {
		emit_const64(fc->m, dst, (uint64_t)iv_logcount(iv0));
		return;
	}
	sgn = query_int_signedness(fc, x_expr, 0);
	if (sgn < 0)
		ctil_error(form, "cbc: LOGCOUNT requires operand with known signedness (literal, (the ...), or declared signed/unsigned type)");

	r_v = temp_reg(depth, form);
	compile_expr(fc, x_expr, r_v, depth);
	if (sgn == 1) {
		int lbl_nonneg = new_label(fc);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, r_v, REG_SCR0));
		emit_branch(fc, OP_BZ, REG_SCR1, lbl_nonneg);
		emit_const64(fc->m, REG_SCR0, UINT64_MAX);
		emit_word(fc->m, enc_dab(OP_XOR, W64, r_v, r_v, REG_SCR0));
		bind_label(fc, lbl_nonneg);
	}

	/* SWAR 64-bit popcount */
	emit_const64(fc->m, REG_SCR0, 1);
	emit_word(fc->m, enc_dab(OP_SHRU, W64, REG_SCR1, r_v, REG_SCR0));
	emit_const64(fc->m, REG_SCR2, 0x5555555555555555ULL);
	emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR1, REG_SCR1, REG_SCR2));
	emit_word(fc->m, enc_dab(OP_SUB, W64, r_v, r_v, REG_SCR1));

	emit_const64(fc->m, REG_SCR2, 0x3333333333333333ULL);
	emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR0, r_v, REG_SCR2));
	emit_const64(fc->m, REG_SCR1, 2);
	emit_word(fc->m, enc_dab(OP_SHRU, W64, r_v, r_v, REG_SCR1));
	emit_word(fc->m, enc_dab(OP_AND, W64, r_v, r_v, REG_SCR2));
	emit_word(fc->m, enc_dab(OP_ADD, W64, r_v, r_v, REG_SCR0));

	emit_const64(fc->m, REG_SCR0, 4);
	emit_word(fc->m, enc_dab(OP_SHRU, W64, REG_SCR1, r_v, REG_SCR0));
	emit_word(fc->m, enc_dab(OP_ADD, W64, r_v, r_v, REG_SCR1));
	emit_const64(fc->m, REG_SCR2, 0x0F0F0F0F0F0F0F0FULL);
	emit_word(fc->m, enc_dab(OP_AND, W64, r_v, r_v, REG_SCR2));

	emit_const64(fc->m, REG_SCR0, 0x0101010101010101ULL);
	emit_word(fc->m, enc_dab(OP_MUL, W64, r_v, r_v, REG_SCR0));
	emit_const64(fc->m, REG_SCR1, 56);
	emit_word(fc->m, enc_dab(OP_SHRU, W64, dst, r_v, REG_SCR1));
}

static void emit_floor_or_mod(cbc_fn_ctx *fc, L a_expr, L b_expr, int is_mod, int dst, int depth, L form)
{
	int r_a = temp_reg(depth, form);
	int r_b = temp_reg(depth + 1, form);
	int is_u = resolve_binary_int_unsigned(fc, a_expr, b_expr, is_mod ? "MOD" : "FLOOR", form);

	compile_expr(fc, a_expr, r_a, depth);
	compile_expr(fc, b_expr, r_b, depth + 1);

	if (is_u) {
		/* For non-negative unsigned operands, floor == divu and mod == remu */
		emit_word(fc->m, enc_dab(is_mod ? OP_REMU : OP_DIVU, W64, dst, r_a, r_b));
		return;
	}

	{
		int lbl_done = new_label(fc);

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
}

static int parse_ieee_fmt_w(L fmt_sym, int *out_vk)
{
	if (kw_is_name(fmt_sym, "F32") || kw_is_name(fmt_sym, "SINGLE-FLOAT")) {
		if (out_vk) *out_vk = VK_F32;
		return W32;
	}
	if (kw_is_name(fmt_sym, "F64") || kw_is_name(fmt_sym, "DOUBLE-FLOAT")) {
		if (out_vk) *out_vk = VK_F64;
		return W64;
	}
	return -1;
}

static int select_cmp_int_op(cbc_fn_ctx *fc, int int_op, L ea, L eb, L form)
{
	const char *op_name = (CONSP(form) && SYMBOLP(CAR(form))) ? SYM_NAME(CAR(form)) : "comparison";
	if (int_op == OP_EQ || int_op == OP_NE) {
		check_eq_mixed_sign(fc, ea, eb, op_name, form);
		return int_op;
	}
	if (resolve_binary_int_unsigned(fc, ea, eb, op_name, form)) {
		if (int_op == OP_LTS)
			return OP_LTU;
		if (int_op == OP_LES)
			return OP_LEU;
	}
	return int_op;
}

static void emit_cmp_chain(cbc_fn_ctx *fc, int int_op, int flt_op, int swap, L args, int dst, int depth, L form)
{
	int n = list_length(args);
	L p;
	if (n < 2)
		ctil_error(form, "cbc: comparison requires at least 2 arguments");
	if (n == 2) {
		int r_a = temp_reg(depth, form);
		int r_b = temp_reg(depth + 1, form);
		L ea = CAR(args);
		L eb = CAR(CDR(args));
		int ka = compile_expr(fc, ea, r_a, depth);
		int kb = compile_expr(fc, eb, r_b, depth + 1);
		if (ka != VK_INT || kb != VK_INT) {
			int kf = (ka == VK_F64 || kb == VK_F64) ? VK_F64 : VK_F32;
			int w = (kf == VK_F64) ? W64 : W32;
			emit_coerce_val_expr(fc, ea, r_a, ka, kf);
			emit_coerce_val_expr(fc, eb, r_b, kb, kf);
			if (swap)
				emit_word(fc->m, enc_dab(flt_op, w, dst, r_b, r_a));
			else
				emit_word(fc->m, enc_dab(flt_op, w, dst, r_a, r_b));
		} else {
			int opc = select_cmp_int_op(fc, int_op, ea, eb, form);
			if (swap)
				emit_word(fc->m, enc_dab(opc, W64, dst, r_b, r_a));
			else
				emit_word(fc->m, enc_dab(opc, W64, dst, r_a, r_b));
		}
		return;
	}
	/* Multi-argument comparison: evaluate all args once, then pairwise check */
	{
		int i = 0;
		int *ks = xrealloc(NULL, (size_t)n * sizeof(int));
		L *es = xrealloc(NULL, (size_t)n * sizeof(L));
		int lbl_false = new_label(fc);
		int lbl_done = new_label(fc);
		for (p = args; CONSP(p); p = CDR(p), i++) {
			es[i] = CAR(p);
			ks[i] = compile_expr(fc, es[i], temp_reg(depth + i, form), depth + i);
		}
		for (i = 0; i < n - 1; i++) {
			int ra = temp_reg(depth + i, form);
			int rb = temp_reg(depth + i + 1, form);
			if (ks[i] != VK_INT || ks[i + 1] != VK_INT) {
				int kf = (ks[i] == VK_F64 || ks[i + 1] == VK_F64) ? VK_F64 : VK_F32;
				int w = (kf == VK_F64) ? W64 : W32;
				emit_mov(fc->m, REG_SCR2, ra);
				emit_mov(fc->m, REG_SCR3, rb);
				emit_coerce_val_expr(fc, es[i], REG_SCR2, ks[i], kf);
				emit_coerce_val_expr(fc, es[i + 1], REG_SCR3, ks[i + 1], kf);
				if (swap)
					emit_word(fc->m, enc_dab(flt_op, w, REG_SCR0, REG_SCR3, REG_SCR2));
				else
					emit_word(fc->m, enc_dab(flt_op, w, REG_SCR0, REG_SCR2, REG_SCR3));
			} else {
				int opc = select_cmp_int_op(fc, int_op, es[i], es[i + 1], form);
				if (swap)
					emit_word(fc->m, enc_dab(opc, W64, REG_SCR0, rb, ra));
				else
					emit_word(fc->m, enc_dab(opc, W64, REG_SCR0, ra, rb));
			}
			emit_branch(fc, OP_BZ, REG_SCR0, lbl_false);
		}
		free(es);
		free(ks);
		emit_const64(fc->m, dst, 1);
		emit_branch(fc, OP_BR, 0, lbl_done);
		bind_label(fc, lbl_false);
		emit_const64(fc->m, dst, 0);
		bind_label(fc, lbl_done);
	}
}

static int emit_case_form(cbc_fn_ctx *fc, L args, int is_ecase, int dst, int depth, L form)
{
	int r_key = temp_reg(depth, form);
	int lbl_end = new_label(fc);
	int has_default = 0;
	int res_vk = VK_INT;
	L cl;

	if (!CONSP(args))
		ctil_error(form, "cbc: malformed CASE/ECASE form");

	compile_expr(fc, CAR(args), r_key, depth);

	for (cl = CDR(args); CONSP(cl); cl = CDR(cl)) {
		L clause = CAR(cl);
		L keys, cbody;
		if (!CONSP(clause))
			ctil_error(form, "cbc: malformed CASE/ECASE clause");
		keys = CAR(clause);
		cbody = CDR(clause);
		if (keys == T || sym_is_cl(keys, "OTHERWISE")) {
			int ck = compile_progn(fc, cbody, dst, depth + 1);
			if (ck > res_vk)
				res_vk = ck;
			emit_branch(fc, OP_BR, 0, lbl_end);
			has_default = 1;
			break;
		} else {
			int lbl_body = new_label(fc);
			int lbl_next = new_label(fc);
			L klist = CONSP(keys) ? keys : list1(keys);
			L kp;
			int ck;
			for (kp = klist; CONSP(kp); kp = CDR(kp)) {
				L kv = CAR(kp);
				int64_t ival = 0;
				if (kv == NIL)
					ival = 0;
				else if (kv == T)
					ival = 1;
				else if (!parse_const_int(kv, &ival))
					ctil_error(form, "cbc: CASE/ECASE key must be a constant integer");
				emit_const64(fc->m, REG_SCR0, (uint64_t)ival);
				emit_word(fc->m, enc_dab(OP_EQ, W64, REG_SCR1, r_key, REG_SCR0));
				emit_branch(fc, OP_BNZ, REG_SCR1, lbl_body);
			}
			emit_branch(fc, OP_BR, 0, lbl_next);
			bind_label(fc, lbl_body);
			ck = compile_progn(fc, cbody, dst, depth + 1);
			if (ck > res_vk)
				res_vk = ck;
			emit_branch(fc, OP_BR, 0, lbl_end);
			bind_label(fc, lbl_next);
		}
	}

	if (!has_default) {
		if (is_ecase)
			emit_word(fc->m, enc_none(0xFF)); /* trap as :illegal on unmatched ECASE */
		else
			emit_const64(fc->m, dst, 0);
	}
	bind_label(fc, lbl_end);
	return res_vk;
}

static void emit_call_common(cbc_fn_ctx *fc, int is_host, int target_idx, int min_args,
			     int max_args, int pass_argc, L args, int dst, int depth, L form)
{
	int nargs = list_length(args);
	int i;
	L p;

	if (nargs < min_args || nargs > max_args) {
		if (min_args == max_args)
			ctil_error(form, "cbc: wrong number of arguments (%d, expected %d)", nargs, min_args);
		else
			ctil_error(form, "cbc: wrong number of arguments (%d, expected %d..%d)",
				   nargs, min_args, max_args);
	}

	/* 1. Evaluate all arguments into temp regs above current depth */
	for (i = 0, p = args; i < nargs; i++, p = CDR(p))
		compile_expr(fc, CAR(p), temp_reg(depth + i, form), depth + i);

	/* 2. Save live caller temporaries r16..r(16+depth-1) into frame spill area */
	for (i = 0; i < depth; i++)
		emit_frame_st(fc->m, REG_TEMP_BASE + i, SPILL_BASE + i * 8);

	/* 3. Move argument values into r0..r(nargs-1) */
	for (i = 0; i < nargs; i++)
		emit_mov(fc->m, i, temp_reg(depth + i, form));

	/* 3b. Pass actual argument count in REG_ARGC for &optional callees */
	if (pass_argc)
		emit_const64(fc->m, REG_ARGC, (uint64_t)nargs);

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

static void emit_call_indirect(cbc_fn_ctx *fc, L target_expr, L args, int dst, int depth, L form)
{
	int nargs = list_length(args);
	int r_fn = temp_reg(depth, form);
	int i;
	L p;

	if (nargs < 0 || nargs > MAX_CALL_ARGS)
		ctil_error(form, "cbc: indirect funcall supports 0..%d arguments", MAX_CALL_ARGS);

	/* 1. Evaluate callee address into r_fn (depth) */
	compile_expr(fc, target_expr, r_fn, depth);

	/* 2. Evaluate all arguments into temp regs above r_fn */
	for (i = 0, p = args; i < nargs; i++, p = CDR(p))
		compile_expr(fc, CAR(p), temp_reg(depth + 1 + i, form), depth + 1 + i);

	/* 3. Save live caller temporaries r16..r(16+depth-1) into frame spill area */
	for (i = 0; i < depth; i++)
		emit_frame_st(fc->m, REG_TEMP_BASE + i, SPILL_BASE + i * 8);

	/* 4. Move target address to REG_SCR0, args to r0..r(nargs-1), and argc to REG_ARGC */
	emit_mov(fc->m, REG_SCR0, r_fn);
	for (i = 0; i < nargs; i++)
		emit_mov(fc->m, i, temp_reg(depth + 1 + i, form));
	emit_const64(fc->m, REG_ARGC, (uint64_t)nargs);

	/* 5. Emit indirect call via OP_CALLR */
	emit_word(fc->m, enc_a(OP_CALLR, REG_SCR0));

	/* 6. Restore live caller temporaries */
	for (i = 0; i < depth; i++)
		emit_frame_ld(fc->m, REG_TEMP_BASE + i, SPILL_BASE + i * 8);

	/* 7. Move result from r0 into dst */
	emit_mov(fc->m, dst, 0);
}

static uint64_t data_add_const_array(cbc_mod *m, L val, L form, const char *ctx_name)
{
	size_t n = arr_n(val);
	size_t k;
	int ebytes = 8;
	int evk = VK_INT;
	uint64_t off;
	if (KIND(val) == K_PVEC) {
		int pt = PVEC_TYPE(val);
		if (pt == PV_SINGLE) {
			ebytes = 4;
			evk = VK_F32;
		} else if (pt == PV_DOUBLE) {
			ebytes = 8;
			evk = VK_F64;
		} else {
			ebytes = (int)pv_size(pt);
		}
	}
	off = data_alloc(m, n * (size_t)ebytes, (size_t)ebytes > 8 ? 8 : (size_t)ebytes);
	for (k = 0; k < n; k++) {
		uint64_t ev = encode_const_datum(arr_ref(val, k), evk, form, ctx_name);
		data_put_le(m, off + k * (uint64_t)ebytes, ev, ebytes);
	}
	return off;
}

static L query_struct_type(cbc_fn_ctx *fc, L expr)
{
	while (CONSP(expr) && SYMBOLP(CAR(expr)) && sym_is_cl(CAR(expr), "THE") &&
	       list_length(CDR(expr)) == 2)
		expr = nth(2, expr);
	if (SYMBOLP(expr)) {
		cbc_local *loc = find_local(fc, expr);
		if (loc)
			return loc->struct_type;
		if ((SYM_FLAGS(expr) & SF_BOUND) && KIND(SYM_VALUE(expr)) == K_STRUCT)
			return STRUCT_TYPE(SYM_VALUE(expr));
	}
	if (CONSP(expr) && SYMBOLP(CAR(expr))) {
		L tsym = NIL;
		int slot_idx = -1, is_set = 0;
		if (fn_is_struct_ctor(CAR(expr), &tsym, NULL))
			return tsym;
		if (sym_is_cl(CAR(expr), "%STRUCT-REF") && list_length(CDR(expr)) == 3) {
			L qt = nth(2, expr), idxf = nth(3, expr);
			if (CONSP(qt) && CAR(qt) == S_QUOTE && CONSP(CDR(qt)))
				qt = CAR(CDR(qt));
			if (SYMBOLP(qt) && INTP(idxf)) {
				tsym = qt;
				slot_idx = (int)iv_lo(INT_IV(idxf));
			}
		} else if (list_length(CDR(expr)) == 1 &&
			   fn_is_struct_accessor(CAR(expr), &tsym, &slot_idx, &is_set) && !is_set) {
			/* matched */
		}
		if (tsym != NIL && slot_idx >= 0) {
			cbc_struct_def *sd = get_or_build_struct(fc->m, tsym, expr);
			if (slot_idx < sd->nfields && sd->fields[slot_idx].struct_type != NIL)
				return sd->fields[slot_idx].struct_type;
		}
	}
	return NIL;
}

static int compile_expr(cbc_fn_ctx *fc, L form, int dst, int depth)
{
	/* Self-evaluating atoms */
	if (form == NIL) {
		emit_const64(fc->m, dst, 0);
		return VK_INT;
	}
	if (form == T) {
		emit_const64(fc->m, dst, 1);
		return VK_INT;
	}
	if (INTP(form)) {
		emit_const64(fc->m, dst, iv_lo(INT_IV(form)));
		return VK_INT;
	}
	if (KIND(form) == K_CHR) {
		emit_const64(fc->m, dst, (uint64_t)(unsigned int)CHR_CODE(form));
		return VK_INT;
	}
	if (KIND(form) == K_FLT) {
		if (FLT_DBL(form)) {
			emit_const64(fc->m, dst, f64_to_bits(FLT_V(form)));
			return VK_F64;
		}
		emit_const64(fc->m, dst, (uint64_t)f32_to_bits((float)FLT_V(form)));
		return VK_F32;
	}
	if (STRP(form)) {
		uint64_t off = data_add_str(fc->m, STR_P(form), STR_N(form));
		emit_data_addr(fc->m, dst, off);
		return VK_INT;
	}
	if (arrp(form)) {
		uint64_t off = data_add_const_array(fc->m, form, form, "vector-literal");
		emit_data_addr(fc->m, dst, off);
		return VK_INT;
	}
	if (SYMBOLP(form)) {
		cbc_local *loc = find_local(fc, form);
		if (loc) {
			emit_frame_ld(fc->m, dst, loc->frame_off);
			return loc->val_kind;
		}
		if ((SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND)) {
			L v = SYM_VALUE(form);
			if (INTP(v)) {
				emit_const64(fc->m, dst, iv_lo(INT_IV(v)));
				return VK_INT;
			}
			if (KIND(v) == K_CHR) {
				emit_const64(fc->m, dst, (uint64_t)(unsigned int)CHR_CODE(v));
				return VK_INT;
			}
			if (KIND(v) == K_FLT) {
				if (FLT_DBL(v)) {
					emit_const64(fc->m, dst, f64_to_bits(FLT_V(v)));
					return VK_F64;
				}
				emit_const64(fc->m, dst, (uint64_t)f32_to_bits((float)FLT_V(v)));
				return VK_F32;
			}
			if (v == NIL) {
				emit_const64(fc->m, dst, 0);
				return VK_INT;
			}
			if (v == T) {
				emit_const64(fc->m, dst, 1);
				return VK_INT;
			}
			if (CONSP(v) && INTP(CAR(v)) && INTP(CDR(v))) {
				uint64_t sz = iv_lo(INT_IV(CAR(v))) & 0xFFFFFFFFULL;
				uint64_t pos = iv_lo(INT_IV(CDR(v))) & 0xFFFFFFFFULL;
				emit_const64(fc->m, dst, (pos << 32) | sz);
				return VK_INT;
			}
		}
		{
			int gi = find_or_add_global(fc->m, form, form);
			cbc_global *g = &fc->m->globs[gi];
			if (g->is_array || g->is_struct) {
				if (g->is_tls)
					emit_tls_addr(fc->m, dst, g->data_off);
				else
					emit_data_addr(fc->m, dst, g->data_off);
				return VK_INT;
			}
			if (g->is_tls) {
				emit_base_ld(fc->m, W64, dst, REG_TP, g->data_off);
			} else {
				emit_data_addr(fc->m, REG_SCR0, g->data_off);
				emit_word(fc->m, enc_dai(OP_LD, W64, dst, REG_SCR0, 0));
			}
			return g->val_kind;
		}
	}
	if (!CONSP(form))
		ctil_error(form, "cbc: unsupported literal form");

	/* Intercept (setf (aref/svref/struct-acc ...) ...) before macroexpansion */
	if (SYMBOLP(CAR(form)) && sym_is_cl(CAR(form), "SETF")) {
		L rest = CDR(form);
		if (CONSP(rest) && CONSP(CDR(rest)) && CDR(CDR(rest)) == NIL) {
			L place = CAR(rest);
			L val = CAR(CDR(rest));
			if (CONSP(place) && SYMBOLP(CAR(place))) {
				L tsym = NIL;
				int slot_idx = -1, is_set = 0;
				if ((sym_is_cl(CAR(place), "AREF") || sym_is_cl(CAR(place), "SVREF")) &&
				    list_length(CDR(place)) == 2)
					return emit_array_store(fc, nth(1, place), nth(2, place), val, dst, depth, form, 0);
				if ((sym_is_cl(CAR(place), "CHAR") || sym_is_cl(CAR(place), "SCHAR")) &&
				    list_length(CDR(place)) == 2)
					return emit_array_store(fc, nth(1, place), nth(2, place), val, dst, depth, form, 1);
				if (list_length(CDR(place)) == 1 &&
				    fn_is_struct_accessor(CAR(place), &tsym, &slot_idx, &is_set) && !is_set)
					return emit_struct_set(fc, nth(1, place), tsym, slot_idx, val, dst, depth, form);
			}
		}
	}

	/* Intercept CASE / ECASE before macroexpansion */
	if (SYMBOLP(CAR(form)) && (sym_is_cl(CAR(form), "CASE") || sym_is_cl(CAR(form), "ECASE")))
		return emit_case_form(fc, CDR(form), sym_is_cl(CAR(form), "ECASE"), dst, depth, form);

	/* Intercept (wrap n x) directly (in case core:wrap macro isn't loaded) */
	if (SYMBOLP(CAR(form)) && sym_is_cl(CAR(form), "WRAP") && list_length(CDR(form)) == 2) {
		emit_ldb(fc, nth(1, form), mk_int64(0), nth(2, form), dst, depth, form);
		return VK_INT;
	}

	/* Intercept core IEEE-754 float primitives before macroexpansion */
	if (SYMBOLP(CAR(form))) {
		L hop = CAR(form);
		L hargs = CDR(form);
		int hn = list_length(hargs);

		if (sym_is_cl(hop, "F32-BITS") && hn == 1) {
			L ex = CAR(hargs);
			int kx = compile_expr(fc, ex, dst, depth);
			if (kx == VK_F64)
				emit_word(fc->m, enc_da(OP_FCVT, W32, dst, dst));
			else if (kx == VK_INT)
				emit_word(fc->m, enc_da(query_int_signedness(fc, ex, 0) == 0 ? OP_UTOF : OP_ITOF, W32, dst, dst));
			emit_word(fc->m, enc_da(OP_ZEXT, W32, dst, dst));
			return VK_INT;
		}
		if (sym_is_cl(hop, "BITS-F32") && hn == 1) {
			compile_expr(fc, CAR(hargs), dst, depth);
			emit_word(fc->m, enc_da(OP_ZEXT, W32, dst, dst));
			return VK_F32;
		}
		if (sym_is_cl(hop, "F64-BITS") && hn == 1) {
			L ex = CAR(hargs);
			int kx = compile_expr(fc, ex, dst, depth);
			if (kx == VK_F32)
				emit_word(fc->m, enc_da(OP_FCVT, W64, dst, dst));
			else if (kx == VK_INT)
				emit_word(fc->m, enc_da(query_int_signedness(fc, ex, 0) == 0 ? OP_UTOF : OP_ITOF, W64, dst, dst));
			return VK_INT;
		}
		if (sym_is_cl(hop, "BITS-F64") && hn == 1) {
			compile_expr(fc, CAR(hargs), dst, depth);
			return VK_F64;
		}
		if ((sym_is_cl(hop, "FADD") || sym_is_cl(hop, "FSUB") ||
		     sym_is_cl(hop, "FMUL") || sym_is_cl(hop, "FDIV")) &&
		    (hn == 2 || hn == 4)) {
			int fopc = sym_is_cl(hop, "FADD") ? OP_FADD :
				   sym_is_cl(hop, "FSUB") ? OP_FSUB :
				   sym_is_cl(hop, "FMUL") ? OP_FMUL : OP_FDIV;
			int r_a = temp_reg(depth, form);
			int r_b = temp_reg(depth + 1, form);
			if (hn == 4) {
				int vk = VK_F32;
				int w = parse_ieee_fmt_w(CAR(hargs), &vk);
				if (w >= 0) {
					compile_expr(fc, nth(2, hargs), r_a, depth);
					compile_expr(fc, nth(3, hargs), r_b, depth + 1);
					emit_word(fc->m, enc_dab(fopc, w, dst, r_a, r_b));
					return VK_INT;
				}
			} else {
				int ka = compile_expr(fc, nth(0, hargs), r_a, depth);
				int kb = compile_expr(fc, nth(1, hargs), r_b, depth + 1);
				int kf = (ka == VK_F64 || kb == VK_F64) ? VK_F64 : VK_F32;
				int w = (kf == VK_F64) ? W64 : W32;
				emit_coerce_val_expr(fc, nth(0, hargs), r_a, ka, kf);
				emit_coerce_val_expr(fc, nth(1, hargs), r_b, kb, kf);
				emit_word(fc->m, enc_dab(fopc, w, dst, r_a, r_b));
				return kf;
			}
		}
		if (sym_is_cl(hop, "FSQRT") && (hn == 1 || hn == 3)) {
			if (hn == 3) {
				int vk = VK_F32;
				int w = parse_ieee_fmt_w(CAR(hargs), &vk);
				if (w >= 0) {
					compile_expr(fc, nth(2, hargs), dst, depth);
					emit_word(fc->m, enc_da(OP_FSQRT, w, dst, dst));
					return VK_INT;
				}
			} else {
				int kx = compile_expr(fc, CAR(hargs), dst, depth);
				int kf = (kx == VK_F64) ? VK_F64 : VK_F32;
				int w = (kf == VK_F64) ? W64 : W32;
				emit_coerce_val_expr(fc, CAR(hargs), dst, kx, kf);
				emit_word(fc->m, enc_da(OP_FSQRT, w, dst, dst));
				return kf;
			}
		}
		if ((sym_is_cl(hop, "FEQ") || sym_is_cl(hop, "FNE") ||
		     sym_is_cl(hop, "FLT") || sym_is_cl(hop, "FLE")) &&
		    (hn == 2 || hn == 3)) {
			int fopc = sym_is_cl(hop, "FEQ") ? OP_FEQ :
				   sym_is_cl(hop, "FNE") ? OP_FNE :
				   sym_is_cl(hop, "FLT") ? OP_FLT : OP_FLE;
			int r_a = temp_reg(depth, form);
			int r_b = temp_reg(depth + 1, form);
			if (hn == 3) {
				int vk = VK_F32;
				int w = parse_ieee_fmt_w(CAR(hargs), &vk);
				if (w >= 0) {
					compile_expr(fc, nth(1, hargs), r_a, depth);
					compile_expr(fc, nth(2, hargs), r_b, depth + 1);
					emit_word(fc->m, enc_dab(fopc, w, dst, r_a, r_b));
					return VK_INT;
				}
			} else {
				int ka = compile_expr(fc, nth(0, hargs), r_a, depth);
				int kb = compile_expr(fc, nth(1, hargs), r_b, depth + 1);
				int kf = (ka == VK_F64 || kb == VK_F64) ? VK_F64 : VK_F32;
				int w = (kf == VK_F64) ? W64 : W32;
				emit_coerce_val_expr(fc, nth(0, hargs), r_a, ka, kf);
				emit_coerce_val_expr(fc, nth(1, hargs), r_b, kb, kf);
				emit_word(fc->m, enc_dab(fopc, w, dst, r_a, r_b));
				return VK_INT;
			}
		}
		if (sym_is_cl(hop, "FCVT") && hn == 4) {
			int to_vk = VK_F32, from_vk = VK_F32;
			int to_w = parse_ieee_fmt_w(nth(0, hargs), &to_vk);
			int from_w = parse_ieee_fmt_w(nth(1, hargs), &from_vk);
			if (to_w >= 0 && from_w >= 0) {
				compile_expr(fc, nth(3, hargs), dst, depth);
				if (to_w != from_w)
					emit_word(fc->m, enc_da(OP_FCVT, to_w, dst, dst));
				return VK_INT;
			}
		}
		if (sym_is_cl(hop, "FCVT32") && hn == 1) {
			L ex = CAR(hargs);
			int kx = compile_expr(fc, ex, dst, depth);
			if (kx == VK_INT)
				emit_word(fc->m, enc_da(query_int_signedness(fc, ex, 0) == 0 ? OP_UTOF : OP_ITOF, W32, dst, dst));
			else
				emit_word(fc->m, enc_da(OP_FCVT, W32, dst, dst));
			return VK_F32;
		}
		if (sym_is_cl(hop, "FCVT64") && hn == 1) {
			L ex = CAR(hargs);
			int kx = compile_expr(fc, ex, dst, depth);
			if (kx == VK_INT)
				emit_word(fc->m, enc_da(query_int_signedness(fc, ex, 0) == 0 ? OP_UTOF : OP_ITOF, W64, dst, dst));
			else
				emit_word(fc->m, enc_da(OP_FCVT, W64, dst, dst));
			return VK_F64;
		}
		if (sym_is_cl(hop, "INT-TO-F") && hn == 3) {
			int vk = VK_F32;
			int w = parse_ieee_fmt_w(nth(0, hargs), &vk);
			if (w >= 0) {
				L ex = nth(2, hargs);
				compile_expr(fc, ex, dst, depth);
				emit_word(fc->m, enc_da(query_int_signedness(fc, ex, 0) == 0 ? OP_UTOF : OP_ITOF, w, dst, dst));
				return VK_INT;
			}
		}
		if (sym_is_cl(hop, "FCVT-TO-INT") && hn == 5) {
			int vk = VK_F32;
			int w = parse_ieee_fmt_w(nth(0, hargs), &vk);
			int64_t lo = -1;
			if (w >= 0) {
				compile_expr(fc, nth(2, hargs), dst, depth);
				if (parse_const_int(nth(3, hargs), &lo) && lo == 0)
					emit_word(fc->m, enc_da(OP_FTOU, w, dst, dst));
				else
					emit_word(fc->m, enc_da(OP_FTOI, w, dst, dst));
				return VK_INT;
			}
		}
		if ((sym_is_cl(hop, "ITOF") || sym_is_cl(hop, "UTOF")) && (hn == 1 || hn == 2)) {
			int opc = sym_is_cl(hop, "ITOF") ? OP_ITOF : OP_UTOF;
			int vk = VK_F64, w = W64;
			L expr = CAR(hargs);
			if (hn == 2) {
				int pw = parse_ieee_fmt_w(nth(0, hargs), &vk);
				if (pw >= 0) {
					w = pw;
					expr = nth(1, hargs);
				}
			}
			compile_expr(fc, expr, dst, depth);
			emit_word(fc->m, enc_da(opc, w, dst, dst));
			return vk;
		}
		if ((sym_is_cl(hop, "FTOI") || sym_is_cl(hop, "FTOU")) && (hn == 1 || hn == 2)) {
			int opc = sym_is_cl(hop, "FTOI") ? OP_FTOI : OP_FTOU;
			int vk = VK_F64, w = W64;
			L expr = CAR(hargs);
			if (hn == 2) {
				int pw = parse_ieee_fmt_w(nth(0, hargs), &vk);
				if (pw >= 0) {
					w = pw;
					expr = nth(1, hargs);
				}
			} else {
				int kx = compile_expr(fc, expr, dst, depth);
				w = (kx == VK_F32) ? W32 : W64;
				emit_word(fc->m, enc_da(opc, w, dst, dst));
				return VK_INT;
			}
			compile_expr(fc, expr, dst, depth);
			emit_word(fc->m, enc_da(opc, w, dst, dst));
			return VK_INT;
		}
	}

	/* Dispatch calls to lexical flet/labels functions before macroexpansion */
	if (SYMBOLP(CAR(form))) {
		cbc_local_fn *lf = find_local_fn(fc, CAR(form));
		if (lf) {
			int fi = lf->fn_idx;
			emit_call_common(fc, 0, fi, fc->m->fns[fi].min_args, fc->m->fns[fi].nargs,
					 fc->m->fns[fi].nopt > 0, CDR(form), dst, depth, form);
			return take_ret_kind(fc->m, fi);
		}
	}

	/* Macroexpand user/prelude macros */
	form = macroexpand(form, fc->fenv);
	if (!CONSP(form))
		return compile_expr(fc, form, dst, depth);

	L op = CAR(form);
	L args = CDR(form);

	if (!SYMBOLP(op))
		ctil_error(form, "cbc: non-symbol operator in call");

	/* ---- Special forms ---- */

	if (op == S_QUOTE) {
		L q = CAR(args);
		if (q == NIL) {
			emit_const64(fc->m, dst, 0);
			return VK_INT;
		}
		if (q == T) {
			emit_const64(fc->m, dst, 1);
			return VK_INT;
		}
		if (INTP(q)) {
			emit_const64(fc->m, dst, iv_lo(INT_IV(q)));
			return VK_INT;
		}
		if (KIND(q) == K_CHR) {
			emit_const64(fc->m, dst, (uint64_t)(unsigned int)CHR_CODE(q));
			return VK_INT;
		}
		if (KIND(q) == K_FLT) {
			if (FLT_DBL(q)) {
				emit_const64(fc->m, dst, f64_to_bits(FLT_V(q)));
				return VK_F64;
			}
			emit_const64(fc->m, dst, (uint64_t)f32_to_bits((float)FLT_V(q)));
			return VK_F32;
		}
		if (STRP(q)) {
			uint64_t off = data_add_str(fc->m, STR_P(q), STR_N(q));
			emit_data_addr(fc->m, dst, off);
			return VK_INT;
		}
		if (arrp(q)) {
			uint64_t off = data_add_const_array(fc->m, q, form, "quoted-vector");
			emit_data_addr(fc->m, dst, off);
			return VK_INT;
		}
		ctil_error(form, "cbc: unsupported quoted datum");
		return VK_INT;
	}

	if (op == S_DECLARE) {
		emit_const64(fc->m, dst, 0);
		return VK_INT;
	}

	if (op == S_FUNCTION) {
		L fnref;
		if (list_length(args) != 1)
			ctil_error(form, "cbc: malformed FUNCTION form");
		fnref = CAR(args);
		if (SYMBOLP(fnref)) {
			cbc_local_fn *lf = find_local_fn(fc, fnref);
			if (lf) {
				emit_fn_addr(fc->m, dst, lf->fn_idx);
				return VK_INT;
			}
			if ((SYM_FLAGS(fnref) & SF_FBOUND) && KIND(SYM_FN(fnref)) == K_FN) {
				int fi = find_or_add_fn(fc->m, fnref, NULL, 0);
				emit_fn_addr(fc->m, dst, fi);
				return VK_INT;
			}
			ctil_error(form, "cbc: #'%s is not a defined Lisp function", SYM_NAME(fnref));
		}
		if (CONSP(fnref) && SYMBOLP(CAR(fnref)) && sym_is_cl(CAR(fnref), "LAMBDA") && CONSP(CDR(fnref))) {
			int fi = add_local_fn(fc->m, NIL, CAR(CDR(fnref)), CDR(CDR(fnref)),
					      fc->fenv, code_pkg, fc->local_fns, fc->nlocal_fns, form);
			emit_fn_addr(fc->m, dst, fi);
			return VK_INT;
		}
		ctil_error(form, "cbc: unsupported FUNCTION form");
		return VK_INT;
	}

	if (sym_is_cl(op, "FLET") || sym_is_cl(op, "LABELS")) {
		int is_labels = sym_is_cl(op, "LABELS");
		int saved_lf = fc->nlocal_fns;
		L binds = CAR(args);
		L body = parse_body(CDR(args), NULL, NULL);
		int nbinds = list_length(binds);
		cbc_local_fn *added = NULL;
		int idx = 0, res_vk;
		L b;

		if (nbinds < 0)
			ctil_error(form, "cbc: malformed %s bindings", is_labels ? "LABELS" : "FLET");
		if (nbinds > 0) {
			added = xrealloc(NULL, (size_t)nbinds * sizeof(cbc_local_fn));
			for (b = binds; CONSP(b); b = CDR(b), idx++) {
				L spec = CAR(b);
				L fname, fparams, fbody;
				int fi;
				if (!CONSP(spec) || !CONSP(CDR(spec)) || !SYMBOLP(CAR(spec))) {
					free(added);
					ctil_error(form, "cbc: malformed %s function definition",
						   is_labels ? "LABELS" : "FLET");
				}
				fname = CAR(spec);
				fparams = CAR(CDR(spec));
				fbody = CDR(CDR(spec));
				/* For FLET, pass only outer local_fns; for LABELS, populate after all are created */
				fi = add_local_fn(fc->m, fname, fparams, fbody, fc->fenv, code_pkg,
						  is_labels ? NULL : fc->local_fns,
						  is_labels ? 0 : saved_lf, spec);
				added[idx].sym = fname;
				added[idx].fn_idx = fi;
			}
			for (idx = 0; idx < nbinds; idx++)
				push_local_fn(fc, added[idx].sym, added[idx].fn_idx);
			if (is_labels) {
				for (idx = 0; idx < nbinds; idx++) {
					cbc_fn *lf = &fc->m->fns[added[idx].fn_idx];
					lf->init_local_fns = xrealloc(NULL, (size_t)fc->nlocal_fns * sizeof(cbc_local_fn));
					memcpy(lf->init_local_fns, fc->local_fns,
					       (size_t)fc->nlocal_fns * sizeof(cbc_local_fn));
					lf->ninit_local_fns = fc->nlocal_fns;
				}
			}
			free(added);
		}
		res_vk = compile_progn(fc, body, dst, depth);
		fc->nlocal_fns = saved_lf;
		return res_vk;
	}

	if (sym_is_cl(op, "PROGN"))
		return compile_progn(fc, args, dst, depth);

	if (sym_is_cl(op, "LOCALLY")) {
		L decls = NIL;
		L body = parse_body(args, &decls, NULL);
		int vk;
		cbc_local *saved = NULL;
		int nsaved = fc->nlocals;
		if (decls != NIL && nsaved > 0) {
			saved = xrealloc(NULL, (size_t)nsaved * sizeof(cbc_local));
			memcpy(saved, fc->locals, (size_t)nsaved * sizeof(cbc_local));
			apply_type_decls(fc, decls, 0);
		}
		vk = compile_progn(fc, body, dst, depth);
		if (saved) {
			memcpy(fc->locals, saved, (size_t)nsaved * sizeof(cbc_local));
			free(saved);
		}
		return vk;
	}

	if (sym_is_cl(op, "THE")) {
		int fk, ek, bits = 0, sgn = 0;
		L tspec;
		if (list_length(args) != 2)
			ctil_error(form, "cbc: malformed THE form");
		tspec = CAR(args);
		fk = parse_float_type_spec(tspec);
		ek = compile_expr(fc, CAR(CDR(args)), dst, depth);
		if (fk != VK_INT) {
			if (ek != VK_INT && ek != fk)
				emit_coerce_val(fc->m, dst, ek, fk);
			return fk;
		}
		if (parse_int_type_spec(tspec, &bits, &sgn))
			return VK_INT;
		return ek;
	}

	if (sym_is_cl(op, "VALUES")) {
		int n = list_length(args);
		if (n == 0) {
			emit_const64(fc->m, dst, 0);
			return VK_INT;
		}
		if (n == 1)
			return compile_expr(fc, CAR(args), dst, depth);
		if (n > MAX_CALL_ARGS)
			ctil_error(form, "cbc: VALUES supports at most %d values", MAX_CALL_ARGS);
		{
			int i, k0 = VK_INT;
			L p;
			for (i = 0, p = args; i < n; i++, p = CDR(p)) {
				int ki = compile_expr(fc, CAR(p), temp_reg(depth + i, form), depth + i);
				if (i == 0)
					k0 = ki;
			}
			for (i = 1; i < n; i++)
				emit_mov(fc->m, i, temp_reg(depth + i, form));
			emit_mov(fc->m, 0, temp_reg(depth, form));
			if (dst != 0)
				emit_mov(fc->m, dst, 0);
			return k0;
		}
	}

	if (sym_is_cl(op, "MULTIPLE-VALUE-BIND")) {
		L vars, init, decls = NIL, body, p;
		int nv, i, saved_locals;
		int res_vk;
		if (list_length(args) < 2)
			ctil_error(form, "cbc: malformed MULTIPLE-VALUE-BIND");
		vars = CAR(args);
		init = CAR(CDR(args));
		body = parse_body(CDR(CDR(args)), &decls, NULL);
		nv = list_length(vars);
		if (nv < 0 || nv > MAX_CALL_ARGS)
			ctil_error(form, "cbc: MULTIPLE-VALUE-BIND supports 0..%d variables", MAX_CALL_ARGS);

		/* Special case: 2-arg TRUNCATE / FLOOR returning (quotient, rem/mod) in r0, r1 */
		if (CONSP(init) && SYMBOLP(CAR(init)) && nv >= 2 &&
		    (sym_is_cl(CAR(init), "TRUNCATE") || sym_is_cl(CAR(init), "FLOOR")) &&
		    list_length(CDR(init)) == 2) {
			int is_floor = sym_is_cl(CAR(init), "FLOOR");
			L a_expr = nth(1, init);
			L b_expr = nth(2, init);
			int is_u = resolve_binary_int_unsigned(fc, a_expr, b_expr,
							       is_floor ? "FLOOR" : "TRUNCATE", init);
			int r_a = temp_reg(depth, form);
			int r_b = temp_reg(depth + 1, form);
			compile_expr(fc, a_expr, r_a, depth);
			compile_expr(fc, b_expr, r_b, depth + 1);
			for (i = 2; i < nv; i++)
				emit_const64(fc->m, i, 0);
			if (is_u) {
				/* Unsigned non-negative operands: floor == truncate == divu/remu */
				emit_word(fc->m, enc_dab(OP_DIVU, W64, 0, r_a, r_b));
				emit_word(fc->m, enc_dab(OP_REMU, W64, 1, r_a, r_b));
			} else if (!is_floor) {
				emit_word(fc->m, enc_dab(OP_DIVS, W64, 0, r_a, r_b));
				emit_word(fc->m, enc_dab(OP_REMS, W64, 1, r_a, r_b));
			} else {
				int lbl_done = new_label(fc);
				emit_word(fc->m, enc_dab(OP_DIVS, W64, 0, r_a, r_b));
				emit_word(fc->m, enc_dab(OP_REMS, W64, 1, r_a, r_b));
				emit_branch(fc, OP_BZ, 1, lbl_done);
				emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR1, 1, r_b));
				emit_const64(fc->m, REG_SCR2, 0);
				emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, REG_SCR1, REG_SCR2));
				emit_branch(fc, OP_BZ, REG_SCR1, lbl_done);
				emit_const64(fc->m, REG_SCR2, 1);
				emit_word(fc->m, enc_dab(OP_SUB, W64, 0, 0, REG_SCR2));
				emit_word(fc->m, enc_dab(OP_ADD, W64, 1, 1, r_b));
				bind_label(fc, lbl_done);
			}
		} else {
			for (i = 1; i < nv; i++)
				emit_const64(fc->m, i, 0);
			compile_expr(fc, init, 0, depth);
		}

		saved_locals = fc->nlocals;
		for (i = 0, p = vars; i < nv; i++, p = CDR(p)) {
			L vsym = CAR(p);
			int32_t off;
			if (!SYMBOLP(vsym))
				ctil_error(form, "cbc: MULTIPLE-VALUE-BIND variable is not a symbol");
			off = frame_alloc(fc, 8, 8);
			emit_frame_st(fc->m, i, off);
			push_local(fc, vsym, off);
		}
		apply_type_decls(fc, decls, saved_locals);
		res_vk = compile_progn(fc, body, dst, depth);
		fc->nlocals = saved_locals;
		return res_vk;
	}

	if (sym_is_cl(op, "MACROLET")) {
		L saved_fenv = fc->fenv;
		L decls = NIL;
		L body = parse_body(CDR(args), &decls, NULL);
		int vk;
		fc->fenv = fenv_add_macrolet(CAR(args), fc->fenv);
		vk = compile_progn(fc, body, dst, depth);
		fc->fenv = saved_fenv;
		return vk;
	}

	if (sym_is_cl(op, "IF")) {
		int n = list_length(args);
		int lbl_else = new_label(fc);
		int lbl_end = new_label(fc);
		int kt, ke = VK_INT;
		if (n != 2 && n != 3)
			ctil_error(form, "cbc: malformed IF form");
		compile_expr(fc, CAR(args), dst, depth);
		emit_branch(fc, OP_BZ, dst, lbl_else);
		kt = compile_expr(fc, CAR(CDR(args)), dst, depth);
		emit_branch(fc, OP_BR, 0, lbl_end);
		bind_label(fc, lbl_else);
		if (n == 3)
			ke = compile_expr(fc, CAR(CDR(CDR(args))), dst, depth);
		else
			emit_const64(fc->m, dst, 0);
		bind_label(fc, lbl_end);
		return kt > ke ? kt : ke;
	}

	if (sym_is_cl(op, "LET") || sym_is_cl(op, "LET*")) {
		int seq = sym_is_cl(op, "LET*");
		int saved_locals = fc->nlocals;
		L binds = CAR(args);
		L decls = NIL;
		L body = parse_body(CDR(args), &decls, NULL);
		int nbinds = list_length(binds);
		L b;
		int res_vk;

		if (nbinds < 0)
			ctil_error(form, "cbc: malformed LET bindings");

		if (seq) {
			for (b = binds; CONSP(b); b = CDR(b)) {
				L spec = CAR(b);
				L var = CONSP(spec) ? CAR(spec) : spec;
				L init = (CONSP(spec) && CONSP(CDR(spec))) ? CAR(CDR(spec)) : NIL;
				int32_t off = frame_alloc(fc, 8, 8);
				int r_tmp = temp_reg(depth, form);
				int is_arr = 0, eb = 8, es = 1, evk = VK_INT, has_len = 0;
				int ibits = 64, isgn = -1;
				size_t alen = 0;
				L stype = NIL, make_form = NIL;

				if (!SYMBOLP(var))
					ctil_error(form, "cbc: LET* binding is not a symbol");
				if (CONSP(init) && SYMBOLP(CAR(init)) && sym_is_cl(CAR(init), "MAKE-ARRAY")) {
					emit_make_array(fc, CDR(init), r_tmp, depth, init, &eb, &es, &alen, &evk);
					is_arr = 1;
					has_len = 1;
				} else if (CONSP(init) && SYMBOLP(CAR(init)) &&
					   fn_is_struct_ctor(CAR(init), &stype, &make_form)) {
					emit_make_struct(fc, stype, CAR(init), make_form, CDR(init), r_tmp, depth, init);
				} else {
					int aeb = 8, aes = 1, aevk = VK_INT, ahas = 0;
					size_t aalen = 0;
					evk = compile_expr(fc, init, r_tmp, depth);
					if (query_array_info(fc, init, &aeb, &aes, &aalen, &ahas, &aevk)) {
						is_arr = 1;
						eb = aeb;
						es = aes;
						alen = aalen;
						has_len = ahas;
						evk = aevk;
					} else {
						stype = query_struct_type(fc, init);
						if (stype == NIL && evk == VK_INT)
							isgn = query_int_info(fc, init, 0, &ibits);
					}
				}
				emit_frame_st(fc->m, r_tmp, off);
				{
					cbc_local *loc = push_local(fc, var, off);
					loc->val_kind = evk;
					loc->struct_type = stype;
					if (is_arr) {
						loc->is_array = 1;
						loc->elem_bytes = eb;
						loc->elem_signed = es;
						loc->has_len = has_len;
						loc->arr_len = alen;
					}
					apply_type_decls(fc, decls, saved_locals);
					if (loc->val_kind == VK_INT && !loc->is_array &&
					    loc->struct_type == NIL && loc->int_signed == -1 &&
					    isgn >= 0 && !let_star_inits_assign_var(CDR(b), var, fc->fenv) &&
					    !expr_list_assigns_var(body, var, fc->fenv)) {
						loc->int_signed = isgn;
						loc->int_bits = ibits;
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
				int is_arr = 0, eb = 8, es = 1, evk = VK_INT, has_len = 0;
				int ibits = 64, isgn = -1;
				size_t alen = 0;
				L stype = NIL, make_form = NIL;

				if (!SYMBOLP(var)) {
					free(pending);
					ctil_error(form, "cbc: LET binding is not a symbol");
				}
				if (CONSP(init) && SYMBOLP(CAR(init)) && sym_is_cl(CAR(init), "MAKE-ARRAY")) {
					emit_make_array(fc, CDR(init), r_tmp, depth, init, &eb, &es, &alen, &evk);
					is_arr = 1;
					has_len = 1;
				} else if (CONSP(init) && SYMBOLP(CAR(init)) &&
					   fn_is_struct_ctor(CAR(init), &stype, &make_form)) {
					emit_make_struct(fc, stype, CAR(init), make_form, CDR(init), r_tmp, depth, init);
				} else {
					int aeb = 8, aes = 1, aevk = VK_INT, ahas = 0;
					size_t aalen = 0;
					evk = compile_expr(fc, init, r_tmp, depth);
					if (query_array_info(fc, init, &aeb, &aes, &aalen, &ahas, &aevk)) {
						is_arr = 1;
						eb = aeb;
						es = aes;
						alen = aalen;
						has_len = ahas;
						evk = aevk;
					} else {
						stype = query_struct_type(fc, init);
						if (stype == NIL && evk == VK_INT)
							isgn = query_int_info(fc, init, 0, &ibits);
					}
				}
				emit_frame_st(fc->m, r_tmp, off);
				pending[idx].sym = var;
				pending[idx].frame_off = off;
				pending[idx].is_array = is_arr;
				pending[idx].val_kind = evk;
				pending[idx].elem_bytes = eb;
				pending[idx].elem_signed = es;
				pending[idx].int_signed = isgn;
				pending[idx].int_bits = ibits;
				pending[idx].has_len = has_len;
				pending[idx].arr_len = alen;
				pending[idx].struct_type = stype;
			}
			for (idx = 0; idx < nbinds; idx++) {
				cbc_local *loc = push_local(fc, pending[idx].sym, pending[idx].frame_off);
				loc->is_array = pending[idx].is_array;
				loc->val_kind = pending[idx].val_kind;
				loc->elem_bytes = pending[idx].elem_bytes;
				loc->elem_signed = pending[idx].elem_signed;
				loc->has_len = pending[idx].has_len;
				loc->arr_len = pending[idx].arr_len;
				loc->struct_type = pending[idx].struct_type;
			}
			apply_type_decls(fc, decls, saved_locals);
			for (idx = 0; idx < nbinds; idx++) {
				cbc_local *loc = &fc->locals[saved_locals + idx];
				if (loc->val_kind == VK_INT && !loc->is_array &&
				    loc->struct_type == NIL && loc->int_signed == -1 &&
				    pending[idx].int_signed >= 0 &&
				    !expr_list_assigns_var(body, loc->sym, fc->fenv)) {
					loc->int_signed = pending[idx].int_signed;
					loc->int_bits = pending[idx].int_bits;
				}
			}
			free(pending);
		}

		res_vk = compile_progn(fc, body, dst, depth);
		fc->nlocals = saved_locals;
		return res_vk;
	}

	if (sym_is_cl(op, "SETQ")) {
		L p = args;
		int vk = VK_INT;
		if (!CONSP(p)) {
			emit_const64(fc->m, dst, 0);
			return VK_INT;
		}
		while (CONSP(p)) {
			L var = CAR(p);
			L val;
			cbc_local *loc;
			if (!SYMBOLP(var) || !CONSP(CDR(p)))
				ctil_error(form, "cbc: malformed SETQ");
			val = CAR(CDR(p));
			vk = compile_expr(fc, val, dst, depth);
			loc = find_local(fc, var);
			if (loc) {
				if (loc->val_kind != VK_INT) {
					emit_coerce_val_expr(fc, val, dst, vk, loc->val_kind);
					vk = loc->val_kind;
				}
				emit_frame_st(fc->m, dst, loc->frame_off);
			} else {
				int gi = find_or_add_global(fc->m, var, form);
				cbc_global *g = &fc->m->globs[gi];
				if (g->is_array || g->is_struct)
					ctil_error(form, "cbc: cannot SETQ global aggregate %s", SYM_NAME(var));
				if (g->val_kind != VK_INT) {
					emit_coerce_val_expr(fc, val, dst, vk, g->val_kind);
					vk = g->val_kind;
				}
				if (g->is_tls) {
					emit_base_st(fc->m, W64, dst, REG_TP, g->data_off);
				} else {
					emit_data_addr(fc->m, REG_SCR0, g->data_off);
					emit_word(fc->m, enc_iab(OP_ST, W64, 0, REG_SCR0, dst));
				}
			}
			p = CDR(CDR(p));
		}
		return vk;
	}

	if (sym_is_cl(op, "BLOCK")) {
		L name = CAR(args);
		int end_lbl = new_label(fc);
		int vk, blk_idx, blk_ret_vk;
		if (!SYMBOLP(name))
			ctil_error(form, "cbc: BLOCK name must be a symbol");
		if (fc->nblocks == fc->cap_blocks) {
			fc->cap_blocks = fc->cap_blocks ? fc->cap_blocks * 2 : 16;
			fc->blocks = xrealloc(fc->blocks, (size_t)fc->cap_blocks * sizeof(cbc_block));
		}
		blk_idx = fc->nblocks++;
		fc->blocks[blk_idx].name = name;
		fc->blocks[blk_idx].end_lbl = end_lbl;
		fc->blocks[blk_idx].dst_reg = dst;
		fc->blocks[blk_idx].ret_vk = -1;

		vk = compile_progn(fc, CDR(args), dst, depth);
		bind_label(fc, end_lbl);
		blk_ret_vk = fc->blocks[blk_idx].ret_vk;
		fc->nblocks--;
		if (vk == VK_INT && blk_ret_vk > VK_INT)
			return blk_ret_vk;
		return vk;
	}

	if (sym_is_cl(op, "RETURN")) {
		L val = CONSP(args) ? CAR(args) : NIL;
		int i;
		for (i = fc->nblocks - 1; i >= 0; i--) {
			if (fc->blocks[i].name == NIL) {
				int vk = compile_expr(fc, val, fc->blocks[i].dst_reg, depth);
				if (vk > fc->blocks[i].ret_vk)
					fc->blocks[i].ret_vk = vk;
				emit_branch(fc, OP_BR, 0, fc->blocks[i].end_lbl);
				return vk;
			}
		}
		ctil_error(form, "cbc: RETURN outside NIL block");
		return VK_INT;
	}

	if (sym_is_cl(op, "RETURN-FROM")) {
		L name = CAR(args);
		L val = CONSP(CDR(args)) ? CAR(CDR(args)) : NIL;
		int i;
		for (i = fc->nblocks - 1; i >= 0; i--) {
			if (fc->blocks[i].name == name) {
				int vk = compile_expr(fc, val, fc->blocks[i].dst_reg, depth);
				if (vk > fc->blocks[i].ret_vk)
					fc->blocks[i].ret_vk = vk;
				emit_branch(fc, OP_BR, 0, fc->blocks[i].end_lbl);
				return vk;
			}
		}
		ctil_error(form, "cbc: RETURN-FROM unknown block %s", SYMBOLP(name) ? SYM_NAME(name) : "?");
		return VK_INT;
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
		return VK_INT;
	}

	if (sym_is_cl(op, "GO")) {
		L tag = CAR(args);
		int i;
		for (i = fc->ntags - 1; i >= 0; i--) {
			if (eql(fc->tags[i].tag, tag)) {
				emit_branch(fc, OP_BR, 0, fc->tags[i].lbl);
				return VK_INT;
			}
		}
		ctil_error(form, "cbc: GO to unknown tag");
		return VK_INT;
	}

	/* ---- Arithmetic & bitwise primitives ---- */

	if (sym_is_cl(op, "+") || sym_is_cl(op, "*") || sym_is_cl(op, "-") || sym_is_cl(op, "/")) {
		int is_add = sym_is_cl(op, "+");
		int is_sub = sym_is_cl(op, "-");
		int is_mul = sym_is_cl(op, "*");
		int n = list_length(args);
		if (n == 0) {
			if (is_add) {
				emit_const64(fc->m, dst, 0);
				return VK_INT;
			}
			if (is_mul) {
				emit_const64(fc->m, dst, 1);
				return VK_INT;
			}
			ctil_error(form, "cbc: %s requires at least 1 argument", SYM_NAME(op));
		}
		if (n == 1) {
			int r_a = temp_reg(depth, form);
			int ka = compile_expr(fc, CAR(args), r_a, depth);
			if (is_add || is_mul) {
				emit_mov(fc->m, dst, r_a);
				return ka;
			}
			if (is_sub) {
				if (ka == VK_F32) {
					emit_const64(fc->m, REG_SCR0, 0x80000000ULL);
					emit_word(fc->m, enc_dab(OP_XOR, W32, dst, r_a, REG_SCR0));
					return VK_F32;
				}
				if (ka == VK_F64) {
					emit_const64(fc->m, REG_SCR0, 0x8000000000000000ULL);
					emit_word(fc->m, enc_dab(OP_XOR, W64, dst, r_a, REG_SCR0));
					return VK_F64;
				}
				emit_const64(fc->m, REG_SCR0, 0);
				emit_word(fc->m, enc_dab(OP_SUB, W64, dst, REG_SCR0, r_a));
				return VK_INT;
			}
			/* unary (/ x): 1.0 / x */
			{
				int kf = (ka == VK_F64) ? VK_F64 : VK_F32;
				int w = (kf == VK_F64) ? W64 : W32;
				emit_coerce_val_expr(fc, CAR(args), r_a, ka, kf);
				emit_const64(fc->m, REG_SCR0,
					     kf == VK_F64 ? f64_to_bits(1.0) : (uint64_t)f32_to_bits(1.0f));
				emit_word(fc->m, enc_dab(OP_FDIV, w, dst, REG_SCR0, r_a));
				return kf;
			}
		}
		/* n >= 2 */
		{
			int i, max_k = VK_INT;
			int *ks = xrealloc(NULL, (size_t)n * sizeof(int));
			L *es = xrealloc(NULL, (size_t)n * sizeof(L));
			L p;
			for (i = 0, p = args; i < n; i++, p = CDR(p)) {
				es[i] = CAR(p);
				ks[i] = compile_expr(fc, es[i], temp_reg(depth + i, form), depth + i);
				if (ks[i] > max_k)
					max_k = ks[i];
			}
			if (max_k != VK_INT) {
				int w = (max_k == VK_F64) ? W64 : W32;
				int fopc = is_add ? OP_FADD : is_sub ? OP_FSUB : is_mul ? OP_FMUL : OP_FDIV;
				int r_acc = temp_reg(depth, form);
				emit_coerce_val_expr(fc, es[0], r_acc, ks[0], max_k);
				for (i = 1; i < n; i++) {
					int r_rhs = temp_reg(depth + i, form);
					emit_coerce_val_expr(fc, es[i], r_rhs, ks[i], max_k);
					emit_word(fc->m, enc_dab(fopc, w, r_acc, r_acc, r_rhs));
				}
				emit_mov(fc->m, dst, r_acc);
				free(es);
				free(ks);
				return max_k;
			} else if (!is_add && !is_sub && !is_mul) {
				/* Integer / : resolve signedness across operands */
				int r_acc = temp_reg(depth, form);
				int acc_bits = 64;
				int acc_sgn = query_int_info(fc, es[0], 0, &acc_bits);
				for (i = 1; i < n; i++) {
					int rhs_bits = 64;
					int rhs_sgn = query_int_info(fc, es[i], 0, &rhs_bits);
					int is_u = 0;
					if (acc_sgn == 0 && rhs_sgn == 0) {
						is_u = 1;
					} else if ((acc_sgn == 0 && acc_bits >= 64) || (rhs_sgn == 0 && rhs_bits >= 64)) {
						free(es);
						free(ks);
						ctil_error(form,
							   "cbc: / mixes an unsigned 64-bit operand with a %s operand; "
							   "declare both operands' types explicitly or convert to a common sign",
							   (acc_sgn == 1 || rhs_sgn == 1) ? "signed" : "unknown-signedness");
					} else {
						acc_sgn = (acc_sgn == 1 || rhs_sgn == 1) ? 1 : -1;
						acc_bits = 64;
					}
					emit_word(fc->m, enc_dab(is_u ? OP_DIVU : OP_DIVS, W64,
								 r_acc, r_acc, temp_reg(depth + i, form)));
				}
				emit_mov(fc->m, dst, r_acc);
				free(es);
				free(ks);
				return VK_INT;
			} else {
				int iopc = is_add ? OP_ADD : is_sub ? OP_SUB : OP_MUL;
				int r_acc = temp_reg(depth, form);
				for (i = 1; i < n; i++)
					emit_word(fc->m, enc_dab(iopc, W64, r_acc, r_acc, temp_reg(depth + i, form)));
				emit_mov(fc->m, dst, r_acc);
				free(es);
				free(ks);
				return VK_INT;
			}
		}
	}

	if (sym_is_cl(op, "1+")) {
		int k = compile_expr(fc, CAR(args), dst, depth);
		if (k != VK_INT) {
			int w = (k == VK_F64) ? W64 : W32;
			emit_const64(fc->m, REG_SCR0, k == VK_F64 ? f64_to_bits(1.0) : (uint64_t)f32_to_bits(1.0f));
			emit_word(fc->m, enc_dab(OP_FADD, w, dst, dst, REG_SCR0));
			return k;
		}
		emit_word(fc->m, enc_dai(OP_ADDI, 0, dst, dst, 1));
		return VK_INT;
	}

	if (sym_is_cl(op, "1-")) {
		int k = compile_expr(fc, CAR(args), dst, depth);
		if (k != VK_INT) {
			int w = (k == VK_F64) ? W64 : W32;
			emit_const64(fc->m, REG_SCR0, k == VK_F64 ? f64_to_bits(1.0) : (uint64_t)f32_to_bits(1.0f));
			emit_word(fc->m, enc_dab(OP_FSUB, w, dst, dst, REG_SCR0));
			return k;
		}
		emit_word(fc->m, enc_dai(OP_ADDI, 0, dst, dst, -1));
		return VK_INT;
	}

	if (sym_is_cl(op, "SQRT")) {
		int kx = compile_expr(fc, CAR(args), dst, depth);
		int kf = (kx == VK_F64) ? VK_F64 : VK_F32;
		int w = (kf == VK_F64) ? W64 : W32;
		emit_coerce_val_expr(fc, CAR(args), dst, kx, kf);
		emit_word(fc->m, enc_da(OP_FSQRT, w, dst, dst));
		return kf;
	}

	if (sym_is_cl(op, "FLOAT")) {
		int n = list_length(args);
		int kx, target_k = VK_F32;
		if (n != 1 && n != 2)
			ctil_error(form, "cbc: FLOAT requires 1 or 2 arguments");
		kx = compile_expr(fc, CAR(args), dst, depth);
		if (n == 1) {
			target_k = (kx == VK_F64) ? VK_F64 : VK_F32;
		} else {
			L proto = CAR(CDR(args));
			if (KIND(proto) == K_FLT)
				target_k = FLT_DBL(proto) ? VK_F64 : VK_F32;
			else
				target_k = compile_expr(fc, proto, REG_SCR4, depth + 1) == VK_F64 ? VK_F64 : VK_F32;
		}
		emit_coerce_val_expr(fc, CAR(args), dst, kx, target_k);
		return target_k;
	}

	if (sym_is_cl(op, "%FLOAT-BITS")) {
		int kx = compile_expr(fc, CAR(args), dst, depth);
		if (kx == VK_F32)
			emit_word(fc->m, enc_da(OP_ZEXT, W32, dst, dst));
		return VK_INT;
	}

	if (sym_is_cl(op, "%BITS-FLOAT")) {
		L dblp = CONSP(CDR(args)) ? CAR(CDR(args)) : NIL;
		compile_expr(fc, CAR(args), dst, depth);
		if (dblp != NIL)
			return VK_F64;
		emit_word(fc->m, enc_da(OP_ZEXT, W32, dst, dst));
		return VK_F32;
	}

	if (sym_is_cl(op, "TRUNCATE")) {
		int n = list_length(args);
		if (n == 1) {
			int kx = compile_expr(fc, CAR(args), dst, depth);
			if (kx == VK_F32)
				emit_word(fc->m, enc_da(OP_FTOI, W32, dst, dst));
			else if (kx == VK_F64)
				emit_word(fc->m, enc_da(OP_FTOI, W64, dst, dst));
		} else if (n == 2) {
			int r_a = temp_reg(depth, form);
			int r_b = temp_reg(depth + 1, form);
			L ea = CAR(args);
			L eb = CAR(CDR(args));
			int is_u = resolve_binary_int_unsigned(fc, ea, eb, "TRUNCATE", form);
			compile_expr(fc, ea, r_a, depth);
			compile_expr(fc, eb, r_b, depth + 1);
			emit_word(fc->m, enc_dab(is_u ? OP_DIVU : OP_DIVS, W64, dst, r_a, r_b));
		} else {
			ctil_error(form, "cbc: TRUNCATE requires 1 or 2 arguments");
		}
		return VK_INT;
	}

	if (sym_is_cl(op, "REM")) {
		int r_a = temp_reg(depth, form);
		int r_b = temp_reg(depth + 1, form);
		L ea, eb;
		int is_u;
		if (list_length(args) != 2)
			ctil_error(form, "cbc: REM requires 2 arguments");
		ea = CAR(args);
		eb = CAR(CDR(args));
		is_u = resolve_binary_int_unsigned(fc, ea, eb, "REM", form);
		compile_expr(fc, ea, r_a, depth);
		compile_expr(fc, eb, r_b, depth + 1);
		emit_word(fc->m, enc_dab(is_u ? OP_REMU : OP_REMS, W64, dst, r_a, r_b));
		return VK_INT;
	}

	if (sym_is_cl(op, "FLOOR")) {
		int n = list_length(args);
		if (n == 1) {
			int r_x = temp_reg(depth, form);
			int kx = compile_expr(fc, CAR(args), r_x, depth);
			if (kx == VK_F32 || kx == VK_F64) {
				int w = (kx == VK_F64) ? W64 : W32;
				int r_i = temp_reg(depth + 1, form);
				int lbl_done = new_label(fc);
				emit_word(fc->m, enc_da(OP_FTOI, w, r_i, r_x));
				emit_word(fc->m, enc_da(OP_ITOF, w, REG_SCR0, r_i));
				emit_word(fc->m, enc_dab(OP_FLT, w, REG_SCR1, r_x, REG_SCR0));
				emit_branch(fc, OP_BZ, REG_SCR1, lbl_done);
				emit_word(fc->m, enc_dai(OP_ADDI, 0, r_i, r_i, -1));
				bind_label(fc, lbl_done);
				emit_mov(fc->m, dst, r_i);
			} else {
				emit_mov(fc->m, dst, r_x);
			}
		} else if (n == 2) {
			emit_floor_or_mod(fc, CAR(args), CAR(CDR(args)), 0, dst, depth, form);
		} else {
			ctil_error(form, "cbc: FLOOR requires 1 or 2 arguments");
		}
		return VK_INT;
	}

	if (sym_is_cl(op, "MOD")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: MOD requires 2 arguments");
		emit_floor_or_mod(fc, CAR(args), CAR(CDR(args)), 1, dst, depth, form);
		return VK_INT;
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
		return VK_INT;
	}

	if (sym_is_cl(op, "LOGNOT")) {
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, UINT64_MAX);
		emit_word(fc->m, enc_dab(OP_XOR, W64, dst, dst, REG_SCR0));
		return VK_INT;
	}

	if (sym_is_cl(op, "LOGANDC1") || sym_is_cl(op, "LOGANDC2") ||
	    sym_is_cl(op, "LOGORC1") || sym_is_cl(op, "LOGORC2") ||
	    sym_is_cl(op, "LOGNAND") || sym_is_cl(op, "LOGNOR")) {
		int r_a = temp_reg(depth, form);
		int r_b = temp_reg(depth + 1, form);
		if (list_length(args) != 2)
			ctil_error(form, "cbc: %s requires 2 arguments", SYM_NAME(op));
		compile_expr(fc, CAR(args), r_a, depth);
		compile_expr(fc, CAR(CDR(args)), r_b, depth + 1);
		emit_const64(fc->m, REG_SCR0, UINT64_MAX);
		if (sym_is_cl(op, "LOGANDC1")) {
			emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR1, r_a, REG_SCR0));
			emit_word(fc->m, enc_dab(OP_AND, W64, dst, REG_SCR1, r_b));
		} else if (sym_is_cl(op, "LOGANDC2")) {
			emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR1, r_b, REG_SCR0));
			emit_word(fc->m, enc_dab(OP_AND, W64, dst, r_a, REG_SCR1));
		} else if (sym_is_cl(op, "LOGORC1")) {
			emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR1, r_a, REG_SCR0));
			emit_word(fc->m, enc_dab(OP_OR, W64, dst, REG_SCR1, r_b));
		} else if (sym_is_cl(op, "LOGORC2")) {
			emit_word(fc->m, enc_dab(OP_XOR, W64, REG_SCR1, r_b, REG_SCR0));
			emit_word(fc->m, enc_dab(OP_OR, W64, dst, r_a, REG_SCR1));
		} else if (sym_is_cl(op, "LOGNAND")) {
			emit_word(fc->m, enc_dab(OP_AND, W64, REG_SCR1, r_a, r_b));
			emit_word(fc->m, enc_dab(OP_XOR, W64, dst, REG_SCR1, REG_SCR0));
		} else {
			emit_word(fc->m, enc_dab(OP_OR, W64, REG_SCR1, r_a, r_b));
			emit_word(fc->m, enc_dab(OP_XOR, W64, dst, REG_SCR1, REG_SCR0));
		}
		return VK_INT;
	}

	if (sym_is_cl(op, "LOGEQV")) {
		int n = list_length(args);
		if (n == 0) {
			emit_const64(fc->m, dst, UINT64_MAX);
			return VK_INT;
		}
		if (n == 1)
			return compile_expr(fc, CAR(args), dst, depth);
		{
			int r_acc = temp_reg(depth, form);
			int r_rhs = temp_reg(depth + 1, form);
			L p;
			compile_expr(fc, CAR(args), r_acc, depth);
			for (p = CDR(args); CONSP(p); p = CDR(p)) {
				compile_expr(fc, CAR(p), r_rhs, depth + 1);
				emit_word(fc->m, enc_dab(OP_XOR, W64, r_acc, r_acc, r_rhs));
				emit_const64(fc->m, REG_SCR0, UINT64_MAX);
				emit_word(fc->m, enc_dab(OP_XOR, W64, r_acc, r_acc, REG_SCR0));
			}
			emit_mov(fc->m, dst, r_acc);
		}
		return VK_INT;
	}

	if (sym_is_cl(op, "ASH")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: ASH requires 2 arguments");
		emit_ash(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "BYTE")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: BYTE requires 2 arguments");
		emit_byte(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "BYTE-SIZE")) {
		if (list_length(args) != 1)
			ctil_error(form, "cbc: BYTE-SIZE requires 1 argument");
		compile_expr(fc, CAR(args), dst, depth);
		emit_word(fc->m, enc_da(OP_ZEXT, W32, dst, dst));
		return VK_INT;
	}

	if (sym_is_cl(op, "BYTE-POSITION")) {
		if (list_length(args) != 1)
			ctil_error(form, "cbc: BYTE-POSITION requires 1 argument");
		compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, 32);
		emit_word(fc->m, enc_dab(OP_SHRU, W64, dst, dst, REG_SCR0));
		return VK_INT;
	}

	if (sym_is_cl(op, "LDB")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: LDB requires 2 arguments");
		emit_ldb_bspec(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "LDB-TEST")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: LDB-TEST requires 2 arguments");
		emit_ldb_bspec(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		emit_const64(fc->m, REG_SCR0, 0);
		emit_word(fc->m, enc_dab(OP_NE, W64, dst, dst, REG_SCR0));
		return VK_INT;
	}

	if (sym_is_cl(op, "DPB")) {
		if (list_length(args) != 3)
			ctil_error(form, "cbc: DPB requires 3 arguments");
		emit_dpb_or_deposit(fc, nth(0, args), nth(1, args), nth(2, args), 0, dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "DEPOSIT-FIELD")) {
		if (list_length(args) != 3)
			ctil_error(form, "cbc: DEPOSIT-FIELD requires 3 arguments");
		emit_dpb_or_deposit(fc, nth(0, args), nth(1, args), nth(2, args), 1, dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "MASK-FIELD")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: MASK-FIELD requires 2 arguments");
		emit_mask_field(fc, CAR(args), CAR(CDR(args)), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "INTEGER-LENGTH")) {
		if (list_length(args) != 1)
			ctil_error(form, "cbc: INTEGER-LENGTH requires 1 argument");
		emit_integer_length(fc, CAR(args), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "LOGCOUNT")) {
		if (list_length(args) != 1)
			ctil_error(form, "cbc: LOGCOUNT requires 1 argument");
		emit_logcount(fc, CAR(args), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "LOGBITP")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: LOGBITP requires 2 arguments");
		emit_ldb(fc, mk_int64(1), CAR(args), CAR(CDR(args)), dst, depth, form);
		return VK_INT;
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
		return VK_INT;
	}

	/* ---- Comparisons & predicates ---- */

	if (sym_is_cl(op, "=") || sym_is_cl(op, "EQ") || sym_is_cl(op, "EQL")) {
		emit_cmp_chain(fc, OP_EQ, OP_FEQ, 0, args, dst, depth, form);
		return VK_INT;
	}
	if (sym_is_cl(op, "/=")) {
		emit_cmp_chain(fc, OP_NE, OP_FNE, 0, args, dst, depth, form);
		return VK_INT;
	}
	if (sym_is_cl(op, "<")) {
		emit_cmp_chain(fc, OP_LTS, OP_FLT, 0, args, dst, depth, form);
		return VK_INT;
	}
	if (sym_is_cl(op, "<=")) {
		emit_cmp_chain(fc, OP_LES, OP_FLE, 0, args, dst, depth, form);
		return VK_INT;
	}
	if (sym_is_cl(op, ">")) {
		emit_cmp_chain(fc, OP_LTS, OP_FLT, 1, args, dst, depth, form);
		return VK_INT;
	}
	if (sym_is_cl(op, ">=")) {
		emit_cmp_chain(fc, OP_LES, OP_FLE, 1, args, dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "ZEROP") || sym_is_cl(op, "NOT") || sym_is_cl(op, "NULL")) {
		int k = compile_expr(fc, CAR(args), dst, depth);
		emit_const64(fc->m, REG_SCR0, 0);
		if (sym_is_cl(op, "ZEROP") && k != VK_INT)
			emit_word(fc->m, enc_dab(OP_FEQ, k == VK_F64 ? W64 : W32, dst, dst, REG_SCR0));
		else
			emit_word(fc->m, enc_dab(OP_EQ, W64, dst, dst, REG_SCR0));
		return VK_INT;
	}

	if (sym_is_cl(op, "PLUSP")) {
		L ex = CAR(args);
		int k = compile_expr(fc, ex, dst, depth);
		emit_const64(fc->m, REG_SCR0, 0);
		if (k != VK_INT)
			emit_word(fc->m, enc_dab(OP_FLT, k == VK_F64 ? W64 : W32, dst, REG_SCR0, dst));
		else if (query_int_signedness(fc, ex, 0) == 0)
			emit_word(fc->m, enc_dab(OP_NE, W64, dst, dst, REG_SCR0));
		else
			emit_word(fc->m, enc_dab(OP_LTS, W64, dst, REG_SCR0, dst));
		return VK_INT;
	}

	if (sym_is_cl(op, "MINUSP")) {
		L ex = CAR(args);
		int k = compile_expr(fc, ex, dst, depth);
		if (k != VK_INT) {
			emit_const64(fc->m, REG_SCR0, 0);
			emit_word(fc->m, enc_dab(OP_FLT, k == VK_F64 ? W64 : W32, dst, dst, REG_SCR0));
		} else if (query_int_signedness(fc, ex, 0) == 0) {
			emit_const64(fc->m, dst, 0);
		} else {
			emit_const64(fc->m, REG_SCR0, 0);
			emit_word(fc->m, enc_dab(OP_LTS, W64, dst, dst, REG_SCR0));
		}
		return VK_INT;
	}

	if (sym_is_cl(op, "ABS")) {
		L ex = CAR(args);
		int k = compile_expr(fc, ex, dst, depth);
		if (k == VK_F32) {
			emit_const64(fc->m, REG_SCR0, 0x7FFFFFFFULL);
			emit_word(fc->m, enc_dab(OP_AND, W32, dst, dst, REG_SCR0));
			return VK_F32;
		}
		if (k == VK_F64) {
			emit_const64(fc->m, REG_SCR0, 0x7FFFFFFFFFFFFFFFULL);
			emit_word(fc->m, enc_dab(OP_AND, W64, dst, dst, REG_SCR0));
			return VK_F64;
		}
		if (query_int_signedness(fc, ex, 0) == 0)
			return VK_INT;
		{
			int lbl_pos = new_label(fc);
			emit_const64(fc->m, REG_SCR0, 0);
			emit_word(fc->m, enc_dab(OP_LTS, W64, REG_SCR1, dst, REG_SCR0));
			emit_branch(fc, OP_BZ, REG_SCR1, lbl_pos);
			emit_word(fc->m, enc_dab(OP_SUB, W64, dst, REG_SCR0, dst));
			bind_label(fc, lbl_pos);
		}
		return VK_INT;
	}

	if (sym_is_cl(op, "MIN") || sym_is_cl(op, "MAX")) {
		int is_min = sym_is_cl(op, "MIN");
		int n = list_length(args);
		int r_acc = temp_reg(depth, form);
		int r_rhs = temp_reg(depth + 1, form);
		int acc_k, acc_bits = 64, acc_sgn;
		L p;
		if (n < 1)
			ctil_error(form, "cbc: %s requires at least 1 argument", SYM_NAME(op));
		acc_k = compile_expr(fc, CAR(args), r_acc, depth);
		acc_sgn = (acc_k == VK_INT) ? query_int_info(fc, CAR(args), 0, &acc_bits) : -1;
		for (p = CDR(args); CONSP(p); p = CDR(p)) {
			int lbl_keep = new_label(fc);
			int rhs_k = compile_expr(fc, CAR(p), r_rhs, depth + 1);
			if (acc_k != VK_INT || rhs_k != VK_INT) {
				int kf = (acc_k == VK_F64 || rhs_k == VK_F64) ? VK_F64 : VK_F32;
				int w = (kf == VK_F64) ? W64 : W32;
				emit_coerce_val_signed(fc->m, r_acc, acc_k, kf, acc_k == VK_INT && acc_sgn == 0);
				emit_coerce_val_expr(fc, CAR(p), r_rhs, rhs_k, kf);
				acc_k = kf;
				acc_sgn = -1;
				if (is_min)
					emit_word(fc->m, enc_dab(OP_FLT, w, REG_SCR0, r_rhs, r_acc));
				else
					emit_word(fc->m, enc_dab(OP_FLT, w, REG_SCR0, r_acc, r_rhs));
			} else {
				int rhs_bits = 64;
				int rhs_sgn = query_int_info(fc, CAR(p), 0, &rhs_bits);
				int lt_op = OP_LTS;
				if (acc_sgn == 0 && rhs_sgn == 0) {
					lt_op = OP_LTU;
					if (rhs_bits > acc_bits)
						acc_bits = rhs_bits;
				} else if ((acc_sgn == 0 && acc_bits >= 64) || (rhs_sgn == 0 && rhs_bits >= 64)) {
					ctil_error(form,
						   "cbc: %s mixes an unsigned 64-bit operand with a %s operand; "
						   "declare both operands' types explicitly or convert to a common sign",
						   SYM_NAME(op),
						   (acc_sgn == 1 || rhs_sgn == 1) ? "signed" : "unknown-signedness");
				} else {
					acc_sgn = (acc_sgn == 1 || rhs_sgn == 1) ? 1 : -1;
					acc_bits = 64;
				}
				if (is_min)
					emit_word(fc->m, enc_dab(lt_op, W64, REG_SCR0, r_rhs, r_acc));
				else
					emit_word(fc->m, enc_dab(lt_op, W64, REG_SCR0, r_acc, r_rhs));
			}
			emit_branch(fc, OP_BZ, REG_SCR0, lbl_keep);
			emit_mov(fc->m, r_acc, r_rhs);
			bind_label(fc, lbl_keep);
		}
		emit_mov(fc->m, dst, r_acc);
		return acc_k;
	}

	/* ---- Struct & array primitives ---- */

	if (sym_is_cl(op, "%STRUCT-REF")) {
		L tsym, idxf;
		if (list_length(args) != 3)
			ctil_error(form, "cbc: %%STRUCT-REF requires 3 arguments");
		tsym = nth(1, args);
		idxf = nth(2, args);
		if (CONSP(tsym) && CAR(tsym) == S_QUOTE && CONSP(CDR(tsym)))
			tsym = CAR(CDR(tsym));
		if (!SYMBOLP(tsym) || !INTP(idxf))
			ctil_error(form, "cbc: malformed %%STRUCT-REF");
		return emit_struct_ref(fc, nth(0, args), tsym, (int)iv_lo(INT_IV(idxf)), dst, depth, form);
	}

	if (sym_is_cl(op, "%STRUCT-SET")) {
		L tsym, idxf;
		if (list_length(args) != 4)
			ctil_error(form, "cbc: %%STRUCT-SET requires 4 arguments");
		tsym = nth(1, args);
		idxf = nth(2, args);
		if (CONSP(tsym) && CAR(tsym) == S_QUOTE && CONSP(CDR(tsym)))
			tsym = CAR(CDR(tsym));
		if (!SYMBOLP(tsym) || !INTP(idxf))
			ctil_error(form, "cbc: malformed %%STRUCT-SET");
		return emit_struct_set(fc, nth(0, args), tsym, (int)iv_lo(INT_IV(idxf)), nth(3, args), dst, depth, form);
	}

	if (sym_is_cl(op, "MAKE-ARRAY")) {
		emit_make_array(fc, args, dst, depth, form, NULL, NULL, NULL, NULL);
		return VK_INT;
	}

	if (sym_is_cl(op, "CHAR-CODE") || sym_is_cl(op, "CODE-CHAR")) {
		if (list_length(args) != 1)
			ctil_error(form, "cbc: %s requires 1 argument", SYM_NAME(op));
		compile_expr(fc, CAR(args), dst, depth);
		return VK_INT;
	}

	if (sym_is_cl(op, "CHAR") || sym_is_cl(op, "SCHAR")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: %s requires 2 arguments", SYM_NAME(op));
		return emit_array_load(fc, CAR(args), CAR(CDR(args)), dst, depth, form, 1);
	}

	if (sym_is_cl(op, "AREF") || sym_is_cl(op, "SVREF") || sym_is_cl(op, "%AREF")) {
		if (list_length(args) != 2)
			ctil_error(form, "cbc: 1D %s requires 2 arguments", SYM_NAME(op));
		return emit_array_load(fc, CAR(args), CAR(CDR(args)), dst, depth, form, 0);
	}

	if (sym_is_cl(op, "%SET-AREF") || sym_is_cl(op, "%SET-SVREF")) {
		if (list_length(args) != 3)
			ctil_error(form, "cbc: %s requires 3 arguments", SYM_NAME(op));
		return emit_array_store(fc, nth(0, args), nth(1, args), nth(2, args), dst, depth, form, 0);
	}

	if (sym_is_cl(op, "FUNCALL")) {
		/* Handle (funcall #'(setf aref/svref/char/schar/struct-acc) val ...) from SETF expansion */
		L target;
		if (!CONSP(args))
			ctil_error(form, "cbc: FUNCALL requires a function argument");
		target = CAR(args);
		if (CONSP(target) && CAR(target) == S_FUNCTION && CONSP(CDR(target))) {
			L fnref = CAR(CDR(target));
			if (CONSP(fnref) && sym_is_cl(CAR(fnref), "SETF") && CONSP(CDR(fnref))) {
				L acc = CAR(CDR(fnref));
				if ((sym_is_cl(acc, "AREF") || sym_is_cl(acc, "SVREF")) &&
				    list_length(CDR(args)) == 3) {
					L val = nth(1, args);
					L arr = nth(2, args);
					L idx = nth(3, args);
					return emit_array_store(fc, arr, idx, val, dst, depth, form, 0);
				}
				if ((sym_is_cl(acc, "CHAR") || sym_is_cl(acc, "SCHAR")) &&
				    list_length(CDR(args)) == 3) {
					L val = nth(1, args);
					L arr = nth(2, args);
					L idx = nth(3, args);
					return emit_array_store(fc, arr, idx, val, dst, depth, form, 1);
				}
				{
					L tsym = NIL;
					int slot_idx = -1, is_set = 0;
					if (list_length(CDR(args)) == 2 &&
					    fn_is_struct_accessor(acc, &tsym, &slot_idx, &is_set) && !is_set) {
						L val = nth(1, args);
						L obj = nth(2, args);
						return emit_struct_set(fc, obj, tsym, slot_idx, val, dst, depth, form);
					}
				}
			} else if (SYMBOLP(fnref)) {
				/* Direct (funcall #'name args...) */
				cbc_local_fn *lf = find_local_fn(fc, fnref);
				if (lf) {
					int fi = lf->fn_idx;
					emit_call_common(fc, 0, fi, fc->m->fns[fi].min_args, fc->m->fns[fi].nargs,
							 fc->m->fns[fi].nopt > 0, CDR(args), dst, depth, form);
					return take_ret_kind(fc->m, fi);
				}
				{
					L hentry = lookup_defhost(fnref);
					if (hentry != ABSENT) {
						int hi = find_or_add_host(fc->m, fnref, hentry, form);
						emit_call_common(fc, 1, hi, fc->m->hosts[hi].nargs, fc->m->hosts[hi].nargs,
								 0, CDR(args), dst, depth, form);
						return parse_float_type_spec(nth(2, hentry));
					}
				}
				if ((SYM_FLAGS(fnref) & SF_FBOUND) && KIND(SYM_FN(fnref)) == K_FN) {
					int fi = find_or_add_fn(fc->m, fnref, NULL, 0);
					emit_call_common(fc, 0, fi, fc->m->fns[fi].min_args, fc->m->fns[fi].nargs,
							 fc->m->fns[fi].nopt > 0, CDR(args), dst, depth, form);
					return take_ret_kind(fc->m, fi);
				}
			}
		}
		/* General indirect function pointer call via OP_CALLR */
		emit_call_indirect(fc, target, CDR(args), dst, depth, form);
		return VK_INT;
	}

	if (sym_is_cl(op, "LENGTH") || sym_is_cl(op, "ARRAY-TOTAL-SIZE") || sym_is_cl(op, "ARRAY-DIMENSION")) {
		int eb = 8, es = 1, evk = VK_INT, has_len = 0;
		size_t alen = 0;
		int expected = sym_is_cl(op, "ARRAY-DIMENSION") ? 2 : 1;
		if (list_length(args) != expected)
			ctil_error(form, "cbc: %s requires %d argument(s)", SYM_NAME(op), expected);
		query_array_info(fc, CAR(args), &eb, &es, &alen, &has_len, &evk);
		if (!has_len)
			ctil_error(form, "cbc: %s requires an array or string with statically known size", SYM_NAME(op));
		emit_const64(fc->m, dst, (uint64_t)alen);
		return VK_INT;
	}

	/* ---- Struct accessors & constructors (inline via CBC ld/st) ---- */
	{
		L tsym = NIL, make_form = NIL;
		int slot_idx = -1, is_set = 0;
		if (list_length(args) == 1 && fn_is_struct_accessor(op, &tsym, &slot_idx, &is_set) && !is_set)
			return emit_struct_ref(fc, CAR(args), tsym, slot_idx, dst, depth, form);
		if (fn_is_struct_ctor(op, &tsym, &make_form)) {
			emit_make_struct(fc, tsym, op, make_form, args, dst, depth, form);
			return VK_INT;
		}
	}

	/* ---- Host calls (defhost -> hcall K) ---- */
	{
		L hentry = lookup_defhost(op);
		if (hentry != ABSENT) {
			int hi = find_or_add_host(fc->m, op, hentry, form);
			emit_call_common(fc, 1, hi, fc->m->hosts[hi].nargs, fc->m->hosts[hi].nargs,
					 0, args, dst, depth, form);
			return parse_float_type_spec(nth(2, hentry));
		}
	}

	/* ---- User function calls ---- */
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		int fi = find_or_add_fn(fc->m, op, NULL, 0);
		emit_call_common(fc, 0, fi, fc->m->fns[fi].min_args, fc->m->fns[fi].nargs,
				 fc->m->fns[fi].nopt > 0, args, dst, depth, form);
		return take_ret_kind(fc->m, fi);
	}

	ctil_error(form, "cbc: unsupported form or undefined function %s", SYM_NAME(op));
	return VK_INT;
}

/* ---- Function compilation ----------------------------------------------- */

static void compile_function(cbc_mod *m, int fn_idx)
{
	cbc_fn *f = &m->fns[fn_idx];
	cbc_fn_ctx fc;
	L saved_pkg = code_pkg;
	L decls = NIL;
	L params, raw_body, pkg, body, p;
	int i, ret_vk, blk_ret_vk = -1;
	size_t pro_li_idx;
	int epilogue_lbl;
	int32_t aligned_frame;

	memset(&fc, 0, sizeof fc);
	fc.m = m;
	fc.fn_sym = f->sym;
	fc.fenv = f->is_local_fn ? f->fenv_override : FN_FENV(f->fn);
	fc.frame_size = LOCAL_BASE;

	if (f->ninit_local_fns > 0 && f->init_local_fns) {
		fc.cap_local_fns = f->ninit_local_fns;
		fc.nlocal_fns = f->ninit_local_fns;
		fc.local_fns = xrealloc(NULL, (size_t)fc.cap_local_fns * sizeof(cbc_local_fn));
		memcpy(fc.local_fns, f->init_local_fns, (size_t)fc.nlocal_fns * sizeof(cbc_local_fn));
	}

	params = f->is_local_fn ? f->params_override : FN_PARAMS(f->fn);
	raw_body = f->is_local_fn ? f->body_override : FN_BODY(f->fn);
	pkg = f->is_local_fn ? f->pkg_override : FN_PKG(f->fn);

	if (pkg != ABSENT)
		code_pkg = pkg;

	f->word_idx = m->ncode;

	/* Prologue:
	 *   li r253, -frame_size    (patched after body)
	 *   add64 r255, r255, r253
	 *   st64 r254, 0(r255)
	 */
	pro_li_idx = emit_word(m, enc_di(OP_LI, REG_FP_SCR, 0));
	emit_word(m, enc_dab(OP_ADD, W64, REG_SP, REG_SP, REG_FP_SCR));
	emit_word(m, enc_iab(OP_ST, W64, 0, REG_SP, REG_LR));

	body = parse_body(raw_body, &decls, NULL);

	if (f->nopt == 0) {
		/* Spill incoming arguments r0..r(nargs-1) to frame slots */
		for (i = 0, p = params; i < f->nargs; i++, p = CDR(p)) {
			L psym = CAR(p);
			int32_t off = frame_alloc(&fc, 8, 8);
			if (!SYMBOLP(psym))
				ctil_error(f->is_local_fn ? params : f->fn, "cbc: non-symbol parameter in %s",
					   (f->sym != NIL && SYMBOLP(f->sym)) ? SYM_NAME(f->sym) : "lambda");
			emit_frame_st(m, i, off);
			push_local(&fc, psym, off);
		}
		apply_type_decls(&fc, decls, 0);
	} else {
		int fn_min_args = f->min_args;
		int fn_nopt = f->nopt;
		int fn_nargs = f->nargs;
		int32_t argc_off = frame_alloc(&fc, 8, 8);
		int32_t arg_offs[MAX_CALL_ARGS];
		int opt_idx;

		emit_frame_st(m, REG_ARGC, argc_off);
		/* Spill all incoming argument registers before evaluating any default expression */
		for (i = 0; i < fn_nargs; i++) {
			arg_offs[i] = frame_alloc(&fc, 8, 8);
			emit_frame_st(m, i, arg_offs[i]);
		}
		for (i = 0, p = params; i < fn_min_args; i++, p = CDR(p))
			push_local(&fc, CAR(p), arg_offs[i]);
		apply_type_decls(&fc, decls, 0);

		if (CONSP(p) && CAR(p) == S_OPTIONAL)
			p = CDR(p);

		for (opt_idx = 0; opt_idx < fn_nopt && CONSP(p); opt_idx++, p = CDR(p)) {
			L item = CAR(p);
			L psym, init_expr = NIL, sup_sym = NIL;
			int32_t val_off = arg_offs[fn_min_args + opt_idx];
			int32_t sup_off = 0;
			int lbl_supplied = new_label(&fc);
			int lbl_done = new_label(&fc);
			int dvk;
			cbc_local *loc;

			if (SYMBOLP(item)) {
				psym = item;
			} else {
				int olen = list_length(item);
				psym = CAR(item);
				if (olen >= 2)
					init_expr = nth(1, item);
				if (olen >= 3)
					sup_sym = nth(2, item);
			}
			if (sup_sym != NIL)
				sup_off = frame_alloc(&fc, 8, 8);

			emit_frame_ld(m, REG_SCR0, argc_off);
			emit_const64(m, REG_SCR1, (uint64_t)(fn_min_args + opt_idx));
			emit_word(m, enc_dab(OP_LTU, W64, REG_SCR2, REG_SCR1, REG_SCR0));
			emit_branch(&fc, OP_BNZ, REG_SCR2, lbl_supplied);

			dvk = compile_expr(&fc, init_expr, REG_TEMP_BASE, 0);
			emit_frame_st(m, REG_TEMP_BASE, val_off);
			if (sup_sym != NIL) {
				emit_const64(m, REG_SCR0, 0);
				emit_frame_st(m, REG_SCR0, sup_off);
			}
			emit_branch(&fc, OP_BR, 0, lbl_done);

			bind_label(&fc, lbl_supplied);
			if (sup_sym != NIL) {
				emit_const64(m, REG_SCR0, 1);
				emit_frame_st(m, REG_SCR0, sup_off);
			}
			bind_label(&fc, lbl_done);

			loc = push_local(&fc, psym, val_off);
			if (dvk != VK_INT)
				loc->val_kind = dvk;
			{
				L st = query_struct_type(&fc, init_expr);
				if (st != NIL)
					loc->struct_type = st;
			}
			if (sup_sym != NIL)
				push_local(&fc, sup_sym, sup_off);
			apply_type_decls(&fc, decls, 0);
		}
	}

	/* Implicit (block <fn_sym> ...) around named function body */
	epilogue_lbl = new_label(&fc);
	if (fc.fn_sym != NIL && SYMBOLP(fc.fn_sym)) {
		fc.cap_blocks = 16;
		fc.blocks = xrealloc(NULL, (size_t)fc.cap_blocks * sizeof(cbc_block));
		fc.blocks[0].name = fc.fn_sym;
		fc.blocks[0].end_lbl = epilogue_lbl;
		fc.blocks[0].dst_reg = 0; /* return value in r0 */
		fc.blocks[0].ret_vk = -1;
		fc.nblocks = 1;
	}

	ret_vk = compile_progn(&fc, body, 0, 0);
	if (fc.nblocks > 0)
		blk_ret_vk = fc.blocks[0].ret_vk;
	if (ret_vk == VK_INT && blk_ret_vk > VK_INT)
		ret_vk = blk_ret_vk;
	m->fns[fn_idx].ret_kind = ret_vk;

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

	m->fns[fn_idx].compiled = 1;
	code_pkg = saved_pkg;

	free(fc.locals);
	free(fc.local_fns);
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

static void cbc_mod_free(cbc_mod *m)
{
	int fi;
	size_t i;
	for (fi = 0; fi < m->nfns; fi++) {
		free(m->fns[fi].cname);
		free(m->fns[fi].init_local_fns);
	}
	free(m->fns);
	free(m->globs);
	for (fi = 0; fi < m->nstructs; fi++)
		free(m->structs[fi].fields);
	free(m->structs);
	free(m->tls_data);
	for (fi = 0; fi < m->nhosts; fi++) {
		free(m->hosts[fi].cname);
		free(m->hosts[fi].sig);
	}
	free(m->hosts);
	free(m->crelocs);
	free(m->drelocs);
	free(m->frelocs);
	free(m->dfrelocs);
	free(m->dprelocs);
	for (i = 0; i < m->nsyms; i++) {
		free(m->syms[i].name);
		free(m->syms[i].sig);
	}
	free(m->syms);
	free(m->code);
	free(m->data);
}

void lower_program_cbc(FILE *out, const char *resolutes, int native_mode)
{
	cbc_mod m;
	L entries, e;
	int main_idx, has_stub;
	int *seed = NULL;
	int nseed = 0, round;
	int fi;
	size_t i;
	uint64_t data_base, host_table_addr = 0;
	uint64_t tls_size = 0, tls_init_addr = 0, tls_init_size = 0;
	uint64_t pad_words = 0, data_words = 0, total_words = 0;
	uint64_t entry_addr = 0;
	uint64_t flags = native_mode ? 3ULL : 0ULL;
	uint64_t img_base = native_mode ? 0x10000000ULL : CBC_BASE;

	(void)resolutes;
	/* A caller compiled before its callee (a later function, or one of a cycle) guesses the callee's
	 * return kind: compile the module again, seeded with what each one ended with, until every call was
	 * compiled with it */
	for (round = 0;; round++) {
		int wrong = 0;
		memset(&m, 0, sizeof m);
		m.native_mode = native_mode;
		m.seed = seed;
		m.nseed = nseed;
		main_idx = -1;
		has_stub = 0;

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

		/* Emit _start stub (call main; halt) if main accepts 0 args */
		if (main_idx >= 0 && m.fns[main_idx].min_args == 0) {
			has_stub = 1;
			if (m.fns[main_idx].nopt > 0)
				emit_const64(&m, REG_ARGC, 0);
			emit_call_fn(&m, main_idx);
			emit_word(&m, enc_none(OP_HALT));
		}

		/* Compile all reachable functions */
		for (fi = 0; fi < m.nfns; fi++)
			compile_function(&m, fi);

		for (fi = 0; fi < m.nfns; fi++)
			if (m.fns[fi].taken & ~(1u << m.fns[fi].ret_kind))
				wrong = fi + 1;
		if (!wrong)
			break;
		if (round == 32)
			ctil_error(m.fns[wrong - 1].fn, "cbc: the return kind of %s does not settle",
				   SYMBOLP(m.fns[wrong - 1].sym) ? SYM_NAME(m.fns[wrong - 1].sym) : "lambda");
		seed = xrealloc(seed, (size_t)m.nfns * sizeof *seed);
		nseed = m.nfns;
		for (fi = 0; fi < m.nfns; fi++)
			seed[fi] = m.fns[fi].ret_kind;
		cbc_mod_free(&m);
	}
	free(seed);

	/* Compute data_base (page-aligned in native_mode, contiguous otherwise) */
	if (native_mode) {
		uint64_t code_end = img_base + (uint64_t)m.ncode * 8ULL;
		data_base = (code_end + 4095ULL) & ~4095ULL;
		pad_words = (data_base - code_end) / 8ULL;
	} else {
		data_base = img_base + (uint64_t)m.ncode * 8ULL;
		pad_words = 0;
	}

	/* Patch data/TLS function-pointer and nested-struct pointer relocations (before TLS copy) */
	for (i = 0; i < m.ndfrelocs; i++) {
		uint64_t faddr = img_base + (uint64_t)m.fns[m.dfrelocs[i].fn_idx].word_idx * 8ULL;
		seg_put_le(&m, m.dfrelocs[i].is_tls, m.dfrelocs[i].data_off, faddr, 8);
	}
	for (i = 0; i < m.ndprelocs; i++) {
		uint64_t taddr = data_base + m.dprelocs[i].target_off;
		seg_put_le(&m, m.dprelocs[i].is_tls, m.dprelocs[i].data_off, taddr, 8);
	}

	/* Emit TLS initial image into data segment (define-tls -> r252 + offset) */
	if (m.ntls > 0) {
		uint64_t tls_data_off;
		tls_size = (uint64_t)((m.ntls + 7) & ~(size_t)7);
		tls_data_off = data_alloc(&m, (size_t)tls_size, 8);
		memcpy(m.data + tls_data_off, m.tls_data, m.ntls);
		tls_init_addr = data_base + tls_data_off;
		tls_init_size = tls_size;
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

	/* Patch function address relocations (#'fn / (function fn)) */
	for (i = 0; i < m.nfrelocs; i++) {
		size_t widx = m.frelocs[i].word_idx;
		int rd = m.frelocs[i].rd;
		uint64_t faddr = img_base + (uint64_t)m.fns[m.frelocs[i].fn_idx].word_idx * 8ULL;
		m.code[widx] = enc_di(OP_LI, rd, (int32_t)(uint32_t)faddr);
		m.code[widx + 1] = enc_di(OP_LIH, rd, (int32_t)(uint32_t)(faddr >> 32));
	}

	/* Build symbol table */
	if (has_stub)
		add_sym(&m, img_base, 1, "__xcc_start", "i:");
	for (fi = 0; fi < m.nfns; fi++) {
		uint64_t faddr = img_base + (uint64_t)m.fns[fi].word_idx * 8ULL;
		char sigbuf[16];
		int a;
		sigbuf[0] = 'i';
		sigbuf[1] = ':';
		for (a = 0; a < m.fns[fi].nargs; a++)
			sigbuf[2 + a] = 'i';
		sigbuf[2 + m.fns[fi].nargs] = '\0';
		if (m.fns[fi].is_entry) {
			add_sym(&m, faddr, 1, m.fns[fi].cname, sigbuf);
		} else if (m.fns[fi].cname) {
			add_sym(&m, faddr, 3, m.fns[fi].cname, sigbuf);
		} else {
			char *nm = mangle_cname("fn", m.fns[fi].sym);
			add_sym(&m, faddr, 3, nm, sigbuf);
			free(nm);
		}
	}

	/* Entry address */
	if (has_stub)
		entry_addr = img_base;
	else if (main_idx >= 0 && !native_mode)
		entry_addr = img_base + (uint64_t)m.fns[main_idx].word_idx * 8ULL;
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
		write_le64(out, img_base);             /* 1: base */
		write_le64(out, entry_addr);           /* 2: entry */
		write_le64(out, total_words);          /* 3: img_nword */
		write_le64(out, flags);                /* 4: flags */
		write_le64(out, tls_size);             /* 5: tls_size */
		write_le64(out, tls_init_addr);        /* 6: tls_init */
		write_le64(out, tls_init_size);        /* 7: tls_init_size */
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

	cbc_mod_free(&m);
}
