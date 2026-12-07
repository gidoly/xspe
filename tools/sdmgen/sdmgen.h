/* SPDX-License-Identifier: GPL-3.0-or-later */
/* sdmgen: the x86-64 description (the Lisp of src/isa/x86/gen) from the Intel SDM, Volume 2.

   pages.c cuts the instruction pages out of `pdftotext -layout` text, with the override pages (the .sdm files of tools/sdmgen/sdm)
   in place of what the manual gets wrong; code.c parses an Operation section's pseudocode; forms.c reads each opcode
   table row into an instruction form (encoding and operands); lisp.c transliterates the pseudocode of each form into
   the core vocabulary (docs/lisp.md) and writes the defx86 forms (src/isa/x86/README.md).

   pages.c and code.c are ported from ScarletNX's tools/sailgen (sdm.c, sdm_code.c; GPL-3.0-or-later, same author),
   which ported vibe86's tools/sdm/extract.py and tools/ucc/sdm.py. */
#ifndef XSPE_SDMGEN_H
#define XSPE_SDMGEN_H

#include <stddef.h>
#include <stdio.h>

typedef unsigned long long XU64;

/* the mode the forms are read for: 64 (64-bit mode, src/isa/x86) or 32 (protected mode with 32-bit code and stack
   segments, a flat IA-32 program: src/isa/i386); main.c's --mode */
extern int sd_mode;

/* ---- util.c ---- */
void* sd_alloc(size_t size);
char* sd_read(const char* path, size_t* size);
char* sd_dup(const char* s);
char* sd_dupn(const char* s, size_t n);

typedef struct {
    char* s;
    size_t n, cap;
} Buf;
void buf_add(Buf* b, const char* s, size_t n);
void buf_str(Buf* b, const char* s);
void buf_fmt(Buf* b, const char* fmt, ...)
#ifdef __GNUC__
    __attribute__((format(printf, 2, 3)))
#endif
    ;
/* writes b to path; 1 on failure */
int buf_write(const Buf* b, const char* path);

/* ---- pages.c: the instruction pages, as text ---- */

/* the pages of the pdftotext text at text_path, with the overrides applied, into out (the format pages.c describes);
   the manual's revision ("093US") into revision. 0 on success */
int sd_pages(const char* text_path, const char* const* overrides, int noverrides, Buf* out, char* revision,
             size_t revision_size);

/* the pages, parsed */
typedef struct {
    char* c[7]; /* opcode, instruction, op/en, 64-bit mode, compat/leg mode, CPUID flag, description */
} PRow;

typedef struct {
    char* open;
    char* op[6];
    int nop; /* the entries after the Op/En: a tuple type's column and the operands' */
} PEnc;

typedef struct {
    char* title;
    char* name; /* before the dash */
    PRow* rows;
    unsigned nrows;
    PEnc* enc;
    unsigned nenc;
    char* operation;
    char* flags;
    int overridden; /* the page has an override's section */
    int sig;        /* its override says '@signed': lanes of 8 bits and more read as signed integers */
} Page;

typedef struct {
    Page* pages;
    unsigned npages;
} Pages;

void sd_read_pages(const char* text, Pages* out);

/* ---- code.c: the pseudocode's syntax tree ---- */

enum {
    X_NONE,
    /* expressions */
    X_NUM,   /* value; width: the digits' width for a hexadecimal or binary literal (0: an integer) */
    X_NAME,  /* text: a name, dotted as the manual dots them */
    X_BIN,   /* text: the operator; a, b */
    X_UN,    /* text: - or NOT; a */
    X_CALL,  /* text: the function; a: the first argument (a list by next) */
    X_SLICE, /* a[b:c] */
    X_INDEX, /* a[b] */
    X_TERN,  /* a ? b : c */
    X_PROSE, /* text: what isn't an expression, as words */
    /* statements: a list each, by next */
    X_ASSIGN, /* a := b */
    X_IF,     /* IF a THEN b ELSE c (c 0: none) */
    X_WHILE,  /* WHILE a DO b OD */
    X_FOR,    /* FOR text := a TO/DOWNTO b DO c (down) */
    X_RAISE,  /* #text(a) */
    X_DO,     /* a call or prose as a statement: a */
    X_CASE,   /* CASE a OF arms (b: the first X_ARM) ESAC */
    X_ARM     /* a: the label (0: DEFAULT); b: the statements */
};

typedef struct {
    unsigned char kind;
    unsigned char down;  /* X_FOR: DOWNTO */
    unsigned char sign;  /* X_BIN '/' or '*': 1 signed, 2 unsigned, as the line's comment says; 0 unsaid */
    unsigned char repeat; /* a statement after a '(* Repeat ... *)' comment (the manual's ellipsis) */
    unsigned short width;
    const char* text;
    unsigned a, b, c;
    unsigned next;
    unsigned line;
    XU64 value;
} XNode;

typedef struct {
    XNode* nodes;
    unsigned count, cap;
    char** names;
    unsigned nnames, names_cap;
    const char* error;
    unsigned error_line;
} XCode;

unsigned x_parse(XCode* code, const char* text);
void x_code_free(XCode* code);
void x_dump(const XCode* code, unsigned first, int depth, FILE* f);

/* ---- forms.c: the forms of the opcode tables ---- */

enum { CL_NONE, CL_GPR, CL_VEC, CL_IMM, CL_REL, CL_MEM, CL_ONE, CL_SREG, CL_PORT };
enum { R_NONE, R_REG, R_RM, R_VVVV, R_IMM, R_OPREG, R_FIXED, R_IS4, R_MOFFS };

typedef struct {
    char name[16];   /* the Lisp local: dest, src, src1... */
    char text[24];   /* the manual's spelling: r/m64, xmm2/m128 */
    int cls;         /* CL_* */
    int width;       /* bits of the value (an xmm 128, a ymm 256, an immediate its own) */
    int mem;         /* r/m: the memory operand's width, 0 register only; CL_MEM: memory only */
    int regonly;     /* a register only (no memory) */
    int role;        /* R_* */
    int fixed;       /* R_FIXED: the register (0 RAX, 1 RCX; a vector 0 for <XMM0>) */
    int read, write;
    int sext;        /* an immediate sign extended to this width (0: none) */
} Opnd;

typedef struct {
    const Page* page;
    const PRow* row;
    char mnem[24];
    char text[96];  /* the instruction column (an EVEX form's without its mask, its {er} the rounding it fixes) */
    char name[64];  /* the Lisp name */
    char opcode[64];
    char feature[40];
    char open[8];
    int nops;
    Opnd op[5];
    int opsize; /* the operand size: GPR forms, 8 16 32 64; 0 for none */
    int vlen;   /* a vector form's length: 128, 256; 0 none */
    /* the encoding; an EVEX form (AVX-512, Vol. 2A, 2.7) sets vex too (its pp, map, W and LIG are VEX's) */
    int vex, vex_l, vex_pp, vex_map, vex_w, vex_wig, vex_lig;
    int evex;
    int rc; /* an EVEX form's embedded rounding (EVEX.b = 1, EVEX.RC: 0 RN, 1 RD, 2 RU, 3 RZ), -1 none */
    int p66, prep; /* 66; F3 = 1, F2 = 2 */
    int rex_w;
    int map;       /* 0 one-byte, 1 0F, 2 0F38, 3 0F3A */
    int opc;       /* the opcode byte */
    int extra;     /* a fixed byte after it (0F 01 D0's D0), -1 none */
    int modrm;     /* -1 none, 8 /r, 0-7 /digit */
    int plus_r;
    int imm_bytes, imm2_bytes; /* the immediates (ENTER's iw ib) */
    int cc;        /* -1, or the condition in the opcode's low nibble */
    char cond[96]; /* that condition, from the row's description ("CF=0 and ZF=0") */
    const char* unread; /* why the semantics isn't read, NULL where it is */
} Form;

typedef struct {
    Form* forms;
    unsigned n, cap;
    /* rows not taken: why, and the row */
    struct Skip {
        const Page* page;
        const PRow* row;
        const char* why;
    } * skips;
    unsigned nskips, skips_cap;
} Forms;

void sd_forms(const Pages* pages, Forms* out);

/* ---- lisp.c ---- */

/* the semantics of form f as a Lisp body into out; NULL, or why it can't be read (the body then unwritten) */
const char* sd_semantics(Form* f, Buf* out, Buf* attrs);
void sd_set_pages(const Pages* p); /* the pages whose procedures any page may call */

#endif
