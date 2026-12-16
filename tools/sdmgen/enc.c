/* SPDX-License-Identifier: GPL-3.0-or-later */
/* sdmgen's encoding word of a form: src/isa/x86/defx86.lisp's X86-ENCODING in C, the 60 bits of its fields
   (*X86-ENC-FIELDS*) read from the opcode column and the operands, as that function reads them. main.c writes the
   word into the form's DEFINSN, and the ISA's definer (defx86.lisp, X86-DEFINSN-OPTIONS) checks it against the
   Lisp's: a change to one that the other lacks stops the build. */
#include "sdmgen.h"
#include <ctype.h>
#include <string.h>

/* the fields: (name width position), as *X86-ENC-FIELDS* */
enum { E_OPC, E_MAP, E_P66, E_REP, E_REXW, E_VEX, E_VEXL, E_PP, E_VEXW, E_MODRM, E_PLUSR, E_IMM, E_IMM2, E_EXTRA,
       E_BYTE, E_RMMEM, E_RMREG, E_LIG, E_WIG, E_IS4, E_EVEX, E_EVEXB, E_RC, E_REGCLS, E_RMCLS, E_VVVVCLS, E_N };
static const int k_field[E_N][2] = {
    {8, 0},   {2, 8},   {1, 10},  {2, 11},  {1, 13},  {1, 14},  {1, 15},  {2, 16},  {1, 18},
    {4, 19},  {1, 23},  {4, 24},  {4, 28},  {9, 32},  {1, 41},  {1, 42},  {1, 43},  {1, 44},
    {1, 45},  {1, 46},  {1, 47},  {1, 48},  {2, 49},  {3, 51},  {3, 54},  {3, 57}};

static int hexd(char c) {
    return c >= '0' && c <= '9' ? c - '0' : c >= 'a' && c <= 'f' ? c - 'a' + 10 : c >= 'A' && c <= 'F' ? c - 'A' + 10 : -1;
}

/* X86-HEX-BYTE-P of the n characters at s */
static int hex_byte(const char* s, size_t n) { return n == 2 && hexd(s[0]) >= 0 && hexd(s[1]) >= 0; }

static int is(const char* w, size_t n, const char* s) { return strlen(s) == n && !strncmp(w, s, n); }

/* X86-CLASS-CODE of an operand class sdmgen writes: gpr 1, vec 2, sreg 5, none other */
static int class_code(int cls) { return cls == CL_GPR ? 1 : cls == CL_VEC ? 2 : cls == CL_SREG ? 5 : 0; }

static int fail(const Form* f, const char* what, const char* w, size_t n) {
    fprintf(stderr, "sdmgen: %s %.*s in \"%s\" (%s)\n", what, (int)n, w, f->opcode, f->name);
    return 1;
}

/* the field (*X86-ENC-FIELDS*) parts of a VEX or EVEX word after its first dot */
static int vex_parts(const Form* f, const char* w, size_t n, unsigned v[E_N]) {
    size_t i = 0, start;
    while (i < n && w[i] != '.') ++i;
    while (i < n) {
        const char* p;
        size_t l;
        start = ++i;
        while (i < n && w[i] != '.') ++i;
        p = w + start;
        l = i - start;
        if (is(p, l, "LZ") || is(p, l, "L0") || is(p, l, "128")) v[E_VEXL] = 0;
        else if (is(p, l, "LIG") || is(p, l, "LLIG")) v[E_LIG] = 1;
        else if (is(p, l, "NP") || is(p, l, "W0")) {
        }
        else if (is(p, l, "L1") || is(p, l, "256")) v[E_VEXL] = 1;
        else if (is(p, l, "512")) v[E_RC] = 2;
        else if (is(p, l, "66")) v[E_PP] = 1;
        else if (is(p, l, "F3")) v[E_PP] = 2;
        else if (is(p, l, "F2")) v[E_PP] = 3;
        else if (is(p, l, "0F")) v[E_MAP] = 1;
        else if (is(p, l, "0F38")) v[E_MAP] = 2;
        else if (is(p, l, "0F3A")) v[E_MAP] = 3;
        else if (is(p, l, "W1")) v[E_VEXW] = 1;
        else if (is(p, l, "WIG")) v[E_WIG] = 1;
        else return fail(f, "VEX or EVEX field", p, l);
    }
    return 0;
}

int sd_encoding(const Form* f, int addr, XU64* out) {
    unsigned v[E_N] = {0};
    int bytes[16], nbytes = 0, imms[8], nimms = 0, vex = 0, plusr_set = 0, k, first = 0;
    const char* s = f->opcode;
    static const char* const rcs[4] = {"{rn-sae}", "{rd-sae}", "{ru-sae}", "{rz-sae}"};
    XU64 word = 0;
    while (*s) {
        const char* w;
        size_t n = 0;
        while (*s == ' ' || *s == ',') ++s;
        if (!*s) break;
        w = s;
        while (w[n] && w[n] != ' ' && w[n] != ',') ++n;
        s = w + n;
        if (is(w, n, "+") || is(w, n, "NP") || is(w, n, "NFx")) continue;
        if (is(w, n, "REX.W")) {
            v[E_REXW] = 1;
            continue;
        }
        for (k = 0; k < 4 && !is(w, n, rcs[k]); ++k) {
        }
        if (k < 4) { /* an EVEX form's embedded rounding: EVEX.b, EVEX.RC */
            v[E_EVEXB] = 1;
            v[E_RC] = (unsigned)k;
            continue;
        }
        if ((n > 4 && !strncmp(w, "VEX.", 4)) || (n > 5 && !strncmp(w, "EVEX.", 5))) {
            vex = 1;
            v[w[0] == 'E' ? E_EVEX : E_VEX] = 1;
            if (vex_parts(f, w, n, v)) return 1;
            continue;
        }
        if (n >= 2 && !strncmp(w, "/r", 2)) {
            v[E_MODRM] = 9;
            continue;
        }
        if (n == 2 && w[0] == '/' && w[1] >= '0' && w[1] <= '7') {
            v[E_MODRM] = (unsigned)(1 + w[1] - '0');
            continue;
        }
        if (is(w, n, "/is4")) {
            v[E_IS4] = 1;
            imms[nimms++] = 1;
            continue;
        }
        if (is(w, n, "ib") || is(w, n, "cb")) imms[nimms++] = 1;
        else if (is(w, n, "iw") || is(w, n, "cw")) imms[nimms++] = 2;
        else if (is(w, n, "id") || is(w, n, "cd")) imms[nimms++] = 4;
        else if (is(w, n, "io")) imms[nimms++] = 8;
        else if (is(w, n, "rb") || is(w, n, "rw") || is(w, n, "rd") || is(w, n, "ro")) v[E_PLUSR] = plusr_set = 1;
        else if (n >= 2 && hex_byte(w, 2)) {
            int b = hexd(w[0]) * 16 + hexd(w[1]), have = 1;
            const char* rest = w + 2;
            size_t rl = n - 2;
            if (rl == 0) {
            }
            /* an x87 register in the second byte, 'D8 C0+i': the ModRM byte's digit (b >> 3) & 7 */
            else if (is(rest, rl, "+i") && nbytes && bytes[nbytes - 1] >= 0xD8 && bytes[nbytes - 1] <= 0xDF &&
                     b >= 0xC0) {
                v[E_MODRM] = (unsigned)(1 + ((b >> 3) & 7));
                have = 0;
            }
            else if (rest[0] == '+') v[E_PLUSR] = plusr_set = 1;
            else if (is(rest, rl, "/r")) v[E_MODRM] = 9;
            else if (b == 0x0F && hex_byte(rest, rl)) { /* '0F38', the escape run together */
                bytes[nbytes++] = b;
                b = hexd(rest[0]) * 16 + hexd(rest[1]);
            }
            else return fail(f, "opcode word", w, n);
            if (!have) {
            }
            else if (!nbytes && !vex && (b == 0x66 || b == 0xF2 || b == 0xF3)) {
                if (b == 0x66) v[E_P66] = 1;
                else
                    v[E_REP] = b == 0xF3 ? 1 : 2;
            }
            else if (nbytes < 16)
                bytes[nbytes++] = b;
        }
        else return fail(f, "opcode word", w, n);
        if (nimms >= 7) return fail(f, "too many immediates", w, n);
    }
    for (k = 0; k < f->nops; ++k)
        if (f->op[k].role == R_MOFFS) imms[nimms++] = addr / 8;
    if (!vex && nbytes > 1 && bytes[0] == 0x0F) {
        first = 1;
        v[E_MAP] = 1;
        if (nbytes - first > 1 && (bytes[first] == 0x38 || bytes[first] == 0x3A)) v[E_MAP] = bytes[first++] == 0x38 ? 2 : 3;
    }
    if (first >= nbytes) return fail(f, "no opcode byte", "", 0);
    v[E_OPC] = (unsigned)bytes[first++];
    if (first < nbytes) v[E_EXTRA] = (unsigned)(256 + bytes[first]);
    v[E_IMM] = nimms > 0 ? (unsigned)imms[0] : 0;
    v[E_IMM2] = nimms > 1 ? (unsigned)imms[1] : 0;
    /* a 16-bit operand size is the 66 prefix, which the column leaves out */
    if (f->opsize == 16 && !vex && f->vlen == 0) v[E_P66] = 1;
    for (k = 0; k < f->nops; ++k) {
        const Opnd* o = &f->op[k];
        if (o->cls == CL_GPR && o->width == 8 && (o->role == R_REG || o->role == R_RM || o->role == R_OPREG))
            v[E_BYTE] = 1;
        if (o->role == R_REG) v[E_REGCLS] = (unsigned)class_code(o->cls);
        else if (o->role == R_RM || o->role == R_OPREG) v[E_RMCLS] = (unsigned)class_code(o->cls);
        else if (o->role == R_VVVV) v[E_VVVVCLS] = (unsigned)class_code(o->cls);
        if (o->role == R_RM) {
            if (o->cls == CL_MEM) v[E_RMMEM] = 1;
            if (!(o->cls == CL_MEM || o->mem)) v[E_RMREG] = 1;
            /* SETcc's rows say neither /r nor /digit (erratum E-16) */
            if (v[E_MODRM] == 0 && !plusr_set) v[E_MODRM] = 1;
        }
    }
    for (k = 0; k < E_N; ++k)
        word |= ((XU64)v[k] & ((1ull << k_field[k][0]) - 1)) << k_field[k][1];
    *out = word;
    return 0;
}
