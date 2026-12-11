/* SPDX-License-Identifier: GPL-3.0-or-later */
/* sailscaf.c - scaffolds of an ISA description from ScarletNX's Sail (docs/a64-from-sail.md).

   sailscaf --isa sm53 --decode sm53.decode --roots sm53.roots --enc ENC.lisp --stubs STUBS.lisp SAIL...

   The Sail of ScarletNX's GPU translator says, for each instruction, which bits of the word it reads (Field(lo, n),
   Dst(), RegA(), RegB(), Right(kind)) and what it does with them. The decode file gives each form's fixed opcode bits.
   sailscaf joins the two into:
     ENC   one (def<isa>enc name "encoding" :sail "execute_FN" :form k) per form: definsn's encoding string, with the
           fields the Sail reads under that form named, and the bits nothing reads as '.'. Generated, committed.
     STUBS one (def<isa> name ...) per form with the Sail as comments and (todo) as the body. A person copies a stub
           into the ISA's semantics, writes the body in the core vocabulary, and deletes (todo). Not loaded.
   It does not translate the semantics: the bodies are written by hand (src/isa/ppc is the style).

   Form() is a constant for each form (its place on the roots' op line), so an if on it keeps one branch, and a
   function the Sail defines is walked with its constant arguments bound. A field that overlaps one already named
   (or the opcode's fixed bits) stays unnamed, and the stub lists it as (bit-field insn lo n). */
#include "sailgen.h"
#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAXWORD 128
#define OPBITS 16 /* the decode file gives 16 bits: SM53's 63..48, SM86's 15..0 */

/* the ISA's shape (--width, --opcode-at, --guard): SM53 64, 48, 16; SM86 128, 0, 12 */
static int g_width = 64, g_opcode_at = 48, g_guard = 16;
/* SM86: an ALU instruction's operands A, B, C by the form at 9-11 (sm86_decode.c); --operands sm86 */
static int g_sm86;
/* A64 (--a64): the encodings come from the Sail's own decode clauses; the walk marks the functions it read */
static int g_a64;
static unsigned char* g_a64_seen;
/* AArch32 (--arm32): the names the walk does not follow, a roots file's "stop NAME" lines (ScarletNX's a32.roots:
   the names its generator knows itself), listed as primitives */
static char* g_stops[512];
static int g_stop_count;

typedef struct {
    int lo, n;
    char name[24];
} Field;

/* what the walk of one form found */
static struct {
    Field fields[64];
    int operands;  /* SM86: bit 0 A, 1 B, 2 C, 3 Second read */
    int modifiers; /* SM86: bit 0 + operand: its neg read; bit 4 + operand: its abs */
    int count;
    Field dropped[32]; /* overlaps: read with (bit-field insn lo n) */
    int dropped_count;
    unsigned prims[256]; /* the vals (no body) the form calls: the translator's primitives */
    int prim_count;
} g_walk;

/* constant bindings of the walk: names to values */
static struct {
    unsigned name;
    long long value;
    int known;
} g_env[256];
static int g_env_count;
static long long g_form;

static void add_field(int lo, int n, const char* name) {
    for (int i = 0; i < g_walk.count; ++i)
        if (g_walk.fields[i].lo == lo && g_walk.fields[i].n == n) return;
    if (g_walk.count >= 64) return;
    Field* f = &g_walk.fields[g_walk.count++];
    f->lo = lo;
    f->n = n;
    if (name)
        snprintf(f->name, sizeof f->name, "%s", name);
    else if (n == 1)
        snprintf(f->name, sizeof f->name, "b%d", lo);
    else
        snprintf(f->name, sizeof f->name, "f%dw%d", lo, n);
}

static void add_prim(unsigned name) {
    for (int i = 0; i < g_walk.prim_count; ++i)
        if (!strcmp(sg_str(g_walk.prims[i]), sg_str(name))) return;
    if (g_walk.prim_count < 256) g_walk.prims[g_walk.prim_count++] = name;
}

#define NODE(i) (g_parse.nodes[i])

static int is_call(unsigned n, const char* name) { return NODE(n).kind == N_CALL && !strcmp(sg_str(NODE(n).name), name); }

/* the constant value of an expression, if the walk knows it */
static int ceval(unsigned n, long long* v) {
    long long a, b;
    if (!n) return 0;
    switch (NODE(n).kind) {
    case N_NUM:
    case N_BITS:
    case N_BOOL:
        *v = (long long)NODE(n).value;
        return 1;
    case N_ID:
        for (int i = g_env_count - 1; i >= 0; --i)
            if (g_env[i].name && !strcmp(sg_str(g_env[i].name), sg_str(NODE(n).name))) {
                *v = g_env[i].value;
                return g_env[i].known;
            }
        /* SM86's operands (enum Operand = {A, B, C, Second}) as the constants 1000 to 1003 */
        if (g_sm86) {
            static const char* operand[4] = {"A", "B", "C", "Second"};
            for (int k = 0; k < 4; ++k)
                if (!strcmp(sg_str(NODE(n).name), operand[k])) return *v = 1000 + k, 1;
        }
        return 0;
    case N_TYPED:
        return ceval(NODE(n).a, v);
    case N_NOT:
        if (!ceval(NODE(n).a, &a)) return 0;
        *v = !a;
        return 1;
    case N_IF:
        if (!ceval(NODE(n).a, &a)) return 0;
        return ceval(a ? NODE(n).b : NODE(n).c, v);
    case N_CALL:
        if (is_call(n, "Form")) {
            *v = g_form;
            return 1;
        }
        return 0;
    case N_BINOP: {
        const char* op = sg_str(NODE(n).name);
        int ka = ceval(NODE(n).a, &a), kb = ceval(NODE(n).b, &b);
        /* & and | fold with one side known where it decides */
        if (!strcmp(op, "&") && ((ka && !a) || (kb && !b))) return *v = 0, 1;
        if (!strcmp(op, "|") && ((ka && a) || (kb && b))) return *v = 1, 1;
        if (!ka || !kb) return 0;
        if (!strcmp(op, "==")) *v = a == b;
        else if (!strcmp(op, "!=")) *v = a != b;
        else if (!strcmp(op, "<")) *v = a < b;
        else if (!strcmp(op, "<=")) *v = a <= b;
        else if (!strcmp(op, ">")) *v = a > b;
        else if (!strcmp(op, ">=")) *v = a >= b;
        else if (!strcmp(op, "&")) *v = a && b;
        else if (!strcmp(op, "|")) *v = a || b;
        else if (!strcmp(op, "+")) *v = a + b;
        else if (!strcmp(op, "-")) *v = a - b;
        else return 0;
        return 1;
    }
    default:
        return 0;
    }
}

static void walk(unsigned n, int depth);

static void walk_list(unsigned n, int depth) {
    for (; n; n = NODE(n).next) walk(n, depth);
}

/* the name a parameter pattern binds */
static unsigned pattern_name(unsigned p) {
    if (NODE(p).kind == N_TYPED) p = NODE(p).a;
    return NODE(p).kind == N_ID ? NODE(p).name : 0;
}

static void bind(unsigned name, unsigned value_node) {
    long long v = 0;
    if (!name || g_env_count >= 256) return;
    g_env[g_env_count].name = name;
    g_env[g_env_count].known = ceval(value_node, &v);
    g_env[g_env_count].value = v;
    ++g_env_count;
}

static void walk_call(unsigned n, int depth) {
    const char* name = sg_str(NODE(n).name);
    long long lo, w;
    if (!strcmp(name, "Field")) {
        unsigned a = NODE(n).a, b = a ? NODE(a).next : 0;
        if (ceval(a, &lo) && ceval(b, &w)) add_field((int)lo, (int)w, NULL);
        else fprintf(stderr, "sailscaf: %s:%u: a Field whose place is not constant for form %lld\n",
                     sg_str(NODE(n).file), NODE(n).line, g_form);
        walk_list(NODE(n).a, depth);
        return;
    }
    /* the operand fields sm53.sail names (decode.c: d at 0, a at 8, b at 20) */
    if (!strcmp(name, "Form")) return;
    if (g_sm86 && (!strncmp(name, "Src", 3) || !strncmp(name, "IsZero", 6) || !strncmp(name, "IsRegZero", 9))) {
        /* an operand's value or modifier: the last argument names it (SrcBitsAt(k, B)) */
        unsigned a = NODE(n).a;
        while (a && NODE(a).next) a = NODE(a).next;
        long long ov;
        if (a && ceval(a, &ov) && ov >= 1000 && ov <= 1003) {
            int k = (int)(ov - 1000);
            {
                g_walk.operands |= 1 << k;
                /* SrcF and SrcF64 apply both (sm86.sail: "with its absolute value and negation") */
                int f = !strcmp(name, "SrcF") || !strcmp(name, "SrcF64");
                /* SrcInt applies the negation too (sm86.sail: "an integer operand with its negation") */
                if (f || strstr(name, "Neg") || !strcmp(name, "SrcInt")) g_walk.modifiers |= 1 << k;
                if (f || strstr(name, "Abs")) g_walk.modifiers |= 16 << k;
            }
        }
        add_prim(NODE(n).name);
        return;
    }
    if (g_sm86 && (!strcmp(name, "Dst") || !strncmp(name, "D_write", 7))) {
        add_field(16, 8, NULL);
        walk_list(NODE(n).a, depth);
        add_prim(NODE(n).name);
        return;
    }
    if (!strcmp(name, "Dst")) return add_field(0, 8, NULL);
    if (!strcmp(name, "RegA")) return add_field(8, 8, NULL);
    if (!strcmp(name, "RegB")) return add_field(20, 8, NULL);
    /* the float operands of sm53_float.sail: the constant buffer's word, the 19-bit immediate (bits 31-12 of the
       float, emit_float.c shader_float_imm20) and the 32-bit one */
    if (!strcmp(name, "CbufF")) return add_field(20, 14, NULL), add_field(34, 5, NULL);
    if (!strcmp(name, "Imm20F") || !strcmp(name, "ImmBits20")) return add_field(20, 19, NULL), add_field(56, 1, NULL);
    if (!strcmp(name, "Imm32F")) return add_field(20, 32, NULL);
    if (!strcmp(name, "Right") || !strcmp(name, "CbufWord")) {
        /* the second operand by its kind (emit_int.c shader_integer_right, emit_memory.c cbuf_entry): 0 register b,
           1 the constant buffer word c[34..38][20..33 * 4], 2 a 19-bit immediate with its sign at 56 */
        long long kind = 1;
        if (!strcmp(name, "Right") && !ceval(NODE(n).a, &kind)) kind = -1;
        if (kind == 0 || kind == -1) add_field(20, 8, NULL);
        if (kind == 1 || kind == -1) add_field(20, 14, NULL), add_field(34, 5, NULL);
        if (kind == 2 || kind == -1) add_field(20, 19, NULL), add_field(56, 1, NULL);
        return;
    }
    walk_list(NODE(n).a, depth);
    unsigned d = sg_find(name, D_FUNCTION);
    if (!d || !g_parse.defs[d].body) {
        add_prim(NODE(n).name);
        return;
    }
    if (depth > 32) return;
    for (int i = 0; i < g_stop_count; ++i)
        if (!strcmp(g_stops[i], name)) {
            add_prim(NODE(n).name);
            return;
        }
    /* A64: each function once a walk (its helpers reach far, and have no constants to bind) */
    if (g_a64) {
        if (g_a64_seen[d]) return;
        g_a64_seen[d] = 1;
    }
    int saved = g_env_count;
    unsigned p = g_parse.defs[d].params, a = NODE(n).a;
    /* bind each parameter to its argument's value, if known: the values are computed before any binding */
    unsigned names[16], args[16];
    int k = 0;
    for (; p && a && k < 16; p = NODE(p).next, a = NODE(a).next, ++k) names[k] = pattern_name(p), args[k] = a;
    long long vals[16];
    int known[16];
    for (int i = 0; i < k; ++i) known[i] = ceval(args[i], &vals[i]);
    for (int i = 0; i < k && g_env_count < 256; ++i) {
        g_env[g_env_count].name = names[i];
        g_env[g_env_count].known = known[i];
        g_env[g_env_count].value = vals[i];
        ++g_env_count;
    }
    walk(g_parse.defs[d].body, depth + 1);
    g_env_count = saved;
}

static void walk(unsigned n, int depth) {
    long long v;
    if (!n) return;
    switch (NODE(n).kind) {
    case N_CALL:
        walk_call(n, depth);
        return;
    case N_IF:
        walk(NODE(n).a, depth);
        if (ceval(NODE(n).a, &v)) walk(v ? NODE(n).b : NODE(n).c, depth);
        else walk(NODE(n).b, depth), walk(NODE(n).c, depth);
        return;
    case N_BLOCK: {
        int saved = g_env_count;
        walk_list(NODE(n).a, depth);
        g_env_count = saved;
        return;
    }
    case N_LET:
        walk(NODE(n).b, depth);
        if (NODE(n).c) { /* let ... in c */
            int saved = g_env_count;
            bind(pattern_name(NODE(n).a), NODE(n).b);
            walk(NODE(n).c, depth);
            g_env_count = saved;
        } else {
            bind(pattern_name(NODE(n).a), NODE(n).b);
        }
        return;
    case N_VAR: /* a mutable local is never a constant here */
        walk(NODE(n).b, depth);
        if (g_env_count < 256) g_env[g_env_count].name = NODE(n).name, g_env[g_env_count++].known = 0;
        return;
    case N_MATCH: {
        walk(NODE(n).a, depth);
        for (unsigned c = NODE(n).b; c; c = NODE(c).next) walk(NODE(c).c, depth), walk(NODE(c).b, depth);
        return;
    }
    case N_ID:
    case N_NUM:
    case N_BITS:
    case N_BOOL:
    case N_TYPE:
        return;
    default:
        walk(NODE(n).a, depth);
        walk(NODE(n).b, depth);
        walk(NODE(n).c, depth);
        walk(NODE(n).d, depth);
        return;
    }
}

/* ---- the names file: "KEY lo:n name" names a field the Sail reads, "+KEY lo:n name" adds one it does not read
   (a bit the translator's C reads). KEY is an opcode (LOP3_C), a roots function (LOP3) or * for every one; the
   opcode's line wins over the function's, the function's over *'s. The names are the manual's where it has them
   (scarletnx.github.io/manual/sm53: Rd, Ra, Rb, pred, cbuf, imm), else the Sail's comments' words ---- */

typedef struct {
    char key[32];
    int lo, n, add;
    char name[24];
} Name;
static Name g_names[1024];
static int g_name_count;

static void read_names(const char* path) {
    size_t size;
    char* text = sg_read(path, &size);
    char* save = NULL;
    for (char* line = strtok_r(text, "\n", &save); line; line = strtok_r(NULL, "\n", &save)) {
        Name nm = {0};
        char key[40];
        if (line[0] == '#' || g_name_count >= 1024) continue;
        if (sscanf(line, "%39s %d:%d %23s", key, &nm.lo, &nm.n, nm.name) != 4) continue;
        nm.add = key[0] == '+';
        snprintf(nm.key, sizeof nm.key, "%s", key + nm.add);
        g_names[g_name_count++] = nm;
    }
    free(text);
}

/* SM86: the fields of the operands the Sail read, by the ALU form at 9-11 (sm86_decode.c: A at 24 with neg 72 and
   abs 73; the register at 64 with neg 75 and abs 74; B's register at 32 with neg 63 and abs 62; an immediate at 32;
   a constant buffer's offset at 38 and bank at 54, its abs 62 and neg 63; a uniform register at 32). Second is C in
   the forms 2, 3 and 7, else B. A field the Sail reads by its place first keeps its bits (IADD3's x at 74) */
static void sm86_operand(int which, int kind, int neg, int abs) {
    /* kind: 0 register at 32, 1 register at 64, 2 immediate, 3 constant buffer, 4 uniform register at 32 */
    static const char* reg[3] = {"rb", "rb", "rc"};
    char nm[24];
    const char* who = which == 1 ? "b" : "c";
    switch (kind) {
    case 0: add_field(32, 8, reg[which]); break;
    case 1: add_field(64, 8, reg[which]); break;
    case 2: add_field(32, 32, "imm"); return;
    /* a constant buffer: bit 91 makes it bindless, its uniform register at 32 ([NAK] set_src_cb's cx_bit), which the
       semantics refuse by name */
    case 3: add_field(38, 16, "cbuf-offset"), add_field(54, 5, "cbuf-bank"), add_field(91, 1, "cbuf-cx"); break;
    default: add_field(32, 6, which == 1 ? "ub" : "uc"); break;
    }
    int at64 = kind == 1;
    snprintf(nm, sizeof nm, "%s-neg", who);
    if (neg) add_field(at64 ? 75 : 63, 1, nm);
    snprintf(nm, sizeof nm, "%s-abs", who);
    if (abs) add_field(at64 ? 74 : 62, 1, nm);
}

static void sm86_operands(int form) {
    int ops = g_walk.operands, mods = g_walk.modifiers;
    if (!ops || form < 1) return;
    /* the kinds of B and C by form */
    static const int bk[8] = {0, 0, 1, 1, 2, 3, 4, 1}, ck[8] = {0, 1, 2, 3, 1, 1, 1, 4};
    int second_c = form == 2 || form == 3 || form == 7;
    int use_b = (ops & 2) || ((ops & 8) && !second_c), use_c = (ops & 4) || ((ops & 8) && second_c);
    int neg_b = (mods & 2) || ((mods & 8) && !second_c), neg_c = (mods & 4) || ((mods & 8) && second_c);
    int abs_b = (mods & 32) || ((mods & 128) && !second_c), abs_c = (mods & 64) || ((mods & 128) && second_c);
    if (ops & 1) {
        add_field(24, 8, "ra");
        if (mods & 1) add_field(72, 1, "a-neg");
        if (mods & 16) add_field(73, 1, "a-abs");
    }
    if (use_b) sm86_operand(1, bk[form], neg_b, abs_b);
    if (use_c) sm86_operand(2, ck[form], neg_c, abs_c);
}

/* the fields of this form get their names, and the added ones are put in */
static void apply_names(const char* opname, const char* fn) {
    /* the added fields go first, so that one of them keeps its bits over a narrower field the Sail reads there
       (FFMA's FTZ and FMZ mode at 53-54 over its FTZ bit at 53) */
    Field read[64];
    int read_count = g_walk.count;
    memcpy(read, g_walk.fields, sizeof read);
    g_walk.count = 0;
    for (int i = 0; i < g_name_count; ++i)
        if (g_names[i].add && (!strcmp(g_names[i].key, opname) || !strcmp(g_names[i].key, fn)))
            add_field(g_names[i].lo, g_names[i].n, NULL);
    for (int i = 0; i < read_count; ++i) add_field(read[i].lo, read[i].n, read[i].name[0] ? read[i].name : NULL);
    for (int f = 0; f < g_walk.count; ++f) {
        int best = -1, rank = 0;
        for (int i = 0; i < g_name_count; ++i) {
            const Name* nm = &g_names[i];
            if (nm->lo != g_walk.fields[f].lo || nm->n != g_walk.fields[f].n) continue;
            int r = !strcmp(nm->key, opname) ? 3 : !strcmp(nm->key, fn) ? 2 : !strcmp(nm->key, "*") ? 1 : 0;
            if (r > rank) rank = r, best = i;
        }
        if (best >= 0) snprintf(g_walk.fields[f].name, sizeof g_walk.fields[f].name, "%s", g_names[best].name);
        /* a name twice in one encoding takes its place as a suffix */
        for (int e = 0; e < f; ++e)
            if (!strcmp(g_walk.fields[e].name, g_walk.fields[f].name)) {
                char tmp[24];
                snprintf(tmp, sizeof tmp, "%.15s-%d", g_walk.fields[f].name, g_walk.fields[f].lo);
                snprintf(g_walk.fields[f].name, sizeof g_walk.fields[f].name, "%s", tmp);
            }
    }
}

/* ---- the normalized forms (docs/norm.md) that a body writes for the Sail's primitives: the stub names them, so
   that a person writes the core form and no private helper ---- */
static const char* const g_norm[][2] = {
    {"R_read", "(reg gpr n)"}, {"R_write", "(set-reg gpr n v)"}, {"R_copy", "(set-reg gpr d (reg gpr s))"},
    {"D_write", "(set-reg gpr rd v)"}, {"U_read", "(reg ugpr n)"}, {"U_write", "(set-reg ugpr n v)"},
    {"PredRead", "(pred n), (reg pr n) but PT"}, {"PredWrite", "(set-pred n v), (set-reg pr n v) but PT"},
    {"FlagRead", "(reg-field cc f)"}, {"FlagWrite", "(set-reg-field cc f v)"},
    {"FlagsLogic", "(set-reg-fields cc zf z sf s)"}, {"FlagsLogicExtended", "(set-reg-fields cc zf z sf s)"},
    {"Load", "(mem n a)"}, {"Store", "(set-mem n a v)"}, {"AtomicLoad", "(mem n a)"},
    {"BitReverse32", "(bitrev 32 x)"}, {"PopCount", "(popcnt 32 x)"}, {"HighestSetBit32", "(- 31 (clz 32 x))"},
    {"MulHigh", "(mulh 32 a b sign)"}, {"BitsU", "(bit-field x pos w)"}, {"Negative", "(bit-at x 31)"},
    {"SGreater", "(> (sext 32 a) (sext 32 b))"}, {"AshrS", "(wrap 32 (ash (sext 32 x) (- n)))"},
    {"Unsupported", "(raise :illegal)"}, {"UInt", "the field's value"}, {"Bits32", "the value"},
    {"X_read", "(reg gpr n), (wrap 32 (reg gpr n)) for a W register"},
    {"X_set", "(set-reg gpr n v), (set-reg-ext gpr n 32 v :zero) for a W register"},
    {"SP_read", "(reg gpr 31): the stack pointer where the encoding reads SP"},
    {"SP_set", "(set-reg gpr 31 v)"},
    {"Mem_read", "(mem n a)"}, {"Mem_set", "(set-mem n a v)"},
    {"add_bits", "(wrap n (+ a b))"}, {"sub_vec", "(wrap n (- a b))"}, {"not_vec", "(wrap n (lognot x))"},
    {"and_vec", "(logand a b)"}, {"or_vec", "(logior a b)"}, {"xor_vec", "(logxor a b)"},
    {"Slice", "(bit-field x lo n)"}, {"ZeroExtend", "the value (bits are unsigned)"}, {"SignExtend", "(wrap n (sext m x))"},
    {"SInt", "(sext n x)"}, {"Zeros", "0"}, {"Ones", "(ones n)"}, {"IsZero", "(= x 0)"}, {"IsZeroBit", "(b2i (= x 0))"},
    {"shiftl", "(wrap n (ash x k))"}, {"shiftr", "(ash x (- k))"}, {"LSL", "(wrap n (ash x k))"},
    {"LSR", "(ash x (- k))"}, {"ASR", "(wrap n (ash (sext n x) (- k)))"}, {"ROR", "(rotr n x k)"},
    {"CountLeadingZeroBits", "(clz n x)"}, {"CountLeadingSignBits", "(cls n x)"}, {"BitReverse", "(bitrev n x)"},
    {"Replicate", "a candidate: no core form"}, {"HighestSetBit", "(- (integer-length x) 1)"},
    {"ConditionHolds", "the NZCV fields, (reg-field nzcv n) ..."},
    {"Float32", "docs/float.md"}, {"FAdd", "docs/float.md"}, {"FMul", "docs/float.md"},
    {"FloatAdd", "docs/float.md"}, {"FloatMul", "docs/float.md"}, {"FloatFma", "docs/float.md"},
};

/* AArch32's (--arm32), before the table above: the state's forms of src/isa/a32/state.lisp */
static const char* const g_norm_arm[][2] = {
    {"R_read", "(r n): R15 is the pc plus 8 (A32) or 4 (Thumb)"}, {"R_set", "(set-r n v), n not 15"},
    {"PC_read", "(pc-value)"}, {"SP_read", "(r 13)"}, {"SP_set", "(set-r 13 v)"},
    {"ConditionPassed", "DEFA32's cond, DEFT32's and DEFT16's IT block"},
    {"InITBlock", "(in-it-block)"}, {"LastInITBlock", "(last-in-it-block)"},
    {"CurrentInstrSet", "(a32-p), a constant of the ISA in scope"},
    {"ALUWritePC", "(alu-write-pc a)"}, {"BXWritePC", "(bx-write-pc a)"}, {"LoadWritePC", "(load-write-pc a)"},
    {"BranchWritePC", "(branch-write-pc a)"}, {"SelectInstrSet", "(set-reg-field cpsr thumb x)"},
    {"MemU_read", "(mem n a)"}, {"MemU_set", "(set-mem n a v)"}, {"MemA_read", "(mem-aligned n a)"},
    {"MemA_set", "(set-mem-aligned n a v)"}, {"MemU_unpriv_read", "(mem n a): EL0 is unprivileged"},
    {"MemU_unpriv_set", "(set-mem n a v)"},
    {"Error_Undefined", "(raise :illegal)"}, {"Error_Unpredictable", "(raise :unpredictable)"},
    {"Error_ConstrainedUnpredictable", "(raise :unpredictable)"},
    {"Error_See", "the more specific encoding is taken first: never reached"},
    {"AArch32_CallSupervisor", "(raise :syscall)"}, {"AArch32_SoftwareBreakpoint", "(raise :breakpoint)"},
    {"AArch32_SetLSInstructionSyndrome", "nothing at EL0"},
    {"AddWithCarry", "(wrap 32 (+ a b cin)), (set-nzcv-add r a b cin)"},
    {"Shift_C", "(shift-value x type n cin), (shift-carry x type n cin)"}, {"Shift", "(shift-value x type n cin)"},
    {"DecodeImmShift", "(imm-shift-type stype imm5), (imm-shift-amount stype imm5)"},
    {"DecodeRegShift", "stype"},
    {"A32ExpandImm", "(a32-expand-imm imm12)"}, {"A32ExpandImm_C", "(a32-expand-imm-c imm12 cin)"},
    {"T32ExpandImm", "(t32-expand-imm imm12)"}, {"T32ExpandImm_C", "(t32-expand-imm-c imm12 cin)"},
    {"SignedSatQ", "(sats n x), (sats-p n x)"}, {"UnsignedSatQ", "(satu n x), (satu-p n x)"},
    {"BitCount", "(popcnt n x)"}, {"LowestSetBit", "(ctz n x)"},
};

static const char* norm_form(const char* name) {
    if (g_a64 == 2)
        for (size_t i = 0; i < sizeof g_norm_arm / sizeof g_norm_arm[0]; ++i)
            if (!strcmp(g_norm_arm[i][0], name)) return g_norm_arm[i][1];
    for (size_t i = 0; i < sizeof g_norm / sizeof g_norm[0]; ++i)
        if (!strcmp(g_norm[i][0], name)) return g_norm[i][1];
    return NULL;
}

/* ---- the decode file: NAME then 16 opcode bits (0, 1, -) ---- */

typedef struct {
    char name[32];
    char bits[33];
    int nbits; /* the decode file's 16, an A64 clause's 32 */
} Opcode;
static Opcode g_ops[512];
static int g_op_count;

static void read_decode(const char* path) {
    size_t size;
    char* text = sg_read(path, &size);
    for (char* line = strtok(text, "\n"); line; line = strtok(NULL, "\n")) {
        while (*line == ' ') ++line;
        if (!isalpha((unsigned char)*line)) continue;
        Opcode* o = &g_ops[g_op_count];
        int i = 0, k = 0;
        while (line[i] && line[i] != ' ' && k < 31) o->name[k++] = line[i++];
        o->name[k] = 0;
        k = 0;
        for (; line[i] && line[i] != '#' && k < OPBITS; ++i)
            if (line[i] == '0' || line[i] == '1' || line[i] == '-') o->bits[k++] = line[i];
        o->bits[k] = 0;
        o->nbits = OPBITS;
        if (k == OPBITS && g_op_count < 511) ++g_op_count;
    }
}


/* ---- output ---- */

static void lisp_name(char* out, size_t size, const char* name) {
    size_t i = 0;
    for (; name[i] && i + 1 < size; ++i) out[i] = name[i] == '_' ? '-' : (char)tolower((unsigned char)name[i]);
    out[i] = 0;
}

/* the encoding string, MSB first: the opcode's fixed bits, then the named fields; the rest '.' */
static void encoding(char* out, const Opcode* op) {
    char owner[MAXWORD]; /* field index + 1 that owns a bit, 0 none, -1 the opcode */
    memset(owner, 0, sizeof owner);
    for (int i = 0; i < op->nbits; ++i)
        if (op->bits[i] != '-') owner[g_opcode_at + op->nbits - 1 - i] = -1;
    g_walk.dropped_count = 0;
    /* the guard predicate of every instruction (forms.c: bits 16-18, negated by 19) */
    Field all[68];
    int count = 0;
    if (g_guard >= 0) {
        all[count++] = (Field){g_guard, 3, "pred"};
        all[count++] = (Field){g_guard + 3, 1, "pred-not"};
    }
    for (int i = 0; i < g_walk.count; ++i) all[count++] = g_walk.fields[i];
    int kept[68] = {0};
    for (int f = 0; f < count; ++f) {
        int free_bits = 1;
        for (int b = all[f].lo; b < all[f].lo + all[f].n; ++b)
            if (b >= g_width || owner[b]) free_bits = 0;
        if (!free_bits) {
            if (g_walk.dropped_count < 32) g_walk.dropped[g_walk.dropped_count++] = all[f];
            continue;
        }
        kept[f] = 1;
        for (int b = all[f].lo; b < all[f].lo + all[f].n; ++b) owner[b] = (char)(f + 1);
    }
    size_t at = 0;
    int last = 0;
    for (int b = g_width - 1; b >= 0;) {
        if (b < g_width - 1 && (owner[b] > 0 || last > 0)) out[at++] = ' ';
        if (owner[b] > 0) {
            Field* f = &all[owner[b] - 1];
            at += (size_t)sprintf(out + at, "%s:%d", f->name, f->n);
            last = 1;
            b = f->lo - 1;
        } else {
            out[at++] = owner[b] < 0 ? op->bits[g_opcode_at + op->nbits - 1 - b] : '.';
            last = 0;
            --b;
        }
    }
    out[at] = 0;
    (void)kept;
}

/* ---- A64 (--a64): the encodings of the Sail's own decode clauses ----
   Each clause of __DecodeA64 matches a word by its pattern [b31, ..., b0] (bitzero, bitone, _), takes fields with
   let NAME = Slice(__opcode, lo, n), and calls a decode function; a root's clause is one encoding. A field the pattern
   fixes whole is no field; one it fixes in part stays unnamed (the stub says so). A free sf (bit 31) gives two
   encodings, -32 and -64, so that each body has one register width (docs/a64-from-sail.md) */

/* the clause's pattern, NBITS bits from the most significant: '0', '1' or '-' */
static void clause_bits_n(unsigned def, char* bits, int nbits) {
    unsigned p = g_parse.defs[def].params;
    for (int i = 0; i < nbits; ++i) bits[i] = '-';
    bits[nbits] = 0;
    if (NODE(p).kind != N_TUPLE || !NODE(NODE(p).a).next) return;
    p = NODE(NODE(p).a).next;
    if (NODE(p).kind == N_BINOP && !strcmp(sg_str(NODE(p).name), "as")) p = NODE(p).a;
    if (NODE(p).kind == N_BITS) {
        for (int i = 0; i < nbits; ++i) bits[i] = (NODE(p).value >> (nbits - 1 - i)) & 1 ? '1' : '0';
        return;
    }
    if (NODE(p).kind != N_VEC) return;
    int i = 0;
    for (unsigned e = NODE(p).a; e && i < nbits; e = NODE(e).next, ++i)
        if (NODE(e).kind == N_ID) bits[i] = !strcmp(sg_str(NODE(e).name), "bitone") ? '1' : '0';
}

static void clause_bits(unsigned def, char bits[33]) { clause_bits_n(def, bits, 32); }

/* the decode function a clause calls, its last item; or, where the last item is if C then throw(...) else CALL
   (SMULH's CONSTRAINED UNPREDICTABLE Ra), the call, its test left to the body (the stub says so) */
static unsigned g_clause_guard;
static unsigned clause_call(unsigned body) {
    unsigned last = 0;
    g_clause_guard = 0;
    if (NODE(body).kind != N_BLOCK) return NODE(body).kind == N_CALL ? body : 0;
    for (unsigned n = NODE(body).a; n; n = NODE(n).next) last = n;
    if (last && NODE(last).kind == N_IF && NODE(NODE(last).b).kind != N_CALL) {
        unsigned e = NODE(last).c;
        if (e && NODE(e).kind == N_BLOCK) e = clause_call(e);
        if (e && NODE(e).kind == N_CALL) {
            g_clause_guard = NODE(last).a;
            return e;
        }
    }
    return last && NODE(last).kind == N_CALL ? last : 0;
}

/* a Sail definition's text as a Lisp comment, from its first "function" line */
static void comment_def(FILE* out, unsigned d) {
    const SgDef* def = &g_parse.defs[d];
    const SgFile* file = &g_parse.files[def->source];
    const char* from = strstr(file->text + def->text_start, "function");
    size_t start = from && (size_t)(from - file->text) < def->text_end ? (size_t)(from - file->text) : def->text_start;
    size_t end = def->text_end;
    while (end > start && (file->text[end - 1] == '\n' || file->text[end - 1] == ' ')) --end;
    /* the next definition's comment, if the text runs into it */
    for (size_t c = start; c + 2 < end; ++c)
        if (file->text[c] == '\n' && file->text[c + 1] == '/' && file->text[c + 2] == '*') {
            end = c;
            break;
        }
    fputs(";; ", out);
    for (size_t c = start; c < end; ++c) {
        fputc(file->text[c], out);
        if (file->text[c] == '\n') fputs(";; ", out);
    }
    fputc('\n', out);
}

/* the execute function a decode function calls */
static unsigned find_execute(unsigned n) {
    if (!n) return 0;
    if (NODE(n).kind == N_CALL && !strncmp(sg_str(NODE(n).name), "execute_", 8)) return n;
    unsigned kids[5] = {NODE(n).a, NODE(n).b, NODE(n).c, NODE(n).d, 0};
    for (int i = 0; i < 4; ++i)
        for (unsigned k = kids[i]; k; k = NODE(k).next) {
            unsigned r = find_execute(k);
            if (r) return r;
            if (i > 0) break; /* only a's list is a list */
        }
    return 0;
}

static char g_bases[1024][64];
static const char* g_more_roots;
static int g_base_count;

static int a64_main(const char* roots, const char* names_path, const char* enc_path, const char* stubs_path) {
    if (names_path) read_names(names_path);
    /* the roots: "root NAME" */
    size_t size;
    char* text = sg_read(roots, &size);
    char* root_names[1024];
    int root_count = 0;
    char* save = NULL;
    for (char* line = strtok_r(text, "\n", &save); line && root_count < 1024; line = strtok_r(NULL, "\n", &save))
        if (!strncmp(line, "root ", 5)) root_names[root_count++] = line + 5;
    /* more roots, of this repository's own (decode functions ScarletNX's codegen keeps apart: B, BL) */
    char* more = g_more_roots ? sg_read(g_more_roots, &size) : NULL;
    save = NULL;
    for (char* line = more ? strtok_r(more, "\n", &save) : NULL; line && root_count < 1024;
         line = strtok_r(NULL, "\n", &save))
        if (!strncmp(line, "root ", 5)) root_names[root_count++] = line + 5;
    g_a64_seen = sg_alloc(g_parse.def_count + 1);
    FILE* enc = fopen(enc_path, "wb");
    FILE* stubs = fopen(stubs_path, "r");
    if (stubs) {
        fclose(stubs);
        fprintf(stderr, "sailscaf: %s exists, its stubs go to /dev/null\n", stubs_path);
        stubs_path = "/dev/null";
    }
    stubs = fopen(stubs_path, "wb");
    if (!enc || !stubs) return fprintf(stderr, "sailscaf: cannot write the output\n"), 1;
    fputs(";;;; enc.lisp - A64 encodings (generated by tools/sailscaf, do not edit).\n"
          ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n"
          ";;;; From the decode clauses of ScarletNX's a64.sail (sail-arm's Armv9.4-A model, BSD-3-Clause-Clear,\n"
          ";;;; which docs/a64-from-sail.md names): each root's clause, its fixed bits and the fields it slices.\n"
          ";;;; A free sf gives two encodings, -32 and -64.\n\n(in-package :isa.a64)\n\n",
          enc);
    fputs(";;;; stubs.lisp - A64 semantics to write (generated by tools/sailscaf; not loaded).\n"
          ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n"
          ";;;; Copy a stub into the ISA's semantics, write its body in the normalized vocabulary (docs/norm.md)\n"
          ";;;; from the Sail above it (its decode and execute functions), and remove (todo). Each primitive the\n"
          ";;;; Sail reaches is listed with its form.\n\n(in-package :isa.a64)\n",
          stubs);
    int count = 0;
    char done[1024] = {0};
    for (unsigned d = 1; d <= g_parse.def_count; ++d) {
        const SgDef* def = &g_parse.defs[d];
        if (def->kind != D_CLAUSE || strncmp(sg_str(def->name), "__DecodeA64", 11)) continue;
        unsigned call = clause_call(def->body);
        if (!call) continue;
        unsigned clause_guard_line = g_clause_guard ? NODE(g_clause_guard).line : 0;
        const char* callee = sg_str(NODE(call).name);
        int root = -1;
        for (int r = 0; r < root_count; ++r)
            if (!strcmp(root_names[r], callee)) root = r;
        if (root < 0 || done[root]) continue;
        done[root] = 1;
        char bits[33];
        clause_bits(d, bits);
        /* the fields: let NAME = Slice(__opcode, lo, n) */
        memset(&g_walk, 0, sizeof g_walk);
        for (unsigned n = NODE(def->body).a; n; n = NODE(n).next) {
            if (NODE(n).kind != N_LET || !NODE(n).b || NODE(NODE(n).b).kind != N_CALL) continue;
            unsigned v = NODE(n).b;
            if (strcmp(sg_str(NODE(v).name), "Slice")) continue;
            unsigned a1 = NODE(v).a, a2 = a1 ? NODE(a1).next : 0, a3 = a2 ? NODE(a2).next : 0;
            long long lo, w;
            g_env_count = 0;
            if (!a3 || !ceval(a2, &lo) || !ceval(a3, &w)) continue;
            char name[24];
            snprintf(name, sizeof name, "%s", sg_str(pattern_name(NODE(n).a)));
            for (char* c = name; *c; ++c) *c = (char)(*c == '_' ? '-' : tolower((unsigned char)*c));
            /* fixed whole: no field; fixed in part: unnamed */
            int fixed = 0;
            for (int b = (int)lo; b < lo + w; ++b) fixed += bits[31 - b] != '-';
            if (fixed == w) continue;
            if (fixed) {
                if (g_walk.dropped_count < 32) g_walk.dropped[g_walk.dropped_count++] = (Field){(int)lo, (int)w, ""};
                snprintf(g_walk.dropped[g_walk.dropped_count - 1].name, 24, "%s", name);
                continue;
            }
            add_field((int)lo, (int)w, name);
        }
        Field fields[64];
        int field_count = g_walk.count;
        memcpy(fields, g_walk.fields, sizeof fields);
        Field partial[32];
        int partial_count = g_walk.dropped_count;
        memcpy(partial, g_walk.dropped, sizeof partial);
        /* the primitives the decode function reaches */
        memset(g_a64_seen, 0, g_parse.def_count + 1);
        g_walk.prim_count = 0;
        unsigned dd = sg_find(callee, D_FUNCTION);
        if (dd) walk(g_parse.defs[dd].body, 0);
        unsigned ex = dd ? find_execute(g_parse.defs[dd].body) : 0;
        unsigned ed = ex ? sg_find(sg_str(NODE(ex).name), D_FUNCTION) : 0;
        /* the name: decode_NAME_aarch64... */
        char base[64];
        const char* s = callee + 7, *e = strstr(s, "_aarch64");
        size_t len = e ? (size_t)(e - s) : strlen(s);
        int is_fp16 = strstr(callee, "_fp16") != NULL;
        snprintf(base, sizeof base, is_fp16 ? "%.*s_fp16" : "%.*s",
                 (int)(len < 55 ? len : 55), s);
        /* two decode functions of one name (LDR's post-index, pre-index and offset forms): the last words of
           the longer name, as few as tell them apart */
        for (int k = 2; k <= 6; ++k) {
            int clash = 0;
            for (int u = 0; u < g_base_count; ++u) clash |= !strcmp(g_bases[u], base);
            if (!clash) break;
            const char* tail = callee + strlen(callee);
            for (int words = 0; tail > callee && words < k;) {
                --tail;
                if (*tail == '_') ++words;
            }
            char longer[64];
            snprintf(longer, sizeof longer,
                     (is_fp16 && !strstr(tail + 1, "fp16")) ? "%.*s_fp16_%s" : "%.*s_%s",
                     (int)(len < 36 ? len : 36), s, tail + 1);
            snprintf(base, sizeof base, "%s", longer);
        }
        if (g_base_count < 1024) snprintf(g_bases[g_base_count++], 64, "%s", base);
        for (char* c = base; *c; ++c) *c = *c == '_' ? '-' : *c;
        int has_sf = 0;
        for (int f = 0; f < field_count; ++f) has_sf |= !strcmp(fields[f].name, "sf");
        fprintf(stubs, "\n;;; ---- %s ----\n", callee);
        if (dd) comment_def(stubs, dd);
        if (ed) comment_def(stubs, ed);
        for (int width = 0; width < (has_sf ? 2 : 1); ++width) {
            Opcode op = {0};
            memcpy(op.bits, bits, 33);
            op.nbits = 32;
            char name[80];
            if (has_sf) {
                op.bits[0] = width ? '1' : '0';
                snprintf(name, sizeof name, "%s-%d", base, width ? 64 : 32);
            } else
                snprintf(name, sizeof name, "%s", base);
            g_walk.count = 0;
            for (int f = 0; f < field_count; ++f)
                if (strcmp(fields[f].name, "sf")) add_field(fields[f].lo, fields[f].n, fields[f].name);
            apply_names(name, callee);
            char enc_text[640];
            encoding(enc_text, &op);
            fprintf(enc, "(defa64enc %s \"%s\" :sail \"%s\")\n", name, enc_text, callee);
            fprintf(stubs, "(defa64 %s (:doc \"%s\")\n", name, name);
            for (int x = 0; x < partial_count; ++x)
                fprintf(stubs, "  ;; fixed in part by the clause: (bit-field insn %d %d), the Sail's %s\n", partial[x].lo,
                        partial[x].n, partial[x].name);
            if (clause_guard_line)
                fprintf(stubs, "  ;; the clause throws where its test (a64.sail:%u) holds: the body raises there\n",
                        clause_guard_line);
            if (width == 0 && g_walk.prim_count) {
                fputs("  ;; the Sail's primitives it reaches:", stubs);
                for (int x = 0; x < g_walk.prim_count; ++x) fprintf(stubs, " %s", sg_str(g_walk.prims[x]));
                fputc('\n', stubs);
                for (int x = 0; x < g_walk.prim_count; ++x) {
                    const char* form = norm_form(sg_str(g_walk.prims[x]));
                    if (form) fprintf(stubs, "  ;;   %s: %s\n", sg_str(g_walk.prims[x]), form);
                }
            }
            fputs("  (todo))\n", stubs);
            ++count;
        }
    }
    fclose(enc);
    fclose(stubs);
    free(text);
    fprintf(stderr, "sailscaf: %d A64 encodings\n", count);
    return 0;
}

/* ---- AArch32 (--arm32): A32, T32 and T16 from sail-arm's decode clauses ----
   The clauses of __DecodeA32_* (A32 words), __DecodeT32 (a 32-bit Thumb instruction, its first halfword the high
   one) and __DecodeT16 (a halfword) match a word by their pattern, as A64's do. A root's clause is one encoding of
   its instruction set; its name is the decode function's, without decode_aarch32_instrs_ and enc_A_txt
   (ADD_i_A1enc_A_txt is add-i-a1). The encoding is the clause's fixed bits and the fields it slices; the clause's
   guard (cond != 1111 for most A32 words) is said in the stub. One file of encodings for the three sets, each line
   with its :set */

static void arm32_base(char* out, size_t size, const char* callee) {
    const char* s = callee;
    if (!strncmp(s, "decode_aarch32_instrs_", 22)) s += 22;
    else if (!strncmp(s, "decode_aarch32_", 15)) s += 15;
    size_t len = strlen(s);
    const char* e = strstr(s, "enc_");
    if (e) len = (size_t)(e - s);
    size_t i = 0;
    for (; i < len && i + 1 < size; ++i) out[i] = s[i] == '_' ? '-' : (char)tolower((unsigned char)s[i]);
    out[i] = 0;
}

static int arm32_main(const char* roots, const char* names_path, const char* enc_path, const char* stubs_path) {
    if (names_path) read_names(names_path);
    char* root_names[2048];
    int root_count = 0;
    const char* files[2] = {roots, g_more_roots};
    for (int f = 0; f < 2; ++f) {
        if (!files[f]) continue;
        size_t size;
        char* text = sg_read(files[f], &size);
        char* save = NULL;
        for (char* line = strtok_r(text, "\n", &save); line; line = strtok_r(NULL, "\n", &save)) {
            if (!strncmp(line, "root ", 5) && root_count < 2048) root_names[root_count++] = line + 5;
            else if (!strncmp(line, "stop ", 5) && g_stop_count < 512) g_stops[g_stop_count++] = line + 5;
        }
    }
    g_a64_seen = sg_alloc(g_parse.def_count + 1);
    FILE* enc = fopen(enc_path, "wb");
    FILE* stubs = fopen(stubs_path, "r");
    if (stubs) {
        fclose(stubs);
        fprintf(stderr, "sailscaf: %s exists, its stubs go to /dev/null\n", stubs_path);
        stubs_path = "/dev/null";
    }
    stubs = fopen(stubs_path, "wb");
    if (!enc || !stubs) return fprintf(stderr, "sailscaf: cannot write the output\n"), 1;
    fputs(";;;; enc.lisp - A32, T32 and T16 encodings (generated by tools/sailscaf, do not edit).\n"
          ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n"
          ";;;; From the decode clauses of sail-arm's instrs32.sail (Armv9.4-A, BSD-3-Clause-Clear, at the commit\n"
          ";;;; ScarletNX's a32.sail names; docs/a32-from-sail.md): each root's clause, its fixed bits and the\n"
          ";;;; fields it slices. :set says the instruction set: a32 (a word), t32 (two halfwords, the first one\n"
          ";;;; the high one), t16 (a halfword).\n\n(in-package :isa.a32)\n\n",
          enc);
    fputs(";;;; stubs.lisp - A32, T32 and T16 semantics to write (generated by tools/sailscaf; not loaded).\n"
          ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n"
          ";;;; Copy a stub into the ISA's semantics, write its body in the normalized vocabulary (docs/norm.md)\n"
          ";;;; from the Sail above it (its decode and execute functions), and remove (todo). Each primitive the\n"
          ";;;; Sail reaches is listed with its form.\n\n(in-package :isa.a32)\n",
          stubs);
    int count = 0;
    static char done[2048];
    for (unsigned d = 1; d <= g_parse.def_count; ++d) {
        const SgDef* def = &g_parse.defs[d];
        if (def->kind != D_CLAUSE) continue;
        const char* family = sg_str(def->name);
        const char* set;
        int nbits;
        if (!strncmp(family, "__DecodeA32", 11)) set = "a32", nbits = 32;
        else if (!strcmp(family, "__DecodeT32")) set = "t32", nbits = 32;
        else if (!strcmp(family, "__DecodeT16")) set = "t16", nbits = 16;
        else continue;
        unsigned call = clause_call(def->body);
        if (!call) continue;
        const char* callee = sg_str(NODE(call).name);
        int root = -1;
        for (int r = 0; r < root_count; ++r)
            if (!strcmp(root_names[r], callee)) root = r;
        if (root < 0) continue;
        for (int r = 0; r < root_count; ++r)
            if (!strcmp(root_names[r], callee)) {
                if (done[r]) root = -1;
                done[r] = 1;
            }
        if (root < 0) continue;
        char bits[33];
        clause_bits_n(d, bits, nbits);
        g_width = nbits;
        memset(&g_walk, 0, sizeof g_walk);
        for (unsigned n = NODE(def->body).a; n; n = NODE(n).next) {
            if (NODE(n).kind != N_LET || !NODE(n).b || NODE(NODE(n).b).kind != N_CALL) continue;
            unsigned v = NODE(n).b;
            if (strcmp(sg_str(NODE(v).name), "Slice")) continue;
            unsigned a1 = NODE(v).a, a2 = a1 ? NODE(a1).next : 0, a3 = a2 ? NODE(a2).next : 0;
            long long lo, w;
            g_env_count = 0;
            if (!a3 || !ceval(a2, &lo) || !ceval(a3, &w)) continue;
            char name[24];
            snprintf(name, sizeof name, "%s", sg_str(pattern_name(NODE(n).a)));
            for (char* c = name; *c; ++c) *c = (char)(*c == '_' ? '-' : tolower((unsigned char)*c));
            /* T is CL's truth: the Sail's field t (a register number) is rt */
            if (!strcmp(name, "t")) snprintf(name, sizeof name, "tt");
            int fixed = 0;
            for (int b = (int)lo; b < lo + w; ++b) fixed += bits[nbits - 1 - b] != '-';
            if (fixed == w) continue;
            if (fixed) {
                if (g_walk.dropped_count < 32) g_walk.dropped[g_walk.dropped_count++] = (Field){(int)lo, (int)w, ""};
                snprintf(g_walk.dropped[g_walk.dropped_count - 1].name, 24, "%s", name);
                continue;
            }
            add_field((int)lo, (int)w, name);
        }
        Field fields[64];
        int field_count = g_walk.count;
        memcpy(fields, g_walk.fields, sizeof fields);
        Field partial[32];
        int partial_count = g_walk.dropped_count;
        memcpy(partial, g_walk.dropped, sizeof partial);
        memset(g_a64_seen, 0, g_parse.def_count + 1);
        g_walk.prim_count = 0;
        unsigned dd = sg_find(callee, D_FUNCTION);
        if (dd) walk(g_parse.defs[dd].body, 0);
        unsigned ex = dd ? find_execute(g_parse.defs[dd].body) : 0;
        unsigned ed = ex ? sg_find(sg_str(NODE(ex).name), D_FUNCTION) : 0;
        char base[80];
        arm32_base(base, sizeof base, callee);
        fprintf(stubs, "\n;;; ---- %s (%s) ----\n", callee, set);
        /* the clause's guard, without the SEE counter (the order of sail-arm's tries, which the specificity of
           the encodings replaces here): A32's cond != 1111 */
        {
            const SgFile* file = &g_parse.files[def->source];
            const char* t = file->text + def->text_start;
            const char* from = strstr(t, "__opcode)) if ");
            const char* to = from ? strstr(from, ") = {") : NULL;
            if (from && to && (size_t)(to - file->text) <= def->text_end) {
                char guard[256];
                from += 14;
                snprintf(guard, sizeof guard, "%.*s", (int)(to - from), from);
                char* see = strstr(guard, "SEE <");
                if (see) {
                    while (see > guard && (see[-1] == ' ' || see[-1] == '&')) --see;
                    *see = 0;
                }
                if (guard[0]) fprintf(stubs, ";; the clause's guard, besides its pattern: %s\n", guard);
            }
        }
        if (dd) comment_def(stubs, dd);
        if (ed) comment_def(stubs, ed);
        Opcode op = {0};
        memcpy(op.bits, bits, (size_t)nbits + 1);
        op.nbits = nbits;
        g_walk.count = 0;
        for (int f = 0; f < field_count; ++f) add_field(fields[f].lo, fields[f].n, fields[f].name);
        apply_names(base, callee);
        char enc_text[640];
        encoding(enc_text, &op);
        fprintf(enc, "(defa32enc %s \"%s\" :set %s :sail \"%s\")\n", base, enc_text, set, callee);
        fprintf(stubs, "(def%s %s (:doc \"%s\")\n", set, base, base);
        for (int x = 0; x < partial_count; ++x)
            fprintf(stubs, "  ;; fixed in part by the clause: (bit-field insn %d %d), the Sail's %s\n", partial[x].lo,
                    partial[x].n, partial[x].name);
        if (g_walk.prim_count) {
            fputs("  ;; the Sail's primitives it reaches:", stubs);
            for (int x = 0; x < g_walk.prim_count; ++x) fprintf(stubs, " %s", sg_str(g_walk.prims[x]));
            fputc('\n', stubs);
            for (int x = 0; x < g_walk.prim_count; ++x) {
                const char* form = norm_form(sg_str(g_walk.prims[x]));
                if (form) fprintf(stubs, "  ;;   %s: %s\n", sg_str(g_walk.prims[x]), form);
            }
        }
        fputs("  (todo))\n", stubs);
        ++count;
    }
    for (int r = 0; r < root_count; ++r)
        if (!done[r]) fprintf(stderr, "sailscaf: no clause calls the root %s\n", root_names[r]);
    fclose(enc);
    fclose(stubs);
    fprintf(stderr, "sailscaf: %d AArch32 encodings\n", count);
    return 0;
}

int main(int argc, char** argv) {
    const char* names_path = NULL;
    const char* overlays[8];
    int overlay_count = 0;
    const char *isa = NULL, *decode = NULL, *roots = NULL, *enc_path = NULL, *stubs_path = NULL;
    int i = 1;
    for (; i + 1 < argc && argv[i][0] == '-'; i += 2) {
        if (!strcmp(argv[i], "--isa")) isa = argv[i + 1];
        else if (!strcmp(argv[i], "--decode")) decode = argv[i + 1];
        else if (!strcmp(argv[i], "--roots")) roots = argv[i + 1];
        else if (!strcmp(argv[i], "--enc")) enc_path = argv[i + 1];
        else if (!strcmp(argv[i], "--stubs")) stubs_path = argv[i + 1];
        else if (!strcmp(argv[i], "--names")) names_path = argv[i + 1];
        else if (!strcmp(argv[i], "--width")) g_width = atoi(argv[i + 1]);
        else if (!strcmp(argv[i], "--opcode-at")) g_opcode_at = atoi(argv[i + 1]);
        else if (!strcmp(argv[i], "--guard")) g_guard = atoi(argv[i + 1]);
        else if (!strcmp(argv[i], "--operands")) g_sm86 = !strcmp(argv[i + 1], "sm86");
        else if (!strcmp(argv[i], "--more-roots")) g_more_roots = argv[i + 1];
        else if (!strcmp(argv[i], "--overlay")) overlays[overlay_count < 8 ? overlay_count++ : 7] = argv[i + 1];
        else if (!strcmp(argv[i], "--a64")) {
            g_a64 = 1;
            --i; /* a flag: no value */
        }
        else if (!strcmp(argv[i], "--arm32")) {
            g_a64 = 2;
            --i;
        }
        else break;
    }
    if (g_a64 == 2) {
        if (!roots || !enc_path || !stubs_path || i >= argc) {
            fputs("usage: sailscaf --arm32 --roots FILE [--more-roots FILE] [--names FILE] --enc OUT --stubs OUT SAIL...\n",
                  stderr);
            return 2;
        }
        g_opcode_at = 0;
        g_guard = -1;
        for (; i < argc; ++i) sg_parse_file(argv[i], 0);
        for (int o = 0; o < overlay_count; ++o) sg_parse_file(overlays[o], 1);
        return arm32_main(roots, names_path, enc_path, stubs_path);
    }
    if (g_a64) {
        if (!roots || !enc_path || !stubs_path || i >= argc) {
            fputs("usage: sailscaf --a64 --roots FILE [--names FILE] --enc OUT --stubs OUT SAIL... [--overlay SAIL]...\n",
                  stderr);
            return 2;
        }
        g_width = 32;
        g_opcode_at = 0;
        g_guard = -1;
        for (; i < argc; ++i) sg_parse_file(argv[i], 0);
        for (int o = 0; o < overlay_count; ++o) sg_parse_file(overlays[o], 1);
        return a64_main(roots, names_path, enc_path, stubs_path);
    }
    if (!isa || !decode || !roots || !enc_path || !stubs_path || i >= argc) {
        fputs("usage: sailscaf --isa NAME --decode FILE --roots FILE [--names FILE] --enc OUT --stubs OUT SAIL...\n", stderr);
        return 2;
    }
    for (; i < argc; ++i) sg_parse_file(argv[i], 0);
    if (names_path) read_names(names_path);
    read_decode(decode);

    FILE* enc = fopen(enc_path, "w");
    /* the stubs are people's work once written: a new file only where none is */
    FILE* stubs = fopen(stubs_path, "r");
    if (stubs) {
        fclose(stubs);
        fprintf(stderr, "sailscaf: %s exists, its stubs go to /dev/null\n", stubs_path);
        stubs_path = "/dev/null";
    }
    stubs = fopen(stubs_path, "w");
    if (!enc || !stubs) return fprintf(stderr, "sailscaf: cannot write the output\n"), 1;
    fprintf(enc, ";;;; enc.lisp - %s encodings (generated by tools/sailscaf, do not edit).\n"
                 ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n"
                 ";;;; From ScarletNX's Sail and decode file (GPL-3.0-or-later): the opcode bits of each form, and the\n"
                 ";;;; fields its Sail reads under that form. Bits nothing reads are '.'.\n\n(in-package :isa.%s)\n\n",
            isa, isa);
    fprintf(stubs, ";;;; stubs.lisp - %s semantics to write (generated by tools/sailscaf; not loaded).\n"
                   ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n"
                   ";;;; Copy a stub into the ISA's semantics, write its body in the normalized vocabulary\n"
                   ";;;; (docs/norm.md: REG, SET-REG, REG-FIELD, SET-REG-FIELDS, MEM, SET-MEM, RAISE) from the\n"
                   ";;;; Sail above it, and remove (todo). Each primitive the Sail calls is listed with its form.\n"
                   "\n(in-package :isa.%s)\n",
            isa, isa);

    /* the roots: "op FN O_NAME..." lines, and "include FILE" beside the roots file */
    char dir[512];
    snprintf(dir, sizeof dir, "%s", roots);
    char* slash = strrchr(dir, '/');
    if (slash) slash[1] = 0;
    else dir[0] = 0;
    const char* stack[16];
    int depth = 0;
    stack[depth++] = roots;
    char* texts[16];
    int text_count = 0;
    char* pending[256];
    int pending_count = 0;
    /* expand the includes in order, depth first */
    while (depth) {
        const char* path = stack[--depth];
        size_t size;
        char* text = sg_read(path, &size);
        texts[text_count++] = text;
        char* lines[1024];
        int line_count = 0;
        for (char* line = strtok(text, "\n"); line && line_count < 1024; line = strtok(NULL, "\n")) lines[line_count++] = line;
        /* includes are pushed in reverse so the first is read first; ops keep their place before them */
        for (int l = 0; l < line_count; ++l) {
            if (!strncmp(lines[l], "op ", 3) && pending_count < 256) pending[pending_count++] = lines[l];
        }
        for (int l = line_count - 1; l >= 0; --l)
            if (!strncmp(lines[l], "include ", 8) && depth < 16) {
                char* full = sg_alloc(strlen(dir) + strlen(lines[l]) + 1);
                sprintf(full, "%s%s", dir, lines[l] + 8);
                stack[depth++] = full;
            }
        if (text_count >= 16) break;
    }

    int forms = 0;
    for (int p = 0; p < pending_count; ++p) {
        char line[1024];
        snprintf(line, sizeof line, "%s", pending[p]);
        char* save = NULL;
        strtok_r(line, " ", &save);
        char* fn = strtok_r(NULL, " ", &save);
        char exec[128];
        snprintf(exec, sizeof exec, "execute_%s", fn);
        unsigned d = sg_find(exec, D_FUNCTION);
        if (!d) {
            fprintf(stderr, "sailscaf: no %s\n", exec);
            continue;
        }
        const SgDef* def = &g_parse.defs[d];
        const SgFile* file = &g_parse.files[def->source];
        const char* base = strrchr(sg_str(def->file), '/');
        fprintf(stubs, "\n;;; ---- %s (%s:%u) ----\n", exec, base ? base + 1 : sg_str(def->file), def->line);
        /* the Sail, with the comment before it, as a comment; a column-0 comment after the function's first line
           starts the next definition's text */
        size_t end = def->text_end;
        const char* fn_at = strstr(file->text + def->text_start, "function");
        if (fn_at) {
            for (size_t c = (size_t)(fn_at - file->text); c + 2 < end; ++c)
                if (file->text[c] == '\n' && file->text[c + 1] == '/' && file->text[c + 2] == '*') {
                    end = c;
                    break;
                }
        }
        while (end > def->text_start && (file->text[end - 1] == '\n' || file->text[end - 1] == ' ')) --end;
        fputs(";; ", stubs);
        for (size_t c = def->text_start; c < end; ++c) {
            fputc(file->text[c], stubs);
            if (file->text[c] == '\n') fputs(";; ", stubs);
        }
        fputc('\n', stubs);
        long long k = 0;
        for (char* o = strtok_r(NULL, " ", &save); o; o = strtok_r(NULL, " ", &save), ++k) {
            const char* opname = !strncmp(o, "O_", 2) ? o + 2 : !strncmp(o, "SM86_", 5) ? o + 5 : o;
            int lines = 0;
            for (int x = 0; x < g_op_count; ++x) lines += !strcmp(g_ops[x].name, opname);
            if (!lines) {
                fprintf(stderr, "sailscaf: %s is not in the decode file\n", opname);
                continue;
            }
            for (int line = 0; line < g_op_count; ++line) {
            const Opcode* op = &g_ops[line];
            if (strcmp(op->name, opname)) continue;
            memset(&g_walk, 0, sizeof g_walk);
            g_env_count = 0;
            /* SM86's ALU form: bits 9-11 of the pattern (its 16 characters run from bit 15), which is the Sail's
               Form() there (sm86.sail); SM53's Form() is the opcode's place on the roots line */
            int form = -1;
            if (g_sm86 && lines > 1) {
                form = 0;
                for (int b = 0; b < 3; ++b) form = form * 2 + (op->bits[4 + b] == '1');
            }
            g_form = g_sm86 ? form : k;
            walk(def->body, 0);
            if (form >= 1) sm86_operands(form);
            apply_names(opname, fn);
            char enc_text[640], name[48];
            encoding(enc_text, op);
            lisp_name(name, sizeof name, opname);
            if (form >= 1) {
                static const char* suffix[8] = {"", "-rr", "-ri", "-rc", "-ir", "-cr", "-ur", "-ru"};
                strncat(name, suffix[form], sizeof name - strlen(name) - 1);
            }
            fprintf(enc, "(def%senc %s \"%s\" :sail \"%s\" :form %lld)\n", isa, name, enc_text, exec, k);
            fprintf(stubs, "(def%s %s (:doc \"%s\")\n", isa, name, opname);
            for (int x = 0; x < g_walk.dropped_count; ++x)
                fprintf(stubs, "  ;; unnamed: (bit-field insn %d %d), the Sail's %s\n", g_walk.dropped[x].lo,
                        g_walk.dropped[x].n, g_walk.dropped[x].name);
            if (g_walk.prim_count) {
                fputs("  ;; the translator's primitives it calls:", stubs);
                for (int x = 0; x < g_walk.prim_count; ++x) fprintf(stubs, " %s", sg_str(g_walk.prims[x]));
                fputc('\n', stubs);
                for (int x = 0; x < g_walk.prim_count; ++x) {
                    const char* form = norm_form(sg_str(g_walk.prims[x]));
                    if (form) fprintf(stubs, "  ;;   %s: %s\n", sg_str(g_walk.prims[x]), form);
                }
            }
            fputs("  (todo))\n", stubs);
            ++forms;
            }
        }
    }
    fclose(enc);
    fclose(stubs);
    for (int t = 0; t < text_count; ++t) free(texts[t]);
    fprintf(stderr, "sailscaf: %d forms\n", forms);
    return 0;
}
