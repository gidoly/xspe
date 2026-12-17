/* SPDX-License-Identifier: GPL-3.0-or-later */
/* sm53_witness: the places of the SM53 fields that tools/sailscaf/sm53.names names (in src/isa/sm53/gen/enc.lisp:
   the flow's, which ScarletNX's Sail does not read, and the attribute and system value instructions') against two
   independent sources, both MIT and read as facts only: Mesa's GM107 emitter ([MESAGM107] nv50_ir_emit_gm107.cpp)
   and envytools' GM107 disassembler ([ENVYGM107] gm107.c). For each claim:

   - enc.lisp's encoding has the field at its bit and width;
   - Mesa's emitter function has each text (spaces ignored), for example "emitField(0x14,24," for a field of 24 bits
     at 20, or "emitInsn(0xe2900000,false)" for an opcode written with no guard;
   - envytools' table has a line of the mnemonic with each text, and with NOPRED, none with "T(pred)".

   This checks the field positions, not the semantics. (Mesa's emitCond5 writes 4 bits through emitCond4, envytools
   masks 5: both put the test at 0.) Usage: witness ENC.lisp MESA.cpp ENVY.c (the test's cmake script passes the
   files of the checkouts that XSPE_MESA_DIR and XSPE_ENVYTOOLS_DIR name). */
#include "../witness.h"

struct claim {
    const char* enc;   /* the encoding in enc.lisp */
    const char* field; /* its field, or NULL for a claim about the guard only */
    int lo, width;
    const char* mesa_fn;   /* CodeEmitterGM107::<fn>(), or NULL where Mesa emits no such instruction */
    const char* mesa[3];   /* texts its body must hold */
    const char* envy;      /* the mnemonic of envytools' table */
    const char* envy_has;  /* a text of that line */
    int nopred;            /* 1: no guard (Mesa's emitInsn(..., false); no T(pred) in envytools) */
};

#define TARGET24 "emitField(0x14,24,"
#define ADDR32 "emitField(0x14,32,"
#define COND5 "emitCond5(0x00,CC_TR)"
#define CBUF5 "emitField(0x05,1,1)"
static const struct claim claims[] = {
    {"bra", "target", 20, 24, "emitBRA", {"emitInsn(0xe2400000)", TARGET24}, "bra", "BTARG", 0},
    {"bra", "cc-test", 0, 5, "emitBRA", {COND5}, "bra", "T(f0f8_0)", 0},
    {"bra", "cbuf-form", 5, 1, "emitBRA", {CBUF5}, "bra", "0xe240000000000020ull,0xfff0000000000020ull", 0},
    {"brx", "target", 20, 24, "emitBRA", {"emitInsn(0xe2500000)", TARGET24}, "brx", "S24_20", 0},
    {"brx", "cc-test", 0, 5, "emitBRA", {COND5}, "brx", "T(f0f8_0)", 0},
    {"brx", "cbuf-form", 5, 1, "emitBRA", {CBUF5}, "brx", "0xe250000000000020ull,0xfff0000000000020ull", 0},
    {"jmp", "addr", 20, 32, "emitBRA", {"emitInsn(0xe2100000)", ADDR32}, "jmp", "U32_20", 0},
    {"jmp", "cc-test", 0, 5, "emitBRA", {COND5}, "jmp", "T(f0f8_0)", 0},
    {"jmp", "cbuf-form", 5, 1, "emitBRA", {CBUF5}, "jmp", "0xe210000000000020ull,0xfff0000000000020ull", 0},
    {"jmx", "addr", 20, 32, "emitBRA", {"emitInsn(0xe2000000)", ADDR32}, "jmx", "S32_20", 0},
    {"jmx", "cc-test", 0, 5, "emitBRA", {COND5}, "jmx", "T(f0f8_0)", 0},
    {"jmx", "cbuf-form", 5, 1, "emitBRA", {CBUF5}, "jmx", "0xe200000000000020ull,0xfff0000000000020ull", 0},
    {"cal", "target", 20, 24, "emitCAL", {"emitInsn(0xe2600000,false)", TARGET24}, "cal", "BTARG", 1},
    {"cal", "cbuf-form", 5, 1, "emitCAL", {CBUF5}, "cal", "0xe260000000000020ull,0xfff0000000000020ull", 1},
    /* JCAL: Mesa writes no guard, envytools reads one (flow.lisp: guarded, a HYPOTHESIS) */
    {"jcal", "addr", 20, 32, "emitCAL", {"emitInsn(0xe2200000,false)", ADDR32}, "jcal", "U32_20", 0},
    {"jcal", "cbuf-form", 5, 1, "emitCAL", {CBUF5}, "jcal", "0xe220000000000020ull,0xfff0000000000020ull", 0},
    {"pret", "target", 20, 24, "emitPRET", {"emitInsn(0xe2700000,false)", TARGET24}, "pret", "BTARG", 1},
    {"pret", "cbuf-form", 5, 1, "emitPRET", {CBUF5}, "pret", "0xe270000000000020ull,0xfff0000000000020ull", 1},
    {"ssy", "target", 20, 24, "emitSSY", {"emitInsn(0xe2900000,false)", TARGET24}, "ssy", "BTARG", 1},
    {"ssy", "cbuf-form", 5, 1, "emitSSY", {CBUF5}, "ssy", "0xe290000000000020ull,0xfff0000000000020ull", 1},
    {"pbk", "target", 20, 24, "emitPBK", {"emitInsn(0xe2a00000,false)", TARGET24}, "pbk", "BTARG", 1},
    {"pbk", "cbuf-form", 5, 1, "emitPBK", {CBUF5}, "pbk", "0xe2a0000000000020ull,0xfff0000000000020ull", 1},
    {"pcnt", "target", 20, 24, "emitPCNT", {"emitInsn(0xe2b00000,false)", TARGET24}, "pcnt", "BTARG", 1},
    {"pcnt", "cbuf-form", 5, 1, "emitPCNT", {CBUF5}, "pcnt", "0xe2b0000000000020ull,0xfff0000000000020ull", 1},
    /* PEXIT: Mesa does not emit it; envytools only */
    {"pexit", "target", 20, 24, NULL, {NULL}, "pexit", "BTARG", 0},
    {"sync", "cc-test", 0, 5, "emitSYNC", {"emitInsn(0xf0f80000)", COND5}, "sync", "T(f0f8_0)", 0},
    {"brk", "cc-test", 0, 5, "emitBRK", {"emitInsn(0xe3400000)", COND5}, "brk", "T(f0f8_0)", 0},
    {"cont", "cc-test", 0, 5, "emitCONT", {"emitInsn(0xe3500000)", COND5}, "cont", "T(f0f8_0)", 0},
    {"ret", "cc-test", 0, 5, "emitRET", {"emitInsn(0xe3200000)", COND5}, "ret", "T(f0f8_0)", 0},
    {"exit", "cc-test", 0, 5, "emitEXIT", {"emitInsn(0xe3000000)", COND5}, "exit", "T(f0f8_0)", 0},
    {"kil", "cc-test", 0, 5, "emitKIL", {"emitInsn(0xe3300000)", COND5}, "kil", "T(f0f8_0)", 0},
    /* the attributes and system values (io.lisp). envytools names ALD "ld", AST "st" and S2R "mov" */
    {"ald", "size", 47, 2, "emitALD", {"emitInsn(0xefd80000)", "emitField(0x2f,2,"},
     "ld", "ON(32,o),ON(31,p),T(eff0_0)", 0},
    {"ald", "rc", 39, 8, "emitALD", {"emitGPR(0x27,"}, "ld", "T(eff0_0),REG_00,AMEM,REG_39", 0},
    {"ald", "output", 32, 1, "emitALD", {"emitO(0x20)"}, "ld", "ON(32,o)", 0},
    {"ald", "patch", 31, 1, "emitALD", {"emitP(0x1f)"}, "ld", "ON(32,o),ON(31,p)", 0},
    {"ald", "offset", 20, 10, "emitALD", {"emitADDR(0x08,20,10,0,"}, "ld", "T(eff0_0),REG_00,AMEM", 0},
    {"ald", "ra", 8, 8, "emitALD", {"emitADDR(0x08,"}, "ld", "T(eff0_0),REG_00,AMEM", 0},
    {"ast", "size", 47, 2, "emitAST", {"emitInsn(0xeff00000)", "emitField(0x2f,2,"},
     "st", "ON(31,p),T(eff0_0),AMEM", 0},
    {"ast", "rc", 39, 8, "emitAST", {"emitGPR(0x27,"}, "st", "AMEM,REG_00,REG_39", 0},
    {"ast", "patch", 31, 1, "emitAST", {"emitP(0x1f)"}, "st", "ON(31,p),T(eff0_0)", 0},
    {"ast", "offset", 20, 10, "emitAST", {"emitADDR(0x08,20,10,0,"}, "st", "T(eff0_0),AMEM", 0},
    {"ast", "ra", 8, 8, "emitAST", {"emitADDR(0x08,"}, "st", "T(eff0_0),AMEM", 0},
    {"ipa", "mode", 54, 2, "emitIPA", {"emitInsn(0xe0000000)", "emitField(0x36,2,ipam)"}, "ipa", "T(e000_0)", 0},
    {"ipa", "sample", 52, 2, "emitIPA", {"emitField(0x34,2,ipas)"}, "ipa", "T(e000_1)", 0},
    {"ipa", "sat", 51, 1, "emitIPA", {"emitSAT(0x33)"}, "ipa", "ON(51,sat)", 0},
    {"ipa", "pred-d", 47, 3, "emitIPA", {"emitField(0x2f,3,7)"}, "ipa", "T(pred47)", 0},
    {"ipa", "rc", 39, 8, "emitIPA", {"emitGPR(0x27"}, "ipa", "REG_39", 0},
    /* IDX: Mesa sets bit 38 when Ra is not RZ (code[1] bit 6), envytools reads a second form there */
    {"ipa", "idx", 38, 1, "emitIPA", {"code[1]|=0x00000040"}, "ipa", "N(\"idx\")", 0},
    {"ipa", "attr", 28, 10, "emitIPA", {"emitADDR(0x08,0x1c,10,0,"}, "ipa", "AMEM28", 0},
    {"out-r", "emit", 39, 1, "emitOUT", {"emitInsn(0xfbe00000)", "emitField(0x27,2,(cut<<1)|emit)"},
     "out", "T(fbe0_0)", 0},
    {"out-r", "cut", 40, 1, "emitOUT", {"emitField(0x27,2,(cut<<1)|emit)"}, "out", "T(fbe0_0)", 0},
    {"out-r", "ra", 8, 8, "emitOUT", {"emitGPR(0x08,insn->src(0))"}, "out", "REG_00,REG_08", 0},
    {"pixld", "mode", 31, 3, "emitPIXLD", {"emitInsn(0xefe80000)", "emitField(0x1f,3,insn->subOp)"},
     "pixld", "T(efe8_0)", 0},
    {"pixld", "pred-d", 45, 3, "emitPIXLD", {"emitPRED(0x2d)"}, "pixld", "PRED45", 0},
    {"pixld", "ra", 8, 8, "emitPIXLD", {"emitGPR(0x08,insn->src(0))"}, "pixld", "PLDMEM", 0},
    /* PIXLD's signed byte at 20: envytools only (pldmem_imm), Mesa writes none */
    {"pixld", "offset", 20, 8, NULL, {NULL}, "pixld", "PLDMEM", 0},
    {"s2r", "sr", 20, 8, "emitS2R", {"emitInsn(0xf0c80000)", "emitSYS(0x14,"}, "mov", "SYS_20", 0},
    /* SHF's condition code write and its X and HI bits (int.lisp refuses both), ICMP's test and signedness */
    {"shf-lr", "cc", 47, 1, "emitSHF", {"emitCC(0x2f)"}, "shf", "ON(47,cc)", 0},
    {"shf-rr", "xmode", 48, 2, "emitSHF", {"emitX(0x31)", "emitField(0x30,1,"}, "shf", "T(5cf8_0)", 0},
    {"icmp-r", "cmp", 49, 3, "emitICMP", {"emitCond3(0x31,cc)"}, "icmp", "T(5b60_0)", 0},
    {"icmp-r", "signed", 48, 1, "emitICMP", {"emitField(0x30,1,isSignedType"}, "icmp", "T(5c30_0)", 0},
};

/* Mesa's body of CodeEmitterGM107::FN(), squeezed */
static char* mesa_body(const char* mesa, const char* fn) {
    char key[96];
    const char *p, *e;
    snprintf(key, sizeof key, "CodeEmitterGM107::%s()\n{", fn);
    p = strstr(mesa, key);
    if (!p) return NULL;
    e = strstr(p, "\n}\n");
    return e ? squeeze(p, (size_t)(e - p)) : NULL;
}

/* envytools' table line of MNEMONIC that holds HAS, squeezed; with NOPRED, every line of it must lack T(pred) */
static int envy_line(const char* envy, const char* mnemonic, const char* has, int nopred) {
    char name[32];
    const char* p = envy;
    int found = 0, pred = 0;
    snprintf(name, sizeof name, "\"%s\")", mnemonic);
    while ((p = strchr(p, '\n')) != NULL) {
        const char* e;
        char* line;
        p++;
        e = strchr(p, '\n');
        if (!e) break;
        line = squeeze(p, (size_t)(e - p));
        if (!strncmp(line, "{0x", 3) && strstr(line, name)) {
            if (strstr(line, has)) found = 1;
            if (strstr(line, "T(pred)")) pred = 1;
        }
        free(line);
    }
    return found && !(nopred && pred);
}

int main(int argc, char** argv) {
    char *lisp, *mesa, *envy;
    size_t i;
    int bad = 0;
    if (argc != 4) {
        fprintf(stderr, "usage: witness ENC.lisp MESA.cpp ENVY.c\n");
        return 2;
    }
    lisp = slurp(argv[1]);
    mesa = slurp(argv[2]);
    envy = slurp(argv[3]);
    for (i = 0; i < sizeof claims / sizeof claims[0]; i++) {
        const struct claim* c = &claims[i];
        int lo = -1, width = -1, ok_enc, ok_mesa = 1, ok_envy, k;
        ok_enc = !enc_field(lisp, "defsm53enc", 64, c->enc, c->field, &lo, &width) && lo == c->lo && width == c->width;
        if (c->mesa_fn) {
            char* body = mesa_body(mesa, c->mesa_fn);
            ok_mesa = body != NULL;
            for (k = 0; ok_mesa && k < 3 && c->mesa[k]; k++) ok_mesa = strstr(body, c->mesa[k]) != NULL;
            free(body);
        }
        ok_envy = envy_line(envy, c->envy, c->envy_has, c->nopred);
        printf("%-6s %-10s %2d:%-2d enc %s, mesa %s, envytools %s%s\n", c->enc, c->field, c->lo, c->width,
               ok_enc ? "ok" : "WRONG", c->mesa_fn ? (ok_mesa ? "ok" : "WRONG") : "-", ok_envy ? "ok" : "WRONG",
               c->nopred ? " (no guard)" : "");
        bad += !ok_enc || !ok_mesa || !ok_envy;
    }
    if (bad) {
        printf("FAIL: %d claims\n", bad);
        return 1;
    }
    printf("PASS: %d fields, each as Mesa's GM107 emitter and envytools place it\n",
           (int)(sizeof claims / sizeof claims[0]));
    return 0;
}
