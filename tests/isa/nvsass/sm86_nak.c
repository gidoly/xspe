/* SPDX-License-Identifier: GPL-3.0-or-later */
/* sm86_enc_nak: the places of the SM86 fields in src/isa/nvsass/gen/sm86-enc.lisp (the Sail's, and the ones that
   tools/sailscaf/sm86.names adds) against Mesa's NAK SM70 encoder ([NAK] sm70_encode.rs, MIT, read as facts
   only). For each claim:

   - enc.lisp's encoding has the field at its bit and width (no field: a claim about NAK only, for example bit 91
     of a uniform ALU instruction, which is in no field);
   - NAK's body has each text, blanks and line ends ignored. The body is that of "impl SM70Op for OpX {" (to its
     closing brace at the start of a line) or of a method "fn name(" (to its closing brace at 4 columns).

   This checks the field places, not the semantics. NAK gives no SM86 ULDC.IDX: its uniform LDC with a register
   offset is opcode 0x7ac on SM100 and later only (OpLdc), so ULDC.IDX (0xabb) has ScarletNX's decode as its only
   source. Usage: nak ENC.lisp SM70_ENCODE.rs (the test's cmake script passes the file of the checkout that
   XSPE_MESA_DIR names). */
#include "../witness.h"

struct claim {
    const char* enc;   /* the encoding in enc.lisp, or NULL for a claim about NAK only */
    const char* field; /* its field */
    int lo, width;
    const char* nak;   /* "OpX" for impl SM70Op for OpX, or "fn name" for a method */
    const char* has[3]; /* texts its body must hold */
};

static const struct claim claims[] = {
    {"iadd3-rr", "p", 81, 3, "OpIAdd3", {"set_pred_dst(81..84,&self.overflow[0])"}},
    {"iadd3-rr", "q", 84, 3, "OpIAdd3", {"set_pred_dst(84..87,&self.overflow[1])"}},
    {"iadd3-rr", "x", 74, 1, "OpIAdd3X", {"set_bit(74,true)"}},
    {"iadd3-rr", "carry-1", 87, 3, "OpIAdd3X", {"set_pred_src(87..90,90,&self.carry[0])"}},
    {"iadd3-rr", "carry-1-not", 90, 1, "OpIAdd3X", {"set_pred_src(87..90,90,&self.carry[0])"}},
    {"iadd3-rr", "carry-0", 77, 3, "OpIAdd3X", {"set_pred_src(77..80,80,&self.carry[1])"}},
    {"iadd3-rr", "carry-0-not", 80, 1, "OpIAdd3X", {"set_pred_src(77..80,80,&self.carry[1])"}},
    {"imad-rr", "p", 81, 3, "OpIMad", {"set_pred_dst(81..84,&Dst::None)"}},
    {"imad-wide-rr", "signed", 73, 1, "OpIMad64", {"set_bit(73,self.signed)"}},
    {"imnmx-rr", "x", 74, 1, "OpIMnMx", {"set_bit(74,false)"}},
    {"imnmx-rr", "pred-x", 77, 3, "OpIMnMx", {"set_pred_src(77..80,80,&false.into())"}},
    {"imnmx-rr", "pred-x-not", 80, 1, "OpIMnMx", {"set_pred_src(77..80,80,&false.into())"}},
    {"imnmx-rr", "pred-s", 87, 3, "OpIMnMx", {"set_pred_src(87..90,90,&self.min)"}},
    {"imnmx-rr", "signed", 73, 1, "OpIMnMx", {"set_bit(73,matchself.cmp_type"}},
    {"flo-rr", "sh", 74, 1, "OpFlo", {"set_field(74..75,self.return_shift_amountasu8)"}},
    {"flo-rr", "signed", 73, 1, "OpFlo", {"set_field(73..74,self.signedasu8)"}},
    {"flo-rr", "inv", 63, 1, "OpFlo", {"set_field(63..64,not_mod)"}},
    {"popc-rr", "inv", 63, 1, "OpPopC", {"set_field(63..64,not_mod)"}},
    {"lea-rr", "neg", 72, 1, "OpLea", {"set_bit(72,self.intermediate_mod.is_ineg())"}},
    {"lea-rr", "shift", 75, 5, "OpLea", {"set_field(75..80,self.shift)"}},
    {"lea-rr", "hi", 80, 1, "OpLea", {"set_bit(80,self.dst_high)"}},
    {"lea-rr", "p", 81, 3, "OpLea", {"set_pred_dst(81..84,&self.overflow)"}},
    {"lea-rr", "x", 74, 1, "OpLeaX", {"set_bit(74,true)"}},
    {"lea-rr", "carry-1", 87, 3, "OpLeaX", {"set_pred_src(87..90,90,&self.carry)"}},
    {"lop3-rr", "lut", 72, 8, "OpLop3", {"set_field(72..80,self.op.lut)"}},
    {"lop3-rr", "pand", 80, 1, "OpLop3", {"set_bit(80,false)"}},
    {"lop3-rr", "pred-d", 81, 3, "OpLop3", {"set_field(81..84,7_u32)"}},
    {"lop3-rr", "pred-s-all", 87, 4, "OpLop3", {"set_pred_src(87..90,90,&SrcRef::False.into())"}},
    {"shf-rr", "dtype", 73, 2, "OpShf", {"set_field(73..75,"}},
    {"shf-rr", "w", 75, 1, "OpShf", {"set_bit(75,self.wrap)"}},
    {"shf-rr", "right", 76, 1, "OpShf", {"set_bit(76,self.right)"}},
    {"shf-rr", "hi", 80, 1, "OpShf", {"set_bit(80,self.dst_high)"}},
    {"isetp-rr", "ex", 72, 1, "OpISetP", {"set_bit(72,self.ex)"}},
    {"isetp-rr", "signed", 73, 1, "OpISetP", {"set_field(73..74,matchself.cmp_type"}},
    {"isetp-rr", "bop", 74, 2, "OpISetP", {"set_pred_set_op(74..76,self.set_op)"}},
    {"isetp-rr", "cmp", 76, 3, "OpISetP", {"set_int_cmp_op(76..79,self.cmp_op)"}},
    {"isetp-rr", "pred-lo", 68, 3, "OpISetP", {"set_pred_src(68..71,71,&self.low_cmp)"}},
    {"isetp-rr", "pred-s", 87, 3, "OpISetP", {"set_pred_src(87..90,90,&self.accum)"}},
    {"isetp-rr", "pred-d", 81, 3, "OpISetP", {"set_pred_dst(81..84,"}},
    {"isetp-rr", "pred-dn", 84, 3, "OpISetP", {"set_pred_dst(84..87,"}},
    {"plop3", "lut1", 16, 8, "OpPLop3", {"set_field(16..24,self.ops[1].lut)"}},
    {"plop3", "lut0-lo", 64, 3, "OpPLop3", {"set_field(64..67,self.ops[0].lut&0x7)"}},
    {"plop3", "lut0-hi", 72, 5, "OpPLop3", {"set_field(72..77,self.ops[0].lut>>3)"}},
    {"plop3", "pred-a", 87, 3, "OpPLop3", {"set_pred_src(87..90,90,&self.srcs[0])"}},
    {"plop3", "pred-b", 77, 3, "OpPLop3", {"set_pred_src(77..80,80,&self.srcs[1])"}},
    {"plop3", "pred-c", 68, 3, "OpPLop3", {"set_pred_src(68..71,71,&self.srcs[2])"}},
    {"plop3", "pred-d", 81, 3, "OpPLop3", {"set_pred_dst(81..84,&self.dsts[0])"}},
    {"sgxt-rr", "signed", 73, 1, "OpSgxt", {"set_bit(73,self.signed)"}},
    {"prmt-rr", "mode", 72, 3, "OpPrmt", {"set_field(72..75,matchself.mode"}},
    {"mov-rr", "lanes", 72, 4, "OpMov", {"set_field(72..76,self.quad_lanes)"}},
    {"r2ur", "ra", 24, 8, "OpR2UR", {"set_opcode(0x3c2)", "set_reg_src(24..32,&self.src)", "set_udst(&self.dst)"}},
    {"r2ur", "urd", 16, 6, "fn set_udst", {"set_ureg(16,"}},
    {"s2r", "sr", 72, 8, "OpS2R", {"set_field(72..80,self.idx)"}},
    {"cs2r", "sr", 72, 8, "OpCS2R", {"set_field(72..80,self.idx)"}},
    {"cs2r", "wide", 80, 1, "OpCS2R", {"set_bit(80,"}},
    {"ald", "ra", 24, 8, "OpALd", {"set_reg_src(24..32,&self.offset)"}},
    {"ald", "vtx", 32, 8, "OpALd", {"set_reg_src(32..40,&self.vtx)"}},
    {"ald", "addr", 40, 10, "OpALd", {"set_field(40..50,self.addr)"}},
    {"ald", "size", 74, 2, "OpALd", {"set_field(74..76,self.comps-1)"}},
    {"ald", "patch-phys", 76, 2, "OpALd", {"set_field(76..77,self.patch)"}},
    {"ald", "output", 79, 1, "OpALd", {"set_field(79..80,self.output)"}},
    {"ast", "data", 32, 8, "OpASt", {"set_reg_src(32..40,&self.data)"}},
    {"ast", "vtx", 64, 8, "OpASt", {"set_reg_src(64..72,&self.vtx)"}},
    {"ipa", "attr", 64, 8, "OpIpa", {"set_field(64..72,self.addr>>2)"}},
    {"ipa", "loc", 76, 2, "OpIpa", {"76..78,"}},
    {"ipa", "freq", 78, 2, "OpIpa", {"78..80,"}},
    {"ipa", "roff", 32, 8, "OpIpa", {"set_reg_src(32..40,&self.offset)"}},
    {"ipa", "pred-d", 81, 3, "OpIpa", {"set_pred_dst(81..84,&Dst::None)"}},
    /* ULDC: OpLdc's uniform form before SM100, bound (bit 91 clear); the bank and the offset as LDC's */
    {"uldc", "bindless", 91, 1, "OpLdc", {"set_opcode(0xab9)", "set_bit(91,false)", "set_bit(91,true);//Bindless"}},
    {"uldc", "type", 73, 3, "OpLdc", {"set_mem_type(73..76,self.mem_type)"}},
    {"uldc", "bank", 54, 5, "OpLdc", {"set_field(54..59,idx)"}},
    {"uldc", "offset", 38, 16, "OpLdc", {"set_field(38..54,cb.offset)"}},
    {"uldc", "urd", 16, 6, "OpLdc", {"set_udst(&self.dst)"}},
    /* a lane's ALU instruction: a constant at 32-58 (encode_alu_cb, set_src_cb), its bindless bit at 91; a uniform
       register at 32 (encode_alu_ureg) sets bit 91; a uniform ALU instruction sets bit 91 */
    {"iadd3-cr", "cbuf-offset", 38, 16, "fn set_src_cb", {"v.set_field(6..22,cb.offset)"}},
    {"iadd3-cr", "cbuf-bank", 54, 5, "fn set_src_cb", {"v.set_field(22..27,idx)"}},
    {"iadd3-cr", "cbuf-cx", 91, 1, "fn encode_alu_cb", {"self.set_src_cb(32..59,91,&cb.cb)"}},
    {"iadd3-ur", "ub", 32, 6, "fn encode_alu_ureg", {"self.set_ureg(32,reg.reg)", "self.set_bit(91,true)"}},
    {NULL, NULL, 0, 0, "fn encode_ualu_base", {"//AlluniformALUrequiresbit91set", "self.set_bit(91,true)"}},
};

/* NAK's body of NAME ("OpX" or "fn name"), squeezed with its line ends */
static char* nak_body(const char* nak, const char* name) {
    char key[96];
    const char *p, *e;
    int method = !strncmp(name, "fn ", 3);
    if (method)
        snprintf(key, sizeof key, "    %s(", name);
    else
        snprintf(key, sizeof key, "impl SM70Op for %s {", name);
    p = strstr(nak, key);
    if (!p) return NULL;
    e = strstr(p, method ? "\n    }\n" : "\n}\n");
    return e ? squeeze_text(p, (size_t)(e - p), 1) : NULL;
}

int main(int argc, char** argv) {
    char *lisp, *nak;
    size_t i;
    int bad = 0;
    if (argc != 3) {
        fprintf(stderr, "usage: nak ENC.lisp SM70_ENCODE.rs\n");
        return 2;
    }
    lisp = slurp(argv[1]);
    nak = slurp(argv[2]);
    for (i = 0; i < sizeof claims / sizeof claims[0]; i++) {
        const struct claim* c = &claims[i];
        int lo = -1, width = -1, ok_enc = 1, ok_nak, k;
        char* body = nak_body(nak, c->nak);
        if (c->enc)
            ok_enc = !enc_field(lisp, "defsm86enc", 128, c->enc, c->field, &lo, &width) && lo == c->lo &&
                     width == c->width;
        ok_nak = body != NULL;
        for (k = 0; ok_nak && k < 3 && c->has[k]; k++) ok_nak = strstr(body, c->has[k]) != NULL;
        free(body);
        printf("%-12s %-12s %2d:%-2d enc %s, nak %s (%s)\n", c->enc ? c->enc : "-", c->field ? c->field : "-", c->lo,
               c->width, c->enc ? (ok_enc ? "ok" : "WRONG") : "-", ok_nak ? "ok" : "WRONG", c->nak);
        bad += !ok_enc || !ok_nak;
    }
    if (bad) {
        printf("FAIL: %d claims\n", bad);
        return 1;
    }
    printf("PASS: %d claims, each field as NAK's SM70 encoder places it\n", (int)(sizeof claims / sizeof claims[0]));
    return 0;
}
