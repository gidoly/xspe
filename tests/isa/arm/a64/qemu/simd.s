// SPDX-License-Identifier: GPL-3.0-or-later
// A64's SIMD and FP against qemu-aarch64 (simd.cmake): `simd` runs the same
// words in qemu-aarch64 -cpu cortex-a57 (swrap.s calls it) and in xspe's
// interpreter (simd.lisp), with x0 the record buffer. After each checked
// instruction a record of 32 bytes goes to the buffer: V0 (or x0 and 0),
// FPSR and NZCV; FPSR is then cleared. It returns the bytes written in x0.
// The operands come from the table at the end (x27): pairs of vectors of
// edge values, NaNs with payloads in both orders, infinities, zeros of both
// signs, the largest and least normal numbers, subnormals, ties. The FP
// groups run under five FPCR values: 0, DN and FZ, RP, RM, FZ and RZ.
        .text
        .global simd
simd:   mov     x26, x0
        mov     x28, x0
        adr     x27, table
        msr     fpsr, xzr
        msr     nzcv, xzr

// a record of Vv: the register, FPSR, NZCV
.macro CHECK v
        str     q\v, [x28], #16
        mrs     x9, fpsr
        mrs     x10, nzcv
        stp     x9, x10, [x28], #16
        msr     fpsr, xzr
.endm
// a record of x0
.macro CHECKX
        stp     x0, xzr, [x28], #16
        mrs     x9, fpsr
        mrs     x10, nzcv
        stp     x9, x10, [x28], #16
        msr     fpsr, xzr
.endm
.macro FPCR v
        mov     x9, #\v
        msr     fpcr, x9
.endm

// the table's pairs: f32 pair k at 32k (its A vector, then B), k 0-4; f64
// pair k at 160 + 32k
.equ F32, 0
.equ F64, 192
.equ INT, 384

// ---- scalar FP: two sources, under each FPCR, on each lane of each pair ----
.macro S2 op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000
        FPCR    \fpcr
  .irp p, 0, 32, 64, 96, 128
   .irp j, 0, 4, 8, 12
        ldr     s1, [x27, #(F32 + \p + \j)]
        ldr     s2, [x27, #(F32 + \p + 16 + \j)]
        \op     s0, s1, s2
        CHECK   0
   .endr
  .endr
 .endr
.endm
.macro D2 op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000
        FPCR    \fpcr
  .irp p, 0, 32, 64, 96, 128
   .irp j, 0, 8
        ldr     d1, [x27, #(F64 + \p + \j)]
        ldr     d2, [x27, #(F64 + \p + 16 + \j)]
        \op     d0, d1, d2
        CHECK   0
   .endr
  .endr
 .endr
.endm
// one source: each lane of both vectors of each pair
.macro S1 op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000
        FPCR    \fpcr
  .irp j, 0, 4, 8, 12, 16, 20, 24, 28, 32, 36, 40, 44, 48, 52, 56, 60, 64, 68, 72, 76, 80, 84, 88, 92, 96, 100, 104, 108, 112, 116, 120, 124, 128, 132, 136, 140, 144, 148, 152, 156
        ldr     s1, [x27, #(F32 + \j)]
        \op     s0, s1
        CHECK   0
  .endr
 .endr
.endm
.macro D1 op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000
        FPCR    \fpcr
  .irp j, 0, 8, 16, 24, 32, 40, 48, 56, 64, 72, 80, 88, 96, 104, 112, 120, 128, 136, 144, 152
        ldr     d1, [x27, #(F64 + \j)]
        \op     d0, d1
        CHECK   0
  .endr
 .endr
.endm
// to an integer register from each lane: Wd and Xd
.macro SX op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000
        FPCR    \fpcr
  .irp j, 0, 4, 8, 12, 16, 20, 24, 28, 32, 36, 40, 44, 48, 52, 56, 60, 64, 68, 72, 76, 80, 84, 88, 92, 96, 100, 104, 108, 112, 116, 120, 124, 128, 132, 136, 140, 144, 148, 152, 156
        ldr     s1, [x27, #(F32 + \j)]
        \op     w0, s1
        CHECKX
        \op     x0, s1
        CHECKX
  .endr
 .endr
.endm
.macro DX op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000
        FPCR    \fpcr
  .irp j, 0, 8, 16, 24, 32, 40, 48, 56, 64, 72, 80, 88, 96, 104, 112, 120, 128, 136, 144, 152
        ldr     d1, [x27, #(F64 + \j)]
        \op     w0, d1
        CHECKX
        \op     x0, d1
        CHECKX
  .endr
 .endr
.endm

        S2      fadd
        D2      fadd
        S2      fsub
        D2      fsub
        S2      fmul
        D2      fmul
        S2      fnmul
        D2      fnmul
        S2      fdiv
        D2      fdiv
        S2      fmax
        D2      fmax
        S2      fmin
        D2      fmin
        S2      fmaxnm
        D2      fmaxnm
        S2      fminnm
        D2      fminnm
        S1      fsqrt
        D1      fsqrt
        S1      fabs
        D1      fneg
        S1      frintn
        D1      frintn
        S1      frinta
        D1      frinta
        S1      frintp
        D1      frintm
        S1      frintz
        D1      frintz
        S1      frintx
        D1      frintx
        S1      frinti
        D1      frinti
        SX      fcvtns
        DX      fcvtnu
        SX      fcvtas
        DX      fcvtau
        SX      fcvtps
        DX      fcvtmu
        SX      fcvtzs
        DX      fcvtzs
        SX      fcvtzu
        DX      fcvtzu

// ---- the fused multiply-adds: the third operand from the next pair ----------
.macro S3 op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x1c00000
        FPCR    \fpcr
  .irp p, 0, 32, 64, 96
   .irp j, 0, 4, 8, 12
        ldr     s1, [x27, #(F32 + \p + \j)]
        ldr     s2, [x27, #(F32 + \p + 16 + \j)]
        ldr     s3, [x27, #(F32 + \p + 32 + \j)]
        \op     s0, s1, s2, s3
        CHECK   0
        \op     s0, s3, s2, s1
        CHECK   0
   .endr
  .endr
 .endr
.endm
.macro D3 op
 .irp fpcr, 0, 0x3000000, 0x400000, 0x1c00000
        FPCR    \fpcr
  .irp p, 0, 32, 64, 96
   .irp j, 0, 8
        ldr     d1, [x27, #(F64 + \p + \j)]
        ldr     d2, [x27, #(F64 + \p + 16 + \j)]
        ldr     d3, [x27, #(F64 + \p + 32 + \j)]
        \op     d0, d1, d2, d3
        CHECK   0
        \op     d0, d3, d2, d1
        CHECK   0
   .endr
  .endr
 .endr
.endm
        S3      fmadd
        D3      fmadd
        S3      fmsub
        D3      fmsub
        S3      fnmadd
        D3      fnmadd
        S3      fnmsub
        D3      fnmsub

// ---- compares, conditional compares and selects ------------------------------------
.macro SCMP
 .irp fpcr, 0, 0x1000000
        FPCR    \fpcr
  .irp p, 0, 32, 64, 96, 128
   .irp j, 0, 4, 8, 12
        ldr     s1, [x27, #(F32 + \p + \j)]
        ldr     s2, [x27, #(F32 + \p + 16 + \j)]
        fcmp    s1, s2
        CHECK   1
        fcmpe   s1, s2
        CHECK   1
        fcmp    s1, #0.0
        CHECK   1
        fcmpe   s2, #0.0
        CHECK   1
        fccmp   s1, s2, #0b1010, eq
        CHECK   1
        fccmpe  s1, s2, #0b0101, ne
        CHECK   1
        fcsel   s0, s1, s2, gt
        CHECK   0
   .endr
  .endr
 .endr
.endm
.macro DCMP
 .irp fpcr, 0, 0x1000000
        FPCR    \fpcr
  .irp p, 0, 32, 64, 96, 128
   .irp j, 0, 8
        ldr     d1, [x27, #(F64 + \p + \j)]
        ldr     d2, [x27, #(F64 + \p + 16 + \j)]
        fcmp    d1, d2
        CHECK   1
        fcmpe   d1, d2
        CHECK   1
        fcmp    d2, #0.0
        CHECK   1
        fccmp   d1, d2, #0b0011, mi
        CHECK   1
        fccmpe  d2, d1, #0b1100, vs
        CHECK   1
        fcsel   d0, d1, d2, le
        CHECK   0
   .endr
  .endr
 .endr
.endm
        SCMP
        DCMP

// ---- the conversions between formats, and from integers -------------------------------
.macro CVT
 .irp fpcr, 0, 0x3000000, 0x400000, 0x800000, 0x1c00000, 0x4000000
        FPCR    \fpcr
  .irp j, 0, 4, 8, 12, 16, 20, 24, 28, 32, 36, 40, 44, 48, 52, 56, 60, 64, 68, 72, 76, 80, 84, 88, 92, 96, 100, 104, 108, 112, 116, 120, 124, 128, 132, 136, 140, 144, 148, 152, 156
        ldr     s1, [x27, #(F32 + \j)]
        fcvt    d0, s1
        CHECK   0
        fcvt    h0, s1
        CHECK   0
        ldr     h1, [x27, #(F32 + \j)]
        fcvt    s0, h1
        CHECK   0
        fcvt    d0, h1
        CHECK   0
  .endr
  .irp j, 0, 8, 16, 24, 32, 40, 48, 56, 64, 72, 80, 88, 96, 104, 112, 120, 128, 136, 144, 152
        ldr     d1, [x27, #(F64 + \j)]
        fcvt    s0, d1
        CHECK   0
        fcvt    h0, d1
        CHECK   0
  .endr
 .endr
.endm
        CVT
.macro ICVT
 .irp fpcr, 0, 0x400000, 0x800000, 0xc00000
        FPCR    \fpcr
  .irp j, 0, 8, 16, 24, 32, 40, 48, 56
        ldr     x1, [x27, #(INT + \j)]
        scvtf   s0, w1
        CHECK   0
        ucvtf   s0, x1
        CHECK   0
        scvtf   d0, x1
        CHECK   0
        ucvtf   d0, w1
        CHECK   0
        scvtf   s0, x1, #7
        CHECK   0
        ucvtf   d0, w1, #32
        CHECK   0
        scvtf   d0, x1, #64
        CHECK   0
  .endr
 .endr
  .irp j, 0, 4, 8, 12, 16, 20, 24, 28, 32, 36, 40, 44, 48, 52, 56, 60, 64, 68, 72, 76, 80, 84, 88, 92, 96, 100, 104, 108, 112, 116, 120, 124, 128, 132, 136, 140, 144, 148, 152, 156
        ldr     s1, [x27, #(F32 + \j)]
        fcvtzs  w0, s1, #3
        CHECKX
        fcvtzu  x0, s1, #40
        CHECKX
  .endr
  .irp j, 0, 8, 16, 24, 32, 40, 48, 56, 64, 72, 80, 88, 96, 104, 112, 120, 128, 136, 144, 152
        ldr     d1, [x27, #(F64 + \j)]
        fcvtzs  x0, d1, #64
        CHECKX
        fcvtzu  w0, d1, #1
        CHECKX
  .endr
.endm
        ICVT
        FPCR    0
// ---- FMOV: immediate and general --------------------------------------------------------
        ldr     q0, [x27, #F32]
        fmov    s0, #1.0
        CHECK   0
        fmov    d0, #-31.0
        CHECK   0
        fmov    s0, #0.125
        CHECK   0
        fmov    d0, #1.9375
        CHECK   0
        ldr     q0, [x27, #F32]
        ldr     x1, [x27, #INT]
        fmov    s0, w1
        CHECK   0
        ldr     q0, [x27, #F32]
        fmov    d0, x1
        CHECK   0
        ldr     q0, [x27, #F32]
        fmov    v0.d[1], x1
        CHECK   0
        fmov    x0, v0.d[1]
        CHECKX
        fmov    w0, s0
        CHECKX
        fmov    x0, d0
        CHECKX
        ldr     q1, [x27, #F32]
        fmov    s0, s1
        CHECK   0
        fmov    d0, d1
        CHECK   0

        FPCR    0
        sub     x0, x28, x26
        ret

        .balign 16
table:
        // f32 pair 0: NaNs in each order, signalling and quiet
        .word   0x7fc12345, 0x3f800000, 0x7f812345, 0x7fc00001
        .word   0x3f800000, 0xffc54321, 0x7fc54321, 0xff800005
        // f32 pair 1: infinities and zeros
        .word   0x7f800000, 0x7f800000, 0x00000000, 0x80000000
        .word   0xff800000, 0x7f800000, 0x7f800000, 0x00000000
        // f32 pair 2: the largest, the least normal, 1.5, 0.5, 3
        .word   0x7f7fffff, 0x7f7fffff, 0x00800000, 0x3fc00000
        .word   0x7f7fffff, 0xff7fffff, 0x3f000000, 0x40400000
        // f32 pair 3: subnormals, one ulp off 1
        .word   0x00012345, 0x80012345, 0x3f800000, 0x3f800001
        .word   0x3f800000, 0x40000000, 0x40400000, 0x3f7fffff
        // f32 pair 4: pi, -pi, 2^24 - 1 ... , -2^31; 1/3, least normal + 1 ulp, -1, 2^31
        .word   0x40490fdb, 0xc0490fdb, 0x4b7fffff, 0xcf000000
        .word   0x3eaaaaab, 0x00800001, 0xbf800000, 0x4f000000
        // f32 pair 5 (the third operand of pair 4): 2.5, -0.5, 1e-38, 1e30
        .word   0x40200000, 0xbf000000, 0x006ce3ee, 0x7149f2ca
        .word   0x00400000, 0x80400000, 0x3effffff, 0x3f000001
        // f64 pair 0: NaNs
        .quad   0x7ff8000000012345, 0x7ff0000000012345
        .quad   0x3ff0000000000000, 0xfff8000000054321
        // f64 pair 1: infinities and zeros
        .quad   0x7ff0000000000000, 0x8000000000000000
        .quad   0xfff0000000000000, 0x0000000000000000
        // f64 pair 2: the largest, the least normal
        .quad   0x7fefffffffffffff, 0x0010000000000000
        .quad   0x7fefffffffffffff, 0x3fe0000000000000
        // f64 pair 3: a subnormal, one ulp off 1
        .quad   0x0000000000012345, 0x3ff0000000000001
        .quad   0x3ff0000000000000, 0x3fefffffffffffff
        // f64 pair 4: pi, -2^63; 1/3, 2^63
        .quad   0x400921fb54442d18, 0xc3e0000000000000
        .quad   0x3fd5555555555555, 0x43e0000000000000
        // f64 pair 5: 2.5, -1e300; a subnormal, 2^-1022 + 1 ulp
        .quad   0x4004000000000000, 0xfe3c8da2fbd55c58
        .quad   0x8000000000000001, 0x0010000000000001
        // integers
        .quad   0x0000000000000000, 0xffffffffffffffff
        .quad   0x7fffffffffffffff, 0x8000000000000000
        .quad   0x0000000001000001, 0x123456789abcdef1
        .quad   0x00000000ffffffff, 0xfffffffff0000001
