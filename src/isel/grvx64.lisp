;;;; grvx64.lisp - the x86-64 back end of grv: a graph of grv.lisp lowered to the build CPU's vector code (SSE2 to AVX2), by the build's proved tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CPU's back end of the run-time RVSDG (docs/meta.md, "Build time pays, run time does not"), made as
;;;; grvi915.lisp is for gen 9's EU. A lane is a fragment or a vertex; a ymm register holds eight
;;;; (grvrun.lisp: the frame, the quads, the reference the code is checked against).
;;;;
;;;; Build time. The integer kinds' plans are grvrules.lisp's on the host :x86-lanes (x86lanes.lisp),
;;;; each proved by SAT; cmake/grvx64.lisp writes them, DEFINE-GRVX64-PLANS turns them into GX-EMIT-KIND.
;;;; The f32 kinds: x86vec.lisp's lane bodies of the float forms are their finite values (a NaN's rule is
;;;; not read off the SDM's text), so a float kind's plan is a sequence of forms declared here with x86's
;;;; exact value of each form ([SDM], docs/refs.md), checked node by node against GRV-FOLD on random
;;;; and IEEE-special lanes (tests/isel/grvx64.lisp). Each kind is exact: x86 gives the first NaN operand
;;;; quieted, or a NaN of its own, where core gives its default NaN 7FC00000h, so a result that may
;;;; be a NaN is made the default one (a compare unordered and a blend); MINPS and MAXPS give the second
;;;; operand for a NaN or two zeros, so minNum, maxNum and the RSX's MIN and MAX are written with them and
;;;; blends; no RCPPS or RSQRTPS (approximations: [SDM] RCPPS, "relative error ... 1.5 * 2^-12"), no x87.
;;;;
;;;; Run time. GRVX64-COMPILE walks the graph twice: the first walk numbers the values' positions and their
;;;; last reads, the second writes the code. Lanes run SIMT: the frame holds the mask of the lanes that run
;;;; (a region's), an output is written by VPMASKMOVD under it and the lanes covered, a kill ORs it into the
;;;; killed lanes. A γ whose arms are a few plain nodes runs both arms and blends each output on the
;;;; predicate (VBLENDVPS); else each arm runs under its lanes where some lane takes it (VPTEST, a branch).
;;;; A θ is a loop: the lanes going on are a mask, each carried value blended under it, the loop runs while
;;;; one lane goes on. Registers: ymm0-15 a cache of the values, linear in the walk's order: a value read
;;;; later goes to its slot in the frame when its register is taken (the one read least lately) and at each
;;;; place control joins. A sample, or a kind no form lowers (the transcendentals under :exact, the
;;;; divisions, popcnt, clz), is a call out: the code returns to its driver (GRVX64-RUN), which answers it
;;;; and calls again at the point after it. The code is in the code region (host-code-commit-grv) and run by
;;;; host-code-run-grv (the unix and win32 resolutes).
;;;;
;;;; Every x86-64 level: the text above says AVX2's forms, the build's class (x86class.lisp) maps each to its
;;;; own (four lanes a register below AVX2, the frame's eight run as two groups: GRVX64-RUN). A float kind's
;;;; plan is the cheapest of its plans whose forms map ((:alt ...): SSE2 has no ROUNDPS and no blend:
;;;; GRVX64-RESOLVE); a kind with none is a call out (ffma without FMA, the f16 kinds without F16C). The run
;;;; time's own operations (a broadcast, a masked store, a test of the lanes, a blend) are the cheapest
;;;; sequence the class has (GX-BCAST, GX-STORE-MASKED, GX-ANY, GX-BLEND-REGS).
;;;;
;;;; Not yet: AVX-512's EVEX forms and sixteen lanes (x86class.lisp).

(in-package :isel)

;;; ---- build time: the f32 kinds' sequences, and the graphics kinds' that are no lane maps
;;;
;;; A plan here is grvrules.lisp's written form ((form operand ...), an operand the kind's operand number,
;;; (:const n) a constant broadcast, (:imm n) the form's immediate, a plan in turn), and (:let ((v plan)
;;; ...) plan) where a value is read twice. Each form's value as [SDM] gives it (docs/refs.md; the
;;; pages named), with MXCSR at its reset value 1F80h (no DAZ, no FTZ, round to nearest even: the code
;;; loads it, GRVX64-COMPILE). CANON is a result that may be a NaN made core's default NaN 7FC00000h
;;; (core's primitives give it; x86 gives a NaN operand quieted, or a NaN of its own, the QNaN indefinite:
;;; each instruction's page in [SDM], "SIMD Floating-Point Exceptions"). VCMPPS's predicates: 0 EQ_OQ,
;;; 1 LT_OS, 2 LE_OS, 3 UNORD_Q, 0Ah NGT_US, 0Ch NEQ_OQ, 1Dh GE_OQ ([SDM] CMPPS, Table 3-8).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun grvx64-canon (p)
    `(:let ((r ,p)) (:blend r (:const #x7FC00000) (:cmp r r 3))))

  (defun grvx64-snan (x)
    "the lanes of X that hold a signalling NaN: unordered with itself, the quiet bit (22) clear"
    `(isa.x86::vpand.ymm.ymm.ymm/m256
      (isa.x86::vpcmpeqd.ymm.ymm.ymm/m256 (isa.x86::vpand.ymm.ymm.ymm/m256 ,x (:const #x00400000)) (:const 0))
      (:cmp ,x ,x 3)))

  (defun grvx64-minmax-num (form join)
    "IEEE 754-2008 minNum (FORM VMINPS, JOIN VORPS) or maxNum (VMAXPS, VANDPS): MINPS gives its second
     operand for a NaN or two zeros ([SDM] MINPS, 'Operation'), so both orders are joined (-0 below +0
     either way), a NaN operand gives the other, and two NaNs or a signalling one core's default NaN"
    `(:let ((ua (:cmp 0 0 3)) (ub (:cmp 1 1 3)))
       (:blend
        (:blend
         (:blend (,join (,form 0 1) (,form 1 0)) 1 ua)
         0 ub)
        (:const #x7FC00000)
        (isa.x86::vpor.ymm.ymm.ymm/m256 (isa.x86::vpand.ymm.ymm.ymm/m256 ua ub)
                                        (isa.x86::vpor.ymm.ymm.ymm/m256 ,(grvx64-snan 0) ,(grvx64-snan 1))))))

  (defun grvx64-cmp (a b pred) `(:cmp ,a ,b ,pred))
  (defun grvx64-blend (else then mask) `(:blend ,else ,then ,mask))
  (defun grvx64-f (x) (f32-bits (float x 1.0)))

  ;; SSE2's rounding to a whole number (no ROUNDPS): below 2^23 in magnitude a value converted to an integer
  ;; and back (CVTTPS2DQ toward zero, CVTPS2DQ by MXCSR's mode, to nearest even: [SDM] CVTPS2DQ), its sign
  ;; put back (a result of 0 keeps the operand's sign: -0.5 truncated is -0); from 2^23 every f32 is whole,
  ;; and a NaN or an infinity stays the operand (the compare is false for them)
  (defun grvx64-small (x) `(:cmp (isa.x86::vandps.ymm.ymm.ymm/m256 ,x (:const #x7FFFFFFF)) (:const ,(grvx64-f 8388608)) 1))
  (defun grvx64-sign (x) `(isa.x86::vandps.ymm.ymm.ymm/m256 ,x (:const #x80000000)))
  (defun grvx64-whole (x cvt)
    `(:blend ,x (isa.x86::vorps.ymm.ymm.ymm/m256 (isa.x86::vcvtdq2ps.ymm.ymm/m256 (,cvt ,x)) ,(grvx64-sign x)) ,(grvx64-small x)))
  (defun grvx64-floor-sse2 (x)
    "the truncation less 1 where it is above X"
    `(:let ((tr (isa.x86::vcvtdq2ps.ymm.ymm/m256 (isa.x86::vcvttps2dq.ymm.ymm/m256 ,x))))
       (:blend ,x (isa.x86::vorps.ymm.ymm.ymm/m256
                   (isa.x86::vsubps.ymm.ymm.ymm/m256 tr (isa.x86::vandps.ymm.ymm.ymm/m256 (:cmp ,x tr 1) (:const ,(grvx64-f 1))))
                   ,(grvx64-sign x))
               ,(grvx64-small x))))

  (defparameter *grvx64-float-plans*
    (list
     (list "fadd" (grvx64-canon '(isa.x86::vaddps.ymm.ymm.ymm/m256 0 1)))
     (list "fsub" (grvx64-canon '(isa.x86::vsubps.ymm.ymm.ymm/m256 0 1)))
     (list "fmul" (grvx64-canon '(isa.x86::vmulps.ymm.ymm.ymm/m256 0 1)))
     (list "fdiv" (grvx64-canon '(isa.x86::vdivps.ymm.ymm.ymm/m256 0 1)))
     (list "fsqrt" (grvx64-canon '(isa.x86::vsqrtps.ymm.ymm/m256 0)))
     ;; a NaN of the product goes through the sum (ADDPS: the first NaN operand) to CANON
     (list "fmad" (grvx64-canon '(isa.x86::vaddps.ymm.ymm.ymm/m256 (isa.x86::vmulps.ymm.ymm.ymm/m256 0 1) 2)))
     ;; VFMADD213PS: DEST := SRC2 * DEST + SRC3, one rounding ([SDM] VFMADD132PS/VFMADD213PS/VFMADD231PS)
     (list "ffma" (grvx64-canon '(isa.x86::vfmadd213ps.ymm.ymm.ymm/m256 0 1 2)))
     (list "frcp" (grvx64-canon `(isa.x86::vdivps.ymm.ymm.ymm/m256 (:const ,(grvx64-f 1)) 0)))
     (list "frsq" (grvx64-canon `(isa.x86::vdivps.ymm.ymm.ymm/m256 (:const ,(grvx64-f 1)) (isa.x86::vsqrtps.ymm.ymm/m256 0))))
     (list "fmin" (grvx64-minmax-num 'isa.x86::vminps.ymm.ymm.ymm/m256 'isa.x86::vorps.ymm.ymm.ymm/m256))
     (list "fmax" (grvx64-minmax-num 'isa.x86::vmaxps.ymm.ymm.ymm/m256 'isa.x86::vandps.ymm.ymm.ymm/m256))
     ;; B if B < A else A; B if A < B else A (an ordered compare: a NaN gives A)
     (list "fmin2" (grvx64-blend 0 1 (grvx64-cmp 1 0 1)))
     (list "fmax2" (grvx64-blend 0 1 (grvx64-cmp 0 1 1)))
     ;; ROUNDPS's immediate: bits 1:0 the mode (1 down, 3 toward zero), bit 2 0 (not MXCSR's), bit 3 the
     ;; precision exception suppressed ([SDM] ROUNDPS, its immediate's figure; the modes Table 4-21)
     ;; (:alt ...): SSE4.1's ROUNDPS, or SSE2's conversions (above)
     (list "ffloor" `(:alt ,(grvx64-canon '(isa.x86::vroundps.ymm.ymm/m256.imm8 0 (:imm 9))) ,(grvx64-canon (grvx64-floor-sse2 0))))
     (list "ftrunc" `(:alt ,(grvx64-canon '(isa.x86::vroundps.ymm.ymm/m256.imm8 0 (:imm 11)))
                           ,(grvx64-canon (grvx64-whole 0 'isa.x86::vcvttps2dq.ymm.ymm/m256))))
     (list "ffract" `(:alt ,(grvx64-canon '(isa.x86::vsubps.ymm.ymm.ymm/m256 0 (isa.x86::vroundps.ymm.ymm/m256.imm8 0 (:imm 9))))
                           ,(grvx64-canon `(isa.x86::vsubps.ymm.ymm.ymm/m256 0 ,(grvx64-floor-sse2 0)))))
     ;; mode 0: to nearest even
     (list "fround" `(:alt ,(grvx64-canon '(isa.x86::vroundps.ymm.ymm/m256.imm8 0 (:imm 8)))
                           ,(grvx64-canon (grvx64-whole 0 'isa.x86::vcvtps2dq.ymm.ymm/m256))))
     (list "flt" (grvx64-cmp 0 1 1))
     (list "fle" (grvx64-cmp 0 1 2))
     (list "feq" (grvx64-cmp 0 1 0))
     (list "fne" (grvx64-cmp 0 1 #x0C))
     ;; CVTTPS2DQ gives 80000000h for a NaN and every value out of range ([SDM] CVTTPS2DQ): the
     ;; large ones 7FFFFFFFh, a NaN 0
     (list "f2i" `(:let ((tr (isa.x86::vcvttps2dq.ymm.ymm/m256 0)))
                   ,(grvx64-blend (grvx64-blend 'tr '(:const #x7FFFFFFF) (grvx64-cmp 0 `(:const ,(grvx64-f 2147483648)) #x1D))
                                  '(:const 0) (grvx64-cmp 0 0 3))))
     ;; from 2^31 the value less 2^31 (exact: its unit is 256 or more) converted, 2^31 added; from 2^32
     ;; FFFFFFFFh; at or below -1 and for a NaN 0 (NGT_US: not greater, or unordered)
     (list "f2u" (grvx64-blend
                  (grvx64-blend
                   (grvx64-blend '(isa.x86::vcvttps2dq.ymm.ymm/m256 0)
                                 `(isa.x86::vpaddd.ymm.ymm.ymm/m256
                                   (isa.x86::vcvttps2dq.ymm.ymm/m256
                                    (isa.x86::vsubps.ymm.ymm.ymm/m256 0 (:const ,(grvx64-f 2147483648))))
                                   (:const #x80000000))
                                 (grvx64-cmp 0 `(:const ,(grvx64-f 2147483648)) #x1D))
                   '(:const #xFFFFFFFF) (grvx64-cmp 0 `(:const ,(grvx64-f 4294967296)) #x1D))
                  '(:const 0) (grvx64-cmp 0 `(:const ,(grvx64-f -1)) #x0A)))
     (list "i2f" '(isa.x86::vcvtdq2ps.ymm.ymm/m256 0))
     ;; the high and low 16 bits converted exactly, the high ones scaled by 2^16 exactly: one rounding, the sum's
     (list "u2f" `(isa.x86::vaddps.ymm.ymm.ymm/m256
                   (isa.x86::vmulps.ymm.ymm.ymm/m256 (isa.x86::vcvtdq2ps.ymm.ymm/m256 (isa.x86::vpsrld.ymm.ymm.imm8 0 (:imm 16)))
                                                     (:const ,(grvx64-f 65536)))
                   (isa.x86::vcvtdq2ps.ymm.ymm/m256 (isa.x86::vpand.ymm.ymm.ymm/m256 0 (:const #xFFFF)))))
     ;; F16C: VCVTPS2PH's immediate 0 rounds to nearest even ([SDM] VCVTPS2PH, Table 5-3); a NaN through
     ;; it is not core's (7E00h, 7FC00000h): CANON
     (list "fquant16" (grvx64-canon '(isa.x86::vcvtph2ps.ymm.xmm/m128 (isa.x86::vcvtps2ph.xmm/m128.ymm.imm8 0 (:imm 0)))))
     (list "f2h" (grvx64-blend '(isa.x86::vpmovzxwd.ymm.xmm/m128 (isa.x86::vcvtps2ph.xmm/m128.ymm.imm8 0 (:imm 0)))
                               '(:const #x7E00) (grvx64-cmp 0 0 3)))
     ;; the low halves packed in order (VPACKUSDW packs each 128-bit half; VPERMQ 08h puts quadwords 0 and 2 low)
     (list "h2f" (grvx64-canon '(isa.x86::vcvtph2ps.ymm.xmm/m128
                                 (isa.x86::vpermq.ymm.ymm/m256.imm8
                                  (:let ((m (isa.x86::vpand.ymm.ymm.ymm/m256 0 (:const #xFFFF))))
                                    (isa.x86::vpackusdw.ymm.ymm.ymm/m256 m m))
                                  (:imm 8)))))
     ;; shade.lisp's FSAT (above 1: 1; above 0: A; else, NaNs and -0 too, +0) * 255 rounded to nearest even
     (list "fpack-unorm8" `(isa.x86::vcvtps2dq.ymm.ymm/m256
                            (isa.x86::vmulps.ymm.ymm.ymm/m256
                             ,(grvx64-blend (grvx64-blend '(:const 0) 0 (grvx64-cmp '(:const 0) 0 1))
                                            `(:const ,(grvx64-f 1)) (grvx64-cmp `(:const ,(grvx64-f 1)) 0 1))
                             (:const ,(grvx64-f 255)))))
     (list "funpack-unorm8" `(isa.x86::vdivps.ymm.ymm.ymm/m256
                              (isa.x86::vcvtdq2ps.ymm.ymm/m256 (isa.x86::vpand.ymm.ymm.ymm/m256 0 (:const 255)))
                              (:const ,(grvx64-f 255))))
     ;; the quad's fine differences (grvrun.lisp): VPERMILPS (or PSHUFD, the same pick of dwords) picks within
     ;; each 128-bit half, one quad each
     (list "ddx" `(:alt ,(grvx64-canon '(isa.x86::vsubps.ymm.ymm.ymm/m256 (isa.x86::vpermilps.ymm.ymm/m256.imm8 0 (:imm #xF5))
                                         (isa.x86::vpermilps.ymm.ymm/m256.imm8 0 (:imm #xA0))))
                        ,(grvx64-canon '(isa.x86::vsubps.ymm.ymm.ymm/m256 (isa.x86::vpshufd.ymm.ymm/m256.imm8 0 (:imm #xF5))
                                         (isa.x86::vpshufd.ymm.ymm/m256.imm8 0 (:imm #xA0))))))
     (list "ddy" `(:alt ,(grvx64-canon '(isa.x86::vsubps.ymm.ymm.ymm/m256 (isa.x86::vpermilps.ymm.ymm/m256.imm8 0 (:imm #xEE))
                                         (isa.x86::vpermilps.ymm.ymm/m256.imm8 0 (:imm #x44))))
                        ,(grvx64-canon '(isa.x86::vsubps.ymm.ymm.ymm/m256 (isa.x86::vpshufd.ymm.ymm/m256.imm8 0 (:imm #xEE))
                                         (isa.x86::vpshufd.ymm.ymm/m256.imm8 0 (:imm #x44)))))))
    "((kind plan) ...): the f32 kinds' and the derivatives' sequences, each exact (checked against GRV-FOLD by
     tests/isel/grvx64.lisp), written with the VEX.256 forms: GRVX64-RESOLVE makes them the build class's")

  ;; the unsafe float model (docs/float.md, "The float model (grv)"): a kind marked :approx-ok takes the
  ;; fastest form, its error not bounded here (RCPPS and RSQRTPS: |relative error| <= 1.5 * 2^-12, [SDM]
  ;; RCPPS, RSQRTPS). FDIV a reciprocal and a product; FSQRT stays VSQRTPS (A * RSQRTPS(A) is a NaN at 0);
  ;; fex2, flg2, fsin, fcos and fpow expand inline as vectorized range-reduction + minimax polynomials on
  ;; :x86-lanes (compatible with both AVX2 and x86-64-v1 SSE2). Contraction is grv's rules' (:model
  ;; :unsafe), not this table's
  (defvar *grvx64-let-n* 0)

  (defun grvx64-sym (prefix)
    (intern (format nil "~A~D" prefix (incf *grvx64-let-n*)) :isel))

  (defun grvx64-horner (x coeffs)
    "Horner polynomial c0 + X*(c1 + X*(c2 + ...)) from COEFFS (u32 bit patterns)"
    (let ((acc `(:const ,(car (last coeffs)))))
      (dolist (c (reverse (butlast coeffs)) acc)
        (setq acc `(:fma ,x ,acc (:const ,c))))))

  (defun grvx64-fex2-core (xc &optional adj)
    "2^(XC + ADJ) for finite XC in [-150, 128]; returns +Inf at 128 and +0 at -150"
    (let ((k (grvx64-sym "EK")) (f (grvx64-sym "EF")) (k1 (grvx64-sym "EK1")))
      `(:let ((,k (isa.x86::vcvtps2dq.ymm.ymm/m256 ,xc)))
         (:let ((,f ,(if adj
                         `(isa.x86::vaddps.ymm.ymm.ymm/m256
                           (isa.x86::vsubps.ymm.ymm.ymm/m256 ,xc (isa.x86::vcvtdq2ps.ymm.ymm/m256 ,k))
                           ,adj)
                         `(isa.x86::vsubps.ymm.ymm.ymm/m256 ,xc (isa.x86::vcvtdq2ps.ymm.ymm/m256 ,k))))
                (,k1 (isa.x86::vpsrad.ymm.ymm.imm8 ,k (:imm 1))))
           (isa.x86::vmulps.ymm.ymm.ymm/m256
            (isa.x86::vmulps.ymm.ymm.ymm/m256
             ,(grvx64-horner f '(#x3F800000 #x3F317218 #x3E75FDF0 #x3D6357B6 #x3C1D94F2 #x3AAF844B #x39223629))
             (isa.x86::vpslld.ymm.ymm.imm8 (isa.x86::vpaddd.ymm.ymm.ymm/m256 ,k1 (:const 127)) (:imm 23)))
            (isa.x86::vpslld.ymm.ymm.imm8
             (isa.x86::vpaddd.ymm.ymm.ymm/m256 (isa.x86::vpsubd.ymm.ymm.ymm/m256 ,k ,k1) (:const 127))
             (:imm 23)))))))

  (defun grvx64-fex2-plan ()
    "inline vectorized 2^x on [-150, 128] with exact special cases (+Inf, -Inf->+0, NaN)"
    (let ((v (grvx64-sym "EX")) (xc (grvx64-sym "EXC")))
      `(:let ((,v 0))
         (:let ((,xc (isa.x86::vminps.ymm.ymm.ymm/m256
                      (isa.x86::vmaxps.ymm.ymm.ymm/m256 ,v (:const #xC3160000))
                      (:const #x43000000))))
           (:blend ,(grvx64-fex2-core xc) ,v (:cmp ,v ,v 3))))))

  (defun grvx64-log2-kf (x)
    "exponent k of X = 2^k * m with m in [sqrt(0.5), sqrt(2)) as f32, handling subnormals"
    (let ((isub (grvx64-sym "LS")) (xb (grvx64-sym "LXB")) (kr (grvx64-sym "LKR")))
      `(:let ((,isub (isa.x86::vpcmpgtd.ymm.ymm.ymm/m256 (:const #x00800000) ,x)))
         (:let ((,xb (:blend ,x (isa.x86::vmulps.ymm.ymm.ymm/m256 ,x (:const #x4B800000)) ,isub)))
           (:let ((,kr (isa.x86::vpsubd.ymm.ymm.ymm/m256
                        (isa.x86::vpsrad.ymm.ymm.imm8
                         (isa.x86::vpaddd.ymm.ymm.ymm/m256 ,xb (:const #x004AFB0D)) (:imm 23))
                        (:const 127))))
             (isa.x86::vcvtdq2ps.ymm.ymm/m256
              (isa.x86::vpsubd.ymm.ymm.ymm/m256 ,kr (isa.x86::vpand.ymm.ymm.ymm/m256 ,isub (:const 24)))))))))

  (defun grvx64-log2-mant (x)
    "fractional log2(m) on m in [sqrt(0.5), sqrt(2)) via u = (m-1)/(m+1) and u*P3(u^2)"
    (let ((isub (grvx64-sym "MS")) (xb (grvx64-sym "MXB")) (kr (grvx64-sym "MKR"))
          (m (grvx64-sym "MM")) (u (grvx64-sym "MU")) (u2 (grvx64-sym "MU2")))
      `(:let ((,u (:let ((,isub (isa.x86::vpcmpgtd.ymm.ymm.ymm/m256 (:const #x00800000) ,x)))
                    (:let ((,xb (:blend ,x (isa.x86::vmulps.ymm.ymm.ymm/m256 ,x (:const #x4B800000)) ,isub)))
                      (:let ((,kr (isa.x86::vpsubd.ymm.ymm.ymm/m256
                                   (isa.x86::vpsrad.ymm.ymm.imm8
                                    (isa.x86::vpaddd.ymm.ymm.ymm/m256 ,xb (:const #x004AFB0D)) (:imm 23))
                                   (:const 127))))
                        (:let ((,m (isa.x86::vpsubd.ymm.ymm.ymm/m256 ,xb (isa.x86::vpslld.ymm.ymm.imm8 ,kr (:imm 23)))))
                          (isa.x86::vdivps.ymm.ymm.ymm/m256
                           (isa.x86::vsubps.ymm.ymm.ymm/m256 ,m (:const #x3F800000))
                           (isa.x86::vaddps.ymm.ymm.ymm/m256 ,m (:const #x3F800000)))))))))
         (:let ((,u2 (isa.x86::vmulps.ymm.ymm.ymm/m256 ,u ,u)))
           (isa.x86::vmulps.ymm.ymm.ymm/m256
            ,u ,(grvx64-horner u2 '(#x4038AA3B #x3F763873 #x3F13A385 #x3EDD0E1E)))))))

  (defun grvx64-flg2-plan ()
    "inline vectorized log2(x) with subnormal normalization and IEEE special cases"
    (let ((v (grvx64-sym "LG")) (res (grvx64-sym "LGR")))
      `(:let ((,v 0))
         (:let ((,res (isa.x86::vaddps.ymm.ymm.ymm/m256 ,(grvx64-log2-kf v) ,(grvx64-log2-mant v))))
           (:blend
            (:blend
             (:blend
              (:blend ,res (:const #xFF800000) (:cmp ,v (:const 0) 0))
              (:const #x7FC00000) (:cmp ,v (:const 0) 1))
             ,v (:cmp ,v (:const #x7F800000) 0))
            ,v (:cmp ,v ,v 3))))))

  (defun grvx64-trig-plan (is-cos)
    "inline vectorized sin(x)/cos(x) via 4-term Cody-Waite pi/2 reduction and degree-7/8 polynomials"
    (let ((v (grvx64-sym "TR")) (k (grvx64-sym "TK")) (kf (grvx64-sym "TKF"))
          (r (grvx64-sym "TRD")) (r2 (grvx64-sym "TR2"))
          (sr (grvx64-sym "TSR")) (cr (grvx64-sym "TCR"))
          (res (grvx64-sym "TRS")) (ax (grvx64-sym "TAX")))
      `(:let ((,v 0))
         (:let ((,res
                 (:let ((,k (isa.x86::vcvtps2dq.ymm.ymm/m256 (isa.x86::vmulps.ymm.ymm.ymm/m256 ,v (:const #x3F22F983)))))
                   (:let ((,r (:let ((,kf (isa.x86::vcvtdq2ps.ymm.ymm/m256 ,k)))
                                (:fnma ,kf (:const #x2E85A309)
                                       (:fnma ,kf (:const #x34A88000)
                                              (:fnma ,kf (:const #x39FD8000)
                                                     (:fnma ,kf (:const #x3FC90000) ,v)))))))
                     (:let ((,r2 (isa.x86::vmulps.ymm.ymm.ymm/m256 ,r ,r)))
                       (:let ((,sr (:fma (isa.x86::vmulps.ymm.ymm.ymm/m256 ,r ,r2)
                                         ,(grvx64-horner r2 '(#xBE2AAAA9 #x3C088615 #xB94D652A))
                                         ,r))
                              (,cr (:fma ,r2
                                         ,(grvx64-horner r2 '(#xBF000000 #x3D2AAAA6 #xBAB60705 #x37CD37CE))
                                         (:const #x3F800000))))
                         (isa.x86::vxorps.ymm.ymm.ymm/m256
                          (:blend ,(if is-cos cr sr) ,(if is-cos sr cr)
                                  (isa.x86::vpsrad.ymm.ymm.imm8 (isa.x86::vpslld.ymm.ymm.imm8 ,k (:imm 31)) (:imm 31)))
                          (isa.x86::vpslld.ymm.ymm.imm8
                           (isa.x86::vpand.ymm.ymm.ymm/m256
                            ,(if is-cos `(isa.x86::vpaddd.ymm.ymm.ymm/m256 ,k (:const 1)) k)
                            (:const 2))
                           (:imm 30)))))))))
           (:let ((,ax (isa.x86::vandps.ymm.ymm.ymm/m256 ,v (:const #x7FFFFFFF))))
             (:blend
              (:blend
               ,(if is-cos
                    `(:blend ,res (:const #x3F800000) (:cmp (:const #x49000000) ,ax 2))
                    `(:blend (:blend ,res (:const 0) (:cmp (:const #x49000000) ,ax 2))
                             ,v (:cmp ,v (:const 0) 0)))
               (:const #x7FC00000) (:cmp ,ax (:const #x7F800000) 0))
              ,v (:cmp ,v ,v 3)))))))

  (defun grvx64-fpow-plan ()
    "inline vectorized a^b via Fast2Sum split log2(|a|) * b -> exp2 with IEEE special cases"
    (let ((absa (grvx64-sym "PAA")) (absb (grvx64-sym "PAB"))
          (kf (grvx64-sym "PKF")) (lm (grvx64-sym "PLM")) (lghi (grvx64-sym "PLGH"))
          (phi (grvx64-sym "PPH")) (plo (grvx64-sym "PPL")) (xc (grvx64-sym "PXC")) (adj (grvx64-sym "PADJ"))
          (er (grvx64-sym "PER")) (bis (grvx64-sym "PBIS")) (bi (grvx64-sym "PBI")) (bo (grvx64-sym "PBO"))
          (so (grvx64-sym "PSO")) (gt1 (grvx64-sym "PGT1")) (bpos (grvx64-sym "PBP")))
      `(:let ((,absa (isa.x86::vandps.ymm.ymm.ymm/m256 0 (:const #x7FFFFFFF))))
         (:let ((,er (:let ((,kf ,(grvx64-log2-kf absa))
                            (,lm ,(grvx64-log2-mant absa)))
                       (:let ((,lghi (isa.x86::vaddps.ymm.ymm.ymm/m256 ,kf ,lm)))
                         (:let ((,phi (isa.x86::vmulps.ymm.ymm.ymm/m256 1 ,lghi)))
                           (:let ((,plo (:fma 1 (isa.x86::vsubps.ymm.ymm.ymm/m256
                                                 ,lm (isa.x86::vsubps.ymm.ymm.ymm/m256 ,lghi ,kf))
                                              (:alt (isa.x86::vfmsub213ps.ymm.ymm.ymm/m256 1 ,lghi ,phi)
                                                    (:const 0))))
                                  (,xc (isa.x86::vminps.ymm.ymm.ymm/m256
                                        (isa.x86::vmaxps.ymm.ymm.ymm/m256 ,phi (:const #xC3160000))
                                        (:const #x43000000))))
                             (:let ((,adj (:blend (:const 0) ,plo
                                                  (isa.x86::vandps.ymm.ymm.ymm/m256
                                                   (:cmp (:const #xC3160000) ,phi 1)
                                                   (:cmp ,phi (:const #x43000000) 1)))))
                               ,(grvx64-fex2-core xc adj)))))))
                (,absb (isa.x86::vandps.ymm.ymm.ymm/m256 1 (:const #x7FFFFFFF))))
           (:let ((,bi (:let ((,bis (isa.x86::vandps.ymm.ymm.ymm/m256
                                     (:cmp ,absb (:const #x4B000000) 1)
                                     (:cmp 1 (isa.x86::vcvtdq2ps.ymm.ymm/m256 (isa.x86::vcvttps2dq.ymm.ymm/m256 1)) 0))))
                         (isa.x86::vorps.ymm.ymm.ymm/m256
                          ,bis (isa.x86::vandps.ymm.ymm.ymm/m256
                                (:cmp (:const #x4B000000) ,absb 2)
                                (:cmp ,absb (:const #x7F800000) 1)))))
                  (,so (:let ((,bo (isa.x86::vandps.ymm.ymm.ymm/m256
                                    (:cmp ,absb (:const #x4B000000) 1)
                                    (isa.x86::vandps.ymm.ymm.ymm/m256
                                     (:cmp 1 (isa.x86::vcvtdq2ps.ymm.ymm/m256 (isa.x86::vcvttps2dq.ymm.ymm/m256 1)) 0)
                                     (isa.x86::vpsrad.ymm.ymm.imm8
                                      (isa.x86::vpslld.ymm.ymm.imm8
                                       (isa.x86::vcvttps2dq.ymm.ymm/m256 1) (:imm 31))
                                      (:imm 31))))))
                         (isa.x86::vandps.ymm.ymm.ymm/m256
                          (isa.x86::vandps.ymm.ymm.ymm/m256
                           (isa.x86::vpsrad.ymm.ymm.imm8 0 (:imm 31)) ,bo)
                          (:const #x80000000))))
                  (,bpos (:cmp (:const 0) 1 1)))
             (:blend
              (:blend
               (:blend
                (:blend
                 (:blend
                  (:blend
                   (:blend (isa.x86::vxorps.ymm.ymm.ymm/m256 ,er ,so)
                          (:const #x7FC00000)
                          (isa.x86::vandps.ymm.ymm.ymm/m256
                           (isa.x86::vandnps.ymm.ymm.ymm/m256 ,bi (:cmp 0 (:const 0) 1))
                           (isa.x86::vandps.ymm.ymm.ymm/m256
                            (:cmp ,absb (:const #x7F800000) 1)
                            (:cmp ,absa (:const #x7F800000) 1))))
                  (:let ((,gt1 (:cmp (:const #x3F800000) ,absa 1)))
                    (:blend (:blend (:const 0) (:const #x7F800000)
                                    (isa.x86::vpcmpeqd.ymm.ymm.ymm/m256 ,gt1 ,bpos))
                            (:const #x3F800000) (:cmp ,absa (:const #x3F800000) 0)))
                  (:cmp ,absb (:const #x7F800000) 0))
                 (isa.x86::vxorps.ymm.ymm.ymm/m256 (:blend (:const 0) (:const #x7F800000) ,bpos) ,so)
                 (:cmp ,absa (:const #x7F800000) 0))
                (isa.x86::vxorps.ymm.ymm.ymm/m256 (:blend (:const #x7F800000) (:const 0) ,bpos) ,so)
                (:cmp 0 (:const 0) 0))
               (:const #x7FC00000)
               (isa.x86::vorps.ymm.ymm.ymm/m256 (:cmp 0 0 3) (:cmp 1 1 3)))
              (:const #x3F800000)
              (isa.x86::vorps.ymm.ymm.ymm/m256
               (:cmp 0 (:const #x3F800000) 0)
               (:cmp 1 (:const 0) 0)))
             (:const #x7FC00000)
             (isa.x86::vorps.ymm.ymm.ymm/m256 ,(grvx64-snan 0) ,(grvx64-snan 1))))))))

  (defparameter *grvx64-unsafe-plans*
    (list
     '("frcp" (isa.x86::vrcpps.ymm.ymm/m256 0))
     '("frsq" (isa.x86::vrsqrtps.ymm.ymm/m256 0))
     '("fdiv" (isa.x86::vmulps.ymm.ymm.ymm/m256 0 (isa.x86::vrcpps.ymm.ymm/m256 1)))
     (list "fex2" (grvx64-fex2-plan))
     (list "flg2" (grvx64-flg2-plan))
     (list "fsin" (grvx64-trig-plan nil))
     (list "fcos" (grvx64-trig-plan t))
     (list "fpow" (grvx64-fpow-plan)))
    "((kind plan) ...): what the unsafe model takes in place of the exact sequence")

  (defparameter *grvx64-unsafe-bounds*
    '(("fex2" 1 2 2 0 0)
      ("flg2" 2 3 3 0 0)
      ("fsin" 4 4 4 #x34800000 #x34800000)
      ("fcos" 8 4 4 #x34800000 #x34800000)
      ("fpow" 16 3 43 0 0))
    "((kind bit ulp-fma ulp-sse2 abs-fma abs-sse2) ...): worst-case :unsafe transcendental bounds per FMA availability")

  (defun grvx64-fma-p ()
    "non-nil when the build CPU class has FMA3 forms used by unsafe polynomials and fpow"
    (and (grvx64-form 'isa.x86::vfmadd213ps.ymm.ymm.ymm/m256)
         (grvx64-form 'isa.x86::vfmsub213ps.ymm.ymm.ymm/m256)
         t))

  (defun grvx64-profile-tag ()
    "target vector/FMA profile tag for the active build class and FMA availability"
    (let ((fma (grvx64-fma-p)))
      (ecase (grvx64-class)
        (:ymm (if fma "avx2-fma" "avx2"))
        (:xmm-vex (if fma "avx-fma" "avx"))
        (:xmm-sse (if fma "sse2-fma" "sse2")))))

  (defun grvx64-float-plans ()
    "the f32 kinds' sequences of the build's float model (*GRV-FLOAT-MODEL*)"
    (if (eq *grv-float-model* :unsafe)
        (append
         (loop for (name plan) in *grvx64-float-plans*
               collect (list name (or (second (assoc name *grvx64-unsafe-plans* :test #'string=)) plan)))
         (loop for (name plan) in *grvx64-unsafe-plans*
               unless (assoc name *grvx64-float-plans* :test #'string=)
                 collect (list name plan)))
        *grvx64-float-plans*))

  ;; ---- a plan in the build class's forms (x86class.lisp)

  (defun grvx64-resolve (plan)
    "PLAN in the build class's forms -> (values plan price), or nil where a form does not map. Besides the
     forms: (:alt plan ...) the cheapest of those that map; (:cmp a b pred) CMPPS (a legacy CMPPS has the
     predicates 0-7 only: GE_OQ is LE_OS with the operands swapped, NGT_US NLT_US swapped, NEQ_OQ NEQ_UQ and
     ORD_Q; [SDM] CMPPS, Table 3-8: the signalling and quiet ones differ in the flags, not the value);
     (:blend else then mask) where MASK's lanes are 0 or ~0: VBLENDVPS, or ELSE ^ ((ELSE ^ THEN) & MASK)
     (BLENDVPS reads XMM0: not taken)"
    (cond ((or (integerp plan) (symbolp plan)) (values plan 0))
          ((member (car plan) '(:const :imm)) (values plan (if (eq (car plan) :const) 1003 0)))
          ((eq (car plan) :let)
           (let ((sum 0) (binds nil))
             (dolist (b (second plan))
               (multiple-value-bind (p c) (grvx64-resolve (second b))
                 (unless p (return-from grvx64-resolve nil))
                 (push (list (first b) p) binds) (incf sum c)))
             (multiple-value-bind (p c) (grvx64-resolve (third plan))
               (and p (values (list :let (nreverse binds) p) (+ sum c))))))
          ((eq (car plan) :alt)
           (let ((best nil) (price nil))
             (dolist (a (rest plan))
               (multiple-value-bind (p c) (grvx64-resolve a)
                 (when (and p (or (null price) (< c price))) (setq best p price c))))
             (and best (values best price))))
          ((eq (car plan) :cmp)
           (destructuring-bind (a b pred) (rest plan)
             (let ((f (grvx64-form 'isa.x86::vcmpps.ymm.ymm.ymm/m256.imm8)))
               (cond ((null f) nil)
                     ((or (< pred 8) (member :avx (isa.x86::x86f-cpuid (isa.x86::x86-form-named f))))
                      (grvx64-resolve `(isa.x86::vcmpps.ymm.ymm.ymm/m256.imm8 ,a ,b (:imm ,pred))))
                     ((= pred #x1D) (grvx64-resolve `(:cmp ,b ,a 2)))
                     ((= pred #x0A) (grvx64-resolve `(:cmp ,b ,a 5)))
                     ((= pred #x0C) (grvx64-resolve `(isa.x86::vandps.ymm.ymm.ymm/m256 (:cmp ,a ,b 4) (:cmp ,a ,b 7))))
                     (t nil)))))
          ((eq (car plan) :blend)
           (destructuring-bind (e th m) (rest plan)
             (let ((v (intern (format nil "BL~D" (incf *grvx64-let-n*)) :isel)))
               (grvx64-resolve
                `(:alt (isa.x86::vblendvps.ymm.ymm.ymm/m256.ymm ,e ,th ,m)
                       (:let ((,v ,e))
                         (isa.x86::vpxor.ymm.ymm.ymm/m256
                          ,v (isa.x86::vpand.ymm.ymm.ymm/m256 (isa.x86::vpxor.ymm.ymm.ymm/m256 ,v ,th) ,m))))))))
          ((eq (car plan) :fma)
           (destructuring-bind (a b c) (rest plan)
             (if (grvx64-form 'isa.x86::vfmadd213ps.ymm.ymm.ymm/m256)
                 (grvx64-resolve `(isa.x86::vfmadd213ps.ymm.ymm.ymm/m256 ,a ,b ,c))
                 (grvx64-resolve `(isa.x86::vaddps.ymm.ymm.ymm/m256 (isa.x86::vmulps.ymm.ymm.ymm/m256 ,a ,b) ,c)))))
          ((eq (car plan) :fnma)
           (destructuring-bind (a b c) (rest plan)
             (if (grvx64-form 'isa.x86::vfnmadd213ps.ymm.ymm.ymm/m256)
                 (grvx64-resolve `(isa.x86::vfnmadd213ps.ymm.ymm.ymm/m256 ,a ,b ,c))
                 (grvx64-resolve `(isa.x86::vsubps.ymm.ymm.ymm/m256 ,c (isa.x86::vmulps.ymm.ymm.ymm/m256 ,a ,b))))))
          (t (let ((f (grvx64-form (car plan))) (sum 0) (args nil))
               (unless f (return-from grvx64-resolve nil))
               (dolist (a (rest plan))
                 (multiple-value-bind (p c) (grvx64-resolve a)
                   (unless p (return-from grvx64-resolve nil))
                   (push p args) (incf sum c)))
               (values (cons f (nreverse args)) (+ sum (grvx64-form-cost f)))))))

  ;; ---- a plan as the code that writes it

  (defun grvx64-form-roles (name)
    "FORM NAME's fields: (index reg rm vvvv is4 imm rw) where each of reg rm vvvv is4 says what goes there:
     :dest, the read operand's number, or nil; imm the read operand number of the immediate or nil; rw the
     read operand number the destination also is, or nil"
    (let* ((f (or (isa.x86::x86-form-named name) (error "grvx64: no form ~S" name)))
           (ops (isa.x86:x86f-operands f)) (reads nil) (roles (list :reg nil :rm nil :vvvv nil :is4 nil)) (imm nil) (rw nil))
      (dolist (o ops)
        (let ((role (second o)) (access (fifth o)))
          (when (member access '(:r :rw))
            (when (eq access :rw) (setq rw (length reads)))
            (if (eq role :imm) (setq imm (length reads)) (setf (getf roles role) (length reads)))
            (push o reads))
          (when (eq access :w) (setf (getf roles role) :dest))
          (when (eq access :rw) (setf (getf roles role) :dest))))
      (list (getf roles :reg) (getf roles :rm) (getf roles :vvvv) (getf roles :is4) imm rw)))

  (defun grvx64-plan-code (plan &optional arg-fn)
    "PLAN's code: a form whose value is the register holding the plan's value (GX-OP, GX-ARG, GX-CONST);
     ARG-FN, when given, maps leaf index N to the node form (for fusions)"
    (cond ((integerp plan) (if arg-fn `(gx-value ,(funcall arg-fn plan)) `(gx-arg x ,plan)))
          ((symbolp plan) `(gx-ref ,plan))
          ((eq (car plan) :const) `(gx-const ,(logand (second plan) #xFFFFFFFF)))
          ((eq (car plan) :let)
           (let ((vars (mapcar #'first (second plan))))
             `(let* ,(mapcar (lambda (b) `(,(first b) ,(grvx64-plan-code (second b) arg-fn))) (second plan))
                (declare (type u32 ,@vars))
                (let ((res ,(grvx64-plan-code (third plan) arg-fn)))
                  (declare (type u32 res))
                  ,@(mapcar (lambda (v) `(gx-unpin-release ,v)) vars)
                  res))))
          (t (destructuring-bind (reg rm vvvv is4 imm rw) (grvx64-form-roles (first plan))
               (let* ((args (rest plan))
                      (vars (loop for a in args for i from 0 collect (intern (format nil "A~D" i) :isel)))
                      (sel (lambda (r) (cond ((eq r :dest) 'd) ((integerp r) (nth r vars)) (t 0)))))
                 `(let* (,@(loop for a in args for v in vars
                                 collect `(,v ,(if (and (consp a) (eq (car a) :imm)) (second a) (grvx64-plan-code a arg-fn)))))
                    (declare (type u32 ,@vars))
                    (let ((d (gx-temp)))
                      (declare (type u32 d))
                      ,@(when rw `((gx-copy d ,(nth rw vars))))
                      (gx-emit (isa.x86:x86-form-index ,(first plan)) ,(funcall sel reg) ,(funcall sel rm) ,(funcall sel vvvv)
                               ,(if is4 `(ash ,(funcall sel is4) 4) (if imm (nth imm vars) 0)))
                      ,@(loop for a in args for v in vars
                              unless (and (consp a) (eq (car a) :imm)) collect `(gx-unpin-release ,v))
                      d)))))))

  (defun grvx64-kind-form (name plan)
    (declare (ignore name))
    (grvx64-plan-code plan))

  (defun grvx64-fuse-call (plan x bind)
    `(gx-def ,x ,(grvx64-plan-code plan bind))))

(defmacro define-grvx64-plans (host kinds fusions)
  "the emitter's switch from grvrules.lisp's plans (the file cmake/grvx64.lisp writes) and the sequences
   above: GX-EMIT-KIND writes node X's kind's plan -> the register of its value, or +GRV-NONE+ (no plan:
   the node is a call out). Under the unsafe float model, a kind with :contract takes its sibling's resolved
   plan when that is cheaper. FUSIONS: grvrules.lisp's proved two-node fusions on :x86-lanes."
  (declare (ignore host))
  (let* ((resolved (loop for (name plan) in (append (loop for (name cost plan) in kinds when plan collect (list name plan))
                                                    (grvx64-float-plans))
                         for (r price) = (multiple-value-list (grvx64-resolve plan))
                         when r collect (list name r price)))
         (all (if (eq *grv-float-model* :unsafe)
                  (loop for (name r price) in resolved
                        for cname = (grv-kind-prop name :contract)
                        for sib = (and cname (assoc cname resolved :test #'string=))
                        collect (if (and sib (< (third sib) price))
                                    (list name (second sib) (third sib))
                                    (list name r price)))
                  resolved))
         (resolved-fusions
          (loop for (pat cost plan) in fusions
                for (r price) = (multiple-value-list (grvx64-resolve plan))
                when r collect (list pat price r))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (grv-op-register-costs :x64 (grv-op-plan-costs nil ',(loop for (name r price) in all collect (cons name price)) nil)))
       (defun gx-has-plan (k)
         "1 when kind K has a plan here"
         (declare (type u32 k))
         (cond ,@(loop for (name) in all collect `((= k ,(grv-kind-number name)) 1)) (t 0)))
       (defun gx-unsafe-ulp (k)
         "worst-case ULP bound for :unsafe transcendental kind K on this CPU class, or 0 for exact kinds"
         (declare (type u32 k) (ignorable k))
         (cond ,@(loop for (name bit ulp-fma ulp-sse2)
                         in (and (eq *grv-float-model* :unsafe) *grvx64-unsafe-bounds*)
                       for u = (if (grvx64-fma-p) ulp-fma ulp-sse2)
                       collect `((= k ,(grv-kind-number name)) ,u))
               (t 0)))
       (defun gx-unsafe-abs (k)
         "worst-case large-argument abs error (f32 bits) for :unsafe trig kind K, or 0"
         (declare (type u32 k) (ignorable k))
         (cond ,@(loop for (name bit u1 u2 abs-fma abs-sse2)
                         in (and (eq *grv-float-model* :unsafe) *grvx64-unsafe-bounds*)
                       for a = (if (grvx64-fma-p) abs-fma abs-sse2)
                       when (> a 0)
                       collect `((= k ,(grv-kind-number name)) ,a))
               (t 0)))
       (defun gx-unsafe-bit (k)
         "bitmask bit for :unsafe transcendental kind K, or 0 for exact kinds"
         (declare (type u32 k) (ignorable k))
         (cond ,@(loop for (name bit)
                         in (and (eq *grv-float-model* :unsafe) *grvx64-unsafe-bounds*)
                       collect `((= k ,(grv-kind-number name)) ,bit))
               (t 0)))
       (defun gx-write-unsafe-assume (k)
         "print :assume bound tag for :unsafe transcendental kind K (no-op under :exact or exact kinds)"
         (declare (type u32 k) (ignorable k))
         (cond ,@(loop for (name bit ulp-fma ulp-sse2 abs-fma abs-sse2)
                         in (and (eq *grv-float-model* :unsafe) *grvx64-unsafe-bounds*)
                       for fma = (grvx64-fma-p)
                       for u = (if fma ulp-fma ulp-sse2)
                       for a = (if fma abs-fma abs-sse2)
                       for tag = (format nil ":assume :unsafe-~A<=~Dulp~:[~;+abs<=2^-22~]-~A"
                                         name u (> a 0) (grvx64-profile-tag))
                       collect `((= k ,(grv-kind-number name)) (host-write-string ,tag)))
               (t nil))
         nil)
       (defun gx-write-unsafe-profile ()
         "print the active CPU vector/FMA profile tag"
         (host-write-string ,(grvx64-profile-tag))
         nil)
       (define-grv-plans grvx64 :x64 ,(loop for (name plan price) in all collect (list name price plan))
         ,resolved-fusions nil :kind-fn grvx64-kind-form :fuse-fn grvx64-fuse-call
         :emit-name gx-emit-kind :default +grv-none+ :return-one nil :populate nil))))

;;; ---- run time: the state of one compile

(defconstant +gx-code-max+ 16384)
(defconstant +gx-pool-max+ 1024)
(defconstant +gx-fix-max+ 1024)
(defconstant +gx-slots+ 768 "ymm slots of the frame's spill area")
(defconstant +gx-slot-exec+ 0 "the lanes that run, a mask (the driver writes it)")
(defconstant +gx-slot-cover+ 1 "the lanes covered, a mask (the driver writes it)")
(defconstant +gx-slot-kill+ 2 "the lanes killed, a mask")
(defconstant +gx-slot-masks+ 3 "a region's masks: three a depth (then, else, a loop's lanes going on)")
(defconstant +gx-depth-max+ 32)
(defconstant +gx-slot-homes+ 100 "values' homes from here")
(defconstant +gx-calls-max+ 255)
(defconstant +gx-rdi+ 7)
(defconstant +gx-rsi+ 6)
(defconstant +gx-rip+ 16)
(defconstant +gx-r8+ 8)
(defconstant +gx-slot-ids+ 99 "the lanes' ids 0-7 (the driver writes them; the masks' slots end at 98)")
(defconstant +gx-ctl-group+ 10 "+GF-CTL+'s word: a 128-bit class's group, the byte offset of its lanes in a word")
(defconstant +gx-ctl-bools+ 11 "+GF-CTL+'s word: a call out's bool operands (bits 0-2) and bool result (bit 3)")

;;; ---- the build class's forms (x86class.lisp), chosen when the code is made

(defmacro gx-f (name)
  "the form index of NAME's form in the build's class"
  `(isa.x86:x86-form-index ,(or (grvx64-form name) (error "grvx64: no form for ~S in the class ~S" name (grvx64-class)))))

(defmacro gx-op (name d &rest args)
  "register D := the value of NAME's form (the class's) of ARGS (registers, or (:imm n)): a legacy form's
   destination is its first operand, so D gets that operand first (D is it, or no other operand)"
  (let ((f (or (grvx64-form name) (error "grvx64: no form for ~S in the class ~S" name (grvx64-class)))))
    (destructuring-bind (reg rm vvvv is4 imm rw) (grvx64-form-roles f)
      (flet ((sel (r) (cond ((eq r :dest) d) ((integerp r) (nth r args)) (t 0))))
        `(progn
           ,@(when rw `((gx-copy ,d ,(nth rw args))))
           (gx-emit (isa.x86:x86-form-index ,f) ,(sel reg) ,(sel rm) ,(sel vvvv)
                    ,(if is4 `(ash ,(sel is4) 4) (if imm (second (nth imm args)) 0))))))))

(defmacro gx-vb ()
  "the base register of the frame's vector words: rdi, or r8 (the group's lanes) in a 128-bit class"
  (if (eq (grvx64-class) :ymm) '+gx-rdi+ '+gx-r8+))

(defmacro gx-group-base ()
  "a 128-bit class: r8 := rdi + the group's byte offset (+GX-CTL-GROUP+)"
  (if (eq (grvx64-class) :ymm)
      nil
      `(progn (gx-mem (gx-f isa.x86::mov.r32.r/m32) +gx-r8+ +gx-rdi+ (gx-frame (+ +gf-ctl+ +gx-ctl-group+)) 0 0)
              (gx-emit (gx-f isa.x86::add.r/m64.r64) +gx-rdi+ +gx-r8+ 0 0))))

(defmacro gx-vzeroupper ()
  "VZEROUPPER where the class has it (a VEX class: no SSE code runs after with the upper halves dirty)"
  (if (and (not (eq (grvx64-class) :xmm-sse)) (grvx64-form 'isa.x86::vzeroupper)) `(gx-emit (gx-f isa.x86::vzeroupper) 0 0 0 0) nil))

(defmacro gx-blend-regs (d e th m)
  "register D := TH in the lanes where M is ~0, E where it is 0: VBLENDVPS, or E ^ ((E ^ TH) & M) through a
   temporary, the cheaper the class has"
  (let ((bl (grvx64-form 'isa.x86::vblendvps.ymm.ymm.ymm/m256.ymm)))
    (if (and bl (<= (grvx64-form-cost bl) (* 3 (grvx64-form-cost (grvx64-form 'isa.x86::vpxor.ymm.ymm.ymm/m256)))))
        `(gx-op isa.x86::vblendvps.ymm.ymm.ymm/m256.ymm ,d ,e ,th ,m)
        `(let ((tq (gx-temp)))
           (declare (type u32 tq))
           (gx-op isa.x86::vpxor.ymm.ymm.ymm/m256 tq ,e ,th)
           (gx-op isa.x86::vpand.ymm.ymm.ymm/m256 tq tq ,m)
           (gx-op isa.x86::vpxor.ymm.ymm.ymm/m256 ,d ,e tq)
           (gx-unpin-release tq)))))

(defmacro gx-any (m)
  "ZF := no lane of mask register M on: PTEST, or MOVMSKPS and TEST, the cheaper the class has"
  (let ((pt (grvx64-form 'isa.x86::vptest.ymm.ymm/m256)) (mm (grvx64-form 'isa.x86::vmovmskps.reg.ymm)))
    (if (and pt (<= (grvx64-form-cost pt) (+ (grvx64-form-cost mm) (grvx64-form-cost 'isa.x86::test.r/m32.r32))))
        `(gx-emit (isa.x86:x86-form-index ,pt) ,m ,m 0 0)
        `(progn (gx-emit (isa.x86:x86-form-index ,mm) 0 ,m 0 0)
                (gx-emit (gx-f isa.x86::test.r/m32.r32) 0 0 0 0)))))

(defmacro gx-bcast (r base disp &optional fix)
  "register R := the dword [BASE + DISP] in every lane (FIX, a GX-FIX of a RIP-relative DISP, right after the
   load): VPBROADCASTD, VBROADCASTSS, or (128-bit) MOVD and PSHUFD, the cheapest the class has"
  (let* ((cands (remove nil
                        (list (let ((f (grvx64-form 'isa.x86::vpbroadcastd.ymm.xmm/m32))) (and f (list (grvx64-form-cost f) f)))
                              (let ((f (grvx64-form 'isa.x86::vbroadcastss.ymm.m32))) (and f (list (grvx64-form-cost f) f)))
                              (let ((mv (or (grvx64-form 'isa.x86::vmovd.xmm.r32/m32) (grvx64-form 'isa.x86::movd.xmm.r/m32))) (sh (grvx64-form 'isa.x86::vpshufd.ymm.ymm/m256.imm8)))
                                (and mv sh (not (eq (grvx64-class) :ymm))
                                     (list (+ (grvx64-form-cost mv) (grvx64-form-cost sh)) mv sh))))))
         (best (first (sort cands #'< :key #'first))))
    (unless best (error "grvx64: no broadcast in the class ~S" (grvx64-class)))
    `(progn (gx-mem (isa.x86:x86-form-index ,(second best)) ,r ,base ,disp 0 0)
            ,fix
            ,@(when (third best) `((gx-op ,(third best) ,r ,r (:imm 0)))))))

(defmacro gx-store-masked (v m disp)
  "the lanes of V where mask register M is ~0 to the frame's vector word at DISP: VPMASKMOVD, or the word
   loaded, blended and stored, the cheaper the class has"
  (let* ((mk (grvx64-form 'isa.x86::vpmaskmovd.m256.ymm.ymm))
         (ld (grvx64-form 'isa.x86::vmovdqu.ymm.ymm/m256)) (st (grvx64-form 'isa.x86::vmovdqu.ymm/m256.ymm))
         (bl (grvx64-form 'isa.x86::vblendvps.ymm.ymm.ymm/m256.ymm))
         (rmw (+ (grvx64-form-cost ld) (grvx64-form-cost st)
                 (if bl (grvx64-form-cost bl) (* 3 (grvx64-form-cost (grvx64-form 'isa.x86::vpxor.ymm.ymm.ymm/m256)))))))
    (if (and mk (<= (grvx64-form-cost mk) rmw))
        `(gx-mem (isa.x86:x86-form-index ,mk) ,v (gx-vb) ,disp ,m 0)
        `(let ((old (gx-temp)))
           (declare (type u32 old))
           (gx-mem (isa.x86:x86-form-index ,ld) old (gx-vb) ,disp 0 0)
           (gx-blend-regs old old ,v ,m)
           (gx-mem (isa.x86:x86-form-index ,st) old (gx-vb) ,disp 0 0)
           (gx-unpin-release old)))))

(declaim (type (simple-array u8 (16384)) *gx-code*)
         (type (simple-array u16 (65536)) *gx-home*)
         (type (simple-array u8 (65536)) *gx-node-reg*)
         (type (simple-array u32 (16)) *gx-reg-node* *gx-reg-age*)
         (type (simple-array u8 (16)) *gx-reg-state* *gx-reg-ref*)
         (type (simple-array u32 (768)) *gx-slot-end*)
         (type (simple-array u32 (1024)) *gx-pool* *gx-fix-at* *gx-fix-to*)
         (type (simple-array u32 (256)) *gx-resume*)
         (type u32 *gx-pc* *gx-mode* *gx-p* *gx-age* *gx-why* *gx-npool* *gx-nfix* *gx-ncall* *gx-exec* *gx-depth*
               *gx-why-kind* *gx-theta-max*))
(defvar *gx-code* (make-array 16384 :element-type 'u8 :initial-element 0))
(defvar *gx-home* (make-array 65536 :element-type 'u16 :initial-element 0) "its slot, 0 none yet")
(defvar *gx-node-reg* (make-array 65536 :element-type 'u8 :initial-element 0) "the register + 1 holding it")
(defvar *gx-reg-node* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *gx-reg-age* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *gx-reg-state* (make-array 16 :element-type 'u8 :initial-element 0) "0 free, 1 a value, 2 a value not in its home, 3 a temporary")
(defvar *gx-reg-ref* (make-array 16 :element-type 'u8 :initial-element 0) "the plan's references to it")
(defvar *gx-slot-end* (make-array 768 :element-type 'u32 :initial-element 0) "a slot is taken to this position")
(defvar *gx-pool* (make-array 1024 :element-type 'u32 :initial-element 0) "the constants after the code")
(defvar *gx-fix-at* (make-array 1024 :element-type 'u32 :initial-element 0) "a RIP-relative disp32 or a rel32 to patch")
(defvar *gx-fix-to* (make-array 1024 :element-type 'u32 :initial-element 0)
  "its target: a pool dword's index | 2^31, or a code position")
(defvar *gx-resume* (make-array 256 :element-type 'u32 :initial-element 0) "where call out k goes on")
(defparameter *gx-pc* 0)
(defparameter *gx-mode* 0 "0 the walk that numbers, 1 the walk that writes")
(defparameter *gx-p* 0)
(defparameter *gx-age* 0)
(defparameter *gx-why* 0 "0, or why: 1 a kind no plan or call out takes, 2 registers, 3 the code's size, 4 the
  frame's slots, 5 a region too deep, 6 too many call outs, 7 the graph's capacity")
(defparameter *gx-why-kind* 0)
(defparameter *gx-npool* 0)
(defparameter *gx-nfix* 0)
(defparameter *gx-ncall* 0)
(defparameter *gx-exec* 0 "the slot of the mask the current region runs under")
(defparameter *gx-depth* 0)
(defparameter *gx-theta-max* 0 "top slots reserved for θ next values and continue mask (never handed out as homes)")

(declaim (type u32 *grvx64-call-out* *grvx64-fuse*))
(defparameter *grvx64-call-out* +grv-none+
  "a kind called out though it has a plan (tests/isel/grvx64.lisp: the call outs of bool operands and results)")
(defparameter *grvx64-fuse* 1 "1 when two-node fusions are matched, 0 to measure unfused code")

(defun gx-refuse (why) (declare (type u32 why)) (when (= *gx-why* 0) (setq *gx-why* why)) nil)

;;; ---- bytes

(defun gx-emit (form reg rm vvvv imm)
  "FORM with registers (walk 1)"
  (declare (type u32 form reg rm vvvv imm))
  (when (= *gx-mode* 1)
    (if (> *gx-pc* (- +gx-code-max+ 32))
        (gx-refuse 3)
        (setq *gx-pc* (isa.x86:x86-emit *gx-code* *gx-pc* form reg rm vvvv imm))))
  nil)

(defun gx-mem (form reg base disp vvvv imm)
  "FORM with a memory r/m [BASE + DISP] (BASE 16: RIP, DISP patched later)"
  (declare (type u32 form reg base vvvv imm) (type (signed-byte 32) disp))
  (when (= *gx-mode* 1)
    (if (> *gx-pc* (- +gx-code-max+ 32))
        (gx-refuse 3)
        (setq *gx-pc* (isa.x86:x86-emit-mem *gx-code* *gx-pc* form reg base 16 1 disp vvvv imm))))
  nil)

(defun gx-fix (to)
  "the 4 bytes before *GX-PC* are patched to TO (a rel32 or a RIP-relative disp32: from *GX-PC*)"
  (declare (type u32 to))
  (when (= *gx-mode* 1)
    (if (>= *gx-nfix* +gx-fix-max+)
        (gx-refuse 3)
        (setf (aref *gx-fix-at* *gx-nfix*) *gx-pc* (aref *gx-fix-to* *gx-nfix*) to *gx-nfix* (+ *gx-nfix* 1))))
  nil)

(defun gx-pool-dword (v)
  "the pool's index of the dword V (one entry a value)"
  (declare (type u32 v))
  (let ((i 0))
    (declare (type u32 i))
    (loop
      (when (>= i *gx-npool*) (return))
      (when (= (aref *gx-pool* i) v) (return-from gx-pool-dword i))
      (setq i (+ i 1)))
    (when (>= *gx-npool* +gx-pool-max+) (gx-refuse 3) (return-from gx-pool-dword 0))
    (setf (aref *gx-pool* *gx-npool*) v)
    (setq *gx-npool* (+ *gx-npool* 1))
    (- *gx-npool* 1)))

(defun gx-frame (i) "the byte offset of the frame's dword I" (declare (type u32 i)) (* 4 i))
(defun gx-slot (s) "the byte offset of slot S" (declare (type u32 s)) (* 4 (+ +gf-spill+ (* 8 s))))

(defun gx-load-slot (r s)
  (declare (type u32 r s))
  (gx-mem (gx-f isa.x86::vmovdqu.ymm.ymm/m256) r (gx-vb) (gx-slot s) 0 0))

(defun gx-store-slot (r s)
  (declare (type u32 r s))
  (gx-mem (gx-f isa.x86::vmovdqu.ymm/m256.ymm) r (gx-vb) (gx-slot s) 0 0))

(defun gx-jump (form)
  "a jump (je, jne, jmp rel32) -> the fix-up's index, its target set by GX-LAND, or +GRV-NONE+ when refused"
  (declare (type u32 form))
  (gx-emit form 0 0 0 0)
  (let ((k *gx-nfix*))
    (declare (type u32 k))
    (gx-fix 0)
    (if (and (= *gx-mode* 1) (>= k +gx-fix-max+)) +grv-none+ k)))

(defun gx-land (k)
  "jump K's target: here"
  (declare (type u32 k))
  (when (and (= *gx-mode* 1) (< k +gx-fix-max+)) (setf (aref *gx-fix-to* k) *gx-pc*))
  nil)

;;; ---- registers: a cache of the values, each in its slot of the frame when it must be

(defun gx-remat-p (x)
  "1 when value X is loaded again from where it comes (a constant, an input, a parameter, a lane's id, a
   constant bank's word at a constant index): no slot"
  (declare (type u32 x))
  (let ((k (aref *grv-kind* x)))
    (declare (type u32 k))
    (if (or (= k (grv-kind "const")) (= k (grv-kind "input")) (= k (grv-kind "param")) (= k (grv-kind "local-id"))
            (= k (grv-kind "group-id"))
            (and (= k (grv-kind "cbank")) (grv-const-p (grv-arg-of x 0))))
        1 0)))

(defun gx-home-of (x)
  "value X's slot (taken now if it has none)"
  (declare (type u32 x))
  (when (= (aref *gx-home* x) 0)
    (let ((s +gx-slot-homes+) (limit (if (< *gx-theta-max* +gx-slots+) (- +gx-slots+ *gx-theta-max*) 0)))
      (declare (type u32 s limit))
      (loop
        (when (>= s limit) (gx-refuse 4) (return))
        (when (< (aref *gx-slot-end* s) *gx-p*)
          (setf (aref *gx-slot-end* s) (max (aref *grv-p-end* x) *gx-p*) (aref *gx-home* x) s)
          (return))
        (setq s (+ s 1)))))
  (max (aref *gx-home* x) +gx-slot-homes+))

(defun gx-forget-reg (r)
  (declare (type u32 r))
  (when (or (= (aref *gx-reg-state* r) 1) (= (aref *gx-reg-state* r) 2))
    (setf (aref *gx-node-reg* (aref *gx-reg-node* r)) 0))
  (setf (aref *gx-reg-state* r) 0 (aref *gx-reg-ref* r) 0)
  nil)

(defun gx-spill (r)
  "register R's value to its slot when it is not there and is read at or after *GX-P*"
  (declare (type u32 r))
  (when (= (aref *gx-reg-state* r) 2)
    (let ((x (aref *gx-reg-node* r)))
      (declare (type u32 x))
      (when (>= (aref *grv-p-end* x) *gx-p*)
        (gx-store-slot r (gx-home-of x)))
      (setf (aref *gx-reg-state* r) 1)))
  nil)

(defun gx-boundary ()
  "a place control comes to from elsewhere: every value read later in its slot, no register holds one"
  (setq *gx-p* (+ *gx-p* 1))
  (dotimes (r 16) (gx-spill r) (gx-forget-reg r))
  nil)

(defun gx-alloc ()
  "a register: a free one, else the value read least lately and not in use (to its slot first)"
  (let ((best +grv-none+))
    (declare (type u32 best))
    (dotimes (r 16)
      (when (and (= best +grv-none+) (= (aref *gx-reg-state* r) 0)) (setq best r)))
    (when (= best +grv-none+)
      (dotimes (r 16)
        (when (and (or (= (aref *gx-reg-state* r) 1) (= (aref *gx-reg-state* r) 2)) (= (aref *gx-reg-ref* r) 0)
                   (or (= best +grv-none+) (< (aref *gx-reg-age* r) (aref *gx-reg-age* best))))
          (setq best r)))
      (if (= best +grv-none+)
          (progn (gx-refuse 2) (setq best 0))
          (progn (gx-spill best) (gx-forget-reg best))))
    (setq *gx-age* (+ *gx-age* 1))
    (setf (aref *gx-reg-age* best) *gx-age*)
    best))

(defun gx-temp ()
  "a register for a plan's step, referenced once"
  (if (= *gx-mode* 0)
      0
      (let ((r (gx-alloc)))
        (declare (type u32 r))
        (setf (aref *gx-reg-state* r) 3 (aref *gx-reg-ref* r) 1)
        r)))

(defun gx-ref (r)
  "register R referenced once more"
  (declare (type u32 r))
  (when (= *gx-mode* 1) (setf (aref *gx-reg-ref* r) (+ (aref *gx-reg-ref* r) 1)))
  r)

(defun gx-unpin-release (r)
  "a reference to R is done: a temporary no one references is free"
  (declare (type u32 r))
  (when (= *gx-mode* 1)
    (when (> (aref *gx-reg-ref* r) 0) (setf (aref *gx-reg-ref* r) (- (aref *gx-reg-ref* r) 1)))
    (when (and (= (aref *gx-reg-ref* r) 0) (= (aref *gx-reg-state* r) 3)) (setf (aref *gx-reg-state* r) 0)))
  nil)

(defun gx-copy (d s)
  (declare (type u32 d s))
  (unless (= d s) (gx-emit (gx-f isa.x86::vmovaps.ymm.ymm/m256) d s 0 0))
  nil)

(defun gx-const (v)
  "a temporary holding V in every lane (broadcast from the pool)"
  (declare (type u32 v))
  (let ((r (gx-temp)))
    (declare (type u32 r))
    (when (= *gx-mode* 1)
      (let ((i (gx-pool-dword v)))
        (declare (type u32 i))
        (gx-bcast r +gx-rip+ 0 (gx-fix (logior #x80000000 i)))))
    r))

(defun gx-use (y)
  "value Y read here (walk 0)"
  (declare (type u32 y))
  (when (= *gx-mode* 0) (grv-p-use-pos y *gx-p*))
  nil)

(defun gx-load (r y)
  "register R := value Y from where it is"
  (declare (type u32 r y))
  (let ((k (aref *grv-kind* y)) (imm (grv-imm-of y)))
    (declare (type u32 k imm))
    (cond ((= k (grv-kind "const"))
           (gx-bcast r +gx-rip+ 0
                     (gx-fix (logior #x80000000 (gx-pool-dword (if (= (aref *grv-type* y) +grv-bool+) (if (= imm 0) 0 #xFFFFFFFF) imm))))))
          ((= k (grv-kind "input"))
           (gx-mem (gx-f isa.x86::vmovdqu.ymm.ymm/m256) r (gx-vb) (gx-frame (+ +gf-in+ (* 8 (logand imm 63)))) 0 0))
          ((= k (grv-kind "param"))
           (gx-bcast r +gx-rdi+ (gx-frame (+ +gf-param+ (logand imm 15)))))
          ((= k (grv-kind "local-id"))
           (if (= imm 0)
               (gx-load-slot r +gx-slot-ids+)
               (gx-op isa.x86::vpxor.ymm.ymm.ymm/m256 r r r)))
          ((= k (grv-kind "group-id")) (gx-op isa.x86::vpxor.ymm.ymm.ymm/m256 r r r))
          ;; a constant index only (GX-REMAT-P): a node's index is a call out's result, in its slot
          ((and (= k (grv-kind "cbank")) (grv-const-p (grv-arg-of y 0)))
           (gx-bcast r +gx-rsi+ (* 4 (+ (* +gf-bank+ (logand imm 1)) (logand (grv-imm-of (grv-arg-of y 0)) (- +gf-bank+ 1))))))
          (t (gx-load-slot r (gx-home-of y)))))
  nil)

(defun gx-value (y0)
  "a register holding value Y0 (a θ's argument: its θ's OUT node), referenced once"
  (declare (type u32 y0))
  (let ((y (aref *grv-p-alias* y0)))
    (declare (type u32 y))
    (gx-value-of y)))

(defun gx-value-of (y)
  (declare (type u32 y))
  (gx-use y)
  (if (= *gx-mode* 0)
      0
      (if (/= (aref *gx-node-reg* y) 0)
          (let ((r (- (aref *gx-node-reg* y) 1)))
            (declare (type u32 r))
            (setq *gx-age* (+ *gx-age* 1))
            (setf (aref *gx-reg-age* r) *gx-age* (aref *gx-reg-ref* r) (+ (aref *gx-reg-ref* r) 1))
            r)
          (let ((r (gx-alloc)))
            (declare (type u32 r))
            (gx-load r y)
            (setf (aref *gx-reg-state* r) 1 (aref *gx-reg-node* r) y (aref *gx-node-reg* y) (+ r 1)
                  (aref *gx-reg-ref* r) 1)
            r))))

(defun gx-arg (x k)
  "operand K of node X in a register (a θ's argument is its θ's OUT node), referenced once"
  (declare (type u32 x k))
  (gx-value (grv-arg-of x k)))

(defun gx-def (x r)
  "node X's value is the temporary R (walk 1); its position (walk 0)"
  (declare (type u32 x r))
  (if (= *gx-mode* 0)
      (grv-p-def-pos x *gx-p*)
      (progn
        (when (/= (aref *gx-node-reg* x) 0) (gx-forget-reg (- (aref *gx-node-reg* x) 1)))
        (setf (aref *gx-reg-state* r) 2 (aref *gx-reg-node* r) x (aref *gx-node-reg* x) (+ r 1) (aref *gx-reg-ref* r) 0)))
  nil)

(defun gx-def-pos (x)
  "node X is made here, its value to be written in its slot (a γ's or θ's output)"
  (declare (type u32 x))
  (when (= *gx-mode* 0) (grv-p-def-pos x *gx-p*))
  nil)

(defun gx-store-value (r x)
  "register R to value X's slot; no register holds X"
  (declare (type u32 r x))
  (when (= *gx-mode* 1)
    (when (/= (aref *gx-node-reg* x) 0) (gx-forget-reg (- (aref *gx-node-reg* x) 1)))
    (gx-store-slot r (gx-home-of x)))
  nil)

(defun gx-mask (s)
  "a register holding the mask in slot S, referenced once"
  (declare (type u32 s))
  (let ((r (gx-temp)))
    (declare (type u32 r))
    (gx-load-slot r s)
    r))

;;; ---- the nodes

(defconstant +gx-callout-sample+ 1)

(defun gx-callout (x n results)
  "node X run by the caller (a sample, or a kind with no plan here): its N operands to +GF-SARG+, the values
   read later to their slots, the lanes, the kind and immediate to +GF-CTL+, a return; it goes on here with
   its RESULTS values from +GF-SRES+ (a sample's: its OUT nodes)"
  (declare (type u32 x n results))
  (dotimes (j (min n 12))
    (let ((r (gx-arg x j)))
      (declare (type u32 r))
      (gx-mem (gx-f isa.x86::vmovdqu.ymm/m256.ymm) r (gx-vb) (gx-frame (+ +gf-sarg+ (* 8 j))) 0 0)
      (gx-unpin-release r)))
  (when (> n 12) (gx-refuse 1))
  (when (>= *gx-ncall* +gx-calls-max+) (gx-refuse 6))
  (let ((m (gx-mask *gx-exec*)) (id (min *gx-ncall* (- +gx-calls-max+ 1))))
    (declare (type u32 m id))
    ;; eax := the lanes, then the call's facts
    (gx-emit (gx-f isa.x86::vmovmskps.reg.ymm) 0 m 0 0)
    (gx-unpin-release m)
    (gx-mem (gx-f isa.x86::mov.r/m32.r32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 5)) 0 0)
    (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 (aref *grv-kind* x))
    (gx-mem (gx-f isa.x86::mov.r/m32.r32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 3)) 0 0)
    (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 (wrap 32 (aref *grv-imm* x)))
    (gx-mem (gx-f isa.x86::mov.r/m32.r32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 7)) 0 0)
    (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 n)
    (gx-mem (gx-f isa.x86::mov.r/m32.r32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 4)) 0 0)
    ;; which operands are bools (bits 0-2) and a bool result (bit 3): masks here, 0 or 1 to GRV-FOLD
    (let ((bits (if (= (aref *grv-type* x) +grv-bool+) 8 0)))
      (declare (type u32 bits))
      (dotimes (j (min n 3))
        (when (= (aref *grv-type* (aref *grv-p-alias* (grv-arg-of x j))) +grv-bool+) (setq bits (logior bits (ash 1 j)))))
      (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 bits)
      (gx-mem (gx-f isa.x86::mov.r/m32.r32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ +gx-ctl-bools+)) 0 0))
    ;; what is read later to its slot: the boundary before the return
    (gx-boundary)
    (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 (+ id 1))
    (let ((j (gx-jump (gx-f isa.x86::jmp.rel32))))
      (declare (type u32 j))
      ;; the exit's place is known at the end: a fix-up to code position 0 marks it
      (when (and (= *gx-mode* 1) (< j +gx-fix-max+)) (setf (aref *gx-fix-to* j) #xFFFFFFFF)))
    (when (= *gx-mode* 1) (setf (aref *gx-resume* id) *gx-pc*))
    (setq *gx-ncall* (+ *gx-ncall* 1))
    (gx-boundary)
    (if (= results 0)
        (let ((r (gx-temp)))
          (declare (type u32 r))
          (gx-mem (gx-f isa.x86::vmovdqu.ymm.ymm/m256) r (gx-vb) (gx-frame +gf-sres+) 0 0)
          (gx-def x r))
        (let ((o (aref *gr-next-out* x)))
          (declare (type u32 o))
          (loop
            (when (= o +grv-none+) (return))
            (when (grv-live-p o)
              (let ((r (gx-temp)))
                (declare (type u32 r))
                (gx-mem (gx-f isa.x86::vmovdqu.ymm.ymm/m256) r (gx-vb)
                        (gx-frame (+ +gf-sres+ (* 8 (logand (grv-imm-of o) 3)))) 0 0)
                (gx-def o r)))
            (setq o (aref *gr-next-out* o))))))
  nil)

(defun gx-output (x)
  "an output: its value to +GF-OUT+ in the lanes that run here and are covered (GX-STORE-MASKED)"
  (declare (type u32 x))
  (let ((v (gx-arg x 1)) (m (gx-mask *gx-exec*)) (c (gx-mask +gx-slot-cover+)))
    (declare (type u32 v m c))
    (gx-op isa.x86::vpand.ymm.ymm.ymm/m256 m m c)
    (gx-store-masked v m (gx-frame (+ +gf-out+ (* 8 (logand (grv-imm-of x) 63)))))
    (gx-unpin-release v) (gx-unpin-release m) (gx-unpin-release c))
  nil)

(defun gx-kill (x)
  "the lanes that run here where the predicate holds: killed"
  (declare (type u32 x))
  (let ((p (gx-arg x 1)) (m (gx-mask *gx-exec*)) (k (gx-mask +gx-slot-kill+)))
    (declare (type u32 p m k))
    (gx-op isa.x86::vpand.ymm.ymm.ymm/m256 m m p)
    (gx-op isa.x86::vpor.ymm.ymm.ymm/m256 k k m)
    (gx-store-slot k +gx-slot-kill+)
    (gx-unpin-release p) (gx-unpin-release m) (gx-unpin-release k))
  nil)

(defun gx-region (r)
  "region R's live nodes in order"
  (declare (type u32 r))
  (let ((x (aref *grv-rg-first* r)) (end (if (= r 0) *grv-n* (aref *grv-rg-end* r))))
    (declare (type u32 x end))
    (loop
      (when (>= x end) (return))
      (when (and (= (aref *grv-region* x) r) (grv-live-p x) (= (aref *grv-p-absorbed* x) 0)) (gx-node x))
      (setq x (+ x 1))))
  nil)

(defun gx-arm-plain-p (r)
  "1 when region R is a few nodes of plans, no effect, no region, no call out (a γ of it is a blend)"
  (declare (type u32 r))
  (let ((x (aref *grv-rg-first* r)) (n 0) (ok 1))
    (declare (type u32 x n ok))
    (loop
      (when (>= x (aref *grv-rg-end* r)) (return))
      (when (and (grv-live-p x) (= (aref *grv-p-absorbed* x) 0))
        (let ((k (aref *grv-kind* x)))
          (declare (type u32 k))
          (setq n (+ n 1))
          (unless (and (or (= (aref *grv-region* x) r) (= (aref *grv-kind-hoist* k) 1))
                       (= (aref *grv-kind-effect* k) 0)
                       (or (= (gx-has-plan k) 1) (= (gx-remat-p x) 1) (= k (grv-kind "out")) (= k (grv-kind "arg"))))
            (setq ok 0))))
      (setq x (+ x 1)))
    ;; a branch costs what about four of the arms' nodes do (a taken jump and its test, mispredicted now
    ;; and then): arms of more than that are run only where some lane takes them
    (if (and (= ok 1) (<= n 8)) 1 0)))

(defun gx-gamma (g)
  (declare (type u32 g))
  (let* ((then (logand (aref *grv-imm* g) #xFFFF)) (else (logand (ash (aref *grv-imm* g) -16) #xFFFF))
         (blend (if (and (= (gx-arm-plain-p then) 1) (= (gx-arm-plain-p else) 1) (= (grv-p-gamma-states-same-p then else) 1)) 1 0)))
    (declare (type u32 then else blend))
    (if (= blend 1)
        ;; both arms in every lane, each output a blend on the predicate
        (progn
          (gx-region then)
          (gx-region else)
          (setq *gx-p* (+ *gx-p* 1))
          (let ((o (aref *gr-next-out* g)))
            (declare (type u32 o))
            (loop
              (when (= o +grv-none+) (return))
              (when (and (grv-live-p o) (/= (aref *grv-type* o) +grv-state+))
                (let* ((k (grv-imm-of o)) (a (gx-value (grv-result else k))) (b (gx-value (grv-result then k)))
                       (p (gx-arg g 0)) (d (gx-temp)))
                  (declare (type u32 k a b p d))
                  (gx-blend-regs d a b p)
                  (gx-unpin-release a) (gx-unpin-release b) (gx-unpin-release p)
                  (gx-def o d)))
              (setq o (aref *gr-next-out* o)))))
        ;; each arm where some lane takes it, under its lanes; the outputs in their slots
        (let ((e *gx-exec*) (st (+ +gx-slot-masks+ (* 3 *gx-depth*))) (j 0))
          (declare (type u32 e st j))
          (when (>= *gx-depth* +gx-depth-max+) (gx-refuse 5) (setq st +gx-slot-masks+))
          (let ((o (aref *gr-next-out* g)))
            (declare (type u32 o))
            (loop (when (= o +grv-none+) (return)) (gx-def-pos o) (setq o (aref *gr-next-out* o))))
          (let ((p (gx-arg g 0)) (m (gx-mask e)) (t2 (gx-temp)))
            (declare (type u32 p m t2))
            (gx-op isa.x86::vpand.ymm.ymm.ymm/m256 t2 p m)
            (gx-store-slot t2 st)
            ;; the else arm's lanes: those of M not in P & M
            (gx-op isa.x86::vpxor.ymm.ymm.ymm/m256 m m t2)
            (gx-store-slot m (+ st 1))
            (gx-unpin-release p) (gx-unpin-release m) (gx-unpin-release t2))
          (setq *gx-depth* (+ *gx-depth* 1))
          (dotimes (arm 2)
            (let ((r (if (= arm 0) then else)) (s (+ st arm)))
              (declare (type u32 r s))
              (gx-boundary)
              (let ((m (gx-mask s)))
                (declare (type u32 m))
                (gx-any m)
                (gx-unpin-release m))
              (setq j (gx-jump (gx-f isa.x86::je.rel32)))
              (setq *gx-exec* s)
              (gx-region r)
              (setq *gx-p* (+ *gx-p* 1))
              (let ((o (aref *gr-next-out* g)))
                (declare (type u32 o))
                (loop
                  (when (= o +grv-none+) (return))
                  (when (and (grv-live-p o) (/= (aref *grv-type* o) +grv-state+))
                    (let ((v (gx-value (grv-result r (grv-imm-of o)))))
                      (declare (type u32 v))
                      (if (= arm 0)
                          (gx-store-value v o)
                          ;; the else arm's lanes over the then arm's
                          (let ((old (gx-temp)) (mk (gx-mask s)))
                            (declare (type u32 old mk))
                            (gx-load-slot old (gx-home-of o))
                            (gx-blend-regs old old v mk)
                            (gx-store-value old o)
                            (gx-unpin-release old) (gx-unpin-release mk)))
                      (gx-unpin-release v)))
                  (setq o (aref *gr-next-out* o))))
              (gx-boundary)
              (gx-land j)))
          (setq *gx-depth* (- *gx-depth* 1) *gx-exec* e))))
  nil)

(defun gx-theta (th)
  (declare (type u32 th))
  (let* ((r (wrap 32 (aref *grv-imm* th))) (n (aref *grv-nargs* th)) (e *gx-exec*)
         (sa (+ +gx-slot-masks+ (* 3 *gx-depth*) 2)) (start 0) (top 0))
    (declare (type u32 r n e sa start top))
    (when (>= *gx-depth* +gx-depth-max+) (gx-refuse 5) (setq sa (+ +gx-slot-masks+ 2)))
    ;; the outputs' slots hold the values carried: the initial ones first
    (setq *gx-p* (+ *gx-p* 1) start *gx-p*)
    (dotimes (k n)
      (when (= (grv-p-theta-carry-p th k) 1)
        (let ((o (grv-p-out th k)))
          (declare (type u32 o))
          (gx-def-pos o)
          (let ((v (gx-arg th k)))
            (declare (type u32 v))
            (gx-store-value v o)
            (gx-unpin-release v)))))
    (let ((m (gx-mask e)))
      (declare (type u32 m))
      (gx-store-slot m sa)
      (gx-unpin-release m))
    (setq *gx-depth* (+ *gx-depth* 1))
    (gx-boundary)
    (let ((skip 0))
      (declare (type u32 skip))
      (let ((m (gx-mask sa)))
        (declare (type u32 m))
        (gx-any m)
        (gx-unpin-release m))
      (setq skip (gx-jump (gx-f isa.x86::je.rel32)))
      (setq top *gx-pc* *gx-exec* sa)
      (gx-region r)
      (setq *gx-p* (+ *gx-p* 1))
      ;; the next values and the continue mask: read before any carried value's slot is overwritten
      (dotimes (k n)
        (when (/= (grv-p-theta-move-kind th k) 0)
          (let ((v (gx-value (grv-result r k))))
            (declare (type u32 v))
            (gx-store-slot v (gx-theta-tmp k))
            (gx-unpin-release v))))
      (let ((p (gx-value (grv-result r n))) (m (gx-mask sa)))
        (declare (type u32 p m))
        (gx-op isa.x86::vpand.ymm.ymm.ymm/m256 m m p)
        (gx-store-slot m (gx-theta-tmp n))
        (gx-unpin-release p) (gx-unpin-release m))
      (dotimes (k n)
        (when (/= (grv-p-theta-move-kind th k) 0)
          (let ((o (grv-p-out th k)) (old (gx-temp)) (nv (gx-temp)) (m (gx-mask sa)))
            (declare (type u32 o old nv m))
            (gx-load-slot old (gx-home-of o))
            (gx-load-slot nv (gx-theta-tmp k))
            (gx-blend-regs old old nv m)
            (gx-store-value old o)
            (gx-unpin-release old) (gx-unpin-release nv) (gx-unpin-release m))))
      (gx-boundary)
      ;; the lanes going on: those whose predicate held
      (let ((m (gx-mask (gx-theta-tmp n))))
        (declare (type u32 m))
        (gx-store-slot m sa)
        (gx-any m)
        (gx-unpin-release m))
      (gx-emit (gx-f isa.x86::jne.rel32) 0 0 0 0)
      (gx-fix top)
      (gx-land skip))
    (setq *gx-depth* (- *gx-depth* 1) *gx-exec* e)
    ;; what lives across the loop and is read in it lives to its end
    (when (= *gx-mode* 0) (grv-p-theta-extend th start *gx-p*)))
  nil)

(defun gx-theta-tmp (k)
  "the slot of a θ's next value K (the top *GX-THETA-MAX* slots, kept apart from GX-HOME-OF)"
  (declare (type u32 k))
  (when (or (>= k *gx-theta-max*) (>= k (- +gx-slots+ +gx-slot-homes+)))
    (gx-refuse 4)
    (return-from gx-theta-tmp (- +gx-slots+ 1)))
  (- +gx-slots+ 1 k))

(defun gx-node (x)
  "node X written (or numbered)"
  (declare (type u32 x))
  (let ((k (aref *grv-kind* x)))
    (declare (type u32 k))
    (setq *gx-p* (+ *gx-p* 1))
    (cond ((or (= (aref *grv-type* x) +grv-u64+) (= (aref *grv-kind-wide* k) 1))
           (when (= *gx-why* 0) (setq *gx-why-kind* k))
           (gx-refuse 1))
          ((or (= k (grv-kind "state0")) (= k (grv-kind "join")) (= k (grv-kind "out")) (= k (grv-kind "arg"))) nil)
          ((= (gx-remat-p x) 1) (gx-def-pos x))
          ((= k (grv-kind "output")) (gx-output x))
          ((= k (grv-kind "kill")) (gx-kill x))
          ((= k (grv-kind "gamma")) (gx-gamma x))
          ((= k (grv-kind "theta")) (gx-theta x))
          ((= k (grv-kind "sample")) (gx-callout x (aref *grv-nargs* x) 1))
          ((or (= k (grv-kind "load")) (= k (grv-kind "store")) (= k (grv-kind "image-load")) (= k (grv-kind "image-store"))
               (= k (grv-kind "barrier")) (= k (grv-kind "atomic-add")) (= k (grv-kind "atomic-and"))
               (= k (grv-kind "atomic-or")))
           (when (= *gx-why* 0) (setq *gx-why-kind* k))
           (gx-refuse 1))
          ((and (= k *grvx64-call-out*) (= (aref *grv-kind-folds* k) 1)) (gx-callout x (aref *grv-nargs* x) 0))
          ((= (gx-has-plan k) 1)
           (when (= *gx-mode* 1)
             (let ((b (gx-unsafe-bit k)) (u (gx-unsafe-ulp k)))
               (declare (type u32 b u))
               (when (/= b 0)
                 (setq *grvx64-assume-ops* (logior *grvx64-assume-ops* b))
                 (when (> u *grvx64-assume-ulp*) (setq *grvx64-assume-ulp* u)))))
           (let ((f (aref *grv-p-fuse* x)))
             (declare (type u32 f))
             (if (and (/= f 0) (= (aref *grv-p-absorbed* (grvx64-fuse-inner x f)) 1))
                 (grvx64-fuse-emit x f)
                 (let ((r (gx-emit-kind x)))
                   (declare (type u32 r))
                   (gx-def x r)))))
          ;; a kind no form lowers here (fex2, flg2, fsin, fcos, the divisions, popcnt, clz, a constant bank at an
          ;; index of the lanes): by the caller, on each lane by GRV-FOLD
          ((= (aref *grv-kind-folds* k) 1) (gx-callout x (aref *grv-nargs* x) 0))
          ((= k (grv-kind "cbank")) (gx-callout x 1 0))
          (t (when (= *gx-why* 0) (setq *gx-why-kind* k)) (gx-refuse 1))))
  nil)

(defun gx-walk (mode)
  (setq *gx-mode* mode *gx-p* 0 *gx-pc* 0 *gx-ncall* 0 *gx-exec* +gx-slot-exec+ *gx-depth* 0 *gx-age* 0
        *gx-npool* 0 *gx-nfix* 0)
  (dotimes (r 16) (setf (aref *gx-reg-state* r) 0 (aref *gx-reg-ref* r) 0))
  (dotimes (x *grv-n*) (setf (aref *gx-node-reg* x) 0 (aref *gx-home* x) 0))
  (dotimes (s +gx-slots+) (setf (aref *gx-slot-end* s) 0))
  ;; a 128-bit class: r8 the frame at the group's lanes (+GF-CTL+ 10, a byte offset)
  (gx-group-base)
  ;; MXCSR saved, its reset value loaded; a call out's return goes on through the dispatch at the end
  (gx-mem (gx-f isa.x86::vstmxcsr.m32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 8)) 0 0)
  (gx-mem (gx-f isa.x86::vldmxcsr.m32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 9)) 0 0)
  (gx-emit (gx-f isa.x86::cmp.r/m32.imm32) 0 2 0 0)
  (let ((d (gx-jump (gx-f isa.x86::jne.rel32))))
    (declare (type u32 d))
    (gx-region 0)
    (gx-boundary)
    ;; the killed lanes' bits, then the exit every return takes
    (let ((k (gx-mask +gx-slot-kill+)))
      (declare (type u32 k))
      (gx-emit (gx-f isa.x86::vmovmskps.reg.ymm) 0 k 0 0)
      (gx-unpin-release k))
    (gx-mem (gx-f isa.x86::mov.r/m32.r32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 2)) 0 0)
    (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 0)
    (let ((exit *gx-pc*))
      (declare (type u32 exit))
      (gx-mem (gx-f isa.x86::vldmxcsr.m32) 0 +gx-rdi+ (gx-frame (+ +gf-ctl+ 8)) 0 0)
      (gx-vzeroupper)
      (gx-emit (gx-f isa.x86::ret) 0 0 0 0)
      ;; the dispatch: edx k + 1 goes on after call out k
      (gx-land d)
      (dotimes (c (min *gx-ncall* +gx-calls-max+))
        (gx-emit (gx-f isa.x86::cmp.r/m32.imm32) 0 2 0 (+ c 1))
        (gx-emit (gx-f isa.x86::je.rel32) 0 0 0 0)
        (gx-fix (aref *gx-resume* c)))
      (gx-emit (gx-f isa.x86::mov.r32.imm32) 0 0 0 0)
      (gx-emit (gx-f isa.x86::jmp.rel32) 0 0 0 0)
      (gx-fix exit)
      ;; the call outs' jumps to the exit
      (when (= mode 1)
        (dotimes (i *gx-nfix*) (when (= (aref *gx-fix-to* i) #xFFFFFFFF) (setf (aref *gx-fix-to* i) exit))))))
  nil)

(defun gx-finish ()
  "the pool after the code (32-byte aligned), every fix-up patched -> the code's bytes"
  (let ((at (logand (+ *gx-pc* 31) (lognot 31))))
    (declare (type u32 at))
    (when (> (+ at (* 4 *gx-npool*)) +gx-code-max+) (gx-refuse 3) (return-from gx-finish 0))
    (loop (when (>= *gx-pc* at) (return)) (setf (aref *gx-code* *gx-pc*) #xCC) (setq *gx-pc* (+ *gx-pc* 1)))
    (dotimes (i *gx-npool*)
      (let ((v (aref *gx-pool* i)))
        (declare (type u32 v))
        (dotimes (b 4) (setf (aref *gx-code* (+ at (* 4 i) b)) (ldb (byte 8 (* 8 b)) v)))))
    (dotimes (i *gx-nfix*)
      (let* ((end (aref *gx-fix-at* i)) (to (aref *gx-fix-to* i))
             (target (if (logbitp 31 to) (+ at (* 4 (logand to #x7FFFFFFF))) to))
             (rel (wrap 32 (- target end))))
        (declare (type u32 end to target rel))
        (dotimes (b 4) (setf (aref *gx-code* (+ (- end 4) b)) (ldb (byte 8 (* 8 b)) rel)))))
    (+ at (* 4 *gx-npool*))))

;;; ---- the code region and the run

;; a kernel: uint32_t kernel(uint32_t *frame, const uint32_t *banks, uint32_t resume) -> 0 done, or call
;; out k + 1 (its facts in the frame's +GF-CTL+); RESUME 0 the start, k + 1 after call out k.
;;   (host-code-commit-grv buf len)  LEN bytes of BUF into the recompiler's code region (the unix/win32 resolute's,
;;                                   as src/rec/hosts.lisp's host-code-commit, its lock taken) -> the
;;                                   entry, or FFFFFFFFh: the region is full
;;   (host-code-run-grv entry frame banks resume)   the kernel at ENTRY called
;;   (host-code-epoch-grv)           the region's resets so far: a kernel's entry is good while it is the
;;                                   same (the recompiler's reset, src/rec/block.lisp's REC-RESET, drops
;;                                   every kernel with its blocks; a cache of kernels drops its entries)

(defvar *gx-ref-used* 0 "reference only: the code region's bytes in use")

(defhost host-code-commit-grv ((buf (simple-array u8 (16384))) (len u32)) u32
  (declare (ignore buf))
  (let ((at *gx-ref-used*)) (setq *gx-ref-used* (* 16 (ceiling (+ at len) 16))) at))

;; a Lisp runs no machine code: the reference runs the graph (still the arena's: the reference compiles and
;; runs at once) by its kinds' meanings, which the code is checked against
(defhost host-code-run-grv ((entry u32) (frame (simple-array u32 (8192))) (banks (simple-array u32 (4096))) (resume u32)) u32
  (declare (ignore entry resume))
  (grvrun frame banks)
  0)

;; the reference's region is never reset
(defhost host-code-epoch-grv () u32 0)

(declaim (type u32 *grvx64-why* *grvx64-assume-ops* *grvx64-assume-ulp*))
(defparameter *grvx64-why* 0)
(defparameter *grvx64-assume-ops* 0
  "bitmask of :unsafe transcendental kinds emitted in the last GRVX64-COMPILE (0 under :exact)")
(defparameter *grvx64-assume-ulp* 0
  "worst-case ULP bound across :unsafe transcendental kinds emitted in the last GRVX64-COMPILE (0 under :exact)")

(defun grvx64-write-assume ()
  "print :assume bound summary for :unsafe transcendentals in the last GRVX64-COMPILE (no-op when 0)"
  (when (/= *grvx64-assume-ops* 0)
    (host-write-string ":assume :unsafe-transcendentals<=")
    (host-write-udec *grvx64-assume-ulp*)
    (host-write-string "ulp-")
    (gx-write-unsafe-profile)
    (host-write-string " (")
    (let ((first 1))
      (declare (type u32 first))
      (when (/= (logand *grvx64-assume-ops* 1) 0)
        (when (= first 0) (host-write-string " ")) (setq first 0) (host-write-string "fex2"))
      (when (/= (logand *grvx64-assume-ops* 2) 0)
        (when (= first 0) (host-write-string " ")) (setq first 0) (host-write-string "flg2"))
      (when (/= (logand *grvx64-assume-ops* 4) 0)
        (when (= first 0) (host-write-string " ")) (setq first 0) (host-write-string "fsin"))
      (when (/= (logand *grvx64-assume-ops* 8) 0)
        (when (= first 0) (host-write-string " ")) (setq first 0) (host-write-string "fcos"))
      (when (/= (logand *grvx64-assume-ops* 16) 0)
        (when (= first 0) (host-write-string " ")) (setq first 0) (host-write-string "fpow")))
    (host-write-string ")"))
  nil)

(defun grvx64-compile ()
  "the graph (its roots given) as AVX2 code in the code region -> its entry, or +GRV-NONE+ (*GRVX64-WHY*)"
  (setq *gx-why* 0 *gx-why-kind* 0 *gx-theta-max* 0 *grvx64-assume-ops* 0 *grvx64-assume-ulp* 0)
  (grv-dead)
  (when (= (grv-p-outs 0 0 0) 1) (gx-refuse 7))
  (gr-outs-link)
  (if (and (= *grvx64-fuse* 1) (= *grvx64-call-out* +grv-none+))
      (grv-p-fuse grvx64-fuse-match grvx64-fuse-inner)
      (grv-p-count-uses))
  (grv-p-liveness-reset)
  (setq *gx-theta-max* (grv-p-theta-max-carry))
  (when (> *gx-theta-max* (- +gx-slots+ +gx-slot-homes+)) (gx-refuse 4))
  (when (/= *gx-why* 0)
    (setq *grvx64-why* *gx-why* *grvx64-assume-ops* 0 *grvx64-assume-ulp* 0)
    (return-from grvx64-compile +grv-none+))
  (gx-walk 0)
  (gx-walk 1)
  (let ((len (if (= *gx-why* 0) (gx-finish) 0)))
    (declare (type u32 len))
    (setq *grvx64-why* *gx-why*)
    (if (/= *gx-why* 0)
        (progn (setq *grvx64-assume-ops* 0 *grvx64-assume-ulp* 0) +grv-none+)
        (let ((at (host-code-commit-grv *gx-code* len)))
          (declare (type u32 at))
          (if (= at #xFFFFFFFF)
              (progn (setq *grvx64-why* 3 *grvx64-assume-ops* 0 *grvx64-assume-ulp* 0) +grv-none+)
              at)))))

(defun grvx64-masks (frame)
  "the frame's lane bits (+GF-CTL+ 0 and 1) as the masks the code reads, the killed lanes none, MXCSR's
   reset value"
  (declare (type (simple-array u32 (8192)) frame))
  (dotimes (l 8)
    (setf (aref frame (+ +gf-spill+ (* 8 +gx-slot-exec+) l)) (if (logbitp l (aref frame +gf-ctl+)) #xFFFFFFFF 0)
          (aref frame (+ +gf-spill+ (* 8 +gx-slot-cover+) l)) (if (logbitp l (aref frame (+ +gf-ctl+ 1))) #xFFFFFFFF 0)
          (aref frame (+ +gf-spill+ (* 8 +gx-slot-kill+) l)) 0
          (aref frame (+ +gf-spill+ (* 8 +gx-slot-ids+) l)) l))
  (setf (aref frame (+ +gf-ctl+ 9)) #x1F80 (aref frame (+ +gf-ctl+ 2)) 0)
  nil)

(defmacro gx-class-lanes () (grvx64-class-lanes))

(defun grvx64-run (entry frame banks)
  "the code at ENTRY on FRAME's lanes, its call outs answered: a sample by GRVRUN-SAMPLE, another kind on
   each lane by GRV-FOLD (a constant bank's word from BANKS)"
  (declare (type u32 entry) (type (simple-array u32 (8192)) frame) (type (simple-array u32 (4096)) banks))
  (grvx64-masks frame)
  ;; a 128-bit class runs the eight lanes as groups (the code's lanes at the group's byte offset): its
  ;; call outs' lanes and its killed lanes are the group's
  (let ((lanes (gx-class-lanes)) (killed 0))
    (declare (type u32 lanes killed))
    (dotimes (g (floor 8 lanes))
      (setf (aref frame (+ +gf-ctl+ +gx-ctl-group+)) (* 4 lanes g))
      (let ((resume 0))
        (declare (type u32 resume))
        (loop
          (let ((r (host-code-run-grv entry frame banks resume)))
            (declare (type u32 r))
            (when (= r 0) (return))
            (let ((k (aref frame (+ +gf-ctl+ 3))) (imm (aref frame (+ +gf-ctl+ 7))) (n (aref frame (+ +gf-ctl+ 4)))
                  (mask (wrap 32 (ash (aref frame (+ +gf-ctl+ 5)) (* lanes g)))))
              (declare (type u32 k imm n mask))
              (if (= k (grv-kind "sample"))
                  (grvrun-sample frame imm n mask)
                  ;; a bool is a mask in the code, 0 or 1 to GRV-FOLD
                  (let ((bools (aref frame (+ +gf-ctl+ +gx-ctl-bools+))))
                    (declare (type u32 bools))
                    (dotimes (l 8)
                      (when (logbitp l mask)
                        (let ((a (aref frame (+ +gf-sarg+ l))) (b (aref frame (+ +gf-sarg+ 8 l))) (c (aref frame (+ +gf-sarg+ 16 l))))
                          (declare (type u32 a b c))
                          (when (logbitp 0 bools) (setq a (logand a 1)))
                          (when (logbitp 1 bools) (setq b (logand b 1)))
                          (when (logbitp 2 bools) (setq c (logand c 1)))
                          (let ((v (if (= k (grv-kind "cbank"))
                                       (aref banks (+ (* +gf-bank+ (logand imm 1)) (logand a (- +gf-bank+ 1))))
                                       (wrap 32 (grv-fold k (if (> n 0) a 0) (if (> n 1) b 0) (if (> n 2) c 0))))))
                            (declare (type u32 v))
                            (setf (aref frame (+ +gf-sres+ l)) (if (logbitp 3 bools) (wrap 32 (- 0 (logand v 1))) v))))))))
              (setq resume r)))))
      (setq killed (logior killed (wrap 32 (ash (aref frame (+ +gf-ctl+ 2)) (* lanes g))))))
    (setf (aref frame (+ +gf-ctl+ 2)) killed))
  nil)
