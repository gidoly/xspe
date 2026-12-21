;; A64's FRINTX and its Inexact, and the conversions to and from fixed point
;; with as many fraction bits as the integer has (64, and 32 in the 32-bit
;; forms): each case is a word llvm-mc encoded (LLVM 23.1.6,
;; --triple=aarch64 -mattr=+neon -show-encoding) for the assembly in its
;; label, run once on V1 and X1 with FPSR cleared. The values are the Arm
;; ARM's FPRoundInt and FPToFixed worked out by hand: FRINTX raises Inexact
;; (FPSR bit 4) where the result is not the operand, FRINTI never; FPToFixed
;; scales by 2^fbits exactly, rounds toward zero, and a result outside the
;; integer saturates with Invalid Operation (bit 0) and no Inexact, as a NaN
;; gives 0 with it. The same file is evaluated (a64_fpfix: ctil --eval, with
;; run.lisp calling main) and lowered to C (lower_a64fpfix): both print the
;; same. With hlebuild.lisp before the description (a64_fpfix_hle,
;; lower_a64fpfix_hle) the values are the same and FPSR's cumulative flags
;; are those an hle build keeps (src/isa/a64/fp.lisp).
(in-package :isa.a64)

(defvar *cpu* (make-a64))
(declaim (type a64 *cpu*))

;; WORD run with V1 = IN and X1 = IN's low half under FPCR; then V0 (or X0
;; where GPR is 1), FPSR and the exception
(defun fx-run (word in fpcr gpr)
  (declare (type (unsigned-byte 32) word fpcr) (type (unsigned-byte 128) in) (type bit gpr))
  (let ((cpu *cpu*))
    (setf (aref (a64-v cpu) 1) in
          (aref (a64-x cpu) 1) (ldb (byte 64 0) in)
          (aref (a64-v cpu) 0) 0
          (aref (a64-x cpu) 0) 0
          (a64-fpcr cpu) fpcr
          (a64-fpsr cpu) 0
          (a64-exc cpu) 0)
    (a64-execute cpu word)
    (host-write-string " ")
    (if (= gpr 1)
        (host-write-hex (aref (a64-x cpu) 0) 16)
        (progn (host-write-hex (ldb (byte 64 64) (aref (a64-v cpu) 0)) 16)
               (host-write-hex (ldb (byte 64 0) (aref (a64-v cpu) 0)) 16)))
    (host-write-string " fpsr ")
    (host-write-hex (a64-fpsr cpu) 2)
    (host-write-string " exc ")
    (host-write-dec (a64-exc cpu))
    (host-newline)))

;; (fx label word in [:fpcr c] [:gpr t]): LABEL, padded, then FX-RUN's line
(defmacro fx (label word in &key (fpcr 0) gpr)
  `(progn (host-write-string ,(format nil "~46A" label))
          (fx-run ,word ,in ,fpcr ,(if gpr 1 0))))

;; FPCR: RMode at bits 23-22 (01 RP, 10 RM, 11 RZ), FZ bit 24, DN bit 25
(defconstant +rp+ #x400000)
(defconstant +rm+ #x800000)
(defconstant +rz+ #xC00000)
(defconstant +fz+ #x1000000)
(defconstant +dn+ #x2000000)

(define-entry main "main" ()
  ;; ---- FRINTX: FPRoundInt with exact, in FPCR's mode
  (fx "frintx d0, d1: 0.3" #x1E674020 #x3FD3333333333333)
  (fx "frintx d0, d1: 2.5, the tie to even" #x1E674020 #x4004000000000000)
  (fx "frintx d0, d1: 1024.5" #x1E674020 #x4090020000000000)
  (fx "frintx d0, d1: -0.7" #x1E674020 #xBFE6666666666666)
  (fx "frintx d0, d1: 2.0, exact" #x1E674020 #x4000000000000000)
  (fx "frintx d0, d1: 2^52 + 1, exact" #x1E674020 #x4330000000000001)
  (fx "frintx d0, d1: -0, exact" #x1E674020 #x8000000000000000)
  (fx "frintx d0, d1: an infinity, exact" #x1E674020 #x7FF0000000000000)
  (fx "frintx d0, d1: 0.3 toward plus infinity" #x1E674020 #x3FD3333333333333 :fpcr +rp+)
  (fx "frintx d0, d1: -0.3 toward minus infinity" #x1E674020 #xBFD3333333333333 :fpcr +rm+)
  (fx "frintx d0, d1: -0.7 toward zero" #x1E674020 #xBFE6666666666666 :fpcr +rz+)
  (fx "frintx d0, d1: 3.0 toward zero, exact" #x1E674020 #x4008000000000000 :fpcr +rz+)
  ;; a quiet NaN as it is, a signalling one made quiet with Invalid Operation: no Inexact
  (fx "frintx d0, d1: a quiet NaN" #x1E674020 #x7FF8000000000123)
  (fx "frintx d0, d1: a signalling NaN" #x1E674020 #x7FF0000000000001)
  ;; under DN either gives the default NaN, the signalling one still with Invalid Operation
  (fx "frintx d0, d1: a quiet NaN under DN" #x1E674020 #x7FF8000000000123 :fpcr +dn+)
  (fx "frintx d0, d1: a signalling NaN under DN" #x1E674020 #x7FF0000000000001 :fpcr +dn+)
  ;; under FZ a subnormal is read as a zero (Input Denormal, bit 7), which is integral
  (fx "frintx d0, d1: a subnormal under FZ" #x1E674020 #x0000000000000001 :fpcr +fz+)
  (fx "frintx d0, d1: a subnormal" #x1E674020 #x0000000000000001)
  (fx "frintx s0, s1: 0.5" #x1E274020 #x3F000000)
  (fx "frintx s0, s1: 1.5" #x1E274020 #x3FC00000)
  (fx "frintx s0, s1: 3.0, exact" #x1E274020 #x40400000)
  (fx "frintx s0, s1: a signalling NaN" #x1E274020 #x7F800001)
  (fx "frintx v0.2d, v1.2d: 4.0 and 1.5" #x6E619820 #x40100000000000003FF8000000000000)
  (fx "frintx v0.2d, v1.2d: 4.0 and 2.0, exact" #x6E619820 #x40100000000000004000000000000000)
  ;; a NaN lane raises no Inexact, and the lane beside it that rounds does
  (fx "frintx v0.2d, v1.2d: a signalling NaN and 1.5" #x6E619820 #x7FF00000000000013FF8000000000000)
  (fx "frintx v0.4s, v1.4s: 1.0, 2.0, 2.5, 4.0" #x6E219820 #x4080000040200000400000003F800000)
  ;; FRINTI: the same values, never Inexact
  (fx "frinti d0, d1: 0.3" #x1E67C020 #x3FD3333333333333)
  (fx "frinti d0, d1: 2.5" #x1E67C020 #x4004000000000000)

  ;; ---- FCVTZS, FCVTZU (scalar, fixed-point) to X with 64 fraction bits: the value times 2^64
  (fx "fcvtzs x0, d1, #64: 0.25" #x9E580020 #x3FD0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: 0.3" #x9E580020 #x3FD3333333333333 :gpr t)
  (fx "fcvtzs x0, d1, #64: -0.5, the least" #x9E580020 #xBFE0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: 2^-64" #x9E580020 #x3BF0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: 2^-65, inexact" #x9E580020 #x3BE0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: -1.5 x 2^-64, inexact" #x9E580020 #xBBF8000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: a subnormal, inexact" #x9E580020 #x0000000000000001 :gpr t)
  (fx "fcvtzs x0, d1, #64: 0.5 saturates" #x9E580020 #x3FE0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: 1.0 saturates" #x9E580020 #x3FF0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: -0.75 saturates" #x9E580020 #xBFE8000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: the largest double" #x9E580020 #x7FEFFFFFFFFFFFFF :gpr t)
  (fx "fcvtzs x0, d1, #64: plus infinity" #x9E580020 #x7FF0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: minus infinity" #x9E580020 #xFFF0000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: a quiet NaN" #x9E580020 #x7FF8000000000000 :gpr t)
  (fx "fcvtzs x0, d1, #64: a signalling NaN" #x9E580020 #x7FF0000000000001 :gpr t)
  (fx "fcvtzu x0, d1, #64: 0.75" #x9E590020 #x3FE8000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: 1 - 2^-53, the most" #x9E590020 #x3FEFFFFFFFFFFFFF :gpr t)
  (fx "fcvtzu x0, d1, #64: 2^-63" #x9E590020 #x3C00000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: -0" #x9E590020 #x8000000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: 1.0 saturates" #x9E590020 #x3FF0000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: -0.25 saturates" #x9E590020 #xBFD0000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: -2^-65, inexact" #x9E590020 #xBBE0000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: minus infinity" #x9E590020 #xFFF0000000000000 :gpr t)
  (fx "fcvtzu x0, d1, #64: a quiet NaN" #x9E590020 #x7FF8000000000000 :gpr t)
  ;; a single: its product by 2^64 overflows the format from 2^64 up, where the integer saturates anyway
  (fx "fcvtzs x0, s1, #64: 0.25" #x9E180020 #x3E800000 :gpr t)
  (fx "fcvtzs x0, s1, #64: minus the largest single" #x9E180020 #xFF7FFFFF :gpr t)
  (fx "fcvtzu x0, s1, #64: 0.75" #x9E190020 #x3F400000 :gpr t)
  (fx "fcvtzu x0, s1, #64: the largest single" #x9E190020 #x7F7FFFFF :gpr t)
  ;; the 32-bit forms with 32 fraction bits; more (scale<5> 0) is undefined
  (fx "fcvtzs w0, d1, #32: 0.25" #x1E588020 #x3FD0000000000000 :gpr t)
  (fx "fcvtzs w0, d1, #32: -0.5, the least" #x1E588020 #xBFE0000000000000 :gpr t)
  (fx "fcvtzs w0, d1, #32: 0.5 saturates" #x1E588020 #x3FE0000000000000 :gpr t)
  (fx "fcvtzu w0, s1, #32: 0.75" #x1E198020 #x3F400000 :gpr t)
  (fx "fcvtzu w0, s1, #32: 1.0 saturates" #x1E198020 #x3F800000 :gpr t)
  (fx "fcvtzs w0, d1 with scale 0: undefined" #x1E580020 #x3FD0000000000000 :gpr t)

  ;; ---- FCVTZS, FCVTZU (Advanced SIMD, fixed-point), scalar and vector
  (fx "fcvtzs d0, d1, #64: 0.25" #x5F40FC20 #x3FD0000000000000)
  (fx "fcvtzs d0, d1, #64: 1.0 saturates" #x5F40FC20 #x3FF0000000000000)
  (fx "fcvtzu d0, d1, #64: 0.75" #x7F40FC20 #x3FE8000000000000)
  (fx "fcvtzu d0, d1, #64: -1.0 saturates" #x7F40FC20 #xBFF0000000000000)
  (fx "fcvtzs s0, s1, #32: 0.25" #x5F20FC20 #x3E800000)
  (fx "fcvtzu s0, s1, #32: a NaN" #x7F20FC20 #x7FC00000)
  (fx "fcvtzs v0.2d, v1.2d, #64: -0.5 and 0.25" #x4F40FC20 #xBFE00000000000003FD0000000000000)
  (fx "fcvtzu v0.2d, v1.2d, #64: 2^-63 and 0.75" #x6F40FC20 #x3C000000000000003FE8000000000000)
  (fx "fcvtzs v0.2d, v1.2d, #64: -1.0 and 1.0" #x4F40FC20 #xBFF00000000000003FF0000000000000)
  (fx "fcvtzu v0.2d, v1.2d, #64: -1.0 and 1.0" #x6F40FC20 #xBFF00000000000003FF0000000000000)
  (fx "fcvtzs v0.4s, v1.4s, #32: -1, -0.5, 0.5, 0.25" #x4F20FC20 #xBF800000BF0000003F0000003E800000)
  (fx "fcvtzu v0.4s, v1.4s, #32: NaN, -0.25, 1, 0.75" #x6F20FC20 #x7FC00000BE8000003F8000003F400000)

  ;; ---- SCVTF, UCVTF with 64 fraction bits: the integer times 2^-64
  (fx "scvtf d0, x1, #64: 2^62" #x9E420020 #x4000000000000000)
  (fx "scvtf d0, x1, #64: -2^63" #x9E420020 #x8000000000000000)
  (fx "ucvtf d0, x1, #64: 3 x 2^62" #x9E430020 #xC000000000000000)
  (fx "ucvtf d0, x1, #64: 1" #x9E430020 1)
  (fx "ucvtf d0, x1, #64: 2^64 - 1, inexact" #x9E430020 #xFFFFFFFFFFFFFFFF)
  (fx "scvtf d0, d1, #64: 2^62" #x5F40E420 #x4000000000000000)
  (fx "ucvtf v0.2d, v1.2d, #64: 1 and 3 x 2^62" #x6F40E420 #x0000000000000001C000000000000000))

#-ctil (main)
