;;;; fpu.lisp - PPU scalar floating point and the FPSCR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FPRs hold doubles. The arithmetic is the kit's IEEE primitives
;;;; (src/core/float.lisp, docs/float.md: fadd, fmul, ffma, fcvt, fflags ...)
;;;; with PowerPC's rules written around them, [PPCISA] Book I chapter 4:
;;;;
;;;;  * rounding: FPSCR[RN] for every arithmetic instruction (4.3.6, p. 93);
;;;;  * NaNs: the first NaN operand in the order FRA, FRB, FRC, made quiet (and
;;;;    cut to single precision by the single forms); an invalid operation
;;;;    gives the default QNaN 0x7FF8000000000000 (4.4.1.2, p. 97). These are
;;;;    decided here before a primitive runs, so a primitive never sees a NaN
;;;;    or an invalid case and its own NaN result never shows;
;;;;  * the invalid operation's kind, VXSNAN VXISI VXIDI VXZDZ VXIMZ VXVC
;;;;    VXSQRT VXCVI, is written per instruction (4.4.1.1, p. 96);
;;;;  * OX UX XX ZX and FI come from `fflags`, underflow detected before
;;;;    rounding (4.4.4.1, p. 98); FR, "the fraction was incremented"
;;;;    (4.2.2, p. 88; 4.3.6), is the result differing from the same
;;;;    operation rounded toward zero;
;;;;  * the single-precision instructions round the exact result once, to
;;;;    single (4.3.5.1, p. 92-93). The operands are doubles, so the
;;;;    operation runs in double precision rounded to odd, then that is
;;;;    rounded to single: rounding to odd at two or more extra bits makes
;;;;    the second rounding exact, in every mode [BOLDO08] (`fp-round-op`).
;;;;
;;;; With all exceptions disabled, as LV2 runs user code: FX, VX and FEX
;;;; summaries; OX, UX, ZX, XX; the VX* bits; FR and FI; FPRF. Rc = 1 copies
;;;; FX FEX VX OX to CR1.
;;;;
;;;; An hle build computes the values only (docs/design.md, the HLE row:
;;;; float flags no game reads; the maintainer's choice, as for the SPU's
;;;; single-precision flags): what an arithmetic instruction, a conversion
;;;; or a compare records in the FPSCR (the exception bits and their
;;;; summaries, FR, FI, FPRF) is left out (`fp-flags`), and those bits stay
;;;; as the FPSCR moves put them. RN and the enables are state in every
;;;; build. An lle build and a load with no build model keep it all.
;;;;
;;;; The arithmetic is written as macros over the instruction's operands, so
;;;; that instruction selection reads the value an instruction writes as one
;;;; expression of the core primitives (src/isel/symexec.lisp reads no
;;;; function of this package). What an operation reports to `fp-commit`
;;;; (its IEEE flags, FR, VXCVI's condition) goes through the variable `fpx`
;;;; that `fp-arith` binds around it.
;;;;
;;;; TODO: enabled exceptions (VE/OE/UE/ZE/XE = 1: no FRT update on invalid
;;;; or zero divide, scaled results on overflow/underflow, the program
;;;; interrupt); NI (non-IEEE) mode; mffs's high word is (undefined 32).

(in-package :isa.ppc)

;; PowerPC Book I ch. 4 float mode declared for isel (src/core/fmode.lisp, src/isel/ppc.lisp)
(deffloat-mode ppu :fpscr
  :formats (:f32 :f64)
  :control (fpscr (rn 0 2))
  :rounding (:rne :rtz :rup :rdn :field (0 2) :codes (:rne :rtz :rup :rdn))
  :nan-rule :first-operand
  :default-nan ((:f32 . #x7FC00000) (:f64 . #x7FF8000000000000))
  :snan :quieted
  :tininess :before
  :exceptions (:slot fpscr
               :sticky ((:invalid 29) (:divzero 26) (:overflow 28) (:underflow 27) (:inexact 25))
               :traps (3 7))
  :inf-nan :ieee
  :denormals :ieee
  :fused t)

;;; FPSCR bits, MSB-0 within the 32-bit FPSCR ([PPCISA] 4.2.2, p. 86-88)

(defconstant +fx+ 0) (defconstant +fex+ 1) (defconstant +vx+ 2) (defconstant +ox+ 3)
(defconstant +ux+ 4) (defconstant +zx+ 5) (defconstant +xx+ 6) (defconstant +vxsnan+ 7)
(defconstant +vxisi+ 8) (defconstant +vxidi+ 9) (defconstant +vxzdz+ 10) (defconstant +vximz+ 11)
(defconstant +vxvc+ 12) (defconstant +fr+ 13) (defconstant +fi+ 14)
(defconstant +vxsoft+ 21) (defconstant +vxsqrt+ 22) (defconstant +vxcvi+ 23)
(defconstant +ve+ 24) (defconstant +oe+ 25) (defconstant +ue+ 26) (defconstant +ze+ 27) (defconstant +xe+ 28)

(defmacro fpscr-bit (i) `(msb-bit 32 (reg fpscr) ,i))
(defmacro set-fpscr-bit (i v) `(set-reg fpscr (dpb ,v (byte 1 (- 31 ,i)) (reg fpscr))))
(defmacro fpscr-rn () `(bit-field (reg fpscr) 0 2))
;; the exception bits (sticky; their 0 -> 1 transition sets FX)
(defconstant +fpscr-exc-mask+ #x1FF80700)

;; FPSCR[RN] as a primitive's rounding mode: RN is 0 nearest even, 1 toward
;; zero, 2 toward +infinity, 3 toward -infinity; the primitives count
;; :rne :rna :rtz :rup :rdn from 0
(defmacro fpscr-rm () `(let ((rn (fpscr-rn))) (if (= rn 0) 0 (+ rn 1))))

(defconstant +f64-qnan+ #x7FF8000000000000)   ; PowerPC's default NaN
(defconstant +f64-inf+ #x7FF0000000000000)

;;; what an instruction records in the FPSCR beside its value: left out when
;;; a PowerPC guest runs an hle build (kept when PPU is the host ISA)
(defmacro fp-flags (&body body)
  (if (and (build-has :hle)
           (member (build-value :cpu) '(:cell :cellhv :xenon :gekko :broadway :espresso nil)))
      nil
      `(progn ,@body)))

;;; fpx: what the operation reports to fp-commit. Its IEEE flags (the
;;; `fflags` mask: invalid 1, divide-by-zero 2, overflow 4, underflow 8,
;;; inexact 16), FR, and VXCVI's condition for the conversions. A variable
;;; of the instruction (fp-arith, fp-to-int), read where the flags are
;;; recorded only. (The state's ppu-fpx slot held it between two functions
;;; before; the slot stays in the struct, the HLE contract's.)
(defconstant +fpx-fr+ 32)
(defconstant +fpx-cvi+ 64)

;; fpx <- the flags of an operation and FR (1 when the rounded result is
;; not the one rounded toward zero)
(defmacro set-fpx (flags fr) `(fp-flags (setq fpx (logior ,flags (ash ,fr 5)))))

;; recompute the VX and FEX summaries (the FPSCR moves' too, in every build)
(defmacro fpscr-summary ()
  ;; VX: any VX* bit. FEX: (VX&VE) | (OX&OE) | (UX&UE) | (ZX&ZE) | (XX&XE);
  ;; the enables VE..XE (bits 24..28) are in the order of VX..XX (2..6)
  `(let* ((f (reg fpscr))
          (vx (b2i (/= (logand f #x01F80700) 0)))
          (fex (b2i (/= (logand (bit-field f 3 5) (logior (ash vx 4) (bit-field f 25 4))) 0))))
     (set-reg fpscr (dpb vx (byte 1 29) (dpb fex (byte 1 30) f)))))

;; set the exception bit i (and FX when it was clear): mtfsb1's, in every build
(defmacro fpscr-raise (i)
  `(when (= (fpscr-bit ,i) 0)
     (set-fpscr-bit ,i 1)
     (set-fpscr-bit +fx+ 1)))

;; an instruction's exception i, recorded
(defmacro fp-raise (i) `(fp-flags (fpscr-raise ,i)))

;; FPRF of a result: C FL FG FE FU (4.2.2, p. 88). A single-precision
;; result (SGL 1, held as a double) is classed in single precision:
;; denormalized below 2^-126, a double exponent field under 897.
(defun fprf-class (sgl d)
  (declare (type (unsigned-byte 1) sgl) (type (unsigned-byte 64) d))
  (let ((neg (= (fsign :f64 d) 1)))
    (cond ((fnan-p :f64 d) #b10001)
          ((finf-p :f64 d) (if neg #b01001 #b00101))
          ((fzero-p :f64 d) (if neg #b10010 #b00010))
          ((if (= sgl 1) (< (bit-field d 52 11) 897) (fsubnormal-p :f64 d))
           (if neg #b11000 #b10100))
          (t (if neg #b01000 #b00100)))))

;; after an arithmetic instruction producing r (single precision when sgl):
;; FR FI from fpx, the sticky OX UX ZX XX, FPRF, summaries
(defmacro fp-commit (sgl r)
  `(fp-flags
     (let ((fi (b2i (/= (logand fpx +fflag-inexact+) 0))))
       (set-fpscr-bit +fr+ (b2i (/= (logand fpx +fpx-fr+) 0)))
       (set-fpscr-bit +fi+ fi)
       (when (= fi 1) (fp-raise +xx+))
       (when (/= (logand fpx +fflag-overflow+) 0) (fp-raise +ox+))
       (when (/= (logand fpx +fflag-underflow+) 0) (fp-raise +ux+))
       (when (/= (logand fpx +fflag-divzero+) 0) (fp-raise +zx+))
       (set-reg fpscr (dpb (fprf-class ,sgl ,r) (byte 5 12) (reg fpscr)))
       (fpscr-summary))))

;; CR1 <- FX FEX VX OX
(defmacro rc-cr1 () `(when (= rc 1) (set-cr-field 1 (msb-field 32 (reg fpscr) 0 4))))

;; an invalid operation: raise bit i, give the default QNaN
(defmacro fp-invalid (i)
  `(progn (fp-raise ,i) (set-fpx 0 0) +f64-qnan+))

;; the NaN result when one of a, b, c (variables) is a NaN: VXSNAN for any
;; signalling operand, then the first NaN of a, b, c made quiet (cut to
;; single when sgl)
(defmacro fp-nan (sgl a b c)
  `(progn
     (fp-flags (when (or (fsnan-p :f64 ,a) (fsnan-p :f64 ,b) (fsnan-p :f64 ,c)) (fp-raise +vxsnan+)))
     (set-fpx 0 0)
     (let ((n (fquiet :f64 (cond ((fnan-p :f64 ,a) ,a) ((fnan-p :f64 ,b) ,b) (t ,c)))))
       (if (= ,sgl 1) (logand n #xFFFFFFFFE0000000) n))))

(defmacro any-nan (&rest xs) `(or ,@(mapcar (lambda (x) `(fnan-p :f64 ,x)) xs)))

;;; Rounding to the result's precision

;; the double d (not a NaN) rounded to single per rm, as a double; fpx <-
;; the rounding's flags, or'ed with the invalid and divide-by-zero flags of
;; the operation that produced d (prior); rm and d variables
(defmacro fp-to-single (rm d prior)
  `(let ((s (fcvt :f32 :f64 ,rm ,d)))
     (set-fpx (logior (logand ,prior (logior +fflag-invalid+ +fflag-divzero+))
                      (fflags fcvt :f32 :f64 ,rm ,d :tiny :before))
              (b2i (/= s (fcvt :f32 :f64 :rtz ,d))))
     (fcvt :f64 :f32 :rne s)))

;; (op :f64 rm args...), the primitive op on operands that are not NaNs and
;; not an invalid case, rounded to double (sgl 0) or once to single (sgl 1)
;; per FPSCR[RN]; fpx <- its flags. Single precision: op in double
;; precision rounded to odd (toward zero, then the lowest bit set when
;; inexact), then to single in RN [BOLDO08]; an exact zero takes its sign
;; from RN, so it comes from op in RN.
(defmacro fp-round-op (sgl op &rest args)
  (let ((vars (loop repeat (length args) collect (gensym "X"))))
    `(let ((rm (fpscr-rm)) ,@(mapcar #'list vars args))
       (if (= ,sgl 1)
           (let* ((z (,op :f64 :rtz ,@vars))
                  (zf (fflags ,op :f64 :rtz ,@vars))
                  (odd (cond ((/= (logand zf +fflag-inexact+) 0) (logior z 1))
                             ((fzero-p :f64 z) (,op :f64 rm ,@vars))
                             (t z))))
             (fp-to-single rm odd zf))
           (let ((r (,op :f64 rm ,@vars)))
             (fp-flags
               (let ((f (fflags ,op :f64 rm ,@vars :tiny :before)))
                 (set-fpx f (if (= (logand f +fflag-inexact+) 0) 0 (b2i (/= r (,op :f64 :rtz ,@vars)))))))
             r)))))

;;; The arithmetic: PowerPC's NaN and invalid cases, then the primitive
;;; (4.6.5, p. 111-114)

;; each operation's operands are bound once, to names of its own

;; a + b, or a - b (sub 1, known when the instruction is written)
(defmacro fp-add-op (sgl a b sub)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (cond ((any-nan ,x ,y) (fp-nan ,sgl ,x ,y ,y))
             ((and (finf-p :f64 ,x) (finf-p :f64 ,y) (/= (fsign :f64 ,x) (logxor (fsign :f64 ,y) ,sub)))
              (fp-invalid +vxisi+))
             (t (fp-round-op ,sgl ,(if (eql sub 1) 'fsub 'fadd) ,x ,y))))))

(defmacro fp-mul-op (sgl a c)
  (let ((x (gensym "A")) (z (gensym "C")))
    `(let ((,x ,a) (,z ,c))
       (cond ((any-nan ,x ,z) (fp-nan ,sgl ,x ,z ,z))
             ((or (and (finf-p :f64 ,x) (fzero-p :f64 ,z)) (and (fzero-p :f64 ,x) (finf-p :f64 ,z)))
              (fp-invalid +vximz+))
             (t (fp-round-op ,sgl fmul ,x ,z))))))

;; a zero divisor of a finite nonzero dividend: ZX, from the primitive's
;; divide-by-zero flag
(defmacro fp-div-op (sgl a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (cond ((any-nan ,x ,y) (fp-nan ,sgl ,x ,y ,y))
             ((and (finf-p :f64 ,x) (finf-p :f64 ,y)) (fp-invalid +vxidi+))
             ((and (fzero-p :f64 ,x) (fzero-p :f64 ,y)) (fp-invalid +vxzdz+))
             (t (fp-round-op ,sgl fdiv ,x ,y))))))

;; a * c + b, fused (4.6.5.2, p. 113: one rounding); b already negated by
;; the subtract forms, nb the original b, which a NaN result must keep. The
;; NaN operands come first: infinity times zero with a NaN frB gives that
;; NaN and no VXIMZ (4.4.1.2)
(defmacro fp-fma-op (sgl a c b nb)
  (let ((x (gensym "A")) (z (gensym "C")) (y (gensym "B")) (n (gensym "NB")))
    `(let ((,x ,a) (,z ,c) (,y ,b) (,n ,nb))
       (cond ((any-nan ,x ,n ,z) (fp-nan ,sgl ,x ,n ,z))
             ((or (and (finf-p :f64 ,x) (fzero-p :f64 ,z)) (and (fzero-p :f64 ,x) (finf-p :f64 ,z)))
              (fp-invalid +vximz+))
             ((and (or (finf-p :f64 ,x) (finf-p :f64 ,z)) (finf-p :f64 ,y)
                   (/= (logxor (fsign :f64 ,x) (fsign :f64 ,z)) (fsign :f64 ,y)))
              (fp-invalid +vxisi+))
             (t (fp-round-op ,sgl ffma ,x ,z ,y))))))

;; the square root; -0 gives -0
(defmacro fp-sqrt-op (sgl b)
  (let ((y (gensym "B")))
    `(let ((,y ,b))
       (cond ((fnan-p :f64 ,y) (fp-nan ,sgl ,y ,y ,y))
             ((and (= (fsign :f64 ,y) 1) (not (fzero-p :f64 ,y))) (fp-invalid +vxsqrt+))
             (t (fp-round-op ,sgl fsqrt ,y))))))

;; an arithmetic instruction: FRT <- the result, FPSCR, CR1. fpx is what
;; the operation in expr reports (set-fpx), for fp-commit. On a model with
;; :paired-singles a single-precision result goes to both halves of FRT
;; (ps.lisp; [DOLPHIN] Interpreter_FloatingPoint.cpp, the single forms' Fill)
(defmacro fp-arith (sgl expr &environment env)
  (if (ppu-has-in env :paired-singles)
      `(let ((fpx 0))
         (declare (ignorable fpx))
         (let ((r ,expr))
           (fp-commit ,sgl r)
           (set-reg fpr frt r)
           (when (= ,sgl 1) (set-reg ps1 frt r))
           (rc-cr1)))
      `(let ((fpx 0))
         (declare (ignorable fpx))
         (let ((r ,expr))
           (fp-commit ,sgl r)
           (set-reg fpr frt r)
           (rc-cr1)))))

;; the C operand of a multiply: on a model with :paired-singles a
;; single-precision multiply takes it rounded to 25 bits of mantissa
;; (ps.lisp's MUL-C25; [DOLPHIN] fmulsx, NI_madd_msub's Force25Bit)
(defmacro mul-c (sgl c &environment env)
  (if (ppu-has-in env :paired-singles) `(if (= ,sgl 1) (mul-c25 ,c) ,c) c))

;; the instruction definitions: (op 63 double, 59 single)
(defmacro def-fp-arith (name dname op xo fields asm-ops doc expr &optional features)
  `(progn
     (deffp ,name ((63 6) ,fields (,xo 5) "rc:1") (:asm ,(ppu-mnemonic name) ,@asm-ops)
       ,@(when features `((:feature ,@features))) (:doc ,doc)
       (let ((sgl 0)) (fp-arith sgl ,expr)))
     ,@(when dname
         `((deffp ,dname ((59 6) ,fields (,xo 5) "rc:1") (:asm ,(ppu-mnemonic dname) ,@asm-ops)
             ,@(when features `((:feature ,@features)))
             (:doc ,(concatenate 'string doc " Single"))
             (let ((sgl 1)) (fp-arith sgl ,expr)))))))

;; -(r) unless r is a NaN (fnmadd, fnmsub: 4.6.5.2)
(defmacro neg-result (r)
  (let ((v (gensym "R"))) `(let ((,v ,r)) (if (fnan-p :f64 ,v) ,v (fneg :f64 ,v)))))

(def-fp-arith fadd fadds 63 21 "frt:5 fra:5 frb:5 00000" (frt fra frb) "Floating Add"
  (fp-add-op sgl (reg fpr fra) (reg fpr frb) 0))
(def-fp-arith fsub fsubs 63 20 "frt:5 fra:5 frb:5 00000" (frt fra frb) "Floating Subtract"
  (fp-add-op sgl (reg fpr fra) (reg fpr frb) 1))
(def-fp-arith fmul fmuls 63 25 "frt:5 fra:5 00000 frc:5" (frt fra frc) "Floating Multiply"
  (fp-mul-op sgl (reg fpr fra) (mul-c sgl (reg fpr frc))))
(def-fp-arith fdiv fdivs 63 18 "frt:5 fra:5 frb:5 00000" (frt fra frb) "Floating Divide"
  (fp-div-op sgl (reg fpr fra) (reg fpr frb)))
(def-fp-arith fsqrt fsqrts 63 22 "frt:5 00000 frb:5 00000" (frt frb) "Floating Square Root"
  (fp-sqrt-op sgl (reg fpr frb))
  (:fsqrt))
(def-fp-arith fmadd fmadds 63 29 "frt:5 fra:5 frb:5 frc:5" (frt fra frc frb) "Floating Multiply-Add"
  (fp-fma-op sgl (reg fpr fra) (mul-c sgl (reg fpr frc)) (reg fpr frb) (reg fpr frb)))
(def-fp-arith fmsub fmsubs 63 28 "frt:5 fra:5 frb:5 frc:5" (frt fra frc frb) "Floating Multiply-Subtract"
  (fp-fma-op sgl (reg fpr fra) (mul-c sgl (reg fpr frc)) (fneg :f64 (reg fpr frb)) (reg fpr frb)))
(def-fp-arith fnmadd fnmadds 63 31 "frt:5 fra:5 frb:5 frc:5" (frt fra frc frb)
  "Floating Negative Multiply-Add"
  (neg-result (fp-fma-op sgl (reg fpr fra) (mul-c sgl (reg fpr frc)) (reg fpr frb) (reg fpr frb))))
(def-fp-arith fnmsub fnmsubs 63 30 "frt:5 fra:5 frb:5 frc:5" (frt fra frc frb)
  "Floating Negative Multiply-Subtract"
  (neg-result (fp-fma-op sgl (reg fpr fra) (mul-c sgl (reg fpr frc)) (fneg :f64 (reg fpr frb)) (reg fpr frb))))

;;; The estimates: Book I only bounds their error (5.2.1.1, p. 125), so they
;;; are the CPU model's (model.lisp). With :estimate-tables (the Cell) fres
;;; and frsqrte are table lookups (their values as a PS3 gives them; the
;;; tables as [RPCS3] lists them): fres from the 7 fraction bits below the
;;; leading one, frsqrte from 3 of them and the exponent's parity. Neither
;;; sets FR, FI, XX, OX or UX. Another model gives the correctly rounded
;;; value, which every bound allows.

;; fres: the single mantissas (23 bits) of 1/b, by its top fraction bits
(declaim (type (simple-array (unsigned-byte 32) (128)) *fres-mantissas*))
(defparameter *fres-mantissas*
  (make-array 128 :element-type '(unsigned-byte 32) :initial-contents
    '(#x7F0000 #x7D0800 #x7B1800 #x793000 #x775000 #x757000 #x73A000 #x71E000
      #x700000 #x6E4000 #x6CA000 #x6AE000 #x694000 #x678000 #x660000 #x646000
      #x62C000 #x614000 #x5FC000 #x5E4000 #x5CC000 #x5B4000 #x59C000 #x584000
      #x570000 #x558000 #x540000 #x52C000 #x518000 #x500000 #x4EC000 #x4D8000
      #x4C0000 #x4B0000 #x498000 #x488000 #x474000 #x460000 #x44C000 #x438000
      #x428000 #x418000 #x400000 #x3F0000 #x3E0000 #x3D0000 #x3BC000 #x3AC000
      #x398000 #x388000 #x378000 #x368000 #x358000 #x348000 #x338000 #x328000
      #x318000 #x308000 #x2F8000 #x2EC000 #x2E0000 #x2D0000 #x2C0000 #x2B0000
      #x2A0000 #x298000 #x288000 #x278000 #x26C000 #x260000 #x250000 #x244000
      #x238000 #x228000 #x220000 #x210000 #x200000 #x1F8000 #x1E8000 #x1E0000
      #x1D0000 #x1C8000 #x1B8000 #x1B0000 #x1A0000 #x198000 #x190000 #x180000
      #x178000 #x168000 #x160000 #x158000 #x148000 #x140000 #x138000 #x128000
      #x120000 #x118000 #x108000 #x100000 #x0F8000 #x0F0000 #x0E0000 #x0D8000
      #x0D0000 #x0C8000 #x0B8000 #x0B0000 #x0A8000 #x0A0000 #x098000 #x090000
      #x080000 #x078000 #x070000 #x068000 #x060000 #x058000 #x050000 #x048000
      #x040000 #x038000 #x030000 #x028000 #x020000 #x018000 #x010000 #x000000)))

;; frsqrte: the high mantissa bits (20) of 1/sqrt(b), by the exponent's
;; parity (odd unbiased exponent: the second half) and 3 fraction bits
(declaim (type (simple-array (unsigned-byte 32) (16)) *frsqrte-mantissas*))
(defparameter *frsqrte-mantissas*
  (make-array 16 :element-type '(unsigned-byte 32) :initial-contents
    '(#xF1000 #xD8000 #xC0000 #xA8000 #x98000 #x88000 #x80000 #x70000
      #x60000 #x4C000 #x3C000 #x30000 #x20000 #x18000 #x10000 #x08000)))

;; a finite nonzero b normalized: its unbiased exponent and 53-bit significand
(defmacro with-normal-double ((exp sig) b &body body)
  (let ((s (gensym "S")) (n (gensym "N")) (e (gensym "E")) (v (gensym "B")))
    `(let* ((,v ,b) (,e (bit-field ,v 52 11))
            (,s (if (= ,e 0) (bit-field ,v 0 52) (logior (bit-field ,v 0 52) (ash 1 52))))
            (,n (integer-length ,s))
            (,exp (+ (if (= ,e 0) -1074 (- ,e 1075)) ,n -1))
            (,sig (ash ,s (- 53 ,n))))
       ,@body)))

;; the estimate of 1/b for a finite nonzero b: (1 + m/2^23) * 2^(-e-1),
;; rounded to single (denormalized when tiny, to nearest); 0 from e = 128
;; on, an infinity from e = -129 down
(defun fres-estimate (b)
  (declare (type (unsigned-byte 64) b))
  (with-normal-double (e sig) b
    (let ((s (ash (fsign :f64 b) 63)))
      (cond ((>= e 128) s)
            ((<= e -129) (logior s +f64-inf+))
            (t (fcvt :f64 :f32 :rne
                     (fcvt :f32 :f64 :rne
                           (logior s (ash (- 1022 e) 52)
                                   (ash (aref *fres-mantissas* (bit-field sig 45 7)) 29)))))))))

(deffp fres ((59 6) "frt:5 00000 frb:5 00000" (24 5) "rc:1") (:asm "fres" frt frb)
  (:doc "Floating Reciprocal Estimate Single")
  (fp-arith 1 (let ((b (reg fpr frb)))
                (if (or (fnan-p :f64 b) (finf-p :f64 b) (fzero-p :f64 b))
                    (fp-div-op 1 #x3FF0000000000000 b)
                    (feature-case
                      (:estimate-tables (set-fpx 0 0) (fres-estimate b))
                      (:paired-singles (set-fpx 0 0) (g750-fres b))
                      (t (fp-div-op 1 #x3FF0000000000000 b)))))))

;; the estimate of 1/sqrt(b) for a finite b > 0: (1 + m/2^20) * 2^(-1-floor(e/2))
(defun frsqrte-estimate (b)
  (declare (type (unsigned-byte 64) b))
  (with-normal-double (e sig) b
    (logior (ash (- 1022 (ash e -1)) 52)
            (ash (aref *frsqrte-mantissas* (logior (ash (logand e 1) 3) (bit-field sig 49 3))) 32))))

(deffp frsqrte ((63 6) "frt:5 00000 frb:5 00000" (26 5) "rc:1") (:asm "frsqrte" frt frb)
  (:doc "Floating Reciprocal Square Root Estimate")
  (fp-arith 0 (let ((b (reg fpr frb)))
                (cond ((fnan-p :f64 b) (fp-nan 0 b b b))
                      ((fzero-p :f64 b) (fp-raise +zx+) (set-fpx 0 0)
                       (logior +f64-inf+ (ash (fsign :f64 b) 63)))
                      ((= (fsign :f64 b) 1) (fp-invalid +vxsqrt+))
                      ((finf-p :f64 b) (set-fpx 0 0) 0)
                      (t (feature-case
                           (:estimate-tables (set-fpx 0 0) (frsqrte-estimate b))
                           (:paired-singles (set-fpx 0 0) (g750-frsqrte b))
                           (t (fp-div-op 0 #x3FF0000000000000 (fp-sqrt-op 0 b)))))))))

;; frC if frA >= 0 (-0 included), else frB; a NaN frA selects frB (5.2.2, p. 126)
(deffp fsel ((63 6) "frt:5 fra:5 frb:5 frc:5" (23 5) "rc:1") (:asm "fsel" frt fra frc frb)
  (:doc "Floating Select")
  (set-reg fpr frt (if (= (fle :f64 0 (reg fpr fra)) 1) (reg fpr frc) (reg fpr frb)))
  (rc-cr1))

;;; moves: sign-bit operations, no FPSCR change (4.6.4, p. 110)

(defmacro def-fp-move (name xo doc expr)
  `(deffp ,name ((63 6) "frt:5 00000 frb:5" (,xo 10) "rc:1") (:asm ,(ppu-mnemonic name) frt frb)
     (:doc ,doc)
     (let ((b (reg fpr frb))) (set-reg fpr frt ,expr) (rc-cr1))))

(def-fp-move fmr 72 "Floating Move Register" b)
(def-fp-move fneg 40 "Floating Negate" (fneg :f64 b))
(def-fp-move fabs 264 "Floating Absolute Value" (fabs :f64 b))
(def-fp-move fnabs 136 "Floating Negative Absolute Value" (fneg :f64 (fabs :f64 b)))

;;; rounding and conversion (4.6.6, p. 115-118; the models of appendix A, p. 137-144)

(deffp frsp ((63 6) "frt:5 00000 frb:5" (12 10) "rc:1") (:asm "frsp" frt frb)
  (:doc "Floating Round to Single-Precision")
  (fp-arith 1 (let ((b (reg fpr frb)))
                (if (fnan-p :f64 b)
                    (fp-nan 1 b b b)
                    (let ((rm (fpscr-rm))) (fp-to-single rm b 0))))))

;; to a signed integer of width bits rounded in rm; FPRF unchanged. A NaN
;; gives the most negative integer, a value out of range the integer
;; nearest it (A.2, p. 141-143); both VXCVI, FR = FI = 0
(defmacro fp-to-int (width rm)
  (let ((lo (- (ash 1 (- width 1)))) (hi (- (ash 1 (- width 1)) 1)))
    `(let* ((b (reg fpr frb))
            (rm ,(if (keywordp rm) (position rm *rounding-modes*) rm))
            (fpx 0)
            (r (if (fnan-p :f64 b)
                   (progn (fp-flags (when (fsnan-p :f64 b) (fp-raise +vxsnan+))
                                    (setq fpx +fpx-cvi+))
                          ,lo)
                   (let ((v (fcvt-to-int :f64 rm b ,lo ,hi)))
                     (fp-flags
                       (let ((f (fflags fcvt-to-int :f64 rm b ,lo ,hi)))
                         (if (/= (logand f +fflag-invalid+) 0)
                             (setq fpx +fpx-cvi+)
                             (set-fpx f (b2i (/= v (fcvt-to-int :f64 :rtz b ,lo ,hi)))))))
                     v))))
       (declare (ignorable fpx))
       (fp-flags
         (if (/= (logand fpx +fpx-cvi+) 0)
             (progn (fp-raise +vxcvi+) (set-fpscr-bit +fr+ 0) (set-fpscr-bit +fi+ 0))
             (let ((fi (b2i (/= (logand fpx +fflag-inexact+) 0))))
               (set-fpscr-bit +fr+ (b2i (/= (logand fpx +fpx-fr+) 0)))
               (set-fpscr-bit +fi+ fi)
               (when (= fi 1) (fp-raise +xx+))))
         (fpscr-summary))
       ;; fctiw's high word, which Book I leaves undefined, is the model's:
       ;; with :fctiw-sext (the Cell) the sign extension of the word (seen
       ;; on a PS3), else undefined
       (set-reg fpr frt ,(if (= width 32)
                             '(feature-case
                                (:fctiw-sext (model-choice (wrap 64 r) "[PS3AUTO] ppu_float_conversion"))
                                (t (logior (ash (undefined 32) 32) (wrap 32 r))))
                             '(wrap 64 r)))
       (rc-cr1))))

(deffp fctiw ((63 6) "frt:5 00000 frb:5" (14 10) "rc:1") (:asm "fctiw" frt frb)
  (:doc "Floating Convert To Integer Word")
  (fp-to-int 32 (fpscr-rm)))
(deffp fctiwz ((63 6) "frt:5 00000 frb:5" (15 10) "rc:1") (:asm "fctiwz" frt frb)
  (:doc "Floating Convert To Integer Word with round toward Zero")
  (fp-to-int 32 :rtz))
(deffp fctid ((63 6) "frt:5 00000 frb:5" (814 10) "rc:1") (:asm "fctid" frt frb) (:feature :ppc64)
  (:doc "Floating Convert To Integer Doubleword")
  (fp-to-int 64 (fpscr-rm)))
(deffp fctidz ((63 6) "frt:5 00000 frb:5" (815 10) "rc:1") (:asm "fctidz" frt frb) (:feature :ppc64)
  (:doc "Floating Convert To Integer Doubleword with round toward Zero")
  (fp-to-int 64 :rtz))

(deffp fcfid ((63 6) "frt:5 00000 frb:5" (846 10) "rc:1") (:asm "fcfid" frt frb) (:feature :ppc64)
  (:doc "Floating Convert From Integer Doubleword")
  (fp-arith 0 (fp-round-op 0 int-to-f (sext 64 (reg fpr frb)))))

;;; compare (4.6.7, p. 119)

;; CR field bf and FPCC <- FL FG FE FU of a ? b (FPCC is of the FPRF: a
;; flag, fp-flags)
(defmacro fp-compare (a b)
  `(let* ((x ,a) (y ,b)
          (c (cond ((= (funord :f64 x y) 1) #b0001)
                   ((= (flt :f64 x y) 1) #b1000)
                   ((= (flt :f64 y x) 1) #b0100)
                   (t #b0010))))
     (fp-flags (set-reg fpscr (dpb c (byte 4 12) (reg fpscr))))
     (set-cr-field bf c)
     c))

(deffp fcmpu ((63 6) "bf:3 .. fra:5 frb:5" (0 10) ".") (:asm "fcmpu" bf fra frb)
  (:doc "Floating Compare Unordered")
  (let ((a (reg fpr fra)) (b (reg fpr frb)))
    (fp-compare a b)
    (fp-flags
      (when (or (fsnan-p :f64 a) (fsnan-p :f64 b)) (fp-raise +vxsnan+))
      (fpscr-summary))))

;; VXVC for any NaN; with a signalling one only when VE = 0
(deffp fcmpo ((63 6) "bf:3 .. fra:5 frb:5" (32 10) ".") (:asm "fcmpo" bf fra frb)
  (:doc "Floating Compare Ordered")
  (let ((a (reg fpr fra)) (b (reg fpr frb)))
    (fp-compare a b)
    (fp-flags
      (cond ((or (fsnan-p :f64 a) (fsnan-p :f64 b))
             (fp-raise +vxsnan+)
             (when (= (fpscr-bit +ve+) 0) (fp-raise +vxvc+)))
            ((any-nan a b) (fp-raise +vxvc+)))
      (fpscr-summary))))

;;; FPSCR moves (4.6.8, p. 120)

(deffp mffs ((63 6) "frt:5 ..... ....." (583 10) "rc:1") (:asm "mffs" frt)
  (:doc "Move From FPSCR")
  (set-reg fpr frt (logior (ash (undefined 32) 32) (reg fpscr)))
  (rc-cr1))

;; the 4-bit field n of the FPSCR <- v; FEX and VX follow the summaries
(defmacro set-fpscr-field (n v)
  `(set-reg fpscr (dpb ,v (byte 4 (* 4 (- 7 ,n))) (reg fpscr))))

(deffp mtfsf ((63 6) ". flm:8 . frb:5" (711 10) "rc:1") (:asm "mtfsf" flm frb)
  (:doc "Move To FPSCR Fields")
  (let ((v (wrap 32 (reg fpr frb))))
    (dotimes (i 8)
      (when (= (msb-bit 8 flm i) 1)
        (set-fpscr-field i (msb-field 32 v (* 4 i) 4))))
    (fpscr-summary)
    (rc-cr1)))

(deffp mtfsfi ((63 6) "bf:3 ....... u:4 ." (134 10) "rc:1") (:asm "mtfsfi" bf u)
  (:doc "Move To FPSCR Field Immediate")
  (set-fpscr-field bf u)
  (fpscr-summary)
  (rc-cr1))

(deffp mtfsb0 ((63 6) "bt:5 ..... ....." (70 10) "rc:1") (:asm "mtfsb0" bt)
  (:doc "Move To FPSCR Bit 0")
  (set-fpscr-bit bt 0)
  (fpscr-summary)
  (rc-cr1))

(deffp mtfsb1 ((63 6) "bt:5 ..... ....." (38 10) "rc:1") (:asm "mtfsb1" bt)
  (:doc "Move To FPSCR Bit 1")
  (if (= (msb-bit 32 +fpscr-exc-mask+ bt) 1) (fpscr-raise bt) (set-fpscr-bit bt 1))
  (fpscr-summary)
  (rc-cr1))

;; CR field bf <- FPSCR field bfa; the exception bits copied are cleared
(deffp mcrfs ((63 6) "bf:3 .. bfa:3 .. ....." (64 10) ".") (:asm "mcrfs" bf bfa)
  (:doc "Move to Condition Register from FPSCR")
  (set-cr-field bf (msb-field 32 (reg fpscr) (* 4 bfa) 4))
  (set-reg fpscr (logand (reg fpscr)
                         (wrap 32 (lognot (logand (ash #xF (* 4 (- 7 bfa)))
                                                  (logior +fpscr-exc-mask+ #x80000000))))))
  (fpscr-summary))
