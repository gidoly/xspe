;;;; fp.lisp - A64's floating-point rules around the core's IEEE primitives: FPCR's modes, NaNs, flush to zero, FPSR's flags.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pseudocode's FP functions ([SAILARM] v8_base.sail: FPUnpackBase,
;;;; FPRoundBase, FPProcessNaN, FPProcessNaNs, FPProcessNaNs3, FPAdd, FPMul,
;;;; FPMulAdd, FPMulX, FPSqrt, FPCompare, FPMax, FPMaxNum, FPRoundInt,
;;;; FPToFixed, FixedToFP, FPConvert, FPRecipEstimate, FPRSqrtEstimate,
;;;; FPRecipStepFused, FPRSqrtStepFused, FPRecpX, UnsignedRecipEstimate,
;;;; UnsignedRSqrtEstimate) as functions of an FPCR value C, rules around
;;;; docs/float.md's primitives, which do the IEEE arithmetic. They are the
;;;; Armv8.0 forms: no FEAT_AFP (FPCR.AH, FIZ, NEP), no FEAT_FP16 (FZ16),
;;;; which the Cortex-A57 does not have ([A57TRM]); nx.sail's IsMerging is
;;;; false and HaveAltFP false the same way. The rules are those of
;;;; src/isa/a32/armfp.lisp (AArch32's), with C an FPCR:
;;;;
;;;;  * the rounding mode is C's RMode (00 RN, 01 RP, 10 RM, 11 RZ), or the
;;;;    instruction's own (FCVTA*, FRINTA: ties away, the core's :rna);
;;;;  * FPUnpack: with C.FZ, a subnormal f32 or f64 operand is a zero of its
;;;;    sign, and IDC is set; f16 operands (the conversions) are never flushed;
;;;;  * FPProcessNaNs: the first signalling NaN in operand order made quiet
;;;;    (IOC), else the first quiet NaN; with C.DN the default NaN (positive,
;;;;    the quiet bit only: the core's FDEFAULT-NAN). FPMulAdd's order is the
;;;;    addend, then the factors, and a quiet NaN addend with infinity times
;;;;    zero gives the default NaN (IOC);
;;;;  * FPRoundBase: tininess is detected before rounding (`fflags` with
;;;;    :tiny :before); with C.FZ a result tiny before rounding is a zero of
;;;;    its sign and sets UFC alone;
;;;;  * the IEEE flags of a primitive are FPSR's cumulative ones as they are:
;;;;    IOC DZC OFC UFC IXC at bits 0-4 are `fflags`' invalid, divide by zero,
;;;;    overflow, underflow, inexact, IDC at 7. The A57 traps none (FPCR's
;;;;    enables RAZ/WI), so a flag is only set (FP-RAISE); an hle build sets
;;;;    none, as armfp.lisp (a build constant: docs/design.md, "HLE and LLE"),
;;;;    but FRINTX's Inexact (FP-RAISE-KEPT), the flag the instruction is for.
;;;;
;;;; Advanced SIMD runs under FPCR as the scalar FP does (A64 has no
;;;; "standard FPSCR value"). Each function takes the state (for the flags)
;;;; and C; DEFFP defines NAME-32 and NAME-64, FMT, W and SIGN in the body
;;;; bound to the format; (FP NAME FMT args...) calls the one of a constant
;;;; format. Each function is an expansion too (DEFFP-1): a macro of its
;;;; arguments after the state, the function's :EXPANSION. The interpreter
;;;; calls the function; a pair's front reads the call as its expansion
;;;; (src/isel/match.lisp, *CANON-EXPAND-CALLS*), so that it sees the core's
;;;; IEEE primitives, FPSR's flags as a write of that slot and FPCR's
;;;; fields as reads of it, which the pair plans at one value each (FPCR's
;;;; seeds: src/isel/a64x86.lisp, *A64-SEEDS*).

(in-package :isa.a64)

;; FPSR's cumulative flags: set those of mask X (the `fflags` mask, IDC 128)
(defmacro fp-raise (x)
  (if (build-has :hle) nil `(set-reg fpsr (logior (reg fpsr) ,x))))

;; the same in every build, an hle one too: a flag its instruction exists to
;; give (FRINTX's Inexact is all it adds to FRINTI), as QC is kept (simd.lisp)
(defmacro fp-raise-kept (x) `(set-reg fpsr (logior (reg fpsr) ,x)))

;; C's controls
(defmacro fz-p (c) `(= (bit-at ,c 24) 1))
(defmacro fz16-p (c) `(= (bit-at ,c 19) 1))
(defmacro fp-flush-p (fmt c) (if (eq fmt :f16) `(fz16-p ,c) `(fz-p ,c)))
(defmacro dn-p (c) `(= (bit-at ,c 25) 1))
(defmacro ahp-p (c) `(= (bit-at ,c 26) 1))
;; FPRoundingMode(C) as a primitive's code: RN 0 (:rne), RP 3 (:rup), RM 4 (:rdn), RZ 2 (:rtz);
;; tests of =, which isel folds where RMode is a seed's value (a CASE's EQL of a quoted key it does not)
(defmacro fp-rm (c)
  (let ((m (gensym "RMODE")))
    `(let ((,m (bit-field ,c 22 2))) (if (= ,m 0) 0 (if (= ,m 1) 3 (if (= ,m 2) 4 2))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fp-suffix-name (name w) (intern (format nil "~A-~D" (symbol-name name) w) :isa.a64)))

;; (deffp-1 fn form (params) types body...): FORM, a macro of (c params...)
;; that binds them around BODY, and FN, the function of (cpu c params...)
;; that runs it; FORM is FN's :EXPANSION (the header)
(defmacro deffp-1 (fn form (&rest params) types &body body)
  `(progn
     (defmacro ,form (&rest xs) (list* 'let (mapcar #'list '(c ,@params) xs) ',body))
     (defun ,fn (cpu c ,@params)
       (declare (type a64 cpu) (type (unsigned-byte 32) c) ,@types)
       (with-isa (a64) (,form c ,@params)))
     (setf (get ',fn :expansion) ',form)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fp-form-name (name w) (intern (format nil "~A-~D-FORM" (symbol-name name) w) :isa.a64))
  (defun fp-arg-name (a) (if (consp a) (first a) a)))

;; (deffp name (args) body...): NAME-16 (under :fp16), NAME-32 and NAME-64 of (cpu c args...),
;; each argument a value of the format's width, or (name type); FMT, W, SIGN,
;; EBITS (the exponent's width) and FBITS (the fraction's) in BODY are the format's;
;; each with its expansion NAME-W-FORM (DEFFP-1)
(defmacro deffp (name (&rest args) &body body)
  `(progn
     ,@(loop for (fmt w eb fb) in (append (when (a64-has :fp16) '((:f16 16 5 10)))
                                          '((:f32 32 8 23) (:f64 64 11 52)))
             collect `(deffp-1 ,(fp-suffix-name name w) ,(fp-form-name name w) ,(mapcar #'fp-arg-name args)
                        ,(mapcar (lambda (a) (if (consp a)
                                                 `(type ,(second a) ,(first a))
                                                 `(type (unsigned-byte ,w) ,a)))
                                 args)
                        ,@(sublis (list (cons 'fmt fmt) (cons 'w w) (cons 'sign (ash 1 (- w 1)))
                                        (cons 'ebits eb) (cons 'fbits-of fb))
                                  body)))))

;; (fp name fmt args...): NAME-16, NAME-32 or NAME-64
(defmacro fp (name fmt &rest args)
  `(,(fp-suffix-name name (ecase fmt (:f16 16) (:f32 32) (:f64 64))) cpu ,@args))

;;; ---- the pieces ----------------------------------------------------------------------

;; FPUnpack's flush: a subnormal X under C.FZ (or C.FZ16 for f16, without IDC) reads as a zero of its sign
(defmacro fp-in (fmt c x)
  (let ((v (gensym "X")))
    `(let ((,v ,x))
       (if (and (fp-flush-p ,fmt ,c) (fsubnormal-p ,fmt ,v))
           ,(if (eq fmt :f16) `(fdaz :f16 ,v) `(progn (fp-raise 128) (fdaz ,fmt ,v)))
           ,v))))

;; FPProcessNaN of X (a NaN): quiet, IOC for a signalling one; DN: the default NaN
(defmacro fp-nan1 (fmt c x)
  (let ((v (gensym "X")))
    `(let ((,v ,x))
       (when (fsnan-p ,fmt ,v) (fp-raise 1))
       (if (dn-p ,c) (fdefault-nan ,fmt) (fquiet ,fmt ,v)))))

;; FPProcessNaNs of A and B (one of them a NaN): the first signalling NaN,
;; else the first quiet one
(defmacro fp-nan2 (fmt c a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (fp-nan1 ,fmt ,c (cond ((fsnan-p ,fmt ,x) ,x) ((fsnan-p ,fmt ,y) ,y) ((fnan-p ,fmt ,x) ,x) (t ,y))))))

;; FPProcessNaNs3 of A, B, C3 (one a NaN), in that order
(defmacro fp-nan3 (fmt c a b c3)
  (let ((x (gensym "A")) (y (gensym "B")) (z (gensym "C")))
    `(let ((,x ,a) (,y ,b) (,z ,c3))
       (fp-nan1 ,fmt ,c (cond ((fsnan-p ,fmt ,x) ,x) ((fsnan-p ,fmt ,y) ,y) ((fsnan-p ,fmt ,z) ,z)
                              ((fnan-p ,fmt ,x) ,x) ((fnan-p ,fmt ,y) ,y) (t ,z))))))

;; FPRoundBase's end: R, the rounded result, and FL, the primitive's flags
;; (tiny before rounding); C.FZ flushes a result tiny before rounding (or
;; an exact subnormal) to a zero of its sign, UFC alone
(defmacro fp-out (fmt c r fl)
  (let* ((v (gensym "R"))
         (f (gensym "FL"))
         (eb-fb (float-format fmt))
         (sign-mask (ash 1 (reduce #'+ eb-fb)))
         (mag-mask (1- sign-mask))
         (min-norm (ash 1 (second eb-fb))))
    (if (build-has :hle)
        `(let ((,v ,r))
           (if (and (fp-flush-p ,fmt ,c)
                    (or (fsubnormal-p ,fmt ,v)
                        (and (= (logand ,v ,mag-mask) ,min-norm)
                             (/= (logand ,fl 8) 0))))
               (logand ,v ,sign-mask)
               ,v))
        `(let ((,v ,r) (,f ,fl))
           (if (and (fp-flush-p ,fmt ,c) (or (fsubnormal-p ,fmt ,v) (/= (logand ,f 8) 0)))
               (progn (fp-raise 8) (logand ,v ,sign-mask))
               (progn (fp-raise ,f) ,v))))))

;; a binary operation OP (fadd fsub fmul fdiv) of A and B under C, in C's mode
(defmacro fp-op2 (op fmt c a b)
  (let ((x (gensym "A")) (y (gensym "B")) (rm (gensym "RM")))
    `(let ((,x (fp-in ,fmt ,c ,a)) (,y (fp-in ,fmt ,c ,b)))
       (if (or (fnan-p ,fmt ,x) (fnan-p ,fmt ,y))
           (fp-nan2 ,fmt ,c ,x ,y)
           (let ((,rm (fp-rm ,c)))
             (fp-out ,fmt ,c (,op ,fmt ,rm ,x ,y) (fflags ,op ,fmt ,rm ,x ,y :tiny :before)))))))

;; the zero product of two operands, one infinite and the other zero
(defmacro inf-times-zero-p (fmt x y)
  `(or (and (finf-p ,fmt ,x) (fzero-p ,fmt ,y)) (and (fzero-p ,fmt ,x) (finf-p ,fmt ,y))))

;;; ---- the arithmetic ------------------------------------------------------------------

(deffp fp-add (a b) (fp-op2 fadd fmt c a b))
(deffp fp-sub (a b) (fp-op2 fsub fmt c a b))
(deffp fp-mul (a b) (fp-op2 fmul fmt c a b))
(deffp fp-div (a b) (fp-op2 fdiv fmt c a b))

;; FPSqrt: a negative operand gives the default NaN (IOC), the primitive's case
(deffp fp-sqrt (a)
  (let ((x (fp-in fmt c a)))
    (if (fnan-p fmt x)
        (fp-nan1 fmt c x)
        (let ((rm (fp-rm c))) (fp-out fmt c (fsqrt fmt rm x) (fflags fsqrt fmt rm x :tiny :before))))))

;; FPMulAdd: ADDEND + A * B, one rounding
(deffp fp-muladd (addend a b)
  (let ((z (fp-in fmt c addend)) (x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (if (or (fnan-p fmt z) (fnan-p fmt x) (fnan-p fmt y))
        (if (and (fnan-p fmt z) (not (fsnan-p fmt z)) (inf-times-zero-p fmt x y))
            (progn (fp-raise 1) (fdefault-nan fmt))
            (fp-nan3 fmt c z x y))
        (let ((rm (fp-rm c)))
          (fp-out fmt c (ffma fmt rm x y z) (fflags ffma fmt rm x y z :tiny :before))))))

;; FPMulX: FPMul, but infinity times zero is 2 with the sign of the product
(deffp fp-mulx (a b)
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (cond ((or (fnan-p fmt x) (fnan-p fmt y)) (fp-nan2 fmt c x y))
          ((inf-times-zero-p fmt x y) (logior (logand (logxor x y) sign) (ash 1 (+ fbits-of ebits -1))))
          (t (let ((rm (fp-rm c)))
               (fp-out fmt c (fmul fmt rm x y) (fflags fmul fmt rm x y :tiny :before)))))))

;; FPCompare: NZCV, 0011 unordered (IOC for a signalling NaN, or any NaN
;; where SIGNAL: FCMPE), 0110 equal, 1000 less, 0010 greater
(deffp fp-compare (a b (signal bit))
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (cond ((or (fnan-p fmt x) (fnan-p fmt y))
           (when (or (= signal 1) (fsnan-p fmt x) (fsnan-p fmt y)) (fp-raise 1))
           #b0011)
          ((= (feq fmt x y) 1) #b0110)
          ((= (flt fmt x y) 1) #b1000)
          (t #b0010))))

;; FPCompareEQ (quiet), FPCompareGE and FPCompareGT (signalling: nx.sail's,
;; FPCompare with signal_nans), 1 or 0. KIND 0 EQ, 1 GE, 2 GT
(deffp fp-cmp (a b (kind (unsigned-byte 2)))
  (let ((nzcv (fp fp-compare fmt c a b (if (= kind 0) 0 1))))
    (case kind
      (0 (if (= nzcv #b0110) 1 0))
      (1 (if (or (= nzcv #b0110) (= nzcv #b0010)) 1 0))
      (t (if (= nzcv #b0010) 1 0)))))

;; FPRoundInt: A to an integral value in RM (a core code); the inexact flag
;; only where EXACT (FRINTX), in an hle build too. A number's rounding
;; raises nothing else, and it is inexact where the result is not the
;; operand (as bits: a zero keeps its sign)
(deffp fp-round-int (a (rm (unsigned-byte 3)) (exact bit))
  (let ((x (fp-in fmt c a)))
    (if (fnan-p fmt x)
        (fp-nan1 fmt c x)
        (let ((r (fround-int fmt rm x)))
          (when (and (= exact 1) (/= r x)) (fp-raise-kept 16))
          r))))

;; FPMax, FPMin (MAX 1 or 0): the larger or smaller; of two zeros +0 for
;; the maximum, -0 for the minimum. Exact: no flags but IDC and the NaNs'
(deffp fp-maxmin (a b (max bit))
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (if (or (fnan-p fmt x) (fnan-p fmt y))
        (fp-nan2 fmt c x y)
        (if (= max 1) (fmax fmt x y) (fmin fmt x y)))))

;; FPMaxNum, FPMinNum: a quiet NaN against a number is that number; else FPMax, FPMin
(deffp fp-maxminnum (a b (max bit))
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (cond ((and (fnan-p fmt x) (not (fsnan-p fmt x)) (not (fnan-p fmt y))) y)
          ((and (fnan-p fmt y) (not (fsnan-p fmt y)) (not (fnan-p fmt x))) x)
          ((or (fnan-p fmt x) (fnan-p fmt y)) (fp-nan2 fmt c x y))
          ((= max 1) (fmax fmt x y))
          (t (fmin fmt x y)))))

;; FPRecpX: the reciprocal exponent: the exponent inverted (a zero
;; exponent the largest finite one), the fraction 0; a NaN processed
(deffp fp-recpx (a)
  (let ((x (fp-in fmt c a)))
    (if (fnan-p fmt x)
        (fp-nan1 fmt c x)
        (let ((e (bit-field x fbits-of ebits)))
          (logior (logand x sign)
                  (ash (if (= e 0) (- (ash 1 ebits) 2) (logxor e (ones ebits))) fbits-of))))))

;;; ---- the conversions -----------------------------------------------------------------

;; 2^K as a value of the format (|K| < the bias)
(defmacro fp-pow2 (fmt k)
  (ecase fmt
    (:f16 `(ash (+ 15 ,k) 10))
    (:f32 `(ash (+ 127 ,k) 23))
    (:f64 `(ash (+ 1023 ,k) 52))))

;; FPRoundIntN (FEAT_FRINTTS): A to an integral value in RM (a core code),
;; clamped to the signed INTSIZE-bit range [-2^(intsize-1), 2^(intsize-1)-1].
;; Out-of-range values and infinities return -2^(intsize-1) with IOC; NaNs
;; propagate via fp-nan1; in-range inexact results raise IXC.
(defmacro fp-round-int-n-impl (fmt c a rm intsize)
  (let ((sign (ecase fmt (:f32 #x80000000) (:f64 #x8000000000000000))))
    `(let ((x (fp-in ,fmt ,c ,a)))
       (if (fnan-p ,fmt x)
           (fp-nan1 ,fmt ,c x)
           (let* ((hi (if (= ,intsize 32) (fp-pow2 ,fmt 31) (fp-pow2 ,fmt 63)))
                  (lo (logior ,sign hi)))
             (if (finf-p ,fmt x)
                 (progn (fp-raise 1) lo)
                 (let ((r (fround-int ,fmt ,rm x)))
                   (if (or (= (flt ,fmt r lo) 1) (= (fle ,fmt hi r) 1))
                       (progn (fp-raise 1) lo)
                       (progn (when (/= r x) (fp-raise-kept 16))
                              r)))))))))
(defun fp-round-int-n-s (cpu c a rm intsize)
  (declare (type a64 cpu) (type (unsigned-byte 32) c a)
           (type (unsigned-byte 3) rm) (type (unsigned-byte 7) intsize))
  (with-isa (a64) (fp-round-int-n-impl :f32 c a rm intsize)))
(defun fp-round-int-n-d (cpu c a rm intsize)
  (declare (type a64 cpu) (type (unsigned-byte 32) c) (type (unsigned-byte 64) a)
           (type (unsigned-byte 3) rm) (type (unsigned-byte 7) intsize))
  (with-isa (a64) (fp-round-int-n-impl :f64 c a rm intsize)))

;; FPConvertBF (FEAT_BF16): binary32 A -> bfloat16 (round to nearest even,
;; subnormals flushed to signed zero, NaNs quietened without raising flags).
(defun fp-s2bf (cpu c a)
  (declare (type a64 cpu) (type (unsigned-byte 32) c a) (ignore cpu))
  (let ((e (bit-field a 23 8)) (frac (bit-field a 0 23)) (sgn (ash (bit-at a 31) 15)))
    (cond ((and (= e 255) (/= frac 0))
           (if (dn-p c) #x7FC0 (logior (ash a -16) #x0040)))
          ((= e 0) sgn)
          ((= e 255) (ash a -16))
          (t (wrap 16 (ash (+ a #x7FFF (bit-at a 16)) -16))))))

;; FPToFixedJS (FEAT_JSCVT): binary64 A -> signed 32-bit integer modulo 2^32,
;; setting NZCV to 0 Z 0 0 where Z = 1 iff A is a finite non-negative-zero
;; exact integer in [-2^31, 2^31 - 1]. Raises IOC on NaN/Inf/out-of-range,
;; IXC when in-range with a non-zero fractional part.
(defun fp-fjcvtzs (cpu c a)
  (declare (type a64 cpu) (type (unsigned-byte 32) c) (type (unsigned-byte 64) a))
  (with-isa (a64)
    (let* ((x (fp-in :f64 c a))
           (sgn (fsign :f64 x))
           (e (bit-field x 52 11))
           (frac (bit-field x 0 52)))
      (cond ((or (fnan-p :f64 x) (finf-p :f64 x))
             (fp-raise 1)
             (set-reg nzcv 0)
             0)
            ((fzero-p :f64 x)
             (set-reg nzcv (if (= sgn 0) 4 0))
             0)
            (t
             (let* ((exp (if (= e 0) -1022 (- e 1023)))
                    (sig (if (= e 0) frac (logior (ash 1 52) frac)))
                    (fits (or (< exp 31) (and (= exp 31) (= sgn 1) (= (ash sig -21) #x80000000))))
                    (res 0)
                    (inexact 0))
               (declare (type (signed-byte 32) exp) (type (unsigned-byte 64) sig)
                        (type (unsigned-byte 32) res) (type bit inexact))
               (cond ((< exp 0)
                      (setq res 0 inexact 1))
                     ((< exp 52)
                      (let* ((sh (- 52 exp))
                             (mag (wrap 32 (ash sig (- sh))))
                             (rem (logand sig (- (ash 1 sh) 1))))
                        (setq res (if (= sgn 1) (wrap 32 (- mag)) mag)
                              inexact (if (/= rem 0) 1 0))))
                     ((< exp 84)
                      (let ((mag (wrap 32 (ash sig (- exp 52)))))
                        (setq res (if (= sgn 1) (wrap 32 (- mag)) mag)
                              inexact 0)))
                     (t
                      (setq res 0 inexact 0)))
               (cond ((not fits)
                      (fp-raise 1)
                      (set-reg nzcv 0))
                     ((= inexact 1)
                      (fp-raise 16)
                      (set-reg nzcv 0))
                     (t
                      (set-reg nzcv 4)))
               res))))))

;; FPToFixed: A times 2^FBITS rounded in RM (a core code) to an integer of
;; WIDTH (32 or 64) bits, signed unless UNSIGNED, saturated (IOC, no IXC);
;; a NaN gives 0 (IOC); IXC where inexact. For f16 (bias 15 < FBITS <= 64),
;; widen losslessly to f64 before scaling by 2^FBITS. The result is the
;; integer's WIDTH-bit pattern
(defmacro fp-to-fixed-impl (fmt c a fbits unsigned rm width)
  (let ((cfmt (if (eq fmt :f16) :f64 fmt)))
    `(let* ((x (fp-in ,fmt ,c ,a))
            (d ,(if (eq fmt :f16)
                    '(if (fnan-p :f16 x) (fp-convert-nan :f64 :f16 x) (fcvt :f64 :f16 :rne x))
                    'x))
            (v (if (= ,fbits 0) d (fmul ,cfmt :rne d (fp-pow2 ,cfmt ,fbits)))))
       (macrolet ((cvt (lo hi wd)
                    `(progn (fp-raise (fflags fcvt-to-int ,',cfmt ,',rm v ,lo ,hi))
                            (wrap ,wd (fcvt-to-int ,',cfmt ,',rm v ,lo ,hi)))))
         (case ,width
           (16 (if (= ,unsigned 1) (cvt 0 #xFFFF 16) (cvt -32768 32767 16)))
           (32 (if (= ,unsigned 1) (cvt 0 #xFFFFFFFF 32) (cvt -2147483648 2147483647 32)))
           (t (if (= ,unsigned 1)
                  (cvt 0 #xFFFFFFFFFFFFFFFF 64)
                  (cvt -9223372036854775808 9223372036854775807 64))))))))

(deffp fp-to-fixed (a (fbits (unsigned-byte 7)) (unsigned bit) (rm (unsigned-byte 3)) (width (unsigned-byte 7)))
  (fp-to-fixed-impl fmt c a fbits unsigned rm width))

;; FixedToFP: the integer I divided by 2^FBITS, rounded once in RM: I
;; rounds, then the scale by 2^-FBITS is exact for f32/f64 (no result of a
;; 64-bit integer is near the subnormals); for f16, round I to odd in f64,
;; scale by 2^-FBITS losslessly, then convert to f16 via fp-out so FZ16/OFC
;; apply once with no double rounding. I signed (FP-FROM-SFIXED) or unsigned
(defmacro fp-from-fixed-impl (fmt c i fbits rm)
  (if (eq fmt :f16)
      `(let* ((fl (fflags int-to-f :f64 :rtz ,i))
              (r (int-to-f :f64 :rtz ,i))
              (odd (if (/= (logand fl 16) 0) (logior r 1) r))
              (s (if (= ,fbits 0) odd (fmul :f64 :rne odd (fp-pow2 :f64 (- ,fbits))))))
         (fp-out :f16 ,c (fcvt :f16 :f64 ,rm s) (fflags fcvt :f16 :f64 ,rm s :tiny :before)))
      `(let ((v (int-to-f ,fmt ,rm ,i)))
         (fp-raise (fflags int-to-f ,fmt ,rm ,i))
         (if (= ,fbits 0) v (fmul ,fmt :rne v (fp-pow2 ,fmt (- ,fbits)))))))

(deffp fp-from-sfixed ((i (signed-byte 64)) (fbits (unsigned-byte 7)) (rm (unsigned-byte 3)))
  (fp-from-fixed-impl fmt c i fbits rm))
(deffp fp-from-ufixed ((i (unsigned-byte 64)) (fbits (unsigned-byte 7)) (rm (unsigned-byte 3)))
  (fp-from-fixed-impl fmt c i fbits rm))

;; FPConvertNaN: the NaN X of FROM's format in TO's: its sign, the quiet bit,
;; the fraction's high bits
(defmacro fp-convert-nan (to from x)
  (let ((fb (ecase from (:f16 10) (:f32 23) (:f64 52))) (tb (ecase to (:f16 10) (:f32 23) (:f64 52)))
        (fw (ecase from (:f16 16) (:f32 32) (:f64 64))) (tw (ecase to (:f16 16) (:f32 32) (:f64 64)))
        (v (gensym "X")))
    `(let ((,v ,x))
       (logior (ash (bit-at ,v ,(- fw 1)) ,(- tw 1))
               ,(- (ash 1 (- tw 1)) (ash 1 (- tb 1)))   ; the exponent's ones and the quiet bit
               ,(if (> fb tb)
                    `(ash (logand ,v ,(- (ash 1 fb) 1)) ,(- tb fb))
                    `(ash (logand ,v ,(- (ash 1 fb) 1)) ,(- tb fb)))))))

;; FPConvert between f32 and f64 in RM (a core code): the input flushed
;; and the output rounded under C. ODD 1: round to odd (FCVTXN): the
;; result toward zero, its last bit set where inexact ([SAILARM]
;; FPRoundBase's FPRounding_ODD)
(deffp-1 fp-s2d fp-s2d-form (a) ((type (unsigned-byte 32) a))
  (let ((x (fp-in :f32 c a)))
    (if (fnan-p :f32 x)
        (progn (when (fsnan-p :f32 x) (fp-raise 1))
               (if (dn-p c) (fdefault-nan :f64) (fp-convert-nan :f64 :f32 x)))
        (fcvt :f64 :f32 :rne x))))
(deffp-1 fp-d2s fp-d2s-form (a rm odd) ((type (unsigned-byte 64) a) (type (unsigned-byte 3) rm) (type bit odd))
  (let ((x (fp-in :f64 c a)))
    (cond ((fnan-p :f64 x)
           (when (fsnan-p :f64 x) (fp-raise 1))
           (if (dn-p c) (fdefault-nan :f32) (fp-convert-nan :f32 :f64 x)))
          ((= odd 1)
           (let ((fl (fflags fcvt :f32 :f64 :rtz x :tiny :before)) (r (fcvt :f32 :f64 :rtz x)))
             (fp-out :f32 c (if (and (/= (logand fl 16) 0) (not (finf-p :f32 r))) (logior r 1) r) fl)))
          (t (fp-out :f32 c (fcvt :f32 :f64 rm x) (fflags fcvt :f32 :f64 rm x :tiny :before))))))

;; FPConvert from f16: never flushed; with C.AHP (the alternative half
;; precision) the exponent 31 is a number's, 2^16 to 131008, and there is no
;; NaN or infinity
(defmacro fp-h2x (to c a)
  (let ((v (gensym "H")) (tb (ecase to (:f32 23) (:f64 52))) (bias (ecase to (:f32 127) (:f64 1023)))
        (tw (ecase to (:f32 32) (:f64 64))))
    `(let ((,v ,a))
       (cond ((and (ahp-p ,c) (= (bit-field ,v 10 5) 31))
              (logior (ash (bit-at ,v 15) ,(- tw 1)) (ash ,(+ bias 16) ,tb) (ash (logand ,v #x3FF) ,(- tb 10))))
             ((fnan-p :f16 ,v)
              (when (fsnan-p :f16 ,v) (fp-raise 1))
              (if (dn-p ,c) (fdefault-nan ,to) (fp-convert-nan ,to :f16 ,v)))
             (t (fcvt ,to :f16 :rne ,v))))))
(deffp-1 fp-h2s fp-h2s-form (a) ((type (unsigned-byte 16) a)) (fp-h2x :f32 c a))
(deffp-1 fp-h2d fp-h2d-form (a) ((type (unsigned-byte 16) a)) (fp-h2x :f64 c a))

;; FPConvert to f16 in RM: the input flushed under C.FZ, the result not.
;; With C.AHP a NaN gives a zero of its sign and an infinity or an
;; overflow the largest value of its sign, each IOC alone; a value from
;; 2^15 up is rounded at half its size, whose exponent is a normal one, and
;; given its exponent back
(defmacro fp-x2h (from c a rm)
  (let ((v (gensym "X")) (h (gensym "H")))
    `(let ((,v (fp-in ,from ,c ,a)))
       (cond ((fnan-p ,from ,v)
              (cond ((ahp-p ,c) (fp-raise 1) (ash (fsign ,from ,v) 15))
                    (t (when (fsnan-p ,from ,v) (fp-raise 1))
                       (if (dn-p ,c) (fdefault-nan :f16) (fp-convert-nan :f16 ,from ,v)))))
             ((and (ahp-p ,c) (finf-p ,from ,v)) (fp-raise 1) (logior (ash (fsign ,from ,v) 15) #x7FFF))
             ((and (ahp-p ,c) (>= (fabs ,from ,v) (fp-pow2 ,from 15)))
              (let* ((half (fmul ,from :rne ,v (fp-pow2 ,from -1)))
                     (,h (fcvt :f16 ,from ,rm half)))
                (if (>= (bit-field ,h 10 5) 31)
                    (progn (fp-raise 1) (logior (ash (fsign ,from ,v) 15) #x7FFF))
                    (progn (fp-raise (fflags fcvt :f16 ,from ,rm half :tiny :before)) (+ ,h #x400)))))
             (t (fp-raise (fflags fcvt :f16 ,from ,rm ,v :tiny :before))
                (fcvt :f16 ,from ,rm ,v))))))
(deffp-1 fp-s2h fp-s2h-form (a rm) ((type (unsigned-byte 32) a) (type (unsigned-byte 3) rm)) (fp-x2h :f32 c a rm))
(deffp-1 fp-d2h fp-d2h-form (a rm) ((type (unsigned-byte 64) a) (type (unsigned-byte 3) rm)) (fp-x2h :f64 c a rm))

;;; ---- the estimates and their Newton-Raphson steps -----------------------------------

;; RecipEstimate and RecipSqrtEstimate ([SAILARM] v8_base.sail): an 8-bit
;; estimate (with its leading 1, 9 bits) from a 9-bit fixed-point input, as
;; tables made at transpile time (index a - 256, a - 128)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun recip-estimate (a)
    (let* ((a2 (+ (* a 2) 1)) (b (floor (ash 1 19) a2))) (floor (+ b 1) 2)))
  (defun rsqrt-estimate (a)
    (let ((a2 (if (< a 256) (+ (* a 2) 1) (* (+ (ash (ash a -1) 1) 1) 2))) (b 512))
      (loop while (< (* a2 (+ b 1) (+ b 1)) (ash 1 28)) do (setq b (+ b 1)))
      (floor (+ b 1) 2))))
(declaim (type (simple-array (unsigned-byte 16) (256)) *recip-table*)
         (type (simple-array (unsigned-byte 16) (384)) *rsqrt-table*))
(defvar *recip-table*
  (let ((v (make-array 256 :element-type '(unsigned-byte 16))))
    (dotimes (i 256 v) (setf (aref v i) (recip-estimate (+ i 256))))))
(defvar *rsqrt-table*
  (let ((v (make-array 384 :element-type '(unsigned-byte 16))))
    (dotimes (i 384 v) (setf (aref v i) (rsqrt-estimate (+ i 128))))))

;; FPRecipEstimate of A under C: 8 bits of 1/A. The biased exponent of
;; the result is 2 * bias - 1 - E: 253 - E (f32), 2045 - E (f64)
(deffp fp-recip-est (a)
  (let* ((x (fp-in fmt c a)) (sgn (logand x sign)) (e (bit-field x fbits-of ebits))
         (frac (bit-field x 0 fbits-of)))
    (cond ((fnan-p fmt x) (fp-nan1 fmt c x))
          ((finf-p fmt x) sgn)
          ((fzero-p fmt x) (fp-raise 2) (logior sgn (finfinity fmt 0)))
          ;; below 2^-(bias + 1) (a subnormal not flushed): 1/A overflows
          ((and (= e 0) (= (bit-field frac (- fbits-of 2) 2) 0))
           (fp-raise 20)
           (let ((rm (fp-rm c)))
             (if (or (= rm 0) (and (= rm 3) (= sgn 0)) (and (= rm 4) (/= sgn 0)))
                 (logior sgn (finfinity fmt 0))
                 (logior sgn (- (finfinity fmt 0) 1)))))
          ;; 2^(bias - 1) and up under FZ / FZ16: the result would be subnormal
          ((and (fp-flush-p fmt c) (>= e (- (ash 1 ebits) 3))) (fp-raise 8) sgn)
          (t
           (let* ((ex1 (if (/= e 0) (+ e 1) (if (= (bit-at frac (- fbits-of 1)) 0) 0 1)))
                  ;; the fraction, normalized where A is subnormal
                  (f (if (/= e 0) frac
                         (if (= (bit-at frac (- fbits-of 1)) 0) (wrap fbits-of (ash frac 2)) (wrap fbits-of (ash frac 1)))))
                  (est (aref *recip-table* (bit-field f (- fbits-of 8) 8)))
                  (rexp2 (wrap w (- (ash 1 ebits) ex1)))
                  (rf (ash (logand est #xFF) (- fbits-of 8))))
             (cond ((= rexp2 2) (logior sgn (ash (logior (ash 1 fbits-of) rf) -1)))
                   ((= rexp2 1) (logior sgn (ash (logior (ash 1 fbits-of) rf) -2)))
                   (t (logior sgn (ash (wrap w (- rexp2 2)) fbits-of) rf))))))))

;; FPRSqrtEstimate of A under C: 8 bits of 1/sqrt(A). The result's biased
;; exponent is (3 * bias - 1 - E) / 2: (380 - E) / 2, (3068 - E) / 2
(deffp fp-rsqrt-est (a)
  (let* ((x (fp-in fmt c a)) (e (bit-field x fbits-of ebits)) (frac (bit-field x 0 fbits-of)))
    (cond ((fnan-p fmt x) (fp-nan1 fmt c x))
          ((fzero-p fmt x) (fp-raise 2) (logior (logand x sign) (finfinity fmt 0)))
          ((= (fsign fmt x) 1) (fp-raise 1) (fdefault-nan fmt))
          ((finf-p fmt x) 0)
          (t
           (let* ((sh (if (= e 0) (- (clz w frac) ebits) 0))
                  ;; a subnormal (not flushed) normalized: its exponent goes below 0
                  (ex (if (= e 0) (- 1 sh) e))
                  (f (if (= e 0) (wrap fbits-of (ash frac (logand sh (- w 1)))) frac))
                  (scaled (if (= (logand ex 1) 0)
                              (logior 256 (bit-field f (- fbits-of 8) 8))
                              (logior 128 (bit-field f (- fbits-of 7) 7))))
                  (est (aref *rsqrt-table* (logand (- scaled 128) 511)))
                  (rexp (ash (- (- (* 3 (- (ash 1 (- ebits 1)) 1)) 1) ex) -1)))
             (logior (ash rexp fbits-of) (ash (logand est #xFF) (- fbits-of 8))))))))

;; FPRecipStepFused: 2 - A*B with one rounding in C's mode, A negated
;; first (so a NaN A's sign flips); infinity times zero gives 2
(deffp fp-recip-step (a b)
  (let ((x (fp-in fmt c (fneg fmt a))) (y (fp-in fmt c b)) (two (fp-pow2 fmt 1)))
    (cond ((or (fnan-p fmt x) (fnan-p fmt y)) (fp-nan2 fmt c x y))
          ((inf-times-zero-p fmt x y) two)
          (t (let ((rm (fp-rm c)))
               (fp-out fmt c (ffma fmt rm x y two) (fflags ffma fmt rm x y two :tiny :before)))))))

;; FPRSqrtStepFused: (3 - A*B) / 2 with one rounding, A negated first;
;; infinity times zero gives 1.5. (3 + x*y) / 2 is 1.5 + x*(y/2): one FFMA,
;; y/2 exact unless y is at the least normal exponent or below; else x/2;
;; else both are below 2^(emin + 1): the product is a zero (exact: 1.5) or
;; far below half an ulp of 1.5, which rounds as 1.5 plus the least
;; subnormal of the product's sign does
(deffp fp-rsqrt-step (a b)
  (let ((x (fp-in fmt c (fneg fmt a))) (y (fp-in fmt c b)) (one5 (logior (fp-pow2 fmt 0) (ash 1 (- fbits-of 1))))
        (rm (fp-rm c)))
    (cond ((or (fnan-p fmt x) (fnan-p fmt y)) (fp-nan2 fmt c x y))
          ((inf-times-zero-p fmt x y) one5)
          ((or (finf-p fmt x) (finf-p fmt y)) (logior (logand (logxor x y) sign) (finfinity fmt 0)))
          ((or (fzero-p fmt x) (fzero-p fmt y)) one5)
          ((> (bit-field y fbits-of ebits) 1)
           (let ((h (- y (ash 1 fbits-of))))
             (fp-out fmt c (ffma fmt rm x h one5) (fflags ffma fmt rm x h one5 :tiny :before))))
          ((> (bit-field x fbits-of ebits) 1)
           (let ((h (- x (ash 1 fbits-of))))
             (fp-out fmt c (ffma fmt rm h y one5) (fflags ffma fmt rm h y one5 :tiny :before))))
          (t (let ((tiny (logior (logand (logxor x y) sign) 1)))
               (fp-out fmt c (fadd fmt rm one5 tiny) (fflags fadd fmt rm one5 tiny :tiny :before)))))))

;; UnsignedRecipEstimate, UnsignedRSqrtEstimate (URECPE, URSQRTE) of a
;; 32-bit A: all ones below 2^31 (2^30 for the root); else the table's
;; 9-bit estimate at bits 31-23
(defmacro urecpe (a)
  (let ((v (gensym "A")))
    `(let ((,v ,a))
       (if (= (bit-at ,v 31) 0) #xFFFFFFFF (ash (aref *recip-table* (bit-field ,v 23 8)) 23)))))
(defmacro ursqrte (a)
  (let ((v (gensym "A")))
    `(let ((,v ,a))
       (if (= (bit-field ,v 30 2) 0)
           #xFFFFFFFF
           (ash (aref *rsqrt-table* (logand (- (bit-field ,v 23 9) 128) 511)) 23)))))
