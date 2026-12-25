;;;; armfp.lisp - Arm's floating-point rules around the core's IEEE primitives: NaNs, flush to zero, FPSCR's flags.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pseudocode's FP functions (Arm ARM J1.2, the Sail's v8_base:
;;;; FPAdd, FPMul, FPMulAdd, FPCompare, FPToFixed, FixedToFP, FPConvert,
;;;; FPRoundInt, FPMax, FPMaxNum, FPRecipEstimate, FPRSqrtEstimate,
;;;; FPRecipStepFused ...) as functions of an FPSCR value C, written as rules
;;;; around docs/float.md's primitives, which do the IEEE arithmetic:
;;;;
;;;;  * the rounding mode is C's RMode (00 RN, 01 RP, 10 RM, 11 RZ);
;;;;  * FPUnpack: with C.FZ, a subnormal f32 or f64 operand is a zero of its
;;;;    sign, and IDC is set; f16 operands are never flushed (the FZ16 of
;;;;    ARMv8.2 is neither model's);
;;;;  * FPProcessNaNs: the first signalling NaN in operand order made quiet
;;;;    (IOC set), else the first quiet NaN; with C.DN the default NaN
;;;;    (positive, the quiet bit only: the core's FDEFAULT-NAN). The fused
;;;;    multiply-add's order is the addend, then the factors, and a quiet NaN
;;;;    addend with infinity times zero gives the default NaN (IOC);
;;;;  * FPRound: Arm detects tininess before rounding (`fflags` with :tiny
;;;;    :before); with C.FZ a result tiny before rounding is a zero of its
;;;;    sign and sets UFC alone, as does an exact subnormal one;
;;;;  * the IEEE flags of a primitive are FPSCR's cumulative ones as they are:
;;;;    IOC DZC OFC UFC IXC at bits 0-4 are `fflags`' invalid, divide by zero,
;;;;    overflow, underflow, inexact. Neither model traps, so a flag is only
;;;;    set (FP-RAISE); an hle build sets none (a build constant: no game
;;;;    reads them, docs/design.md "HLE and LLE"), and computes a primitive's
;;;;    flags only for C.FZ's test of a tiny result.
;;;;
;;;; Each function takes the state (for the flags) and C, the FPSCR value it
;;;; runs under: the FPSCR for the VFP, the "standard FPSCR value" for
;;;; Advanced SIMD (FP-STD: DN and FZ set, round to nearest, AHP kept). They
;;;; are written once per format with DEFFP, which defines NAME-32 and
;;;; NAME-64 with FMT, W and SIGN in the body bound to the format; (FP NAME
;;;; FMT args...) calls the one of a constant format. Nothing here reads
;;;; AArch32's state but the flags, so A64's FP can call the same rules (its
;;;; FPCR has AHP DN FZ RMode at FPSCR's places, its FPSR the flags).

(in-package :isa.a32)

;; the FPSCR's cumulative flags: set those of mask X (the `fflags` mask, IDC
;; 128). An hle build leaves them out (docs/design.md, "HLE and LLE": float
;; flags no game reads): X is not computed, and the flags stay as they are
(defmacro fp-raise (x)
  (if (build-has :hle) nil `(set-reg fpscr (logior (reg fpscr) ,x))))

;; StandardFPSCRValue(): AHP from the FPSCR, DN and FZ set, RMode 00
(defmacro fp-std () `(logior (logand (reg fpscr) #x04000000) #x03000000))

;; C's controls
(defmacro fz-p (c) `(= (bit-at ,c 24) 1))
(defmacro dn-p (c) `(= (bit-at ,c 25) 1))
(defmacro ahp-p (c) `(= (bit-at ,c 26) 1))
;; FPRoundingMode(C) as a primitive's code: RN 0 (:rne), RP 3 (:rup), RM 4 (:rdn), RZ 2 (:rtz)
(defmacro fp-rm (c) `(case (bit-field ,c 22 2) (0 0) (1 3) (2 4) (t 2)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fp-suffix-name (name w) (intern (format nil "~A-~D" (symbol-name name) w) :isa.a32)))

;; (deffp name (args) body...): NAME-32 and NAME-64 of (cpu c args...), each
;; argument a value of the format's width, or (name type); FMT, W, SIGN in
;; BODY are the format's keyword, width and sign bit
(defmacro deffp (name (&rest args) &body body)
  `(progn
     ,@(loop for (fmt w) in '((:f32 32) (:f64 64))
             collect `(defun ,(fp-suffix-name name w) (cpu c ,@(mapcar (lambda (a) (if (consp a) (first a) a)) args))
                        (declare (type arm cpu) (type (unsigned-byte 32) c)
                                 ,@(mapcar (lambda (a) (if (consp a)
                                                           `(type ,(second a) ,(first a))
                                                           `(type (unsigned-byte ,w) ,a)))
                                           args))
                        (with-isa (a32)
                          ,@(sublis (list (cons 'fmt fmt) (cons 'w w) (cons 'sign (ash 1 (- w 1)))) body))))))

;; (fp name fmt args...): NAME-32 or NAME-64
(defmacro fp (name fmt &rest args)
  `(,(fp-suffix-name name (ecase fmt (:f32 32) (:f64 64))) cpu ,@args))

;;; ---- the pieces ----------------------------------------------------------------------

;; FPUnpack's flush: a subnormal X under C.FZ reads as a zero of its sign, IDC
(defmacro fp-in (fmt c x)
  (let ((v (gensym "X")))
    `(let ((,v ,x))
       (if (and (fz-p ,c) (fsubnormal-p ,fmt ,v)) (progn (fp-raise 128) (fdaz ,fmt ,v)) ,v))))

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
       (when (or (fsnan-p ,fmt ,x) (fsnan-p ,fmt ,y) (fsnan-p ,fmt ,z)) (fp-raise 1))
       (if (dn-p ,c)
           (fdefault-nan ,fmt)
           (fquiet ,fmt (cond ((fsnan-p ,fmt ,x) ,x) ((fsnan-p ,fmt ,y) ,y) ((fsnan-p ,fmt ,z) ,z)
                              ((fnan-p ,fmt ,x) ,x) ((fnan-p ,fmt ,y) ,y) (t ,z)))))))

;; FPRound's end: R, the rounded result, and FL, the primitive's flags (tiny
;; before rounding); C.FZ flushes a result tiny before rounding (or an exact
;; subnormal) to a zero of its sign, UFC alone
(defmacro fp-out (fmt c r fl)
  (let* ((v (gensym "R"))
         (f (gensym "FL"))
         (eb-fb (float-format fmt))
         (sign-mask (ash 1 (reduce #'+ eb-fb)))
         (mag-mask (1- sign-mask))
         (min-norm (ash 1 (second eb-fb))))
    (if (build-has :hle)
        ;; no cumulative flags: FL only for C.FZ's test of a tiny result
        `(let ((,v ,r))
           (if (and (fz-p ,c)
                    (or (fsubnormal-p ,fmt ,v)
                        (and (= (logand ,v ,mag-mask) ,min-norm)
                             (/= (logand ,fl 8) 0))))
               (logand ,v ,sign-mask)
               ,v))
        `(let ((,v ,r) (,f ,fl))
           (if (and (fz-p ,c) (or (fsubnormal-p ,fmt ,v) (/= (logand ,f 8) 0)))
               (progn (fp-raise 8) (logand ,v ,sign-mask))
               (progn (fp-raise ,f) ,v))))))

;; a binary operation OP (fadd fsub fmul fdiv) of A and B under C
(defmacro fp-op2 (op fmt c a b)
  (let ((x (gensym "A")) (y (gensym "B")) (rm (gensym "RM")))
    `(let ((,x (fp-in ,fmt ,c ,a)) (,y (fp-in ,fmt ,c ,b)))
       (if (or (fnan-p ,fmt ,x) (fnan-p ,fmt ,y))
           (fp-nan2 ,fmt ,c ,x ,y)
           (let ((,rm (fp-rm ,c)))
             (fp-out ,fmt ,c (,op ,fmt ,rm ,x ,y) (fflags ,op ,fmt ,rm ,x ,y :tiny :before)))))))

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
        (if (and (fnan-p fmt z) (not (fsnan-p fmt z))
                 (or (and (finf-p fmt x) (fzero-p fmt y)) (and (fzero-p fmt x) (finf-p fmt y))))
            (progn (fp-raise 1) (fdefault-nan fmt))
            (fp-nan3 fmt c z x y))
        (let ((rm (fp-rm c)))
          (fp-out fmt c (ffma fmt rm x y z) (fflags ffma fmt rm x y z :tiny :before))))))

;; FPCompare: NZCV, 0011 unordered (IOC for a signalling NaN, or any NaN
;; where SIGNAL: VCMPE), 0110 equal, 1000 less, 0010 greater
(deffp fp-compare (a b signal)
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (cond ((or (fnan-p fmt x) (fnan-p fmt y))
           (when (or (= signal 1) (fsnan-p fmt x) (fsnan-p fmt y)) (fp-raise 1))
           #b0011)
          ((= (feq fmt x y) 1) #b0110)
          ((= (flt fmt x y) 1) #b1000)
          (t #b0010))))

;; FPRoundInt: A to an integral value in RM (a core code); the inexact flag
;; only where EXACT (VRINTX)
(deffp fp-round-int (a rm exact)
  (let ((x (fp-in fmt c a)))
    (if (fnan-p fmt x)
        (fp-nan1 fmt c x)
        (progn
          (fp-raise (logand (fflags fround-int fmt rm x) (if (= exact 1) 31 15)))
          (fround-int fmt rm x)))))

;; FPMax, FPMin (MAX 1 or 0): the larger or smaller; of two zeros +0 for
;; the maximum, -0 for the minimum. Exact: no flags but IDC and the NaNs'
(deffp fp-maxmin (a b max)
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (if (or (fnan-p fmt x) (fnan-p fmt y))
        (fp-nan2 fmt c x y)
        (if (= max 1) (fmax fmt x y) (fmin fmt x y)))))

;; FPMaxNum, FPMinNum: a quiet NaN against a number is that number; else FPMax, FPMin
(deffp fp-maxminnum (a b max)
  (let ((x (fp-in fmt c a)) (y (fp-in fmt c b)))
    (cond ((and (fnan-p fmt x) (not (fsnan-p fmt x)) (not (fnan-p fmt y))) y)
          ((and (fnan-p fmt y) (not (fsnan-p fmt y)) (not (fnan-p fmt x))) x)
          ((or (fnan-p fmt x) (fnan-p fmt y)) (fp-nan2 fmt c x y))
          ((= max 1) (fmax fmt x y))
          (t (fmin fmt x y)))))

;;; ---- the conversions -----------------------------------------------------------------

;; 2^K as a value of the format (0 <= K <= 64)
(defmacro fp-pow2 (fmt k)
  (ecase fmt (:f32 `(ash (+ 127 ,k) 23)) (:f64 `(ash (+ 1023 ,k) 52))))
(defmacro fp-pow2-neg (fmt k)
  (ecase fmt (:f32 `(ash (- 127 ,k) 23)) (:f64 `(ash (- 1023 ,k) 52))))

;; FPToFixed: A times 2^FBITS rounded in RM (a core code) to an integer of
;; WIDTH (16 or 32) bits, signed unless UNSIGNED, saturated (IOC, no IXC);
;; a NaN gives 0 (IOC); IXC where inexact. The result is the integer's
;; WIDTH-bit pattern
(deffp fp-to-fixed (a fbits unsigned rm width)
  (let* ((x (fp-in fmt c a))
         (v (if (= fbits 0) x (fmul fmt :rne x (fp-pow2 fmt fbits)))))
    (macrolet ((cvt (lo hi wd)
                 `(progn (fp-raise (fflags fcvt-to-int fmt rm v ,lo ,hi))
                         (wrap ,wd (fcvt-to-int fmt rm v ,lo ,hi)))))
      (if (= unsigned 1)
          (if (= width 16) (cvt 0 #xFFFF 16) (cvt 0 #xFFFFFFFF 32))
          (if (= width 16) (cvt -32768 32767 16) (cvt -2147483648 2147483647 32))))))

;; FixedToFP: the integer I (a signed value) divided by 2^FBITS, rounded once in RM
(deffp fp-from-fixed ((i (signed-byte 64)) fbits rm)
  (let ((v (int-to-f fmt rm i)))
    (fp-raise (fflags int-to-f fmt rm i))
    (if (= fbits 0) v (fmul fmt :rne v (fp-pow2-neg fmt fbits)))))

;; FPConvertNaN: the NaN X of FROM's format in TO's: its sign, the quiet bit,
;; the fraction's high bits
(defmacro fp-convert-nan (to from x)
  (let ((fb (ecase from (:f16 10) (:f32 23) (:f64 52))) (tb (ecase to (:f16 10) (:f32 23) (:f64 52)))
        (fw (ecase from (:f16 16) (:f32 32) (:f64 64))) (tw (ecase to (:f16 16) (:f32 32) (:f64 64)))
        (v (gensym "X")))
    `(let ((,v ,x))
       (logior (ash (bit-at ,v ,(- fw 1)) ,(- tw 1))
               ,(- (ash 1 (- tw 1)) (ash 1 (- tb 1)))   ; the exponent's ones and the quiet bit
               (ash (logand ,v ,(- (ash 1 fb) 1)) ,(- tb fb))))))

;; FPConvert between f32 and f64: the input flushed and the output rounded under C
(defun fp-s2d (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c a))
  (with-isa (a32)
    (let ((x (fp-in :f32 c a)))
      (if (fnan-p :f32 x)
          (progn (when (fsnan-p :f32 x) (fp-raise 1))
                 (if (dn-p c) (fdefault-nan :f64) (fp-convert-nan :f64 :f32 x)))
          (fcvt :f64 :f32 :rne x)))))
(defun fp-d2s (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c) (type (unsigned-byte 64) a))
  (with-isa (a32)
    (let ((x (fp-in :f64 c a)))
      (if (fnan-p :f64 x)
          (progn (when (fsnan-p :f64 x) (fp-raise 1))
                 (if (dn-p c) (fdefault-nan :f32) (fp-convert-nan :f32 :f64 x)))
          (let ((rm (fp-rm c)))
            (fp-out :f32 c (fcvt :f32 :f64 rm x) (fflags fcvt :f32 :f64 rm x :tiny :before)))))))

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
(defun fp-h2s (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c) (type (unsigned-byte 16) a))
  (with-isa (a32) (fp-h2x :f32 c a)))
(defun fp-h2d (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c) (type (unsigned-byte 16) a))
  (with-isa (a32) (fp-h2x :f64 c a)))

;; FPConvert to f16: the input flushed under C.FZ, the result not. With
;; C.AHP a NaN gives a zero of its sign and an infinity or an overflow the
;; largest value of its sign, each IOC alone; a value from 2^15 up is
;; rounded at half its size, whose exponent is a normal one, and given its
;; exponent back
(defmacro fp-x2h (from c a)
  (let ((v (gensym "X")) (rm (gensym "RM")) (h (gensym "H")) (w (ecase from (:f32 32) (:f64 64))))
    `(let ((,v (fp-in ,from ,c ,a)) (,rm (fp-rm ,c)))
       (cond ((fnan-p ,from ,v)
              (cond ((ahp-p ,c) (fp-raise 1) (ash (fsign ,from ,v) 15))
                    (t (when (fsnan-p ,from ,v) (fp-raise 1))
                       (if (dn-p ,c) (fdefault-nan :f16) (fp-convert-nan :f16 ,from ,v)))))
             ((and (ahp-p ,c) (finf-p ,from ,v)) (fp-raise 1) (logior (ash (fsign ,from ,v) 15) #x7FFF))
             ((and (ahp-p ,c) (>= (fabs ,from ,v) (fp-pow2 ,from 15)))
              (let* ((half (fmul ,from :rne ,v (fp-pow2-neg ,from 1)))
                     (,h (fcvt :f16 ,from ,rm half)))
                (if (>= (bit-field ,h 10 5) 31)
                    (progn (fp-raise 1) (logior (ash (fsign ,from ,v) 15) #x7FFF))
                    (progn (fp-raise (fflags fcvt :f16 ,from ,rm half :tiny :before)) (+ ,h #x400)))))
             (t (fp-raise (fflags fcvt :f16 ,from ,rm ,v :tiny :before))
                (fcvt :f16 ,from ,rm ,v))))))
(defun fp-s2h (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c a))
  (with-isa (a32) (fp-x2h :f32 c a)))
(defun fp-d2h (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c) (type (unsigned-byte 64) a))
  (with-isa (a32) (fp-x2h :f64 c a)))

;;; ---- the estimates and their Newton-Raphson steps (f32, Advanced SIMD) --------------

;; RecipEstimate and RecipSqrtEstimate (Arm ARM J1.2.4): a 9-bit estimate
;; from a 9-bit fraction, as tables made at transpile time (index a - 256,
;; a - 128)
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

;; FPRecipEstimate of the f32 A under C: 8 bits of 1/A
(defun fp-recip-est (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c a))
  (with-isa (a32)
    (let* ((x (fp-in :f32 c a)) (sgn (logand x #x80000000)) (e (bit-field x 23 8)))
      (cond ((fnan-p :f32 x) (fp-nan1 :f32 c x))
            ((finf-p :f32 x) sgn)
            ((fzero-p :f32 x) (fp-raise 2) (logior sgn #x7F800000))
            ;; below 2^-128 (a subnormal not flushed): 1/A overflows
            ((and (= e 0) (< (logand x #x7FFFFF) #x200000))
             (fp-raise 20)
             (let ((rm (fp-rm c)))
               (if (or (= rm 0) (and (= rm 3) (= sgn 0)) (and (= rm 4) (/= sgn 0)))
                   (logior sgn #x7F800000)
                   (logior sgn #x7F7FFFFF))))
            ((and (fz-p c) (>= e 253)) (fp-raise 8) sgn)
            (t
             (let* ((frac (logand x #x7FFFFF))
                    ;; the fraction, normalized where A is subnormal, and its exponent
                    (ex (if (/= e 0) e (if (= (bit-at frac 22) 0) -1 0)))
                    (f9 (if (/= e 0) frac (if (= (bit-at frac 22) 0) (wrap 23 (ash frac 2)) (wrap 23 (ash frac 1)))))
                    (est (aref *recip-table* (bit-field f9 15 8)))
                    (rexp (- 253 ex))
                    (rf (ash (logand est #xFF) 15)))
               (cond ((= rexp 0) (logior sgn (ash (logior #x800000 rf) -1)))
                     ((= rexp -1) (logior sgn (ash (logior #x800000 rf) -2)))
                     (t (logior sgn (ash rexp 23) rf)))))))))

;; FPRSqrtEstimate of the f32 A under C: 8 bits of 1/sqrt(A)
(defun fp-rsqrt-est (cpu c a)
  (declare (type arm cpu) (type (unsigned-byte 32) c a))
  (with-isa (a32)
    (let* ((x (fp-in :f32 c a)) (e (bit-field x 23 8)))
      (cond ((fnan-p :f32 x) (fp-nan1 :f32 c x))
            ((fzero-p :f32 x) (fp-raise 2) (logior (logand x #x80000000) #x7F800000))
            ((= (bit-at x 31) 1) (fp-raise 1) (fdefault-nan :f32))
            ((finf-p :f32 x) 0)
            (t
             (let* ((frac (logand x #x7FFFFF))
                    ;; a subnormal (not flushed) normalized: its exponent goes below 0
                    (sh (if (= e 0) (- 24 (integer-length frac)) 0))
                    (ex (if (= e 0) (- 1 sh) e))
                    (f (if (= e 0) (wrap 23 (ash frac sh)) frac))
                    (scaled (if (= (logand ex 1) 0) (logior 256 (bit-field f 15 8)) (logior 128 (bit-field f 16 7))))
                    (est (aref *rsqrt-table* (- scaled 128)))
                    (rexp (floor (- 380 ex) 2)))
               (logior (ash rexp 23) (ash (logand est #xFF) 15))))))))

;; FPRecipStep (ARMv7: 2 - A*B, the product rounded) and FPRecipStepFused
;; (ARMv8: one rounding, A negated first, so a NaN A's sign flips); infinity
;; times zero gives 2
(defun fp-recip-step (cpu c a b)
  (declare (type arm cpu) (type (unsigned-byte 32) c a b))
  (with-isa (a32)
    (feature-case
      (:armv8
       (let ((x (fp-in :f32 c (fneg :f32 a))) (y (fp-in :f32 c b)))
         (cond ((or (fnan-p :f32 x) (fnan-p :f32 y)) (fp-nan2 :f32 c x y))
               ((or (and (finf-p :f32 x) (fzero-p :f32 y)) (and (fzero-p :f32 x) (finf-p :f32 y))) #x40000000)
               (t (fp-out :f32 c (ffma :f32 :rne x y #x40000000) (fflags ffma :f32 :rne x y #x40000000 :tiny :before))))))
      (t
       (let ((x (fp-in :f32 c a)) (y (fp-in :f32 c b)))
         (cond ((or (fnan-p :f32 x) (fnan-p :f32 y)) (fp-nan2 :f32 c x y))
               ((or (and (finf-p :f32 x) (fzero-p :f32 y)) (and (fzero-p :f32 x) (finf-p :f32 y))) #x40000000)
               (t (fp-sub-32 cpu c #x40000000 (fp-mul-32 cpu c x y)))))))))

;; FPRSqrtStep (ARMv7: (3 - A*B) / 2, the product rounded, then one
;; rounding) and FPRSqrtStepFused (ARMv8: one rounding, A negated first);
;; infinity times zero gives 1.5. (3 - p) / 2 is 1.5 - p/2: one FFMA with
;; the factor -0.5, exact inside it
(defun fp-rsqrt-step (cpu c a b)
  (declare (type arm cpu) (type (unsigned-byte 32) c a b))
  (with-isa (a32)
    (feature-case
      (:armv8
       (let ((x (fp-in :f32 c (fneg :f32 a))) (y (fp-in :f32 c b)))
         (cond ((or (fnan-p :f32 x) (fnan-p :f32 y)) (fp-nan2 :f32 c x y))
               ((or (and (finf-p :f32 x) (fzero-p :f32 y)) (and (fzero-p :f32 x) (finf-p :f32 y))) #x3FC00000)
               ((or (finf-p :f32 x) (finf-p :f32 y)) (logior (logand (logxor x y) #x80000000) #x7F800000))
               ;; 1.5 + x*y/2: y/2 exact unless y is at the least normal exponent; else x/2
               ((> (bit-field y 23 8) 1)
                (let ((h (- y #x800000)))
                  (fp-out :f32 c (ffma :f32 :rne x h #x3FC00000) (fflags ffma :f32 :rne x h #x3FC00000 :tiny :before))))
               ((> (bit-field x 23 8) 1)
                (let ((h (- x #x800000)))
                  (fp-out :f32 c (ffma :f32 :rne h y #x3FC00000) (fflags ffma :f32 :rne h y #x3FC00000 :tiny :before))))
               ;; both tiny: the product is below 2^-250, 1.5 inexact
               (t (fp-raise 16) #x3FC00000))))
      (t
       (let ((x (fp-in :f32 c a)) (y (fp-in :f32 c b)))
         (cond ((or (fnan-p :f32 x) (fnan-p :f32 y)) (fp-nan2 :f32 c x y))
               (t (let ((p (if (or (and (finf-p :f32 x) (fzero-p :f32 y)) (and (fzero-p :f32 x) (finf-p :f32 y)))
                               0
                               (fp-mul-32 cpu c x y))))
                    (if (finf-p :f32 p)
                        (logxor p #x80000000)
                        (fp-out :f32 c (ffma :f32 :rne p #xBF000000 #x3FC00000)
                                (fflags ffma :f32 :rne p #xBF000000 #x3FC00000 :tiny :before)))))))))))
