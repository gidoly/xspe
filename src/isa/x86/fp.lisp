;;;; fp.lisp - x86's floating-point rules around core's IEEE primitives (SSE, AVX, FMA).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A generated float body (gen/sse.lisp, gen/avx.lisp) writes each IEEE
;;;; operation of the SDM's Operation section as one of the forms below, an
;;;; IEEE primitive of src/core/float.lisp (docs/float.md) with what x86 does
;;;; around it written out, as MXCSR says (Vol. 1, 10.2.3, "MXCSR Control and
;;;; Status Register" *(unverified: the kit pins Vol. 2 only)*):
;;;;
;;;; * the rounding mode is MXCSR.RC (bits 13-14: 00 nearest even, 01 down,
;;;;   10 up, 11 toward zero);
;;;; * DAZ (bit 6): a denormal source is read as a zero of its sign;
;;;; * FTZ (bit 15): a result that underflows is written as a zero of its
;;;;   sign, with the underflow and precision flags (Vol. 1, 10.2.3.3);
;;;; * a NaN source: the result is the first NaN source in operand order,
;;;;   quieted; an invalid operation without NaN sources gives the QNaN
;;;;   floating-point indefinite, sign 1 (Vol. 1, 4.8.3.5 "Rules for
;;;;   Handling NaNs" and 4.8.3.7 *(unverified)*);
;;;; * the exceptions (IEEE's, tininess after rounding, plus the denormal
;;;;   operand exception DE) are this instruction's FPX: the body ends by
;;;;   or-ing FPX into MXCSR's flags (bits 0-5: IE DE ZE OE UE PE) and, if one
;;;;   of them is unmasked (bits 7-12), faulting with #XM, MXCSR written and
;;;;   the destination not (Vol. 1, 11.5.1 *(unverified)*): (raise :float).
;;;;
;;;; An EVEX form with embedded rounding ({er}: gen/avx512.lisp) gives its
;;;; forms :er and the rounding EVEX.RC names, as the kit's mode (:rne :rdn
;;;; :rup :rtz): that mode in MXCSR.RC's place, and the "suppress all
;;;; exceptions" it implies (Vol. 2A, 2.7.8: "the processor behaves as if all
;;;; MXCSR masking controls are set"): no flag recorded, no #XM. DAZ and FTZ
;;;; still apply (x86_fpdiff's EVEX cases, on a CPU with AVX-512F).
;;;;
;;;; defx86 binds MXCSR and FPX for a body that names one of these forms
;;;; (*x86-fp-forms*) and appends the end of instruction.

(in-package :isa.x86)

;; the MXCSR bits
(defconstant +mxcsr-de+ 1)                        ; the denormal operand flag (bit)
(defconstant +mxcsr-daz+ 6)
(defconstant +mxcsr-ftz+ 15)
(defconstant +mxcsr-reset+ #x1F80)                ; every exception masked, nearest even

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +x86-indefinite-f64+ #xFFF8000000000000
    "x86's default NaN of a binary64 result: the QNaN floating-point indefinite (Vol. 1, 4.8.3.7)")
  (defconstant +x86-indefinite-f32+ #xFFC00000
    "x86's default NaN of a binary32 result: the QNaN floating-point indefinite (Vol. 1, 4.8.3.7)")

  (defun x86-fp-indefinite (fmt)
    "x86's QNaN floating-point indefinite of format FMT (:f32 or :f64)"
    (ecase fmt (:f32 +x86-indefinite-f32+) (:f64 +x86-indefinite-f64+)))

  (defun x86-fp-invalid-form (op a b &optional (fmt :f64))
    "the test that OP (fadd fsub fmul fdiv) of A and B of format FMT, neither a NaN, is invalid:
     nested IFs, as symexec writes a guest's value"
    (ecase op
      (fadd `(if (finf-p ,fmt ,a) (if (finf-p ,fmt ,b) (/= (fsign ,fmt ,a) (fsign ,fmt ,b)) nil) nil))
      (fsub `(if (finf-p ,fmt ,a) (if (finf-p ,fmt ,b) (= (fsign ,fmt ,a) (fsign ,fmt ,b)) nil) nil))
      (fmul `(if (finf-p ,fmt ,a) (fzero-p ,fmt ,b) (if (fzero-p ,fmt ,a) (finf-p ,fmt ,b) nil)))
      (fdiv `(if (finf-p ,fmt ,a) (finf-p ,fmt ,b) (if (fzero-p ,fmt ,a) (fzero-p ,fmt ,b) nil)))))

  (defun x86-fp-exact-form (op mode a b &optional (fmt :f64))
    "x86's exact reset-MXCSR value of OP (fadd fsub fmul fdiv) in MODE of A (SRC1) and B of format
     FMT (:f64, :f32), NaNs included: first NaN quieted, QNaN indefinite on invalid, else OP"
    `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
         (if (fnan-p ,fmt ,b) (fquiet ,fmt ,b)
             (if ,(x86-fp-invalid-form op a b fmt)
                 ,(x86-fp-indefinite fmt)
                 (,op ,fmt ,mode ,a ,b)))))

  (defun x86-fp-sqrt-exact-form (mode b &optional (fmt :f64))
    "x86's exact reset-MXCSR square root in MODE of B of format FMT (:f64, :f32), NaNs included:
     a NaN quieted, QNaN indefinite for a negative non-zero B, else fsqrt"
    `(if (fnan-p ,fmt ,b) (fquiet ,fmt ,b)
         (if (if (= (fsign ,fmt ,b) 1) (not (fzero-p ,fmt ,b)) nil)
             ,(x86-fp-indefinite fmt)
             (fsqrt ,fmt ,mode ,b))))

  (defun x86-fp-fma-exact-form (mode a b c &optional (fmt :f64))
    "x86's exact reset-MXCSR fused A*B + C in MODE of format FMT (:f64, :f32), NaNs included: first
     NaN of A, B, C (X86-FP-FMA's order) quieted, QNaN indefinite on invalid, else ffma"
    `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
         (if (fnan-p ,fmt ,b) (fquiet ,fmt ,b)
             (if (fnan-p ,fmt ,c) (fquiet ,fmt ,c)
                 (if (or (and (finf-p ,fmt ,a) (fzero-p ,fmt ,b)) (and (fzero-p ,fmt ,a) (finf-p ,fmt ,b))
                         (and (or (finf-p ,fmt ,a) (finf-p ,fmt ,b)) (finf-p ,fmt ,c)
                              (/= (logxor (fsign ,fmt ,a) (fsign ,fmt ,b)) (fsign ,fmt ,c))))
                     ,(x86-fp-indefinite fmt)
                     (ffma ,fmt ,mode ,a ,b ,c))))))

  (defun x86-fp-cvt-exact-form (to from mode x)
    "x86's exact reset-MXCSR conversion of X between binary64 and binary32 in MODE, NaNs included:
     a NaN quieted, its sign and high payload bits kept (X86-FP-CVT)"
    (if (eq to :f32)
        `(if (fnan-p :f64 ,x)
             (logior #x7FC00000 (ash (fsign :f64 ,x) 31) (bit-field ,x 29 23))
             (fcvt :f32 :f64 ,mode ,x))
        `(if (fnan-p :f32 ,x)
             (logior #x7FF8000000000000 (ash (fsign :f32 ,x) 63) (ash (bit-field ,x 0 23) 29))
             (fcvt :f64 :f32 ,mode ,x))))

  (defun x86-fp-to-int-reset-form (from w signedness mode a)
    "x86's reset-MXCSR conversion of A of format FROM to a W-bit integer in MODE (X86-FP-TO-INT):
     the integer indefinite on NaN or out of range, else (wrap W v)"
    (let* ((signed (eq signedness :signed))
           (lo (if signed (- (ash 1 (- w 1))) 0))
           (hi (if signed (- (ash 1 (- w 1)) 1) (- (ash 1 w) 1)))
           (indefinite (if signed (ash 1 (- w 1)) (- (ash 1 w) 1)))
           (v `(fcvt-to-int ,from ,mode ,a ,(- lo 1) ,(+ hi 1))))
      `(if (fnan-p ,from ,a) ,indefinite
           (if (< ,v ,lo) ,indefinite
               (if (> ,v ,hi) ,indefinite (wrap ,w ,v))))))

  (defparameter *x86-fp-forms* '(x86-fp x86-fp-fma x86-fp-min x86-fp-max x86-fp-cvt x86-fp-cvt16 x86-fp-from-int x86-fp-to-int
                                  x86-fp-cmp x86-fp-compare x86-fp-round x86-fp-rndscale x86-fp-reduce x86-fp-getexp
                                  x86-fp-getmant x86-fp-scalef x86-fp-fixupimm)
    "the forms that make a body floating point: defx86 binds MXCSR and FPX for it"))

(defmacro x86-rc-code (rc)
  "a rounding control field (MXCSR.RC, ROUNDSD's imm8[1:0]: 00 nearest even,
   01 down, 10 up, 11 toward zero) as the kit's rounding mode (0, 4, 3, 2)"
  `(case ,rc (0 0) (1 4) (2 3) (t 2)))

(defmacro x86-rc (mxcsr)
  "MXCSR.RC as the kit's rounding mode"
  `(x86-rc-code (bit-field ,mxcsr 13 2)))

(defmacro x86-daz (fmt x)
  "the source X as read under MXCSR.DAZ"
  `(if (= (bit-at mxcsr ,+mxcsr-daz+) 1) (fdaz ,fmt ,x) ,x))

(defun x86-mxcsr-flags (f)
  "IEEE flags (core's mask: invalid 1, divide-by-zero 2, overflow 4,
   underflow 8, inexact 16) as MXCSR's IE (0), ZE (2), OE (3), UE (4), PE (5)"
  (logior (logand f 1) (ash (logand f 30) 1)))

(defmacro x86-de (fmt flags &rest xs)
  "MXCSR's denormal operand flag for the sources XS, the IEEE FLAGS of the
   operation: a denormal source, unless DAZ reads it as zero or a higher
   priority exception is taken instead: a NaN source, invalid, divide by zero
   (Vol. 1, 11.5.2 *(unverified)*; as the CPU does, x86_fpdiff)"
  `(if (and (= (bit-at mxcsr ,+mxcsr-daz+) 0)
            (= (logand ,flags ,(logior +fflag-invalid+ +fflag-divzero+)) 0)
            (not (or ,@(loop for x in xs collect `(fnan-p ,fmt ,x))))
            (or ,@(loop for x in xs collect `(fsubnormal-p ,fmt ,x))))
       ,(ash 1 +mxcsr-de+)
       0))

(defmacro x86-nan-first (fmt sources result)
  "RESULT, unless a source is a NaN: the first NaN of SOURCES quieted; an
   invalid result (the primitive's default NaN) is the QNaN indefinite"
  (let ((r (gensym "R")))
    `(cond ,@(loop for s in sources collect `((fnan-p ,fmt ,s) (fquiet ,fmt ,s)))
           (t (let ((,r ,result))
                (if (fnan-p ,fmt ,r) (fneg ,fmt (fdefault-nan ,fmt)) ,r))))))

(defmacro x86-fp-ftz (fmt r er)
  "FTZ: the result R (a variable), if it underflows, set to the zero of its
   sign, with the underflow and precision flags unless ER (embedded rounding,
   which records none)"
  `(when (and (= (bit-at mxcsr ,+mxcsr-ftz+) 1) (fsubnormal-p ,fmt ,r))
     ,@(unless er `((setq fpx (logior fpx (x86-mxcsr-flags (logior +fflag-underflow+ +fflag-inexact+))))))
     (setq ,r (fftz ,fmt ,r))))

(defmacro x86-fp (op fmt args &key er)
  "the IEEE primitive OP (fadd fsub fmul fdiv fsqrt) of FMT on the source
   values ARGS, in the Operation's order (DEST := SRC1 + SRC2: SRC1 is the
   first source of the NaN rule), as SSE/AVX compute it under MXCSR; ER the
   embedded rounding of an EVEX form (above)"
  (let* ((vs (loop for a in args collect (gensym "S")))
         (ds (loop for a in args collect (gensym "D")))
         (r (gensym "R")) (f (gensym "F"))
         (rm (or er '(x86-rc mxcsr))))
    `(let* (,@(mapcar #'list vs args)
            ,@(mapcar (lambda (d v) `(,d (x86-daz ,fmt ,v))) ds vs)
            (,r (,op ,fmt ,rm ,@ds)))
       ,@(unless er
           `((let ((,f (fflags ,op ,fmt ,rm ,@ds)))
               (setq fpx (logior fpx (x86-mxcsr-flags ,f) (x86-de ,fmt ,f ,@vs))))))
       (x86-fp-ftz ,fmt ,r ,er)
       (x86-nan-first ,fmt ,vs ,r))))

(defmacro x86-fp-end ()
  "the end of a floating-point instruction: its exceptions into MXCSR's
   flags, and #XM for an unmasked one (MXCSR written, nothing else)"
  `(progn
     (setq mxcsr (logior mxcsr fpx))
     (when (/= (logand fpx (lognot (bit-field mxcsr 7 6)) #x3F) 0)
       (set-reg mxcsr mxcsr)
       (raise :float))))

(defmacro x86-fp-minmax (fmt args max)
  "the SDM's MIN(SRC1, SRC2) of MINPD, MINPS, MINSD, MINSS (MAX: MAXPD...):
     IF ((SRC1 = 0.0) and (SRC2 = 0.0)) THEN DEST := SRC2;
     ELSE IF (SRC1 = NaN) THEN DEST := SRC2;
     ELSE IF (SRC2 = NaN) THEN DEST := SRC2;
     ELSE IF (SRC1 < SRC2) THEN DEST := SRC1;   (MAX: SRC1 > SRC2)
     ELSE DEST := SRC2;
   on the sources as DAZ reads them; invalid for any NaN source, quiet or
   signaling (the pages' SIMD Floating-Point Exceptions), else the denormal
   operand flag"
  (let ((s1 (gensym "S")) (s2 (gensym "S")) (d1 (gensym "D")) (d2 (gensym "D")) (f (gensym "F")))
    `(let* ((,s1 ,(first args)) (,s2 ,(second args))
            (,d1 (x86-daz ,fmt ,s1)) (,d2 (x86-daz ,fmt ,s2))
            (,f (if (or (fnan-p ,fmt ,s1) (fnan-p ,fmt ,s2)) +fflag-invalid+ 0)))
       (setq fpx (logior fpx (x86-mxcsr-flags ,f) (x86-de ,fmt ,f ,s1 ,s2)))
       (cond ((and (fzero-p ,fmt ,d1) (fzero-p ,fmt ,d2)) ,d2)
             ((fnan-p ,fmt ,d1) ,d2)
             ((fnan-p ,fmt ,d2) ,d2)
             ((= ,(if max `(flt ,fmt ,d2 ,d1) `(flt ,fmt ,d1 ,d2)) 1) ,d1)
             (t ,d2)))))

(defmacro x86-fp-min (fmt args) "MINSD's MIN" `(x86-fp-minmax ,fmt ,args nil))
(defmacro x86-fp-max (fmt args) "MAXSD's MAX" `(x86-fp-minmax ,fmt ,args t))

(defmacro x86-fp-fma (fmt args &rest options)
  "the FMA pages' RoundFPControl_MXCSR(A*B + C) of the sources ARGS (A B C):
   core's ffma, one rounding, in MXCSR's mode; :negate-product and
   :negate-addend for FMSUB's A*B - C, FNMADD's -(A*B) + C, FNMSUB's
   -(A*B) - C (the sign of the product or of C inverted, NaNs as they are);
   :er MODE the embedded rounding of an EVEX form (above). The NaN rule
   takes the sources in the expression's order, A, B, C (as the CPU does:
   x86_fpdiff, the 213 forms; VFMADD213SD's SRC2's NaN before DEST's)"
  (let* ((negp (member :negate-product options))
         (negc (member :negate-addend options))
         (er (second (member :er options)))
         (vs (loop for a in args collect (gensym "S")))
         (ds (loop for a in args collect (gensym "D")))
         (r (gensym "R")) (f (gensym "F"))
         (rm (or er '(x86-rc mxcsr)))
         (ops (list (if negp `(fneg ,fmt ,(first ds)) (first ds)) (second ds)
                    (if negc `(fneg ,fmt ,(third ds)) (third ds)))))
    `(let* (,@(mapcar #'list vs args)
            ,@(mapcar (lambda (d v) `(,d (x86-daz ,fmt ,v))) ds vs)
            (,r (ffma ,fmt ,rm ,@ops)))
       ,@(unless er
           `((let ((,f (fflags ffma ,fmt ,rm ,@ops)))
               (setq fpx (logior fpx (x86-mxcsr-flags ,f) (x86-de ,fmt ,f ,@vs))))))
       (x86-fp-ftz ,fmt ,r ,er)
       (x86-nan-first ,fmt ,vs ,r))))

(defmacro x86-fp-cvt (to from args &key er)
  "CVTSD2SS's Convert_Double_Precision_To_Single_Precision_Floating_Point
   (and the widening one) of the source (ARGS: one): core's fcvt in MXCSR's
   mode (ER: the embedded rounding of an EVEX form, above) under DAZ and FTZ;
   a NaN source converted as a NaN, quieted, its sign and the high bits of
   its payload kept (Vol. 1, 4.8.3.5 *(unverified)*; x86_fpdiff)"
  (let ((s (gensym "S")) (d (gensym "D")) (r (gensym "R")) (f (gensym "F"))
        (rm (or er '(x86-rc mxcsr)))
        (fm (second (float-format from))) (tm (second (float-format to))))
    `(let* ((,s ,(first args)) (,d (x86-daz ,from ,s))
            (,r (fcvt ,to ,from ,rm ,d)))
       ,@(unless er
           `((let ((,f (fflags fcvt ,to ,from ,rm ,d)))
               (setq fpx (logior fpx (x86-mxcsr-flags ,f) (x86-de ,from ,f ,s))))))
       (x86-fp-ftz ,to ,r ,er)
       (if (fnan-p ,from ,s)
           (logior (fdefault-nan ,to) (ash (fsign ,from ,s) ,(reduce #'+ (float-format to)))
                   ,(if (> tm fm)
                        `(ash (bit-field ,s 0 ,fm) ,(- tm fm))
                        `(bit-field ,s ,(- fm tm) ,tm)))
           ,r))))

(defmacro x86-fp-cvt16 (to from args &key rc)
  "F16C's conversions of the source (ARGS: one) between binary16 and single
   precision: VCVTPH2PS's Cvt_Half_Precision_To_Single_Precision (TO :f32,
   FROM :f16), VCVTPS2PH's Cvt_Single_Precision_To_Half_Precision_FP_Imm and
   _FP_Mxcsr (TO :f16, FROM :f32): core's fcvt in the rounding RC gives
   (imm8[1:0], VCVTPS2PH's Table 5-3: as MXCSR.RC's codes), else in MXCSR's
   mode. As the pages' Descriptions say: VCVTPH2PS ignores MXCSR.DAZ (a
   denormal binary16 gives its exact single) and reports no denormal operand;
   VCVTPS2PH ignores MXCSR.FTZ (a tiny result is a denormal) and reports a
   denormal source with DE; DAZ applies to its source (x86_hostdiff: as the
   CPU). A NaN source is converted as x86-fp-cvt converts it: quieted, its
   sign and the high bits of its payload kept"
  (let* ((s (gensym "S")) (d (gensym "D")) (r (gensym "R")) (f (gensym "F")) (m (gensym "M"))
         (narrow (eq to :f16))
         (fm (second (float-format from))) (tm (second (float-format to))))
    `(let* ((,s ,(first args))
            (,d ,(if narrow `(x86-daz ,from ,s) s))
            (,m ,(if rc `(x86-rc-code ,rc) '(x86-rc mxcsr)))
            (,r (fcvt ,to ,from ,m ,d))
            (,f (fflags fcvt ,to ,from ,m ,d)))
       (setq fpx (logior fpx (x86-mxcsr-flags ,f) ,(if narrow `(x86-de ,from ,f ,s) 0)))
       (if (fnan-p ,from ,s)
           (logior (fdefault-nan ,to) (ash (fsign ,from ,s) ,(reduce #'+ (float-format to)))
                   ,(if (> tm fm)
                        `(ash (bit-field ,s 0 ,fm) ,(- tm fm))
                        `(bit-field ,s ,(- fm tm) ,tm)))
           ,r))))

(defmacro x86-fp-from-int (to args &key er)
  "CVTSI2SD's Convert_Integer_To_Double_Precision_Floating_Point of the
   integer (ARGS: one, signed or not as written): core's int-to-f in MXCSR's
   mode (ER: the embedded rounding of an EVEX form, above); precision is its
   only exception"
  (let ((i (gensym "I")) (rm (or er '(x86-rc mxcsr))))
    `(let ((,i ,(first args)))
       ,@(unless er `((setq fpx (logior fpx (x86-mxcsr-flags (fflags int-to-f ,to ,rm ,i))))))
       (int-to-f ,to ,rm ,i))))

(defmacro x86-fp-to-int (from w signedness &rest options-and-args)
  "CVTSD2SI's Convert_Double_Precision_Floating_Point_To_Integer of the
   source (the last argument, a list of one): the integer of W bits it rounds
   to in MXCSR's mode (:truncate: toward zero, CVTTSD2SI; :er MODE: the
   embedded rounding of an EVEX form, above, which records no flag); a NaN
   or a value out of range is the integer indefinite, 2^(W-1) (unsigned:
   2^W - 1), and invalid, as the pages' Description says ('the floating-point
   invalid exception is raised, and if this exception is masked, the
   indefinite integer value 80000000H is returned'); else precision if
   inexact"
  (let* ((args (car (last options-and-args)))
         (trunc (member :truncate options-and-args))
         (er (second (member :er options-and-args)))
         (signed (eq signedness :signed))
         (lo (if signed (- (ash 1 (- w 1))) 0))
         (hi (if signed (- (ash 1 (- w 1)) 1) (- (ash 1 w) 1)))
         (s (gensym "S")) (d (gensym "D")) (rm (gensym "RM")) (v (gensym "V")))
    `(let* ((,s ,(first args)) (,d (x86-daz ,from ,s))
            ;; the mode's code: RM is a variable here, which core's primitives read as a code, not a keyword
            (,rm ,(cond (trunc 2) (er (position er *rounding-modes*)) (t '(x86-rc mxcsr))))
            (,v (fcvt-to-int ,from ,rm ,d ,(- lo 1) ,(+ hi 1))))
       ,@(unless er `((setq fpx (logior fpx (x86-mxcsr-flags (fflags fcvt-to-int ,from ,rm ,d ,lo ,hi))))))
       (if (or (fnan-p ,from ,d) (< ,v ,lo) (> ,v ,hi))
           ,(if signed (ash 1 (- w 1)) (- (ash 1 w) 1))
           (wrap ,w ,v)))))

;; CMPPS's predicates (the page's CASE (COMPARISON PREDICATE) OF 0: OP3 := EQ_OQ; ... 31: OP5 := TRUE_US),
;; by imm8 (OP3: its bits 2-0, OP5: 4-0): a relation, then O or U, what it gives for unordered
;; operands (UNORD and TRUE give true, ORD and FALSE false), then Q or S, whether a QNaN signals
;; invalid (Vol. 2A, Table 3-1, "Comparison Predicate for CMPPD and CMPPS Instructions")
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *x86-cmp-predicates*
    '(eq_oq lt_os le_os unord_q neq_uq nlt_us nle_us ord_q eq_uq nge_us ngt_us false_oq neq_oq ge_os gt_os true_uq
      eq_os lt_oq le_oq unord_s neq_us nlt_uq nle_uq ord_s eq_us nge_uq ngt_uq false_os neq_os ge_oq gt_oq true_us))

  (defun x86-cmp-truth (name)
    "the predicate NAME's results for unordered, less, equal, greater operands
     (bits 0-3) and whether it signals on a QNaN (bit 4)"
    (let* ((s (symbol-name name))
           (us (position #\_ s :from-end t))
           (rel (subseq s 0 us))
           (tail (subseq s (1+ us)))
           (unord (cond ((string= rel "UNORD") 1) ((string= rel "ORD") 0) ((char= (char tail 0) #\U) 1) (t 0)))
           (sig (if (char= (char tail (1- (length tail))) #\S) 1 0))
           ;; less, equal, greater
           (r (cond ((string= rel "EQ") '(0 1 0)) ((string= rel "NEQ") '(1 0 1))
                    ((string= rel "LT") '(1 0 0)) ((string= rel "NLT") '(0 1 1))
                    ((string= rel "LE") '(1 1 0)) ((string= rel "NLE") '(0 0 1))
                    ((string= rel "GT") '(0 0 1)) ((string= rel "NGT") '(1 1 0))
                    ((string= rel "GE") '(0 1 1)) ((string= rel "NGE") '(1 0 0))
                    ((string= rel "TRUE") '(1 1 1)) ((string= rel "FALSE") '(0 0 0))
                    ((member rel '("UNORD") :test #'string=) '(0 0 0))
                    ((member rel '("ORD") :test #'string=) '(1 1 1))
                    (t (error "the predicate ~S" name)))))
      (logior unord (ash (first r) 1) (ash (second r) 2) (ash (third r) 3) (ash sig 4))))

  (defun x86-cmp-truth-table ()
    "the packed truth table of *X86-CMP-PREDICATES*: predicate k's four truth bits (unordered, less,
     equal, greater) at bit 4k"
    (loop for p in *x86-cmp-predicates* for k from 0
          sum (ash (logand (x86-cmp-truth p) 15) (* 4 k))))

  (defun x86-fp-cmp-reset-form (fmt pred a b)
    "x86's reset-MXCSR comparison predicate PRED of A and B in format FMT (X86-FP-CMP): 1 or 0"
    `(bit-at ,(x86-cmp-truth-table)
             (+ (* ,pred 4)
                (if (= (funord ,fmt ,a ,b) 1) 0
                    (if (= (flt ,fmt ,a ,b) 1) 1
                        (if (= (feq ,fmt ,a ,b) 1) 2 3))))))

  (defun x86-fp-cmp-imm (op)
    "the 3-bit CMPPS/CMPPD imm8 predicate for comparison OP (flt fle feq funord), or nil"
    (let ((nibble (case op (flt #b0010) (fle #b0110) (feq #b0100) (funord #b0001))))
      (and nibble
           (loop for k from 0 below 8
                 when (= (ldb (byte 4 (* 4 k)) (x86-cmp-truth-table)) nibble) return k))))

  (defun x86-fp-round-imm (rm)
    "rounding mode RM (keyword or core code) as ROUND*/VROUND*'s imm8 (SAE=1, MXCSR=0, RC in bits 1:0), or nil"
    (case rm ((:rne 0) 8) ((:rdn 4) 9) ((:rup 3) 10) ((:rtz 2) 11) (t nil)))

  (defun x86-fp-round-reset-form (fmt control a)
    "x86's reset-MXCSR roundToIntegral of A in format FMT under imm8 CONTROL (X86-FP-ROUND):
     a NaN quieted, else fround-int in imm8[2:0] via #x2340 (0..3 -> :rne/:rdn/:rup/:rtz, 4..7 -> :rne)"
    `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
         (fround-int ,fmt (bit-field #x2340 (* 4 (bit-field ,control 0 3)) 4) ,a))))

(defmacro x86-fp-order (fmt a b)
  "0 unordered, 1 A < B, 2 A = B, 3 A > B: core's quiet comparisons"
  `(cond ((= (funord ,fmt ,a ,b) 1) 0) ((= (flt ,fmt ,a ,b) 1) 1) ((= (feq ,fmt ,a ,b) 1) 2) (t 3)))

(defmacro x86-fp-cmp (fmt pred args)
  "CMPSD's 'DEST[63:0] OP3 SRC[63:0]', the predicate PRED (0..31) of
   *x86-cmp-predicates* on the sources ARGS (as DAZ reads them): 1 or 0;
   invalid for an SNaN, or a QNaN under a signaling predicate (the pages'
   SIMD Floating-Point Exceptions: 'Invalid if SNaN operand and invalid if
   QNaN and predicate as listed in Table 3-8'), else denormal"
  (let ((truth (x86-cmp-truth-table))
        (signals (loop for p in *x86-cmp-predicates* for k from 0
                       sum (ash (bit-at (x86-cmp-truth p) 4) k)))
        (s1 (gensym "S")) (s2 (gensym "S")) (o (gensym "O")) (p (gensym "P")) (f (gensym "F")))
    `(let* ((,s1 ,(first args)) (,s2 ,(second args)) (,p ,pred)
            (,o (x86-fp-order ,fmt (x86-daz ,fmt ,s1) (x86-daz ,fmt ,s2)))
            (,f (if (or (fsnan-p ,fmt ,s1) (fsnan-p ,fmt ,s2) (and (= ,o 0) (= (bit-at ,signals ,p) 1)))
                    +fflag-invalid+ 0)))
       (setq fpx (logior fpx (x86-mxcsr-flags ,f) (x86-de ,fmt ,f ,s1 ,s2)))
       (bit-at ,truth (+ (* ,p 4) ,o)))))

(defmacro x86-fp-compare (fmt kind args)
  "COMISD's OrderedCompare(DEST[63:0], SRC[63:0]) (KIND :signaling) and
   UCOMISD's UnorderedCompare (:quiet) of ARGS as DAZ reads them: 0
   unordered, 1 greater, 2 less, 3 equal; invalid for an SNaN (COMISD: any
   NaN, 'COMISD signals an invalid operation exception if a source operand
   is either a QNaN or SNaN'), else denormal"
  (let ((s1 (gensym "S")) (s2 (gensym "S")) (o (gensym "O")) (f (gensym "F")))
    `(let* ((,s1 ,(first args)) (,s2 ,(second args))
            (,o (x86-fp-order ,fmt (x86-daz ,fmt ,s1) (x86-daz ,fmt ,s2)))
            (,f (if ,(if (eq kind :signaling)
                         `(= ,o 0)
                         `(or (fsnan-p ,fmt ,s1) (fsnan-p ,fmt ,s2)))
                    +fflag-invalid+ 0)))
       (setq fpx (logior fpx (x86-mxcsr-flags ,f) (x86-de ,fmt ,f ,s1 ,s2)))
       (case ,o (0 0) (1 2) (2 3) (t 1)))))

(defmacro x86-fp-round (fmt control args)
  "ROUNDSD's RoundToInteger(SRC[63:0], ROUND_CONTROL) of the source (ARGS:
   one): core's fround-int in the mode CONTROL (imm8) says, bits 1-0 as
   MXCSR.RC, or MXCSR.RC's own when bit 2 is set; a NaN source quieted;
   invalid for an SNaN, precision unless bit 3 suppresses it (the page's
   Description and SIMD Floating-Point Exceptions)"
  (let ((s (gensym "S")) (d (gensym "D")) (c (gensym "C")) (rm (gensym "RM")))
    `(let* ((,s ,(first args)) (,d (x86-daz ,fmt ,s)) (,c ,control)
            (,rm (if (= (bit-at ,c 2) 1) (x86-rc mxcsr) (x86-rc-code (bit-field ,c 0 2)))))
       (setq fpx (logior fpx (x86-mxcsr-flags (logand (fflags fround-int ,fmt ,rm ,d)
                                                      (if (= (bit-at ,c 3) 1) ,(lognot +fflag-inexact+) -1)))))
       (if (fnan-p ,fmt ,s) (fquiet ,fmt ,s) (fround-int ,fmt ,rm ,d)))))
;; the approximations of RCPSS/RCPPS and RSQRTSS/RSQRTPS ([SDM] Vol. 2B, RCPSS and RSQRTSS: 'APPROXIMATE(1/x)',
;; 'APPROXIMATE(1/SQRT(x))', relative error at most 1.5 * 2^-12; their tables of special cases): a
;; denormal source is read as a zero of its sign, a zero gives the infinity of its sign, an infinity the
;; zero of its sign (RSQRT of -inf, like every negative source but -0, the QNaN indefinite), a NaN source
;; is quieted; a result in the denormal range is the zero of the source's sign (RCPSS: 'tiny results are
;; always flushed to 0.0'). MXCSR is neither read nor written. The value here is the exact quotient
;; rounded once (through binary64: well within the error the pages allow); a CPU's own approximation
;; (Intel's and AMD's tables differ) may differ from it in the low bits
(defmacro x86-fp-rcp (fmt a)
  (let ((x (gensym "X")))
    (if (eq fmt :f64)
        `(let ((,x ,a))
           (cond ((fnan-p :f64 ,x) (fquiet :f64 ,x))
                 ((fzero-p :f64 ,x) (logior #x7FF0000000000000 (logand ,x #x8000000000000000)))
                 ((finf-p :f64 ,x) (logand ,x #x8000000000000000))
                 (t (fdiv :f64 :rne #x3FF0000000000000 ,x))))
        `(let ((,x ,a))
           (cond ((fnan-p :f32 ,x) (fquiet :f32 ,x))
                 ((or (fzero-p :f32 ,x) (fsubnormal-p :f32 ,x)) (logior #x7F800000 (logand ,x #x80000000)))
                 ((finf-p :f32 ,x) (logand ,x #x80000000))
                 (t (let ((r (fcvt :f32 :f64 :rne (fdiv :f64 :rne #x3FF0000000000000 (fcvt :f64 :f32 :rne ,x)))))
                      (if (fsubnormal-p :f32 r) (logand ,x #x80000000) r))))))))

(defmacro x86-fp-rsqrt (fmt a)
  (let ((x (gensym "X")))
    (if (eq fmt :f64)
        `(let ((,x ,a))
           (cond ((fnan-p :f64 ,x) (fquiet :f64 ,x))
                 ((fzero-p :f64 ,x) (logior #x7FF0000000000000 (logand ,x #x8000000000000000)))
                 ((= (fsign :f64 ,x) 1) #xFFF8000000000000)
                 ((finf-p :f64 ,x) 0)
                 (t (fdiv :f64 :rne #x3FF0000000000000 (fsqrt :f64 :rne ,x)))))
        `(let ((,x ,a))
           (cond ((fnan-p :f32 ,x) (fquiet :f32 ,x))
                 ((or (fzero-p :f32 ,x) (fsubnormal-p :f32 ,x)) (logior #x7F800000 (logand ,x #x80000000)))
                 ((= (fsign :f32 ,x) 1) #xFFC00000)
                 ((finf-p :f32 ,x) 0)
                 (t (fcvt :f32 :f64 :rne
                          (fdiv :f64 :rne #x3FF0000000000000 (fsqrt :f64 :rne (fcvt :f64 :f32 :rne ,x))))))))))

;; AVX512-BF16 / AVX-NE-CONVERT ([SDM] Vol. 2C, VCVTNEPS2BF16, VCVTNE2PS2BF16, VDPBF16PS):
;; MXCSR is neither consulted nor updated; denormals are flushed to signed zero, rounding is RNE.
(defun x86-fp32-to-bf16 (x)
  "convert_fp32_to_bfloat16: FP32 bits -> BF16 bits (RNE, DAZ/FTZ, MXCSR untouched)"
  (declare (type u64 x))
  (let ((v (wrap 32 x)) (exp (bit-field x 23 8)) (frac (bit-field x 0 23)))
    (declare (type u64 v exp frac))
    (cond ((= exp 0) (logand (ash v -16) #x8000))
          ((= exp #xFF) (if (= frac 0) (bit-field v 16 16) (logior (bit-field v 16 16) #x0040)))
          (t (bit-field (wrap 32 (+ v #x7FFF (bit-at v 16))) 16 16)))))

;; [SDM] Table 5-4. Each FMA propagates its first NaN, so the low
;; pair takes precedence over the high pair, then the accumulator.
(defmacro x86-bf16-fma (a b c)
  (x86-fp-fma-exact-form :rne a b c :f32))

(defun x86-dpbf16ps (acc a b)
  "one lane of VDPBF16PS: ACC + a.hi*b.hi + a.lo*b.lo (FP32 FMA, DAZ in, FTZ out, RNE, MXCSR untouched)"
  (declare (type u64 acc a b))
  (let* ((a1 (ash (bit-field a 16 16) 16)) (b1 (ash (bit-field b 16 16) 16))
         (a0 (ash (bit-field a 0 16) 16))  (b0 (ash (bit-field b 0 16) 16))
         (c0 (if (fsubnormal-p :f32 acc) (logand acc #x80000000) (wrap 32 acc)))
         (x1 (if (fsubnormal-p :f32 a1) (logand a1 #x80000000) a1))
         (y1 (if (fsubnormal-p :f32 b1) (logand b1 #x80000000) b1))
         (r1 (x86-bf16-fma x1 y1 c0))
         (c1 (if (fsubnormal-p :f32 r1) (logand r1 #x80000000) r1))
         (x0 (if (fsubnormal-p :f32 a0) (logand a0 #x80000000) a0))
         (y0 (if (fsubnormal-p :f32 b0) (logand b0 #x80000000) b0))
         (r2 (x86-bf16-fma x0 y0 c1)))
    (if (fsubnormal-p :f32 r2) (logand r2 #x80000000) r2)))

;; AVX-512 VRNDSCALE{PD,PS,PH}, VREDUCE{PD,PS,PH}, VGETEXP{PD,PS}, VGETMANT{PD,PS,PH}, VSCALEF{PD,PS,SD,SS},
;; VFIXUPIMMPD ([SDM] Vol. 2C).
(defmacro x86-fp-rndscale (fmt imm8 a)
  "RoundToInteger{DP,SP,FP16}(A, IMM8): 2^(-M) * round(2^M * A) with M = imm8[7:4], rounding from imm8[2:0]/MXCSR"
  (let* ((s (gensym "S")) (d (gensym "D")) (c (gensym "C")) (m (gensym "M"))
         (rm (gensym "RM")) (r (gensym "R")) (rexp (gensym "REXP"))
         (eb (ecase fmt (:f16 5) (:f32 8) (:f64 11)))
         (fb (ecase fmt (:f16 10) (:f32 23) (:f64 52)))
         (bias (ecase fmt (:f16 15) (:f32 127) (:f64 1023)))
         (daz-form (if (eq fmt :f16) s `(x86-daz ,fmt ,s)))
         (compute (if (eq fmt :f16)
                      `(let* ((x64 (fcvt :f64 :f16 :rne ,d))
                              (up (fmul :f64 :rne x64 (ash (+ 1023 ,m) 52)))
                              (ri (fround-int :f64 ,rm up))
                              (dn (fmul :f64 :rne ri (ash (- 1023 ,m) 52))))
                         (fcvt :f16 :f64 :rne dn))
                      `(let ((,rexp (bit-field ,d ,fb ,eb)))
                         (if (>= ,rexp (- (+ ,bias ,fb) ,m))
                             ,d
                             (let* ((up (fmul ,fmt :rne ,d (ash (+ ,bias ,m) ,fb)))
                                    (ri (fround-int ,fmt ,rm up)))
                               (fmul ,fmt :rne ri (ash (- ,bias ,m) ,fb))))))))
    `(let* ((,s ,a) (,c ,imm8) (,m (bit-field ,c 4 4))
            (,rm (if (= (bit-at ,c 2) 1) (x86-rc mxcsr) (x86-rc-code (bit-field ,c 0 2))))
            (,d ,daz-form)
            (,r (cond ((fnan-p ,fmt ,s) (fquiet ,fmt ,s))
                      ((or (fzero-p ,fmt ,d) (finf-p ,fmt ,d)) ,d)
                      (t ,compute))))
       (setq fpx (logior fpx
                         (if (fsnan-p ,fmt ,s) 1 0)
                         ,(if (eq fmt :f16) 0 `(x86-de ,fmt 0 ,s))
                         (if (and (= (bit-at ,c 3) 0) (not (fnan-p ,fmt ,s))
                                  (not (finf-p ,fmt ,d)) (/= ,r ,d))
                             32 0)))
       ,r)))

(defmacro x86-fp-reduce (fmt imm8 a)
  "ReduceArgument{DP,SP,FP16}(A, IMM8): A - 2^(-M) * round(2^M * A) ([SDM] Vol. 2C Table 5-27)"
  (let* ((s (gensym "S")) (d (gensym "D")) (c (gensym "C")) (rm (gensym "RM"))
         (tval (gensym "T")) (r (gensym "R"))
         (sign-mask (ecase fmt (:f16 #x8000) (:f32 #x80000000) (:f64 #x8000000000000000)))
         (daz-form (if (eq fmt :f16) s `(x86-daz ,fmt ,s))))
    `(let* ((,s ,a) (,c ,imm8)
            (,rm (if (= (bit-at ,c 2) 1) (x86-rc mxcsr) (x86-rc-code (bit-field ,c 0 2))))
            (,d ,daz-form))
       (cond ((fnan-p ,fmt ,s)
              (when (fsnan-p ,fmt ,s) (setq fpx (logior fpx 1)))
              (fquiet ,fmt ,s))
             ((finf-p ,fmt ,d) 0)
             ((fzero-p ,fmt ,d) (if (= ,rm 4) ,sign-mask 0))
             (t (let* ((,tval (x86-fp-rndscale ,fmt (logior ,c 8) ,d))
                       (,r (fsub ,fmt ,rm ,d ,tval)))
                  (when (and (= (bit-at ,c 3) 0) (/= (fflags fsub ,fmt ,rm ,d ,tval) 0))
                    (setq fpx (logior fpx (x86-mxcsr-flags (fflags fsub ,fmt ,rm ,d ,tval)))))
                  ,r))))))

(defmacro x86-fp-getexp (fmt a)
  "ConvertExp{DP,SP}FP(A) (VGETEXPPD/PS): biased exponent as float, -inf for 0, +inf for ±inf"
  (let* ((s (gensym "S")) (d (gensym "D")) (exp (gensym "EXP")) (frac (gensym "FRAC")) (ue (gensym "UE"))
         (eb (ecase fmt (:f32 8) (:f64 11)))
         (fb (ecase fmt (:f32 23) (:f64 52)))
         (bias (ecase fmt (:f32 127) (:f64 1023)))
         (pos-inf (ecase fmt (:f32 #x7F800000) (:f64 #x7FF0000000000000)))
         (neg-inf (ecase fmt (:f32 #xFF800000) (:f64 #xFFF0000000000000))))
    `(let* ((,s ,a) (,d (x86-daz ,fmt ,s))
            (,exp (bit-field ,d ,fb ,eb))
            (,frac (bit-field ,d 0 ,fb)))
       (cond ((fnan-p ,fmt ,s)
              (when (fsnan-p ,fmt ,s) (setq fpx (logior fpx 1)))
              (fquiet ,fmt ,s))
             ((finf-p ,fmt ,d) ,pos-inf)
             ((fzero-p ,fmt ,d) ,neg-inf)
             ((= ,exp 0)
              (setq fpx (logior fpx 2))
              (let ((,ue (- 1 ,bias)) (f ,frac))
                (declare (type s32 ,ue) (type u64 f))
                (dotimes (k ,fb)
                  (when (= (bit-at f ,(- fb 1)) 0)
                    (setq f (ash f 1) ,ue (- ,ue 1))))
                (int-to-f ,fmt :rne (- ,ue 1))))
             (t (int-to-f ,fmt :rne (- ,exp ,bias)))))))

(defmacro x86-fp-getmant (fmt imm8 a)
  "getmant_fp{16,32,64}(A, imm8[3:2], imm8[1:0]) (VGETMANTPD/PS/PH)"
  (let* ((s (gensym "S")) (d (gensym "D")) (sc (gensym "SC")) (ni (gensym "NI"))
         (sgn (gensym "SGN")) (exp (gensym "EXP")) (frac (gensym "FRAC")) (dsgn (gensym "DSGN"))
         (eb (ecase fmt (:f16 5) (:f32 8) (:f64 11)))
         (fb (ecase fmt (:f16 10) (:f32 23) (:f64 52)))
         (bias (ecase fmt (:f16 15) (:f32 127) (:f64 1023)))
         (pos-one (ecase fmt (:f16 #x3C00) (:f32 #x3F800000) (:f64 #x3FF0000000000000)))
         (neg-one (ecase fmt (:f16 #xBC00) (:f32 #xBF800000) (:f64 #xBFF0000000000000)))
         (qnan-indef (ecase fmt (:f16 #xFE00) (:f32 #xFFC00000) (:f64 #xFFF8000000000000)))
         (daz-form (if (eq fmt :f16) s `(x86-daz ,fmt ,s))))
    `(let* ((,s ,a) (,sc (bit-field ,imm8 2 2)) (,ni (bit-field ,imm8 0 2))
            (,d ,daz-form)
            (,sgn (fsign ,fmt ,s))
            (,dsgn (if (= (bit-at ,sc 0) 1) 0 ,sgn))
            (,exp (bit-field ,d ,fb ,eb))
            (,frac (bit-field ,d 0 ,fb)))
       (cond ((fnan-p ,fmt ,s)
              (when (fsnan-p ,fmt ,s) (setq fpx (logior fpx 1)))
              (fquiet ,fmt ,s))
             ((and (= ,sgn 0) (or (fzero-p ,fmt ,d) (finf-p ,fmt ,d))) ,pos-one)
             ((and (= ,sgn 1) (fzero-p ,fmt ,d)) (if (= (bit-at ,sc 0) 1) ,pos-one ,neg-one))
             ((and (= ,sgn 1) (= (bit-at ,sc 1) 1))
              (setq fpx (logior fpx 1))
              ,qnan-indef)
             ((and (= ,sgn 1) (finf-p ,fmt ,d)) (if (= (bit-at ,sc 0) 1) ,pos-one ,neg-one))
             (t (let ((e ,exp) (f ,frac))
                  (declare (type s64 e) (type u64 f))
                  (when (= e 0)
                    ,(if (eq fmt :f16) nil `(setq fpx (logior fpx 2)))
                    (setq e 1)
                    (dotimes (k ,fb)
                      (when (= (bit-at f ,(- fb 1)) 0)
                        (setq f (ash f 1) e (- e 1))))
                    (setq f (wrap ,fb (ash f 1)) e (- e 1)))
                  (let* ((ue (- e ,bias))
                         (de (case ,ni
                               (0 ,bias)
                               (1 (if (= (logand ue 1) 1) ,(- bias 1) ,bias))
                               (2 ,(- bias 1))
                               (otherwise (if (= (bit-at f ,(- fb 1)) 1) ,(- bias 1) ,bias)))))
                    (logior (ash ,dsgn ,(+ eb fb)) (ash de ,fb) f))))))))

(defmacro x86-fp-scalef (fmt a b &key er)
  "SCALE(A, B) = A * 2^floor(B) ([SDM] Vol. 2C Table 5-37, VSCALEF{PD,PS,SD,SS})"
  (let* ((x (gensym "X")) (y (gensym "Y")) (dx (gensym "DX")) (dy (gensym "DY"))
         (rm (or er '(x86-rc mxcsr))) (sgn (gensym "SGN")) (exp (gensym "EXP")) (frac (gensym "FRAC"))
         (eb (ecase fmt (:f32 8) (:f64 11)))
         (fb (ecase fmt (:f32 23) (:f64 52)))
         (bias (ecase fmt (:f32 127) (:f64 1023)))
         (pos-inf (ecase fmt (:f32 #x7F800000) (:f64 #x7FF0000000000000)))
         (sign-mask (ecase fmt (:f32 #x80000000) (:f64 #x8000000000000000)))
         (qnan-indef (ecase fmt (:f32 #xFFC00000) (:f64 #xFFF8000000000000)))
         (klo (ecase fmt (:f32 -1024) (:f64 -4096)))
         (khi (ecase fmt (:f32 1024) (:f64 4096))))
    `(let* ((,x ,a) (,y ,b)
            (,dx (x86-daz ,fmt ,x)) (,dy (x86-daz ,fmt ,y))
            (,sgn (logand ,dx ,sign-mask)))
       (cond ((fsnan-p ,fmt ,x)
              ,(unless er '(setq fpx (logior fpx 1)))
              (fquiet ,fmt ,x))
             ((fnan-p ,fmt ,x)
              (cond ((fsnan-p ,fmt ,y) ,(unless er '(setq fpx (logior fpx 1))) (fquiet ,fmt ,x))
                    ((finf-p ,fmt ,y) (if (= (fsign ,fmt ,y) 0) ,pos-inf 0))
                    (t (fquiet ,fmt ,x))))
             ((fnan-p ,fmt ,y)
              ,(unless er `(when (fsnan-p ,fmt ,y) (setq fpx (logior fpx 1))))
              (fquiet ,fmt ,y))
             ((finf-p ,fmt ,dx)
              (if (and (finf-p ,fmt ,dy) (= (fsign ,fmt ,dy) 1))
                  (progn ,(unless er '(setq fpx (logior fpx 1))) ,qnan-indef)
                  ,dx))
             ((fzero-p ,fmt ,dx)
              (if (and (finf-p ,fmt ,dy) (= (fsign ,fmt ,dy) 0))
                  (progn ,(unless er '(setq fpx (logior fpx 1))) ,qnan-indef)
                  ,dx))
             ((finf-p ,fmt ,dy)
              (if (= (fsign ,fmt ,dy) 0) (logior ,pos-inf ,sgn) ,sgn))
             (t (let* ((,exp (bit-field ,dx ,fb ,eb))
                       (,frac (bit-field ,dx 0 ,fb))
                       (sig (if (= ,exp 0) ,frac (logior (ash 1 ,fb) ,frac)))
                       (be (if (= ,exp 0) (- 1 ,bias ,fb) (- ,exp ,bias ,fb)))
                       (k (fcvt-to-int ,fmt :rdn (fround-int ,fmt :rdn ,dy) ,klo ,khi))
                       (ne (+ be k))
                       (f (fflags fround-parts ,fmt ,rm (fsign ,fmt ,dx) ne sig))
                       (r (fround-parts ,fmt ,rm (fsign ,fmt ,dx) ne sig)))
                  ;; VSCALEF suppresses denormal-operand exceptions for the exponent.
                  ,(unless er `(setq fpx (logior fpx (x86-mxcsr-flags f) (x86-de ,fmt f ,x))))
                  (x86-fp-ftz ,fmt r ,er)
                  r))))))

(defmacro x86-fp-fixupimm (fmt dest src1 tbl imm8)
  "FIXUPIMM_DP(DEST, SRC1, TBL, IMM8) (VFIXUPIMMPD, [SDM] Vol. 2C)"
  (declare (ignore fmt))
  (let ((d (gensym "D")) (s (gensym "S")) (ts (gensym "TS")) (tb (gensym "TB"))
        (im (gensym "IM")) (tok (gensym "TOK")) (resp (gensym "RESP")))
    `(let* ((,d ,dest) (,s ,src1) (,tb ,tbl) (,im ,imm8)
            (,ts (if (and (= (bit-field ,s 52 11) 0) (= (bit-at mxcsr 6) 1)) 0 ,s))
            (,tok (cond ((fsnan-p :f64 ,ts) 1)
                        ((fnan-p :f64 ,ts) 0)
                        ((fzero-p :f64 ,ts) 2)
                        ((= ,ts #x3FF0000000000000) 3)
                        ((and (finf-p :f64 ,ts) (= (fsign :f64 ,ts) 1)) 4)
                        ((finf-p :f64 ,ts) 5)
                        ((= (fsign :f64 ,ts) 1) 6)
                        (t 7)))
            (,resp (bit-field ,tb (* 4 ,tok) 4)))
       (when (and (= ,tok 2) (= (bit-at ,im 0) 1)) (setq fpx (logior fpx 4)))
       (when (and (= ,tok 2) (= (bit-at ,im 1) 1)) (setq fpx (logior fpx 1)))
       (when (and (= ,tok 3) (= (bit-at ,im 2) 1)) (setq fpx (logior fpx 4)))
       (when (and (= ,tok 3) (= (bit-at ,im 3) 1)) (setq fpx (logior fpx 1)))
       (when (and (= ,tok 1) (= (bit-at ,im 4) 1)) (setq fpx (logior fpx 1)))
       (when (and (= ,tok 4) (= (bit-at ,im 5) 1)) (setq fpx (logior fpx 1)))
       (when (and (= ,tok 6) (= (bit-at ,im 6) 1)) (setq fpx (logior fpx 1)))
       (when (and (= ,tok 5) (= (bit-at ,im 7) 1)) (setq fpx (logior fpx 1)))
       (case ,resp
         (0 ,d)
         (1 ,ts)
         ;; QNaN(TS) forces the exponent and quiet bit even for a finite TS.
         (2 (logior #x7FF8000000000000 ,ts))
         (3 #xFFF8000000000000)
         (4 #xFFF0000000000000)
         (5 #x7FF0000000000000)
         (6 (if (= (fsign :f64 ,ts) 1) #xFFF0000000000000 #x7FF0000000000000))
         (7 #x8000000000000000)
         (8 0)
         (9 #xBFF0000000000000)
         (10 #x3FF0000000000000)
         (11 #x3FE0000000000000)
         (12 #x4056800000000000)
         (13 #x3FF921FB54442D18)
         (14 #x7FEFFFFFFFFFFFFF)
         (otherwise #xFFEFFFFFFFFFFFFF)))))
