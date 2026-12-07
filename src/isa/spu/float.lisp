;;;; float.lisp - SPU single and double precision, conversions, the FPSCR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lane values are float bit patterns; the arithmetic is the kit's IEEE
;;;; primitives (src/core/float.lisp, docs/float.md) with the SPU's rules
;;;; written around them ([SPUISA] section 9, p. 195-201).
;;;;
;;;; Single precision is not IEEE (9.1, p. 195-196): exponent 255 is an
;;;; ordinary exponent (no infinities or NaNs, up to Smax = (2 - 2^-23) *
;;;; 2^128), a denormal operand is zero, a result below Smin = 2^-126 is +0,
;;;; every result is truncated, a zero result is +0 and an overflow saturates
;;;; to Smax. Every such value is a double, exactly (`spu-wide`); the
;;;; operation runs in double precision rounded toward zero, and the double
;;;; is truncated to 24 bits (`spu-narrow`). Two truncations in a row are one
;;;; truncation, so that is the exact result truncated: products and sums of
;;;; such values never come near the double's range limits.
;;;;
;;;; Double precision is IEEE 754 (9.2, p. 197-199) with the rounding mode
;;;; of each slice from the FPSCR; the Cell's SPU reads a denormal operand
;;;; as a zero of its sign (fdaz) and gives the default NaN for any NaN
;;;; result, as the primitives do. Results may be denormal. An hle build
;;;; leaves the double-precision flags out, as it does the single-precision
;;;; ones (docs/design.md, the HLE row); the rounding modes are state in
;;;; every build.
;;;;
;;;; The FPSCR (9.3, p. 200-201) records, per slice, the single-precision
;;;; OVF UNF DIFF and DBZ, and the double-precision OVF UNF INX INV NAN
;;;; DENORM (Tables 9-2 and 9-5); underflow is tininess before rounding and
;;;; inexact (9.2.2).

(in-package :isa.spu)

;;; ---- the FPSCR -----------------------------------------------------------------

;; the rounding mode of double lane i: FPSCR bits 20:21 (lane-be 0) and 22:23
;; (lane-be 1), 0 nearest even, 1 toward zero, 2 toward +inf, 3 toward -inf; as
;; a primitive's mode (:rne :rna :rtz :rup :rdn count from 0). The two fields
;; read as one, bits 104-107 of the 128-bit FPSCR, so that instruction
;; selection can take them as one seed (src/isel/spux86.lisp)
(defmacro dp-rm (i)
  `(let ((rn (bit-field (bit-field (reg fpscr) 104 4) (if (= ,i 0) 2 0) 2)))
     (if (= rn 0) 0 (+ rn 1))))

;; the FPSCR bits that exist (the rest read as 0)
(defconstant +spu-fpscr-mask+ #x00000F0700003F0700003F0700000F07)

;; or bits into FPSCR word w (word 0 the most significant)
(defmacro fpscr-set (w bits)
  `(set-reg fpscr (logior (reg fpscr) (ash ,bits (* 32 (- 3 ,w))))))

;; single-precision flags of slice k: the low bits of word k
(defconstant +s-ovf+ 4) (defconstant +s-unf+ 2) (defconstant +s-diff+ 1)
;; or a vector of the single-precision flags (OVF UNF DIFF, DBZ) into the
;; FPSCR, word for word. An hle build leaves them out (docs/design.md, the HLE
;; and LLE row: float flags no game reads; Liz's choice for the SPU), so its
;; interpreter and its recompiled code compute only the values; an lle build
;; and a load with no build model keep them
(defmacro fpscr-or (bits)
  (if (build-has :hle) nil `(set-reg fpscr (logior (reg fpscr) ,bits))))
;; FORM, after or-ing double-precision flags BITS into FPSCR word w (slice w - 1's); an hle build
;; leaves the flags out as it does the single-precision ones (FPSCR-OR), FORM alone, and the
;; rounding modes stay state in every build
(defmacro with-dflags (w bits form)
  (if (build-has :hle) form `(progn (fpscr-set ,w ,bits) ,form)))
;; double-precision flags of slice i: word 1 + i, bits 50:55 (MSB-0) of slice 0
(defconstant +d-ovf+ #x2000) (defconstant +d-unf+ #x1000) (defconstant +d-inx+ #x800)
(defconstant +d-inv+ #x400) (defconstant +d-nan+ #x200) (defconstant +d-denorm+ #x100)

;; the double flags of an IEEE `fflags` mask
(defmacro d-flags (f)
  `(let ((f ,f))
     (logior (if (/= (logand f +fflag-overflow+) 0) +d-ovf+ 0)
             (if (/= (logand f +fflag-underflow+) 0) +d-unf+ 0)
             (if (/= (logand f +fflag-inexact+) 0) +d-inx+ 0)
             (if (/= (logand f +fflag-invalid+) 0) +d-inv+ 0))))

;;; ---- single precision (extended range) -----------------------------------------

;; the value of the SPU single x as a double: exact; a denormal reads as zero.
;; A macro, so that instruction selection reads the double it builds (its
;; fraction's low 29 bits 0, its exponent within the single's range):
;; src/isel/fexact.lisp's exact cases rest on that
(defmacro spu-wide (x)
  (if (symbolp x)
      `(if (= (bit-field ,x 23 8) 0)
           (ash (bit-at ,x 31) 63)
           (logior (ash (bit-at ,x 31) 63) (ash (+ (bit-field ,x 23 8) 896) 52) (ash (bit-field ,x 0 23) 29)))
      (let ((v (gensym "X"))) `(let ((,v ,x)) (spu-wide ,v)))))

(defconstant +smax-d+ #x47FFFFFFE0000000)   ; Smax as a double
(defconstant +smin-d+ #x3810000000000000)   ; Smin = 2^-126

;; DIFF's operand condition (9.1, p. 196): a maximal exponent, or a denormal
(defmacro spu-sdiff-p (x)
  `(let ((e (bit-field ,x 23 8))) (or (= e 255) (and (= e 0) (/= (bit-field ,x 0 23) 0)))))

;; the double d (finite), the result of an operation rounded toward zero,
;; as an SPU single: truncated, below Smin +0, above Smax Smax with its sign
;; (a macro, as spu-wide, so that instruction selection reads it)
(defmacro spu-narrow (d)
  (if (symbolp d)
      `(cond ((or (fzero-p :f64 (fabs :f64 ,d)) (= (flt :f64 (fabs :f64 ,d) +smin-d+) 1)) 0)
             ((= (flt :f64 +smax-d+ (fabs :f64 ,d)) 1) (logior (ash (fsign :f64 ,d) 31) #x7FFFFFFF))
             (t (logior (ash (fsign :f64 ,d) 31) (ash (- (bit-field ,d 52 11) 896) 23) (bit-field ,d 29 23))))
      (let ((v (gensym "D"))) `(let ((,v ,d)) (spu-narrow ,v)))))

;; the slice's flags of that narrowing (inexact true when d was not exact):
;; OVF when the exact result exceeds Smax, UNF when it is nonzero below
;; Smin, DIFF with them and for a result with exponent 255 (9.1, p. 196)
(defmacro spu-narrow-flags (d inexact)
  (let* ((dv (gensym "D")) (m (gensym "M"))
         (ovf (cond ((or (null inexact) (eql inexact 0)) `(= (flt :f64 +smax-d+ ,m) 1))
                    ((or (eq inexact t) (eql inexact 1)) `(or (= (flt :f64 +smax-d+ ,m) 1) (= ,m +smax-d+)))
                    ((symbolp inexact) `(or (= (flt :f64 +smax-d+ ,m) 1) (and (= ,m +smax-d+) (/= ,inexact 0))))
                    (t `(or (= (flt :f64 +smax-d+ ,m) 1) (and (= ,m +smax-d+) ,inexact))))))
    `(let* ((,dv ,d) (,m (fabs :f64 ,dv)))
       (cond ((fzero-p :f64 ,m) 0)
             ((= (flt :f64 ,m +smin-d+) 1) (logior +s-unf+ +s-diff+))
             (,ovf (logior +s-ovf+ +s-diff+))
             ((= (bit-field ,m 52 11) 1151) +s-diff+)
             (t 0)))))

;; one lane of an extended-range operation: (op :f64 :rtz x...) on the
;; widened lanes (those at the positions in neg negated), narrowed
(defmacro spu-sp (op neg &rest xs)
  `(spu-narrow (,op :f64 :rtz ,@(loop for x in xs for i from 0
                                      collect (if (member i neg) `(fneg :f64 (spu-wide ,x)) `(spu-wide ,x))))))

;; its flags (Table 9-2): DIFF for an operand with exponent 255 or a
;; denormal, then the narrowing's
(defmacro spu-sp-flags (op neg &rest xs)
  (let ((ws (loop for x in xs for i from 0
                  collect (if (member i neg) `(fneg :f64 (spu-wide ,x)) `(spu-wide ,x)))))
    `(logior (if (or ,@(mapcar (lambda (x) `(spu-sdiff-p ,x)) xs)) +s-diff+ 0)
             (spu-narrow-flags (,op :f64 :rtz ,@ws)
                               (/= (logand (fflags ,op :f64 :rtz ,@ws) +fflag-inexact+) 0)))))

;; an extended-range instruction: the FPSCR's slice flags (lane-be k of the
;; flags vector is FPSCR word k's low bits), then rt as a lane map of the
;; registers ras. The flags come first: rt may be one of ras
(defmacro spu-sp-insn (op ras &optional neg)
  (let ((xs (loop for r in ras collect (gensym "X"))) (regs (mapcar (lambda (r) `(reg gpr ,r)) ras)))
    `(progn
       (fpscr-or (vmap 32 (lambda ,xs (spu-sp-flags ,op ,neg ,@xs)) ,@regs))
       (set-reg gpr rt (vmap 32 (lambda ,xs (spu-sp ,op ,neg ,@xs)) ,@regs)))))

(defspu fa :rr #x2c4 (rt ra rb) (spu-sp-insn fadd (ra rb)))
(defspu fs :rr #x2c5 (rt ra rb) (spu-sp-insn fsub (ra rb)))
(defspu fm :rr #x2c6 (rt ra rb) (spu-sp-insn fmul (ra rb)))
;; fused: ra * rb + rc, ra * rb - rc, rc - ra * rb, each with one truncation
(defspu fma :rrr #xe (rt ra rb rc) (spu-sp-insn ffma (ra rb rc)))
(defspu fms :rrr #xf (rt ra rb rc) (spu-sp-insn ffma (ra rb rc) (2)))
(defspu fnms :rrr #xd (rt ra rb rc) (spu-sp-insn ffma (ra rb rc) (0)))

;; the estimates. TODO: the hardware's base and step (p. 214-217); these are
;; 1/x truncated and 1/sqrt|x| to double precision, then truncated, which fi
;; passes through. A zero exponent gives Smax (of x's sign for frest,
;; positive for frsqest) and DBZ (9.1, p. 196).

;; the DBZ flags of the lanes of v with a zero exponent: slice k's is FPSCR
;; bit 116 + k (MSB-0), in word 3
(defmacro dbz-bits (v)
  `(let ((v ,v))
     (logior ,@(loop for k below 4
                     collect `(if (= (bit-field (lane-be 32 v ,k) 23 8) 0) ,(ash 1 (- 11 k)) 0)))))
(defspu frest :rr #x1b8 (rt ra)
  (fpscr-or (dbz-bits (reg gpr ra)))
  (set-reg gpr rt (vmap 32 (lambda (x)
                             (if (= (bit-field x 23 8) 0)
                                 (logior (ash (bit-at x 31) 31) #x7FFFFFFF)
                                 (spu-narrow (fdiv :f64 :rtz #x3FF0000000000000 (spu-wide x)))))
                        (reg gpr ra))))
(defspu frsqest :rr #x1b9 (rt ra)
  (fpscr-or (dbz-bits (reg gpr ra)))
  (set-reg gpr rt (vmap 32 (lambda (x)
                             (if (= (bit-field x 23 8) 0)
                                 #x7FFFFFFF
                                 (spu-narrow (fdiv :f64 :rtz #x3FF0000000000000
                                                   (fsqrt :f64 :rne (fabs :f64 (spu-wide x)))))))
                        (reg gpr ra))))
;; interpolate: rb is the estimate of frest/frsqest for ra. Those return the
;; full-precision result for now, so fi passes it through (TODO with them).
(defspu fi :rr #x3d4 (rt ra rb)
  (set-reg gpr rt (reg gpr rb)))

;; a = b (:eq) or a > b (:gt) on doubles, quiet: 1 or 0
(defmacro fcmp-op (pred a b)
  (ecase pred (:eq `(feq :f64 ,a ,b)) (:gt `(flt :f64 ,b ,a))))

;; compares in the extended range: a denormal is zero, -0 = +0; fcmeq and
;; fcmgt compare magnitudes. No flags (Table 9-2)
(defmacro spu-scmp (pred mag)
  `(vmap 32 (lambda (x y)
              (let ((a ,(if mag '(fabs :f64 (spu-wide x)) '(spu-wide x)))
                    (b ,(if mag '(fabs :f64 (spu-wide y)) '(spu-wide y))))
                (lane-mask 32 (= (fcmp-op ,pred a b) 1))))
         (reg gpr ra) (reg gpr rb)))
(defspu fceq :rr #x3c2 (rt ra rb) (set-reg gpr rt (spu-scmp :eq nil)))
(defspu fcgt :rr #x2c2 (rt ra rb) (set-reg gpr rt (spu-scmp :gt nil)))
(defspu fcmeq :rr #x3ca (rt ra rb) (set-reg gpr rt (spu-scmp :eq t)))
(defspu fcmgt :rr #x2ca (rt ra rb) (set-reg gpr rt (spu-scmp :gt t)))

;;; ---- conversions with a scale (I8 holds 173 - scale or 155 - scale) ----------

;; 2^n as a double
(defmacro f64-pow2 (n) `(ash (+ 1023 ,n) 52))

;; the SPU single x times 2^scale, truncated to an integer in [lo, hi]: the
;; scaling is exact in double precision. No flags (Table 9-2)
(defmacro spu-f2i (x scale lo hi)
  `(wrap 32 (fcvt-to-int :f64 :rtz (fmul :f64 :rne (spu-wide ,x) (f64-pow2 ,scale)) ,lo ,hi)))

;; the 32-bit integer v divided by 2^scale as a double: both steps exact
(defmacro spu-i2f (v scale)
  `(fmul :f64 :rne (int-to-f :f64 :rne ,v) (f64-pow2 (- ,scale))))
;; csflt/cuflt: the slice flags of the narrowing (OVF UNF DIFF; exact
;; before it), then rt as a lane map
(defmacro spu-i2f-insn (signed)
  (let ((v (if signed '(sext 32 x) 'x)))
    `(progn
       (fpscr-or (vmap 32 (lambda (x) (spu-narrow-flags (spu-i2f ,v (- 155 i8)) nil)) (reg gpr ra)))
       (set-reg gpr rt (vmap 32 (lambda (x) (spu-narrow (spu-i2f ,v (- 155 i8)))) (reg gpr ra))))))

(defspu cflts :ri8 #x1d8 (rt ra (rsub 173 i8))
  (set-reg gpr rt (vmap 32 (lambda (x) (spu-f2i x (- 173 i8) #x-80000000 #x7FFFFFFF)) (reg gpr ra))))
(defspu cfltu :ri8 #x1d9 (rt ra (rsub 173 i8))
  (set-reg gpr rt (vmap 32 (lambda (x) (spu-f2i x (- 173 i8) 0 #xFFFFFFFF)) (reg gpr ra))))
(defspu csflt :ri8 #x1da (rt ra (rsub 155 i8)) (spu-i2f-insn t))
(defspu cuflt :ri8 #x1db (rt ra (rsub 155 i8)) (spu-i2f-insn nil))

;;; ---- double precision ----------------------------------------------------------

;; the lanes of (op :f64 rm x...) for the doublewords of the registers ras:
;; denormal operands as zeros (DENORM), NAN for a NaN operand, the IEEE
;; flags (Table 9-5); neg lists operands negated first, negr the result
;; negated unless a NaN
(defmacro spu-dp (op ras &key neg negr)
  (let ((vs (loop for r in ras collect (gensym "V")))
        (xs (loop for r in ras collect (gensym "X")))
        (ys (loop for r in ras collect (gensym "Y"))))
    `(let (,@(mapcar (lambda (v r) `(,v (reg gpr ,r))) vs ras))
       (vlanes-be 64 (i)
         (let* ((rm (dp-rm i))
                ,@(mapcar (lambda (x v) `(,x (lane-be 64 ,v i))) xs vs)
                ,@(loop for y in ys for x in xs for k from 0
                        collect `(,y ,(if (member k neg) `(fneg :f64 (fdaz :f64 ,x)) `(fdaz :f64 ,x))))
                (r (,op :f64 rm ,@ys)))
           (with-dflags (+ 1 i) (logior (if (or ,@(mapcar (lambda (x) `(fsubnormal-p :f64 ,x)) xs)) +d-denorm+ 0)
                                        (if (or ,@(mapcar (lambda (x) `(fnan-p :f64 ,x)) xs)) +d-nan+ 0)
                                        (d-flags (fflags ,op :f64 rm ,@ys :tiny :before)))
             ,(if negr '(if (fnan-p :f64 r) r (fneg :f64 r)) 'r)))))))

(defspu dfa :rr #x2cc (rt ra rb) (set-reg gpr rt (spu-dp fadd (ra rb))))
(defspu dfs :rr #x2cd (rt ra rb) (set-reg gpr rt (spu-dp fsub (ra rb))))
(defspu dfm :rr #x2ce (rt ra rb) (set-reg gpr rt (spu-dp fmul (ra rb))))
;; rt is the addend: ra * rb + rt, ra * rb - rt, -(ra * rb - rt), -(ra * rb + rt)
(defspu dfma :rr #x35c (rt ra rb) (set-reg gpr rt (spu-dp ffma (ra rb rt))))
(defspu dfms :rr #x35d (rt ra rb) (set-reg gpr rt (spu-dp ffma (ra rb rt) :neg (2))))
(defspu dfnms :rr #x35e (rt ra rb) (set-reg gpr rt (spu-dp ffma (ra rb rt) :neg (2) :negr t)))
(defspu dfnma :rr #x35f (rt ra rb) (set-reg gpr rt (spu-dp ffma (ra rb rt) :negr t)))

;; compares: false when either is a NaN; denormals compare as zero; the
;; magnitude forms compare absolute values
(defmacro dcompare (pred magnitude)
  `(let ((va (reg gpr ra)) (vb (reg gpr rb)))
     (set-reg gpr rt (vlanes-be 64 (i)
                       (let ((x ,(if magnitude '(fabs :f64 (fdaz :f64 (lane-be 64 va i))) '(fdaz :f64 (lane-be 64 va i))))
                             (y ,(if magnitude '(fabs :f64 (fdaz :f64 (lane-be 64 vb i))) '(fdaz :f64 (lane-be 64 vb i)))))
                         (lane-mask 64 (= (fcmp-op ,pred x y) 1)))))))

;; the compares and dftsv are SPU ISA 1.2's optional instructions: a model without :edp (the PS3's, cbe)
;; has none of them, each word then no instruction (model/cbe.lisp)
(defspu dfceq :rr #x3c3 (rt ra rb) (:feature :edp) (dcompare :eq nil))
(defspu dfcgt :rr #x2c3 (rt ra rb) (:feature :edp) (dcompare :gt nil))
(defspu dfcmeq :rr #x3cb (rt ra rb) (:feature :edp) (dcompare :eq t))
(defspu dfcmgt :rr #x2cb (rt ra rb) (:feature :edp) (dcompare :gt t))

;; test special value; I7 bits: 0x40 NaN, 0x20 +inf, 0x10 -inf, 0x08 +0,
;; 0x04 -0, 0x02 +denormal, 0x01 -denormal
(defspu dftsv :ri7 #x3bf (rt ra i7)
  (:feature :edp)
  (set-reg gpr rt (vmap 64 (lambda (x)
                             ;; the sign as a number, so that what reads the description takes no boolean
                             ;; from a LET
                             (let ((s (fsign :f64 x)))
                               (lane-mask 64 (or (and (logbitp 6 i7) (fnan-p :f64 x))
                                                 (and (logbitp 5 i7) (finf-p :f64 x) (= s 0))
                                                 (and (logbitp 4 i7) (finf-p :f64 x) (= s 1))
                                                 (and (logbitp 3 i7) (fzero-p :f64 x) (= s 0))
                                                 (and (logbitp 2 i7) (fzero-p :f64 x) (= s 1))
                                                 (and (logbitp 1 i7) (fsubnormal-p :f64 x) (= s 0))
                                                 (and (logbitp 0 i7) (fsubnormal-p :f64 x) (= s 1))))))
                        (reg gpr ra))))

;; extend single (word lanes 0 and 2, IEEE) to double (9.2.1, p. 198): a
;; denormal becomes a zero of its sign (DENORM; a console keeps the sign), a
;; NaN the default NaN (NAN; INV when signalling)
(defspu fesd :rr #x3b8 (rt ra)
  (let ((v (reg gpr ra)))
    (set-reg gpr rt (vlanes-be 64 (i)
                      (let ((x (lane-be 32 v (* 2 i))))
                        (if (fsubnormal-p :f32 x)
                            (with-dflags (+ 1 i) +d-denorm+ (ash (fsign :f32 x) 63))
                            (with-dflags (+ 1 i) (logior (if (fnan-p :f32 x) +d-nan+ 0)
                                                         (d-flags (fflags fcvt :f64 :f32 :rne x)))
                              (fcvt :f64 :f32 :rne x))))))))

;; round double to IEEE single by the lane's mode; words 1 and 3 become 0. A
;; denormal operand is a zero of its sign (DENORM); a NaN gives 0x7FC00000
;; (NAN)
(defspu frds :rr #x3b9 (rt ra)
  (let ((v (reg gpr ra)))
    (set-reg gpr rt (vlanes-be 64 (i)
                      (let* ((rm (dp-rm i)) (y (lane-be 64 v i)) (x (fdaz :f64 y)))
                        (with-dflags (+ 1 i) (logior (if (fsubnormal-p :f64 y) +d-denorm+ 0)
                                                     (if (fnan-p :f64 y) +d-nan+ 0)
                                                     (d-flags (fflags fcvt :f32 :f64 rm x :tiny :before)))
                          (ash (fcvt :f32 :f64 rm x) 32)))))))

;;; ---- FPSCR ----------------------------------------------------------------

(defspu fscrrd :rr #x398 (rt)
  (set-reg gpr rt (reg fpscr)))
(defspu fscrwr :rr #x3ba (ra)
  (set-reg fpscr (logand (reg gpr ra) +spu-fpscr-mask+)))
