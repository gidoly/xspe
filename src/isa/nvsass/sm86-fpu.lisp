;;;; fpu.lisp - SM86 floating point: FADD, FMUL, FFMA, FMNMX, FSET, FSETP, FSEL, MUFU, F2F, F2I, I2F and FRND.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each operation uses the core's IEEE primitives (docs/float.md) from
;;;; ScarletNX's Sail ([SCARLETNX] sm86.sail: FArith, execute_FMNMX,
;;;; execute_FSET, execute_FSETP, execute_FSEL, execute_MUFU, execute_F2F,
;;;; execute_F2I, execute_I2F, execute_FRND), with field names from
;;;; tools/sailscaf/sm86.names and gen/enc.lisp.
;;;;
;;;; * Rounding (RND): 0 RN to nearest even, 1 RM toward -inf, 2 RP toward
;;;;   +inf, 3 RZ toward zero (sm86.sail FArith).
;;;; * FTZ (bit 80): flushes subnormal operands and results to sign-preserving
;;;;   zero on FADD, FMUL, FFMA, FMNMX, FSET, FSETP.
;;;; * .SAT (bit 77): clamps result to [+0, 1.0]; a NaN or negative gives +0.
;;;; * NaN result: canonical NaN (#x7FFFFFFF for f32, #x7FFF for f16).
;;;; * FADD uses OP-SECOND (op-c in -ri/-rc/-ru forms, op-b in the others),
;;;;   matching sm86_translate.c's second().
;;;; * Immediate operands have no abs or neg modifiers in gen/enc.lisp
;;;;   (sm86_decode.c imm_src).

(in-package :isa.nvsass)

;;; ---- Ampere rules around the primitives ---------------------------------------

;; SM86 rounding field as the primitives' code: RN 0, RM 4, RP 3, RZ 2
(defmacro rm-of (rnd) `(case ,rnd (0 0) (1 4) (2 3) (t 2)))

;; an operand's absolute value, then its negation (FMT is :f16, :f32, or :f64)
(defmacro fmod (fmt x absolute negate)
  (let ((v (gensym "V")))
    `(let ((,v (if (= ,absolute 1) (fabs ,fmt ,x) ,x)))
       (if (= ,negate 1) (fneg ,fmt ,v) ,v))))

(defmacro fmod32 (x absolute negate) `(fmod :f32 ,x ,absolute ,negate))

;; FTZ on an operand and on a result
(defmacro daz32 (x ftz) `(if (= ,ftz 1) (fdaz :f32 ,x) ,x))
(defmacro ftz32 (x ftz) `(if (= ,ftz 1) (fftz :f32 ,x) ,x))

;; the canonical NaN for a NaN result
(defmacro canon (fmt x)
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fnan-p ,fmt ,v)
           ,(ecase fmt
              (:bf16 #x7FC0)
              (:f16 #x7FFF)
              (:f32 #x7FFFFFFF)
              (:f64 #x7FFFFFFFFFFFFFFF))
           ,v))))

;; .SAT: [+0, 1.0], a NaN or negative value +0
(defmacro gpu-sat (fmt x sat)
  (if (eq fmt :f32)
      (let ((v (gensym "V")))
        `(let ((,v ,x)) (if (= ,sat 1) (fsat ,v) ,v)))
      (let ((v (gensym "V")) (one (ecase fmt (:f16 #x3C00) (:f64 #x3FF0000000000000))))
        `(let ((,v ,x))
           (cond ((/= ,sat 1) ,v)
                 ((or (fnan-p ,fmt ,v) (= (fsign ,fmt ,v) 1)) 0)
                 ((= (flt ,fmt ,one ,v) 1) ,one)
                 (t ,v))))))

;; a comparison of gpu.sail's FCompare codes, 1 or 0, in FMT
(defmacro fcompare-fmt (fmt cmp a b)
  (let ((x (gensym "A")) (y (gensym "B")) (u (gensym "U")) (c (gensym "C")))
    `(let* ((,x ,a) (,y ,b) (,u (funord ,fmt ,x ,y)) (,c ,cmp))
       (if (or (= ,c 0) (= ,c 15) (= ,c 7) (= ,c 8) (= ,c 5) (= ,c 13))
           (case ,c (0 0) (15 1) (7 (- 1 ,u)) (5 (- 1 (logior ,u (feq ,fmt ,x ,y))))
                    (13 (- 1 (feq ,fmt ,x ,y))) (t ,u))
           (logior (if (>= ,c 9) ,u 0)
                   (case (if (>= ,c 9) (- ,c 8) ,c)
                     (1 (flt ,fmt ,x ,y)) (2 (feq ,fmt ,x ,y)) (3 (fle ,fmt ,x ,y))
                     (4 (flt ,fmt ,y ,x)) (t (fle ,fmt ,y ,x))))))))

(defmacro fcompare (cmp a b) `(fcompare-fmt :f32 ,cmp ,a ,b))

;;; ---- FADD, FMUL, FFMA ([sm86.sail] FArith) --------------------------------------

(defsm86-alu fadd (:doc "FADD: floating-point addition")
  (let ((a (daz32 (fmod32 op-a abs-a neg-a) ftz))
        (b (daz32 (fmod32 op-second abs-second neg-second) ftz)))
    (set-dst uni (gpu-sat :f32 (canon :f32 (ftz32 (fadd :f32 (rm-of rnd) a b) ftz)) sat))))

(defsm86-alu fmul (:doc "FMUL: floating-point multiply with 2^(scale - 4) scaling")
  (if (= scale 0)
      (raise :not-described)
      (let* ((a (daz32 (fmod32 op-a abs-a neg-a) ftz))
             (b (daz32 (fmod32 op-b abs-b neg-b) ftz))
             (p (ftz32 (fmul :f32 (rm-of rnd) a b) ftz))
             (s (case scale
                  (4 p)
                  (t (fmul :f32 :rne p
                           (case scale
                             (1 #x3E000000) (2 #x3E800000) (3 #x3F000000)
                             (5 #x40000000) (6 #x40800000) (t #x41000000)))))))
        (set-dst uni (gpu-sat :f32 (canon :f32 s) sat)))))

(defsm86-alu ffma (:doc "FFMA: fused floating-point multiply-add")
  (let ((a (daz32 (fmod32 op-a abs-a neg-a) ftz))
        (b (daz32 (fmod32 op-b abs-b neg-b) ftz))
        (c (daz32 (fmod32 op-c abs-c neg-c) ftz)))
    (set-dst uni (gpu-sat :f32 (canon :f32 (ftz32 (ffma :f32 (rm-of rnd) a b c) ftz)) sat))))

;;; ---- FMNMX, FSET, FSETP, FSEL ---------------------------------------------------

(defsm86-alu fmnmx (:doc "FMNMX: floating-point min where pred-s holds, else max")
  (let ((a (daz32 (fmod32 op-a abs-a neg-a) b80))
        (b (daz32 (fmod32 op-b abs-b neg-b) b80)))
    (set-dst uni
             (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) #x7FFFFFFF)
                   ((fnan-p :f32 a) b)
                   ((fnan-p :f32 b) a)
                   ((= (pred-at uni f87w3 b90) 1) (fmin :f32 a b))
                   (t (fmax :f32 a b))))))

(defsm86-alu fset (:doc "FSET: floating-point comparison to 1.0 or 0.0")
  (let* ((a (daz32 (fmod32 op-a abs-a neg-a) b80))
         (b (daz32 (fmod32 op-b abs-b neg-b) b80))
         (r (pred-combine f74w2 (fcompare f76w4 a b) (pred-at uni f87w3 b90))))
    (set-dst uni (if (= r 1) #x3F800000 0))))

(defsm86-alu fsetp (:doc "FSETP: floating-point comparison into predicate pair")
  (let* ((a (daz32 (fmod32 op-a abs-a neg-a) b80))
         (b (daz32 (fmod32 op-b abs-b neg-b) b80))
         (test (fcompare cmp a b))
         (p (pred-at uni pred-s pred-s-not)))
    (set-pred-at uni pred-d (pred-combine bop test p))
    (set-pred-at uni pred-dn (pred-combine bop (- 1 test) p))))

(defsm86-alu fsel (:doc "FSEL: floating-point select by predicate at 87")
  (set-dst uni (if (= (pred-at uni f87w3 b90) 1)
                   (fmod32 op-a abs-a neg-a)
                   (fmod32 op-b abs-b neg-b))))

;;; ---- MUFU ([sm86.sail] execute_MUFU) --------------------------------------------
;; COS/SIN on SM86 take turns (multiplied by 2*pi = #x40C90FDB before trig).
(defmacro mufu-trig (fn x)
  (let ((r (gensym "R")) (m (gensym "M")))
    `(let* ((,r (fmul :f32 :rne ,x #x40C90FDB))
            (,m (fabs :f32 ,r)))
       (cond ((= (fle :f32 ,m (fconst :f32 6.283185)) 1) (fapprox :f32 :abs ,(if (eq fn 'fsin) -205 -204) (,fn :f32 ,r)))
             ((= (fle :f32 ,m (fconst :f32 314.1592)) 1) (fapprox :f32 :abs -147 (,fn :f32 ,r)))
             (t (fapprox :f32 :none 0 (,fn :f32 ,r)))))))

(defmacro mufu-lg2 (x)
  (let ((v (gensym "V")) (l (gensym "L")))
    `(let* ((,v ,x) (,l (flog2 :f32 ,v)))
       (if (and (= (flt :f32 (fconst :f32 0.5) ,v) 1) (= (flt :f32 ,v (fconst :f32 2.0)) 1))
           (fapprox :f32 :abs -220 ,l)
           (fapprox :f32 :rel -220 ,l)))))

(defsm86-alu mufu (:doc "MUFU: special math function (COS, SIN, EX2, LG2, RCP, RSQ, SQRT)")
  (cond ((and (= b73 1) (= b61 1)) (raise :not-described))
        ((or (> f74w6 8) (= f74w6 6) (= f74w6 7)) (raise :not-described))
        (t (let* ((src (if (= b73 1) (fcvt :f32 :f16 :rne (bit-field op-b (* 16 b60) 16)) op-b))
                  (x (fmod32 src abs-b neg-b))
                  (r (case f74w6
                       (0 (mufu-trig fcos x))
                       (1 (mufu-trig fsin x))
                       (2 (fapprox :f32 :ulp 20 (fexp2 :f32 x)))
                       (3 (mufu-lg2 x))
                       (4 (fapprox :f32 :ulp 10 (fdiv :f32 :rne (fconst :f32 1.0) x)))
                       (5 (fapprox :f32 :rel -229 (fdiv :f32 :rne (fconst :f32 1.0) (fsqrt :f32 :rne x))))
                       (t (fapprox :f32 :rel -230 (fsqrt :f32 :rne x)))))
                  (c (canon :f32 r)))
             (set-dst uni (if (= b73 1) (canon :f16 (fcvt :f16 :f32 :rne c)) c))))))

;;; ---- F2F, F2I, I2F, FRND --------------------------------------------------------

(defsm86-alu f2f (:doc "F2F: float to half conversion")
  (if (or (/= f75w2 1) (/= f84w2 2) (/= f78w2 0))
      (raise :not-described)
      (set-dst uni (canon :f16 (fcvt :f16 :f32 :rne (fmod32 op-b abs-b neg-b))))))

(defsm86-alu f2i (:doc "F2I: float to 8/16/32-bit integer")
  (if (or (= f75w2 3) (and (/= f84w2 1) (/= f84w2 2)))
      (raise :not-described)
      (let* ((from (if (= f84w2 1) (fcvt :f32 :f16 :rne (bit-field op-b (* 16 b60) 16)) op-b))
             (x (fround-int :f32 (rm-of f78w2) (fmod32 from abs-b neg-b))))
        (set-dst uni
                 (if (fnan-p :f32 x)
                     0
                     (case f75w2
                       (0 (if (= b72 1)
                              (wrap 32 (fcvt-to-int :f32 (rm-of f78w2) x -128 127))
                              (fcvt-to-int :f32 (rm-of f78w2) x 0 255)))
                       (1 (if (= b72 1)
                              (wrap 32 (fcvt-to-int :f32 (rm-of f78w2) x -32768 32767))
                              (fcvt-to-int :f32 (rm-of f78w2) x 0 65535)))
                       (t (wrap 32 (if (= b72 1)
                                       (fcvt-to-int :f32 (rm-of f78w2) x -2147483648 2147483647)
                                       (fcvt-to-int :f32 (rm-of f78w2) x 0 #xFFFFFFFF))))))))))

(defsm86-alu i2f (:doc "I2F: 8/16/32-bit integer to float")
  (if (or (/= f75w2 2) (= f84w2 3) (/= f78w2 0))
      (raise :not-described)
      (let* ((raw (cond ((= f84w2 0) (bit-field op-b (* 8 f60w2) 8))
                        ((= f84w2 1) (bit-field op-b (* 16 (bit-at f60w2 1)) 16))
                        (t op-b)))
             (val (if (= b74 1)
                      (cond ((= f84w2 0) (sext 8 raw))
                            ((= f84w2 1) (sext 16 raw))
                            (t (sext 32 raw)))
                      raw)))
        (set-dst uni (int-to-f :f32 0 val)))))

(defsm86-alu frnd (:doc "FRND: round float to integral float")
  (if (or (/= f75w2 2) (/= f84w2 2))
      (raise :not-described)
      (set-dst uni (canon :f32 (fround-int :f32 (rm-of f78w2) (fmod32 op-b abs-b neg-b))))))
