;;;; fp64.lisp - SM86 double-precision floating point: DADD, DMUL, DFMA, F2F64, F2I64, I2F64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics from ScarletNX's Sail ([SCARLETNX] sm86.sail: execute_DADD,
;;;; execute_DMUL, execute_DFMA, execute_F2F64, execute_F2I64, execute_I2F64)
;;;; and the core IEEE-754 :f64 primitives (docs/float.md).
;;;;
;;;; * 64-bit register pairs store the low 32 bits in Rd/Ra/Rb/Rc and the
;;;;   high 32 bits in reg + 1 (clamped at RZ, defsm.lisp op-*-next); cbuf
;;;;   pairs read adjacent words at cbuf-offset and cbuf-offset + 4.
;;;; * DADD puts its second source in op-c (forms -ir/-cr/-ur read Rc; -ri is
;;;;   refused as immediate). Non-RNE rounding (f78w2 /= 0) raises
;;;;   :not-described on DADD, DMUL, and DFMA.
;;;; * UNVERIFIED: Switch 2 / Ampere hardware traps/edge behaviors not captured
;;;;   on device are noted where inferred from ScarletNX's translator.

(in-package :isa.nvsass)

(defmacro f64-pair (lo hi)
  "Combine low and high 32-bit words into a 64-bit IEEE double pattern."
  `(logior ,lo (ash ,hi 32)))

(defmacro set-dst-pair (val)
  "Write 64-bit value VAL to GPR pair rd, rd + 1 (writes to RZ dropped)."
  (let ((v (gensym "V")))
    `(let ((,v ,val))
       (set-reg gpr rd (wrap 32 ,v))
       (unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) (ash ,v -32))))))

;; UNVERIFIED: Hardware DADD non-RNE rounding and edge NaN payloads uncaptured.
(defsm86-alu dadd (:doc "DADD: 64-bit floating-point addition (second operand in C)"
                   :refused (dadd-ri))
  (if (/= f78w2 0)
      (raise :not-described)
      (let ((a (fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
            (c (fmod :f64 (f64-pair op-c op-c-next) abs-c neg-c)))
        (set-dst-pair (canon :f64 (fadd :f64 :rne a c))))))

;; UNVERIFIED: Hardware DMUL non-RNE rounding and edge NaN payloads uncaptured.
(defsm86-alu dmul (:doc "DMUL: 64-bit floating-point multiply"
                   :refused (dmul-ir))
  (if (/= f78w2 0)
      (raise :not-described)
      (let ((a (fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
            (b (fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b)))
        (set-dst-pair (canon :f64 (fmul :f64 :rne a b))))))

;; UNVERIFIED: Hardware DFMA non-RNE rounding and edge NaN payloads uncaptured.
(defsm86-alu dfma (:doc "DFMA: 64-bit fused floating-point multiply-add"
                   :refused (dfma-ri dfma-ir))
  (if (/= f78w2 0)
      (raise :not-described)
      (let ((a (fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
            (b (fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b))
            (c (fmod :f64 (f64-pair op-c op-c-next) abs-c neg-c)))
        (set-dst-pair (canon :f64 (ffma :f64 :rne a b c))))))

;; UNVERIFIED: F2F.F64 with .FTZ or an immediate raises :not-described.
(defsm86-alu f2f64 (:doc "F2F64: float <-> double conversion"
                    :refused (f2f64-ir))
  (cond ((= b80 1) (raise :not-described))
        ((and (= f75w2 3) (= f84w2 2))
         (let ((x (fmod :f32 op-b abs-b neg-b)))
           (set-dst-pair (canon :f64 (fcvt :f64 :f32 (rm-of f78w2) x)))))
        ((and (= f75w2 2) (= f84w2 3))
         (let ((x (fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b)))
           (set-dst uni (canon :f32 (fcvt :f32 :f64 (rm-of f78w2) x)))))
        (t (raise :not-described))))

;; UNVERIFIED: F2I.U64.F32 hardware signed/64-bit-source forms refused per Sail;
;; decomposed into [0, 2^32) and [2^32, 2^64) f32->u32 limbs for 32-bit SPIR-V lowering.
(defsm86-alu f2i64 (:doc "F2I64: float to unsigned 64-bit integer conversion")
  (if (or (/= f75w2 3) (/= f84w2 2) (= b72 1))
      (raise :not-described)
      (let* ((x (fround-int :f32 (rm-of f78w2) (fmod :f32 op-b abs-b neg-b)))
             (neg-or-nan (or (fnan-p :f32 x) (= (flt :f32 x 0) 1)))
             (ovf (= (fle :f32 #x5F800000 x) 1))
             (lo32-p (= (flt :f32 x #x4F800000) 1))
             (q (fround-int :f32 4 (fmul :f32 0 x #x2F800000)))
             (rem (fsub :f32 0 x (fmul :f32 0 q #x4F800000)))
             (u-x (if (and (= (flt :f32 #xBF800000 x) 1) (= (flt :f32 x #x4F800000) 1))
                      (fcvt-to-int :f32 :rtz x 0 #xFFFFFFFF)
                      0))
             (u-q (if (and (= (flt :f32 #xBF800000 q) 1) (= (flt :f32 q #x4F800000) 1))
                      (fcvt-to-int :f32 :rtz q 0 #xFFFFFFFF)
                      0))
             (u-rem (if (and (= (flt :f32 #xBF800000 rem) 1) (= (flt :f32 rem #x4F800000) 1))
                        (fcvt-to-int :f32 :rtz rem 0 #xFFFFFFFF)
                        0))
             (lo (cond (neg-or-nan 0)
                       (ovf #xFFFFFFFF)
                       (lo32-p u-x)
                       (t u-rem)))
             (hi (cond (neg-or-nan 0)
                       (ovf #xFFFFFFFF)
                       (lo32-p 0)
                       (t u-q))))
        (set-reg gpr rd lo)
        (when (< rd 254) (set-reg gpr (wrap 8 (+ rd 1)) hi)))))

;; UNVERIFIED: I2F.F32.U64 non-register and signed forms refused per Sail;
;; normalized via 32-bit MSB + IEEE-754 rounding so all 4 rounding modes lower to SPIR-V integer tiles.
(defsm86-alu i2f64 (:doc "I2F64: unsigned 64-bit GPR pair to float conversion"
                    :refused (i2f64-ir i2f64-cr i2f64-ur))
  (if (or (/= f75w2 2) (/= f84w2 3) (= b74 1))
      (raise :not-described)
      (let ((lo op-b)
            (hi op-b-next))
        (set-dst uni
                 (if (= (logior hi lo) 0)
                     0
                     (let* ((has-hi (/= hi 0))
                            (mhi (wrap 32 (- 31 (clz 32 hi))))
                            (mlo (wrap 32 (- 31 (clz 32 lo))))
                            (msb (if has-hi (wrap 32 (+ 32 mhi)) mlo))
                            (k-hi (logand (wrap 32 (+ mhi 9)) 31))
                            (s-hi (logand (wrap 32 (- mhi 23)) 31))
                            (s-hi-m1 (logand (wrap 32 (- mhi 24)) 31))
                            (k-hi-m1 (logand (wrap 32 (+ mhi 8)) 31))
                            (k-lo (logand (wrap 32 (- mlo 23)) 31))
                            (k-lo-m1 (logand (wrap 32 (- mlo 24)) 31))
                            (sh-up (logand (wrap 32 (- 23 mlo)) 31))
                            (sh-hi-up (logand (wrap 32 (- 23 mhi)) 31))
                            (sig (if has-hi
                                     (if (= mhi 23)
                                         hi
                                         (if (> mhi 23)
                                             (ash hi (- s-hi))
                                             (logior (wrap 32 (ash hi sh-hi-up)) (ash lo (- k-hi)))))
                                     (if (<= mlo 23)
                                         (wrap 32 (ash lo sh-up))
                                         (ash lo (- k-lo)))))
                            (rnd (if has-hi
                                     (if (= mhi 23)
                                         (logand (ash lo -31) 1)
                                         (if (> mhi 23)
                                             (logand (ash hi (- s-hi-m1)) 1)
                                             (logand (ash lo (- k-hi-m1)) 1)))
                                     (if (<= mlo 23)
                                         0
                                         (logand (ash lo (- k-lo-m1)) 1))))
                            (stk (if has-hi
                                     (if (= mhi 23)
                                         (b2i (/= (logand lo #x7FFFFFFF) 0))
                                         (if (> mhi 23)
                                             (logior (b2i (/= (logand hi (wrap 32 (- (wrap 32 (ash 1 s-hi-m1)) 1))) 0))
                                                     (b2i (/= lo 0)))
                                             (b2i (/= (logand lo (wrap 32 (- (wrap 32 (ash 1 k-hi-m1)) 1))) 0))))
                                     (if (<= mlo 23)
                                         0
                                         (b2i (/= (logand lo (wrap 32 (- (wrap 32 (ash 1 k-lo-m1)) 1))) 0)))))
                            (inc (case f78w2
                                   (0 (logand rnd (logior stk (logand sig 1))))
                                   (2 (logior rnd stk))
                                   (t 0))))
                       (wrap 32 (+ (logior (wrap 32 (ash (wrap 32 (+ msb 127)) 23))
                                           (logand sig #x7FFFFF))
                                   inc))))))))
