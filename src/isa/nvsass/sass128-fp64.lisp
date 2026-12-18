;;;; sass128-fp64.lisp - Unified 128-bit NVSASS FP64 semantics across SM86 and SM89.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics from ScarletNX's Sail ([SCARLETNX] sm86.sail: execute_DADD,
;;;; execute_DMUL, execute_DFMA, execute_F2F64, execute_F2I64, execute_I2F64),
;;;; DocumentSASS SM89 FP64 paths, and core IEEE-754 :f64 primitives (docs/float.md).

(in-package :isa.nvsass)

;;; ---- SM89 FP64 execution helpers -----------------------------------------

(defsm89-fn sm89-exec-dadd (a64 b64 rnd rd)
  (sm89-check-reg64 rd)
  (let ((r (sm89-fadd :f64 rnd a64 b64)))
    (set-reg gpr rd (wrap 32 r))
    (unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) (bit-field r 32 32)))))

(defmacro defsm89-f64-form (name doc exec-fn extra-args kind &optional reg2)
  "Define a 64-bit binary FP64 instruction form (DADD-* or DSETP-*)."
  (let* ((a-expr '(sm89-fmod :f64 (f64-pair (reg gpr ra) (reg gpr (wrap 8 (+ ra 1)))) a-abs a-neg))
         (b-expr (ecase kind
                   (:reg `(sm89-fmod :f64 (f64-pair (reg gpr ,reg2) (reg gpr (wrap 8 (+ ,reg2 1)))) c-abs c-neg))
                   (:imm '(ash imm 32))
                   (:cbuf '(sm89-fmod :f64 (f64-pair (cbuf cbuf-bank cbuf-offset) (cbuf cbuf-bank (+ cbuf-offset 4))) c-abs c-neg))
                   (:ugpr '(sm89-fmod :f64 (f64-pair (reg ugpr u0) (if (= u0 63) 0 (reg ugpr (wrap 6 (+ u0 1))))) c-abs c-neg))))
         (inner `(progn
                   (sm89-check-reg64 ra)
                   ,@(when (eq kind :reg) `((sm89-check-reg64 ,reg2)))
                   (,exec-fn ,a-expr ,b-expr ,@extra-args))))
    `(defsm89 ,name (:doc ,doc)
       ,(ecase kind
          (:cbuf `(if (= cbuf-cx 1) (raise :not-described) ,inner))
          (:ugpr `(let ((u0 (wrap 6 uc))) ,inner))
          ((:reg :imm) inner)))))

(defsm89-fn sm89-exec-dsetp (a64 b64 cmp bop pred-s pred-s-not pred-d pred-dn)
  (cond
    ((= bop 3) (raise :illegal))
    ((or (= cmp 0) (= cmp 15)) (raise :not-described)) ; MIN / MAX modes
    (t (let ((c (fcompare-fmt :f64 cmp a64 b64))
             (pp (pred-at 0 pred-s pred-s-not)))
         (set-pred pred-d  (pred-combine bop c pp))
         (set-pred pred-dn (pred-combine bop (logxor c 1) pp))))))

;;; ---- Unified FP64 Definitions --------------------------------------------

(defmacro define-sass128-fp64 (isa)
  "Define double-precision floating-point instructions for 128-bit NVSASS ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89)))
    `(progn
       ,@(if is-sm89
             '(
              (defsm89-f64-form dadd-rr "DADD (register-register)"                       sm89-exec-dadd (rnd rd) :reg rc)
              (defsm89-f64-form dadd-ri "DADD (register-immediate)"                      sm89-exec-dadd (rnd rd) :imm)
              (defsm89-f64-form dadd-rc "DADD (register-cbuf)"                           sm89-exec-dadd (rnd rd) :cbuf)
              (defsm89-f64-form dadd-ru "DADD (register-uniform)"                        sm89-exec-dadd (rnd rd) :ugpr)
              (defsm89-f64-form dadd-ir "DADD (immediate-register, second operand in Rc)" sm89-exec-dadd (rnd rd) :reg rc)
              (defsm89-f64-form dadd-cr "DADD (cbuf-register, second operand in Rc)"     sm89-exec-dadd (rnd rd) :reg rc)
              (defsm89-f64-form dadd-ur "DADD (uniform-register, second operand in Rc)"  sm89-exec-dadd (rnd rd) :reg rc)

              (defsm89-alu dmul (:doc "DMUL")
                (sm89-check-reg64 ra)
                (sm89-check-reg64 rd)
                (let* ((a (sm89-fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
                       (b (sm89-fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b))
                       (r (sm89-fmul :f64 rnd a b)))
                  (set-dst uni (wrap 32 r))
                  (set-dst-next uni (bit-field r 32 32))))

              (defsm89-alu dfma (:doc "DFMA")
                (sm89-check-reg64 ra)
                (sm89-check-reg64 rd)
                (let* ((a (sm89-fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
                       (b (sm89-fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b))
                       (c (sm89-fmod :f64 (f64-pair op-c op-c-next) abs-c neg-c))
                       (r (sm89-ffma :f64 rnd a b c)))
                  (set-dst uni (wrap 32 r))
                  (set-dst-next uni (bit-field r 32 32))))

              (defsm89-f64-form dsetp-rr "DSETP (register-register)"  sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :reg rb)
              (defsm89-f64-form dsetp-ri "DSETP (register-immediate)" sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :imm)
              (defsm89-f64-form dsetp-rc "DSETP (register-cbuf)"      sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :cbuf)
              (defsm89-f64-form dsetp-ru "DSETP (register-uniform)"   sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :ugpr)

              (defsm89-unary-b f2f64 "F2F64" sm89-f2f-exec (srcfmt dstfmt ftz rnd) :pair-guard (= srcfmt 3))
              (defsm89-unary-b f2i64 "F2I64" sm89-f2i-exec (srcfmt (logior (ash dstfmt-hi 1) dstfmt-lo) ftz rnd ntz)
                :pair-guard (= srcfmt 3) :tail-args (t))
              (defsm89-i2f-forms i2f64 "I2F64")
              (defsm89-unary-b frnd64 "FRND64" sm89-frnd-exec ((logior (ash fmt-hi 2) fmt-lo) ftz rnd) :pair-guard t :no-hsel t)
              )
             '(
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
              )))))

(defmacro define-sass128-fp64-for-model ()
  `(define-sass128-fp64 ,(%sass128-sym (nvsass-model))))

(define-sass128-fp64-for-model)
