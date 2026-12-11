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

(in-package :isa.sm86)

(defmacro f64-pair (lo hi)
  "Combine low and high 32-bit words into a 64-bit IEEE double pattern."
  `(logior (ash (wrap 32 ,hi) 32) (wrap 32 ,lo)))

(defmacro set-dst-pair (val)
  "Write 64-bit value VAL to GPR pair rd, rd + 1 (writes past 254 dropped)."
  (let ((v (gensym "V")))
    `(let ((,v ,val))
       (set-reg gpr rd (wrap 32 ,v))
       (when (< rd 254) (set-reg gpr (+ rd 1) (wrap 32 (ash ,v -32)))))))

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

;; UNVERIFIED: F2I.U64.F32 hardware signed/64-bit-source forms refused per Sail.
(defsm86-alu f2i64 (:doc "F2I64: float to unsigned 64-bit integer conversion")
  (if (or (/= f75w2 3) (/= f84w2 2) (= b72 1))
      (raise :not-described)
      (let ((x (fround-int :f32 (rm-of f78w2) (fmod :f32 op-b abs-b neg-b))))
        (set-dst-pair (if (fnan-p :f32 x)
                          0
                          (fcvt-to-int :f32 (rm-of f78w2) x 0 #xFFFFFFFFFFFFFFFF))))))

;; UNVERIFIED: I2F.F32.U64 non-register and signed forms refused per Sail.
(defsm86-alu i2f64 (:doc "I2F64: unsigned 64-bit GPR pair to float conversion"
                    :refused (i2f64-ir i2f64-cr i2f64-ur))
  (if (or (/= f75w2 2) (/= f84w2 3) (= b74 1))
      (raise :not-described)
      (set-dst uni (int-to-f :f32 (rm-of f78w2) (f64-pair op-b op-b-next)))))
