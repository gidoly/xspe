;;;; decomphw.lisp - emit native x86-64 SIMD decompression kernels from core:decomp-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4380): decompression on one host. Wanted: one body for every host, its blocks independent.
;;;;
;;;; Emits System V x86-64 ABI kernels (also callable via sysv_abi on Win64 through
;;;; host-code-run-spans):
;;;;
;;;;   void kernel(const uint8_t *src, uint8_t *dst, const uint8_t *aux,
;;;;               const uint8_t *tbl, uint64_t *state)
;;;;     rdi (7): src    (contiguous compressed input span)
;;;;     rsi (6): dst    (contiguous output span)
;;;;     rdx (2): aux    (optional 3rd span, unused)
;;;;     rcx (1): tbl    (8192-byte read-only lookup & shuffle-mask table)
;;;;     r8  (8): state  (16 x u64 in/out cursor & status block)
;;;;
;;;; Every instruction is emitted exclusively through x86-emit / x86-emit-mem using
;;;; DEFINSN forms discovered by core:decomp-plan (VEX AVX/BMI2 or baseline SSSE3).

(in-package :isa.x86)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(x86-decomp-plan-req))

  ;; Runtime capability bitmask checked by lib:decomp-hw-probe-caps (kind=1):
  ;;   bit 0 (1): SSSE3 (CPUID.1:ECX[9])
  ;;   bit 1 (2): AVX + OSXSAVE + XCR0[2:1]=11b
  ;;   bit 2 (4): BMI2  (CPUID.7.0:EBX[8])
  (defun x86-decomp-plan-req (plan)
    "Compute required runtime CPUID feature bitmask for PLAN."
    (let* ((strat (getf plan :strategy))
           (use-vex (and (consp strat) (getf strat :use-vex)))
           (use-bmi2 (and (consp strat) (getf strat :use-bmi2))))
      (logior 1
              (if use-vex 2 0)
              (if use-bmi2 4 0))))

  (defun x86-decomp-put-rel32 (buf fixup-pos target-pos)
    (let ((rel (wrap 32 (- target-pos (+ fixup-pos 4)))))
      (setf (aref buf fixup-pos)       (ldb (byte 8 0) rel)
            (aref buf (+ fixup-pos 1)) (ldb (byte 8 8) rel)
            (aref buf (+ fixup-pos 2)) (ldb (byte 8 16) rel)
            (aref buf (+ fixup-pos 3)) (ldb (byte 8 24) rel))))

  (defun x86-decomp-put-rel8 (buf fixup-pos target-pos)
    (let ((rel (- target-pos (+ fixup-pos 1))))
      (unless (and (>= rel -128) (<= rel 127))
        (error "x86-decomp-put-rel8 out of range: ~D (from ~D to ~D)" rel fixup-pos target-pos))
      (setf (aref buf fixup-pos) (ldb (byte 8 0) rel)))))
