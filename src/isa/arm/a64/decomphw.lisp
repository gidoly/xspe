;;;; decomphw.lisp - emit native AArch64 SIMD decompression kernels from core:decomp-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4380): decompression on one host. Wanted: one body for every host, its blocks independent.
;;;;
;;;; Emits AAPCS64 kernels (callable through host-code-run-spans):
;;;;
;;;;   void kernel(const uint8_t *src, uint8_t *dst, const uint8_t *aux,
;;;;               const uint8_t *tbl, uint64_t *state)
;;;;     x0: src    (contiguous compressed input span)
;;;;     x1: dst    (contiguous output span)
;;;;     x2: aux    (optional 3rd span, unused)
;;;;     x3: tbl    (8192-byte read-only lookup & shuffle-mask table)
;;;;     x4: state  (16 x u64 in/out cursor & status block)
;;;;
;;;; Every 32-bit instruction word is encoded exclusively via core:isa-encode using
;;;; baseline ARMv8.0-A AdvSIMD (mandatory on all AArch64 CPUs, req = 0), including
;;;; the TBL form discovered by core:decomp-plan. Uses only AAPCS64 caller-saved
;;;; registers (x0..x17, v0..v3); zero callee-saved spills.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a64-decomp-plan-req))

  (defun a64-decomp-plan-req (plan)
    "Baseline ARMv8.0-A AdvSIMD TBL is mandatory on all AArch64 hosts (req = 0)."
    (declare (ignore plan))
    0)

  (defun a64-decomp-words-to-bytes (words n)
    (let* ((len (* 4 n))
           (out (make-array len :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (i n)
        (let ((w (aref words i)))
          (setf (aref out (* 4 i))       (ldb (byte 8 0) w)
                (aref out (+ (* 4 i) 1)) (ldb (byte 8 8) w)
                (aref out (+ (* 4 i) 2)) (ldb (byte 8 16) w)
                (aref out (+ (* 4 i) 3)) (ldb (byte 8 24) w))))
      (values out len))))
