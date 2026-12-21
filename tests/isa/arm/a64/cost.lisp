;;;; cost.lisp - A64's prices: core's generic CPU model, by what each instruction's semantics do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(let ((total 0)
      (priced 0)
      (counts (make-hash-table :test 'eq)))
  (dolist (insn (isa-insn-list 'a64))
    (incf total)
    (multiple-value-bind (e kind) (a64-insn-cost insn)
      (when (insn-body insn)
        (assert (and e kind (> (cost-units e) 0)))
        (incf priced)
        (incf (gethash kind counts 0)))))
  (format t "a64: ~d instructions, ~d priced~%" total priced)
  (let ((kinds nil))
    (maphash (lambda (k v) (push (cons k v) kinds)) counts)
    (dolist (kv (sort kinds #'string< :key (lambda (x) (symbol-name (car x)))))
      (format t "kind ~(~a~): ~d~%" (car kv) (cdr kv)))))

(dolist (name '(add-addsub-imm-64 sub-addsub-shift-64 lslv-64 madd-64 smulh sdiv-64
                ldr-lit-64 stnp-64 b-uncond cbz-64 faddp-advsimd-pair sha1c-advsimd))
  (multiple-value-bind (e kind) (a64-insn-cost name)
    (format t "~(~a~): ~:[no semantics~;~:*~(~a~) lat ~a rtp ~a units ~d~]~%" name
            kind (and e (cost-lat e)) (and e (cost-rtp e)) (a64-insn-cost-units name))))

;; under a calibrated A64 model: an instruction that writes a SIMD and FP register is priced at its kinds'
;; vector classes (DEFCOSTKINDS :a64's :vector-files), its float kinds at the scalar ones; an operation on the
;; encoding's constants alone (ADD (immediate)'s shift of imm12, AND (immediate)'s DecodeBitMasks) is the
;; decoder's, not the core's
(dolist (name '(add-addsub-imm-64 and-log-imm-64 add-advsimd-single-simd mul-advsimd-vec ushl-advsimd
                fadd-float fmla-advsimd-vec madd-64))
  (multiple-value-bind (e kind) (a64-insn-cost name 'a64-oryon-perf)
    (format t "oryon-perf ~(~a~): ~(~a~) lat ~a rtp ~a~%" name kind (and e (cost-lat e)) (and e (cost-rtp e)))))
