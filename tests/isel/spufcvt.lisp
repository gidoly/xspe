;;;; spufcvt.lisp - verify SAT-proved SPU FESD and FRDS lowering to x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((host (isel-host :x86)))
  (dolist (spec '((isa.spu::fesd (:xmm isa.x86::cvtss2sd.xmm.xmm/m32))
                  (isa.spu::frds (:xmm isa.x86::cvtsd2ss.xmm.xmm/m64))))
    (destructuring-bind (nm expected-op) spec
      (multiple-value-bind (plans refusals)
          (guest-plans 'isa.spu::spu host :names (list nm))
        (let* ((vs (cdr (assoc nm plans)))
               (ops (remove-duplicates
                     (loop for v in vs
                           append (loop for w in (third v) append (plan-ops (cdr w))))
                     :test #'equal))
               (has-cvt (if (find expected-op ops :test #'equal) 1 0)))
          (format t "~(~A~): plans ~D refusals ~D cvt ~D~%"
                  (symbol-name nm) (length vs) (length refusals) has-cvt)
          (unless (and (= (length vs) 1) (= (length refusals) 0) (= has-cvt 1))
            (error "isel_spufcvt: ~A failed" nm)))))))
