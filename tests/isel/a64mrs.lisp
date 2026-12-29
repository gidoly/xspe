;;;; a64mrs.lisp - pure EL0 A64 MRS splits lower natively on x86-64 via the generalized solver.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let* ((targets '(isa.a64::mrs-tpidrro-el0
                  isa.a64::mrs-tpidr-el0
                  isa.a64::mrs-nzcv
                  isa.a64::mrs-fpcr
                  isa.a64::mrs-fpsr
                  isa.a64::mrs-cntfrq-el0))
       (fails 0))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.a64::a64 (isel-host :x86) :names targets)
    (when refusals
      (format t "UNEXPECTED REFUSALS: ~S~%" refusals)
      (incf fails))
    (dolist (name targets)
      (let* ((entry (assoc name plans))
             (plan (second entry))
             (ok (and plan (consp plan))))
        (format t "~(~A~): ~:[missing~;planned~]~%" name ok)
        (unless ok (incf fails))))
    (let* ((tp (second (assoc 'isa.a64::mrs-tpidrro-el0 plans)))
           (conds (second tp))
           (rhs (third tp))
           (direct (and (equal conds '((/= isa.a64::rt 31)))
                        (equal rhs '(((:gpr isa.a64::rt) :leaf (:slot tpidrro)))))))
      (format t "mrs-tpidrro-el0 direct slot read: ~:[FAIL~;OK~]~%" direct)
      (unless direct (incf fails))))
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
