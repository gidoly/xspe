;;;; provesm89.lisp - SAT proofs for SM89 -> SM89 identity pair and scalar tile alternatives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

;; each covering proved, and accepted only when its proof is not refuted (SM89-PAIR-TILINGS): a refuted one
;; is printed with its counterexample and is no plan
(multiple-value-bind (ts rows) (sm89-pair-tilings)
  (prove-report "sm89 -> sm89" rows)
  (print-prove-gate "sm89 -> sm89" rows)
  ;; the gate itself: POPC given BREV's plan is refuted, and the instruction is left with no plan
  (let* ((popc (find 'isa.nvsass::popc-rr ts :key #'first))
         (brev (find 'isa.nvsass::brev-rr ts :key #'first)))
    (multiple-value-bind (gated grows)
        (prove-gate-tilings 'isa.nvsass::sm89 (sm89-insn-host)
                            (list (list* (first popc) (second brev) (third brev) (cdddr popc)))
                            :assume-fn #'sm89-pair-assume)
      (format t "gate: popc-rr with brev-rr's plan: ~(~A~), ~:[a plan kept~;no plan~]~%"
              (car (second (first grows))) (null (third (first gated))))
      (unless (and (eq (car (second (first grows))) :refuted) (null (third (first gated))))
        (error "isel_prove_sm89 FAILED: the gate kept a refuted covering"))))
  (unless (and (every (lambda (r)
                        (let ((st (second r)))
                          (or (member (car st) '(:proved :refuted))
                              (and (eq (car st) :unsupported)
                                   (stringp (second st))
                                   (search ":F16" (second st))))))
                      rows)
               (>= (count :proved rows :key #'caadr) 18))
    (error "isel_prove_sm89 FAILED: unexpected non-proved identity coverings")))

(let ((alt-rows (prove-sm89-scalar-tiles)))
  (prove-report "sm89 scalar tile alternatives" alt-rows)
  (unless (= (count :proved alt-rows :key #'caadr) (length alt-rows))
    (error "isel_prove_sm89 FAILED: unproved scalar tile alternatives")))
