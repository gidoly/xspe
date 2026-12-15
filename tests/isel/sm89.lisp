;;;; sm89.lisp - SM89 -> SM89 identity pair covering and SM89-LANE-STEP verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let* ((h (sm89-insn-host))
       (ts (remove-if (lambda (x) (and (second x) (consp (third x)) (eq (car (third x)) :leaf)))
                      (insn-pair-tilings 'isa.sm89::sm89 h))))
  (print-pair-tilings 'isa.sm89::sm89 ts
                      :header (format nil "sm89 tiles: ~D (DocumentSASS sm89-sass cost model)"
                                      (length (sm89-insn-tiles)))
                      :verify-fn (lambda (name plan dest traps samples)
                                   (verify-insn-pair 'isa.sm89::sm89 h name plan dest traps samples))
                      :traps-p nil
                      :samples 50
                      :not-covered-p nil
                      :summary-fn (lambda (rows)
                                    (format t "sm89: ~D instructions covered of ~D single-result candidates~%"
                                            (count-if #'second rows) (length rows))))
  (dolist (x ts)
    (when (second x)
      (let ((ok (verify-insn-pair 'isa.sm89::sm89 h (first x) (third x) (fourth x) (sixth x) 50)))
        (unless (= ok 50)
          (error "isel_sm89 FAILED: ~S verified ~D/50" (first x) ok))))))
(multiple-value-bind (passed total) (verify-sm89-scalar-tiles 20)
  (format t "sm89 scalar tiles encoded+executed: ~D/~D passed~%" passed total)
  (unless (= passed total)
    (error "isel_sm89 FAILED: ~D/~D scalar tiles passed" passed total)))
