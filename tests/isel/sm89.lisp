;;;; sm89.lisp - SM89 -> SM89 identity pair covering, proof-gated, and SM89-LANE-STEP verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

;; the coverings a proof does not refute (SM89-PAIR-TILINGS), each then run on samples
(let* ((h (sm89-insn-host))
       (ts (sm89-pair-tilings h)))
  (print-pair-tilings 'isa.nvsass::sm89 ts
                      :header (format nil "sm89 tiles: ~D (~A)"
                                      (length (sm89-insn-tiles))
                                      (if (core:find-cost-model 'isa.nvsass::nvsass-sm89 nil)
                                          "DocumentSASS nvsass-sm89 cost model"
                                          "generic fallback cost"))
                      :verify-fn (lambda (name plan dest traps samples)
                                   (verify-insn-pair 'isa.nvsass::sm89 h name plan dest traps samples))
                      :traps-p nil
                      :samples 50
                      :not-covered-p nil
                      :summary-fn (lambda (rows)
                                    (format t "sm89: ~D instructions covered of ~D single-result candidates~%"
                                            (count-if #'second rows) (length rows))))
  (dolist (x ts)
    (when (second x)
      (let ((ok (verify-insn-pair 'isa.nvsass::sm89 h (first x) (third x) (fourth x) (sixth x) 50)))
        (unless (= ok 50)
          (error "isel_sm89 FAILED: ~S verified ~D/50" (first x) ok))))))
(multiple-value-bind (passed total) (verify-sm89-scalar-tiles 20)
  (format t "sm89 scalar tiles encoded+executed: ~D/~D passed~%" passed total)
  (unless (= passed total)
    (error "isel_sm89 FAILED: ~D/~D scalar tiles passed" passed total)))
