;;;; CIL -> CIL: net8 as its own host and as ecma335's (src/isel/cil.lisp, pair.lisp).
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (cil-host host))
                (ts (insn-pair-tilings guest h
                                       :result #'cil-guest-result
                                       :uwidth (lambda (insn)
                                                 (let ((w (cil-gpr-width (insn-isa insn))))
                                                   (lambda (x) (cond ((and (consp x) (eq (car x) :reg)) w)
                                                                     ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                                     (t nil))))))))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) stack tiles, ~D local/arg moves"
                                               guest host (length (cil-tiles host)) host (length (cil-moves host)))
                               :arrow-dest t
                               :traps-p nil
                               :summary-fn (lambda (rows)
                                             (format t "~(~A~): ~D instructions with one result, ~D covered~%"
                                                     guest (length rows) (count-if #'second rows)))
                               :others-fn (lambda (others)
                                            (declare (ignore others))
                                            (let ((why (make-hash-table)))
                                              (dolist (i (isa-insn-list guest))
                                                (let ((r (cil-why-not i))) (when r (push (insn-name i) (gethash r why)))))
                                              (dolist (r '(:writes :control :state :sp :unknown))
                                                (format t "no result (~(~A~)): ~D~%" r (length (gethash r why))))))))))
  (run-pair 'isa.cil::net8 'isa.cil::net8)
  (run-pair 'isa.cil::ecma335 'isa.cil::net8))
