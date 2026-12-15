;; JVM -> JVM: SE 21 as its own host and as JDK 1.0.2's; the coverings
;; with the stack tiles of src/isel/jvm.lisp, not verified (src/isel/pair.lisp)
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (jvm-host host))
                (ts (insn-pair-tilings guest h
                                       :result #'jvm-guest-result
                                       :uwidth (lambda (insn)
                                                 (let ((w (jvm-gpr-width (insn-isa insn))))
                                                   (lambda (x) (cond ((and (consp x) (eq (car x) :reg)) w)
                                                                     ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                                     (t nil))))))))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) stack tiles, ~D moves to a local (prices: 1, 2 for a trap)"
                                               guest host (length (jvm-tiles host)) host (length (jvm-moves host)))
                               :arrow-dest t
                               :traps-p nil
                               :summary-fn (lambda (rows)
                                             (format t "~(~A~): ~D instructions with one result, ~D covered, none verified~%"
                                                     guest (length rows) (count-if #'second rows)))
                               :others-fn (lambda (others)
                                            (declare (ignore others))
                                            (let ((why (make-hash-table)))
                                              (dolist (i (isa-insn-list guest))
                                                (let ((r (jvm-why-not i))) (when r (push (insn-name i) (gethash r why)))))
                                              (dolist (r '(:writes :control :state :sp :unknown))
                                                (format t "no result (~(~A~)): ~D~{ ~(~A~)~}~%"
                                                        r (length (gethash r why)) (reverse (gethash r why))))))))))
  (run-pair 'isa.jvm::se21 'isa.jvm::se21)
  (run-pair 'isa.jvm::jdk102 'isa.jvm::se21))
