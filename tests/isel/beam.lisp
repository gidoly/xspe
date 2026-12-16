;;;; BEAM -> BEAM: otp27 as its own host and as otp24's (src/isel/beam.lisp, pair.lisp).
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (beam-host host))
                (ts (insn-pair-tilings guest h
                                       :result (insn-pair-result-from #'beam-insn-result)
                                       :uwidth t)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles"
                                               guest host (length (beam-tiles host)) host)
                               :arrow-dest t
                               :traps-p nil
                               :summary-fn (lambda (rows)
                                             (format t "~(~A~): ~D instructions with one result, ~D covered~%"
                                                     guest (length rows) (count-if #'second rows)))))))
  (run-pair 'isa.beam::otp27 'isa.beam::otp27)
  (run-pair 'isa.beam::otp24 'isa.beam::otp27))
