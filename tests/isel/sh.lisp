;; SuperH -> SuperH: the SH-2 as its own host (the identity) and the SH-1
;; on the SH-2; the SH-4 as its own; every covering checked against the
;; guest instruction on random inputs (src/isel/sh.lisp, src/isel/pair.lisp)
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (sh-host host))
                (ts (insn-pair-tilings guest h :result (insn-pair-result-from #'sh-insn-result) :uwidth t)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the model's cycles)"
                                               guest host (length (sh-tiles host)) host)
                               :note-fn (lambda (i) (and (nth-value 3 (sh-insn-result i)) "sr not covered"))
                               :verify-fn (lambda (name plan dest traps samples)
                                            (verify-insn-pair guest h name plan dest traps samples))
                               :samples 50
                               :summary-label "instructions with one register result or a store"
                               :others-fn (lambda (others)
                                            (format t "~D others: no result to cover (T only, control flow, other state)~%"
                                                    (length others)))))))
  (run-pair 'isa.sh::sh2 'isa.sh::sh2)
  (run-pair 'isa.sh::sh1 'isa.sh::sh2)
  (run-pair 'isa.sh::sh4 'isa.sh::sh4))
