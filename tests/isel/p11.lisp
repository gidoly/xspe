;; PDP-11 -> PDP-11: the J-11 as its own host and as the LSI-11's, the
;; 11/70 as its own; every covering checked against the guest instruction
;; on random inputs (src/isel/p11.lisp, src/isel/pair.lisp)
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (p11-host host))
                (ts (insn-pair-tilings guest h :result (insn-pair-result-from #'p11-insn-result) :uwidth t)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the model's times, ns)"
                                               guest host (length (p11-tiles host)) host)
                               :note-fn (lambda (i) (and (nth-value 3 (p11-insn-result i)) "psw not covered"))
                               :verify-fn (lambda (name plan dest traps samples)
                                            (verify-insn-pair guest h name plan dest traps samples))
                               :samples 50
                               :summary-label "instructions with one register result or a store"
                               :others-fn (lambda (others)
                                            (format t "~D others: no result to cover (an effective address, control flow, other state)~%"
                                                    (length others)))))))
  (run-pair 'isa.pdp11::j11 'isa.pdp11::j11)
  (run-pair 'isa.pdp11::lsi11 'isa.pdp11::j11)
  (run-pair 'isa.pdp11::pdp1170 'isa.pdp11::pdp1170))
