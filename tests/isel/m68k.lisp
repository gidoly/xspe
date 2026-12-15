;; 680x0 -> 680x0: the 68020 as its own host (the identity) and as the
;; 68000's; the 68060 as its own; every covering checked against the guest
;; instruction on random inputs (src/isel/m68k.lisp, src/isel/pair.lisp)
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (m68k-host host))
                (ts (insn-pair-tilings guest h :result (insn-pair-result-from #'m68k-insn-result) :uwidth t)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: core's generic CPU model)"
                                               guest host (length (m68k-tiles host)) host)
                               :note-fn (lambda (i) (and (nth-value 3 (m68k-insn-result i)) "ccr not covered"))
                               :verify-fn (lambda (name plan dest traps samples)
                                            (verify-insn-pair guest h name plan dest traps samples))
                               :samples 50
                               :summary-label "instructions with one data register result or a store"
                               :others-fn (lambda (others)
                                            (format t "~D others: no result to cover (an effective address, control flow, other state)~%"
                                                    (length others)))))))
  (run-pair 'isa.m68k::m68020 'isa.m68k::m68020)
  (run-pair 'isa.m68k::m68000 'isa.m68k::m68020)
  (run-pair 'isa.m68k::m68060 'isa.m68k::m68060))
