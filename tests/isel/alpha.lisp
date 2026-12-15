;; Alpha -> Alpha: the EV67 as its own host (the identity) and as the
;; EV4's and the EV56's; the EV5 as its own; every covering checked against
;; the guest instruction on random inputs (src/isel/alpha.lisp, src/isel/pair.lisp)
(in-package :isel)
(flet ((run-pair (guest host)
         (with-insn-canon-memo
           (let* ((h (alpha-host host))
                  (ts (insn-pair-tilings guest h :result (insn-pair-result-from #'alpha-insn-result)
                                         :uwidth t :static-fields t)))
             (print-pair-tilings guest ts
                                 :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the model's latency tables)"
                                                 guest host (length (alpha-tiles host)) host)
                                 :plan-fallback t
                                 :note-fn (lambda (i)
                                            (let* ((cl (nth-value 3 (alpha-insn-result i)))
                                                   (parts (append (and (member :lock cl) (list "lock not covered"))
                                                                  (and (member :fpcr cl) (list "fpcr not covered")))))
                                              (and parts (format nil "~{~A~^ ~}" parts))))
                                 :verify-fn (lambda (name plan dest traps samples)
                                              (verify-insn-pair guest h name plan dest traps samples
                                                               :files (alpha-sampled-files guest name)
                                                               :clobbered '(fpcr)))
                                 :samples 50
                                 :summary-label "instructions with one register result or a store"
                                 :others-fn (lambda (others)
                                              (format t "~D others: no result to cover (control flow, other state, a trap held in the shadow)~%"
                                                      (length others))))))))
  (run-pair 'isa.alpha::ev67 'isa.alpha::ev67)
  (run-pair 'isa.alpha::ev4 'isa.alpha::ev67)
  (run-pair 'isa.alpha::ev56 'isa.alpha::ev67)
  (run-pair 'isa.alpha::ev5 'isa.alpha::ev5))
