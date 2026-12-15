;;;; hps.lisp - HP Saturn -> HP Saturn: each model on itself, the HP 71's code (lf2) on the HP 48's CPU (lr2); every covering checked on random state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (hps-host host))
                (ts (fixed-pair-tilings guest h
                                        :result #'hps-insn-result
                                        :target #'hps-target
                                        :kind (lambda (k) (nth (second k) *hps-kinds*))
                                        :strategy :cover-or-egraph)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the generic CPU model)"
                                               guest host (length (hps-tiles host)) host)
                               :verify-fn (lambda (name plan target traps samples)
                                            (declare (ignore traps))
                                            (verify-fixed-pair guest h name plan target samples))
                               :samples 50
                               :summary-label "instructions with one result"
                               :others-fn (lambda (others)
                                            (format t "~D others: no result to cover (the Carry, P, the mode, memory, the stack, two places)~%"
                                                    (length others)))))))
  (run-pair 'isa.saturn::lr2 'isa.saturn::lr2)
  (run-pair 'isa.saturn::lf2 'isa.saturn::lf2)
  (run-pair 'isa.saturn::lf2 'isa.saturn::lr2))
