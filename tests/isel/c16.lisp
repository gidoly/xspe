;;;; c16.lisp - CDC 16-bit -> CDC 16-bit: the 1700 and the Cyber 18 on themselves; every covering checked on random state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(flet ((run-pair (guest host)
         (let* ((h (c16-host host))
                (ts (fixed-pair-tilings guest h
                                        :result #'c16-insn-result
                                        :target #'c16-target
                                        :kind #'c16-place
                                        :assume #'c16-assume
                                        :fixed-fields (lambda (insn)
                                                        (loop for f in (insn-fields insn)
                                                              when (c16-fixed-p insn (first f))
                                                                collect (first f)))
                                        :strategy :cover-or-egraph)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the manual's averages)"
                                               guest host (length (c16-tiles host)) host)
                               :verify-fn (lambda (name plan target traps samples)
                                            (declare (ignore traps))
                                            (verify-fixed-pair guest h name plan target samples :assume #'c16-assume))
                               :samples 50
                               :summary-label "instructions with one result in the storage mode"
                               :others-fn (lambda (others)
                                            (format t "~D others: no one result (P, skips, indicators, two places)~%"
                                                    (length others)))))))
  (run-pair 'isa.cdc16::cdc1700 'isa.cdc16::cdc1700)
  (run-pair 'isa.cdc16::cy18 'isa.cdc16::cy18))
