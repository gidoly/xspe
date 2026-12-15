;;;; c48.lisp - CDC 48-bit -> CDC 48-bit: the 1604 on itself; every covering checked on random state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(let* ((guest 'isa.cdc48::cdc1604)
       (host 'isa.cdc48::cdc1604)
       (h (c48-host host))
       (ts (fixed-pair-tilings guest h
                               :result #'c48-insn-result
                               :target #'c48-target
                               :kind #'c48-place
                               :assume #'c48-assume
                               :fixed-fields (constantly '(isa.cdc48::b))
                               :strategy :cover-or-egraph)))
  (print-pair-tilings guest ts
                      :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the manual's averages)"
                                      guest host (length (c48-tiles host)) host)
                      :verify-fn (lambda (name plan target traps samples)
                                   (declare (ignore traps))
                                   (verify-fixed-pair guest h name plan target samples :assume #'c48-assume))
                      :samples 50
                      :summary-label "instructions with one result under b 0"
                      :others-fn (lambda (others)
                                   (format t "~D others: no one result (faults, index registers, P, two places)~%"
                                           (length others)))))
