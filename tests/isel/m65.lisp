;;;; m65.lisp - 6502 -> 6502: the same description as guest and as host; every covering checked on random state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(let* ((model (isa.m6502::m6502-model-isa (m65-host-model)))
       (host (m65-host))
       (ts (fixed-pair-tilings model host
                               :result #'m65-insn-result
                               :target #'m65-target
                               :kind (lambda (k) (if (eq (car k) :reg) (m65-reg-kind (second k)) :effect))
                               :strategy :cover)))
  (print-pair-tilings model ts
                      :header (format nil "~(~A~) tiles: ~D (the cost of a tile: its cycles)"
                                      (m65-host-model) (length (m65-tiles)))
                      :verify-fn (lambda (name plan target traps samples)
                                   (declare (ignore traps))
                                   (verify-fixed-pair model host name plan target samples))
                      :samples 50
                      :summary-fn (lambda (rows)
                                    (format t "~D instructions with one result, ~D covered~%"
                                            (length rows) (count-if #'second rows)))))
