;;;; c60.lisp - CDC 60-bit -> CDC 60-bit: the 6600 and the 865 on themselves, the 6600's code on the 865; every covering checked on random state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(flet ((run-pair (guest host)
         (let ((*sx-state-view* t))
           (let* ((h (c60-host host))
                  (ts (insn-pair-tilings guest h :uwidth t))
                  (proofs (prove-insn-pair guest h ts)))
             (print-pair-tilings guest ts
                                 :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the 6600's unit times)"
                                                 guest host (length (c60-tiles host)) host)
                                 :verify-fn (lambda (name plan dest traps samples)
                                              (verify-insn-pair guest h name plan dest traps samples
                                                               :files (operand-files guest)
                                                               :slots (guest-slots guest)))
                                 :prove-fn (lambda (name) (second (find name proofs :key #'first)))
                                 :traps-p nil
                                 :samples 50
                                 :summary-label "instructions with results (X, A or B registers, or a store)"
                                 :others-fn (lambda (others)
                                              (format t "~D others: no results to cover~{ ~(~A~)~}~%"
                                                      (length others) (mapcar #'insn-name others))))))))
  (run-pair 'isa.cdc60::cdc6600 'isa.cdc60::cdc6600)
  (run-pair 'isa.cdc60::cyber865 'isa.cdc60::cyber865)
  (run-pair 'isa.cdc60::cdc6600 'isa.cdc60::cyber865))
