;;;; c12.lisp - CDC 12-bit -> CDC 12-bit: each model on itself, the 160 on the 160-A and on the 6000's PP; every covering checked on random state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
;; the one's complement axioms (host-cdc.lisp), each instance proved
(let ((*print-pretty* nil))
  (dolist (w '(12 18 60))
    (let ((m (1- (ash 1 w))))
      (dolist (x (list (list 'oc-ones `(ones ,w) `(- (ash 1 ,w) 1) nil)
                       (list 'oc-xor-ones `(wrap ,w (logxor x ,m)) `(wrap ,w (lognot x)) '((x . 72)))
                       (list 'oc-sub-borrow `(wrap ,w (- (wrap ,w a) (wrap ,w b) (b2i (< (wrap ,w a) (wrap ,w b)))))
                             `(wrap ,w (+ (wrap ,w a) (lognot (wrap ,w b)) (- 1 (b2i (< (wrap ,w a) (wrap ,w b))))))
                             '((a . 72) (b . 72)))))
        (format t "~(~A~) at ~D bits: ~(~A~)~%" (first x) w
                (car (prove-same (second x) (third x) :fields (fourth x))))))))
(flet ((run-pair (guest host)
         (let* ((h (c12-host host))
                (ts (fixed-pair-tilings guest h
                                        :result #'c12-insn-result
                                        :target #'c12-target
                                        :kind (lambda (k) (if (eq (car k) :reg) :a :effect))
                                        :strategy :cover-or-egraph)))
           (print-pair-tilings guest ts
                               :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the host's times)"
                                               guest host (length (c12-tiles host)) host)
                               :verify-fn (lambda (name plan target traps samples)
                                            (declare (ignore traps))
                                            (verify-fixed-pair guest h name plan target samples))
                               :samples 50
                               :summary-label "instructions with one result"
                               :others-fn (lambda (others)
                                            (format t "~D others: no result to cover (P, a channel, the central memory, a loop, two places)~%"
                                                    (length others)))))))
  (run-pair 'isa.cdc12::cdc160 'isa.cdc12::cdc160)
  (run-pair 'isa.cdc12::cdc160a 'isa.cdc12::cdc160a)
  (run-pair 'isa.cdc12::pp6000 'isa.cdc12::pp6000)
  (run-pair 'isa.cdc12::pp170 'isa.cdc12::pp170)
  (run-pair 'isa.cdc12::cdc160 'isa.cdc12::cdc160a)
  (run-pair 'isa.cdc12::cdc160 'isa.cdc12::pp6000))
