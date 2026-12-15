;; MIPS -> MIPS: the R5900 as its own host (the identity) and as the host of
;; the R3000A (the PS1's code on the PS2's EE); every covering checked
;; against the guest instruction on random inputs (src/isel/mips.lisp, src/isel/pair.lisp)
(in-package :isel)
(flet ((mips-tilings (guest host)
         (insn-pair-tilings guest (mips-pair-host guest host)
                            :result (lambda (i) (mips-guest-result guest i))
                            :uwidth t)))
  (dolist (pair '((isa.mips::r5900 isa.mips::r5900)
                  (isa.mips::r3000a isa.mips::r5900)))
    (destructuring-bind (guest host) pair
      (let* ((ts (mips-tilings guest host))
             (h (mips-host host))
             (img (mips-mips-image guest host)))
        (print-pair-tilings guest ts
                            :header (format nil "~(~A -> ~A~): ~D ~(~A~) tiles (no MIPS cost model: each costs 1, 2 if it can trap)"
                                            guest host (length (insn-tiles host)) host)
                            :verify-fn (lambda (name plan dest traps samples)
                                         (verify-insn-pair guest h name plan dest traps samples :image img))
                            :samples 50
                            :summary-label "instructions with one GPR result or a store"
                            :others-fn (lambda (others)
                                         (format t "no result to cover (control flow, other state...):~{ ~(~A~)~}~%"
                                                 (mapcar #'insn-name others))))
        (prove-report (format nil "~(~A -> ~A~)" guest host)
                      (prove-insn-pair guest h ts :image img
                                       :raw-fn (lambda (i)
                                                 (multiple-value-bind (dest e traps) (mips-guest-raw i)
                                                   (values dest e traps))))))))
  ;; how many of each model's instructions the pair covers, per instruction set (mipssets.lisp)
  (dolist (guest '(isa.mips::r5900 isa.mips::r3000a))
    (print-mips-coverage (format nil "~(~A~) -> r5900" guest) guest
                         (mapcar #'first (remove-if-not #'second (mips-tilings guest 'isa.mips::r5900))))))
