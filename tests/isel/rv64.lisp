;; RV64 -> RV64: the same description as guest and as host; every covering
;; checked against the guest instruction on random inputs (src/isel/pair.lisp)
(in-package :isel)
(let* ((h (insn-host 'isa.rv64::rv64))
       (ts (insn-pair-tilings 'isa.rv64::rv64 h)))
  (print-pair-tilings 'isa.rv64::rv64 ts
                      :header (format nil "rv64 tiles: ~D (no rv64 cost model: each costs 1)"
                                      (length (insn-tiles 'isa.rv64::rv64)))
                      :verify-fn (lambda (name plan dest traps samples)
                                   (declare (ignore traps))
                                   (verify-insn-pair 'isa.rv64::rv64 h name plan dest nil samples))
                      :samples 50
                      :summary-label "instructions with one GPR result or a store"
                      :others-fn (lambda (others)
                                   (format t "no result to cover (control flow...):~{ ~(~A~)~}~%"
                                           (mapcar #'insn-name others)))))
