;; RV64 -> RV64: every covering proved (src/isel/pair.lisp)
(in-package :isel)
(let ((h (insn-host 'isa.rv64::rv64)))
  (prove-report "rv64 -> rv64" (prove-insn-pair 'isa.rv64::rv64 h (insn-pair-tilings 'isa.rv64::rv64 h))))
