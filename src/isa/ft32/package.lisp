;;;; src/isa/ft32/package.lisp - FTDI FT32 32-bit RISC ISA package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ft32
  (:use :cl :core)
  (:export
   #:ft32
   #:make-ft32
   #:ft32-p
   #:copy-ft32
   #:ft32-r
   #:ft32-pc
   #:ft32-npc
   #:ft32-exc
   #:ft32-stop
   #:+r-fp+
   #:+r-cc+
   #:+r-sp+
   #:+cc-z+
   #:+cc-c+
   #:+cc-v+
   #:+cc-s+
   #:+cc-ge+
   #:+cc-g+
   #:+cc-a+
   #:+exc-none+
   #:+exc-illegal+
   #:+exc-divzero+
   #:+exc-halt+
   #:+exc-break+
   #:ft32-k15
   #:ft32-enc-k15
   #:ft32-flip
   #:ft32-cc-flags
   #:ft32-load
   #:ft32-store
   #:ft32-model-has
   #:defft32
   #:ft32-execute
   #:ft32-decode
   #:ft32-fetch
   #:ft32-step
   #:ft32-run
   #:ft32-start
   #:ft32-reset
   #:ft32-labels
   #:ft32-assemble
   #:ft32-load-program
   #:ft32-emit32
   #:ft32-emit-program
   #:ft32-insn-cost
   #:ft32-insn-cost-units
   #:+enc-refused+
   #:gpr))
