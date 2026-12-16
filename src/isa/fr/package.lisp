;;;; src/isa/fr/package.lisp - Fujitsu FR / FR60 32-bit big-endian RISC ISA package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.fr
  (:use :cl :core)
  (:export
   #:fr
   #:make-fr
   #:fr-p
   #:copy-fr
   #:fr-r
   #:fr-pc
   #:fr-npc
   #:fr-ps
   #:fr-tbr
   #:fr-rp
   #:fr-ssp
   #:fr-usp
   #:fr-mdh
   #:fr-mdl
   #:fr-ds-active
   #:fr-ds-target
   #:fr-exc
   #:fr-stop
   #:+exc-none+
   #:+exc-illegal+
   #:+exc-halt+
   #:+exc-undescribed+
   #:fr-model-has
   #:fr-decode
   #:fr-execute
   #:fr-step
   #:fr-run
   #:fr-start
   #:fr-reset
   #:fr-labels
   #:fr-assemble
   #:fr-emit
   #:fr-insn-cost-units
   #:+enc-refused+
   #:gpr
   #:ps))
