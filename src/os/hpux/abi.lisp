;;;; abi.lisp - HP-UX's calling conventions: 32-bit PA-RISC, and 64-bit Itanium.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PA-RISC from [PARUN32] 2.2 and 2.5; the floating-point argument registers, which depend on the argument words
;;;; (table 5), are not declared. Itanium from [IA64CONV] chapters 5 and 8; HP-UX's use of its LP64 model
;;;; *(unverified: from memory)*. The 32-bit Itanium model and 64-bit PA-RISC are not declared.

(in-package :core)

;; the stack grows to higher addresses
(defabi hpux-pa32 :isa hppa :ref "[PARUN32] 2.2, 2.5"
  :word-bits 32
  :sp "GR30" :grows :up :align 64 :red-zone 0
  :link "GR2"
  :args (:int ("GR26" "GR25" "GR24" "GR23"))
  :results (:int ("GR28" "GR29") :float ("FR4"))
  :struct-result "GR28"
  :callee-saved ("GR3" "GR4" "GR5" "GR6" "GR7" "GR8" "GR9" "GR10" "GR11" "GR12" "GR13" "GR14" "GR15" "GR16"
                 "GR17" "GR18")
  :reserved ((:zero "GR0") (:gp "GR27")))

(defabi hpux-ia64 :isa ia64 :ref "[IA64CONV] 5, 8.5, 8.6"
  :word-bits 64
  :sp "R12" :grows :down :align 16 :red-zone 0
  :link "B0"
  :args (:int ("OUT0" "OUT1" "OUT2" "OUT3" "OUT4" "OUT5" "OUT6" "OUT7")
         :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :results (:int ("R8" "R9" "R10" "R11") :float ("F8"))
  :struct-result "R8"
  :callee-saved ("R4" "R5" "R6" "R7")
  :reserved ((:zero "R0") (:gp "R1") (:tls "R13")))
