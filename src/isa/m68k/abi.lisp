;;;; abi.lisp - Motorola 680x0 System V ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa m68k
  :gprs ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7")
  :dwarf ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7"))

;; Motorola 680x0 System V / SVR4 ABI: arguments on stack, D0/D1 (or A0 for pointer) result,
;; A7 SP (2-byte aligned, 4-byte preferred), A6 optional FP, D2-D7/A2-A6 callee-saved;
;; ILP32 with 2-byte max alignment, signed char, 12-byte 68881 extended long double.
(defabi m68k-sysv :isa m68k :ref "[M68KPRM] / SVR4 m68k psABI"
  :unwind :flag
  :word-bits 32
  :sp "A7" :grows :down :align 4 :red-zone 0
  :fp "A6" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("D0" "D1") :float ("FP0"))
  :callee-saved ("D2" "D3" "D4" "D5" "D6" "D7" "A2" "A3" "A4" "A5" "A6")
  :c-model (:char-signed t :ldouble 12 :max-align 2)
  :object-model nil)
