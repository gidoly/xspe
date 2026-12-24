;;;; abi.lisp - AIX's PowerPC linkage convention, 32-bit and 64-bit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [AIXLINK] only. The page gives GPR13 as reserved in the 64-bit environment and nonvolatile GPR14 to GPR31;
;;;; it gives no role to the 32-bit GPR13, so none is declared. Vector registers, the parameter area's size and the
;;;; object model are not declared.

(in-package :core)

(defabi aix-ppc32 :isa ppc :ref "[AIXLINK]"
  :word-bits 32
  :sp "R1" :grows :down :align 16 :red-zone 220
  :link :lr
  :frame (:linkage 24 :lr-caller-off 8 :toc-save 20)
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13"))
  :results (:int ("R3" "R4") :float ("F1"))
  :callee-saved ("R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28"
                 "R29" "R30" "R31")
  :reserved ((:toc "R2")))

(defabi aix-ppc64 :isa ppc :ref "[AIXLINK]"
  :word-bits 64
  :sp "R1" :grows :down :align 16 :red-zone 288
  :link :lr
  :frame (:linkage 48 :lr-caller-off 16 :toc-save 40)
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13"))
  :results (:int ("R3") :float ("F1"))
  :callee-saved ("R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28"
                 "R29" "R30" "R31")
  :reserved ((:toc "R2") (:platform "R13")))
