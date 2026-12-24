;;;; abi.lisp - the SPU's registers and its calls (DEFABI, src/core/abi.lisp), for the code that the recompiler writes for one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Beside core's ABIs and not among them: each plan search has core/abi.lisp in its name, and no search reads this. Loaded by
;;;; who derives a register map of an SPU's (src/rec/spumap.lisp).

(in-package :core)

;; one file of 128, for numbers and vectors alike
(defabi-isa-numbered spu "R" 128)

;; the Cell's SPUs, for an SPE's own programs and for what the recompiler writes for one (src/rec/spurun.lisp): a register of 128
;; bits each, a number in its first word; the caller's R2 is nobody's across a call, R75 to R79 neither
(defabi cell-spu :isa spu :ref "[SPUABI] *(unverified: from memory)*"
  :unwind :flag
  :host t
  :word-bits 32
  :sp "R1" :grows :down :align 16 :red-zone 0
  :fp nil :link "R0"
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15" "R16" "R17" "R18" "R19"
               "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31" "R32" "R33" "R34" "R35"
               "R36" "R37" "R38" "R39" "R40" "R41" "R42" "R43" "R44" "R45" "R46" "R47" "R48" "R49" "R50" "R51"
               "R52" "R53" "R54" "R55" "R56" "R57" "R58" "R59" "R60" "R61" "R62" "R63" "R64" "R65" "R66" "R67"
               "R68" "R69" "R70" "R71" "R72" "R73" "R74"))
  :results (:int ("R3"))
  :callee-saved ("R80" "R81" "R82" "R83" "R84" "R85" "R86" "R87" "R88" "R89" "R90" "R91" "R92" "R93" "R94" "R95"
                 "R96" "R97" "R98" "R99" "R100" "R101" "R102" "R103" "R104" "R105" "R106" "R107" "R108" "R109"
                 "R110" "R111" "R112" "R113" "R114" "R115" "R116" "R117" "R118" "R119" "R120" "R121" "R122"
                 "R123" "R124" "R125" "R126" "R127")
  :reserved ())
