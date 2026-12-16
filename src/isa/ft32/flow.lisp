;;;; flow.lisp - FTDI FT32 branches, conditional jumps/calls, returns, and halt.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

;;; ---- Pattern #x00 (00000): TOC (direct jump / conditional jump / call / conditional call) ----

(defft32 toc "00000 cb:5 cr:2 cv:1 bt:1 pa:18"
  (:asm "toc" cb cr cv bt pa)
  (:doc "Transfer of control to pa<<2 if cr==3 or bit cb of reg(28+cr)==cv; pushes npc when bt==1")
  (let ((take (or (= cr 3)
                  (= (logand (ash (aref (ft32-r cpu) (+ 28 cr)) (- cb)) 1) cv))))
    (when take
      (when (= bt 1)
        (ft32-push-word cpu (ft32-npc cpu)))
      (branch-to (wrap 32 (ash pa 2))))))

;;; ---- Pattern #x01 (00001): TOCI (indirect jump / conditional jump / call / conditional call) ----

(defft32 toci "00001 cb:5 cr:2 cv:1 bt:1 --------- r2:5 ----"
  (:asm "toci" cb cr cv bt r2)
  (:doc "Indirect transfer of control to r2 if cr==3 or bit cb of reg(28+cr)==cv; pushes npc when bt==1")
  (let ((take (or (= cr 3)
                  (= (logand (ash (aref (ft32-r cpu) (+ 28 cr)) (- cb)) 1) cv))))
    (when take
      (when (= bt 1)
        (ft32-push-word cpu (ft32-npc cpu)))
      (branch-to (reg gpr r2)))))

;;; ---- Pattern #x14 (10100): RETURN and RETI ----

(defft32 ret "10100 0 --------------------------"
  (:asm "return")
  (:doc "Return from subroutine: pc = pop()")
  (branch-to (ft32-pop-word cpu)))

(defft32 reti "10100 1 --------------------------"
  (:asm "reti")
  (:doc "Return from interrupt: pc = pop()")
  (branch-to (ft32-pop-word cpu)))

;;; ---- Pattern #x0F (01111): HALT ----

(defft32 halt "01111 ---------------------------"
  (:asm "halt")
  (:doc "Halt FT32 processor")
  (setf (ft32-stop cpu) 1)
  (raise :halt))
