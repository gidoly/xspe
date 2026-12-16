;;;; flow.lisp - Microchip PIC control flow, calls, returns, banking, and system instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(defpic nop "00 0000 0000 000000"
  (:asm)
  (:doc "No Operation")
  nil)

(defpic reset "00 0000 0000 000001"
  (:asm)
  (:doc "Software Device Reset")
  (setf (pic-status cpu) #x18
        (pic-pclath cpu) 0
        (pic-bsr cpu) 0
        (pic-intcon cpu) 0
        (pic-sp cpu) 0
        (pic-skip cpu) 0
        (pic-npc cpu) 0))

(defpic return "00 0000 0000 001000"
  (:asm)
  (:doc "Return from Subroutine")
  (setf (pic-npc cpu) (pic-pop cpu)))

(defpic retfie "00 0000 0000 001001"
  (:asm)
  (:doc "Return from Interrupt")
  (setf (pic-intcon cpu) (logior (pic-intcon cpu) #x80)
        (pic-npc cpu) (pic-pop cpu)))

(defpic callw "00 0000 0000 001010"
  (:asm)
  (:doc "Subroutine Call with W and PCLATH")
  (pic-push cpu (pic-npc cpu))
  (setf (pic-npc cpu) (logior (ash (logand (pic-pclath cpu) #x1F) 8) (pic-w cpu))))

(defpic brw "00 0000 0000 001011"
  (:asm)
  (:doc "Relative Branch with W")
  (setf (pic-npc cpu) (logand (+ (pic-npc cpu) (pic-w cpu)) #x7FFF)))

(defpic movlb "00 0000 0000 1 k:5"
  (:asm k)
  (:doc "Move Literal to BSR")
  (setf (pic-bsr cpu) (logand k #x1F)))

(defpic sleep "00 0000 0001 100011"
  (:asm)
  (:doc "Go into Standby Mode")
  ;; Clear nPD (bit 3), set nTO (bit 4)
  (setf (pic-status cpu) (logior (logand (pic-status cpu) #xF7) #x10)
        (pic-stop cpu) 1))

(defpic clrwdt "00 0000 0001 100100"
  (:asm)
  (:doc "Clear Watchdog Timer")
  ;; Set nPD (bit 3) and nTO (bit 4)
  (setf (pic-status cpu) (logior (pic-status cpu) #x18)))

(defpic call "00 100 k:11"
  (:asm k)
  (:doc "Subroutine Call")
  (pic-push cpu (pic-npc cpu))
  (setf (pic-npc cpu) (logior (ash (logand (pic-pclath cpu) #x18) 8) k)))

(defpic goto "00 101 k:11"
  (:asm k)
  (:doc "Unconditional Branch")
  (setf (pic-npc cpu) (logior (ash (logand (pic-pclath cpu) #x18) 8) k)))

(defpic movlp "00 1100 011 k:7"
  (:asm k)
  (:doc "Move Literal to PCLATH")
  (setf (pic-pclath cpu) (logand k #x1F)))

(defpic bra "00 1100 1 k:9"
  (:asm (s9 k))
  (:doc "Relative Branch")
  (setf (pic-npc cpu) (logand (+ (the (signed-byte 32) (pic-npc cpu)) (sext 9 k)) #x7FFF)))

(defpic retlw "00 1101 00 k:8"
  (:asm k)
  (:doc "Return with Literal in W")
  (setf (pic-w cpu) k
        (pic-npc cpu) (pic-pop cpu)))
