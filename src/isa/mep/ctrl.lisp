;;;; ctrl.lisp - Toshiba MeP control register, control bus, interrupt, and system instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

;;; ---- Major 7: 16-bit system, interrupt, and control register transfers ----

(defmep di 2 "0111 0000 0000 0000"
  (:asm "di")
  (:doc "Disable interrupts: clear PSW.IEC (bit 0)")
  (setf (aref (mep-cr cpu) +cr-psw+)
        (logand (aref (mep-cr cpu) +cr-psw+) (logxor #xFFFFFFFF +psw-iec+))))

(defmep ei 2 "0111 0000 0001 0000"
  (:asm "ei")
  (:doc "Enable interrupts: set PSW.IEC (bit 0)")
  (setf (aref (mep-cr cpu) +cr-psw+)
        (logior (aref (mep-cr cpu) +cr-psw+) +psw-iec+)))

(defmep syncm 2 "0111 0000 0001 0001"
  (:asm "syncm")
  (:doc "Synchronize memory (architectural barrier)")
  nil)

(defmep halt 2 "0111 0000 0010 0010"
  (:asm "halt")
  (:doc "Halt processor")
  (setf (mep-stop cpu) 1)
  (raise :halt))

(defmep brk 2 "0111 0000 0011 0010"
  (:asm "break")
  (:doc "Software breakpoint")
  (raise :break))

(defmep dbreak 2 "0111 0000 0100 0010"
  (:asm "dbreak")
  (:doc "Debug breakpoint (UNVERIFIED encoding)")
  (raise :dbreak))

(defmep sleep 2 "0111 0000 0110 0010"
  (:asm "sleep")
  (:doc "Enter low-power sleep mode")
  (setf (mep-stop cpu) 1)
  (raise :sleep))

(defmep swi 2 "0111 0000 00 imm2:2 0110"
  (:asm "swi" imm2)
  (:doc "Software interrupt (2-bit vector 0..3)")
  (setf (mep-swi-num cpu) imm2
        (aref (mep-cr cpu) +cr-epc+) (wrap 32 (+ (insn-pc) 2)))
  (raise :swi))

(defmep stc 2 "0111 rn:4 crlo:4 100 crhi:1"
  (:asm "stc" rn crlo crhi)
  (:doc "Store GPR rn into control register (crhi<<4)|crlo")
  (mep-write-cr cpu (logior (ash crhi 4) crlo) (reg gpr rn)))

(defmep ldc 2 "0111 rn:4 crlo:4 101 crhi:1"
  (:asm "ldc" rn crlo crhi)
  (:doc "Load control register (crhi<<4)|crlo into GPR rn")
  (set-reg gpr rn (mep-read-cr cpu (logior (ash crhi 4) crlo))))

(defmep cache 2 "0111 imm4:4 rm:4 0111"
  (:asm "cache" imm4 rm)
  (:doc "Cache maintenance operation (architectural no-op in interpreter; UNVERIFIED encoding)")
  (progn imm4 rm nil))

;;; ---- Major F: 32-bit control bus load and store ----

(defmep stcb 4 "1111 rn:4 0000 0100 cbus16:16"
  (:asm "stcb" rn cbus16)
  (:doc "Store GPR rn to 16-bit control bus address cbus16")
  (setf (aref (mep-cbus cpu) (logand cbus16 #xFF)) (reg gpr rn)))

(defmep ldcb 4 "1111 rn:4 0001 0100 cbus16:16"
  (:asm "ldcb" rn cbus16)
  (:doc "Load 32-bit word from control bus address cbus16 into GPR rn")
  (set-reg gpr rn (aref (mep-cbus cpu) (logand cbus16 #xFF))))
