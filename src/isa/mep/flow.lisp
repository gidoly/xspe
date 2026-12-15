;;;; flow.lisp - Toshiba MeP branches, jumps, calls, returns, and hardware repeat loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

;;; ---- Major 1: 16-bit indirect jump and call ----

(defmep jmp_r 2 "0001 0000 rm:4 1110"
  (:asm "jmp_r" rm)
  (:doc "Jump indirect to address in rm")
  (branch-to (logand (reg gpr rm) #xFFFFFFFE)))

(defmep jsr 2 "0001 0000 rm:4 1111"
  (:asm "jsr" rm)
  (:doc "Jump subroutine indirect: lp = pc + 2; npc = rm & ~1")
  (setf (aref (mep-cr cpu) +cr-lp+) (wrap 32 (+ (insn-pc) 2)))
  (branch-to (logand (reg gpr rm) #xFFFFFFFE)))

;;; ---- Major 7: 16-bit return ----

(defmep ret 2 "0111 0000 0000 0010"
  (:asm "ret")
  (:doc "Return from subroutine: npc = lp & ~1")
  (branch-to (logand (aref (mep-cr cpu) +cr-lp+) #xFFFFFFFE)))

(defmep reti 2 "0111 0000 0001 0010"
  (:asm "reti")
  (:doc "Return from interrupt/exception: npc = epc & ~1")
  (branch-to (logand (aref (mep-cr cpu) +cr-epc+) #xFFFFFFFE)))

(defmep dret 2 "0111 0000 0101 0010"
  (:asm "dret")
  (:doc "Return from debug exception: npc = depc & ~1 (UNVERIFIED encoding)")
  (branch-to (logand (aref (mep-cr cpu) +cr-depc+) #xFFFFFFFE)))

;;; ---- Major A: 16-bit zero-test conditional branches ----

(defmep beqz 2 "1010 rn:4 disp7:7 0"
  (:asm "beqz" rn disp7)
  (:doc "Branch if rn == 0: npc = pc + (sext7(disp7) << 1)")
  (when (= (reg gpr rn) 0)
    (branch-to (pc-rel (ash (sext 7 disp7) 1)))))

(defmep bnez 2 "1010 rn:4 disp7:7 1"
  (:asm "bnez" rn disp7)
  (:doc "Branch if rn != 0: npc = pc + (sext7(disp7) << 1)")
  (when (/= (reg gpr rn) 0)
    (branch-to (pc-rel (ash (sext 7 disp7) 1)))))

;;; ---- Major B: 16-bit unconditional branch and call ----

(defmep bra 2 "1011 disp11:11 0"
  (:asm "bra" disp11)
  (:doc "Branch always: npc = pc + (sext11(disp11) << 1)")
  (branch-to (pc-rel (ash (sext 11 disp11) 1))))

(defmep bsr 2 "1011 disp11:11 1"
  (:asm "bsr" disp11)
  (:doc "Branch subroutine: lp = pc + 2; npc = pc + (sext11(disp11) << 1)")
  (setf (aref (mep-cr cpu) +cr-lp+) (wrap 32 (+ (insn-pc) 2)))
  (branch-to (pc-rel (ash (sext 11 disp11) 1))))

;;; ---- Major D: 32-bit 24-bit jump and call ----

(defmep jmp_24 4 "1101 1 imm7lo:7 1000 imm16hi:16"
  (:asm "jmp_24" imm7lo imm16hi)
  (:doc "Jump to 24-bit code address within current 256MB region")
  (branch-to (logior (logand (insn-pc) #xF0000000)
                     (ash imm16hi 8)
                     (ash imm7lo 1))))

(defmep bsr_24 4 "1101 1 imm7lo:7 1001 imm16hi:16"
  (:asm "bsr_24" imm7lo imm16hi)
  (:doc "Branch subroutine 24-bit relative: lp = pc + 4; npc = pc + sext24(disp)")
  (setf (aref (mep-cr cpu) +cr-lp+) (wrap 32 (+ (insn-pc) 4)))
  (branch-to (pc-rel (sext 24 (logior (ash imm16hi 8) (ash imm7lo 1))))))

;;; ---- Major E: 32-bit conditional branches and hardware repeat ----

(defmep beqi 4 "1110 rn:4 imm4:4 0000 disp16:16"
  (:asm "beqi" rn imm4 disp16)
  (:doc "Branch if rn == imm4")
  (when (= (reg gpr rn) imm4)
    (branch-to (pc-rel (ash (sext 16 disp16) 1)))))

(defmep beq 4 "1110 rn:4 rm:4 0001 disp16:16"
  (:asm "beq" rn rm disp16)
  (:doc "Branch if rn == rm")
  (when (= (reg gpr rn) (reg gpr rm))
    (branch-to (pc-rel (ash (sext 16 disp16) 1)))))

(defmep bnei 4 "1110 rn:4 imm4:4 0100 disp16:16"
  (:asm "bnei" rn imm4 disp16)
  (:doc "Branch if rn != imm4")
  (when (/= (reg gpr rn) imm4)
    (branch-to (pc-rel (ash (sext 16 disp16) 1)))))

(defmep bne 4 "1110 rn:4 rm:4 0101 disp16:16"
  (:asm "bne" rn rm disp16)
  (:doc "Branch if rn != rm")
  (when (/= (reg gpr rn) (reg gpr rm))
    (branch-to (pc-rel (ash (sext 16 disp16) 1)))))

(defmep bgei 4 "1110 rn:4 imm4:4 1000 disp16:16"
  (:asm "bgei" rn imm4 disp16)
  (:doc "Branch if signed rn >= imm4")
  (when (>= (sext 32 (reg gpr rn)) imm4)
    (branch-to (pc-rel (ash (sext 16 disp16) 1)))))

(defmep blti 4 "1110 rn:4 imm4:4 1100 disp16:16"
  (:asm "blti" rn imm4 disp16)
  (:doc "Branch if signed rn < imm4")
  (when (< (sext 32 (reg gpr rn)) imm4)
    (branch-to (pc-rel (ash (sext 16 disp16) 1)))))

(defmep repeat 4 "1110 rn:4 0000 1001 disp16:16"
  (:asm "repeat" rn disp16)
  (:doc "Hardware counted repeat: rpb = pc+4, rpe = pc + (sext16(disp16)<<1), rpc = rn")
  (setf (aref (mep-cr cpu) +cr-rpb+) (wrap 32 (+ (insn-pc) 4))
        (aref (mep-cr cpu) +cr-rpe+) (logand (wrap 32 (+ (insn-pc) (ash (sext 16 disp16) 1))) #xFFFFFFFE)
        (aref (mep-cr cpu) +cr-rpc+) (reg gpr rn)
        (mep-rep-active cpu) 1))

(defmep erepeat 4 "1110 0000 0001 1001 disp16:16"
  (:asm "erepeat" disp16)
  (:doc "Hardware endless repeat: rpb = pc+4, rpe = (pc + (sext16(disp16)<<1)) | 1")
  (setf (aref (mep-cr cpu) +cr-rpb+) (wrap 32 (+ (insn-pc) 4))
        (aref (mep-cr cpu) +cr-rpe+) (logior (wrap 32 (+ (insn-pc) (ash (sext 16 disp16) 1))) 1)
        (mep-rep-active cpu) 1))
