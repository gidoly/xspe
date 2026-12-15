;;;; mem.lisp - Toshiba MeP load, store, and bit-memory instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

;;; ---- Major 0: 16-bit register-indirect loads and stores (rm) ----

(defmep sb 2 "0000 rn:4 rm:4 1000"
  (:asm "sb" rn rm)
  (:doc "Store byte: mem8[rm] = rn")
  (set-mem 8 (reg gpr rm) (reg gpr rn)))

(defmep sh 2 "0000 rn:4 rm:4 1001"
  (:asm "sh" rn rm)
  (:doc "Store halfword: mem16[rm] = rn")
  (set-mem 16 (reg gpr rm) (reg gpr rn)))

(defmep sw 2 "0000 rn:4 rm:4 1010"
  (:asm "sw" rn rm)
  (:doc "Store word: mem32[rm] = rn")
  (set-mem 32 (reg gpr rm) (reg gpr rn)))

(defmep lbu 2 "0000 rn:4 rm:4 1011"
  (:asm "lbu" rn rm)
  (:doc "Load byte unsigned: rn = mem8[rm]")
  (set-reg gpr rn (mem 8 (reg gpr rm))))

(defmep lb 2 "0000 rn:4 rm:4 1100"
  (:asm "lb" rn rm)
  (:doc "Load byte sign-extended: rn = sext8(mem8[rm])")
  (set-reg gpr rn (wrap 32 (sext 8 (mem 8 (reg gpr rm))))))

(defmep lh 2 "0000 rn:4 rm:4 1101"
  (:asm "lh" rn rm)
  (:doc "Load halfword sign-extended: rn = sext16(mem16[rm])")
  (set-reg gpr rn (wrap 32 (sext 16 (mem 16 (reg gpr rm))))))

(defmep lw 2 "0000 rn:4 rm:4 1110"
  (:asm "lw" rn rm)
  (:doc "Load word: rn = mem32[rm]")
  (set-reg gpr rn (mem 32 (reg gpr rm))))

(defmep lhu 2 "0000 rn:4 rm:4 1111"
  (:asm "lhu" rn rm)
  (:doc "Load halfword unsigned: rn = mem16[rm]")
  (set-reg gpr rn (mem 16 (reg gpr rm))))

;;; ---- Major 2: 16-bit bit-memory and test-and-set ----

(defmep bsetm 2 "0010 0 imm3:3 rm:4 0000"
  (:asm "bsetm" rm imm3)
  (:doc "Bit set in memory byte: mem8[rm] |= (1 << imm3)")
  (let ((a (reg gpr rm)))
    (set-mem 8 a (logior (mem 8 a) (ash 1 imm3)))))

(defmep bclrm 2 "0010 0 imm3:3 rm:4 0001"
  (:asm "bclrm" rm imm3)
  (:doc "Bit clear in memory byte: mem8[rm] &= ~(1 << imm3)")
  (let ((a (reg gpr rm)))
    (set-mem 8 a (logand (mem 8 a) (logxor #xFF (ash 1 imm3))))))

(defmep bnotm 2 "0010 0 imm3:3 rm:4 0010"
  (:asm "bnotm" rm imm3)
  (:doc "Bit toggle in memory byte: mem8[rm] ^= (1 << imm3)")
  (let ((a (reg gpr rm)))
    (set-mem 8 a (logxor (mem 8 a) (ash 1 imm3)))))

(defmep btstm 2 "0010 0 imm3:3 rm:4 0011"
  (:asm "btstm" rm imm3)
  (:doc "Bit test in memory byte: r0 = mem8[rm] & (1 << imm3)")
  (set-reg gpr 0 (logand (mem 8 (reg gpr rm)) (ash 1 imm3))))

(defmep tas 2 "0010 rn:4 rm:4 0100"
  (:asm "tas" rn rm)
  (:doc "Test and set byte: rn = mem8[rm]; mem8[rm] = 1")
  (let ((a (reg gpr rm)))
    (set-reg gpr rn (mem 8 a))
    (set-mem 8 a 1)))

;;; ---- Major 4: 16-bit SP-relative and TP-relative word / byte loads & stores ----

(defmep sw_sp 2 "0100 rn:4 0 udisp5:5 10"
  (:asm "sw_sp" rn udisp5)
  (:doc "Store word SP-relative: mem32[sp + (udisp5 << 2)] = rn")
  (set-mem 32 (wrap 32 (+ (reg gpr 15) (ash udisp5 2))) (reg gpr rn)))

(defmep lw_sp 2 "0100 rn:4 0 udisp5:5 11"
  (:asm "lw_sp" rn udisp5)
  (:doc "Load word SP-relative: rn = mem32[sp + (udisp5 << 2)]")
  (set-reg gpr rn (mem 32 (wrap 32 (+ (reg gpr 15) (ash udisp5 2))))))

(defmep sw_tp 2 "0100 0 rn3:3 1 udisp5:5 10"
  (:asm "sw_tp" rn3 udisp5)
  (:doc "Store word TP-relative (r0..r7): mem32[tp + (udisp5 << 2)] = rn3")
  (set-mem 32 (wrap 32 (+ (reg gpr 13) (ash udisp5 2))) (reg gpr rn3)))

(defmep lw_tp 2 "0100 0 rn3:3 1 udisp5:5 11"
  (:asm "lw_tp" rn3 udisp5)
  (:doc "Load word TP-relative (r0..r7): rn3 = mem32[tp + (udisp5 << 2)]")
  (set-reg gpr rn3 (mem 32 (wrap 32 (+ (reg gpr 13) (ash udisp5 2))))))

(defmep lbu_tp 2 "0100 1 rn3:3 1 udisp7:7"
  (:asm "lbu_tp" rn3 udisp7)
  (:doc "Load byte unsigned TP-relative (r0..r7): rn3 = mem8[tp + udisp7]")
  (set-reg gpr rn3 (mem 8 (wrap 32 (+ (reg gpr 13) udisp7)))))

;;; ---- Major 8: 16-bit TP-relative byte & halfword loads & stores ----

(defmep sb_tp 2 "1000 0 rn3:3 0 udisp7:7"
  (:asm "sb_tp" rn3 udisp7)
  (:doc "Store byte TP-relative (r0..r7): mem8[tp + udisp7] = rn3")
  (set-mem 8 (wrap 32 (+ (reg gpr 13) udisp7)) (reg gpr rn3)))

(defmep sh_tp 2 "1000 0 rn3:3 1 udisp6:6 0"
  (:asm "sh_tp" rn3 udisp6)
  (:doc "Store halfword TP-relative (r0..r7): mem16[tp + (udisp6 << 1)] = rn3")
  (set-mem 16 (wrap 32 (+ (reg gpr 13) (ash udisp6 1))) (reg gpr rn3)))

(defmep lb_tp 2 "1000 1 rn3:3 0 udisp7:7"
  (:asm "lb_tp" rn3 udisp7)
  (:doc "Load byte signed TP-relative (r0..r7): rn3 = sext8(mem8[tp + udisp7])")
  (set-reg gpr rn3 (wrap 32 (sext 8 (mem 8 (wrap 32 (+ (reg gpr 13) udisp7)))))))

(defmep lh_tp 2 "1000 1 rn3:3 1 udisp6:6 0"
  (:asm "lh_tp" rn3 udisp6)
  (:doc "Load halfword signed TP-relative (r0..r7): rn3 = sext16(mem16[tp + (udisp6 << 1)])")
  (set-reg gpr rn3 (wrap 32 (sext 16 (mem 16 (wrap 32 (+ (reg gpr 13) (ash udisp6 1))))))))

(defmep lhu_tp 2 "1000 1 rn3:3 1 udisp6:6 1"
  (:asm "lhu_tp" rn3 udisp6)
  (:doc "Load halfword unsigned TP-relative (r0..r7): rn3 = mem16[tp + (udisp6 << 1)]")
  (set-reg gpr rn3 (mem 16 (wrap 32 (+ (reg gpr 13) (ash udisp6 1))))))

;;; ---- Major C: 32-bit 16-bit-displacement loads & stores disp16(rm) ----

(defmep sb_d16 4 "1100 rn:4 rm:4 1000 simm16:16"
  (:asm "sb_d16" rn rm simm16)
  (:doc "Store byte with 16-bit signed displacement: mem8[rm + sext16(simm16)] = rn")
  (set-mem 8 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))) (reg gpr rn)))

(defmep sh_d16 4 "1100 rn:4 rm:4 1001 simm16:16"
  (:asm "sh_d16" rn rm simm16)
  (:doc "Store halfword with 16-bit signed displacement: mem16[rm + sext16(simm16)] = rn")
  (set-mem 16 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))) (reg gpr rn)))

(defmep sw_d16 4 "1100 rn:4 rm:4 1010 simm16:16"
  (:asm "sw_d16" rn rm simm16)
  (:doc "Store word with 16-bit signed displacement: mem32[rm + sext16(simm16)] = rn")
  (set-mem 32 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))) (reg gpr rn)))

(defmep lbu_d16 4 "1100 rn:4 rm:4 1011 simm16:16"
  (:asm "lbu_d16" rn rm simm16)
  (:doc "Load byte unsigned with 16-bit signed displacement")
  (set-reg gpr rn (mem 8 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))))))

(defmep lb_d16 4 "1100 rn:4 rm:4 1100 simm16:16"
  (:asm "lb_d16" rn rm simm16)
  (:doc "Load byte signed with 16-bit signed displacement")
  (set-reg gpr rn (wrap 32 (sext 8 (mem 8 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))))))))

(defmep lh_d16 4 "1100 rn:4 rm:4 1101 simm16:16"
  (:asm "lh_d16" rn rm simm16)
  (:doc "Load halfword signed with 16-bit signed displacement")
  (set-reg gpr rn (wrap 32 (sext 16 (mem 16 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))))))))

(defmep lw_d16 4 "1100 rn:4 rm:4 1110 simm16:16"
  (:asm "lw_d16" rn rm simm16)
  (:doc "Load word with 16-bit signed displacement")
  (set-reg gpr rn (mem 32 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))))))

(defmep lhu_d16 4 "1100 rn:4 rm:4 1111 simm16:16"
  (:asm "lhu_d16" rn rm simm16)
  (:doc "Load halfword unsigned with 16-bit signed displacement")
  (set-reg gpr rn (mem 16 (wrap 32 (+ (reg gpr rm) (sext 16 simm16))))))

;;; ---- Major E: 32-bit 24-bit absolute word load & store ----

(defmep sw_abs 4 "1110 rn:4 addr6:6 10 addr16:16"
  (:asm "sw_abs" rn addr6 addr16)
  (:doc "Store word to 24-bit aligned absolute address: mem32[(addr16<<8)|(addr6<<2)] = rn")
  (set-mem 32 (logior (ash addr16 8) (ash addr6 2)) (reg gpr rn)))

(defmep lw_abs 4 "1110 rn:4 addr6:6 11 addr16:16"
  (:asm "lw_abs" rn addr6 addr16)
  (:doc "Load word from 24-bit aligned absolute address: rn = mem32[(addr16<<8)|(addr6<<2)]")
  (set-reg gpr rn (mem 32 (logior (ash addr16 8) (ash addr6 2)))))
