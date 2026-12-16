;;;; src/isa/fr/mem.lisp - Fujitsu FR / FR60 loads, stores, direct addressing, LDM/STM, ENTER/LEAVE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

;;; ---- Loads (13) ----

(definsn fr ld_ind "00000100 rj:4 ri:4"
  (:asm "ld" rj ri)
  (:doc "Ri <- word @Rj.")
  (set-reg gpr ri (mem 32 (logand (reg gpr rj) #xFFFFFFFC))))

(definsn fr ld_idx "00000000 rj:4 ri:4"
  (:asm "ld" rj ri)
  (:doc "Ri <- word @(R13+Rj).")
  (set-reg gpr ri (mem 32 (logand (+ (reg gpr 13) (reg gpr rj)) #xFFFFFFFC))))

(definsn fr ld_fp "0010 ri:4 o8:8"
  (:asm "ld" (simm o8) ri)
  (:doc "Ri <- word @(R14 + sext(o8)*4).")
  (set-reg gpr ri (mem 32 (logand (+ (reg gpr 14) (* 4 (sext 8 o8))) #xFFFFFFFC))))

(definsn fr ld_sp "00000011 u4:4 ri:4"
  (:asm "ld" (imm u4) ri)
  (:doc "Ri <- word @(R15 + u4*4).")
  (set-reg gpr ri (mem 32 (logand (+ (reg gpr 15) (* 4 u4)) #xFFFFFFFC))))

(definsn fr ld_pop "00000111 0000 ri:4"
  (:asm "ld @r15+," ri)
  (:doc "Pop word at R15 into Ri, R15 += 4.")
  (let ((sp (reg gpr 15)))
    (set-reg gpr ri (mem 32 (logand sp #xFFFFFFFC)))
    (set-reg gpr 15 (wrap 32 (+ sp 4)))))

(definsn fr ld_pop_rs "00000111 1000 rs:4"
  (:asm "ld @r15+," rs)
  (:doc "Pop word at R15 into dedicated register Rs, R15 += 4.")
  (let* ((sp (reg gpr 15))
         (v (mem 32 (logand sp #xFFFFFFFC))))
    (set-reg gpr 15 (wrap 32 (+ sp 4)))
    (fr-set-rs cpu rs v)))

(definsn fr ld_pop_ps "00000111 1001 0000"
  (:asm "ld @r15+,ps")
  (:doc "Pop word at R15 into PS, R15 += 4.")
  (let* ((sp (reg gpr 15))
         (v (mem 32 (logand sp #xFFFFFFFC))))
    (set-reg gpr 15 (wrap 32 (+ sp 4)))
    (fr-set-ps cpu v)))

(definsn fr lduh_ind "00000101 rj:4 ri:4"
  (:asm "lduh" rj ri)
  (:doc "Ri <- extu(16, @Rj).")
  (set-reg gpr ri (mem 16 (logand (reg gpr rj) #xFFFFFFFE))))

(definsn fr lduh_idx "00000001 rj:4 ri:4"
  (:asm "lduh" rj ri)
  (:doc "Ri <- extu(16, @(R13+Rj)).")
  (set-reg gpr ri (mem 16 (logand (+ (reg gpr 13) (reg gpr rj)) #xFFFFFFFE))))

(definsn fr lduh_fp "0100 ri:4 o8:8"
  (:asm "lduh" (simm o8) ri)
  (:doc "Ri <- extu(16, @(R14 + sext(o8)*2)).")
  (set-reg gpr ri (mem 16 (logand (+ (reg gpr 14) (* 2 (sext 8 o8))) #xFFFFFFFE))))

(definsn fr ldub_ind "00000110 rj:4 ri:4"
  (:asm "ldub" rj ri)
  (:doc "Ri <- extu(8, @Rj).")
  (set-reg gpr ri (mem 8 (reg gpr rj))))

(definsn fr ldub_idx "00000010 rj:4 ri:4"
  (:asm "ldub" rj ri)
  (:doc "Ri <- extu(8, @(R13+Rj)).")
  (set-reg gpr ri (mem 8 (wrap 32 (+ (reg gpr 13) (reg gpr rj))))))

(definsn fr ldub_fp "0110 ri:4 o8:8"
  (:asm "ldub" (simm o8) ri)
  (:doc "Ri <- extu(8, @(R14 + sext(o8))).")
  (set-reg gpr ri (mem 8 (wrap 32 (+ (reg gpr 14) (sext 8 o8))))))

;;; ---- Stores (13) ----

(definsn fr st_ind "00010100 rj:4 ri:4"
  (:asm "st" ri rj)
  (:doc "Store word Ri to @Rj.")
  (set-mem 32 (logand (reg gpr rj) #xFFFFFFFC) (reg gpr ri)))

(definsn fr st_idx "00010000 rj:4 ri:4"
  (:asm "st" ri rj)
  (:doc "Store word Ri to @(R13+Rj).")
  (set-mem 32 (logand (+ (reg gpr 13) (reg gpr rj)) #xFFFFFFFC) (reg gpr ri)))

(definsn fr st_fp "0011 ri:4 o8:8"
  (:asm "st" ri (simm o8))
  (:doc "Store word Ri to @(R14 + sext(o8)*4).")
  (set-mem 32 (logand (+ (reg gpr 14) (* 4 (sext 8 o8))) #xFFFFFFFC) (reg gpr ri)))

(definsn fr st_sp "00010011 u4:4 ri:4"
  (:asm "st" ri (imm u4))
  (:doc "Store word Ri to @(R15 + u4*4).")
  (set-mem 32 (logand (+ (reg gpr 15) (* 4 u4)) #xFFFFFFFC) (reg gpr ri)))

(definsn fr st_push "00010111 0000 ri:4"
  (:asm "st" ri "@-r15")
  (:doc "R15 -= 4, push word Ri.")
  (let ((sp (wrap 32 (- (reg gpr 15) 4))))
    (set-reg gpr 15 sp)
    (set-mem 32 (logand sp #xFFFFFFFC) (reg gpr ri))))

(definsn fr st_push_rs "00010111 1000 rs:4"
  (:asm "st" rs "@-r15")
  (:doc "R15 -= 4, push dedicated register Rs.")
  (let ((v (fr-get-rs cpu rs))
        (sp (wrap 32 (- (reg gpr 15) 4))))
    (set-reg gpr 15 sp)
    (set-mem 32 (logand sp #xFFFFFFFC) v)))

(definsn fr st_push_ps "00010111 1001 0000"
  (:asm "st ps,@-r15")
  (:doc "R15 -= 4, push PS.")
  (let ((v (fr-ps cpu))
        (sp (wrap 32 (- (reg gpr 15) 4))))
    (set-reg gpr 15 sp)
    (set-mem 32 (logand sp #xFFFFFFFC) v)))

(definsn fr sth_ind "00010101 rj:4 ri:4"
  (:asm "sth" ri rj)
  (:doc "Store halfword Ri[15:0] to @Rj.")
  (set-mem 16 (logand (reg gpr rj) #xFFFFFFFE) (logand (reg gpr ri) #xFFFF)))

(definsn fr sth_idx "00010001 rj:4 ri:4"
  (:asm "sth" ri rj)
  (:doc "Store halfword Ri[15:0] to @(R13+Rj).")
  (set-mem 16 (logand (+ (reg gpr 13) (reg gpr rj)) #xFFFFFFFE)
           (logand (reg gpr ri) #xFFFF)))

(definsn fr sth_fp "0101 ri:4 o8:8"
  (:asm "sth" ri (simm o8))
  (:doc "Store halfword Ri[15:0] to @(R14 + sext(o8)*2).")
  (set-mem 16 (logand (+ (reg gpr 14) (* 2 (sext 8 o8))) #xFFFFFFFE)
           (logand (reg gpr ri) #xFFFF)))

(definsn fr stb_ind "00010110 rj:4 ri:4"
  (:asm "stb" ri rj)
  (:doc "Store byte Ri[7:0] to @Rj.")
  (set-mem 8 (reg gpr rj) (logand (reg gpr ri) #xFF)))

(definsn fr stb_idx "00010010 rj:4 ri:4"
  (:asm "stb" ri rj)
  (:doc "Store byte Ri[7:0] to @(R13+Rj).")
  (set-mem 8 (wrap 32 (+ (reg gpr 13) (reg gpr rj))) (logand (reg gpr ri) #xFF)))

(definsn fr stb_fp "0111 ri:4 o8:8"
  (:asm "stb" ri (simm o8))
  (:doc "Store byte Ri[7:0] to @(R14 + sext(o8)).")
  (set-mem 8 (wrap 32 (+ (reg gpr 14) (sext 8 o8))) (logand (reg gpr ri) #xFF)))

;;; ---- Direct Addressing DMOV (14) ----

(definsn fr dmov_ldr "00001000 dir8:8"
  (:asm "dmov" (imm dir8) "r13")
  (:doc "R13 <- word @(dir8 * 4).")
  (set-reg gpr 13 (mem 32 (* 4 dir8))))

(definsn fr dmov_str "00011000 dir8:8"
  (:asm "dmov r13," (imm dir8))
  (:doc "@(dir8 * 4) <- word R13.")
  (set-mem 32 (* 4 dir8) (reg gpr 13)))

(definsn fr dmov_ldm "00001100 dir8:8"
  (:asm "dmov" (imm dir8) "@r13+")
  (:doc "@R13 <- @(dir8 * 4), R13 += 4.")
  (let ((ea (logand (reg gpr 13) #xFFFFFFFC)))
    (set-mem 32 ea (mem 32 (* 4 dir8)))
    (set-reg gpr 13 (wrap 32 (+ (reg gpr 13) 4)))))

(definsn fr dmov_stm "00011100 dir8:8"
  (:asm "dmov @r13+," (imm dir8))
  (:doc "@(dir8 * 4) <- @R13, R13 += 4.")
  (let ((ea (logand (reg gpr 13) #xFFFFFFFC)))
    (set-mem 32 (* 4 dir8) (mem 32 ea))
    (set-reg gpr 13 (wrap 32 (+ (reg gpr 13) 4)))))

(definsn fr dmov_push "00001011 dir8:8"
  (:asm "dmov" (imm dir8) "@-r15")
  (:doc "R15 -= 4, @R15 <- @(dir8 * 4).")
  (let ((sp (wrap 32 (- (reg gpr 15) 4))))
    (set-reg gpr 15 sp)
    (set-mem 32 (logand sp #xFFFFFFFC) (mem 32 (* 4 dir8)))))

(definsn fr dmov_pop "00011011 dir8:8"
  (:asm "dmov @r15+," (imm dir8))
  (:doc "@(dir8 * 4) <- @R15, R15 += 4.")
  (let ((sp (reg gpr 15)))
    (set-mem 32 (* 4 dir8) (mem 32 (logand sp #xFFFFFFFC)))
    (set-reg gpr 15 (wrap 32 (+ sp 4)))))

(definsn fr dmovh_ldr "00001001 dir8:8"
  (:asm "dmovh" (imm dir8) "r13")
  (:doc "R13 <- extu(16, @(dir8 * 2)).")
  (set-reg gpr 13 (mem 16 (* 2 dir8))))

(definsn fr dmovh_str "00011001 dir8:8"
  (:asm "dmovh r13," (imm dir8))
  (:doc "@(dir8 * 2) <- R13[15:0].")
  (set-mem 16 (* 2 dir8) (logand (reg gpr 13) #xFFFF)))

(definsn fr dmovh_ldm "00001101 dir8:8"
  (:asm "dmovh" (imm dir8) "@r13+")
  (:doc "@R13 <- halfword @(dir8 * 2), R13 += 2.")
  (let ((ea (logand (reg gpr 13) #xFFFFFFFE)))
    (set-mem 16 ea (mem 16 (* 2 dir8)))
    (set-reg gpr 13 (wrap 32 (+ (reg gpr 13) 2)))))

(definsn fr dmovh_stm "00011101 dir8:8"
  (:asm "dmovh @r13+," (imm dir8))
  (:doc "@(dir8 * 2) <- halfword @R13, R13 += 2.")
  (let ((ea (logand (reg gpr 13) #xFFFFFFFE)))
    (set-mem 16 (* 2 dir8) (mem 16 ea))
    (set-reg gpr 13 (wrap 32 (+ (reg gpr 13) 2)))))

(definsn fr dmovb_ldr "00001010 dir8:8"
  (:asm "dmovb" (imm dir8) "r13")
  (:doc "R13 <- extu(8, @dir8).")
  (set-reg gpr 13 (mem 8 dir8)))

(definsn fr dmovb_str "00011010 dir8:8"
  (:asm "dmovb r13," (imm dir8))
  (:doc "@dir8 <- R13[7:0].")
  (set-mem 8 dir8 (logand (reg gpr 13) #xFF)))

(definsn fr dmovb_ldm "00001110 dir8:8"
  (:asm "dmovb" (imm dir8) "@r13+")
  (:doc "@R13 <- byte @dir8, R13 += 1.")
  (let ((ea (reg gpr 13)))
    (set-mem 8 ea (mem 8 dir8))
    (set-reg gpr 13 (wrap 32 (+ ea 1)))))

(definsn fr dmovb_stm "00011110 dir8:8"
  (:asm "dmovb @r13+," (imm dir8))
  (:doc "@dir8 <- byte @R13, R13 += 1.")
  (let ((ea (reg gpr 13)))
    (set-mem 8 dir8 (mem 8 ea))
    (set-reg gpr 13 (wrap 32 (+ ea 1)))))

;;; ---- Multi-Load/Store & ENTER / LEAVE ----

(definsn fr ldm0 "10001100 reglist:8"
  (:asm "ldm0" (imm reglist))
  (:doc "Pop selected R0..R7 registers from @R15+ (bit0=R0 .. bit7=R7).")
  (dotimes (k 8)
    (when (logbitp k reglist)
      (let ((sp (reg gpr 15)))
        (set-reg gpr k (mem 32 (logand sp #xFFFFFFFC)))
        (set-reg gpr 15 (wrap 32 (+ sp 4)))))))

(definsn fr ldm1 "10001101 reglist:8"
  (:asm "ldm1" (imm reglist))
  (:doc "Pop selected R8..R15 registers from @R15+ (bit0=R8 .. bit7=R15).")
  (dotimes (k 8)
    (when (logbitp k reglist)
      (let ((sp (reg gpr 15)))
        (set-reg gpr (+ 8 k) (mem 32 (logand sp #xFFFFFFFC)))
        (set-reg gpr 15 (wrap 32 (+ sp 4)))))))

(definsn fr stm0 "10001110 reglist:8"
  (:asm "stm0" (imm reglist))
  (:doc "Push selected R0..R7 registers to @-R15 (bit0=R7 .. bit7=R0).")
  (dotimes (k 8)
    (when (logbitp k reglist)
      (let ((sp (wrap 32 (- (reg gpr 15) 4))))
        (set-reg gpr 15 sp)
        (set-mem 32 (logand sp #xFFFFFFFC) (reg gpr (- 7 k)))))))

(definsn fr stm1 "10001111 reglist:8"
  (:asm "stm1" (imm reglist))
  (:doc "Push selected R8..R15 registers to @-R15 (bit0=R15 .. bit7=R8).")
  (dotimes (k 8)
    (when (logbitp k reglist)
      (let ((sp (wrap 32 (- (reg gpr 15) 4))))
        (set-reg gpr 15 sp)
        (set-mem 32 (logand sp #xFFFFFFFC) (reg gpr (- 15 k)))))))

(definsn fr enter "00001111 u8:8"
  (:asm "enter" (imm u8))
  (:doc "R15-=4; @R15<-R14; R14<-R15; R15-=u8*4.")
  (let ((sp1 (wrap 32 (- (reg gpr 15) 4))))
    (set-mem 32 (logand sp1 #xFFFFFFFC) (reg gpr 14))
    (set-reg gpr 14 sp1)
    (set-reg gpr 15 (wrap 32 (- sp1 (* 4 u8))))))

(definsn fr leave "10011111 1001 0000"
  (:asm "leave")
  (:doc "R15<-R14+4; R14<-@(R14).")
  (let ((fp (reg gpr 14)))
    (set-reg gpr 15 (wrap 32 (+ fp 4)))
    (set-reg gpr 14 (mem 32 (logand fp #xFFFFFFFC)))))
