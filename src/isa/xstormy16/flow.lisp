;;;; flow.lisp - Xstormy16 branches, jumps, calls, returns, and system control.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

;;; ---- Helpers ----

(defmacro st-branch-cond (cond4 target)
  `(when (st-cond-p ,cond4 (psw-reg))
     (branch-to (wrap 24 ,target))))

(defmacro st-set-rpsw (idx)
  `(set-reg gr 14 (logior (logand (reg gr 14) #x0FFF) (ash ,idx 12))))

(defmacro st-bit-test-reg (rd bit)
  `(let ((b ,bit))
     (if (>= b 16) 0 (logand (reg gr ,rd) (ash 1 b)))))

(defmacro st-do-call (dest ilen)
  `(let ((target (wrap 24 ,dest))
         (ret-pc (wrap 24 (+ (insn-pc) ,ilen))))
     (with-ea (a 16 (sp-reg))
       (set-mem 32 a ret-pc))
     (set-reg gr 15 (wrap 16 (+ (sp-reg) 4)))
     (branch-to target)))

(defmacro st-do-calli (dest ilen)
  `(let ((target (wrap 24 ,dest))
         (ret-pc (wrap 24 (+ (insn-pc) ,ilen))))
     (with-ea (a 16 (sp-reg))
       (set-mem 32 a ret-pc)
       (set-mem 16 (wrap 24 (+ a 4)) (psw-reg)))
     (set-reg gr 15 (wrap 16 (+ (sp-reg) 6)))
     (branch-to target)))

;;; ---- Conditional Branches ----

(defst bccgrgr (:w32 0 13 rs rd ((bcond5 4) (rel12 12)))
  (:asm "bcc" bcond5 rd rs (:pcrel12 rel12))
  (set-psw-sub rd (reg gr rd) (reg gr rs) 0 nil)
  (st-branch-cond bcond5 (+ (insn-pc) 4 (sext 12 rel12))))

(defst bccgrimm8 (:w32 2 ((rm 3) (0 1)) immhi immlo ((bcond5 4) (rel12 12)))
  (:asm "bcc" bcond5 rm (:split immhi immlo) (:pcrel12 rel12))
  (let ((imm8 (logior (ash immhi 4) immlo)))
    (set-psw-sub rm (reg gr rm) imm8 0 nil)
    (st-branch-cond bcond5 (+ (insn-pc) 4 (sext 12 rel12)))))

(defst bccimm16 (:w32 12 bcond2 relhi rello imm16)
  (:asm "bcc" bcond2 :rx imm16 (:pcrel8-4 relhi rello))
  (let ((rx (rpsw-num))
        (rel8 (logior (ash relhi 4) rello)))
    (set-psw-sub rx (reg gr rx) imm16 0 nil)
    (st-branch-cond bcond2 (+ (insn-pc) 4 (sext 8 rel8)))))

(defst bngrimm4 (:w32 0 4 imm4 rd ((0 4) (rel12 12)))
  (:asm "bn" rd imm4 (:pcrel12 rel12))
  (st-set-rpsw rd)
  (when (= (logand (reg gr rd) (ash 1 imm4)) 0)
    (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12))))))

(defst bngrgr (:w32 0 6 rs rd ((0 4) (rel12 12)))
  (:asm "bn" rd rs (:pcrel12 rel12))
  (st-set-rpsw rd)
  (when (= (st-bit-test-reg rd (reg gr rs)) 0)
    (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12))))))

(defst bnlmemimm (:w32 7 12 immhi immlo ((0 1) (imm3b 3) (rel12 12)))
  (:asm "bn" (:split immhi immlo) imm3b (:pcrel12 rel12))
  (let ((a (logior (ash immhi 4) immlo)))
    (when (= (logand (mem 8 a) (ash 1 imm3b)) 0)
      (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12)))))))

(defst bnhmemimm (:w32 7 14 immhi immlo ((0 1) (imm3b 3) (rel12 12)))
  (:asm "bn" (:hmem immhi immlo) imm3b (:pcrel12 rel12))
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (when (= (logand (mem 8 a) (ash 1 imm3b)) 0)
      (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12)))))))

(defst bpgrimm4 (:w32 0 5 imm4 rd ((0 4) (rel12 12)))
  (:asm "bp" rd imm4 (:pcrel12 rel12))
  (st-set-rpsw rd)
  (when (/= (logand (reg gr rd) (ash 1 imm4)) 0)
    (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12))))))

(defst bpgrgr (:w32 0 7 rs rd ((0 4) (rel12 12)))
  (:asm "bp" rd rs (:pcrel12 rel12))
  (st-set-rpsw rd)
  (when (/= (st-bit-test-reg rd (reg gr rs)) 0)
    (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12))))))

(defst bplmemimm (:w32 7 13 immhi immlo ((0 1) (imm3b 3) (rel12 12)))
  (:asm "bp" (:split immhi immlo) imm3b (:pcrel12 rel12))
  (let ((a (logior (ash immhi 4) immlo)))
    (when (/= (logand (mem 8 a) (ash 1 imm3b)) 0)
      (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12)))))))

(defst bphmemimm (:w32 7 15 immhi immlo ((0 1) (imm3b 3) (rel12 12)))
  (:asm "bp" (:hmem immhi immlo) imm3b (:pcrel12 rel12))
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (when (/= (logand (mem 8 a) (ash 1 imm3b)) 0)
      (branch-to (wrap 24 (+ (insn-pc) 4 (sext 12 rel12)))))))

(defst bcc (:w16 13 bcond2 relhi rello)
  (:asm "bcc" bcond2 (:pcrel8-2 relhi rello))
  (let ((rel8 (logior (ash relhi 4) rello)))
    (st-branch-cond bcond2 (+ (insn-pc) 2 (sext 8 rel8)))))

;;; ---- Unconditional Branches & Jumps ----

(defst bgr (:w16 0 0 2 rd)
  (:asm "br" rd)
  (branch-to (wrap 24 (+ (insn-pc) 2 (reg gr rd)))))

(defst br (:w16 1 rhi rmid ((rlo 3) (0 1)))
  (:asm "br" (:pcrel12a rhi rmid rlo))
  (let ((rel11 (logior (ash rhi 7) (ash rmid 3) rlo)))
    (branch-to (wrap 24 (+ (insn-pc) 2 (ash (sext 11 rel11) 1))))))

(defst jmp (:w16 0 0 ((2 3) (rbj 1)) rd)
  (:asm "jmp" rbj rd)
  (branch-to (wrap 24 (logior (ash (reg gr (+ 8 rbj)) 16) (reg gr rd)))))

(defst jmpf (:w32 0 2 lo_hi lo_lo hi16)
  (:asm "jmpf" (:abs24 lo_hi lo_lo hi16))
  (branch-to (wrap 24 (logior (ash hi16 8) (ash lo_hi 4) lo_lo))))

;;; ---- Calls & Returns ----

(defst callrgr (:w16 0 0 1 rd)
  (:asm "callr" rd)
  (st-do-call (+ (insn-pc) 2 (reg gr rd)) 2))

(defst callrimm (:w16 1 rhi rmid ((rlo 3) (1 1)))
  (:asm "callr" (:pcrel12a rhi rmid rlo))
  (let ((rel11 (logior (ash rhi 7) (ash rmid 3) rlo)))
    (st-do-call (+ (insn-pc) 2 (ash (sext 11 rel11) 1)) 2)))

(defst callgr (:w16 0 0 ((5 3) (rbj 1)) rd)
  (:asm "call" rbj rd)
  (st-do-call (logior (ash (reg gr (+ 8 rbj)) 16) (reg gr rd)) 2))

(defst callfimm (:w32 0 1 lo_hi lo_lo hi16)
  (:asm "callf" (:abs24 lo_hi lo_lo hi16))
  (st-do-call (logior (ash hi16 8) (ash lo_hi 4) lo_lo) 4))

(defst icallrgr (:w16 0 0 3 rd)
  (:asm "icallr" rd)
  (st-do-calli (+ (insn-pc) 2 (reg gr rd)) 2))

(defst icallgr (:w16 0 0 ((3 3) (rbj 1)) rd)
  (:asm "icall" rbj rd)
  (st-do-calli (logior (ash (reg gr (+ 8 rbj)) 16) (reg gr rd)) 2))

(defst icallfimm (:w32 0 3 lo_hi lo_lo hi16)
  (:asm "icallf" (:abs24 lo_hi lo_lo hi16))
  (st-do-calli (logior (ash hi16 8) (ash lo_hi 4) lo_lo) 4))

(defst iret (:w16 0 0 0 2)
  (:asm "iret")
  (let ((nsp (wrap 16 (- (sp-reg) 6))))
    (set-reg gr 15 nsp)
    (with-ea (a 16 nsp)
      (set-reg gr 14 (mem 16 (wrap 24 (+ a 4))))
      (branch-to (wrap 24 (mem 32 a))))))

(defst ret (:w16 0 0 0 3)
  (:asm "ret")
  (let ((nsp (wrap 16 (- (sp-reg) 4))))
    (set-reg gr 15 nsp)
    (with-ea (a 16 nsp)
      (branch-to (wrap 24 (mem 32 a))))))

;;; ---- System Control ----

(defst reset (:w16 0 0 0 15) (:asm "reset") 0)
(defst nop (:w16 0 0 0 0) (:asm "nop") 0)
(defst halt (:w16 0 0 0 8) (:asm "halt") (setf (xstormy16-stop cpu) 1) 0)
(defst hold (:w16 0 0 0 10) (:asm "hold") (setf (xstormy16-stop cpu) 1) 0)
(defst holdx (:w16 0 0 0 11) (:asm "holdx") (setf (xstormy16-stop cpu) 1) 0)
(defst brk (:w16 0 0 0 5) (:asm "brk") (raise :break))
(defst syscall (:w16 0 0 0 1) (:asm "syscall") (raise :syscall))
