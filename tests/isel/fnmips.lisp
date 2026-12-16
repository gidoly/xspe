;;;; fnmips.lisp - MIPS leaf functions proved as one unit (src/isel/fnprove.lisp): delay slots, the load delay, traps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The R3000A (the PS1's CPU) under the o32 ABI, each function llvm-mc 23.1.6's words (-triple=mipsel
;;;; -mcpu=mips1, .set noreorder, then llvm-objdump -d), its meaning over a0-a3. A branch takes effect after
;;;; its delay slot (DEFCONTROL :nnpc), and a load's value lands after the next instruction (:load-delay),
;;;; which reads the register as it was; each word's trap conditions (GUEST-WRITES :traps, an unaligned lw)
;;;; are rows proved false under the path and the meaning's :assume.
;;;;
;;;; Proved: an add in jr's delay slot; an add before jr; a load of an aligned word (:assume); what the load
;;;; delay does (the addu after a lw reads the old t0); a beq whose slot runs on both paths; a string's length,
;;;; its loop with a load delay and a delay slot each pass; a byte fill of n passes exactly (:passes, its rows
;;;; in the ABI's 32 bits), the pointer's step in the branch back's delay slot; a byte compare whose exit (bne
;;;; out of the loop) has a delay slot, run on both sides, and which ends (:measure), its difference declared
;;;; the other way refuted; a bounded copy whose exit (beqz out, with delay slot) comes before its store
;;;; (sb) is proved with :bound n and :when (/= byte 0). Refuted: the load without :assume (an unaligned
;;;; pointer raises), and the load delay declared as if the value were there at once. Refused: a write to the
;;;; loaded register in its delay slot, a load still in flight at the return, a jump in a delay slot
;;;; (undefined on MIPS), the R5900's branch-likely (its slot runs only when it is taken: the description's
;;;; (nullify) on the other path, an effect not described). The VR4300 (the N64), its jump target and its
;;;; address translation declared calls (DEFCALL): jr ra with an add in its slot, a lw and a sw are proved,
;;;; the target run from its definition (its HLE refusal of an address that is not sign-extended a row that
;;;; it does not raise, ra taken as sign-extended by :assume; the return compared in the pc's 32 bits), the
;;;; translation kept as a term the meaning names, its raise a trap the meaning takes as not happening and the
;;;; places it may write declared (:clobbers); with ra not taken as sign-extended, the jr's row is refuted.
;;;; The R5900 (the PS2's EE) under mips-eabi64 and the Allegrex (the PSP's CPU) under mips-eabi32, each its
;;;; own ABI: a daddu, an addu (its word sign-extended to the 64-bit GPR), an aligned ld, sw and lw are
;;;; proved; the R5900's addu declared as a daddu and the Allegrex's lw with no :assume are refuted.

(in-package :isel)

(defparameter *fm-r3k* (isa.mips::mips-model-isa :r3000a))
(defparameter *fm-vr* (isa.mips::mips-model-isa :vr4300))
(defparameter *fm-ee* (isa.mips::mips-model-isa :r5900))
(defparameter *fm-alx* (isa.mips::mips-model-isa :allegrex))

(defparameter *fm-cases*
  `((:r3k "slotadd: jr $ra; addu $v0, $a0, $a1" (#x03e00008 #x00851021)
     (:args (a b) :results ((wrap 32 (+ a b)))))
    (:r3k "add2: addu $v0, $a0, $a1; jr $ra; nop" (#x00851021 #x03e00008 #x00000000)
     (:args (a b) :results ((wrap 32 (+ a b)))))
    (:r3k "load4: lw $v0, 4($a0); jr $ra; nop, a0 + 4 aligned" (#x8c820004 #x03e00008 #x00000000)
     (:args (a) :assume ((= (wrap 2 (+ a 4)) 0))
      :results ((wrap 32 (bswap 32 (mem-read 32 (wrap 32 (+ a 4))))))))
    (:r3k "load4 with no :assume" (#x8c820004 #x03e00008 #x00000000)
     (:args (a) :results ((wrap 32 (bswap 32 (mem-read 32 (wrap 32 (+ a 4))))))))
    (:r3k "hazard: lw $t0, 0($a0); addu $v0, $t0, $a1; jr $ra; nop, as if the load were there at once"
     (#x8c880000 #x01051021 #x03e00008 #x00000000)
     (:args (a b) :assume ((= (wrap 2 a) 0))
      :results ((wrap 32 (+ (wrap 32 (bswap 32 (mem-read 32 (wrap 32 a)))) b)))))
    (:r3k "hazard, as the R3000A runs it: the addu reads t0 as it was" (#x8c880000 #x01051021 #x03e00008 #x00000000)
     (:args (a b) :assume ((= (wrap 2 a) 0)) :results ((wrap 32 (+ (:reg 8) b)))))
    (:r3k "branch: beqz $a0, 1f; move $v0, $zero; addiu $v0, $a0, 1; 1: jr $ra; nop"
     (#x10800002 #x00001025 #x24820001 #x03e00008 #x00000000)
     (:args (a) :results ((if (= a 0) 0 (wrap 32 (+ a 1))))))
    (:r3k "slotwrite: lw $v0, 0($a0); addiu $v0, $v0, 1; jr $ra; nop" (#x8c820000 #x24420001 #x03e00008 #x00000000)
     (:args (a) :assume ((= (wrap 2 a) 0)) :results (0)))
    (:r3k "inflight: jr $ra; lw $v0, 0($a0)" (#x03e00008 #x8c820000)
     (:args (a) :assume ((= (wrap 2 a) 0)) :results (0)))
    (:r3k "strlen: move $v0, $a0; 1: lbu $t0, 0($v0); addiu $v0, $v0, 1; bnez $t0, 1b; nop; subu $v0, $v0, $a0; jr $ra; addiu $v0, $v0, -1"
     (#x00801025 #x90480000 #x24420001 #x1500fffd #x00000000 #x00441023 #x03e00008 #x2442ffff)
     (:args (s) :results ((wrap 32 k))
      :loop (:pass k :at (("R2" (wrap 32 (+ s k)))) :exit (= (mem-read 8 (wrap 32 (+ s k))) 0))))
    (:r3k "fill: beqz $a2, 2f; nop; 1: sb $a1, 0($a0); addiu $a2, $a2, -1; bnez $a2, 1b; addiu $a0, $a0, 1; 2: jr $ra; nop"
     (#x10c00005 #x00000000 #xa0850000 #x24c6ffff #x14c0fffd #x24840001 #x03e00008 #x00000000)
     (:args (a v n) :results ()
      :loop (:pass k :at (("R4" (wrap 32 (+ a k))) ("R6" (wrap 32 (- n k))))
             :stores ((8 (wrap 32 (+ a k)) (wrap 8 v)))
             :exit (= (wrap 32 (- n k 1)) 0) :passes n)))
    ;; memcmp: its exit (bne out of the loop) has a delay slot, which runs on both sides (the difference, kept
    ;; where the exit is taken); n - 1 - k its measure
    ,@(let ((words '(#x10c0000a #x00001025 #x90880000 #x90a90000 #x24840001 #x24a50001 #x15090006 #x01091023
                     #x24c6ffff #x14c0fff8 #x00000000 #x03e00008 #x00001025 #x03e00008 #x00000000))
            (ak '(mem-read 8 (wrap 32 (+ a k)))) (bk '(mem-read 8 (wrap 32 (+ b k)))))
        (flet ((m (result)
                 `(:args (a b n) :results ((if (= n 0) 0 (if (= ,ak ,bk) 0 ,result)))
                   :loop (:pass k :at (("R4" (wrap 32 (+ a k))) ("R5" (wrap 32 (+ b k))) ("R6" (wrap 32 (- n k))))
                          :exit (or (/= ,ak ,bk) (= (wrap 32 (- n k 1)) 0)) :measure (- n k 1)))))
          `((:r3k "memcmp: beqz $a2, 3f; move $v0, $zero; 1: lbu $t0, 0($a0); lbu $t1, 0($a1); addiu $a0, $a0, 1; addiu $a1, $a1, 1; bne $t0, $t1, 2f; subu $v0, $t0, $t1; addiu $a2, $a2, -1; bnez $a2, 1b; nop; 3: jr $ra; move $v0, $zero; 2: jr $ra; nop"
             ,words ,(m `(wrap 32 (- ,ak ,bk))))
            (:r3k "memcmp, the difference declared the other way" ,words ,(m `(wrap 32 (- ,bk ,ak)))))))
    (:r3k "copy stopping before NUL: beqz $a2, 2f; nop; 1: lbu $t0, 0($a1); addiu $a1, $a1, 1; beqz $t0, 2f; nop; sb $t0, 0($a0); addiu $a2, $a2, -1; bnez $a2, 1b; addiu $a0, $a0, 1; 2: jr $ra; nop"
     (#x10c00009 #x00000000 #x90a80000 #x24a50001 #x11000005 #x00000000 #xa0880000 #x24c6ffff #x14c0fff9 #x24840001 #x03e00008 #x00000000)
     (:args (dst src n) :results ()
      :assume ((>= (wrap 32 (- src dst)) n) (>= (wrap 32 (- dst src)) n))
      :loop (:pass k :at (("R4" (wrap 32 (+ dst k))) ("R5" (wrap 32 (+ src k))) ("R6" (wrap 32 (- n k))))
             :stores ((8 (wrap 32 (+ dst k)) (mem-read 8 (wrap 32 (+ src k)))
                         :when (/= (mem-read 8 (wrap 32 (+ src k))) 0)))
             :exit (or (= (mem-read 8 (wrap 32 (+ src k))) 0) (= (wrap 32 (- n k 1)) 0))
             :bound n)))
    (:r3k "slotjump: jr $ra; jr $a0 (a jump in the delay slot)" (#x03e00008 #x00800008)
     (:args (a) :results (0)))
    (:ee "R5900 branch-likely: beqzl $a0, 1f; addiu $v0, $a0, 1; move $v0, $zero; 1: jr $ra; nop (llvm-mc -mcpu=mips3)"
     (#x50800002 #x24820001 #x00001025 #x03e00008 #x00000000)
     (:args (a) :results ((if (= a 0) (wrap 64 (sext 32 (+ a 1))) 0))))
    ;; the R5900 (the PS2's EE) under mips-eabi64: its GPRs' low 64 bits, a word op's result sign-extended
    ;; (llvm-mc -triple=mips64el -mcpu=mips3)
    (:ee "PS2: jr $ra; daddu $v0, $a0, $a1" (#x03e00008 #x0085102d)
     (:args (a b) :results ((wrap 64 (+ a b)))))
    (:ee "PS2: jr $ra; addu $v0, $a0, $a1" (#x03e00008 #x00851021)
     (:args (a b) :results ((wrap 64 (sext 32 (+ a b))))))
    (:ee "PS2: jr $ra; addu $v0, $a0, $a1, declared as daddu" (#x03e00008 #x00851021)
     (:args (a b) :results ((wrap 64 (+ a b)))))
    (:ee "PS2: ld $v0, 8($a0); jr $ra; nop, a0 + 8 aligned" (#xdc820008 #x03e00008 #x00000000)
     (:args (a) :assume ((= (wrap 3 (+ a 8)) 0)) :results ((bswap 64 (mem-read 64 (wrap 32 (+ a 8)))))))
    (:ee "PS2: sw $a1, 0($a0); jr $ra; nop, a0 aligned" (#xac850000 #x03e00008 #x00000000)
     (:args (a b) :assume ((= (wrap 2 a) 0)) :results () :stores ((32 (wrap 32 a) (bswap 32 (wrap 32 b))))))
    ;; the Allegrex (the PSP's CPU) under mips-eabi32, user code at 08804000
    (:alx "PSP: jr $ra; addu $v0, $a0, $a1" (#x03e00008 #x00851021)
     (:args (a b) :results ((wrap 32 (+ a b)))))
    (:alx "PSP: lw $v0, 4($a0); jr $ra; nop, a0 + 4 aligned" (#x8c820004 #x03e00008 #x00000000)
     (:args (a) :assume ((= (wrap 2 (+ a 4)) 0)) :results ((wrap 32 (bswap 32 (mem-read 32 (wrap 32 (+ a 4))))))))
    (:alx "PSP: lw with no :assume" (#x8c820004 #x03e00008 #x00000000)
     (:args (a) :results ((wrap 32 (bswap 32 (mem-read 32 (wrap 32 (+ a 4))))))))
    (:alx "PSP: sw $a1, 0($a0); jr $ra; nop, a0 aligned" (#xac850000 #x03e00008 #x00000000)
     (:args (a b) :assume ((= (wrap 2 a) 0)) :results () :stores ((32 (wrap 32 a) (bswap 32 (wrap 32 b))))))
    ;; the VR4300 (the N64) under o32, its jump target and its address translation declared calls (DEFCALL):
    ;; ra sign-extended (a 32-bit address, as o32 code on the 64-bit core keeps it); each translation that
    ;; the meaning takes as not raising, named as the load or store computes it
    (:vr "N64: jr $ra; addu $v0, $a0, $a1" (#x03e00008 #x00851021)
     (:args (a b) :assume ((= (:reg 31) (wrap 64 (sext 32 (:reg 31)))))
      :results ((wrap 64 (sext 32 (+ a b))))))
    (:vr "N64: jr $ra; addu $v0, $a0, $a1, ra not taken as sign-extended" (#x03e00008 #x00851021)
     (:args (a b) :results ((wrap 64 (sext 32 (+ a b))))))
    (:vr "N64: lw $v0, 4($a0); jr $ra; nop" (#x8c820004 #x03e00008 #x00000000)
     (:args (a) :assume ((= (:reg 31) (wrap 64 (sext 32 (:reg 31))))
                         (not (raises isa.mips:vr4300-translate (wrap 64 (+ a 4)) 0 4 (wrap 64 (+ a 4)))))
      :clobbers (why gaps cached lastva)
      :results ((wrap 64 (sext 32 (mem-read 32 (wrap 32 (call isa.mips:vr4300-translate (wrap 64 (+ a 4)) 0 4
                                                                (wrap 64 (+ a 4))))))))))
    (:vr "N64: sw $a1, 0($a0); jr $ra; nop" (#xac850000 #x03e00008 #x00000000)
     (:args (a b) :assume ((= (:reg 31) (wrap 64 (sext 32 (:reg 31))))
                           (not (raises isa.mips:vr4300-translate (wrap 64 a) 1 4 (wrap 64 a))))
      :clobbers (why gaps cached lastva)
      :results ()
      :stores ((32 (wrap 32 (call isa.mips:vr4300-translate (wrap 64 a) 1 4 (wrap 64 a))) (wrap 32 b)))))))

(dolist (c *fm-cases*)
  (destructuring-bind (cpu name words meaning) c
    (multiple-value-bind (verdict rows)
        (fn-prove (case cpu (:r3k *fm-r3k*) (:ee *fm-ee*) (:alx *fm-alx*) (t *fm-vr*))
                  (case cpu (:ee 'mips-eabi64) (:alx 'mips-eabi32) (t 'mips-o32)) words meaning
                  :decode (case cpu (:r3k #'isa.mips::r3000a-decode) (:ee #'isa.mips::r5900-decode)
                            (:alx #'isa.mips::allegrex-decode) (t #'isa.mips::vr4300-decode))
                  :org (case cpu (:ee #x00100000) (:alx #x08804000) (t #x80010000)))
      (format t "~A~%  ~(~S~)~%" name verdict)
      (dolist (r rows)
        (format t "    ~A: ~(~S~)~%" (first r) (second r))))))
