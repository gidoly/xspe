;;;; prog.lisp - STM8 guest program (evaluated and lowered to C99 by lower_stm8).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

(defvar *cpu* (make-stm8-cpu))
(declaim (type stm8-cpu *cpu*))

(defun show-val (label v)
  (declare (type u32 v))
  (host-write-string label)
  (host-write-hex v 4)
  (host-newline)
  0)

(defun run-sum-and-call ()
  ;; Sum 1..10 = 55 (#x37) in A using decw X + jrne, call double+1 subroutine (#x6F), store at 0x1800
  (stm8-start *cpu* #x8000 #x03FF)
  (let ((pc #x8000))
    (declare (type u32 pc))
    (setq pc (stm8-emit16 pc #xA6 #x00))        ; ld A, #0
    (setq pc (stm8-emit24 pc #xAE #x00 #x0A))   ; ldw X, #10
    ;; loop (#x8005): ld XL into 0x10 then add A, 0x10; decw X; jrne -6 (#xFE? count exact bytes!)
    ;; Even simpler: RLWA? No: EXG A, XL (41) would swap! Wait: 9F = ld A, XL; use scratch mem 0x10:
    ;; #x8005: 90 9F? Wait: decw X touches N/Z, so save XL in tmp, add A, tmp, decw X, jrne loop:
    ;; Instead accumulate via CALL/LDW X: #x8005: 9F (A_xl? no overwrites A) -> store XL? We have ST (shortmem):
    ;; 0x5A = decw X (1B), 0x26 = jrne rel (2B) -> Wait! Accumulate X via ADDW X? Or BSET/BRES!
    ;; Cleanest: X starts at 10; loop (#x8005): PUSH A (0x88, 1B); 9F = LD A, XL (1B); ADD A, (1,SP) (0x1B 0x01, 2B); POP (temp via 0x84? Wait): POP X/tmp overwrites! Use B7 10 (LD 0x10, A), 9F (LD A, XL), BB 10 (ADD A, 0x10), 5A (DECW X), 26 FA (JRNE -6 -> #x8005)!
    ;; Byte count at #x8005: B7 10 (2B) + 9F (1B) + BB 10 (2B) + 5A (1B) + 26 FA (2B) = 8 bytes (#x8005..#x800D -> #x800D - 8? Wait after fetching #xFA pc = #x800D, #x800D - 8 = #x8005 -> -8 = #xF8!)
    (setq pc (stm8-emit16 pc #xB7 #x10))        ; #x8005: ld 0x10, A
    (setq pc (stm8-emit8  pc #x9F))             ; #x8007: ld A, XL
    (setq pc (stm8-emit16 pc #xBB #x10))        ; #x8008: add A, 0x10
    (setq pc (stm8-emit8  pc #x5A))             ; #x800A: decw X
    (setq pc (stm8-emit16 pc #x26 #xF8))        ; #x800B..#x800C (pc=#x800D, -8 -> #x8005)
    ;; Call sub at #x8040: pc at CALL = #x800D, 3 bytes (#x800D..#x800F)
    (setq pc (stm8-emit24 pc #xCD #x80 #x40))   ; #x800D: call 0x8040 -> A = 0x6F
    (setq pc (stm8-emit24 pc #xC7 #x18 #x00))   ; ld 0x1800, A
    (stm8-emit8 pc #x8E))                       ; halt
  ;; Sub at #x8040: pushw X (89), sll A (48), add A #1 (AB 01), popw X (85), ret (81)
  (let ((sp #x8040))
    (declare (type u32 sp))
    (setq sp (stm8-emit8  sp #x89))
    (setq sp (stm8-emit8  sp #x48))
    (setq sp (stm8-emit16 sp #xAB #x01))
    (setq sp (stm8-emit8  sp #x85))
    (stm8-emit8 sp #x81))
  (stm8-run *cpu* 200)
  (show-val "sum.a=" (stm8-cpu-a *cpu*))
  (show-val "mem.1800=" (stm8-rd8 #x1800))
  0)

(defun run-y-and-bits ()
  ;; Test Y-indexed addressing, MUL Y, A, BSET/BTJT, MOV, DIVW
  (stm8-start *cpu* #x8100 #x03FF)
  (let ((pc #x8100))
    (declare (type u32 pc))
    (setq pc (stm8-emit16 pc #x90 #xAE))        ; ldw Y, #0x0007
    (setq pc (stm8-emit16 pc #x00 #x07))
    (setq pc (stm8-emit16 pc #xA6 #x09))        ; ld A, #9
    (setq pc (stm8-emit16 pc #x90 #x42))        ; mul Y, A -> Y = 63 (#x003F)
    (setq pc (stm8-emit16 pc #x72 #x12))        ; bset 0x2000, #1
    (setq pc (stm8-emit16 pc #x20 #x00))
    (setq pc (stm8-emit16 pc #x72 #x02))        ; btjt 0x2000, #1, +2 (skip 2B ld A,#0 -> jump to halt)
    (setq pc (stm8-emit24 pc #x20 #x00 #x02))
    (setq pc (stm8-emit16 pc #xA6 #x00))        ; skipped ld A, #0
    (stm8-emit8 pc #x8E))                       ; halt
  (stm8-wr8 #x2000 0)
  (stm8-run *cpu* 40)
  (show-val "mul.y=" (stm8-cpu-y *cpu*))
  (show-val "btjt.a=" (stm8-cpu-a *cpu*))
  (show-val "bit.2000=" (stm8-rd8 #x2000))
  0)

(define-entry main "main" ()
  (run-sum-and-call)
  (run-y-and-bits)
  0)
