;;;; prog.lisp - Crusoe VLIW multi-bundle program (evaluated and lowered to C99 by lower_crusoe).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defvar *cpu* (make-crusoe-cpu))
(declaim (type crusoe-cpu *cpu*))

(defun show-val (label v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string label)
  (host-write-hex v 8)
  (host-newline)
  0)

(defun run-sum-loop ()
  ;; Sum 1..10 = 55 (#x37) via VLIW loop (add + dec32.c + br.ne) and commit #b store to 0x800
  (crusoe-start *cpu* #x100 #x1000)
  (crusoe-set-r *cpu* 1 10) ; count = 10
  (crusoe-set-r *cpu* 2 0)  ; acc = 0
  (crusoe-set-r *cpu* 3 #x800)
  (crusoe-commit *cpu*)
  (let ((pc #x100))
    (declare (type (unsigned-byte 32) pc))
    ;; #x100: add r2, r2, r1 | dec32.c r1, r1 | br.ne 0x100
    (setq pc (crusoe-emit-t2 *cpu* pc
                             (crusoe-enc-alu 0 #x100 2 2 1 3)
                             (crusoe-enc-alu-imm 0 #x0F7 1 1 1)
                             1))
    ;; Wait: loop branch at #x108 tests dec32.c result from #x100 bundle
    (setq pc (crusoe-emit-t3 *cpu* pc
                             (crusoe-nop-alu)
                             (crusoe-enc-bru-direct +bru-br5+ +cond-ne+ 0 #x100)
                             1))
    ;; Commit gated store of acc (r2) to 0x800
    (setq pc (crusoe-emit-t1 *cpu* pc
                             (crusoe-enc-lsu #x044 (+ +sel-x86+ +sel-buffered+) 3 2 3)
                             (crusoe-nop-alu)
                             1))
    (crusoe-emit-t3 *cpu* pc (crusoe-nop-alu) (crusoe-enc-bru-ret +bru-ret+ 0) 1))
  (crusoe-run *cpu* 100)
  (show-val "sum.r2=" (crusoe-get-r *cpu* 2))
  (show-val "sum.mem=" (crusoe-mem-r32 *cpu* #x800))
  0)

(defun run-call-ret ()
  ;; Main calls subroutine at #x240 via type-4 call (cond=1), computes r4 = r1 + (r2<<1) + 0x1000, returns
  (crusoe-start *cpu* #x200 #x1000)
  (crusoe-set-r *cpu* 1 5)
  (crusoe-set-r *cpu* 2 10)
  (crusoe-commit *cpu*)
  ;; #x200: call #x240 (sr58 = #x208), #x208: ret (returns to 0)
  (crusoe-emit-t3 *cpu* #x200 (crusoe-nop-alu) (crusoe-enc-bru-direct +bru-jmp+ 1 0 #x240) 1)
  (crusoe-emit-t3 *cpu* #x208 (crusoe-nop-alu) (crusoe-enc-bru-ret +bru-ret+ 0) 1)
  ;; #x240: ALU0 addil r3, r63, #x1000 (type 2 imm32); #x248: ALU1 scaled_index2 r5, r1, r2 (5+20=25)
  (crusoe-emit-t2-imm32 *cpu* #x240 (crusoe-enc-alu-imm 0 #x183 3 +reg-zero+ 0) #x1000 1)
  (crusoe-emit-t2 *cpu* #x248
                  (crusoe-nop-alu)
                  (crusoe-enc-alu 0 #x048 5 1 2 3)
                  1)
  ;; #x250: add r4, r3, r5 -> #x1019, ret to #x208 -> ret to 0
  (crusoe-emit-t3 *cpu* #x250
                  (crusoe-enc-alu 0 #x100 4 3 5 3)
                  (crusoe-enc-bru-ret +bru-ret+ 0)
                  1)
  (crusoe-run *cpu* 32)
  (show-val "call.r4=" (crusoe-get-r *cpu* 4))
  0)

(defun run-rollback ()
  ;; Speculative write + #b store + trap_eq rolls back both r1 and memory
  (crusoe-start *cpu* #x300 #x1000)
  (crusoe-set-r *cpu* 1 #x42)
  (crusoe-set-r *cpu* 2 #x800)
  (crusoe-set-r *cpu* 3 #xCAFE)
  (crusoe-mem-w32 *cpu* #x800 #x12345678)
  (crusoe-commit *cpu*)
  (let ((pc #x300))
    (declare (type (unsigned-byte 32) pc))
    (setq pc (crusoe-emit-t0-imm32 *cpu* pc
                                   (crusoe-enc-lsu #x044 (+ +sel-x86+ +sel-buffered+) 2 3 3)
                                   (crusoe-enc-alu-imm 0 #x183 1 +reg-zero+ 0)
                                   (crusoe-nop-alu)
                                   #x9999))
    (crusoe-emit-t2 *cpu* pc (crusoe-enc-alu 0 #x028 0 3 3 3) (crusoe-nop-alu) 0))
  (crusoe-run *cpu* 10)
  (show-val "rb.exc=" (crusoe-exc *cpu*))
  (show-val "rb.r1="  (crusoe-get-r *cpu* 1))
  (show-val "rb.mem=" (crusoe-mem-r32 *cpu* #x800))
  0)

(define-entry main "main" ()
  (run-sum-loop)
  (run-call-ret)
  (run-rollback)
  0)
