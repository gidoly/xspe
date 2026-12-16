;;;; prog.lisp - CRX guest program (evaluated and lowered to C99 by lower_crx).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defvar *cpu* (make-crx-cpu))
(declaim (type crx-cpu *cpu*))

(defun show-val (label v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string label)
  (host-write-hex v 8)
  (host-newline)
  0)

(defun run-sum-and-call ()
  ;; Loop sum 1..10 = 55 (#x37) via dbnzd, store result, call double+1 subroutine (#x6F), return via popret
  (crx-start *cpu* #x100 #x2000)
  (let ((pc #x100))
    (declare (type (unsigned-byte 32) pc))
    (setq pc (crx-enc16 *cpu* pc #x2502))            ; movd $0, r2 (acc)
    (setq pc (crx-enc32 *cpu* pc #x25E1 10))         ; movd $10, r1 (cnt)
    ;; loop at #x106: addd r1, r2; dbnzd r1, -2 (offset = -4 from #x108? Wait: #x108 - 2 = #x106 => disp = -1)
    (setq pc (crx-enc16 *cpu* pc #x6112))            ; addd r1, r2 (#x106)
    (setq pc (crx-enc32 *cpu* pc #x3061 #xFFFF))      ; dbnzd r1, #x106 (#x108 + (-1)*2 = #x106)
    ;; Call sub at #x140 via bal r14 (#x10C -> #x140, off = #x34 -> disp = #x1A)
    (setq pc (crx-enc32 *cpu* pc #x307E #x001A))      ; bal17 ra, #x140
    (setq pc (crx-enc32 *cpu* pc #x25E4 #x1800))      ; movd $0x1800, r4
    (setq pc (crx-enc16 *cpu* pc #xE341))            ; stord r3, 4(r4)
    (setq pc (crx-enc16 *cpu* pc #xA541))            ; loadd 4(r4), r5
    (crx-enc16 *cpu* pc #x3006))                      ; wait
  ;; Subroutine at #x140: push r14, r3 = r2*2 + 1, popret r14
  (let ((sp #x140))
    (declare (type (unsigned-byte 32) sp))
    (setq sp (crx-enc16 *cpu* sp #xFFBE))            ; push ra
    (setq sp (crx-enc16 *cpu* sp #x6523))            ; movd r2, r3
    (setq sp (crx-enc16 *cpu* sp #x6133))            ; addd r3, r3
    (setq sp (crx-enc16 *cpu* sp #x2113))            ; addd $1, r3
    (crx-enc16 *cpu* sp #xFFDE))                      ; popret ra
  (crx-run *cpu* 100)
  (show-val "sum.r2=" (aref (crx-cpu-r *cpu*) 2))
  (show-val "sub.r3=" (aref (crx-cpu-r *cpu*) 3))
  (show-val "mem.r5=" (aref (crx-cpu-r *cpu*) 5))
  0)

(defun run-mac-and-cond ()
  ;; Compute dot product via macsd, cmpd + cmovgtd + sgt + mfpr
  (crx-start *cpu* #x200 #x2000)
  (setf (aref (crx-cpu-r *cpu*) 1) 6
        (aref (crx-cpu-r *cpu*) 2) 7
        (aref (crx-cpu-r *cpu*) 3) 4
        (aref (crx-cpu-r *cpu*) 4) 5)
  (let ((pc #x200))
    (declare (type (unsigned-byte 32) pc))
    (setq pc (crx-enc32 *cpu* pc #x3008 #x6012))      ; macsd r1, r2 (+42)
    (setq pc (crx-enc32 *cpu* pc #x3008 #x6034))      ; macsd r3, r4 (+20 = 62 = 0x3E)
    (setq pc (crx-enc32 *cpu* pc #x300A #x1105))      ; mfpr lo, r5 -> r5 = 62
    (setq pc (crx-enc32 *cpu* pc #x24E5 50))         ; cmpd $50, r5 -> N=1 (62 >s 50)
    (setq pc (crx-enc16 *cpu* pc #xBB66))            ; sgt r6 -> 1
    (setq pc (crx-enc32 *cpu* pc #x3008 #x7657))      ; cmovgtd r5, r7 -> r7 = 0x3E
    (crx-enc16 *cpu* pc #x3006))                      ; wait
  (crx-run *cpu* 32)
  (show-val "mac.r5=" (aref (crx-cpu-r *cpu*) 5))
  (show-val "sgt.r6=" (aref (crx-cpu-r *cpu*) 6))
  (show-val "cmov.r7=" (aref (crx-cpu-r *cpu*) 7))
  0)

(define-entry main "main" ()
  (run-sum-and-call)
  (run-mac-and-cond)
  0)
