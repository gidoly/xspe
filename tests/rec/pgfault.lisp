;;;; pgfault.lisp - mid-block PPU page fault context (#4974): exact faulting instruction PC and
;;;; architectural registers (hot host-aliased GPRs, cold GPRs, CR/XER/LR/CTR, untouched post-fault
;;;; GPRs) in both interpreter and recompiled (direct and chained) modes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rec-pgf-asm*
    `(main-r
      (lis 30 4)
      ;; 256 MiB address area (1 MiB pages), 1 MiB memory object, event queue (4 slots)
      (lis 3 #x1000) (lis 4 1) (ori 4 4 #x40F) (lis 5 #x1000) (addi 6 30 #x100) ,@(syscall 330)
      (stw 3 #x120 30)
      (li 3 -1) (rldicr 3 3 48 15) (lis 4 #x10) (li 5 #x400) (addi 6 30 #x104) ,@(syscall 332)
      (stw 3 #x124 30)
      (addi 3 30 #x108) (addi 4 30 #x110) (li 5 0) (li 6 4) ,@(syscall 128)
      (stw 3 #x128 30)
      (lwz 3 #x100 30) (lwz 4 #x108 30) ,@(syscall 327) (stw 3 #x134 30)
      (cmpwi 3 0) (bne r-end)
      ;; unmapped target address: 1 MiB + #x23458 into the area
      (lwz 29 #x100 30) (addis 29 29 #x12) (addi 29 29 #x3458)

      ;; Case 1: mid-block faulting load (neither first nor last instruction of mid-load)
      (addi 3 30 #x60) (addi 4 30 #x70) (mr 5 29) (li 6 500) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (lwz 3 #x108 30) (li 4 0) (li 5 0) ,@(syscall 130)
      (stw 3 #x140 30) (std 5 #x150 30)
      (ld 3 #x60 30) (addi 4 30 #x200) ,@(syscall 58) (stw 3 #x168 30)
      (lwz 3 #x100 30) (addis 3 3 #x10) (lwz 4 #x104 30) (li 5 0) ,@(syscall 334) (stw 3 #x16C 30)
      ;; seed memory before recovery so mid-load's retried lwz reads #x00003EEF
      (li 28 #x3EEF) (stw 28 0 29)
      (ld 3 #x60 30) ,@(syscall 57) (stw 3 #x170 30)
      (ld 3 #x60 30) (addi 4 30 #x178) ,@(syscall 44)

      ;; Case 2: unmap page, then chained block faults on mid-block store
      (lwz 3 #x100 30) (addis 3 3 #x10) (addi 4 30 #x180) ,@(syscall 335) (stw 3 #x184 30)
      (addi 3 30 #x60) (addi 4 30 #x78) (mr 5 29) (li 6 500) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (lwz 3 #x108 30) (li 4 0) (li 5 0) ,@(syscall 130)
      (stw 3 #x188 30) (std 5 #x190 30)
      (ld 3 #x60 30) (addi 4 30 #x400) ,@(syscall 58) (stw 3 #x18C 30)
      (lwz 3 #x100 30) (addis 3 3 #x10) (lwz 4 #x104 30) (li 5 0) ,@(syscall 334)
      (ld 3 #x60 30) ,@(syscall 57)
      (ld 3 #x60 30) (addi 4 30 #x198) ,@(syscall 44)
      (lwz 28 0 29) (stw 28 #x1A0 30)

      ;; Case 3: unmap page, then self-looping block succeeds on iter 1 and faults on iter 2+
      (lwz 3 #x100 30) (addis 3 3 #x10) (addi 4 30 #x1A8) ,@(syscall 335)
      (li 28 #x4444) (stw 28 #x500 30)
      (addi 3 30 #x60) (addi 4 30 #x80) (mr 5 29) (li 6 500) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (lwz 3 #x108 30) (li 4 0) (li 5 0) ,@(syscall 130)
      (ld 3 #x60 30) (addi 4 30 #x600) ,@(syscall 58)
      (lwz 3 #x100 30) (addis 3 3 #x10) (lwz 4 #x104 30) (li 5 0) ,@(syscall 334)
      (li 28 #x5555) (stw 28 0 29)
      (ld 3 #x60 30) ,@(syscall 57)
      (ld 3 #x60 30) (addi 4 30 #x1B0) ,@(syscall 44)
      r-end
      (li 3 0) ,@(syscall 41)

      ;; mid-load: modifies hot (aliased) GPRs r14/r15/r16, cold r17, sentinels r18/r19, CTR, CR,
      ;; then faults on lwz 18, 0(3) strictly mid-block, followed by post-fault arithmetic
      mid-load
      (mflr 31)
      (li 14 #x1100) (addi 14 14 #x0022) (addi 14 14 #x0011)
      (addi 15 14 #x0200) (addi 15 15 #x0044)
      (or 16 14 15) (addi 16 16 #x0001)
      (li 17 #x4455)
      (li 18 #x2222)
      (li 19 #x3333)
      (li 20 #x77) (mtctr 20)
      (cmpwi 14 #x1133)
      fault-load
      (lwz 18 0 3)
      (addi 19 18 #x10)
      (add 14 14 15)
      (add 16 16 14)
      (add 3 19 16)
      (mtlr 31)
      (blr)

      ;; chain-warm -> chain-store: loops to chain blocks, then enters chain-store which faults
      ;; on stw 21, 0(3) strictly mid-block
      chain-warm
      (mflr 31)
      (li 20 3)
      (li 26 #x2626)
      chain-loop
      (addi 20 20 -1) (cmpwi 20 0) (bne chain-loop)
      (b chain-store)

      chain-store
      (li 21 #x2100) (addi 21 21 #x0042)
      (addi 22 21 #x0100)
      (li 24 #x6677)
      (li 25 #x5555)
      fault-store
      (stw 21 0 3)
      ;; write-first hot post-fault GPR r26: aliased without entry load; fault-store must preserve #x2626
      (li 26 #x0010) (addi 26 26 #x0020) (addi 26 26 #x0030)
      (addi 25 21 #x20)
      (add 22 22 21)
      (add 3 25 22)
      (mtlr 31)
      (blr)

      ;; self-loop-prep -> self-loop-body: iter 1 loads mapped [r4] (#x4444) and updates hot
      ;; GPRs (r14, r15, write-first r26); iter 2 takes the intra-block self-loop back-edge
      ;; and faults mid-block on lwz 18, 0(4) with r4 = unmapped r3
      self-loop-prep
      (mflr 31)
      (lis 4 4) (addi 4 4 #x500)
      (li 14 #x3100) (li 15 #x3200) (li 26 #x2626) (li 20 3)
      self-loop-body
      (addi 14 14 1)
      fault-sl
      (lwz 18 0 4)
      (addi 15 15 #x10)
      (addi 26 14 #x100)
      (addi 26 26 1)
      (mr 4 3)
      (addi 20 20 -1)
      (cmpwi 20 0)
      (bne self-loop-body)
      (add 3 14 15) (add 3 3 18) (add 3 3 26)
      (mtlr 31)
      (blr))))

(defconstant rec-pgf-org #x20000)

(defmacro define-rec-pgf-program (name)
  `(define-words ,name ,(ppu-assemble *rec-pgf-asm* rec-pgf-org)))

(define-rec-pgf-program *rec-pgf-prog*)

(defmacro rec-pgf-label (label) (asm-label *rec-pgf-asm* label rec-pgf-org))

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

;; 37 words per icontext x 3 cases = 111 words: 32 gprs + cr + xer + lr + ctr + pc
(declaim (type (simple-array u64 (111)) *interp-ctx* *rec-ctx*))
(defparameter *interp-ctx* (make-array 111 :element-type 'u64 :initial-element 0))
(defparameter *rec-ctx* (make-array 111 :element-type 'u64 :initial-element 0))

(defun save-icontext (arr base ctxt)
  (declare (type (simple-array u64 (111)) arr) (type (unsigned-byte 32) base ctxt))
  (dotimes (i 32)
    (setf (aref arr (+ base i)) (mem-read 64 (+ ctxt (* 8 i)))))
  (setf (aref arr (+ base 32)) (mem-read 32 (+ ctxt 256))
        (aref arr (+ base 33)) (mem-read 64 (+ ctxt 264))
        (aref arr (+ base 34)) (mem-read 64 (+ ctxt 272))
        (aref arr (+ base 35)) (mem-read 64 (+ ctxt 280))
        (aref arr (+ base 36)) (mem-read 64 (+ ctxt 288)))
  nil)

(defun check-mode (tag arr)
  (declare (type (simple-array u64 (111)) arr))
  (let ((pc1 (aref arr 36))
        (pc2 (aref arr (+ 37 36)))
        (pc3 (aref arr (+ 74 36))))
    (declare (type u64 pc1 pc2 pc3))
    (host-write-string tag) (host-write-string " load-pc-exact ")
    (host-write-udec (if (= pc1 (rec-pgf-label fault-load)) 1 0))
    (host-write-string " not-block-start ")
    (host-write-udec (if (/= pc1 (rec-pgf-label mid-load)) 1 0))
    (host-newline)
    (host-write-string tag) (host-write-string " load-hot ")
    (host-write-hex (aref arr 14) 4) (host-write-string " ")
    (host-write-hex (aref arr 15) 4) (host-write-string " ")
    (host-write-hex (aref arr 16) 4)
    (host-write-string " cold ") (host-write-hex (aref arr 17) 4)
    (host-write-string " sentinel ") (host-write-hex (aref arr 18) 4) (host-write-string " ")
    (host-write-hex (aref arr 19) 4)
    (host-write-string " ctr ") (host-write-hex (aref arr 35) 2)
    (host-write-string " cr0 ") (host-write-hex (ash (aref arr 32) -28) 1)
    (host-newline)
    (host-write-string tag) (host-write-string " load-ret ")
    (host-write-hex (mem-read 64 (+ prog-data #x178)) 4)
    (host-newline)
    (host-write-string tag) (host-write-string " store-pc-exact ")
    (host-write-udec (if (= pc2 (rec-pgf-label fault-store)) 1 0))
    (host-write-string " not-block-start ")
    (host-write-udec (if (/= pc2 (rec-pgf-label chain-store)) 1 0))
    (host-newline)
    (host-write-string tag) (host-write-string " store-hot ")
    (host-write-hex (aref arr (+ 37 21)) 4) (host-write-string " ")
    (host-write-hex (aref arr (+ 37 22)) 4)
    (host-write-string " cold ") (host-write-hex (aref arr (+ 37 24)) 4)
    (host-write-string " sentinel ") (host-write-hex (aref arr (+ 37 25)) 4)
    (host-write-string " stored ") (host-write-hex (mem-read 32 (+ prog-data #x1A0)) 4)
    (host-write-string " ret ") (host-write-hex (mem-read 64 (+ prog-data #x198)) 4)
    (host-newline)
    (host-write-string tag) (host-write-string " sl-pc-exact ")
    (host-write-udec (if (= pc3 (rec-pgf-label fault-sl)) 1 0))
    (host-write-string " sl-hot ")
    (host-write-hex (aref arr (+ 74 14)) 4) (host-write-string " ")
    (host-write-hex (aref arr (+ 74 15)) 4) (host-write-string " ")
    (host-write-hex (aref arr (+ 74 26)) 4) (host-write-string " ")
    (host-write-hex (aref arr (+ 74 18)) 4)
    (host-write-string " ret ") (host-write-hex (mem-read 64 (+ prog-data #x1B0)) 4)
    (host-newline))
  nil)

(defun run-once (rec-on tag arr)
  (declare (type u8 rec-on) (type (simple-array u64 (111)) arr))
  (page-fault-open-all)
  (rec:rec-reset)
  (setq rec:*rec-enabled* rec-on)
  (sched-program *cpu* (rec-pgf-label main-r))
  (dotimes (i (length *rec-pgf-prog*))
    (mem-write 32 (+ rec-pgf-org (* 4 i)) (aref *rec-pgf-prog* i)))
  (mem-write 32 (+ prog-data #x70) (rec-pgf-label mid-load))
  (mem-write 32 (+ prog-data #x78) (rec-pgf-label chain-warm))
  (mem-write 32 (+ prog-data #x80) (rec-pgf-label self-loop-prep))
  (mem-write 32 (+ prog-data #x110) sys_sync_fifo)
  (mem-write 32 (+ prog-data #x114) sys_ppu_queue)
  (sched-run *cpu* 100000000)
  (save-icontext arr 0 (+ prog-data #x200))
  (save-icontext arr 37 (+ prog-data #x400))
  (save-icontext arr 74 (+ prog-data #x600))
  (check-mode tag arr)
  nil)

(define-entry main "main" ()
  (run-once 0 "interp" *interp-ctx*)
  (let ((sl0 rec::*rec-self-loops*))
    (declare (type u64 sl0))
    (run-once 1 "rec" *rec-ctx*)
    (let ((diff 0))
      (declare (type u32 diff))
      (dotimes (i 111)
        (unless (= (aref *interp-ctx* i) (aref *rec-ctx* i))
          (setq diff (+ diff 1))))
      (host-write-string "rec-native ")
      (host-write-udec (if (> (rec:rec-ran-native) 0) 1 0))
      (host-write-string " sl ")
      (host-write-udec (if (> (- rec::*rec-self-loops* sl0) 0) 1 0))
      (host-write-string " ctx-diffs ")
      (host-write-udec diff)
      (host-newline)))
  (page-fault-open-all)
  0)

#-ctil (main)
