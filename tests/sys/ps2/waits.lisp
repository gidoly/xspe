;;;; waits.lisp - an EE program that only waits: its turns counted at once end where running each one ends (src/sys/ps2/waits.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Small programs, run by the machine's loop to an odd number of instructions twice: with *IDLE-SKIP* 1, a turn that is
;;;; proved to change nothing counted for those alike up to its slice's end, and with 0, each instruction run. Both runs must
;;;; end with the same registers (the upper halves and HI1, LO1, SA too), pc, clock, instructions, instructions retired, IOP
;;;; clock, vertical blanks and data. Each program leaves its loop when a word is written that it does not write itself, and
;;;; stores Count then: a skip past the moment of the write shows there.
;;;;
;;;; The writers: the vertical blank (SetVSyncFlag's word, +300h) and its interrupt's handler (+304h), both between two slices.
;;;; A list of functions passes the pc where a slice begins once for each function, and a register may be back every second turn
;;;; only: what is counted then are whole rounds. Then loops that change something, ask a device or the clock, or are too long:
;;;; no turn of theirs may be counted.

(in-package :sys.ps2)

(declaim (type (unsigned-byte 32) *fails*))
(defparameter *fails* 0)

;; a program: its first words, a loop that ends when *EXIT* is not 0, Count stored, then a loop that counts (never a wait)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nops (n) (loop repeat n collect '(sll 0 0 0)))
  (defun plain (&rest more) "asks +300h, and MORE in the loop" `(poll (lw 8 #x300 16) ,@more (beq 8 0 poll) (sll 0 0 0)))
  (defparameter *setup*
    '(;; AddIntcHandler(2 VBLANK start, handler, 0, 0), EnableIntc(2)
      (addiu 4 0 2) (lui 5 #x10) (ori 5 5 #x8000) (addiu 6 0 0) (addiu 7 0 0) (addiu 3 0 #x10) (syscall 0)
      (addiu 4 0 2) (addiu 3 0 #x14) (syscall 0) here (beq 0 0 here) (addiu 13 13 1)))
  (defparameter *handler* '((lui 8 #x20) (lw 9 #x304 8) (addiu 9 9 1) (sw 9 #x304 8) (jr 31) (addiu 2 0 0)))
  (defparameter *caller* '(here (addiu 3 0 #x2F) (syscall 0) (beq 0 0 here) (sll 0 0 0))) ; GetThreadId, again and again
  (defparameter *look-1* '((lw 2 #x308 16) (jr 31) (sltu 2 0 2)))
  (defparameter *look-2* '((lw 2 #x304 16) (jr 31) (sltu 2 0 2)))
  ;; NAME, 1 when its turns may be counted, the program
  (defparameter *cases*
    `(("a word that the vertical blank writes" 1 ,(plain))
      ("a word that an interrupt's handler writes" 1 (poll (lw 8 #x304 16) (beq 8 0 poll) (sll 0 0 0)))
      ("the same, the load in the branch's slot" 1 ((lw 8 #x304 16) poll (beq 8 0 poll) (lw 8 #x304 16)))
      ("a quadword of both" 1 (poll (lq 8 #x300 16) (beq 8 0 poll) (sll 0 0 0)))
      ("a list of functions that each look at a word" 1
       ((lui 18 #x20) (addiu 18 18 #x340) (addiu 20 18 8)
        round (addiu 19 18 0)
        next (lw 25 0 19) (jalr 31 25) (sll 0 0 0) (bne 2 0 done) (addiu 19 19 4) (bne 19 20 next) (sll 0 0 0) (beq 0 0 round) (sll 0 0 0)
        done))
      ("a counter in the loop" 0 ,(plain '(addiu 10 10 1)))
      ("a register that is back every second turn" 1 ,(plain '(xor 10 10 14)))
      ("the same in a register's upper half" 1 ,(plain '(pxor 10 10 11)))
      ("LO grows" 0 ,(plain '(maddu 0 14 14)))
      ("LO1 grows" 0 ,(plain '(maddu1 0 14 14)))
      ("a store in the loop" 0 ,(plain '(sw 0 #x30C 16)))
      ("a timer's register asked, its value dropped" 0 ,(plain '(lw 9 0 17) '(addiu 9 0 0)))
      ("INTC_STAT polled for VBLANK" 1
       ((ori 18 17 #xF000) poll (lw 8 0 18) (andi 8 8 4) (beq 8 0 poll) (sll 0 0 0)))
      ("GS CSR polled for VSINT" 1
       ((lui 18 #x1200) (ori 8 0 8) (sd 8 #x1000 18) poll (lw 8 #x1000 18) (andi 8 8 8) (beq 8 0 poll) (sll 0 0 0)))
      ("T0_MODE polled for compare" 1
       ((sw 0 0 17) (ori 8 0 1000) (sw 8 #x20 17) (ori 8 0 #xD81) (sw 8 #x10 17)
        poll (lw 8 #x10 17) (andi 8 8 #x400) (beq 8 0 poll) (sll 0 0 0)
        (sw 0 #x10 17)))
      ("T0_COUNT polled" 0
       ((sw 0 0 17) (ori 8 0 #x81) (sw 8 #x10 17)
        poll (lw 8 0 17) (sltiu 8 8 1000) (bne 8 0 poll) (sll 0 0 0)
        (sw 0 #x10 17)))
      ("Count asked, its value dropped" 0 ,(plain '(mfc0 9 9) '(addiu 9 0 0)))
      ("a performance counter asked, its value dropped" 0 ,(plain '(mfpc 9 0) '(addiu 9 0 0)))
      ("a loop of 133 instructions" 0 ,(apply #'plain (nops 130)))))
  (defconstant +cases+ (length *cases*)))
(defmacro case-at (k) `(+ #x110000 (* ,k #x1000)))

(defmacro put (words org) `(progn ,@(loop for w in words for a from org by 4 collect `(ram-write32 ,a ,w))))
(defmacro put-program (program org) `(put ,(isa.mips:mips-assemble :r5900 (symbol-value program) org) ,org))
(defmacro put-cases ()
  `(progn ,@(loop for (nil nil program) in *cases* for k from 0
                  collect `(put ,(isa.mips:mips-assemble
                                  :r5900 (append '((lui 16 #x20) (lui 17 #x1000)) program
                                                 '((mfc0 12 9) (sw 12 #x310 16) here (addiu 13 13 1) (beq 0 0 here) (sll 0 0 0)))
                                  (+ #x110000 (* k #x1000)))
                                ,(+ #x110000 (* k #x1000))))))
(defmacro case-name (k) `(case ,k ,@(loop for (name) in *cases* for i from 0 collect `(,i (host-write-string ,name)))))
(defmacro case-waits (k) `(case ,k ,@(loop for (nil waits) in *cases* for i from 0 collect `(,i ,waits)) (t 0)))

(defun mix (h x)
  (declare (type (unsigned-byte 64) h x))
  (wrap 64 (+ (* h 31) (logxor x (ash h -17)))))

(defun start (org skip)
  "the machine as at the start, its clocks at 0, the program at ORG"
  (declare (type (unsigned-byte 32) org) (type (unsigned-byte 8) skip))
  (stage-reset)
  (kern-boot org 0)
  (dotimes (i 32) (setf (aref (mips-gpr *ee*) i) 0 (aref (mips-gprhi *ee*) i) 0))
  (setf (mips-hi *ee*) 0 (mips-lo *ee*) 0 (mips-hi1 *ee*) 0 (mips-lo1 *ee*) 0 (mips-sa *ee*) 0 (mips-retired *ee*) 0
        (aref (mips-gpr *ee*) 14) 1 (aref (mips-gprhi *ee*) 11) 1 (aref (mips-cop0 *ee*) 9) 0)
  (dotimes (i 32) (ram-write32 (+ #x200300 (* 4 i)) 0))
  ;; the list's functions: one looks at a word that nobody writes, one at the handler's
  (put-program *look-1* #x100900)
  (put-program *look-2* #x100A00)
  (ram-write32 #x200340 #x100900) (ram-write32 #x200344 #x100A00)
  (isa.gs:gs-reset *gsm*)
  (dotimes (i 4) (setf (aref *tm-mode* i) 0 (aref *tm-comp* i) 0 (aref *tm-hold* i) 0
                       (aref *tm-base-cycle* i) 0 (aref *tm-base-count* i) 0))
  (setq *ee-cycles* 0 *ee-insns* 0 *ee-retired-mark* 0 *cop0-synced* 0 *iop-cycles* 0 *iop-ee-mark* 0 *intc-stat* 0 *run-stop* 0
        *kern-exit* 0 *vblanks* 0 *vblank-cycles* 150001 *vblank-len* 5000 *next-vblank* 100001 *next-vblank-end* #xFFFFFFFFFFFFFFFF
        *vsync-flag* #x200300 *idle-skip* skip *idle-skips* 0 *idle-insns* 0 *ee-waits* 0 *ee-whole* 0)
  (dotimes (k core::+wait-places+) (setf (aref core::*wait-place-pc* k) #xFFFFFFFF))
  nil)

(defun end-state ()
  "a hash of what the program and the machine's clocks can show"
  (let ((h 0))
    (declare (type (unsigned-byte 64) h))
    (isa.mips::r5900-counters-sync *ee*)
    (dotimes (i 32) (setq h (mix h (aref (mips-gpr *ee*) i)) h (mix h (aref (mips-gprhi *ee*) i))))
    (setq h (mix h (mips-hi *ee*)) h (mix h (mips-lo *ee*)) h (mix h (mips-hi1 *ee*)) h (mix h (mips-lo1 *ee*)) h (mix h (mips-sa *ee*))
          h (mix h (mips-pc *ee*)) h (mix h (mips-npc *ee*)) h (mix h (mips-bd *ee*)) h (mix h (mips-retired *ee*))
          h (mix h (aref (mips-cop0 *ee*) 9)) h (mix h *ee-cycles*) h (mix h *ee-insns*) h (mix h *iop-cycles*) h (mix h *vblanks*))
    (dotimes (i 32) (setq h (mix h (ram-read32 (+ #x200300 (* 4 i))))))
    h))

(define-entry main "main" ()
  (isa.gs:gs-reset *gsm*)
  (setq *kern-log* 0 *fmt-verbose* 0)
  (put-program *handler* #x108000)
  (put-program *setup* #x100000)
  (put-cases)
  ;; the handler stays installed for the runs after this one
  (start #x100000 0)
  (ps2-run 1001 0 #xFFFFFFFFFFFFFFFF)
  (dotimes (k +cases+)
    (let ((org (case-at k)) (on 0) (off 0) (left 0) (counted 0) (skips 0))
      (declare (type (unsigned-byte 32) org left) (type (unsigned-byte 64) on off counted skips))
      (start org 1)
      (ps2-run 300001 0 #xFFFFFFFFFFFFFFFF)
      (setq on (end-state) counted *idle-insns* skips *idle-skips* left (ram-read32 #x200310))
      (start org 0)
      (ps2-run 300001 0 #xFFFFFFFFFFFFFFFF)
      (setq off (end-state))
      (case-name k)
      (cond ((= on off) (host-write-string ": the same end"))
            (t (setq *fails* (+ *fails* 1)) (host-write-string ": ANOTHER END")))
      (when (or (= left 0) (/= *idle-insns* 0))
        (setq *fails* (+ *fails* 1)) (host-write-string ", THE LOOP WAS NOT LEFT OR THE REFERENCE COUNTED"))
      (cond ((= (case-waits k) 0)
             (if (and (= counted 0) (= skips 0))
                 (host-write-string ", none counted, as it must be")
                 (progn (setq *fails* (+ *fails* 1)) (host-write-string ", TURNS COUNTED THAT ARE NOT ALIKE"))))
            (t (host-write-string ", counted ") (host-write-udec counted)
               (host-write-string " of ") (host-write-udec (floor left +ee-cpi+)) (host-write-string " instructions")
               (when (or (= counted 0) (= skips 0)) (setq *fails* (+ *fails* 1)))))
      (host-newline)))
  ;; a turn that proves nothing is a part of its slice: the slice ends where it would have ended without the look (the IOP and
  ;; the events come then)
  (start (case-at 5) 1)
  (let ((whole 0) (misses *wait-misses*))
    (declare (type (unsigned-byte 32) whole) (type (unsigned-byte 64) misses))
    (dotimes (k 8) (when (= (ee-slice *ee* 2000) 2000) (setq whole (+ whole 1))))
    (setq misses (- *wait-misses* misses))
    (unless (and (= whole 8) (> misses 0)) (setq *fails* (+ *fails* 1)))
    (host-write-string "slices of the loop with a counter, 2000 instructions each: ") (host-write-udec whole)
    (host-write-string " of 8 whole, turns that proved nothing in them: ") (host-write-udec misses) (host-newline))
  ;; a kernel's call ends its slice: the short slices of a loop that calls are not looked at
  (put-program *caller* #x100B00)
  (start #x100B00 1)
  (let ((turns *wait-turns-run*))
    (declare (type (unsigned-byte 64) turns))
    (ps2-run 20001 0 #xFFFFFFFFFFFFFFFF)
    (setq turns (- *wait-turns-run* turns))
    (unless (= turns 0) (setq *fails* (+ *fails* 1)))
    (host-write-string "a loop that calls the kernel: ") (host-write-udec *ee-insns*) (host-write-string " instructions, turns tried ")
    (host-write-udec turns) (host-newline))
  ;; 1000h and 4 have one entry in the table of places: the second does not take over what the first one's misses added up to
  (setq *wait-counted* 0)
  (dotimes (k 4) (wait-place-ended #x1000))
  (wait-place-ended 4)
  (let ((same (if (= (core::wait-place #x1000) (core::wait-place 4)) 1 0)) (pause (aref core::*wait-place-pause* (core::wait-place 4))))
    (declare (type (unsigned-byte 32) same pause))
    (unless (and (= same 1) (= pause 1)) (setq *fails* (+ *fails* 1)))
    (host-write-string "a place's first miss after four of another in its entry: looks let pass ") (host-write-udec pause) (host-newline))
  ;; a proved wait counts all the way to the next EE or LLE-IOP event in one skip slice instead of re-proving every +SLICE+
  (start (case-at 0) 1)
  (ps2-run 300001 0 #xFFFFFFFFFFFFFFFF)
  (let ((skips *idle-skips*) (iop-quiet-ok 0) (iop-busy-ok 0))
    (declare (type (unsigned-byte 64) skips) (type (unsigned-byte 32) iop-quiet-ok iop-busy-ok))
    (start (case-at 0) 1)
    (setq *iop-lle-on* 1 *iop-idle* 1 *iop-ictrl* 0 *iop-cycles* 100 *iop-ee-mark* 800 *icnt-next* 2600)
    (when (= (iop-quiet-until) (+ 800 (* 8 2500))) (setq iop-quiet-ok 1))
    (setq *iop-idle* 0)
    (when (= (iop-quiet-until) 0) (setq iop-busy-ok 1))
    (setq *iop-lle-on* 0 *iop-idle* 1 *icnt-next* +rcnt-never+)
    (unless (and (= skips 1) (= iop-quiet-ok 1) (= iop-busy-ok 1)) (setq *fails* (+ *fails* 1)))
    (host-write-string "a wait to vblank takes one skip slice: slices ") (host-write-udec skips)
    (host-write-string ", lle-iop quiet stops at icnt-next ") (host-write-udec iop-quiet-ok)
    (host-write-string ", lle-iop busy stays at slice ") (host-write-udec iop-busy-ok) (host-newline))
  (host-write-string "fails ") (host-write-udec *fails*) (host-newline)
  nil)

#-ctil (main)
