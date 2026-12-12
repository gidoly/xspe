;;;; low.lisp - the GameCube machine as a program, evaluated and lowered to C: a DOL of ours boots, draws its XFB and takes interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Only the static subset (docs/lisp.md): ctil evaluates it (gc_low, with
;;;; run.lisp) and lowers it to C (lower_gc_low); both must print
;;;; tests/golden/gc_low.out. The program is ours, assembled at transpile
;;;; time (src/isa/ppc/asm.lisp) and put into a DOL in memory, which the
;;;; loader reads (src/sys/gc/dol.lisp) and boots as the IPL would. It sets
;;;; the VI for a small interlaced picture, so that the evaluator runs it in
;;;; seconds: 64 pixels (WPL 4) by 2 x 48 lines (ACV 48), HLW 40 at 54 MHz
;;;; (720 cycles a half-line), EQU 6, PRB 2 and PSB 2 (odd field: 118
;;;; half-lines) and 3 (even field: 119, odd: interlaced), its XFB at
;;;; 100000h (the bottom field's lines 128 bytes on, STD 8); it fills it with
;;;; four bars of 16 pixels (white, red, green, blue: their Y Cb Y Cr
;;;; words), installs an external interrupt handler (at 500h: it counts at
;;;; 100h and clears DI0) and a decrementer handler (at 900h: it counts at
;;;; 104h and writes DEC again, 1000 ticks), enables DI0 at line 1 and the
;;;; VI's line in PI, and spins with MSR[EE] set. The run: 4 fields.

(in-package :sys.gc)

;; NAME: the words of PROGRAM assembled at ORG, a vector of a size known at transpile time
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *asm-sizes* nil "((name . words) ...)"))
(defmacro def-asm-words (name program org)
  (let ((w (ppu-assemble program org)))
    (push (cons name (length w)) *asm-sizes*)
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length w))) ,name))
       (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

(def-asm-words *main*
   ((lis 3 #xCC00) (ori 3 3 #x2000)                          ; the VI, through DBAT1
    (li 4 #x306) (sth 4 0 3)                                 ; VTR: ACV 48, EQU 6
    (li 4 40) (stw 4 4 3)                                    ; HTR0: HLW 40
    (lis 4 2) (ori 4 4 2) (stw 4 #xC 3)                      ; VTO: PSB 2, PRB 2
    (lis 4 3) (ori 4 4 2) (stw 4 #x10 3)                     ; VTE: PSB 3, PRB 2
    (lis 4 #x1000) (ori 4 4 #x8000) (stw 4 #x1C 3)           ; TFBL: POFF, 100000h >> 5
    (li 4 #x0408) (sth 4 #x48 3)                             ; WPL 4, STD 8
    (li 4 #x8004) (rlwinm 4 4 0 16 31) (stw 4 #x24 3)        ; BFBL: (100000h + 128) >> 5
    (li 4 1) (sth 4 #x6C 3)                                  ; 54 MHz
    (lis 4 #x1001) (ori 4 4 1) (stw 4 #x30 3)                ; DI0: mask, VCT 1, HCT 1
    (li 4 0) (stw 4 #x34 3) (stw 4 #x38 3) (stw 4 #x3C 3)    ; DI1-DI3 off
    ;; the bars: 96 lines of 32 words, 8 of each colour, at C0100000h (uncached)
    (lis 5 #xC010)
    (li 6 96)
    line
    (lis 7 #xEB80) (ori 7 7 #xEB80) (li 8 8) (mtctr 8)
    w1 (stw 7 0 5) (addi 5 5 4) (bdnz w1)
    (lis 7 #x515A) (ori 7 7 #x51F0) (li 8 8) (mtctr 8)
    w2 (stw 7 0 5) (addi 5 5 4) (bdnz w2)
    (lis 7 #x9136) (ori 7 7 #x9122) (li 8 8) (mtctr 8)
    w3 (stw 7 0 5) (addi 5 5 4) (bdnz w3)
    (lis 7 #x29F0) (ori 7 7 #x296E) (li 8 8) (mtctr 8)
    w4 (stw 7 0 5) (addi 5 5 4) (bdnz w4)
    (addic. 6 6 -1) (bne line)
    ;; PI's mask: VI's line; DEC 1000 ticks; MSR[EE]
    (lis 3 #xCC00) (ori 3 3 #x3000) (li 4 #x100) (stw 4 4 3)
    (li 4 1000) (mtspr 22 4)
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
    spin (b spin))
   #x80003000)

;; the external interrupt (real mode): count at 100h, DI0's status cleared, back
(def-asm-words *vi-handler*
   ((mtspr 272 3) (mtspr 273 4)
    (lwz 4 #x100 0) (addi 4 4 1) (stw 4 #x100 0)
    (lis 3 #x0C00) (ori 3 3 #x2030) (li 4 #x1001) (sth 4 0 3)
    (mfspr 3 272) (mfspr 4 273) (rfi))
   #x500)

;; the decrementer (real mode): count at 104h, DEC 1000 again, back
(def-asm-words *dec-handler*
   ((mtspr 272 4)
    (lwz 4 #x104 0) (addi 4 4 1) (stw 4 #x104 0)
    (li 4 1000) (mtspr 22 4)
    (mfspr 4 272) (rfi))
   #x900)

(defmacro put-section (d k off addr words)
  "DOL section K (text) at file offset OFF, address ADDR, with the words of WORDS (DEF-ASM-WORDS)"
  (let ((n (cdr (assoc words *asm-sizes*))))
    `(progn
       (mem-write 32 (+ ,d (* 4 ,k)) ,off)
       (mem-write 32 (+ ,d #x48 (* 4 ,k)) ,addr)
       (mem-write 32 (+ ,d #x90 (* 4 ,k)) ,(* 4 n))
       (dotimes (i ,n) (mem-write 32 (+ ,d ,off (* 4 i)) (aref ,words i))))))

(define-entry main "main" ()
  (setq *fmt-verbose* 1)
  (gc-reset)
  ;; the DOL in staging memory: three text sections, no data, no BSS
  (let ((d (stage-alloc #x1000)))
    (dotimes (i 64) (mem-write 32 (+ d (* 4 i)) 0))
    (put-section d 0 #x100 #x80003000 *main*)
    (put-section d 1 #x800 #x80000500 *vi-handler*)
    (put-section d 2 #x900 #x80000900 *dec-handler*)
    (mem-write 32 (+ d #xE0) #x80003000)
    (setq *dol-ea* d)
    (host-write-string "parse ")
    (host-write-dec (dol-parse #x1000))
    (host-newline))
  (dol-boot)
  (setq *frame-limit* 4 *hash-every* 2)
  (loop while (= *gc-stop* 0) do (gc-run))
  (say 0 "stop " (udec *gc-stop*) ", fields " (udec *frames*) ", pc " (hex (wrap 32 (ppu-pc *cpu*)) 8)
       ", msr " (hex (ppu-msr *cpu*) 8) ", VI interrupts " (udec (mem-read 32 #x100))
       ", decrementer interrupts " (udec (mem-read 32 #x104)))
  (say 0 "pixels " (hex (xfb-pixel 8 10) 8) " " (hex (xfb-pixel 24 11) 8) " " (hex (xfb-pixel 40 50) 8) " "
       (hex (xfb-pixel 56 95) 8))
  (say 0 "unknown accesses " (udec *io-unknown-count*) ", unmapped " (udec *gc-unmapped*)))
