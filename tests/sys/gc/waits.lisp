;;;; waits.lisp - GameCube/Wii idle loops (WAIT-TURNS): b ., RAM-flag wait, and MMIO/device-poll refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each small PowerPC program runs in MEM1 (with the IPL's BATs, via DOL-BOOT) for 50001 instructions twice:
;;;; with *IDLE-SKIP* 1 (WAIT-TURNS fast-forwarding proven wait loops up to the next scheduled event) and with
;;;; *IDLE-SKIP* 0 (every instruction stepped). Both runs must end with the exact same *NOW*, *INSNS*, PC,
;;;; registers, and MEM1 state.
;;;;
;;;; Cases covered:
;;;;   1. b . (0x48000000) wakes on the exact Decrementer interrupt cycle.
;;;;   2. RAM-flag wait loop (lwz/cmpwi/beq on MEM1) fast-forwards across events and exits on the exact cycle
;;;;      the Decrementer handler sets the flag.
;;;;   3. MMIO/device-polling loops (VI VCT, PI INTSR) are NEVER skipped (*IDLE-SKIPS* = 0, *IDLE-INSNS* = 0).
;;;;   4. Counter, store, and timebase-reading loops are NEVER skipped.

(in-package :sys.gc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *wait-asm-sizes* nil))

(defmacro def-wait-words (name program org)
  (let ((w (ppu-assemble program org)))
    (push (cons name (length w)) *wait-asm-sizes*)
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length w))) ,name))
       (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; Decrementer handler (real mode, 0x900):
;;   MEM1[0x2000] <- MFTB (exact wakeup timebase)
;;   MEM1[0x2004] <- SRR0 (exact interrupted PC)
;;   MEM1[0x2008] <- count += 1
;;   when count >= 2: MEM1[0x2010] <- 1 (sets the RAM flag on the 2nd DEC interrupt)
;;   reload DEC = 1000 ticks, rfi
(def-wait-words *wait-dec-handler*
  ((mtspr 272 4) (mtspr 273 5)
   (mftb 4) (stw 4 #x2000 0)
   (mfspr 4 26) (stw 4 #x2004 0)
   (lwz 4 #x2008 0) (addi 4 4 1) (stw 4 #x2008 0)
   (cmpwi 4 2) (blt noflag)
   (li 5 1) (stw 5 #x2010 0)
   noflag
   (li 4 1000) (mtspr 22 4)
   (mfspr 5 273) (mfspr 4 272) (rfi))
  #x900)

;; Case 0: b . (0x48000000) with DEC enabled
(def-wait-words *prog-self-loop*
  ((li 4 1000) (mtspr 22 4)
   (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
   spin (b spin))
  #x80003000)

;; Case 1: RAM-flag wait loop (MEM1 0x80002010), exits when 2nd DEC sets flag, records MFTB at 0x2014, then counts
(def-wait-words *prog-ram-flag*
  ((lis 4 #x8000) (ori 4 4 #x2010)
   (li 5 1000) (mtspr 22 5)
   (mfmsr 5) (ori 5 5 #x8000) (mtmsr 5)
   wait (lwz 3 0 4) (cmpwi 3 0) (beq wait)
   (mftb 6) (stw 6 4 4)
   done (addi 7 7 1) (b done))
  #x80003000)

;; Case 2: MMIO poll of VI VCT (0xCC00202C) - must NEVER be skipped
(def-wait-words *prog-mmio-vi*
  ((lis 4 #xCC00) (ori 4 4 #x202C)
   poll (lhz 3 0 4) (cmpwi 3 #x7FFF) (bne poll)
   (b poll))
  #x80003000)

;; Case 3: MMIO poll of PI INTSR (0xCC003000) - must NEVER be skipped
(def-wait-words *prog-mmio-pi*
  ((lis 4 #xCC00) (ori 4 4 #x3000)
   poll (lwz 3 0 4) (cmpwi 3 #x1234) (bne poll)
   (b poll))
  #x80003000)

;; Case 4: counter loop - must NEVER be skipped
(def-wait-words *prog-counter*
  ((li 5 0)
   loop (addi 5 5 1) (cmpwi 5 0) (bne loop)
   (b loop))
  #x80003000)

;; Case 5: store in loop - must NEVER be skipped
(def-wait-words *prog-store*
  ((lis 4 #x8000) (ori 4 4 #x2010)
   loop (lwz 3 0 4) (stw 3 8 4) (cmpwi 3 0) (beq loop)
   (b loop))
  #x80003000)

;; Case 6: timebase-reading loop - must NEVER be skipped
(def-wait-words *prog-mftb*
  (loop (mftb 3) (cmpwi 3 #x7FFF) (bne loop)
   (b loop))
  #x80003000)

(defmacro load-wait-words (arr pa)
  (let ((n (cdr (assoc arr *wait-asm-sizes*))))
    `(dotimes (i ,n) (gc-write32 (+ ,pa (* 4 i)) (aref ,arr i)))))

(defun wait-mix (h x)
  (declare (type u64 h x))
  (wrap 64 (+ (* h 31) (logxor x (ash h -17)))))

(defun wait-state-hash ()
  (let ((h 0))
    (declare (type u64 h))
    (dotimes (i 32) (setq h (wait-mix h (aref (ppu-gpr *cpu*) i))))
    (setq h (wait-mix h (ppu-cr *cpu*))
          h (wait-mix h (ppu-xer *cpu*))
          h (wait-mix h (ppu-lr *cpu*))
          h (wait-mix h (ppu-ctr *cpu*))
          h (wait-mix h (ppu-pc *cpu*))
          h (wait-mix h (ppu-msr *cpu*))
          h (wait-mix h *now*)
          h (wait-mix h *insns*))
    (dotimes (i 8) (setq h (wait-mix h (gc-read32 (+ #x2000 (* 4 i))))))
    h))

(defun run-wait-case (which skip)
  (declare (type u8 which skip))
  (gc-reset)
  ;; clear scratch MEM1 0x2000..0x201F
  (dotimes (i 8) (gc-write32 (+ #x2000 (* 4 i)) 0))
  ;; install DEC handler at physical 0x900
  (load-wait-words *wait-dec-handler* #x900)
  ;; install test program at physical 0x3000 (EA 0x80003000 via DOL-BOOT BATs)
  (case which
    (0 (load-wait-words *prog-self-loop* #x3000))
    (1 (load-wait-words *prog-ram-flag* #x3000))
    (2 (load-wait-words *prog-mmio-vi* #x3000))
    (3 (load-wait-words *prog-mmio-pi* #x3000))
    (4 (load-wait-words *prog-counter* #x3000))
    (5 (load-wait-words *prog-store* #x3000))
    (t (load-wait-words *prog-mftb* #x3000)))
  (setq *dol-entry* #x80003000)
  (dol-boot)
  (setq *fmt-verbose* 0 *cpi* 1 *frame-limit* 0 *insn-limit* 50001 *idle-skip* skip)
  (gc-run)
  (wait-state-hash))

(defun check-wait-case (which expects-skip)
  (declare (type u8 which expects-skip))
  (let ((h-on 0) (h-off 0) (skips-on 0) (insns-on 0) (skips-off 0) (insns-off 0) (same 0) (skip-ok 0))
    (declare (type u64 h-on h-off skips-on insns-on skips-off insns-off) (type u8 same skip-ok))
    (setq h-on (run-wait-case which 1) skips-on *idle-skips* insns-on *idle-insns*)
    (setq h-off (run-wait-case which 0) skips-off *idle-skips* insns-off *idle-insns*)
    (setq same (if (= h-on h-off) 1 0))
    (setq skip-ok (if (= expects-skip 1)
                      (if (and (> skips-on 0) (> insns-on 0) (= skips-off 0) (= insns-off 0)) 1 0)
                      (if (and (= skips-on 0) (= insns-on 0) (= skips-off 0) (= insns-off 0)) 1 0)))
    (host-write-string "case ") (host-write-udec which)
    (host-write-string ": same=") (host-write-udec same)
    (host-write-string " skip-ok=") (host-write-udec skip-ok)
    (host-newline)
    (if (and (= same 1) (= skip-ok 1)) 0 1)))

(define-entry main "main" ()
  (let ((fails 0))
    (declare (type u32 fails))
    (setq fails (+ fails (check-wait-case 0 1)))
    (setq fails (+ fails (check-wait-case 1 1)))
    (setq fails (+ fails (check-wait-case 2 0)))
    (setq fails (+ fails (check-wait-case 3 0)))
    (setq fails (+ fails (check-wait-case 4 0)))
    (setq fails (+ fails (check-wait-case 5 0)))
    (setq fails (+ fails (check-wait-case 6 0)))
    (host-write-string "fails=") (host-write-udec fails) (host-newline)
    (if (= fails 0) 0 1)))

#-ctil (main)
