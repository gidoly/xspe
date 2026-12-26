;;;; a32chain.lisp - AArch32 block chaining parity and safety tests (rec_a32_chain).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies define-rec-sets-guest :chain t for A32/Thumb against arm-step:
;;;;   1. Tight ARM SUBS+BNE loop (verifies rec-linked > 0 and SVC bailout)
;;;;   2. 2-way conditional branch loop (both taken and fallthrough linked)
;;;;   3. ARM <-> Thumb BX mode switch + Thumb loop chaining (no mode-mismatch mislink)
;;;;   4. Thumb IT carried-state block inside a loop
;;;;   5. Mid-loop max budget truncation + explicit stop PC
;;;;   6. rec-reset flush safety (overwriting code at same PC)

(in-package :rec)

(defconstant +org+ #x10000 "program base address")
(defconstant +no-stop+ #xFFFFFFFFFFFFFFFF "no stop address")
(defvar *ref* (make-arm))
(defvar *jit* (make-arm))
(defparameter *ok* 1)

(defun init-cpu (cpu thumb pc r0 r1 r2 lr)
  (declare (type arm cpu) (type u32 thumb pc r0 r1 r2 lr))
  (dotimes (i 16) (setf (aref (arm-r cpu) i) 0))
  (setf (aref (arm-r cpu) 0) r0
        (aref (arm-r cpu) 1) r1
        (aref (arm-r cpu) 2) r2
        (aref (arm-r cpu) 14) lr
        (arm-cpsr cpu) (logior #x10 (ash thumb 5))
        (arm-pc cpu) pc
        (arm-exc cpu) 0)
  nil)

(defun step-ref (stop max)
  (declare (type u64 stop max))
  (let ((n 0))
    (declare (type u64 n))
    (loop
      (when (or (>= n max) (= (arm-pc *ref*) stop) (/= (arm-exc *ref*) 0))
        (return n))
      (arm-step *ref*)
      (setq n (+ n 1)))))

(defun check-parity (label rn jn)
  (declare (type u64 rn jn))
  (let ((same (and (= rn jn)
                   (= (arm-pc *ref*) (arm-pc *jit*))
                   (= (arm-cpsr *ref*) (arm-cpsr *jit*))
                   (= (arm-exc *ref*) (arm-exc *jit*)))))
    (dotimes (i 15)
      (unless (= (aref (arm-r *ref*) i) (aref (arm-r *jit*) i))
        (setq same nil)))
    (unless same
      (setq *ok* 0)
      (host-write-string "FAIL ") (host-write-string label)
      (host-write-string " rn=") (host-write-udec rn)
      (host-write-string " jn=") (host-write-udec jn)
      (host-write-string " pc=") (host-write-hex (arm-pc *ref*) 8)
      (host-write-string "/") (host-write-hex (arm-pc *jit*) 8)
      (host-write-string " cpsr=") (host-write-hex (arm-cpsr *ref*) 8)
      (host-write-string "/") (host-write-hex (arm-cpsr *jit*) 8)
      (host-write-string " exc=") (host-write-udec (arm-exc *ref*))
      (host-write-string "/") (host-write-udec (arm-exc *jit*))
      (host-newline))
    same))

(defun check-flag (label cond)
  (unless cond
    (setq *ok* 0)
    (host-write-string "FAIL ") (host-write-string label) (host-newline))
  nil)

(defun test-tight-loop ()
  "1. Tight ARM SUBS+BNE loop + SVC bailout (must chain: rec-linked > 0)."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE2811001 :le) ; ADD  r1, r1, #1
  (mem-write 32 (+ +org+ 4)  #xE2500001 :le) ; SUBS r0, r0, #1
  (mem-write 32 (+ +org+ 8)  #x1AFFFFFC :le) ; BNE  +0  (pc+8=+16, delta=-16 -> -4 = 0xFFFFFC)
  (mem-write 32 (+ +org+ 12) #xEF000000 :le) ; SVC  #0
  (mem-write 32 (+ +org+ 16) #xE2811063 :le) ; ADD  r1, r1, #99 (must NOT execute)
  (let ((before (rec-linked)))
    (declare (type u64 before))
    (init-cpu *ref* 0 +org+ 50 0 0 0)
    (init-cpu *jit* 0 +org+ 50 0 0 0)
    (let ((rn (step-ref +no-stop+ 10000))
          (jn (rec-run *jit* +no-stop+ 10000)))
      (check-parity "tight-loop" rn jn)
      (check-flag "tight-loop-exc" (= (arm-exc *jit*) 3))
      (check-flag "tight-loop-r1" (= (aref (arm-r *jit*) 1) 50))
      (check-flag "tight-loop-linked" (> (rec-linked) before)))))

(defun test-two-way-branch ()
  "2. 2-way conditional branch inside an ARM loop (both taken and fallthrough)."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE2800001 :le) ; ADD  r0, r0, #1
  (mem-write 32 (+ +org+ 4)  #xE2103001 :le) ; ANDS r3, r0, #1
  (mem-write 32 (+ +org+ 8)  #x0A000000 :le) ; BEQ  +16 (skip next insn)
  (mem-write 32 (+ +org+ 12) #xE2811001 :le) ; ADD  r1, r1, #1
  (mem-write 32 (+ +org+ 16) #xE3500014 :le) ; CMP  r0, #20
  (mem-write 32 (+ +org+ 20) #x1AFFFFF9 :le) ; BNE  +0  (pc+8=+28, delta=-28 -> -7 = 0xFFFFF9)
  (mem-write 32 (+ +org+ 24) #xEF000000 :le) ; SVC  #0
  (let ((before (rec-linked)))
    (declare (type u64 before))
    (init-cpu *ref* 0 +org+ 0 0 0 0)
    (init-cpu *jit* 0 +org+ 0 0 0 0)
    (let ((rn (step-ref +no-stop+ 10000))
          (jn (rec-run *jit* +no-stop+ 10000)))
      (check-parity "two-way" rn jn)
      (check-flag "two-way-r1" (= (aref (arm-r *jit*) 1) 10))
      (check-flag "two-way-linked" (> (rec-linked) before)))))

(defun test-arm-thumb-bx ()
  "3. ARM <-> Thumb BX mode switch + Thumb loop chaining (no mode-mismatch mislink)."
  (rec-reset)
  ;; ARM caller at +org+
  (mem-write 32 (+ +org+ 0)  #xE2811001 :le) ; ADD r1, r1, #1
  (mem-write 32 (+ +org+ 4)  #xE12FFF12 :le) ; BX  r2  (ARM -> Thumb)
  (mem-write 32 (+ +org+ 8)  #xE281100A :le) ; ADD r1, r1, #10 (return target in ARM)
  (mem-write 32 (+ +org+ 12) #xEF000000 :le) ; SVC #0
  ;; Thumb callee at +org+ + #x20
  (mem-write 16 (+ +org+ #x20) #x3101 :le)   ; ADD r1, #1
  (mem-write 16 (+ +org+ #x22) #x3801 :le)   ; SUB r0, #1 (sets flags)
  (mem-write 16 (+ +org+ #x24) #xD1FC :le)   ; BNE +0x20
  (mem-write 16 (+ +org+ #x26) #x4770 :le)   ; BX  lr  (Thumb -> ARM)
  (let ((before (rec-linked)))
    (declare (type u64 before))
    ;; Run twice without rec-reset to exercise cached cells across ARM <-> Thumb switches
    (dotimes (pass 2)
      (let ((n (if (= pass 0) 10 15)))
        (declare (type u32 n))
        (init-cpu *ref* 0 +org+ n 0 (+ +org+ #x21) (+ +org+ 8))
        (init-cpu *jit* 0 +org+ n 0 (+ +org+ #x21) (+ +org+ 8))
        (let ((rn (step-ref +no-stop+ 10000))
              (jn (rec-run *jit* +no-stop+ 10000)))
          (check-parity "arm-thumb-bx" rn jn)
          (check-flag "arm-thumb-bx-r1" (= (aref (arm-r *jit*) 1) (+ n 11))))))
    (check-flag "arm-thumb-bx-linked" (> (rec-linked) before))))

(defun test-thumb-it ()
  "4. Thumb IT carried-state block inside a loop."
  (rec-reset)
  (mem-write 16 (+ +org+ #x40) #x2805 :le)   ; CMP r0, #5
  (mem-write 16 (+ +org+ #x42) #xBF0C :le)   ; ITE EQ
  (mem-write 16 (+ +org+ #x44) #x3103 :le)   ; ADDEQ r1, #3
  (mem-write 16 (+ +org+ #x46) #x3107 :le)   ; ADDNE r1, #7
  (mem-write 16 (+ +org+ #x48) #x3001 :le)   ; ADD r0, #1
  (mem-write 16 (+ +org+ #x4A) #x280A :le)   ; CMP r0, #10
  (mem-write 16 (+ +org+ #x4C) #xD1F8 :le)   ; BNE +0x40
  (mem-write 16 (+ +org+ #x4E) #xDF00 :le)   ; SVC #0
  (init-cpu *ref* 1 (+ +org+ #x40) 0 0 0 0)
  (init-cpu *jit* 1 (+ +org+ #x40) 0 0 0 0)
  (let ((rn (step-ref +no-stop+ 10000))
        (jn (rec-run *jit* +no-stop+ 10000)))
    (check-parity "thumb-it" rn jn)
    ;; 1 iteration with r0==5 (+3) + 9 iterations with r0!=5 (+63) = 66
    (check-flag "thumb-it-r1" (= (aref (arm-r *jit*) 1) 66))))

(defun test-budget-stop-reset ()
  "5 & 6. Mid-loop max budget truncation, explicit stop PC, and rec-reset flush safety."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE2811001 :le) ; ADD  r1, r1, #1
  (mem-write 32 (+ +org+ 4)  #xE2500001 :le) ; SUBS r0, r0, #1
  (mem-write 32 (+ +org+ 8)  #x1AFFFFFC :le) ; BNE  +0
  (mem-write 32 (+ +org+ 12) #xEF000000 :le) ; SVC  #0
  ;; Warm up link cell first
  (init-cpu *jit* 0 +org+ 20 0 0 0)
  (rec-run *jit* +no-stop+ 10000)
  ;; Mid-loop budget truncation: max = 7 (2 full 3-insn blocks + 1 stepped insn)
  (init-cpu *ref* 0 +org+ 50 0 0 0)
  (init-cpu *jit* 0 +org+ 50 0 0 0)
  (let ((rn (step-ref +no-stop+ 7))
        (jn (rec-run *jit* +no-stop+ 7)))
    (check-parity "budget-trunc" rn jn)
    (check-flag "budget-trunc-n" (= jn 7)))
  ;; Explicit stop PC inside loop body
  (init-cpu *ref* 0 +org+ 50 0 0 0)
  (init-cpu *jit* 0 +org+ 50 0 0 0)
  (let ((rn (step-ref (+ +org+ 4) 100))
        (jn (rec-run *jit* (+ +org+ 4) 100)))
    (check-parity "stop-pc" rn jn)
    (check-flag "stop-pc-at" (= (arm-pc *jit*) (+ +org+ 4))))
  ;; rec-reset flush safety: overwrite code at same PC (+5 instead of +1)
  (rec-reset)
  (mem-write 32 (+ +org+ 0) #xE2811005 :le)  ; ADD  r1, r1, #5
  (init-cpu *ref* 0 +org+ 20 0 0 0)
  (init-cpu *jit* 0 +org+ 20 0 0 0)
  (let ((rn (step-ref +no-stop+ 10000))
        (jn (rec-run *jit* +no-stop+ 10000)))
    (check-parity "reset-flush" rn jn)
    (check-flag "reset-flush-r1" (= (aref (arm-r *jit*) 1) 100))))

(defun test-guard-same-pc-mode-and-it ()
  "7. Populated native BX link cell at SAME PC in opposite mode (T=0 vs T=1) + nonzero ITSTATE exit."
  ;; Part A: ARM native BX r2 populates Way 0 with ARM block at +0x60 (+100 to r1);
  ;; then same BX r2 targets Thumb at the EXACT SAME PC +0x60 (r2 = +0x61, T=1).
  ;; Only rec-emit-link-guard prevents jumping into the cached ARM block!
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE2811001 :le) ; ADD r1, r1, #1
  (mem-write 32 (+ +org+ 4)  #xE12FFF12 :le) ; BX  r2  (native!)
  (mem-write 32 (+ +org+ 8)  #xEF000000 :le) ; SVC #0
  ;; At +0x60: ARM word #xE2811064 (ADD r1, r1, #100) + BX lr (#xE12FFF1E);
  ;; Pass 1 runs ARM at +0x60 (populates BX r2's cell with pc=+0x60, T=0):
  (mem-write 32 (+ +org+ #x60) #xE2811064 :le) ; ADD r1, r1, #100
  (mem-write 32 (+ +org+ #x64) #xE12FFF1E :le) ; BX  lr
  (init-cpu *ref* 0 +org+ 0 0 (+ +org+ #x60) (+ +org+ 8))
  (init-cpu *jit* 0 +org+ 0 0 (+ +org+ #x60) (+ +org+ 8))
  (let ((rn (step-ref +no-stop+ 1000))
        (jn (rec-run *jit* +no-stop+ 1000)))
    (check-parity "same-pc-arm" rn jn)
    (check-flag "same-pc-arm-r1" (= (aref (arm-r *jit*) 1) 101)))
  ;; Now overwrite +0x60 with Thumb instructions (WITHOUT rec-reset: BX r2's cell still holds ARM +0x60!)
  ;; and call with r2 = +0x61 (T=1 -> same PC +0x60, opposite mode!).
  (mem-write 16 (+ +org+ #x60) #x3107 :le)   ; Thumb ADD r1, #7
  (mem-write 16 (+ +org+ #x62) #x4770 :le)   ; Thumb BX  lr
  (init-cpu *ref* 0 +org+ 0 0 (+ +org+ #x61) (+ +org+ 8))
  (init-cpu *jit* 0 +org+ 0 0 (+ +org+ #x61) (+ +org+ 8))
  (let ((rn (step-ref +no-stop+ 1000))
        (jn (rec-run *jit* +no-stop+ 1000)))
    (check-parity "same-pc-thumb-guard" rn jn)
    (check-flag "same-pc-thumb-guard-r1" (= (aref (arm-r *jit*) 1) 8)))
  ;; Part B: 64-insn Thumb block ending right after IT EQ (exits with live ITSTATE = #x08 /= 0):
  ;; Must bail out via rec-emit-link-guard and dispatch (+0x180, T=1, ITSTATE=#x08) instead of
  ;; chaining to an uncarried block at +0x180.
  (rec-reset)
  (let ((base (+ +org+ #x100)))
    (declare (type u32 base))
    ;; 62 ADD r2, #0 (NOP-like) + CMP r0, #0 at idx 62 + IT EQ at idx 63 (block ends at max 64 insns!)
    (dotimes (i 62) (mem-write 16 (+ base (* i 2)) #x3200 :le))
    (mem-write 16 (+ base 124) #x2800 :le)   ; CMP r0, #0
    (mem-write 16 (+ base 126) #xBF08 :le)   ; IT EQ  (sets ITSTATE = #x08 at end of 64-insn block!)
    (mem-write 16 (+ base 128) #x3105 :le)   ; ADDEQ r1, #5 (only runs when Z=1!)
    (mem-write 16 (+ base 130) #xDF00 :le)   ; SVC #0
    ;; First translate (+base+128) with ITSTATE=0 to ensure an uncarried block exists at the same PC
    (init-cpu *jit* 1 (+ base 128) 1 0 0 0)
    (rec-run *jit* +no-stop+ 100)
    ;; Now run from base with r0=0 (Z=1 -> ADDEQ executes, r1=5) and r0=1 (Z=0 -> ADDEQ skipped, r1=0)
    (dotimes (r0 2)
      (init-cpu *ref* 1 base r0 0 0 0)
      (init-cpu *jit* 1 base r0 0 0 0)
      (let ((rn (step-ref +no-stop+ 1000))
            (jn (rec-run *jit* +no-stop+ 1000)))
        (check-parity "itstate-exit-guard" rn jn)
        (check-flag "itstate-exit-r1" (= (aref (arm-r *jit*) 1) (if (= r0 0) 5 0)))))))

(define-entry main "main" ()
  (test-tight-loop)
  (test-two-way-branch)
  (test-arm-thumb-bx)
  (test-thumb-it)
  (test-budget-stop-reset)
  (test-guard-same-pc-mode-and-it)
  (if (= *ok* 1)
      (progn (host-write-string "PASS rec_a32_chain") (host-newline) 0)
      1))
