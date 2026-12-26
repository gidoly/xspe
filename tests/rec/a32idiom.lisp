;;;; a32idiom.lisp - AArch32 & Thumb-16 guarded vector memcpy/memset idiom tests (rec_a32_idiom).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies predicated & flag-countdown self-loop idioms (peel-1-iteration fast-path) against arm-step:
;;;;   1. A32 memcpy (LDRB post-inc, STRB post-inc, SUBS, BNE): cnt=17, cnt=512, cnt=16, cnt=0, overlap dst=src+1
;;;;   2. A32 memset (STRB post-inc, SUBS, BNE): cnt=17, cnt=512, cnt=16, cnt=0, mid-loop max budget truncation
;;;;   3. Thumb-16 memcpy & memset (LDRB/STRB/ADD/SUB/BNE): cnt=17, cnt=257, exact CPSR N/Z/C/V parity
;;;;   4. Verifies *rec-idiom-blocks* > 0 for both A32 and Thumb-16 loops!

(in-package :rec)

(defconstant +org+     #x10000 "code base")
(defconstant +src+     #x20000 "source buffer")
(defconstant +dst-ref+ #x30000 "reference dst buffer")
(defconstant +dst-jit+ #x40000 "JIT dst buffer")
(defconstant +no-stop+ #xFFFFFFFFFFFFFFFF "no stop address")

(defvar *ref* (make-arm))
(defvar *jit* (make-arm))
(defparameter *ok* 1)

(defun init-cpu (cpu thumb pc r0 r1 r2 r3)
  (declare (type arm cpu) (type u32 thumb pc r0 r1 r2 r3))
  (dotimes (i 16) (setf (aref (arm-r cpu) i) 0))
  (setf (aref (arm-r cpu) 0) r0
        (aref (arm-r cpu) 1) r1
        (aref (arm-r cpu) 2) r2
        (aref (arm-r cpu) 3) r3
        (arm-cpsr cpu) (logior #x10 (ash thumb 5))
        (arm-pc cpu) pc
        (arm-exc cpu) 0)
  nil)

(defun step-ref (max)
  (declare (type u64 max))
  (let ((n 0))
    (declare (type u64 n))
    (loop
      (when (or (>= n max) (/= (arm-exc *ref*) 0)) (return n))
      (arm-step *ref*)
      (setq n (+ n 1)))))

(defun seed-mem (base len salt)
  (declare (type u32 base len salt))
  (dotimes (i len)
    (mem-write 8 (+ base i) (logand (+ (* i 37) salt) #xFF) :le))
  nil)

(defun check-parity (label rn jn dst-a dst-b src-a src-b nbytes)
  (declare (type u64 rn jn) (type u32 dst-a dst-b src-a src-b nbytes))
  (let ((same (and (= rn jn)
                   (= (arm-pc *ref*) (arm-pc *jit*))
                   (= (arm-cpsr *ref*) (arm-cpsr *jit*))
                   (= (arm-exc *ref*) (arm-exc *jit*)))))
    (dotimes (i 15)
      (unless (or (= i 0) (= i 1) (= (aref (arm-r *ref*) i) (aref (arm-r *jit*) i)))
        (setq same nil)))
    ;; r0 (dst) and r1 (src) advance identically relative to their respective bases
    (unless (= (wrap 32 (- (aref (arm-r *ref*) 0) dst-a))
               (wrap 32 (- (aref (arm-r *jit*) 0) dst-b)))
      (setq same nil))
    (unless (= (wrap 32 (- (aref (arm-r *ref*) 1) src-a))
               (wrap 32 (- (aref (arm-r *jit*) 1) src-b)))
      (setq same nil))
    (dotimes (i nbytes)
      (unless (= (mem-read 8 (+ dst-a i) :le) (mem-read 8 (+ dst-b i) :le))
        (setq same nil)))
    (unless same
      (setq *ok* 0)
      (host-write-string "FAIL ") (host-write-string label)
      (host-write-string " rn=") (host-write-udec rn)
      (host-write-string " jn=") (host-write-udec jn)
      (host-write-string " cpsr=") (host-write-hex (arm-cpsr *ref*) 8)
      (host-write-string "/") (host-write-hex (arm-cpsr *jit*) 8)
      (host-write-string " r2=") (host-write-hex (aref (arm-r *ref*) 2) 8)
      (host-write-string "/") (host-write-hex (aref (arm-r *jit*) 2) 8)
      (host-newline))
    same))

(defun check-flag (label cond)
  (unless cond
    (setq *ok* 0)
    (host-write-string "FAIL ") (host-write-string label) (host-newline))
  nil)

(defun run-a32-memcpy-case (cnt lim)
  (declare (type u32 cnt lim))
  (let ((chk (max 32 cnt)))
    (declare (type u32 chk))
    (seed-mem +src+ (+ chk 16) 11)
    (seed-mem +dst-ref+ (+ chk 16) 77)
    (seed-mem +dst-jit+ (+ chk 16) 77)
    (init-cpu *ref* 0 +org+ +dst-ref+ +src+ cnt 0)
    (init-cpu *jit* 0 +org+ +dst-jit+ +src+ cnt 0)
    (let ((rn (step-ref lim))
          (jn (rec-run *jit* +no-stop+ lim)))
      (check-parity "a32-memcpy" rn jn +dst-ref+ +dst-jit+ +src+ +src+ (+ chk 8)))))

(defun test-a32-memcpy ()
  "A32 memcpy: LDRB r3,[r1],#1; STRB r3,[r0],#1; SUBS r2,r2,#1; BNE loop; SVC #0."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE4D13001 :le) ; LDRB r3, [r1], #1
  (mem-write 32 (+ +org+ 4)  #xE4C03001 :le) ; STRB r3, [r0], #1
  (mem-write 32 (+ +org+ 8)  #xE2522001 :le) ; SUBS r2, r2, #1
  (mem-write 32 (+ +org+ 12) #x1AFFFFFB :le) ; BNE  +0 (pc+8=+20, delta=-20 -> -5 = 0xFFFFFB)
  (mem-write 32 (+ +org+ 16) #xEF000000 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    ;; Test cnt=512 (bulk vector + 1 peeled), cnt=17 (min peel threshold), cnt=16 (scalar fallback),
    ;; cnt=0 (32-bit wrap guard: 0 -> 0xFFFFFFFF -> bail to scalar; lim=100 gives budget=25 >= 17)
    (run-a32-memcpy-case 512 100000)
    (run-a32-memcpy-case 17 100000)
    (run-a32-memcpy-case 16 100000)
    (run-a32-memcpy-case 1 100000)
    (run-a32-memcpy-case 0 100)
    (check-flag "a32-memcpy-idiom-hit" (> *rec-idiom-blocks* before)))
  ;; Forward-alias overlap safety: dst = src + 1 (must fall back to scalar byte-by-byte fill!)
  (seed-mem +dst-ref+ 128 3)
  (seed-mem +dst-jit+ 128 3)
  (mem-write 8 +dst-ref+ #xAB :le)
  (mem-write 8 +dst-jit+ #xAB :le)
  (init-cpu *ref* 0 +org+ (+ +dst-ref+ 1) +dst-ref+ 80 0)
  (init-cpu *jit* 0 +org+ (+ +dst-jit+ 1) +dst-jit+ 80 0)
  (let ((rn (step-ref 10000))
        (jn (rec-run *jit* +no-stop+ 10000)))
    (check-parity "a32-memcpy-overlap" rn jn (+ +dst-ref+ 1) (+ +dst-jit+ 1) +dst-ref+ +dst-jit+ 96))
  ;; Backward overlap (dst = src - 1): safe for forward copy!
  (seed-mem +dst-ref+ 128 9)
  (seed-mem +dst-jit+ 128 9)
  (init-cpu *ref* 0 +org+ +dst-ref+ (+ +dst-ref+ 1) 80 0)
  (init-cpu *jit* 0 +org+ +dst-jit+ (+ +dst-jit+ 1) 80 0)
  (let ((rn (step-ref 10000))
        (jn (rec-run *jit* +no-stop+ 10000)))
    (check-parity "a32-memcpy-back" rn jn +dst-ref+ +dst-jit+ (+ +dst-ref+ 1) (+ +dst-jit+ 1) 96))
  ;; Forward non-aliasing distance (dst = src + 2*vec = +128, cnt = 160 so [128, 160) overlaps at exact 2*vec):
  (seed-mem +dst-ref+ 320 17)
  (seed-mem +dst-jit+ 320 17)
  (init-cpu *ref* 0 +org+ (+ +dst-ref+ 128) +dst-ref+ 160 0)
  (init-cpu *jit* 0 +org+ (+ +dst-jit+ 128) +dst-jit+ 160 0)
  (let ((rn (step-ref 10000))
        (jn (rec-run *jit* +no-stop+ 10000)))
    (check-parity "a32-memcpy-2vec" rn jn (+ +dst-ref+ 128) (+ +dst-jit+ 128) +dst-ref+ +dst-jit+ 176)))

(defun run-a32-memset-case (cnt lim)
  (declare (type u32 cnt lim))
  (seed-mem +dst-ref+ 540 55)
  (seed-mem +dst-jit+ 540 55)
  (init-cpu *ref* 0 +org+ +dst-ref+ 0 cnt #x5A)
  (init-cpu *jit* 0 +org+ +dst-jit+ 0 cnt #x5A)
  (let ((rn (step-ref lim))
        (jn (rec-run *jit* +no-stop+ lim)))
    (check-parity "a32-memset" rn jn +dst-ref+ +dst-jit+ 0 0 520)))

(defun test-a32-memset ()
  "A32 memset: STRB r3,[r0],#1; SUBS r2,r2,#1; BNE loop; SVC #0 + mid-loop max truncation."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE4C03001 :le) ; STRB r3, [r0], #1
  (mem-write 32 (+ +org+ 4)  #xE2522001 :le) ; SUBS r2, r2, #1
  (mem-write 32 (+ +org+ 8)  #x1AFFFFFC :le) ; BNE  +0 (pc+8=+16, delta=-16 -> -4 = 0xFFFFFC)
  (mem-write 32 (+ +org+ 12) #xEF000000 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (run-a32-memset-case 512 100000)
    (run-a32-memset-case 17 100000)
    (run-a32-memset-case 16 100000)
    (run-a32-memset-case 1 100000)
    (run-a32-memset-case 0 100)
    (run-a32-memset-case 512 100)
    (check-flag "a32-memset-idiom-hit" (> *rec-idiom-blocks* before))))

(defun run-t16-memcpy-case (cnt)
  (declare (type u32 cnt))
  (seed-mem +src+ 300 23)
  (seed-mem +dst-ref+ 300 99)
  (seed-mem +dst-jit+ 300 99)
  (init-cpu *ref* 1 +org+ +dst-ref+ +src+ cnt 0)
  (init-cpu *jit* 1 +org+ +dst-jit+ +src+ cnt 0)
  (let ((rn (step-ref 100000))
        (jn (rec-run *jit* +no-stop+ 100000)))
    (check-parity "t16-memcpy" rn jn +dst-ref+ +dst-jit+ +src+ +src+ 280)))

(defun test-t16-memcpy-memset ()
  "Thumb-16 memcpy & memset: LDRB/STRB/ADD/SUB/BNE with exact CPSR parity."
  ;; T16 memcpy: LDRB r3,[r1,#0]; STRB r3,[r0,#0]; ADD r1,#1; ADD r0,#1; SUB r2,#1; BNE loop; SVC #0
  (rec-reset)
  (mem-write 16 (+ +org+ 0)  #x780B :le) ; LDRB r3, [r1, #0]
  (mem-write 16 (+ +org+ 2)  #x7003 :le) ; STRB r3, [r0, #0]
  (mem-write 16 (+ +org+ 4)  #x3101 :le) ; ADD  r1, #1
  (mem-write 16 (+ +org+ 6)  #x3001 :le) ; ADD  r0, #1
  (mem-write 16 (+ +org+ 8)  #x3A01 :le) ; SUB  r2, #1
  (mem-write 16 (+ +org+ 10) #xD1F9 :le) ; BNE  +0 (pc+4=+14, delta=-14 -> -7 = 0xF9)
  (mem-write 16 (+ +org+ 12) #xDF00 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (run-t16-memcpy-case 257)
    (run-t16-memcpy-case 17)
    (run-t16-memcpy-case 16)
    (check-flag "t16-memcpy-idiom-hit" (> *rec-idiom-blocks* before)))
  ;; T16 memset: STRB r3,[r0,#0]; ADD r0,#1; SUB r2,#1; BNE loop; SVC #0
  (rec-reset)
  (mem-write 16 (+ +org+ 0)  #x7003 :le) ; STRB r3, [r0, #0]
  (mem-write 16 (+ +org+ 2)  #x3001 :le) ; ADD  r0, #1
  (mem-write 16 (+ +org+ 4)  #x3A01 :le) ; SUB  r2, #1
  (mem-write 16 (+ +org+ 6)  #xD1FB :le) ; BNE  +0 (pc+4=+10, delta=-10 -> -5 = 0xFB)
  (mem-write 16 (+ +org+ 8)  #xDF00 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (seed-mem +dst-ref+ 300 44)
    (seed-mem +dst-jit+ 300 44)
    (init-cpu *ref* 1 +org+ +dst-ref+ 0 257 #xC3)
    (init-cpu *jit* 1 +org+ +dst-jit+ 0 257 #xC3)
    (let ((rn (step-ref 100000))
          (jn (rec-run *jit* +no-stop+ 100000)))
      (check-parity "t16-memset" rn jn +dst-ref+ +dst-jit+ 0 0 280))
    (check-flag "t16-memset-idiom-hit" (> *rec-idiom-blocks* before))))

(defun test-a32-r15-special-reject ()
  "STRB r15, [r0], #1; SUBS r2, r2, #1; BNE loop: R15 (PC) is a special register and MUST fall back to scalar."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE4C0F001 :le) ; STRB r15, [r0], #1 (stores PC+8/12, NOT a normal GPR!)
  (mem-write 32 (+ +org+ 4)  #xE2522001 :le) ; SUBS r2, r2, #1
  (mem-write 32 (+ +org+ 8)  #x1AFFFFFC :le) ; BNE  +0
  (mem-write 32 (+ +org+ 12) #xEF000000 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (seed-mem +dst-ref+ 64 33)
    (seed-mem +dst-jit+ 64 33)
    (init-cpu *ref* 0 +org+ +dst-ref+ 0 32 0)
    (init-cpu *jit* 0 +org+ +dst-jit+ 0 32 0)
    (let ((rn (step-ref 10000))
          (jn (rec-run *jit* +no-stop+ 10000)))
      (check-parity "a32-r15-reject" rn jn +dst-ref+ +dst-jit+ 0 0 40)
      (check-flag "a32-r15-no-idiom" (= *rec-idiom-blocks* before)))))

(defun test-a32-pred-body-reject ()
  "STRCSB r3, [r0], #1; SUBS r2, r2, #1; BNE loop: predicated body store MUST reject idiom."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #x24C03001 :le) ; STRCSB r3, [r0], #1 (cond=2 CS, NOT AL!)
  (mem-write 32 (+ +org+ 4)  #xE2522001 :le) ; SUBS r2, r2, #1
  (mem-write 32 (+ +org+ 8)  #x1AFFFFFC :le) ; BNE  +0
  (mem-write 32 (+ +org+ 12) #xEF000000 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (seed-mem +dst-ref+ 64 29)
    (seed-mem +dst-jit+ 64 29)
    (init-cpu *ref* 0 +org+ +dst-ref+ 0 32 #x9D)
    (init-cpu *jit* 0 +org+ +dst-jit+ 0 32 #x9D)
    (let ((rn (step-ref 10000))
          (jn (rec-run *jit* +no-stop+ 10000)))
      (check-parity "a32-strcsb-reject" rn jn +dst-ref+ +dst-jit+ 0 0 40)
      (check-flag "a32-strcsb-no-idiom" (= *rec-idiom-blocks* before)))))

(defun test-a32-preinc-memcpy ()
  "A32 pre-increment memcpy: LDRB r3,[r1,#1]!; STRB r3,[r0,#1]!; SUBS r2,r2,#1; BNE loop; SVC #0."
  (rec-reset)
  (mem-write 32 (+ +org+ 0)  #xE5F13001 :le) ; LDRB r3, [r1, #1]!
  (mem-write 32 (+ +org+ 4)  #xE5E03001 :le) ; STRB r3, [r0, #1]!
  (mem-write 32 (+ +org+ 8)  #xE2522001 :le) ; SUBS r2, r2, #1
  (mem-write 32 (+ +org+ 12) #x1AFFFFFB :le) ; BNE  +0
  (mem-write 32 (+ +org+ 16) #xEF000000 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (seed-mem +src+ 128 71)
    (seed-mem +dst-ref+ 128 19)
    (seed-mem +dst-jit+ 128 19)
    (init-cpu *ref* 0 +org+ (- +dst-ref+ 1) (- +src+ 1) 96 0)
    (init-cpu *jit* 0 +org+ (- +dst-jit+ 1) (- +src+ 1) 96 0)
    (let ((rn (step-ref 10000))
          (jn (rec-run *jit* +no-stop+ 10000)))
      (check-parity "a32-preinc-memcpy" rn jn (- +dst-ref+ 1) (- +dst-jit+ 1) (- +src+ 1) (- +src+ 1) 112)
      (check-flag "a32-preinc-idiom-hit" (> *rec-idiom-blocks* before)))))

(defun test-t16-flag-clobber-reject ()
  "Thumb-16 flag-clobber: STRB r3,[r0,#0]; SUBS r2,#1; ADDS r0,#1; BNE loop. ADDS clobbers Z after SUBS -> reject."
  (rec-reset)
  (mem-write 16 (+ +org+ 0)  #x7003 :le) ; STRB r3, [r0, #0]
  (mem-write 16 (+ +org+ 2)  #x3A01 :le) ; SUBS r2, #1
  (mem-write 16 (+ +org+ 4)  #x3001 :le) ; ADDS r0, #1 (clobbers Z!)
  (mem-write 16 (+ +org+ 6)  #xD1FB :le) ; BNE  +0
  (mem-write 16 (+ +org+ 8)  #xDF00 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (seed-mem +dst-ref+ 64 23)
    (seed-mem +dst-jit+ 64 23)
    (init-cpu *ref* 1 +org+ +dst-ref+ 0 32 #x7E)
    (init-cpu *jit* 1 +org+ +dst-jit+ 0 32 #x7E)
    (let ((rn (step-ref 200))
          (jn (rec-run *jit* +no-stop+ 200)))
      (check-parity "t16-flag-clobber" rn jn +dst-ref+ +dst-jit+ 0 0 64)
      (check-flag "t16-flag-clobber-no-idiom" (= *rec-idiom-blocks* before)))))

(defun test-t16-it-block-reject ()
  "Thumb IT-block entry: IT EQ followed by T16 memset loop with CPSR.IT /= 0 -> MUST NOT emit idiom."
  (rec-reset)
  (mem-write 16 (+ +org+ 0)  #xBF08 :le) ; IT EQ (sets ITSTATE /= 0 for next insn)
  (mem-write 16 (+ +org+ 2)  #x7003 :le) ; STRB r3, [r0, #0]
  (mem-write 16 (+ +org+ 4)  #x3001 :le) ; ADDS r0, #1
  (mem-write 16 (+ +org+ 6)  #x3A01 :le) ; SUBS r2, #1
  (mem-write 16 (+ +org+ 8)  #xD1FB :le) ; BNE  +2 (loop back to STRB)
  (mem-write 16 (+ +org+ 10) #xDF00 :le) ; SVC  #0
  (let ((before *rec-idiom-blocks*))
    (declare (type u64 before))
    (seed-mem +dst-ref+ 64 41)
    (seed-mem +dst-jit+ 64 41)
    (init-cpu *ref* 1 +org+ +dst-ref+ 0 32 #x6B)
    (init-cpu *jit* 1 +org+ +dst-jit+ 0 32 #x6B)
    ;; Step 1 insn (IT EQ) so the loop block starts with ITSTATE /= 0, then run 4 insns
    ;; (that block MUST NOT emit an idiom while ITSTATE /= 0; subsequent ITSTATE == 0 iterations may)
    (let* ((rn1 (step-ref 1))
           (jn1 (rec-run *jit* +no-stop+ 1))
           (rn2 (step-ref 4))
           (jn2 (rec-run *jit* +no-stop+ 4)))
      (check-flag "t16-it-no-idiom" (= *rec-idiom-blocks* before))
      (let ((rn3 (step-ref 1000))
            (jn3 (rec-run *jit* +no-stop+ 1000)))
        (check-parity "t16-it-reject" (+ rn1 rn2 rn3) (+ jn1 jn2 jn3) +dst-ref+ +dst-jit+ 0 0 64)))))

(define-entry main "main" ()
  (test-a32-memcpy)
  (test-a32-memset)
  (test-t16-memcpy-memset)
  (test-a32-r15-special-reject)
  (test-a32-pred-body-reject)
  (test-a32-preinc-memcpy)
  (test-t16-flag-clobber-reject)
  (test-t16-it-block-reject)
  (if (= *ok* 1)
      (progn (host-write-string "PASS rec_a32_idiom") (host-newline) 0)
      1))
