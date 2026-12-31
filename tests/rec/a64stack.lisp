;;;; a64stack.lisp - Generalized :stack subspace differential & coherence tests (A64 -> x86-64).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. ucas-proved branchless bounds check matches rec-stack-in-bounds-p across 1B..16B and edges
;;;;   2. In-bounds A64 LDR/STR/LDP/STP on SP + imm (offset, unscaled, pre, post, XZR) hit the
;;;;      generalized :stack fast path (*rec-stack-emitted* > 0, 0 interpreter fallbacks) and match
;;;;      a64-run bit-for-bit
;;;;   3. Out-of-bounds SP + imm (below stack_lo, above stack_hi, crossing stack_hi on 8B STR/LDR
;;;;      and 16B STP/LDP, and unregistered stack_size=0) fall back cleanly without corruption
;;;;   4. Multi-thread stack switch updates per-thread TLS + CPU stack bounds so Thread B running
;;;;      the exact same compiled block never uses Thread A's stack bounds

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +st-org+      #x8000000 "code base")
  (defconstant +st-stack-a+  #x9100000 "Thread A stack base (64 KiB)")
  (defconstant +st-stack-b+  #x9200000 "Thread B stack base (64 KiB)")
  (defconstant +st-stack-sz+ #x10000   "64 KiB per-thread stack size"))
(defconstant +st-none+ #xFFFFFFFFFFFFFFFF "no stop address")

(defmacro define-st-progs ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    (let (;; Prog 1: Single LDR/STR 8/16/32/64-bit on SP + imm (unsigned offset & unscaled)
          (p1 (list
                (w 'isa.a64::str-64-uimm :rt 1 :rn 31 :imm12 2)
                (w 'isa.a64::str-32-uimm :rt 2 :rn 31 :imm12 6)
                (w 'isa.a64::strh-uimm :rt 3 :rn 31 :imm12 14)
                (w 'isa.a64::strb-uimm :rt 4 :rn 31 :imm12 30)
                (w 'isa.a64::str-64-unscaled :rt 5 :rn 31 :imm9 (logand -16 #x1ff))
                (w 'isa.a64::ldr-64-uimm :rt 10 :rn 31 :imm12 2)
                (w 'isa.a64::ldr-32-uimm :rt 11 :rn 31 :imm12 6)
                (w 'isa.a64::ldrh-uimm :rt 12 :rn 31 :imm12 14)
                (w 'isa.a64::ldrb-uimm :rt 13 :rn 31 :imm12 30)
                (w 'isa.a64::ldr-64-unscaled :rt 14 :rn 31 :imm9 (logand -16 #x1ff))
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 2: Pair LDP/STP 64-bit & 32-bit (pre, offset, post) + XZR handling
          (p2 (list
                (w 'isa.a64::stp-64-pre :rt 1 :rt2 2 :rn 31 :imm7 (logand -4 #x7f))
                (w 'isa.a64::stp-32-off :rt 3 :rt2 4 :rn 31 :imm7 4)
                (w 'isa.a64::stp-64-off :rt 31 :rt2 5 :rn 31 :imm7 2)
                (w 'isa.a64::ldp-32-off :rt 10 :rt2 11 :rn 31 :imm7 4)
                (w 'isa.a64::ldp-64-off :rt 31 :rt2 12 :rn 31 :imm7 2)
                (w 'isa.a64::ldp-64-post :rt 13 :rt2 14 :rn 31 :imm7 4)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 3: Pre/post-indexed single LDR/STR on SP
          (p3 (list
                (w 'isa.a64::str-64-pre :rt 1 :rn 31 :imm9 (logand -16 #x1ff))
                (w 'isa.a64::str-32-pre :rt 2 :rn 31 :imm9 (logand -8 #x1ff))
                (w 'isa.a64::ldr-32-post :rt 10 :rn 31 :imm9 8)
                (w 'isa.a64::ldr-64-post :rt 11 :rn 31 :imm9 16)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 4: OOB below stack_lo (SP = stack_lo, access [SP, #-16])
          (p4 (list
                (w 'isa.a64::str-64-unscaled :rt 1 :rn 31 :imm9 (logand -16 #x1ff))
                (w 'isa.a64::ldr-64-unscaled :rt 10 :rn 31 :imm9 (logand -16 #x1ff))
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 5: OOB above stack_hi (SP = stack_hi, access [SP, #0])
          (p5 (list
                (w 'isa.a64::str-64-uimm :rt 1 :rn 31 :imm12 0)
                (w 'isa.a64::ldr-64-uimm :rt 10 :rn 31 :imm12 0)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 6: OOB straddling stack_hi on 8B STR/LDR (SP = stack_hi - 4)
          (p6 (list
                (w 'isa.a64::str-64-uimm :rt 1 :rn 31 :imm12 0)
                (w 'isa.a64::ldr-64-uimm :rt 10 :rn 31 :imm12 0)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 7: OOB straddling stack_hi on 16B STP/LDP (SP = stack_hi - 8)
          (p7 (list
                (w 'isa.a64::stp-64-off :rt 1 :rt2 2 :rn 31 :imm7 0)
                (w 'isa.a64::ldp-64-off :rt 10 :rt2 11 :rn 31 :imm7 0)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 8: Shared block for multi-thread stack switch test
          (p8 (list
                (w 'isa.a64::stp-64-pre :rt 1 :rt2 2 :rn 31 :imm7 (logand -2 #x7f))
                (w 'isa.a64::ldp-64-post :rt 10 :rt2 11 :rn 31 :imm7 2)
                (w 'isa.a64::brk :imm16 0))))
      `(progn
         ,@(loop for (sym lst) in (list (list '*st-p1* p1) (list '*st-p2* p2) (list '*st-p3* p3)
                                        (list '*st-p4* p4) (list '*st-p5* p5) (list '*st-p6* p6)
                                        (list '*st-p7* p7) (list '*st-p8* p8))
                 for padded = (append lst (make-list (- 16 (length lst)) :initial-element 0))
                 append `((declaim (type (simple-array u32 (16)) ,sym))
                          (defparameter ,sym
                            (make-array 16 :element-type 'u32 :initial-contents ',padded))))))))

(define-st-progs)

(declaim (type a64 *st-a* *st-b*))
(defparameter *st-a* (make-a64))
(defparameter *st-b* (make-a64))

(defun st-interp-total ()
  "sum of all interpreter fallback counts across A64 instructions"
  (let ((sum 0))
    (declare (type u64 sum))
    (dotimes (i (length *rec-interp-counts*))
      (setq sum (wrap 64 (+ sum (aref *rec-interp-counts* i)))))
    sum))

(defun st-interp-clear ()
  (dotimes (i (length *rec-interp-counts*))
    (setf (aref *rec-interp-counts* i) 0))
  nil)

(defun st-put-prog (words)
  (declare (type (simple-array u32 (16)) words))
  (dotimes (i 16)
    (wmem-write 32 (+ +st-org+ (the u64 (* i 4))) (aref words i) :le))
  nil)

(defun st-reset-cpu (cpu sp)
  (declare (type a64 cpu) (type u64 sp))
  (dotimes (i 32)
    (setf (aref (a64-x cpu) i) 0
          (aref (a64-v cpu) i) 0))
  (setf (aref (a64-x cpu) 1) #x1122334455667788
        (aref (a64-x cpu) 2) #x99AABBCCDDEEFF01
        (aref (a64-x cpu) 3) #xDEADBEEF12345678
        (aref (a64-x cpu) 4) #xCAFEBABE87654321
        (aref (a64-x cpu) 5) #x0123456789ABCDEF
        (aref (a64-x cpu) 31) sp
        (a64-pc cpu) +st-org+
        (a64-npc cpu) +st-org+
        (a64-nzcv cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun st-same-p (a b)
  (declare (type a64 a b))
  (let ((ok 1))
    (declare (type u8 ok))
    (dotimes (i 32)
      (when (/= (aref (a64-x a) i) (aref (a64-x b) i)) (setq ok 0)))
    (when (or (/= (a64-pc a) (a64-pc b))
              (/= (a64-nzcv a) (a64-nzcv b))
              (/= (a64-exc a) (a64-exc b)))
      (setq ok 0))
    (= ok 1)))

(defun st-clear-mem (base bytes)
  (declare (type u64 base bytes))
  (let ((i 0))
    (declare (type u64 i))
    (loop while (< i bytes) do
      (wmem-write 64 (+ base i) 0 :le)
      (setq i (+ i 8))))
  nil)

(defun st-check-bounds-one (va neg-lo neg-sz k)
  (declare (type u64 va neg-lo neg-sz) (type u32 k))
  (let ((ref (if (rec-stack-in-bounds-p va k) 1 0))
        (fast (if (rec-stack-bounds-word-check va neg-lo neg-sz k) 1 0)))
    (declare (type u8 ref fast))
    (= ref fast)))

(defun st-check-bounds-formula ()
  "exhaustive edge check of ucas-proved rec-stack-bounds-word-check vs rec-stack-in-bounds-p"
  (let ((ok 1)
        (lo +st-stack-a+)
        (sz +st-stack-sz+))
    (declare (type u8 ok) (type u64 lo sz))
    (rec-stack-register lo sz)
    (let ((neg-lo (wrap 64 (- lo)))
          (neg-sz (wrap 64 (- sz))))
      (declare (type u64 neg-lo neg-sz))
      (dotimes (ki 5)
        (let ((k (ash 1 ki)))
          (declare (type u32 k))
          (dotimes (vi 12)
            (let ((va (case vi
                        (0 0)
                        (1 1)
                        (2 (- lo 16))
                        (3 (- lo 1))
                        (4 lo)
                        (5 (+ lo 1))
                        (6 (- (+ lo sz) k))
                        (7 (+ (- (+ lo sz) k) 1))
                        (8 (+ lo sz))
                        (9 (+ lo sz 8))
                        (10 #xFFFFFFFFFFFFFFF8)
                        (t #xFFFFFFFFFFFFFFFF))))
              (declare (type u64 va))
              (unless (st-check-bounds-one va neg-lo neg-sz k)
                (setq ok 0)))))))
    ;; Disabled (0/0) must reject every VA for every k
    (rec-stack-invalidate)
    (dotimes (ki 5)
      (let ((k (ash 1 ki)))
        (declare (type u32 k))
        (dotimes (vi 5)
          (let ((va (case vi
                      (0 0) (1 1) (2 lo) (3 (+ lo #x100)) (t #xFFFFFFFFFFFFFFFF))))
            (declare (type u64 va))
            (when (or (rec-stack-in-bounds-p va k)
                      (rec-stack-bounds-word-check va 0 0 k))
              (setq ok 0))))))
    ;; Tiny stack (size 8 < k=16) must reject 16B accesses
    (rec-stack-register lo 8)
    (when (or (rec-stack-in-bounds-p lo 16)
              (rec-stack-bounds-word-check lo (wrap 64 (- lo)) (wrap 64 (- 8)) 16))
      (setq ok 0))
    (rec-stack-invalidate)
    (= ok 1)))

(defun st-run-case (prog sp lo sz expect-fast)
  "run PROG on interpreter and recompiler with stack [LO, LO+SZ), verify exact parity and fast/slow path"
  (declare (type (simple-array u32 (16)) prog) (type u64 sp lo sz) (type u8 expect-fast))
  (rec-reset)
  (st-put-prog prog)
  (st-clear-mem (- +st-stack-a+ #x100) (+ +st-stack-sz+ #x200))
  (st-reset-cpu *st-a* sp)
  (let ((n-ref (a64-run *st-a* +st-none+ 64))
        (mem-lo (wmem-read 64 (- +st-stack-a+ 16) :le))
        (mem-mid (wmem-read 64 (+ +st-stack-a+ #x2000) :le))
        (mem-hi (wmem-read 64 (+ +st-stack-a+ +st-stack-sz+) :le)))
    (declare (type u32 n-ref) (type u64 mem-lo mem-mid mem-hi))
    (st-clear-mem (- +st-stack-a+ #x100) (+ +st-stack-sz+ #x200))
    (st-reset-cpu *st-b* sp)
    (rec-stack-sync *st-b* lo sz)
    (st-interp-clear)
    (let ((emit0 *rec-stack-emitted*))
      (declare (type u64 emit0))
      (let* ((n-rec (rec-run *st-b* +st-none+ 64))
             (emitted (- *rec-stack-emitted* emit0))
             ;; Subtract 1 for the terminating BRK instruction (always interpreted)
             (raw-interp (st-interp-total))
             (mem-interp (if (> raw-interp 0) (- raw-interp 1) 0))
             (same (and (= n-ref n-rec)
                        (st-same-p *st-a* *st-b*)
                        (= mem-lo (wmem-read 64 (- +st-stack-a+ 16) :le))
                        (= mem-mid (wmem-read 64 (+ +st-stack-a+ #x2000) :le))
                        (= mem-hi (wmem-read 64 (+ +st-stack-a+ +st-stack-sz+) :le))))
             (native-p (/= (host-code-base) 0))
             (path-ok (if (= expect-fast 1)
                          (and (> emitted 0) (or (not native-p) (= mem-interp 0)))
                          (and (> emitted 0) (or (not native-p) (> mem-interp 0))))))
        (declare (type u32 n-rec) (type u64 emitted raw-interp mem-interp))
        (and same path-ok)))))

(defun st-check-multi-thread ()
  "verify Thread A and Thread B sharing the exact same compiled block use their own stack bounds"
  (rec-reset)
  (st-put-prog *st-p8*)
  (st-clear-mem +st-stack-a+ +st-stack-sz+)
  (st-clear-mem +st-stack-b+ +st-stack-sz+)
  (let ((sp-a (+ +st-stack-a+ #x2000))
        (sp-b (+ +st-stack-b+ #x2000))
        (ok 1))
    (declare (type u64 sp-a sp-b) (type u8 ok))
    ;; Thread A runs shared block with Thread A's stack bounds -> fast path (0 mem fallbacks)
    (st-reset-cpu *st-a* sp-a)
    (setf (aref (a64-x *st-a*) 1) #xAAAAAAAAAAAAAAAA
          (aref (a64-x *st-a*) 2) #x1111111111111111)
    (rec-stack-sync *st-a* +st-stack-a+ +st-stack-sz+)
    (st-interp-clear)
    (rec-run *st-a* +st-none+ 64)
    (let ((ia (if (> (st-interp-total) 0) (- (st-interp-total) 1) 0)))
      (declare (type u64 ia))
      (unless (and (= ia 0)
                   (= (aref (a64-x *st-a*) 10) #xAAAAAAAAAAAAAAAA)
                   (= (aref (a64-x *st-a*) 11) #x1111111111111111)
                   (= (aref (a64-x *st-a*) 31) sp-a))
        (setq ok 0)))
    ;; Thread B runs the SAME compiled block (NO rec-reset!) with Thread B's stack bounds -> fast path
    (st-reset-cpu *st-b* sp-b)
    (setf (aref (a64-x *st-b*) 1) #xBBBBBBBBBBBBBBBB
          (aref (a64-x *st-b*) 2) #x2222222222222222)
    (rec-stack-sync *st-b* +st-stack-b+ +st-stack-sz+)
    (st-interp-clear)
    (rec-run *st-b* +st-none+ 64)
    (let ((ib (if (> (st-interp-total) 0) (- (st-interp-total) 1) 0)))
      (declare (type u64 ib))
      (unless (and (= ib 0)
                   (= (aref (a64-x *st-b*) 10) #xBBBBBBBBBBBBBBBB)
                   (= (aref (a64-x *st-b*) 11) #x2222222222222222)
                   (= (aref (a64-x *st-b*) 31) sp-b)
                   ;; Thread A's stack memory was NOT clobbered
                   (= (wmem-read 64 (- sp-a 16) :le) #xAAAAAAAAAAAAAAAA))
        (setq ok 0)))
    ;; Thread B with SP pointing into Thread A's stack MUST fail Thread B's bounds check (slow path)
    (st-reset-cpu *st-b* sp-a)
    (setf (aref (a64-x *st-b*) 1) #xCCCCCCCCCCCCCCCC
          (aref (a64-x *st-b*) 2) #x3333333333333333)
    (rec-stack-sync *st-b* +st-stack-b+ +st-stack-sz+)
    (st-interp-clear)
    (rec-run *st-b* +st-none+ 64)
    (let ((ic (if (> (st-interp-total) 0) (- (st-interp-total) 1) 0))
          (native-p (/= (host-code-base) 0)))
      (declare (type u64 ic))
      (unless (and (or (not native-p) (> ic 0))
                   (= (aref (a64-x *st-b*) 10) #xCCCCCCCCCCCCCCCC)
                   (= (aref (a64-x *st-b*) 11) #x3333333333333333))
        (setq ok 0)))
    (= ok 1)))

(defun st-say (name ok)
  (host-write-string name)
  (host-write-string ": ")
  (host-write-string (if ok "ok" "FAIL"))
  (host-newline)
  nil)

(define-entry rec-a64stack-main "main" ()
  (host-wmem-reserve 39)
  (setq *rec-stack-enabled* 1)
  (st-say "bounds-formula" (st-check-bounds-formula))
  (st-say "in-bounds-single" (st-run-case *st-p1* (+ +st-stack-a+ #x2000) +st-stack-a+ +st-stack-sz+ 1))
  (st-say "in-bounds-pair" (st-run-case *st-p2* (+ +st-stack-a+ #x2000) +st-stack-a+ +st-stack-sz+ 1))
  (st-say "in-bounds-wb" (st-run-case *st-p3* (+ +st-stack-a+ #x2000) +st-stack-a+ +st-stack-sz+ 1))
  (st-say "oob-below" (st-run-case *st-p4* +st-stack-a+ +st-stack-a+ +st-stack-sz+ 0))
  (st-say "oob-above" (st-run-case *st-p5* (+ +st-stack-a+ +st-stack-sz+) +st-stack-a+ +st-stack-sz+ 0))
  (st-say "oob-straddle-8b" (st-run-case *st-p6* (- (+ +st-stack-a+ +st-stack-sz+) 4) +st-stack-a+ +st-stack-sz+ 0))
  (st-say "oob-straddle-16b" (st-run-case *st-p7* (- (+ +st-stack-a+ +st-stack-sz+) 8) +st-stack-a+ +st-stack-sz+ 0))
  (st-say "oob-disabled" (st-run-case *st-p1* (+ +st-stack-a+ #x2000) 0 0 0))
  (st-say "multi-thread-switch" (st-check-multi-thread))
  0)
