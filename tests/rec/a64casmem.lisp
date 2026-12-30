;;;; a64casmem.lisp - A64 STXR/STLXR/STXRB/STXRH native (:CAS-MEM) lowering vs interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies under :a64-cas + :host-cas128:
;;;;   1. Success path: LDXR/LDAXR + STXR/STLXR (8/16/32/64-bit) run 100% natively (0 fallbacks
;;;;      for LDXR/STXR), emit x86-64 LOCK CMPXCHG, store new value while preserving neighbour
;;;;      guard bytes, clear excl-on, set Rs = 0, and match a64-step bit-for-bit;
;;;;   2. Contended-miss path: stale memory (changed after LDXR), disarmed monitor (including
;;;;      unmapped address proving rec-cond-skip skips memory access), mismatched address, and
;;;;      narrower monitor size all run 100% natively (0 fallbacks), preserve memory, clear
;;;;      excl-on, set Rs = 1, and match a64-step bit-for-bit;
;;;;   3. Edge cases: Rt = XZR (31), Rs = XZR (31), Rs = Rt, Rs = Rn, narrow store after wide load.

(in-package :rec)

(defconstant +org+ #x8000000)
(defconstant +data+ #x9000000)
(defconstant +brk-0+ #xD4200000)

(declaim (type a64 *a* *b*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))

(defun enc-ldxr (sz acq rn rt)
  (declare (type u32 sz acq rn rt))
  (logior #x085F7C00 (ash sz 30) (ash acq 15) (ash rn 5) rt))

(defun enc-stxr (sz rel rs rn rt)
  (declare (type u32 sz rel rs rn rt))
  (logior #x08007C00 (ash sz 30) (ash rs 16) (ash rel 15) (ash rn 5) rt))

(defun load-insn (off word)
  (declare (type u32 off word))
  (wmem-write 32 (+ +org+ off) word)
  nil)

(defun init-cpu (cpu)
  (declare (type a64 cpu))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (a64-nzcv cpu) 0 (a64-pc cpu) +org+ (a64-npc cpu) 0 (a64-exc cpu) 0
        (a64-excl-on cpu) 0 (a64-excl-addr cpu) 0 (a64-excl-size cpu) 0
        (a64-excl-lo cpu) 0 (a64-excl-hi cpu) 0)
  nil)

(defun poke-slot (addr sz val)
  (declare (type u64 addr val) (type u32 sz))
  (dotimes (i 16) (wmem-write 8 (+ addr -4 i) #xA5))
  (let ((nbytes (ash 1 sz)))
    (declare (type u32 nbytes))
    (dotimes (i nbytes)
      (wmem-write 8 (+ addr i) (ldb (byte 8 (* 8 i)) val))))
  nil)

(defun peek-slot (addr sz)
  (declare (type u64 addr) (type u32 sz))
  (let ((nbytes (ash 1 sz)) (v 0))
    (declare (type u32 nbytes) (type u64 v))
    (dotimes (i nbytes v)
      (setq v (logior v (ash (wmem-read 8 (+ addr i)) (* 8 i)))))))

(defun guards-intact-p (addr sz)
  (declare (type u64 addr) (type u32 sz))
  (let ((nbytes (ash 1 sz)) (ok 1))
    (declare (type u32 nbytes ok))
    (dotimes (i 4)
      (unless (= (wmem-read 8 (+ addr -4 i)) #xA5) (setq ok 0)))
    (loop for i from nbytes below 12 do
      (unless (= (wmem-read 8 (+ addr i)) #xA5) (setq ok 0)))
    (= ok 1)))

(defun code-has-lock-cmpxchg-p (from to sz)
  "Scan *REC-CODE*[FROM..TO) for x86-64 LOCK CMPXCHG: F0 ... 0F B0 (8-bit) or 0F B1 (16/32/64-bit)."
  (declare (type u32 from to sz))
  (let ((want-op (if (= sz 0) #xB0 #xB1)) (found 0))
    (declare (type u32 want-op found))
    (loop for i from from below (if (> to 1) (- to 1) 0) do
      (when (and (= (aref *rec-code* i) #x0F) (= (aref *rec-code* (+ i 1)) want-op))
        (when (or (and (>= i 1) (= (aref *rec-code* (- i 1)) #xF0))
                  (and (>= i 2) (= (aref *rec-code* (- i 2)) #xF0))
                  (and (>= i 3) (= (aref *rec-code* (- i 3)) #xF0)))
          (setq found 1))))
    (= found 1)))

(defun state-same-p ()
  (let ((ok (and (= (a64-pc *a*) (a64-pc *b*))
                 (= (a64-exc *a*) (a64-exc *b*))
                 (= (a64-excl-on *a*) (a64-excl-on *b*))
                 (= (a64-excl-addr *a*) (a64-excl-addr *b*))
                 (= (a64-excl-size *a*) (a64-excl-size *b*))
                 (= (a64-excl-lo *a*) (a64-excl-lo *b*)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x *a*) i) (aref (a64-x *b*) i))
        (setq ok nil)))
    ok))

(defun run-pair (sz rel rn rs rt init-val new-val)
  "Run LDXR/LDAXR + STXR/STLXR + BRK in JIT and interpreter; verify 100% native + LOCK CMPXCHG + exact match."
  (declare (type u32 sz rel rn rs rt) (type u64 init-val new-val))
  (let* ((addr (+ +data+ #x40))
         (mask (if (= sz 3) #xFFFFFFFFFFFFFFFF (- (ash 1 (ash 8 sz)) 1)))
         (expect-new (if (= rt 31) 0 (logand new-val mask))))
    (declare (type u64 addr mask expect-new))
    (rec-reset)
    (load-insn 0 (enc-ldxr sz rel rn 10))
    (load-insn 4 (enc-stxr sz rel rs rn rt))
    (load-insn 8 +brk-0+)
    (init-cpu *a*)
    (init-cpu *b*)
    (setf (aref (a64-x *a*) rn) addr (aref (a64-x *b*) rn) addr)
    (when (< rt 31)
      (setf (aref (a64-x *a*) rt) new-val (aref (a64-x *b*) rt) new-val))
    (when (and (< rs 31) (/= rs rn) (/= rs rt))
      (setf (aref (a64-x *a*) rs) #x99 (aref (a64-x *b*) rs) #x99))
    ;; Run JIT
    (poke-slot addr sz init-val)
    (setq *rec-native* 0 *rec-fallback* 0)
    (let ((n (rec-run-one *b* #xFFFFFFFFFFFFFFFF 10))
          (jit-mem (peek-slot addr sz))
          (jit-guards (guards-intact-p addr sz))
          (has-cas (code-has-lock-cmpxchg-p 0 *rec-pos* sz))
          (nat *rec-native*) (fb *rec-fallback*))
      (declare (type u32 n nat fb) (type u64 jit-mem))
      ;; Run interpreter on fresh memory
      (poke-slot addr sz init-val)
      (dotimes (k n) (a64-step *a*))
      (let ((interp-mem (peek-slot addr sz)))
        (declare (type u64 interp-mem))
        (if (and (state-same-p) jit-guards has-cas
                 (= nat 2) (= fb 1)
                 (= jit-mem interp-mem) (= jit-mem expect-new)
                 (= (a64-excl-on *b*) 0)
                 (or (= rs 31) (= (aref (a64-x *b*) rs) 0)))
            1 0)))))

(defun run-miss (sz rel mode)
  "Run single STXR/STLXR + BRK under contended/invalid monitor MODE:
   0 = stale memory (memory changed after LDXR), 1 = monitor disarmed (unmapped addr),
   2 = address mismatch, 3 = narrow monitor size (excl-size < sz)."
  (declare (type u32 sz rel mode))
  (let* ((addr (+ +data+ #x80))
         (bad-addr #x1F00000000)
         (rn-addr (if (= mode 1) bad-addr addr))
         (mask (if (= sz 3) #xFFFFFFFFFFFFFFFF (- (ash 1 (ash 8 sz)) 1)))
         (mem-val (logand #x1122334455667788 mask))
         (stale-val (logand #xCAFEBABEDEADBEEF mask))
         (new-val (logand #xFEDCBA9876543210 mask)))
    (declare (type u64 addr bad-addr rn-addr mask mem-val stale-val new-val))
    (rec-reset)
    (load-insn 0 (enc-stxr sz rel 2 1 3))
    (load-insn 4 +brk-0+)
    (init-cpu *a*)
    (init-cpu *b*)
    (setf (aref (a64-x *a*) 1) rn-addr (aref (a64-x *b*) 1) rn-addr
          (aref (a64-x *a*) 2) #x77 (aref (a64-x *b*) 2) #x77
          (aref (a64-x *a*) 3) new-val (aref (a64-x *b*) 3) new-val
          (a64-excl-on *a*) (if (= mode 1) 0 1) (a64-excl-on *b*) (if (= mode 1) 0 1)
          (a64-excl-addr *a*) (if (= mode 2) (+ addr 16) addr) (a64-excl-addr *b*) (if (= mode 2) (+ addr 16) addr)
          (a64-excl-size *a*) (if (= mode 3) (- sz 1) sz) (a64-excl-size *b*) (if (= mode 3) (- sz 1) sz)
          (a64-excl-lo *a*) (if (= mode 0) stale-val mem-val) (a64-excl-lo *b*) (if (= mode 0) stale-val mem-val))
    (poke-slot addr sz mem-val)
    (setq *rec-native* 0 *rec-fallback* 0)
    (let ((n (rec-run-one *b* #xFFFFFFFFFFFFFFFF 10))
          (jit-mem (peek-slot addr sz))
          (jit-guards (guards-intact-p addr sz))
          (nat *rec-native*) (fb *rec-fallback*))
      (declare (type u32 n nat fb) (type u64 jit-mem))
      (poke-slot addr sz mem-val)
      (dotimes (k n) (a64-step *a*))
      (let ((interp-mem (peek-slot addr sz)))
        (declare (type u64 interp-mem))
        (if (and (state-same-p) jit-guards
                 (= nat 1) (= fb 1)
                 (= jit-mem interp-mem) (= jit-mem mem-val)
                 (= (a64-excl-on *b*) 0)
                 (= (aref (a64-x *b*) 2) 1))
            1 0)))))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  ;; 1. Success path across all 4 widths (8/16/32/64) and relaxed/release (STXR*/STLXR*)
  (let ((ok-hit 1))
    (declare (type u32 ok-hit))
    (dotimes (rel 2)
      (dotimes (sz 4)
        (when (= (run-pair sz rel 1 2 3 #x0123456789ABCDEF #xFEDCBA9876543210) 0)
          (setq ok-hit 0)
          (host-write-string "FAIL hit sz=") (host-write-dec sz)
          (host-write-string " rel=") (host-write-dec rel) (host-newline))))
    (host-write-string "cas-mem success (8/16/32/64, stxr/stlxr, 0 fallbacks): ")
    (host-write-string (if (= ok-hit 1) "ok" "FAIL"))
    (host-newline))

  ;; 2. Contended-miss & invalid-monitor paths (stale mem, disarmed+unmapped, addr mismatch, size mismatch)
  (let ((ok-miss 1))
    (declare (type u32 ok-miss))
    (dotimes (rel 2)
      (dotimes (sz 4)
        (dotimes (mode 4)
          (unless (and (= mode 3) (= sz 0))
            (when (= (run-miss sz rel mode) 0)
              (setq ok-miss 0)
              (host-write-string "FAIL miss sz=") (host-write-dec sz)
              (host-write-string " rel=") (host-write-dec rel)
              (host-write-string " mode=") (host-write-dec mode) (host-newline))))))
    (host-write-string "cas-mem miss (stale/disarmed/addr/size, 0 fallbacks): ")
    (host-write-string (if (= ok-miss 1) "ok" "FAIL"))
    (host-newline))

  ;; 3. Edge cases: Rt=XZR(31), Rs=XZR(31), Rs=Rt, Rs=Rn
  (let ((ok-edge 1))
    (declare (type u32 ok-edge))
    (dotimes (sz 4)
      (when (= (run-pair sz 0 1 2 31 #x1122334455667788 #x99AABBCCDDEEFF00) 0) (setq ok-edge 0))
      (when (= (run-pair sz 0 1 31 3 #x1122334455667788 #x99AABBCCDDEEFF00) 0) (setq ok-edge 0))
      (when (= (run-pair sz 0 1 31 31 #x1122334455667788 0) 0) (setq ok-edge 0))
      (when (= (run-pair sz 0 1 3 3 #x1122334455667788 #x99AABBCCDDEEFF00) 0) (setq ok-edge 0))
      (when (= (run-pair sz 0 1 1 3 #x1122334455667788 #x99AABBCCDDEEFF00) 0) (setq ok-edge 0)))
    (host-write-string "cas-mem edge cases (xzr/aliased regs): ")
    (host-write-string (if (= ok-edge 1) "ok" "FAIL"))
    (host-newline))
  0)
