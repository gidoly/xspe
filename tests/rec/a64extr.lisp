;;;; a64extr.lisp - A64 EXTR-32 / EXTR-64 native x86-64 lowering and differential test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. A64 EXTR-32 (imms = 0, 1, 7, 16, 31) and EXTR-64 (imms = 0, 1, 7, 16, 31, 32, 63)
;;;;      compile natively with zero interpreter fallbacks on EXTR;
;;;;   2. Bit-exact match against a64-step across rn = rm (ROR alias), rn /= rm,
;;;;      aliased destinations (rd = rn, rd = rm, rd = rn = rm), and zero-register
;;;;      operands (rn = 31, rm = 31, rn = rm = 31, rd = 31).

(in-package :rec)

(defconstant +org+ #x8000000)
(defconstant +brk-0+ #xD4200000)

(declaim (type a64 *a* *b*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))

(defun enc-extr (sf rd rn rm imms)
  "Encode A64 EXTR-32 (sf=0, N=0) or EXTR-64 (sf=1, N=1)."
  (declare (type u32 sf rd rn rm imms))
  (logior #x13800000
          (ash sf 31)
          (ash sf 22)
          (ash rm 16)
          (ash imms 10)
          (ash rn 5)
          rd))

(defun load-insn (off word)
  (declare (type u32 off word))
  (wmem-write 32 (+ +org+ off) word)
  nil)

(defun init-cpu (cpu)
  (declare (type a64 cpu))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (a64-nzcv cpu) 0
        (a64-pc cpu) +org+
        (a64-npc cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun regs-same-p ()
  (let ((ok (and (= (a64-pc *a*) (a64-pc *b*))
                 (= (a64-exc *a*) (a64-exc *b*)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x *a*) i) (aref (a64-x *b*) i))
        (setq ok nil)))
    ok))

(defun run-one-extr (sf rd rn rm imms rn-val rm-val require-native)
  "Run single EXTR + BRK #0 in both interpreter and JIT; verify bit-exact match and native emit."
  (declare (type u32 sf rd rn rm imms require-native) (type u64 rn-val rm-val))
  (rec-reset)
  (setq *rec-native* 0 *rec-fallback* 0)
  (load-insn 0 (enc-extr sf rd rn rm imms))
  (load-insn 4 +brk-0+)
  (init-cpu *a*)
  (init-cpu *b*)
  ;; Seed rd (including X[31]/SP when rd=31) with non-zero junk so 32-bit zero-extension
  ;; and XZR/WZR non-write to SP are both verified.
  (setf (aref (a64-x *a*) rd) #xDEADBEEFCAFEBABE
        (aref (a64-x *b*) rd) #xDEADBEEFCAFEBABE)
  (when (< rn 31)
    (setf (aref (a64-x *a*) rn) rn-val
          (aref (a64-x *b*) rn) rn-val))
  (when (< rm 31)
    (setf (aref (a64-x *a*) rm) rm-val
          (aref (a64-x *b*) rm) rm-val))
  (let ((n (rec-run-one *b* #xFFFFFFFFFFFFFFFF 10)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *a*))
    ;; When REQUIRE-NATIVE = 1, expect 1 native instruction (EXTR) and 1 fallback (BRK #0).
    (if (and (regs-same-p)
             (or (= require-native 0)
                 (and (= *rec-native* 1) (= *rec-fallback* 1))))
        1
        (progn
          (host-write-string "FAIL sf=") (host-write-dec sf)
          (host-write-string " rd=") (host-write-dec rd)
          (host-write-string " rn=") (host-write-dec rn)
          (host-write-string " rm=") (host-write-dec rm)
          (host-write-string " imms=") (host-write-dec imms)
          (host-write-string " same=") (host-write-dec (if (regs-same-p) 1 0))
          (host-write-string " native=") (host-write-dec *rec-native*)
          (host-write-string " fb=") (host-write-dec *rec-fallback*)
          (host-newline)
          0))))

(defun check-extr-imms (sf imms)
  "Test EXTR (sf=0: 32-bit, sf=1: 64-bit) at IMMS across all operand patterns."
  (declare (type u32 sf imms))
  (let ((ok 1)
        (xzr-native (if (= sf 0) 1 0))
        (vhi #xFEDCBA9876543210)
        (vlo #x0123456789ABCDEF))
    (declare (type u32 ok xzr-native) (type u64 vhi vlo))
    ;; rn /= rm, distinct rd
    (when (= (run-one-extr sf 0 1 2 imms vhi vlo 1) 0) (setq ok 0))
    ;; rn /= rm, aliased rd = rn and rd = rm
    (when (= (run-one-extr sf 1 1 2 imms vhi vlo 1) 0) (setq ok 0))
    (when (= (run-one-extr sf 2 1 2 imms vhi vlo 1) 0) (setq ok 0))
    ;; rn = rm (ROR alias), distinct rd and rd = rn = rm
    (when (= (run-one-extr sf 0 1 1 imms vhi vhi 1) 0) (setq ok 0))
    (when (= (run-one-extr sf 3 3 3 imms vlo vlo 1) 0) (setq ok 0))
    ;; zero-register operands: rn = 31, rm = 31, rn = rm = 31, rd = 31
    (when (= (run-one-extr sf 0 31 2 imms 0 vlo xzr-native) 0) (setq ok 0))
    (when (= (run-one-extr sf 0 1 31 imms vhi 0 xzr-native) 0) (setq ok 0))
    (when (= (run-one-extr sf 0 31 31 imms 0 0 xzr-native) 0) (setq ok 0))
    (when (= (run-one-extr sf 31 1 2 imms vhi vlo xzr-native) 0) (setq ok 0))
    ok))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (let ((ok32 1)
        (ok64 1))
    (declare (type u32 ok32 ok64))
    ;; EXTR-32: imms = 0, 1, 7, 16, 31
    (when (= (check-extr-imms 0 0) 0) (setq ok32 0))
    (when (= (check-extr-imms 0 1) 0) (setq ok32 0))
    (when (= (check-extr-imms 0 7) 0) (setq ok32 0))
    (when (= (check-extr-imms 0 16) 0) (setq ok32 0))
    (when (= (check-extr-imms 0 31) 0) (setq ok32 0))
    (host-write-string "extr-32 native diff (imms 0/1/7/16/31): ")
    (host-write-string (if (= ok32 1) "ok" "FAIL"))
    (host-newline)
    ;; EXTR-64: imms = 0, 1, 7, 16, 31, 32, 63
    (when (= (check-extr-imms 1 0) 0) (setq ok64 0))
    (when (= (check-extr-imms 1 1) 0) (setq ok64 0))
    (when (= (check-extr-imms 1 7) 0) (setq ok64 0))
    (when (= (check-extr-imms 1 16) 0) (setq ok64 0))
    (when (= (check-extr-imms 1 31) 0) (setq ok64 0))
    (when (= (check-extr-imms 1 32) 0) (setq ok64 0))
    (when (= (check-extr-imms 1 63) 0) (setq ok64 0))
    (host-write-string "extr-64 native diff (imms 0/1/7/16/31/32/63): ")
    (host-write-string (if (= ok64 1) "ok" "FAIL"))
    (host-newline))
  0)
