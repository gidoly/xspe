;;;; a64weakcall.lisp - verify host-neutral :weak-call in DEFINE-REC-GUEST / REC-RUN (Phase 1B):
;;;;   1. 20-iteration compiled loop with SVC #x1E completes in a single rec-run call via :weak-call -> 1
;;;;   2. Non-weak SVC #x21 (:weak-call -> 0) exits rec-run with +exc-syscall+ and pc on the SVC
;;;;   3. Strengthened SVC #x22 (:weak-call -> 2) exits rec-run immediately with pc += 4, exc = 0, +1 count
;;;;   4. Budget boundary (max hit at SVC #x1E) does NOT invoke :weak-call and exits cleanly
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +wc-org+ #x8000000 "code base")
  (defconstant +wc-rounds+ 20 "loop iterations"))
(defconstant +wc-none+ #xFFFFFFFFFFFFFFFF "no stop address")

(defmacro define-wc-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((words
            (list
              ;; 0..2: x1 = 0, x2 = 0, x3 = +wc-rounds+
              (w 'isa.a64::movz-64 :rd 1 :imm16 0 :hw 0)                              ; 0
              (w 'isa.a64::movz-64 :rd 2 :imm16 0 :hw 0)                              ; 1
              (w 'isa.a64::movz-64 :rd 3 :imm16 +wc-rounds+ :hw 0)                    ; 2
              ;; 3..7: loop: x1 += 1; svc #x1E (sets x0=7); x2 += x0; x3 -= 1; cbnz x3, loop
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0)              ; 3
              (w 'isa.a64::svc :imm16 #x1E)                                           ; 4
              (w 'isa.a64::add-addsub-shift-64 :rd 2 :rn 2 :rm 0 :shift 0 :imm6 0)    ; 5
              (w 'isa.a64::sub-addsub-imm-64 :rd 3 :rn 3 :imm12 1 :sh 0)              ; 6
              (w 'isa.a64::cbnz-64 :rt 3 :imm19 (rel 7 3 19))                         ; 7
              ;; 8: non-weak SVC #x21 (:weak-call -> 0, must exit with +exc-syscall+)
              (w 'isa.a64::svc :imm16 #x21)                                           ; 8
              ;; 9: strengthened SVC #x22 (:weak-call -> 2, must exit immediately with x0=#x55, pc+=4)
              (w 'isa.a64::svc :imm16 #x22)                                           ; 9
              ;; 10: sentinel instruction after SVC #x22 (must NOT run until next rec-run)
              (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 99 :sh 0)             ; 10
              ;; 11: brk #0
              (w 'isa.a64::brk :imm16 0))))                                           ; 11
      `(progn
         (defconstant +wc-nwords+ ,(length words))
         (declaim (type (simple-array u32 (,(length words))) *wc-words*))
         (defparameter *wc-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))

(define-wc-words)

(defun wc-show (label v)
  (declare (type u64 v))
  (host-write-string label)
  (host-write-string " ")
  (host-write-hex v 8)
  (host-newline))

(declaim (type a64 *wc-cpu*))
(defparameter *wc-cpu* (make-a64))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (rec-reset)
  (dotimes (i +wc-nwords+)
    (host-wmem-write32 (+ +wc-org+ (* i 4)) (aref *wc-words* i)))
  (let ((cpu *wc-cpu*))
    (declare (type a64 cpu))
    ;; Test 1 + 2: single rec-run-weak runs all 20 weak SVCs and stops at non-weak SVC #x21 (word 8)
    (setf (a64-pc cpu) +wc-org+ (a64-npc cpu) +wc-org+ (a64-exc cpu) 0)
    (let ((n1 (rec-run-weak cpu +wc-none+ 10000)))
      (declare (type u32 n1))
      (wc-show "t1_x1" (aref (a64-x cpu) 1))
      (wc-show "t1_x2" (aref (a64-x cpu) 2))
      (wc-show "t1_exc" (a64-exc cpu))
      (wc-show "t1_pc_off" (- (a64-pc cpu) +wc-org+))
      (wc-show "t1_weak_hits" os.horizon.kernel::*wc-weak-hits*)
      (wc-show "t1_not_weak" os.horizon.kernel::*wc-not-weak-hits*)
      (wc-show "t1_ran_ok" (if (> n1 100) 1 0)))
    ;; Test 3: advance past SVC #x21 to SVC #x22 (word 9); :weak-call returns 2 -> must exit before word 10!
    (setf (a64-pc cpu) (+ +wc-org+ 36) (a64-npc cpu) (+ +wc-org+ 36) (a64-exc cpu) 0)
    (let ((n2 (rec-run-weak cpu +wc-none+ 100)))
      (declare (type u32 n2))
      (wc-show "t3_n" n2)
      (wc-show "t3_x0" (aref (a64-x cpu) 0))
      (wc-show "t3_x4_untouched" (aref (a64-x cpu) 4))
      (wc-show "t3_exc" (a64-exc cpu))
      (wc-show "t3_pc_off" (- (a64-pc cpu) +wc-org+))
      (wc-show "t3_strong_hits" os.horizon.kernel::*wc-strong-hits*))
    ;; Test 4: budget boundary — start at word 3 (add + svc #x1E = 2 insns) with max = 2
    ;; n reaches 2 on the SVC, so (< n max) is false -> :weak-call must NOT fire!
    (let ((hits-before os.horizon.kernel::*wc-weak-hits*))
      (declare (type u64 hits-before))
      (setf (a64-pc cpu) (+ +wc-org+ 12) (a64-npc cpu) (+ +wc-org+ 12) (a64-exc cpu) 0)
      (let ((n3 (rec-run-weak cpu +wc-none+ 2)))
        (declare (type u32 n3))
        (wc-show "t4_n" n3)
        (wc-show "t4_exc" (a64-exc cpu))
        (wc-show "t4_pc_off" (- (a64-pc cpu) +wc-org+))
        (wc-show "t4_no_weak" (if (= os.horizon.kernel::*wc-weak-hits* hits-before) 1 0))))))

#-ctil (main)
