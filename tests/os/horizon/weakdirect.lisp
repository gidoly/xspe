;;;; weakdirect.lisp - verify direct lock-free weak SVC dispatch in Horizon os-step (Phase 1A):
;;;;   - 50 rounds of GetSystemTick (#x1E), GetThreadId (#x25), uncontended ArbitrateLock (#x1A),
;;;;     and uncontended ArbitrateUnlock (#x1B) complete inside os-step without taking sched_lock
;;;;   - blocking/strong SVCs (SleepThread(1000), ExitProcess) still exit os-step and take sched_lock
;;;;   - tight quantum (*sched-quantum* = 60) still accounts accurately and finishes cleanly
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +wd-code+  #x7100000000 "guest code base")
  (defconstant +wd-stack+ #x7100100000 "guest stack base")
  (defconstant +wd-iters+ 50 "loop iterations (4 weak SVCs per iteration = 200 weak SVCs)"))

(defmacro define-wd-prog ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((words
            (list
              ;; 0: x19 = x0 (heap-addr), x20 = x1 (main thread handle), x21 = +wd-iters+, x22 = 0 (err sum), x24 = 0 (tid sum)
              (w 'isa.a64::add-addsub-imm-64 :rd 19 :rn 0 :imm12 0 :sh 0)         ; 0
              (w 'isa.a64::add-addsub-imm-64 :rd 20 :rn 1 :imm12 0 :sh 0)         ; 1
              (w 'isa.a64::movz-64 :rd 21 :imm16 +wd-iters+ :hw 0)               ; 2
              (w 'isa.a64::movz-64 :rd 22 :imm16 0 :hw 0)                        ; 3
              (w 'isa.a64::movz-64 :rd 24 :imm16 0 :hw 0)                        ; 4
              ;; 5: loop: svcGetSystemTick (#x1E)
              (w 'isa.a64::svc :imm16 #x1E)                                      ; 5
              ;; 6..8: svcGetThreadId(#xFFFF8000) (#x25)
              (w 'isa.a64::movz-64 :rd 1 :imm16 #x8000 :hw 0)                     ; 6
              (w 'isa.a64::movk-64 :rd 1 :imm16 #xFFFF :hw 1)                    ; 7
              (w 'isa.a64::svc :imm16 #x25)                                      ; 8
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 9
              (w 'isa.a64::add-addsub-shift-64 :rd 24 :rn 24 :rm 1 :shift 0 :imm6 0) ; 10
              ;; 11..14: svcArbitrateLock uncontended (#x1A) on [x19] == 0
              (w 'isa.a64::str-32-uimm :rt 31 :rn 19 :imm12 0)                   ; 11
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 19 :imm12 0 :sh 0)        ; 12
              (w 'isa.a64::svc :imm16 #x1A)                                      ; 13
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 14
              ;; 15..18: svcArbitrateUnlock uncontended (#x1B) on [x19] == tag (x20)
              (w 'isa.a64::str-32-uimm :rt 20 :rn 19 :imm12 0)                   ; 15
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 0 :sh 0)        ; 16
              (w 'isa.a64::svc :imm16 #x1B)                                      ; 17
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 18
              ;; 19..20: loop decrement
              (w 'isa.a64::sub-addsub-imm-64 :rd 21 :rn 21 :imm12 1 :sh 0)       ; 19
              (w 'isa.a64::cbnz-64 :rt 21 :imm19 (rel 20 5 19))                  ; 20
              ;; 21..22: blocking/strong SVC: svcSleepThread(1000) (#x0B)
              (w 'isa.a64::movz-64 :rd 0 :imm16 1000 :hw 0)                      ; 21
              (w 'isa.a64::svc :imm16 #x0B)                                      ; 22
              ;; 23: svcExitProcess (#x07)
              (w 'isa.a64::svc :imm16 #x07))))                                   ; 23
      `(progn
         (defconstant +wd-nwords+ ,(length words))
         (declaim (type (simple-array u32 (,(length words))) *wd-words*))
         (defparameter *wd-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))

(define-wd-prog)

(defun wd-show (label v)
  (declare (type u64 v))
  (host-write-string label)
  (host-write-string " ")
  (host-write-hex v 8)
  (host-newline))

(defun run-wd (label quantum)
  (declare (type u64 quantum))
  (host-write-string label)
  (host-newline)
  (kernel-reset)
  (vm-boot +wd-stack+)
  (vm-alloc-map +wd-code+ #x1000)
  (dotimes (i +wd-nwords+)
    (ww32 (+ +wd-code+ (* i 4)) (aref *wd-words* i)))
  (vm-heap-set #x200000)
  (let ((heap (aspace-heap-base)))
    (declare (type u64 heap))
    (ww32 heap 0)
    (kernel-boot +wd-code+ heap +wd-stack+ 44 0)
    (sched-lock-prof-reset)
    (sched-lock-prof-set 1)
    (setq *sched-quantum* quantum)
    (kernel-run 10000000)
    (sched-lock-prof-set 0)
    (let* ((cpu (aref *k-cpu* 0))
           (err-sum (aref (a64-x cpu) 22))
           (tid-sum (aref (a64-x cpu) 24))
           (exp-tid-sum (* +wd-iters+ (aref *k-id* 0)))
           (lc (aref *sched-lock-calls* +sched-lc-thread+)))
      (declare (type u64 err-sum tid-sum exp-tid-sum lc))
      (wd-show "stop" *sched-stop*)
      (wd-show "err_sum" err-sum)
      (wd-show "tid_sum_ok" (if (= tid-sum exp-tid-sum) 1 0))
      (wd-show "mutex_final" (wr32 heap))
      (wd-show "weak_tick" (k-weak-svc-count 6))
      (wd-show "weak_tid" (k-weak-svc-count 1))
      (wd-show "weak_alock" (k-weak-svc-count 8))
      (wd-show "weak_aunlock" (k-weak-svc-count 9))
      (when (= quantum 10000)
        (wd-show "lock_calls_low" (if (< lc 20) 1 0))))))

(define-entry main "main" ()
  (host-wmem-reserve +aspace-bits+)
  (run-wd "full_quantum" 10000)
  (run-wd "tight_quantum" 60))

#-ctil (main)
