;;;; weakdirect.lisp - verify direct lock-free weak SVC dispatch in Horizon os-step (Phase 1A):
;;;;   - 50 rounds of GetSystemTick (#x1E), GetThreadId (#x25), uncontended ArbitrateLock (#x1A),
;;;;     and uncontended ArbitrateUnlock (#x1B) complete inside os-step without taking sched_lock
;;;;   - blocking/strong SVCs (SleepThread(1000), ExitProcess) still exit os-step and take sched_lock
;;;;   - tight quantum (*sched-quantum* = 60) still accounts accurately and finishes cleanly
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +wd-code+        #x7100000000 "guest code base")
  (defconstant +wd-fp-code+     #x7100010000 "fastpaths guest code base")
  (defconstant +wd-waiter-code+ #x7100020000 "waiter thread guest code base")
  (defconstant +wd-stack+       #x7100100000 "guest stack base")
  (defconstant +wd-stack2+      #x7100180000 "waiter thread stack base")
  (defconstant +wd-vm1+         #x7100200000 "extra RW VM block 1")
  (defconstant +wd-vm2+         #x7100300000 "extra RW VM block 2")
  (defconstant +wd-vm3+         #x7100400000 "extra RW VM block 3")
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

(defmacro define-wd-fastpaths-prog ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((fp-words
            (list
              ;; 0..5: x19=heap, x20=handle, x22=err_sum, x25=vm1, x26=vm2, x27=vm3
              (w 'isa.a64::add-addsub-imm-64 :rd 19 :rn 0 :imm12 0 :sh 0)            ; 0
              (w 'isa.a64::add-addsub-imm-64 :rd 20 :rn 1 :imm12 0 :sh 0)            ; 1
              (w 'isa.a64::movz-64 :rd 22 :imm16 0 :hw 0)                            ; 2
              (w 'isa.a64::ldr-64-uimm :rt 25 :rn 19 :imm12 32)                      ; 3 [heap+0x100]
              (w 'isa.a64::ldr-64-uimm :rt 26 :rn 19 :imm12 33)                      ; 4 [heap+0x108]
              (w 'isa.a64::ldr-64-uimm :rt 27 :rn 19 :imm12 34)                      ; 5 [heap+0x110]
              ;; 6..41: 5 rounds of #x1A (owner without +handle-wait+) + #x1B across heap, vm1, vm2, vm3
              (w 'isa.a64::movz-64 :rd 21 :imm16 5 :hw 0)                            ; 6
              ;; heap (x19)
              (w 'isa.a64::str-32-uimm :rt 20 :rn 19 :imm12 0)                       ; 7
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 20 :imm12 0 :sh 0)            ; 8
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 19 :imm12 0 :sh 0)            ; 9
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 20 :imm12 0 :sh 0)            ; 10
              (w 'isa.a64::svc :imm16 #x1A)                                          ; 11
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 12
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 0 :sh 0)            ; 13
              (w 'isa.a64::svc :imm16 #x1B)                                          ; 14
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 15
              ;; vm1 (x25)
              (w 'isa.a64::str-32-uimm :rt 20 :rn 25 :imm12 0)                       ; 16
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 20 :imm12 0 :sh 0)            ; 17
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 25 :imm12 0 :sh 0)            ; 18
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 20 :imm12 0 :sh 0)            ; 19
              (w 'isa.a64::svc :imm16 #x1A)                                          ; 20
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 21
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 25 :imm12 0 :sh 0)            ; 22
              (w 'isa.a64::svc :imm16 #x1B)                                          ; 23
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 24
              ;; vm2 (x26)
              (w 'isa.a64::str-32-uimm :rt 20 :rn 26 :imm12 0)                       ; 25
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 20 :imm12 0 :sh 0)            ; 26
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 26 :imm12 0 :sh 0)            ; 27
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 20 :imm12 0 :sh 0)            ; 28
              (w 'isa.a64::svc :imm16 #x1A)                                          ; 29
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 30
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 26 :imm12 0 :sh 0)            ; 31
              (w 'isa.a64::svc :imm16 #x1B)                                          ; 32
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 33
              ;; vm3 (x27)
              (w 'isa.a64::str-32-uimm :rt 20 :rn 27 :imm12 0)                       ; 34
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 20 :imm12 0 :sh 0)            ; 35
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 27 :imm12 0 :sh 0)            ; 36
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 20 :imm12 0 :sh 0)            ; 37
              (w 'isa.a64::svc :imm16 #x1A)                                          ; 38
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 39
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 27 :imm12 0 :sh 0)            ; 40
              (w 'isa.a64::svc :imm16 #x1B)                                          ; 41
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 42
              (w 'isa.a64::sub-addsub-imm-64 :rd 21 :rn 21 :imm12 1 :sh 0)           ; 43
              (w 'isa.a64::cbnz-64 :rt 21 :imm19 (rel 44 7 19))                      ; 44
              ;; 45..51: #x0B(-1) and #x0B(-2) weak yield (4 iters = 8 weak sleeps)
              (w 'isa.a64::movz-64 :rd 21 :imm16 4 :hw 0)                            ; 45
              (w 'isa.a64::movn-64 :rd 0 :imm16 0 :hw 0)                             ; 46 x0 = -1
              (w 'isa.a64::svc :imm16 #x0B)                                          ; 47
              (w 'isa.a64::movn-64 :rd 0 :imm16 1 :hw 0)                             ; 48 x0 = -2
              (w 'isa.a64::svc :imm16 #x0B)                                          ; 49
              (w 'isa.a64::sub-addsub-imm-64 :rd 21 :rn 21 :imm12 1 :sh 0)           ; 50
              (w 'isa.a64::cbnz-64 :rt 21 :imm19 (rel 51 46 19))                     ; 51
              ;; 52..58: #x1D 0-waiter weak fast-path (10 calls on [heap+0x40] == 0)
              (w 'isa.a64::str-32-uimm :rt 31 :rn 19 :imm12 16)                      ; 52 [heap+0x40] = 0
              (w 'isa.a64::movz-64 :rd 21 :imm16 10 :hw 0)                           ; 53
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 #x40 :sh 0)         ; 54
              (w 'isa.a64::movz-64 :rd 1 :imm16 1 :hw 0)                             ; 55
              (w 'isa.a64::svc :imm16 #x1D)                                          ; 56
              (w 'isa.a64::sub-addsub-imm-64 :rd 21 :rn 21 :imm12 1 :sh 0)           ; 57
              (w 'isa.a64::cbnz-64 :rt 21 :imm19 (rel 58 54 19))                     ; 58
              ;; 59..84: #x06 QueryMemory cache hit (5 calls) + SetMemoryPermission (#x02) invalidation
              (w 'isa.a64::add-addsub-imm-64 :rd 28 :rn 19 :imm12 #x400 :sh 0)       ; 59 out = heap+0x400
              (w 'isa.a64::add-addsub-imm-64 :rd 29 :rn 19 :imm12 1 :sh 1)           ; 60 target = heap+0x1000
              (w 'isa.a64::movz-64 :rd 21 :imm16 5 :hw 0)                            ; 61
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 28 :imm12 0 :sh 0)            ; 62
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 29 :imm12 0 :sh 0)            ; 63
              (w 'isa.a64::svc :imm16 #x06)                                          ; 64
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 65
              (w 'isa.a64::sub-addsub-imm-64 :rd 21 :rn 21 :imm12 1 :sh 0)           ; 66
              (w 'isa.a64::cbnz-64 :rt 21 :imm19 (rel 67 62 19))                     ; 67
              (w 'isa.a64::ldr-32-uimm :rt 3 :rn 28 :imm12 6)                        ; 68 perm before
              (w 'isa.a64::str-32-uimm :rt 3 :rn 19 :imm12 71)                       ; 69 [heap+0x11C] = perm_before
              ;; SetMemoryPermission(heap+0x1000, 0x1000, perm-r=1)
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 29 :imm12 0 :sh 0)            ; 70
              (w 'isa.a64::movz-64 :rd 1 :imm16 #x1000 :hw 0)                        ; 71
              (w 'isa.a64::movz-64 :rd 2 :imm16 1 :hw 0)                             ; 72
              (w 'isa.a64::svc :imm16 #x02)                                          ; 73
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 74
              ;; QueryMemory after permission change (must NOT return stale perm-rw!)
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 28 :imm12 0 :sh 0)            ; 75
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 29 :imm12 0 :sh 0)            ; 76
              (w 'isa.a64::svc :imm16 #x06)                                          ; 77
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 78
              (w 'isa.a64::ldr-32-uimm :rt 3 :rn 28 :imm12 6)                        ; 79 perm after 1
              (w 'isa.a64::str-32-uimm :rt 3 :rn 19 :imm12 72)                       ; 80 [heap+0x120] = perm_after1
              ;; QueryMemory again (hits refreshed weak qm cache!)
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 28 :imm12 0 :sh 0)            ; 81
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 29 :imm12 0 :sh 0)            ; 82
              (w 'isa.a64::svc :imm16 #x06)                                          ; 83
              (w 'isa.a64::add-addsub-shift-64 :rd 22 :rn 22 :rm 0 :shift 0 :imm6 0) ; 84
              (w 'isa.a64::ldr-32-uimm :rt 3 :rn 28 :imm12 6)                        ; 85 perm after 2
              (w 'isa.a64::str-32-uimm :rt 3 :rn 19 :imm12 73)                       ; 86 [heap+0x124] = perm_after2
              ;; 87..99: #x1D real waiter wake (0 lost wakeups) + 2 post-wake weak #x1D
              (w 'isa.a64::ldr-32-uimm :rt 0 :rn 19 :imm12 513)                      ; 87 [heap+0x804] cv_key
              (w 'isa.a64::cbz-64 :rt 0 :imm19 (rel 88 87 19))                       ; 88 spin until waiter sets cv_key=1
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 #x804 :sh 0)        ; 89
              (w 'isa.a64::movz-64 :rd 1 :imm16 1 :hw 0)                             ; 90
              (w 'isa.a64::svc :imm16 #x1D)                                          ; 91 strong wake!
              (w 'isa.a64::ldr-32-uimm :rt 0 :rn 19 :imm12 514)                      ; 92 [heap+0x808] done
              (w 'isa.a64::cbz-64 :rt 0 :imm19 (rel 93 92 19))                       ; 93 spin until waiter sets done=1
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 #x804 :sh 0)        ; 94
              (w 'isa.a64::movz-64 :rd 1 :imm16 1 :hw 0)                             ; 95
              (w 'isa.a64::svc :imm16 #x1D)                                          ; 96 weak #x1D (0 waiters)
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 #x804 :sh 0)        ; 97
              (w 'isa.a64::movz-64 :rd 1 :imm16 1 :hw 0)                             ; 98
              (w 'isa.a64::svc :imm16 #x1D)                                          ; 99 weak #x1D (0 waiters)
              ;; 100..108: #x1E GetSystemTick monotonicity check (10 samples)
              (w 'isa.a64::movz-64 :rd 23 :imm16 0 :hw 0)                            ; 100 prev_tick = 0
              (w 'isa.a64::movz-64 :rd 21 :imm16 10 :hw 0)                           ; 101
              (w 'isa.a64::svc :imm16 #x1E)                                          ; 102
              (w 'isa.a64::subs-addsub-shift-64 :rd 31 :rn 0 :rm 23 :shift 0 :imm6 0) ; 103 cmp x0, x23
              (w 'isa.a64::b-cond :cond 2 :imm19 2)                                  ; 104 b.hs +2 (ok)
              (w 'isa.a64::add-addsub-imm-64 :rd 22 :rn 22 :imm12 1 :sh 0)           ; 105 err++
              (w 'isa.a64::add-addsub-imm-64 :rd 23 :rn 0 :imm12 0 :sh 0)            ; 106 prev_tick = x0
              (w 'isa.a64::sub-addsub-imm-64 :rd 21 :rn 21 :imm12 1 :sh 0)           ; 107
              (w 'isa.a64::cbnz-64 :rt 21 :imm19 (rel 108 102 19))                    ; 108
              (w 'isa.a64::svc :imm16 #x07)))                                        ; 109 svcExitProcess
          (waiter-words
            (list
              (w 'isa.a64::add-addsub-imm-64 :rd 19 :rn 0 :imm12 0 :sh 0)            ; 0 heap
              (w 'isa.a64::ldr-32-uimm :rt 20 :rn 19 :imm12 515)                     ; 1 [heap+0x80C] waiter handle
              (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 19 :imm12 #x800 :sh 0)        ; 2 mutex
              (w 'isa.a64::str-32-uimm :rt 20 :rn 0 :imm12 0)                        ; 3 [mutex] = handle
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 0 :imm12 4 :sh 0)             ; 4 cv_key
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 20 :imm12 0 :sh 0)            ; 5 tag
              (w 'isa.a64::movn-64 :rd 3 :imm16 0 :hw 0)                             ; 6 timeout = -1
              (w 'isa.a64::svc :imm16 #x1C)                                          ; 7 WaitProcessWideKeyAtomic
              (w 'isa.a64::movz-64 :rd 4 :imm16 1 :hw 0)                             ; 8
              (w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 19 :imm12 #x800 :sh 0)        ; 9
              (w 'isa.a64::str-32-uimm :rt 4 :rn 5 :imm12 2)                         ; 10 [heap+0x808] = 1
              (w 'isa.a64::svc :imm16 #x0A))))                                       ; 11 svcExitThread
      `(progn
         (defconstant +wd-fp-nwords+ ,(length fp-words))
         (declaim (type (simple-array u32 (,(length fp-words))) *wd-fp-words*))
         (defparameter *wd-fp-words*
           (make-array ,(length fp-words) :element-type '(unsigned-byte 32) :initial-contents ',fp-words))
         (defconstant +wd-waiter-nwords+ ,(length waiter-words))
         (declaim (type (simple-array u32 (,(length waiter-words))) *wd-waiter-words*))
         (defparameter *wd-waiter-words*
           (make-array ,(length waiter-words) :element-type '(unsigned-byte 32) :initial-contents ',waiter-words))))))

(define-wd-prog)
(define-wd-fastpaths-prog)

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

(defun run-wd-fastpaths ()
  (host-write-string "fastpaths")
  (host-newline)
  (kernel-reset)
  (vm-boot +wd-stack+)
  (vm-alloc-map +wd-fp-code+ #x1000)
  (vm-alloc-map +wd-waiter-code+ #x1000)
  (vm-alloc-map (- +wd-stack2+ #x10000) #x10000)
  (vm-alloc-map +wd-vm1+ #x1000)
  (vm-alloc-map +wd-vm2+ #x1000)
  (vm-alloc-map +wd-vm3+ #x1000)
  (dotimes (i +wd-fp-nwords+)
    (ww32 (+ +wd-fp-code+ (* i 4)) (aref *wd-fp-words* i)))
  (dotimes (i +wd-waiter-nwords+)
    (ww32 (+ +wd-waiter-code+ (* i 4)) (aref *wd-waiter-words* i)))
  (vm-heap-set #x200000)
  (let ((heap (aspace-heap-base)))
    (declare (type u64 heap))
    ;; Split the heap at +0x100000 so vm-heap-end must return heap+0x100000 (not 0)
    (vm-change (+ heap #x100000) #x1000 2 0 perm-r 0 0)
    (wd-show "split_heap_end_ok" (if (= (vm-heap-end) (+ heap #x100000)) 1 0))
    (ww64 (+ heap #x100) +wd-vm1+)
    (ww64 (+ heap #x108) +wd-vm2+)
    (ww64 (+ heap #x110) +wd-vm3+)
    (ww32 (+ heap #x800) 0)
    (ww32 (+ heap #x804) 0)
    (ww32 (+ heap #x808) 0)
    (kernel-boot +wd-fp-code+ heap +wd-stack+ 44 0)
    ;; Start waiter thread on core 1 to test #x1D real wake with 0 lost wakeups
    (let ((wslot (thread-new +wd-waiter-code+ heap +wd-stack2+ 44 1)))
      (declare (type (unsigned-byte 32) wslot))
      (ww32 (+ heap #x80C) (aref *k-handle* wslot))
      (thread-start wslot))
    (setq *sched-quantum* 10000)
    (kernel-run 10000000)
    (let* ((cpu (aref *k-cpu* 0))
           (err-sum (aref (a64-x cpu) 22)))
      (declare (type u64 err-sum))
      (wd-show "stop" *sched-stop*)
      (wd-show "err_sum" err-sum)
      (wd-show "weak_alock" (k-weak-svc-count 8))
      (wd-show "weak_aunlock" (k-weak-svc-count 9))
      (wd-show "weak_sleep" (k-weak-svc-count 7))
      (wd-show "weak_cv_sig" (k-weak-svc-count 10))
      (wd-show "weak_qm" (k-weak-svc-count 11))
      (wd-show "qm_perm_before" (wr32 (+ heap #x11C)))
      (wd-show "qm_perm_after1" (wr32 (+ heap #x120)))
      (wd-show "qm_perm_after2" (wr32 (+ heap #x124)))
      (wd-show "waiter_done" (wr32 (+ heap #x808))))))

(define-entry main "main" ()
  (host-wmem-reserve +aspace-bits+)
  (run-wd "full_quantum" 10000)
  (run-wd "tight_quantum" 60)
  (run-wd-fastpaths))

#-ctil (main)
