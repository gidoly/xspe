;;;; bringup_w2.lisp - Horizon Wave 2 bring-up regression checks:
;;;;   1. GetInfo(6/21/22) and ResourceLimit(Memory) total-memory floor & sysres clamp
;;;;   2. svcCreateThread 96-thread application limit (LimitReached) and OutOfHandles
;;;;   3. nn::os lock-enter priority inheritance and cv-wait-on key-before-handoff
;;;;   4. nn::condvar pthread_cond_timedwait contended timeout returning ETIMEDOUT
;;;;   5. nn::codec hardware Opus work buffer size 4 KiB page rounding
(in-package :sys.horizon.nn)

(defun check-eq (what got want)
  (format t "~A: ~:[FAIL (~S /= ~S)~;ok~]~%" what (equal got want) got want))

(defun call-svc (fn &rest args)
  (let ((cpu (aref *k-cpu* *thr-current*)))
    (dotimes (i 8) (setf (aref (a64-x cpu) i) 0))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) (wrap 64 a)))
    (funcall fn cpu)
    (ldb (byte 32 0) (aref (a64-x cpu) 0))))

(defun reg-x (i) (aref (a64-x (aref *k-cpu* *thr-current*)) i))

;;; ---- 1. GetInfo(6/21/22) & ResourceLimit total floor / sysres clamp ------------------------------

(kernel-reset)
(setq *thr-current* 0)
(sys.horizon.kernel::vm-boot +code-base+)
(let* ((saved-code sys.horizon.kernel::*vm-code*)
       (saved-sysres *npdm-sysres*)
       (base-total (sys.horizon.kernel::vm-total)))
  ;; Baseline: GetInfo(22) equals used minus sysres
  (setq *npdm-sysres* #x100000)
  (let* ((u0 (sys.horizon.kernel::vm-used))
         (r (call-svc #'sys.horizon.kernel::svc-get-info 0 22 #xFFFF8001 0)))
    (check-eq "GetInfo(22) equals baseline used minus sysres" (list r (= (reg-x 1) (- u0 #x100000))) '(0 t)))
  ;; Total floor: when used > vm-total, GetInfo(6/21) and ResourceLimit(0) report total = used
  (setq *npdm-sysres* #x200000
        sys.horizon.kernel::*vm-code* (+ base-total #x400000))
  (let* ((used (sys.horizon.kernel::vm-used))
         (r6 (call-svc #'sys.horizon.kernel::svc-get-info 0 6 #xFFFF8001 0))
         (v6 (reg-x 1))
         (r21 (call-svc #'sys.horizon.kernel::svc-get-info 0 21 #xFFFF8001 0))
         (v21 (reg-x 1))
         (r22 (call-svc #'sys.horizon.kernel::svc-get-info 0 22 #xFFFF8001 0))
         (v22 (reg-x 1))
         (r9 (call-svc #'sys.horizon.kernel::svc-get-info 0 9 0 0))
         (rh (ldb (byte 32 0) (reg-x 1)))
         (rl (call-svc #'sys.horizon.kernel::svc-get-resource-limit-limit-value 0 rh 0))
         (vl (reg-x 1)))
    (check-eq "GetInfo(6) never reports total < used" (list r6 (= v6 used)) '(0 t))
    (check-eq "GetInfo(21) uses floored total minus sysres" (list r21 (= v21 (- used #x200000))) '(0 t))
    (check-eq "GetInfo(22) equals used minus sysres" (list r22 (= v22 (- used #x200000))) '(0 t))
    (check-eq "ResourceLimit(Memory) matches floored total" (list r9 rl (= vl used)) '(0 0 t))
    (handle-close rh))
  (setq sys.horizon.kernel::*vm-code* saved-code
        *npdm-sysres* saved-sysres))

;;; ---- 2. svcCreateThread 96-thread LimitReached & OutOfHandles ------------------------------------

(kernel-reset)
(setq *thr-current* 0)
(sys.horizon.kernel::vm-boot +code-base+)
(let* ((main-slot (sys.horizon.kernel::thread-new #x08000000 0 #x07000000 44 0))
       (hs nil)
       (ok-count 0))
  (declare (ignore main-slot))
  (dotimes (i 95)
    (let ((r (call-svc #'sys.horizon.kernel::svc-create-thread 0 #x08000100 i #x07100000 44 0)))
      (when (= r rc-ok)
        (setq ok-count (+ ok-count 1))
        (push (ldb (byte 32 0) (reg-x 1)) hs))))
  (check-eq "95 extra threads succeed up to 96 live" ok-count 95)
  (let ((r97 (call-svc #'sys.horizon.kernel::svc-create-thread 0 #x08000100 97 #x07100000 44 0)))
    (check-eq "97th svcCreateThread returns LimitReached" r97 #x10801))
  ;; Mark one thread zombie -> live count drops to 95 -> next CreateThread succeeds
  (let ((s1 (thread-handle (car hs))))
    (setf (aref *thr-state* s1) thread-zombie)
    (let ((r-again (call-svc #'sys.horizon.kernel::svc-create-thread 0 #x08000100 98 #x07100000 44 0)))
      (check-eq "svcCreateThread succeeds after a thread exits" r-again rc-ok)
      (when (= r-again rc-ok) (push (ldb (byte 32 0) (reg-x 1)) hs))))
  (dolist (h hs) (handle-close h)))

;; OutOfHandles when handle table is full (live threads < 96, free thread slots available)
(kernel-reset)
(setq *thr-current* 0)
(sys.horizon.kernel::vm-boot +code-base+)
(let ((ev (event-new 0))
      (ehs nil))
  (loop
    (let ((h (event-new-handle ev)))
      (when (= h 0) (return))
      (push h ehs)))
  (let ((r-full (call-svc #'sys.horizon.kernel::svc-create-thread 0 #x08000100 0 #x07100000 44 0)))
    (check-eq "svcCreateThread returns OutOfHandles when handle table is full" r-full rc-out-of-handles))
  (dolist (h ehs) (handle-close h))
  (event-unref ev))

;;; ---- 3. nn::os lock-enter priority inheritance & cv-wait-on key-before-handoff -------------------

(kernel-reset)
(hook-install)
(sys.horizon.kernel::vm-boot +code-base+)
(setq *thr-current* 0)
(call-svc #'sys.horizon.kernel::svc-set-heap-size 0 #x200000)
(let* ((s1 (sys.horizon.kernel::thread-new #x08000000 0 #x07000000 44 0))
       (s2 (sys.horizon.kernel::thread-new #x08000000 0 #x07010000 20 0))
       (h1 (aref *k-handle* s1))
       (h2 (aref *k-handle* s2))
       (lock-addr +heap-region-base+)
       (cv-addr (+ +heap-region-base+ 4)))
  (setf (aref *thr-state* s1) thread-ready
        (aref *thr-state* s2) thread-ready)
  (ww32 lock-addr 0)
  (ww32 cv-addr 0)
  ;; Thread 1 (prio 44) acquires lock
  (setq *thr-current* s1)
  (check-eq "thread 1 acquires uncontended lock" (lock-enter (aref *k-cpu* s1) lock-addr 0) t)
  (check-eq "lock word holds thread 1 handle" (wr32 lock-addr) h1)
  ;; Thread 2 (prio 20) contends on lock -> blocks and boosts thread 1 to priority 20
  (setq *thr-current* s2)
  (check-eq "thread 2 blocks on contended lock" (lock-enter (aref *k-cpu* s2) lock-addr 0) nil)
  (check-eq "thread 2 is waiting on wait-lock" (aref *thr-wait* s2) wait-lock)
  (check-eq "thread 1 priority boosted to 20" (aref *thr-prio* s1) 20)
  ;; Thread 1 waits on CV: key is marked 1, lock handed to thread 2, thread 1 priority restored to 44
  (setq *thr-current* s1)
  (cv-wait-on (aref *k-cpu* s1) cv-addr lock-addr 0 0)
  (check-eq "cv key marked 1" (wr32 cv-addr) 1)
  (check-eq "lock handed to thread 2" (wr32 lock-addr) h2)
  (check-eq "thread 2 woken ready" (aref *thr-state* s2) thread-ready)
  (check-eq "thread 1 base priority restored to 44" (aref *thr-prio* s1) 44))

;;; ---- 4. nn::condvar contended timeout preserves ETIMEDOUT ----------------------------------------

(kernel-reset)
(hook-install)
(sys.horizon.kernel::vm-boot +code-base+)
(setq *thr-current* 0)
(call-svc #'sys.horizon.kernel::svc-set-heap-size 0 #x200000)
(let* ((s1 (sys.horizon.kernel::thread-new #x08000000 0 #x07000000 44 0))
       (s2 (sys.horizon.kernel::thread-new #x08000000 0 #x07010000 44 0))
       (h2 (aref *k-handle* s2))
       (m-addr +heap-region-base+)
       (cv-addr (+ +heap-region-base+ 8)))
  (setf (aref *thr-state* s1) thread-ready
        (aref *thr-state* s2) thread-ready)
  (ww32 m-addr 0)
  (ww32 (+ m-addr 4) +condvar-mutex-tag+)
  (ww32 cv-addr 0)
  ;; Thread 1 acquires mutex and starts timed CV wait
  (setq *thr-current* s1 *hook-site* 1)
  (lock-enter (aref *k-cpu* s1) m-addr 0)
  (condvar-wait-on (aref *k-cpu* s1) cv-addr m-addr 1000 1)
  (check-eq "thread 1 waiting on CV" (aref *thr-wait* s1) wait-cv)
  ;; Thread 2 acquires the now-free mutex
  (setq *thr-current* s2)
  (check-eq "thread 2 acquires mutex while thread 1 waits" (lock-enter (aref *k-cpu* s2) m-addr 0) t)
  (check-eq "mutex held by thread 2" (wr32 m-addr) h2)
  ;; Simulate CV timeout waking thread 1 with rc-timed-out while mutex is contended
  (setq *thr-current* s1)
  (setf (aref *thr-state* s1) thread-ready
        (aref *thr-wait* s1) wait-none)
  (let ((*hook-resumed* 1)
        (*hook-woke* rc-timed-out))
    (condvar-wait-on (aref *k-cpu* s1) cv-addr m-addr 1000 1))
  (check-eq "thread 1 blocked reacquiring contended mutex" (aref *thr-wait* s1) wait-lock)
  (check-eq "contended timeout flag recorded" (aref *condvar-timed-out* s1) 1)
  ;; Thread 2 releases mutex -> hands to thread 1 -> thread 1 resumes and gets ETIMEDOUT (110)
  (setq *thr-current* s2)
  (lock-leave m-addr)
  (check-eq "thread 1 woken with mutex" (aref *thr-state* s1) thread-ready)
  (setq *thr-current* s1)
  (let* ((*hook-resumed* 1)
         (*hook-woke* rc-ok)
         (ret (condvar-wait-on (aref *k-cpu* s1) cv-addr m-addr 1000 1)))
    (check-eq "contended pthread_cond_timedwait returns ETIMEDOUT" ret +guest-etimedout+)
    (check-eq "contended timeout flag cleared" (aref *condvar-timed-out* s1) 0)))

;;; ---- 5. nn::codec hardware Opus work buffer size 4 KiB page rounding -----------------------------

(let ((cpu (aref *k-cpu* 0)))
  (flet ((call-work-size (dec bufs)
           (hk/codec-manager-work-size cpu 48000 2 20000000 dec bufs)))
    (check-eq "work buffer size (1 dec, 1 buf) rounded up to 0x12000" (call-work-size 1 1) #x12000)
    (check-eq "work buffer size (2 dec, 16 buf) exact 0x13000" (call-work-size 2 16) #x13000)
    (check-eq "work buffer size (1 dec, 17 buf) rounded up to 0x13000" (call-work-size 1 17) #x13000)))
