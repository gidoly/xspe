;;;; os.lisp - os_sync: nn::os's sleeps, yields, critical sections, condition variables and the SDK's mutexes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/os_sync.c ([SCARLETNX]).
;;;;
;;;; Each function does what the SDK's does, on the SDK's words in guest
;;;; memory, with the kernel's own waits in place of its SVCs
;;;; (src/os/horizon/kernel/sync.lisp):
;;;;
;;;;   * A lock (InternalCriticalSection, SdkMutexType) is a word: 0 free,
;;;;     else the owner's tag (its thread handle), with +HANDLE-WAIT+ while
;;;;     threads wait. Enter takes a free word; else it sets the bit and
;;;;     waits as svcArbitrateLock does, until a Leave hands the word on.
;;;;     Leave frees a word with no waiters, else hands it on as
;;;;     svcArbitrateUnlock does (mutex-hand-on).
;;;;   * A condition variable's Wait hands its lock on and waits on the
;;;;     variable's word as svcWaitProcessWideKeyAtomic does; Signal and
;;;;     Broadcast wake one or all as svcSignalProcessWideKey does
;;;;     (cv-signal). A woken waiter holds the lock again before it returns.
;;;;     A TimedWait that times out takes the lock again itself, as the
;;;;     SDK's does after the SVC: when it must wait for the lock, the wake's
;;;;     result, 0 (rc-ok), is the TimedWait's false.
;;;;   * SdkRecursiveMutexType is a lock word and its count at 4.
;;;;
;;;; So a word these hooks write is one the SDK's own code (a function not
;;;; hooked, ReaderWriterLock's inlined locks) reads right, and the other
;;;; way round. ScarletNX instead waits on the host's futex, with its own
;;;; format of a condition variable's word, and so takes all of the
;;;; family's functions or none; here a module may export any of them.
;;;;
;;;; Where the SDK aborts (a lock used by a thread that does not hold it, a
;;;; recursive count that wraps), the function's own code runs, which
;;;; aborts as on the console (hook-original). The TimeoutHelper of a
;;;; TimedWait holds a deadline in ticks of the system counter, which the
;;;; thread's counter reads (a64-counter). Not done: a lock whose owner's
;;;; tag is not a thread waits until the word changes (the kernel answers
;;;; InvalidHandle, and the SDK aborts).

(in-package :os.horizon.nn)

;;; ---- the words -------------------------------------------------------------------------------------------------

(defun lock-mine-p (a)
  "the lock word at A is the calling thread's"
  (declare (type (unsigned-byte 64) a))
  (= (logand (wr32 a) (lognot +handle-wait+)) (hook-tag)))

(defun lock-try (a)
  "the free lock word at A taken -> T, else NIL"
  (declare (type (unsigned-byte 64) a))
  (word-cas a 0 (hook-tag)))

(defun lock-enter (cpu a resume)
  "the lock word at A taken -> T; or NIL, and the thread waits until it is
   handed the word, then returns from the function (RESUME 0) or runs the
   body again (RESUME 1)"
  (declare (type a64 cpu) (type (unsigned-byte 64) a) (type (unsigned-byte 32) resume))
  (let ((tag (hook-tag)) (done 0))
    (declare (type (unsigned-byte 32) tag done))
    (loop while (= done 0)
          do (let ((v (wr32 a)))
               (declare (type (unsigned-byte 32) v))
               (cond ((= v 0) (when (word-cas a 0 tag) (setq done 1)))
                     ((= (logand v (lognot +handle-wait+)) tag) (setq done 1)) ; held: the SDK's Enter takes it as taken
                     ((not (lock-tag-live-p v)) (say-lock-taken a v "lock-enter" (aref (a64-x cpu) 30)) (setq done 1)) ; the guest's own tag: taken
                     ((or (/= (logand v +handle-wait+) 0) (word-cas a v (logior v +handle-wait+)))
                      (let ((owner (thread-object (logand v (lognot +handle-wait+)))))
                        (declare (type (unsigned-byte 32) owner))
                        (if (= resume 1) (hook-block-resume cpu wait-lock a 0) (hook-block cpu wait-lock a 0))
                        (setf (aref *thr-warg1* *thr-current*) tag)
                        (when (< owner thread-max) (mutex-wait *thr-current* owner)))
                      (setq done 2)))))
    (= done 1)))

(defun lock-leave (a)
  "the lock word at A freed, or handed to its best waiter"
  (declare (type (unsigned-byte 64) a))
  (unless (word-cas a (hook-tag) 0)
    (mutex-hand-on a))
  nil)

(defun cv-wait-on (cpu cv lock usec resume)
  "the lock at LOCK handed on, and the thread waits on the condition
   variable CV (USEC microseconds at most, 0 none): it returns from the
   function when it is woken (RESUME 0), or runs the body again (RESUME 1)"
  (declare (type a64 cpu) (type (unsigned-byte 64) cv lock usec) (type (unsigned-byte 32) resume))
  (let ((key (logand cv (lognot 3))) (me *thr-current*) (tag (hook-tag)))
    (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) me tag))
    ;; mark the CV key before handing the mutex on so a thread waking on the mutex cannot miss the waiter
    (when (vm-mapped key 4) (ww32 key 1))
    (mutex-hand-on lock)
    (if (= resume 1) (hook-block-resume cpu wait-cv key usec) (hook-block cpu wait-cv key usec))
    (setf (aref *thr-warg0* me) lock (aref *thr-warg1* me) tag)
    nil))

(defun ticks-usec (cpu tick)
  "the microseconds from now to the system tick TICK, 0 when it has passed"
  (declare (type a64 cpu) (type (unsigned-byte 64) tick))
  (let ((now (a64-counter cpu)))
    (declare (type (unsigned-byte 64) now))
    (if (<= tick now)
        0
        (let ((d (- tick now)))
          (declare (type (unsigned-byte 64) d))
          (+ (* (floor d +a64-cntfrq+) 1000000) (ceiling (* (mod d +a64-cntfrq+) 1000000) +a64-cntfrq+))))))

;;; ---- sleeps and yields -----------------------------------------------------------------------------------------

;; TimeoutHelperImplByHorizon::Sleep, which nn::os::SleepThread is: svcSleepThread's
(defhook os-sleep-thread "_ZN2nn2os11SleepThreadENS_8TimeSpanE"
  :family os-sync :ret :void :args ((ns :i64))
  (cond ((> ns 0) (hook-block cpu wait-sleep 0 (ns-usec ns)))
        ((= ns 0) (setq *sched-switch* 1))
        ((or (= ns -1) (= ns -2)) (setq *sched-switch* 1 *sched-yield-any* 1))))

(defhook os-sleep-thread "_ZN2nn2os6detail26TimeoutHelperImplByHorizon5SleepENS_8TimeSpanE"
  :family os-sync :ret :void :args ((ns :i64)))

(defhook os-yield-thread "_ZN2nn2os11YieldThreadEv"
  :family os-sync :ret :void :args ()
  (setq *sched-switch* 1 *sched-yield-any* 1))

(defhook os-yield-impl "_ZN2nn2os6detail26ThreadManagerImplByHorizon11YieldThreadEv"
  :family os-sync :ret :void :args ((self :addr))
  (setq *sched-switch* 1 *sched-yield-any* 1))

;;; ---- InternalCriticalSection ------------------------------------------------------------------------------------

(defhook os-cs-init "_ZN2nn2os12SdkMutexType10InitializeEv"
  :family os-sync :ret :void :args ((cs :addr))
  (ww32 cs 0))

(defhook os-cs-init "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon10InitializeEv"
  :family os-sync :ret :void :args ((cs :addr)))

(defhook os-cs-init "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC1Ev"
  :family os-sync :ret :void :args ((cs :addr)))

(defhook os-cs-init "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizonC2Ev"
  :family os-sync :ret :void :args ((cs :addr)))
(defhook os-cs-enter "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5EnterEv"
  :family os-sync :ret :void :args ((cs :addr))
  (lock-enter cpu cs 0))
(defhook os-cs-try-enter "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon8TryEnterEv"
  :family os-sync :ret :bool :args ((cs :addr))
  (if (lock-try cs) 1 0))
(defhook os-cs-leave "_ZN2nn2os6detail36InternalCriticalSectionImplByHorizon5LeaveEv"
  :family os-sync :ret :void :args ((cs :addr))
  (lock-leave cs))
(defhook os-cs-mine "_ZNK2nn2os6detail36InternalCriticalSectionImplByHorizon23IsLockedByCurrentThreadEv"
  :family os-sync :ret :bool :args ((cs :addr))
  (if (lock-mine-p cs) 1 0))

;;; ---- InternalConditionVariable ----------------------------------------------------------------------------------

(defhook os-cv-init "_ZN2nn2os24SdkConditionVariableType10InitializeEv"
  :family os-sync :ret :void :args ((cv :addr))
  (ww32 cv 0))

(defhook os-cv-init "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon10InitializeEv"
  :family os-sync :ret :void :args ((cv :addr)))

(defhook os-cv-init "_ZN2nn2os6detail38InternalConditionVariableImplByHorizonC1Ev"
  :family os-sync :ret :void :args ((cv :addr)))

(defhook os-cv-init "_ZN2nn2os6detail38InternalConditionVariableImplByHorizonC2Ev"
  :family os-sync :ret :void :args ((cv :addr)))
(defhook os-cv-signal "_ZN2nn2os24SdkConditionVariableType6SignalEv"
  :family os-sync :ret :void :args ((cv :addr))
  (cv-signal (logand cv (lognot 3)) 1))

(defhook os-cv-signal "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon6SignalEv"
  :family os-sync :ret :void :args ((cv :addr)))
(defhook os-cv-broadcast "_ZN2nn2os24SdkConditionVariableType9BroadcastEv"
  :family os-sync :ret :void :args ((cv :addr))
  (cv-signal (logand cv (lognot 3)) -1))

(defhook os-cv-broadcast "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9BroadcastEv"
  :family os-sync :ret :void :args ((cv :addr)))

(defhook os-cv-wait "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon4WaitEPNS1_23InternalCriticalSectionE"
  :family os-sync :ret :void :args ((cv :addr) (cs :addr))
  (if (lock-mine-p cs) (cv-wait-on cpu cv cs 0 0) (hook-original cpu)))

;; until the tick the TimeoutHelper at HELPER holds (0: none left): 1 when
;; signaled, 0 when the time ran out; with no time left, 0 at once, the
;; lock held all along
(defhook os-cv-timed-wait "_ZN2nn2os6detail38InternalConditionVariableImplByHorizon9TimedWaitEPNS1_23InternalCriticalSectionERKNS1_13TimeoutHelperE"
  :family os-sync :ret :bool :args ((cv :addr) (cs :addr) (helper :addr))
  (cond ((hook-resumed) (if (= (hook-woke) rc-ok) 1 (progn (lock-enter cpu cs 0) 0)))
        ((not (lock-mine-p cs)) (hook-original cpu) 0)
        (t (let* ((tick (wr64 helper)) (usec (if (= tick 0) 0 (ticks-usec cpu tick))))
             (declare (type (unsigned-byte 64) tick usec))
             (when (> usec 0) (cv-wait-on cpu cv cs usec 1))
             0))))

;;; ---- the SDK's own types ----------------------------------------------------------------------------------------

(defhook os-sdk-mutex-lock "_ZN2nn2os12SdkMutexType4LockEv"
  :family os-sync :ret :void :args ((m :addr))
  (if (lock-mine-p m) (hook-original cpu) (lock-enter cpu m 0)))

(defhook os-sdk-mutex-try-lock "_ZN2nn2os12SdkMutexType7TryLockEv"
  :family os-sync :ret :bool :args ((m :addr))
  (cond ((lock-mine-p m) (hook-original cpu) 0)
        ((lock-try m) 1)
        (t 0)))

(defhook os-sdk-mutex-unlock "_ZN2nn2os12SdkMutexType6UnlockEv"
  :family os-sync :ret :void :args ((m :addr))
  (if (lock-mine-p m) (lock-leave m) (hook-original cpu)))

(defhook os-sdk-recursive-init "_ZN2nn2os21SdkRecursiveMutexType10InitializeEv"
  :family os-sync :ret :void :args ((m :addr))
  (ww32 m 0)
  (ww32 (+ m 4) 0))

;; one more hold of the recursive mutex at M, which the thread holds -> T, or
;; NIL when the count would wrap (the SDK's own code aborts)
(defun recursive-more (cpu m)
  (declare (type a64 cpu) (type (unsigned-byte 64) m))
  (if (= (wr32 (+ m 4)) #xFFFFFFFF)
      (progn (hook-original cpu) nil)
      (progn (ww32 (+ m 4) (+ (wr32 (+ m 4)) 1)) t)))

;; a thread that waits for the word is handed it with the count 0, and
;; runs the body again (resumed) to count its hold
(defhook os-sdk-recursive-lock "_ZN2nn2os21SdkRecursiveMutexType4LockEv"
  :family os-sync :ret :void :args ((m :addr))
  (when (or (hook-resumed) (lock-mine-p m) (lock-enter cpu m 1))
    (recursive-more cpu m)))

(defhook os-sdk-recursive-try-lock "_ZN2nn2os21SdkRecursiveMutexType7TryLockEv"
  :family os-sync :ret :bool :args ((m :addr))
  (if (or (lock-mine-p m) (lock-try m))
      (if (recursive-more cpu m) 1 0)
      0))

(defhook os-sdk-recursive-unlock "_ZN2nn2os21SdkRecursiveMutexType6UnlockEv"
  :family os-sync :ret :void :args ((m :addr))
  (if (not (lock-mine-p m))
      (hook-original cpu)
      (let ((n (wrap 32 (- (wr32 (+ m 4)) 1))))
        (ww32 (+ m 4) n)
        (when (= n 0) (lock-leave m)))))

(defhook os-sdk-cv-wait "_ZN2nn2os24SdkConditionVariableType4WaitERNS0_12SdkMutexTypeE"
  :family os-sync :ret :void :args ((cv :addr) (m :addr))
  (if (lock-mine-p m) (cv-wait-on cpu cv m 0 0) (hook-original cpu)))

;; a TimeSpan of 0 lets the mutex go and takes it again, and times out; a
;; negative one times out holding it
(defhook os-sdk-cv-timed-wait "_ZN2nn2os24SdkConditionVariableType9TimedWaitERNS0_12SdkMutexTypeENS_8TimeSpanE"
  :family os-sync :ret :bool :args ((cv :addr) (m :addr) (ns :i64))
  (cond ((hook-resumed) (if (= (hook-woke) rc-ok) 1 (progn (lock-enter cpu m 0) 0)))
        ((not (lock-mine-p m)) (hook-original cpu) 0)
        ((< ns 0) 0)
        ((= ns 0) (lock-leave m) (lock-enter cpu m 0) 0)
        (t (cv-wait-on cpu cv m (ns-usec ns) 1) 0)))

;; the recursive mutex held once: its count 0 while the wait lets it go, 1
;; again when the thread comes back (resumed) with it
(defhook os-sdk-cv-wait-recursive "_ZN2nn2os24SdkConditionVariableType4WaitERNS0_21SdkRecursiveMutexTypeE"
  :family os-sync :ret :void :args ((cv :addr) (m :addr))
  (cond ((hook-resumed) (ww32 (+ m 4) 1))
        ((or (not (lock-mine-p m)) (/= (wr32 (+ m 4)) 1)) (hook-original cpu))
        (t (ww32 (+ m 4) 0) (cv-wait-on cpu cv m 0 1))))
