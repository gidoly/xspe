;;;; condvar.lisp - cond_var: libc++ mutex, recursive_mutex, condition_variable, and pthread_cond_* on Horizon waits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/sync.c and hooks.hook ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; Completes all 21 hooks of stubs/cond-var.lisp using Horizon kernel mutex/CV words in guest
;;;; memory so blocking integrates with Horizon's thread scheduler and save/deterministic modes:
;;;;   * std::__1::mutex holds its lock word at +0 and magic +CONDVAR-MUTEX-TAG+ at +4 so
;;;;     pthread_cond_* knows whether the mutex belongs to this family (else hook-original).
;;;;   * std::__1::recursive_mutex holds its lock word at +0 and recursion count at +4.
;;;;   * std::__1::condition_variable waits via cv-wait-on and wakes via cv-signal.

(in-package :sys.horizon.nn)

(defconstant +condvar-mutex-tag+ #x4E584D4E) ; "NMXN": mutex managed by condvar.lisp
(defconstant +guest-etimedout+ 110)
(defconstant +guest-clock-monotonic+ 1)
(defconstant +condvar-epoch-usec+ 1767225600000000)

(declaim (type (simple-array (unsigned-byte 8) (256)) *condvar-timed-out*))
(defparameter *condvar-timed-out* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defun condvar-wall-ns ()
  (let ((usec (if (sched-host-mode-p)
                  (sys.horizon.service::host-time-usec 1)
                  (+ +condvar-epoch-usec+ (clock-now)))))
    (declare (type (unsigned-byte 64) usec))
    (* usec 1000)))

(defun condvar-abs-usec (clock ns)
  "microseconds remaining until absolute NS on CLOCK (1 monotonic, else wall), 0 when expired"
  (declare (type (unsigned-byte 32) clock) (type (signed-byte 64) ns))
  (let ((now (if (= clock +guest-clock-monotonic+)
                 (* (clock-now) 1000)
                 (condvar-wall-ns))))
    (declare (type (unsigned-byte 64) now))
    (if (<= ns (sext 64 now))
        0
        (let ((left (- (wrap 64 ns) now)))
          (declare (type (unsigned-byte 64) left))
          (max 1 (floor (+ left 999) 1000))))))

(defun condvar-timespec-usec (clock abstime)
  (declare (type (unsigned-byte 32) clock) (type (unsigned-byte 64) abstime))
  (let* ((sec (sext 64 (wr64 abstime)))
         (nsec (sext 64 (wr64 (+ abstime 8))))
         (now (if (= clock +guest-clock-monotonic+)
                  (* (clock-now) 1000)
                  (condvar-wall-ns)))
         (now-sec (floor now 1000000000))
         (now-nsec (mod now 1000000000))
         (dsec (- sec now-sec)))
    (declare (type (signed-byte 64) sec nsec dsec) (type (unsigned-byte 64) now now-sec now-nsec))
    (cond ((< dsec -1000) 0)
          ((> dsec 1000000000) 1000000000000000)
          (t
           (let ((left (+ (* dsec 1000000000) (- nsec now-nsec))))
             (declare (type (signed-byte 64) left))
             (if (<= left 0) 0 (max 1 (floor (+ left 999) 1000))))))))

(defun condvar-lock-mutex (cpu m)
  (declare (type a64 cpu) (type (unsigned-byte 64) m))
  (ww32 (+ m 4) +condvar-mutex-tag+)
  (lock-enter cpu m 0)
  nil)

(defun condvar-wait-on (cpu cv m usec timed-p)
  (declare (type a64 cpu) (type (unsigned-byte 64) cv m usec) (type (unsigned-byte 8) timed-p))
  (let ((me *thr-current*))
    (declare (type (unsigned-byte 32) me))
    (cond ((hook-resumed)
           (if (/= (aref *condvar-timed-out* me) 0)
               (progn
                 (setf (aref *condvar-timed-out* me) 0)
                 +guest-etimedout+)
               (let ((ok (= (hook-woke) rc-ok)))
                 (if ok
                     0
                     (if (= timed-p 0)
                         (progn (lock-enter cpu m 0) 0)
                         (if (lock-enter cpu m 1)
                             +guest-etimedout+
                             (progn
                               (setf (aref *condvar-timed-out* me) 1)
                               +guest-etimedout+)))))))
          ((and (/= timed-p 0) (= usec 0))
           (setf (aref *condvar-timed-out* me) 0)
           +guest-etimedout+)
          (t
           (setf (aref *condvar-timed-out* me) 0)
           (cv-wait-on cpu cv m (if (= timed-p 0) 0 usec) (if (= timed-p 0) 0 1))
           0))))

;;; ---- std::__1::mutex -------------------------------------------------------------------------------------------

(defhook sync-mutex-lock "_ZNSt3__15mutex4lockEv"
  :family cond-var :ret :void :args ((m :addr))
  (condvar-lock-mutex cpu m))

(defhook sync-mutex-try-lock "_ZNSt3__15mutex8try_lockEv"
  :family cond-var :ret :bool :args ((m :addr))
  (if (lock-try m)
      (progn (ww32 (+ m 4) +condvar-mutex-tag+) 1)
      0))

(defhook sync-mutex-unlock "_ZNSt3__15mutex6unlockEv"
  :family cond-var :ret :void :args ((m :addr))
  (when (lock-mine-p m) (lock-leave m))
  nil)

(defhook sync-drop "_ZNSt3__115recursive_mutexD1Ev"
  :family cond-var :ret :void :args ((m :addr))
  (ww32 m 0)
  (ww32 (+ m 4) 0)
  nil)

(defhook sync-drop "_ZNSt3__115recursive_mutexD2Ev"
  :family cond-var :ret :void :args ((m :addr)))

(defhook sync-drop "_ZNSt3__118condition_variableD1Ev"
  :family cond-var :ret :void :args ((cv :addr)))

(defhook sync-drop "_ZNSt3__118condition_variableD2Ev"
  :family cond-var :ret :void :args ((cv :addr)))

(defhook sync-drop "_ZNSt3__15mutexD1Ev"
  :family cond-var :ret :void :args ((m :addr)))

(defhook sync-drop "_ZNSt3__15mutexD2Ev"
  :family cond-var :ret :void :args ((m :addr)))

;;; ---- std::__1::recursive_mutex ---------------------------------------------------------------------------------

(defhook sync-recursive-init "_ZNSt3__115recursive_mutexC1Ev"
  :family cond-var :ret :void :args ((m :addr))
  (ww32 m 0)
  (ww32 (+ m 4) 0)
  nil)

(defhook sync-recursive-init "_ZNSt3__115recursive_mutexC2Ev"
  :family cond-var :ret :void :args ((m :addr)))

(defhook sync-recursive-lock "_ZNSt3__115recursive_mutex4lockEv"
  :family cond-var :ret :void :args ((m :addr))
  (when (or (hook-resumed) (lock-mine-p m) (lock-enter cpu m 1))
    (ww32 (+ m 4) (+ (wr32 (+ m 4)) 1)))
  nil)

(defhook sync-recursive-try-lock "_ZNSt3__115recursive_mutex8try_lockEv"
  :family cond-var :ret :bool :args ((m :addr))
  (if (or (lock-mine-p m) (lock-try m))
      (progn (ww32 (+ m 4) (+ (wr32 (+ m 4)) 1)) 1)
      0))

(defhook sync-recursive-unlock "_ZNSt3__115recursive_mutex6unlockEv"
  :family cond-var :ret :void :args ((m :addr))
  (when (lock-mine-p m)
    (let ((n (wrap 32 (- (wr32 (+ m 4)) 1))))
      (declare (type (unsigned-byte 32) n))
      (ww32 (+ m 4) n)
      (when (= n 0) (lock-leave m))))
  nil)

;;; ---- std::__1::condition_variable & pthread_cond_* -------------------------------------------------------------

(defhook sync-cond-notify-one "_ZNSt3__118condition_variable10notify_oneEv"
  :family cond-var :ret :void :args ((cv :addr))
  (cv-signal (logand cv (lognot 3)) 1)
  nil)

(defhook sync-cond-notify-all "_ZNSt3__118condition_variable10notify_allEv"
  :family cond-var :ret :void :args ((cv :addr))
  (cv-signal (logand cv (lognot 3)) -1)
  nil)

(defhook sync-cond-wait "_ZNSt3__118condition_variable4waitERNS_11unique_lockINS_5mutexEEE"
  :family cond-var :ret :void :args ((cv :addr) (lock :addr))
  (let ((m (wr64 lock)))
    (declare (type (unsigned-byte 64) m))
    (if (lock-mine-p m)
        (cv-wait-on cpu cv m 0 0)
        (when (> *hook-depth* 0) (hook-original cpu))))
  nil)

(defhook sync-cond-timed-wait "_ZNSt3__118condition_variable15__do_timed_waitERNS_11unique_lockINS_5mutexEEENS_6chrono10time_pointINS5_12system_clockENS5_8durationIxNS_5ratioILl1ELl1000000000EEEEEEE"
  :family cond-var :ret :void :args ((cv :addr) (lock :addr) (ns :i64))
  (let ((m (wr64 lock)))
    (declare (type (unsigned-byte 64) m))
    (cond ((hook-resumed)
           (unless (= (hook-woke) rc-ok) (lock-enter cpu m 0)))
          ((not (lock-mine-p m))
           (when (> *hook-depth* 0) (hook-original cpu)))
          (t
           (let ((usec (condvar-abs-usec 0 ns)))
             (declare (type (unsigned-byte 64) usec))
             (when (> usec 0) (cv-wait-on cpu cv m usec 1))))))
  nil)

(defhook sync-pthread-cond-wait "pthread_cond_wait"
  :family cond-var :ret :i32 :args ((cv :addr) (m :addr))
  (if (and (= (wr32 (+ m 4)) +condvar-mutex-tag+) (lock-mine-p m))
      (condvar-wait-on cpu cv m 0 0)
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook sync-pthread-cond-timedwait "pthread_cond_timedwait"
  :family cond-var :ret :i32 :args ((cv :addr) (m :addr) (abstime :addr))
  (if (and (= (wr32 (+ m 4)) +condvar-mutex-tag+) (lock-mine-p m))
      (condvar-wait-on cpu cv m (condvar-timespec-usec 0 abstime) 1)
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook sync-pthread-cond-clockwait "pthread_cond_clockwait"
  :family cond-var :ret :i32 :args ((cv :addr) (m :addr) (clock :i32) (abstime :addr))
  (if (and (= (wr32 (+ m 4)) +condvar-mutex-tag+) (lock-mine-p m))
      (condvar-wait-on cpu cv m (condvar-timespec-usec (wrap 32 clock) abstime) 1)
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))
