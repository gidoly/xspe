;;;; sync.lisp - libc++ clocks/sleep hooks and address-keyed nn::os::Mutex / ConditionVariable table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/sync.c and its hooks.hook's sync family ([SCARLETNX]).
;;;;
;;;; steady_clock::now answers monotonic nanoseconds on the guest clock
;;;; (clock-now * 1000). system_clock::now answers microseconds since 1970
;;;; (the host clock on host threads, or +time-deterministic-epoch+ plus
;;;; clock-now when deterministic). this_thread::sleep_for sleeps off the
;;;; core for the duration's nanoseconds.
;;;;
;;;; nn::os::MutexType / nn::os::Mutex and nn::os::ConditionVariableType are
;;;; keyed by guest object address in a host table so statically-zeroed or
;;;; moved guest mutex structs operate cleanly without reading/writing guest
;;;; SDK struct fields or aborting on uninitialized state. UNVERIFIED.

(in-package :os.horizon.nn)

(defhook sync-sleep-for "_ZNSt3__111this_thread9sleep_forERKNS_6chrono8durationIxNS_5ratioILl1ELl1000000000EEEEE"
  :family sync :ret :void :args ((duration :addr))
  (let ((ns (sext 64 (wr64 duration))))
    (declare (type (signed-byte 64) ns))
    (when (> ns 0)
      (hook-block cpu wait-sleep 0 (ns-usec ns)))))

(defhook sync-steady-now "_ZNSt3__16chrono12steady_clock3nowEv"
  :family sync :ret :i64 :args ()
  (wrap 64 (* (clock-now) 1000)))

(defhook sync-system-now "_ZNSt3__16chrono12system_clock3nowEv"
  :family sync :ret :i64 :args ()
  (if (sched-host-mode-p)
      (host-time-usec 1)
      (wrap 64 (+ (* +time-deterministic-epoch+ 1000000) (clock-now)))))

;;; ---- Address-keyed nn::os::MutexType / nn::os::Mutex & ConditionVariableType table -------------

(defconstant +sync-mtx-cap+ 65536)
(defconstant +sync-mtx-tomb+ 1)

(declaim (type (simple-array (unsigned-byte 64) (65536)) *sync-mtx-addr*)
         (type (simple-array (unsigned-byte 32) (65536)) *sync-mtx-owner* *sync-mtx-depth* *sync-mtx-hint*)
         (type (simple-array (unsigned-byte 8) (65536)) *sync-mtx-rec* *sync-mtx-contended*)
         (type (simple-array (signed-byte 32) (65536)) *sync-mtx-level*)
         (type (unsigned-byte 32) *sync-mtx-count* *sync-mtx-hi*))
(defparameter *sync-mtx-addr* (make-array 65536 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sync-mtx-owner* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sync-mtx-depth* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sync-mtx-hint* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sync-mtx-rec* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sync-mtx-contended* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sync-mtx-level* (make-array 65536 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *sync-mtx-count* 0)
(defparameter *sync-mtx-hi* 0)

(defmacro def-sync-thread-tables ()
  (let ((n (symbol-value 'thread-max)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 8) (,n)) *sync-cv-phase* *sync-cv-got*)
                (type (simple-array (unsigned-byte 32) (,n)) *sync-cv-depth*))
       (defparameter *sync-cv-phase* (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *sync-cv-got* (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *sync-cv-depth* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)))))
(def-sync-thread-tables)

(defun sync-mtx-reset ()
  "clear all entries in the address-keyed nn::os::Mutex table"
  (dotimes (i +sync-mtx-cap+)
    (setf (aref *sync-mtx-addr* i) 0 (aref *sync-mtx-owner* i) 0
          (aref *sync-mtx-depth* i) 0 (aref *sync-mtx-hint* i) 0
          (aref *sync-mtx-contended* i) 0
          (aref *sync-mtx-rec* i) 0 (aref *sync-mtx-level* i) 0))
  (setq *sync-mtx-count* 0 *sync-mtx-hi* 0)
  (dotimes (i thread-max)
    (setf (aref *sync-cv-phase* i) 0 (aref *sync-cv-got* i) 0 (aref *sync-cv-depth* i) 0))
  nil)

(defun sync-mtx-wait-key (idx)
  (declare (type (unsigned-byte 32) idx))
  (logior #x4D55540000000000 idx))

(defun sync-cv-wait-key (cv)
  (declare (type (unsigned-byte 64) cv))
  (logior #x43564D0000000000 (ldb (byte 39 0) cv)))

(defun sync-me-tag ()
  "calling thread's mutex owner tag (kernel handle, or synthetic slot tag when unbooted)"
  (let ((h (hook-tag)))
    (declare (type (unsigned-byte 32) h))
    (if (/= h 0) h (logior #x3FFF0000 *thr-current*))))

(defun sync-mtx-clear-stale (idx)
  "clear owner if its thread handle is no longer live (e.g. thread exited or kernel-reset)"
  (declare (type (unsigned-byte 32) idx))
  (let ((owner (aref *sync-mtx-owner* idx)))
    (declare (type (unsigned-byte 32) owner))
    (when (and (/= owner 0)
               (/= (logand owner #xFFFF0000) #x3FFF0000)
               (= (thread-object owner) thread-max))
      (setf (aref *sync-mtx-owner* idx) 0 (aref *sync-mtx-depth* idx) 0)))
  nil)

(defun sync-mtx-hash (addr)
  (declare (type (unsigned-byte 64) addr))
  ;; Use the high bits of the wrapped product. Page-aligned objects at
  ;; the same offset otherwise probe the same few slots.
  (ldb (byte 16 48) (wrap 64 (* (ash addr -3) #x9E3779B97F4A7C15))))

(defun sync-mtx-guest-rec (addr)
  "1 when guest nn::os::MutexType at ADDR is statically initialized (state=1) with isRecursive!=0"
  (declare (type (unsigned-byte 64) addr))
  (if (and (vm-mapped addr 2) (= (wr8 addr) 1) (/= (wr8 (+ addr 1)) 0)) 1 0))

(defun sync-mtx-init-slot (slot addr count-p)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) addr) (type (unsigned-byte 8) count-p))
  (setf (aref *sync-mtx-addr* slot) addr (aref *sync-mtx-owner* slot) 0
        (aref *sync-mtx-depth* slot) 0 (aref *sync-mtx-contended* slot) 0
        (aref *sync-mtx-rec* slot) (sync-mtx-guest-rec addr) (aref *sync-mtx-level* slot) 0)
  (when (/= count-p 0)
    (setq *sync-mtx-count* (+ *sync-mtx-count* 1))
    (when (> *sync-mtx-count* *sync-mtx-hi*)
      (setq *sync-mtx-hi* *sync-mtx-count*)))
  slot)

(defun sync-mtx-probe (addr h create)
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) h))
  (let ((free +sync-mtx-cap+))
    (declare (type (unsigned-byte 32) free))
    (dotimes (k +sync-mtx-cap+)
      (let* ((idx (logand (+ h k) (- +sync-mtx-cap+ 1)))
             (a (aref *sync-mtx-addr* idx)))
        (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) a))
        (cond ((= a addr) (return-from sync-mtx-probe idx))
              ((= a +sync-mtx-tomb+) (when (= free +sync-mtx-cap+) (setq free idx)))
              ((= a 0)
               (unless create (return-from sync-mtx-probe +sync-mtx-cap+))
               (let ((slot (if (< free +sync-mtx-cap+) free idx)))
                 (declare (type (unsigned-byte 32) slot))
                 (return-from sync-mtx-probe (sync-mtx-init-slot slot addr 1)))))))
    (unless create (return-from sync-mtx-probe +sync-mtx-cap+))
    (when (< free +sync-mtx-cap+)
      (return-from sync-mtx-probe (sync-mtx-init-slot free addr 1)))
    ;; fallback: reclaim first idle unlocked slot
    (dotimes (idx +sync-mtx-cap+ +sync-mtx-cap+)
      (sync-mtx-clear-stale idx)
      (when (and (= (aref *sync-mtx-owner* idx) 0)
                 (= (sched-waiters wait-addr (sync-mtx-wait-key idx)) 0))
        (return (sync-mtx-init-slot idx addr 0))))))

;; Last successful probe per home bucket, slot plus one. Recheck the full
;; address under the same lock as the probe. Collisions, reset, deletion
;; and reuse can leave a stale hint but never grant ownership through it.

(defun sync-mtx-lookup (addr create)
  (declare (type (unsigned-byte 64) addr))
  (when (or (= addr 0) (= addr +sync-mtx-tomb+)) (return-from sync-mtx-lookup +sync-mtx-cap+))
  (let* ((h (sync-mtx-hash addr))
         (hint (aref *sync-mtx-hint* h)))
    (declare (type (unsigned-byte 32) h hint))
    (when (and (> hint 0) (<= hint +sync-mtx-cap+) (= (aref *sync-mtx-addr* (- hint 1)) addr))
      (return-from sync-mtx-lookup (- hint 1)))
    (let ((idx (sync-mtx-probe addr h create)))
      (declare (type (unsigned-byte 32) idx))
      (when (< idx +sync-mtx-cap+) (setf (aref *sync-mtx-hint* h) (+ idx 1)))
      idx)))

(defun sync-mtx-find (addr)
  (declare (type (unsigned-byte 64) addr))
  (sync-mtx-lookup addr nil))

(defun sync-mtx-ensure (addr)
  (declare (type (unsigned-byte 64) addr))
  (sync-mtx-lookup addr t))

(defun sync-mtx-init-impl (m is-rec level)
  (declare (type (unsigned-byte 64) m) (type (unsigned-byte 8) is-rec) (type (signed-byte 32) level))
  (let ((idx (sync-mtx-ensure m)))
    (declare (type (unsigned-byte 32) idx))
    (when (< idx +sync-mtx-cap+)
      (setf (aref *sync-mtx-owner* idx) 0 (aref *sync-mtx-depth* idx) 0
            (aref *sync-mtx-rec* idx) (if (/= is-rec 0) 1 0) (aref *sync-mtx-level* idx) level)))
  nil)

(defun sync-mtx-block (cpu idx)
  "Both lock contention and condition-variable reacquisition queue here.
   The machine lock protects the hint and the wait as a single operation."
  (declare (type a64 cpu) (type (unsigned-byte 32) idx))
  (setf (aref *sync-mtx-contended* idx) 1)
  (hook-block-resume cpu wait-addr (sync-mtx-wait-key idx) 0))

(defun sync-mtx-release-slot (idx)
  "release one lock hold on slot IDX and hand off to the best waiter if any"
  (declare (type (unsigned-byte 32) idx))
  ;; A set hint may outlive a cancelled wait or a reused slot. Only clear
  ;; it when even marked waiters are absent. Keep it across handoffs.
  (let ((w (if (= (aref *sync-mtx-contended* idx) 0)
               thread-max
               (sched-waiter wait-addr (sync-mtx-wait-key idx) 2))))
    (declare (type (unsigned-byte 32) w))
    (if (= w thread-max)
        (progn
          (when (and (/= (aref *sync-mtx-contended* idx) 0)
                     (= (sched-waiters wait-addr (sync-mtx-wait-key idx)) 0))
            (setf (aref *sync-mtx-contended* idx) 0))
          (setf (aref *sync-mtx-owner* idx) 0 (aref *sync-mtx-depth* idx) 0))
        (let ((wh (aref *k-handle* w)))
          (declare (type (unsigned-byte 32) wh))
          (setf (aref *sync-mtx-owner* idx) (if (/= wh 0) wh (logior #x3FFF0000 w))
                (aref *sync-mtx-depth* idx) 1)
          (sched-wake w rc-ok))))
  nil)

(defun sync-mtx-lock-impl (cpu m)
  (declare (type a64 cpu) (type (unsigned-byte 64) m))
  (let ((idx (sync-mtx-ensure m)))
    (declare (type (unsigned-byte 32) idx))
    (when (= idx +sync-mtx-cap+) (return-from sync-mtx-lock-impl nil))
    (when (hook-resumed) (return-from sync-mtx-lock-impl nil))
    (let ((me (sync-me-tag))
          (owner (aref *sync-mtx-owner* idx)))
      (declare (type (unsigned-byte 32) me owner))
      (when (and (/= owner 0) (/= owner me))
        (sync-mtx-clear-stale idx)
        (setq owner (aref *sync-mtx-owner* idx)))
      (cond ((= owner 0)
             (setf (aref *sync-mtx-owner* idx) me (aref *sync-mtx-depth* idx) 1))
            ((= owner me)
             (when (/= (aref *sync-mtx-rec* idx) 0)
               (setf (aref *sync-mtx-depth* idx) (wrap 32 (+ (aref *sync-mtx-depth* idx) 1)))))
            (t
             (sync-mtx-block cpu idx)))))
  nil)

(defun sync-mtx-trylock-impl (m)
  (declare (type (unsigned-byte 64) m))
  (let ((idx (sync-mtx-ensure m)))
    (declare (type (unsigned-byte 32) idx))
    (when (= idx +sync-mtx-cap+) (return-from sync-mtx-trylock-impl 0))
    (let ((me (sync-me-tag))
          (owner (aref *sync-mtx-owner* idx)))
      (declare (type (unsigned-byte 32) me owner))
      (when (and (/= owner 0) (/= owner me))
        (sync-mtx-clear-stale idx)
        (setq owner (aref *sync-mtx-owner* idx)))
      (cond ((= owner 0)
             (setf (aref *sync-mtx-owner* idx) me (aref *sync-mtx-depth* idx) 1)
             1)
            ((and (= owner me) (/= (aref *sync-mtx-rec* idx) 0))
             (setf (aref *sync-mtx-depth* idx) (wrap 32 (+ (aref *sync-mtx-depth* idx) 1)))
             1)
            (t 0)))))

(defun sync-mtx-unlock-impl (m)
  (declare (type (unsigned-byte 64) m))
  (let ((idx (sync-mtx-find m)))
    (declare (type (unsigned-byte 32) idx))
    (when (< idx +sync-mtx-cap+)
      (let ((me (sync-me-tag))
            (owner (aref *sync-mtx-owner* idx)))
        (declare (type (unsigned-byte 32) me owner))
        (cond ((= owner me)
               (let ((d (aref *sync-mtx-depth* idx)))
                 (declare (type (unsigned-byte 32) d))
                 (if (> d 1)
                     (setf (aref *sync-mtx-depth* idx) (- d 1))
                     (sync-mtx-release-slot idx))))
              ((/= owner 0)
               (sync-mtx-clear-stale idx))))))
  nil)

(defun sync-mtx-mine-impl (m)
  (declare (type (unsigned-byte 64) m))
  (let ((idx (sync-mtx-find m)))
    (declare (type (unsigned-byte 32) idx))
    (if (= idx +sync-mtx-cap+)
        0
        (let ((me (sync-me-tag))
              (owner (aref *sync-mtx-owner* idx)))
          (declare (type (unsigned-byte 32) me owner))
          (cond ((= owner me) 1)
                ((/= owner 0) (sync-mtx-clear-stale idx) 0)
                (t 0))))))

(defun sync-mtx-fini-impl (m)
  (declare (type (unsigned-byte 64) m))
  (let ((idx (sync-mtx-find m)))
    (declare (type (unsigned-byte 32) idx))
    (when (< idx +sync-mtx-cap+)
      (sync-mtx-clear-stale idx)
      (when (and (= (aref *sync-mtx-owner* idx) 0)
                 (or (= (aref *sync-mtx-contended* idx) 0)
                     (= (sched-waiters wait-addr (sync-mtx-wait-key idx)) 0)))
        (setf (aref *sync-mtx-addr* idx) +sync-mtx-tomb+ (aref *sync-mtx-depth* idx) 0
              (aref *sync-mtx-rec* idx) 0 (aref *sync-mtx-level* idx) 0
              (aref *sync-mtx-contended* idx) 0)
        (when (> *sync-mtx-count* 0) (setq *sync-mtx-count* (- *sync-mtx-count* 1))))))
  nil)

(defhook os-mutex-init "_ZN2nn2os15InitializeMutexEPNS0_9MutexTypeEbi"
  :family os-sync :ret :void :args ((m :addr) (is-rec :bool) (level :i32))
  (sync-mtx-init-impl m (logand is-rec 1) level))

(defhook os-mutex-ctor-bi "_ZN2nn2os5MutexC1Ebi"
  :family os-sync :ret :void :args ((m :addr) (is-rec :bool) (level :i32))
  (sync-mtx-init-impl m (logand is-rec 1) level))

(defhook os-mutex-ctor-bi "_ZN2nn2os5MutexC2Ebi"
  :family os-sync :ret :void :args ((m :addr) (is-rec :bool) (level :i32)))

(defhook os-mutex-ctor-0 "_ZN2nn2os5MutexC1Ev"
  :family os-sync :ret :void :args ((m :addr))
  (sync-mtx-init-impl m 0 0))

(defhook os-mutex-ctor-0 "_ZN2nn2os5MutexC2Ev"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-fini "_ZN2nn2os13FinalizeMutexEPNS0_9MutexTypeE"
  :family os-sync :ret :void :args ((m :addr))
  (sync-mtx-fini-impl m))

(defhook os-mutex-fini "_ZN2nn2os5MutexD1Ev"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-fini "_ZN2nn2os5MutexD2Ev"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-lock "_ZN2nn2os9LockMutexEPNS0_9MutexTypeE"
  :family os-sync :ret :void :args ((m :addr))
  (sync-mtx-lock-impl cpu m))

(defhook os-mutex-lock "_ZN2nn2os5Mutex4LockEv"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-lock "_ZN2nn2os5Mutex4lockEv"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-trylock "_ZN2nn2os12TryLockMutexEPNS0_9MutexTypeE"
  :family os-sync :ret :bool :args ((m :addr))
  (sync-mtx-trylock-impl m))

(defhook os-mutex-trylock "_ZN2nn2os5Mutex7TryLockEv"
  :family os-sync :ret :bool :args ((m :addr)))

(defhook os-mutex-trylock "_ZN2nn2os5Mutex8try_lockEv"
  :family os-sync :ret :bool :args ((m :addr)))

(defhook os-mutex-unlock "_ZN2nn2os11UnlockMutexEPNS0_9MutexTypeE"
  :family os-sync :ret :void :args ((m :addr))
  (sync-mtx-unlock-impl m))

(defhook os-mutex-unlock "_ZN2nn2os5Mutex6UnlockEv"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-unlock "_ZN2nn2os5Mutex6unlockEv"
  :family os-sync :ret :void :args ((m :addr)))

(defhook os-mutex-mine "_ZN2nn2os28IsMutexLockedByCurrentThreadEPKNS0_9MutexTypeE"
  :family os-sync :ret :bool :args ((m :addr))
  (sync-mtx-mine-impl m))

(defhook os-mutex-mine "_ZNK2nn2os5Mutex23IsLockedByCurrentThreadEv"
  :family os-sync :ret :bool :args ((m :addr)))

;;; ---- Address-keyed nn::os::ConditionVariableType paired with MutexType -------------------------

(defun sync-cv-wake (cv count)
  (declare (type (unsigned-byte 64) cv) (type (signed-byte 32) count))
  (unless (sched-waiting-bits-any-p) (return-from sync-cv-wake nil))
  (let ((key (sync-cv-wait-key cv))
        (n 0))
    (declare (type (unsigned-byte 64) key) (type (signed-byte 32) n))
    (loop while (or (<= count 0) (< n count)) do
      (let ((w (sched-waiter wait-cv key 2)))
        (declare (type (unsigned-byte 32) w))
        (when (= w thread-max) (return))
        (sched-wake w rc-ok)
        (setq n (+ n 1)))))
  nil)

(defun sync-cv-wait-impl (cpu cv m timed-p ns)
  (declare (type a64 cpu) (type (unsigned-byte 64) cv m) (type (unsigned-byte 8) timed-p) (type (signed-byte 64) ns))
  (let* ((slot *thr-current*)
         (idx (sync-mtx-ensure m))
         (me (sync-me-tag)))
    (declare (type (unsigned-byte 32) slot idx me))
    (when (= idx +sync-mtx-cap+) (return-from sync-cv-wait-impl 0))
    (sync-mtx-clear-stale idx)
    (cond
      ((and (hook-resumed) (= (aref *sync-cv-phase* slot) 1))
       (setf (aref *sync-cv-got* slot) (if (= (hook-woke) rc-ok) 1 0))
       (if (= (aref *sync-mtx-owner* idx) 0)
           (progn
             (setf (aref *sync-mtx-owner* idx) me
                   (aref *sync-mtx-depth* idx) (max 1 (aref *sync-cv-depth* slot))
                   (aref *sync-cv-phase* slot) 0)
             (aref *sync-cv-got* slot))
           (progn
             (setf (aref *sync-cv-phase* slot) 2)
             (sync-mtx-block cpu idx)
             0)))
      ((and (hook-resumed) (= (aref *sync-cv-phase* slot) 2))
       (setf (aref *sync-mtx-depth* idx) (max 1 (aref *sync-cv-depth* slot))
             (aref *sync-cv-phase* slot) 0)
       (aref *sync-cv-got* slot))
      ((and (/= timed-p 0) (< ns 0))
       0)
      ((and (/= timed-p 0) (= ns 0))
       (when (= (aref *sync-mtx-owner* idx) me)
         (let ((d (max 1 (aref *sync-mtx-depth* idx))))
           (declare (type (unsigned-byte 32) d))
           (when (and (/= (aref *sync-mtx-contended* idx) 0)
                      (> (sched-waiters wait-addr (sync-mtx-wait-key idx)) 0))
             (setf (aref *sync-cv-depth* slot) d
                   (aref *sync-cv-got* slot) 0
                   (aref *sync-cv-phase* slot) 2)
             (sync-mtx-release-slot idx)
             (sync-mtx-block cpu idx))))
       0)
      (t
       (let ((d (if (= (aref *sync-mtx-owner* idx) me) (max 1 (aref *sync-mtx-depth* idx)) 1)))
         (declare (type (unsigned-byte 32) d))
         (setf (aref *sync-cv-depth* slot) d
               (aref *sync-cv-got* slot) 0
               (aref *sync-cv-phase* slot) 1)
         (when (= (aref *sync-mtx-owner* idx) me)
           (sync-mtx-release-slot idx))
         (hook-block-resume cpu wait-cv (sync-cv-wait-key cv) (if (= timed-p 0) 0 (ns-usec ns)))
         0)))))

(defhook os-cv-type-init "_ZN2nn2os27InitializeConditionVariableEPNS0_21ConditionVariableTypeE"
  :family os-sync :ret :void :args ((cv :addr))
  (declare (ignore cv))
  nil)

(defhook os-cv-type-fini "_ZN2nn2os25FinalizeConditionVariableEPNS0_21ConditionVariableTypeE"
  :family os-sync :ret :void :args ((cv :addr))
  (declare (ignore cv))
  nil)

(defhook os-cv-type-signal "_ZN2nn2os23SignalConditionVariableEPNS0_21ConditionVariableTypeE"
  :family os-sync :ret :void :args ((cv :addr))
  (sync-cv-wake cv 1))

(defhook os-cv-type-broadcast "_ZN2nn2os26BroadcastConditionVariableEPNS0_21ConditionVariableTypeE"
  :family os-sync :ret :void :args ((cv :addr))
  (sync-cv-wake cv -1))

(defhook os-cv-type-wait "_ZN2nn2os21WaitConditionVariableEPNS0_21ConditionVariableTypeEPNS0_9MutexTypeE"
  :family os-sync :ret :void :args ((cv :addr) (m :addr))
  (sync-cv-wait-impl cpu cv m 0 0)
  nil)

(defhook os-cv-type-timed-wait "_ZN2nn2os26TimedWaitConditionVariableEPNS0_21ConditionVariableTypeEPNS0_9MutexTypeENS_8TimeSpanE"
  :family os-sync :ret :bool :args ((cv :addr) (m :addr) (ns :i64))
  (sync-cv-wait-impl cpu cv m 1 ns))
