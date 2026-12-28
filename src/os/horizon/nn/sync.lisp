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

(defconstant +sync-mtx-cap+ 262144)
(defconstant +sync-mtx-mask+ 262143)
(defconstant +sync-mtx-compact-hi+ 196608) ; 75% load threshold for idle-slot sweep

(declaim (type (simple-array (unsigned-byte 64) (262144)) *sync-mtx-addr*)
         (type (simple-array (unsigned-byte 32) (262144)) *sync-mtx-owner* *sync-mtx-depth* *sync-mtx-hint*)
         (type (simple-array (unsigned-byte 8) (262144)) *sync-mtx-rec* *sync-mtx-contended*)
         (type (simple-array (signed-byte 32) (262144)) *sync-mtx-level*)
         (type (unsigned-byte 32) *sync-mtx-count* *sync-mtx-hi* *sync-mtx-next-compact*)
         (type (unsigned-byte 8) *sync-mtx-full-said* *sync-mtx-reclaimable*))
(defparameter *sync-mtx-addr* (make-array 262144 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sync-mtx-owner* (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sync-mtx-depth* (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sync-mtx-hint* (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sync-mtx-rec* (make-array 262144 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sync-mtx-contended* (make-array 262144 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sync-mtx-level* (make-array 262144 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *sync-mtx-count* 0)
(defparameter *sync-mtx-hi* 0)
(defparameter *sync-mtx-next-compact* 196608)
(defparameter *sync-mtx-full-said* 0)
(defparameter *sync-mtx-reclaimable* 1)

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
  (setq *sync-mtx-count* 0 *sync-mtx-hi* 0 *sync-mtx-next-compact* +sync-mtx-compact-hi+
        *sync-mtx-full-said* 0 *sync-mtx-reclaimable* 1)
  (dotimes (i thread-max)
    (setf (aref *sync-cv-phase* i) 0 (aref *sync-cv-got* i) 0 (aref *sync-cv-depth* i) 0))
  nil)

(defun sync-mtx-wait-key (addr)
  (declare (type (unsigned-byte 64) addr))
  (logior #x4D55540000000000 (ldb (byte 40 0) addr)))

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
      (setf (aref *sync-mtx-owner* idx) 0 (aref *sync-mtx-depth* idx) 0)
      (setq *sync-mtx-reclaimable* 1)))
  nil)

(defun sync-mtx-hash (addr)
  (declare (type (unsigned-byte 64) addr))
  ;; Use the high bits of the wrapped product. Page-aligned objects at
  ;; the same offset otherwise probe the same few slots.
  (ldb (byte 18 46) (wrap 64 (* (ash addr -3) #x9E3779B97F4A7C15))))

(defun sync-mtx-guest-rec (addr)
  "1 when guest nn::os::MutexType at ADDR is statically initialized (state=1) with isRecursive!=0"
  (declare (type (unsigned-byte 64) addr))
  (if (and (vm-mapped addr 2) (= (wr8 addr) 1) (/= (wr8 (+ addr 1)) 0)) 1 0))

(defun sync-mtx-init-slot (slot addr count-p)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) addr) (type (unsigned-byte 8) count-p))
  (setf (aref *sync-mtx-addr* slot) addr (aref *sync-mtx-owner* slot) 0
        (aref *sync-mtx-depth* slot) 0 (aref *sync-mtx-contended* slot) 0
        (aref *sync-mtx-rec* slot) (sync-mtx-guest-rec addr) (aref *sync-mtx-level* slot) 0)
  (setq *sync-mtx-reclaimable* 1)
  (when (/= count-p 0)
    (setq *sync-mtx-count* (+ *sync-mtx-count* 1))
    (when (> *sync-mtx-count* *sync-mtx-hi*)
      (setq *sync-mtx-hi* *sync-mtx-count*)))
  slot)

(defun sync-mtx-delete-slot (idx)
  "Remove slot IDX using Knuth backward-shift deletion so zero tombstones ever accumulate."
  (declare (type (unsigned-byte 32) idx))
  (let* ((del-addr (aref *sync-mtx-addr* idx))
         (hole idx)
         (cur (logand (+ idx 1) +sync-mtx-mask+)))
    (declare (type (unsigned-byte 64) del-addr) (type (unsigned-byte 32) hole cur))
    (when (/= del-addr 0)
      (setf (aref *sync-mtx-hint* (sync-mtx-hash del-addr)) 0)
      (when (> *sync-mtx-count* 0)
        (setq *sync-mtx-count* (- *sync-mtx-count* 1))))
    (setf (aref *sync-mtx-addr* hole) 0 (aref *sync-mtx-owner* hole) 0
          (aref *sync-mtx-depth* hole) 0 (aref *sync-mtx-contended* hole) 0
          (aref *sync-mtx-rec* hole) 0 (aref *sync-mtx-level* hole) 0)
    (loop while (/= cur idx) do
      (let ((a (aref *sync-mtx-addr* cur)))
        (declare (type (unsigned-byte 64) a))
        (when (= a 0) (return))
        (let* ((home (sync-mtx-hash a))
               (d-hole (logand (- hole home) +sync-mtx-mask+))
               (d-cur (logand (- cur home) +sync-mtx-mask+)))
          (declare (type (unsigned-byte 32) home d-hole d-cur))
          (when (< d-hole d-cur)
            (setf (aref *sync-mtx-addr* hole) a
                  (aref *sync-mtx-owner* hole) (aref *sync-mtx-owner* cur)
                  (aref *sync-mtx-depth* hole) (aref *sync-mtx-depth* cur)
                  (aref *sync-mtx-contended* hole) (aref *sync-mtx-contended* cur)
                  (aref *sync-mtx-rec* hole) (aref *sync-mtx-rec* cur)
                  (aref *sync-mtx-level* hole) (aref *sync-mtx-level* cur)
                  (aref *sync-mtx-hint* home) (+ hole 1)
                  (aref *sync-mtx-addr* cur) 0 (aref *sync-mtx-owner* cur) 0
                  (aref *sync-mtx-depth* cur) 0 (aref *sync-mtx-contended* cur) 0
                  (aref *sync-mtx-rec* cur) 0 (aref *sync-mtx-level* cur) 0)
            (setq hole cur)))
        (setq cur (logand (+ cur 1) +sync-mtx-mask+)))))
  nil)

(defun sync-mtx-slot-reclaimable-p (idx allow-rec)
  "1 when slot IDX is an idle, unlocked, zero-waiter mutex eligible for reclamation."
  (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 8) allow-rec))
  (let ((a (aref *sync-mtx-addr* idx)))
    (declare (type (unsigned-byte 64) a))
    (when (= a 0) (return-from sync-mtx-slot-reclaimable-p 0))
    (sync-mtx-clear-stale idx)
    (if (and (= (aref *sync-mtx-owner* idx) 0)
             (= (aref *sync-mtx-level* idx) 0)
             (or (= (aref *sync-mtx-rec* idx) 0)
                 (and (/= allow-rec 0) (/= (sync-mtx-guest-rec a) 0)))
             (or (= (aref *sync-mtx-contended* idx) 0)
                 (= (sched-waiters wait-addr (sync-mtx-wait-key a)) 0)))
        1 0)))

(defun sync-mtx-sweep-idle (allow-rec)
  "Reclaim idle unlocked zero-waiter slots via backward-shift deletion, preserving O(1) linear probing."
  (declare (type (unsigned-byte 8) allow-rec))
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop while (< i +sync-mtx-cap+) do
      (if (/= (sync-mtx-slot-reclaimable-p i allow-rec) 0)
          (sync-mtx-delete-slot i)
          (setq i (+ i 1)))))
  nil)

(defun sync-mtx-compact ()
  "Reclaim idle unlocked mutex slots when load exceeds 75% so probe chains stay short."
  (let ((before *sync-mtx-count*))
    (declare (type (unsigned-byte 32) before))
    (sync-mtx-sweep-idle 0)
    (when (>= *sync-mtx-count* +sync-mtx-compact-hi+)
      (sync-mtx-sweep-idle 1))
    (when (and (>= *sync-mtx-count* +sync-mtx-cap+) (= *sync-mtx-count* before))
      (setq *sync-mtx-reclaimable* 0))
    (setq *sync-mtx-next-compact*
          (max +sync-mtx-compact-hi+ (min +sync-mtx-cap+ (+ *sync-mtx-count* 4096)))))
  nil)

(defun sync-mtx-note-full ()
  "Log the nn::os::Mutex table saturation limit once."
  (when (= *sync-mtx-full-said* 0)
    (setq *sync-mtx-full-said* 1)
    (say 0 "hooks: " (udec +sync-mtx-cap+) " nn::os::Mutex entries are active at once (a limit of xspe, not of the "
         "console): one more is ignored"))
  +sync-mtx-cap+)

(defun sync-mtx-probe-dist (addr)
  "Number of linear-probe steps to locate ADDR (or reach empty slot) from its home bucket (for tests)."
  (declare (type (unsigned-byte 64) addr))
  (when (= addr 0) (return-from sync-mtx-probe-dist 0))
  (let ((h (sync-mtx-hash addr)))
    (declare (type (unsigned-byte 32) h))
    (dotimes (k +sync-mtx-cap+ +sync-mtx-cap+)
      (let ((a (aref *sync-mtx-addr* (logand (+ h k) +sync-mtx-mask+))))
        (declare (type (unsigned-byte 64) a))
        (when (or (= a addr) (= a 0))
          (return-from sync-mtx-probe-dist (+ k 1)))))))

(defun sync-mtx-probe (addr h create)
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) h))
  (dotimes (k +sync-mtx-cap+)
    (let* ((idx (logand (+ h k) +sync-mtx-mask+))
           (a (aref *sync-mtx-addr* idx)))
      (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) a))
      (cond ((= a addr) (return-from sync-mtx-probe idx))
            ((= a 0)
             (unless create (return-from sync-mtx-probe +sync-mtx-cap+))
             (when (>= *sync-mtx-count* *sync-mtx-next-compact*)
               (sync-mtx-compact)
               ;; Re-probe from home after compaction so the linear-probing invariant holds.
               (dotimes (k2 +sync-mtx-cap+)
                 (let* ((idx2 (logand (+ h k2) +sync-mtx-mask+))
                        (a2 (aref *sync-mtx-addr* idx2)))
                   (declare (type (unsigned-byte 32) idx2) (type (unsigned-byte 64) a2))
                   (when (= a2 addr) (return-from sync-mtx-probe idx2))
                   (when (= a2 0) (return-from sync-mtx-probe (sync-mtx-init-slot idx2 addr 1)))))
               (return-from sync-mtx-probe (sync-mtx-note-full)))
             (return-from sync-mtx-probe (sync-mtx-init-slot idx addr 1))))))
  (unless create (return-from sync-mtx-probe +sync-mtx-cap+))
  (when (= *sync-mtx-reclaimable* 0)
    (return-from sync-mtx-probe (sync-mtx-note-full)))
  (sync-mtx-compact)
  (dotimes (k +sync-mtx-cap+ (sync-mtx-note-full))
    (let* ((idx (logand (+ h k) +sync-mtx-mask+))
           (a (aref *sync-mtx-addr* idx)))
      (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) a))
      (when (= a addr) (return idx))
      (when (= a 0) (return (sync-mtx-init-slot idx addr 1))))))

;; Last successful probe per home bucket, slot plus one. Recheck the full
;; address under the same lock as the probe. Collisions, reset, deletion
;; and reuse can leave a stale hint but never grant ownership through it.

(defun sync-mtx-lookup (addr create)
  (declare (type (unsigned-byte 64) addr))
  (when (= addr 0) (return-from sync-mtx-lookup +sync-mtx-cap+))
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
            (aref *sync-mtx-rec* idx) (if (/= is-rec 0) 1 0) (aref *sync-mtx-level* idx) level)
      (setq *sync-mtx-reclaimable* 1)))
  nil)

(defun sync-mtx-block (cpu idx)
  "Both lock contention and condition-variable reacquisition queue here.
   The machine lock protects the hint and the wait as a single operation."
  (declare (type a64 cpu) (type (unsigned-byte 32) idx))
  (setf (aref *sync-mtx-contended* idx) 1)
  (hook-block-resume cpu wait-addr (sync-mtx-wait-key (aref *sync-mtx-addr* idx)) 0))

(defun sync-mtx-release-slot (idx)
  "release one lock hold on slot IDX and hand off to the best waiter if any"
  (declare (type (unsigned-byte 32) idx))
  ;; A set hint may outlive a cancelled wait or a reused slot. Only clear
  ;; it when even marked waiters are absent. Keep it across handoffs.
  (let* ((key (sync-mtx-wait-key (aref *sync-mtx-addr* idx)))
         (w (if (= (aref *sync-mtx-contended* idx) 0)
                thread-max
                (sched-waiter wait-addr key 2))))
    (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) w))
    (if (= w thread-max)
        (progn
          (when (and (/= (aref *sync-mtx-contended* idx) 0)
                     (= (sched-waiters wait-addr key) 0))
            (setf (aref *sync-mtx-contended* idx) 0))
          (setf (aref *sync-mtx-owner* idx) 0 (aref *sync-mtx-depth* idx) 0)
          (setq *sync-mtx-reclaimable* 1))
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
                     (= (sched-waiters wait-addr (sync-mtx-wait-key m)) 0)))
        (setq *sync-mtx-reclaimable* 1)
        (sync-mtx-delete-slot idx))))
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
                      (> (sched-waiters wait-addr (sync-mtx-wait-key m)) 0))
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
