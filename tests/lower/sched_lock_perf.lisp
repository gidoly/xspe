;;;; sched_lock_perf.lisp - Track D (#3414) correctness & perf CTest for sched_lock hold reductions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Waiter-tracked host-sched-signal / host-sched-broadcast fast-path (0-waiter O(1) skip +
;;;;      exact targeted signal & multi-waiter broadcast wakeups with zero lost wakes).
;;;;   2. Unlocked sched-host-spawn-unlocked excludes host-sched-start (CreateThread/pthread_create)
;;;;      from sched_lock hold intervals while preserving exact completion and *sched-spawn-pending*.
;;;;   3. Multi-thread contention ring (4 workers x 64 wait/wake handoffs) with zero lost wakes.

(in-package :sched)

(declaim (type (unsigned-byte 32) *slp-mode* *slp-done* *slp-ring-turns* *slp-ring-total*))
(defparameter *slp-mode* 0)
(defparameter *slp-done* 0)
(defparameter *slp-ring-turns* 0)
(defparameter *slp-ring-total* 0)

(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  t)

(defun os-call (slot)
  (declare (type (unsigned-byte 32) slot))
  (cond
    ((= *slp-mode* 1)
     ;; Spawn benchmark worker: increment done counter and exit cleanly.
     (setq *slp-done* (+ *slp-done* 1))
     (setf (aref *thr-state* slot) thread-free))
    ((= *slp-mode* 2)
     ;; 4-thread ring handoff (slots 30..33): wake next slot, block self until woken, repeat.
     (let ((next (if (= slot 33) 30 (+ slot 1))))
       (declare (type (unsigned-byte 32) next))
       (setq *slp-ring-turns* (+ *slp-ring-turns* 1))
       (when (= (aref *thr-state* next) thread-waiting)
         (sched-wake next 0))
       (if (>= *slp-ring-turns* *slp-ring-total*)
           (progn
             ;; Wake everyone in the ring so all 4 workers exit cleanly.
             (dotimes (k 4)
               (let ((s (+ 30 k)))
                 (declare (type (unsigned-byte 32) s))
                 (when (= (aref *thr-state* s) thread-waiting)
                   (sched-wake s 0))))
             (setf (aref *thr-state* slot) thread-free))
           (sched-block slot 12 #x3414 0))))
    (t
     (setf (aref *thr-state* slot) thread-free)))
  0)

(defun slp-fail (code)
  (declare (type (unsigned-byte 32) code))
  (host-write-string "FAIL ")
  (host-write-udec code)
  (host-newline)
  nil)

(defun slp-check (cond-p code)
  (declare (type (unsigned-byte 32) code))
  (unless cond-p (slp-fail code))
  nil)

(defun slp-wait-hosts-clear (first count)
  "Under sched_lock: wait until *thr-host*[first..first+count-1] are all 0."
  (declare (type (unsigned-byte 32) first count))
  (loop
    (let ((alive 0))
      (declare (type (unsigned-byte 32) alive))
      (dotimes (k count)
        (when (/= (aref *thr-host* (+ first k)) 0)
          (setq alive (+ alive 1))))
      (when (= alive 0) (return))
      (sched-lock-wait thread-max 500 +sched-lc-loop+)))
  nil)

(define-entry main "main" ()
  (sched-threads-reset)
  (sched-reset)
  (setq *sched-stop* sched-stop-running *sched-world-stop* 0)

  ;; Disable spin-before-futex so waiting threads deterministically park in host-sched-wait.
  (setf (ccrt-spin-turn-ns *sched-conc-table*) 0)

  ;; 1. Waiter-tracked host-sched-signal / host-sched-broadcast fast-path (0 waiters)
  (sched-lock-enter +sched-lc-loop+)
  (let ((t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0))
    (dotimes (i 50000)
      (host-sched-signal (logand i 255)))
    (dotimes (i 10000)
      (declare (ignorable i))
      (host-sched-broadcast))
    (let ((dt (- (host-sched-usec) t0)))
      (declare (type (unsigned-byte 64) dt))
      ;; With waiter tracking this takes < 1 ms; allow generous 500 ms ceiling for loaded CI hosts.
      (slp-check (< dt 500000) 101)))
  (sched-lock-leave)

  ;; 2. Exact wakeup correctness: 4 parked waiters woken by a single host-sched-broadcast
  (let ((before-futex *sched-conc-futex-sleeps*))
    (declare (type (unsigned-byte 64) before-futex))
    (sched-lock-enter +sched-lc-loop+)
    (dotimes (k 4)
      (let ((s (+ 1 k)))
        (declare (type (unsigned-byte 32) s))
        (setf (aref *thr-state* s) thread-waiting
              (aref *thr-wait* s) 12
              (aref *thr-deadline* s) no-deadline
              (aref *thr-host* s) 1)
        (slp-check (= (host-sched-start s) 0) (+ 200 k))))
    (loop while (< (- *sched-conc-futex-sleeps* before-futex) 4) do
      (sched-lock-wait thread-max 500 +sched-lc-loop+))
    (dotimes (k 4)
      (setf (aref *thr-state* (+ 1 k)) thread-zombie))
    (sched-lock-broadcast)
    (slp-wait-hosts-clear 1 4)
    (sched-lock-leave))

  ;; 3. Targeted signal correctness: signaling slot 5 wakes slot 5 while slot 6 stays parked
  (let ((before-futex *sched-conc-futex-sleeps*))
    (declare (type (unsigned-byte 64) before-futex))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 5) thread-waiting (aref *thr-wait* 5) 12 (aref *thr-deadline* 5) no-deadline (aref *thr-host* 5) 1)
    (setf (aref *thr-state* 6) thread-waiting (aref *thr-wait* 6) 12 (aref *thr-deadline* 6) no-deadline (aref *thr-host* 6) 1)
    (slp-check (= (host-sched-start 5) 0) 301)
    (slp-check (= (host-sched-start 6) 0) 302)
    (loop while (< (- *sched-conc-futex-sleeps* before-futex) 2) do
      (sched-lock-wait thread-max 500 +sched-lc-loop+))
    (setf (aref *thr-state* 5) thread-zombie)
    (sched-lock-signal 5)
    (slp-wait-hosts-clear 5 1)
    ;; Slot 6 must still be parked and alive.
    (slp-check (= (aref *thr-host* 6) 1) 303)
    (setf (aref *thr-state* 6) thread-zombie)
    (sched-lock-signal 6)
    (slp-wait-hosts-clear 6 1)
    (sched-lock-leave))

  ;; 4. Unlocked sched-host-spawn-unlocked vs lock-held sched-host-spawn under sched_lock profiling
  (setq *slp-mode* 1 *slp-done* 0)
  (let ((unlocked-calls 0) (unlocked-hold 0) (unlocked-max 0)
        (locked-calls 0) (locked-hold 0) (locked-max 0))
    (declare (type (unsigned-byte 64) unlocked-calls unlocked-hold unlocked-max
                   locked-calls locked-hold locked-max))
    ;; 4a. Unlocked spawn of 8 threads (slots 10..17)
    (sched-lock-prof-reset)
    (sched-lock-prof-set 1)
    (sched-lock-enter +sched-lc-loop+)
    (dotimes (k 8)
      (let ((s (+ 10 k)))
        (declare (type (unsigned-byte 32) s))
        (setf (aref *thr-state* s) thread-ready
              (aref *thr-host* s) 0)))
    (sched-spawn-arm)
    (sched-host-spawn-unlocked +sched-lc-loop+)
    (sched-lock-leave)
    (setq unlocked-calls (aref *sched-lock-calls* +sched-lc-loop+)
          unlocked-hold (aref *sched-lock-hold-us* +sched-lc-loop+)
          unlocked-max (aref *sched-lock-max-us* +sched-lc-loop+))
    (sched-lock-prof-set 0)
    (sched-lock-enter +sched-lc-loop+)
    (slp-wait-hosts-clear 10 8)
    (slp-check (= *slp-done* 8) 401)
    (slp-check (= *sched-spawn-pending* 0) 402)
    ;; Released & re-acquired sched_lock around each of the 8 spawns -> >= 9 intervals
    (slp-check (>= unlocked-calls 9) 403)
    (sched-lock-leave)

    ;; 4b. Lock-held spawn of 8 threads (slots 20..27) for direct comparison
    (sched-lock-prof-reset)
    (sched-lock-prof-set 1)
    (sched-lock-enter +sched-lc-loop+)
    (dotimes (k 8)
      (let ((s (+ 20 k)))
        (declare (type (unsigned-byte 32) s))
        (setf (aref *thr-state* s) thread-ready
              (aref *thr-host* s) 0)))
    (sched-spawn-arm)
    (sched-host-spawn)
    (sched-lock-leave)
    (setq locked-calls (aref *sched-lock-calls* +sched-lc-loop+)
          locked-hold (aref *sched-lock-hold-us* +sched-lc-loop+)
          locked-max (aref *sched-lock-max-us* +sched-lc-loop+))
    (sched-lock-prof-set 0)
    (sched-lock-enter +sched-lc-loop+)
    (slp-wait-hosts-clear 20 8)
    (slp-check (= *slp-done* 16) 404)
    (slp-check (= locked-calls 1) 405)
    (sched-lock-leave)

    ;; Unlocked spawn must hold sched_lock strictly less than lock-held spawn (when lock-held >= 50 us).
    (when (>= locked-hold 50)
      (slp-check (< unlocked-hold locked-hold) 406))
    (when (>= locked-max 50)
      (slp-check (< unlocked-max locked-max) 407)))

  ;; 5. Multi-thread contention ring: 4 workers x 64 handoffs = 256 turns
  (setq *slp-mode* 2 *slp-ring-turns* 0 *slp-ring-total* 256)
  (sched-lock-prof-reset)
  (sched-lock-prof-set 1)
  (sched-lock-enter +sched-lc-loop+)
  (dotimes (k 4)
    (let ((s (+ 30 k)))
      (declare (type (unsigned-byte 32) s))
      (setf (aref *thr-state* s) thread-ready
            (aref *thr-host* s) 0)))
  (sched-spawn-arm)
  (sched-host-spawn-unlocked +sched-lc-loop+)
  (slp-wait-hosts-clear 30 4)
  (sched-lock-leave)
  (sched-lock-prof-set 0)
  (slp-check (>= *slp-ring-turns* 256) 501)
  (slp-check (>= (aref *sched-lock-calls* +sched-lc-thread+) 256) 502)

  ;; 6. Deferred wake-on-unlock: duplicate signal coalescing + signal-then-unlock + signal-then-wait without unlock
  (let ((before-futex *sched-conc-futex-sleeps*))
    (declare (type (unsigned-byte 64) before-futex))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 7) thread-waiting
          (aref *thr-wait* 7) 12
          (aref *thr-deadline* 7) no-deadline
          (aref *thr-host* 7) 1
          (aref *thr-state* 8) thread-waiting
          (aref *thr-wait* 8) 12
          (aref *thr-deadline* 8) no-deadline
          (aref *thr-host* 8) 1)
    (slp-check (= (host-sched-start 7) 0) 601)
    (slp-check (= (host-sched-start 8) 0) 602)
    (loop while (< (- *sched-conc-futex-sleeps* before-futex) 2) do
      (sched-lock-wait thread-max 500 +sched-lc-loop+))
    ;; 6a. Duplicate signal coalescing + signal-then-unlock wakes slot 7 cleanly
    (setf (aref *thr-state* 7) thread-zombie)
    (dotimes (i 256)
      (declare (ignorable i))
      (host-sched-signal 7))
    (sched-lock-leave)
    (sched-lock-enter +sched-lc-loop+)
    (slp-wait-hosts-clear 7 1)
    (slp-check (= (aref *thr-host* 8) 1) 603)
    ;; 6b. Signal-then-wait without unlock wakes slot 8 with zero deadlock
    (setf (aref *thr-state* 8) thread-zombie)
    (host-sched-signal 8)
    (slp-wait-hosts-clear 8 1)
    (sched-lock-leave))

  (host-write-string "lower_sched_lock_perf: PASS")
  (host-newline)
  nil)

#-ctil (main)
