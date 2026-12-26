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

(declaim (type (unsigned-byte 32) *slp-mode* *slp-done* *slp-ring-turns* *slp-ring-total*
               *slp-core-limit* *slp-svc-a* *slp-svc-b* *slp-lo-calls* *slp-hi-done*
               *slp-hi-seen-lo* *slp-timer-done* *slp-poll-calls*
               *slp-last-slot* *slp-run-len* *slp-max-run*))
(defparameter *slp-mode* 0)
(defparameter *slp-done* 0)
(defparameter *slp-ring-turns* 0)
(defparameter *slp-ring-total* 0)
(defparameter *slp-core-limit* 0)
(defparameter *slp-svc-a* 0)
(defparameter *slp-svc-b* 0)
(defparameter *slp-lo-calls* 0)
(defparameter *slp-hi-done* 0)
(defparameter *slp-hi-seen-lo* 0)
(defparameter *slp-timer-done* 0)
(defparameter *slp-poll-calls* 0)
(defparameter *slp-last-slot* 0)
(defparameter *slp-run-len* 0)
(defparameter *slp-max-run* 0)

(defun os-host-core-limit () *slp-core-limit*)

(defun os-timeout (slot)
  (declare (type (unsigned-byte 32) slot))
  (sched-wake slot 0)
  nil)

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
    ((= *slp-mode* 3)
     ;; Oversubscribed 1-core equal-priority non-blocking SVC fairness test (slots 40, 41).
     (if (and (sched-host-core-waiters-p) (= slot *slp-last-slot*))
         (setq *slp-run-len* (+ *slp-run-len* 1))
         (setq *slp-last-slot* slot *slp-run-len* (if (sched-host-core-waiters-p) 1 0)))
     (when (> *slp-run-len* *slp-max-run*)
       (setq *slp-max-run* *slp-run-len*))
     (if (= slot 40)
         (progn
           (setq *slp-svc-a* (+ *slp-svc-a* 1))
           (when (>= *slp-svc-a* 4096)
             (setf (aref *thr-state* slot) thread-free)))
         (progn
           (setq *slp-svc-b* (+ *slp-svc-b* 1))
           (when (>= *slp-svc-b* 4096)
             (setf (aref *thr-state* slot) thread-free)))))
    ((= *slp-mode* 4)
     ;; Higher-priority preemption test (slot 42 prio 40, slot 43 prio 10 on 1 core).
     (if (= slot 42)
         (progn
           (setq *slp-lo-calls* (+ *slp-lo-calls* 1))
           (when (= *slp-lo-calls* 1)
             (sched-wake 43 0))
           ;; Small bounded work per call so OS CV wakeup arrives well before 1 quantum (513 calls).
           (let ((acc 0))
             (declare (type (unsigned-byte 32) acc))
             (dotimes (k 4000)
               (setq acc (logand (+ acc k 1) #xFFFF)))
             (when (= acc #x10000) (setq *slp-lo-calls* 0)))
           (when (>= *slp-lo-calls* 2048)
             (setf (aref *thr-state* slot) thread-free)))
         (progn
           (setq *slp-hi-seen-lo* *slp-lo-calls*
                 *slp-hi-done* 1)
           (setf (aref *thr-state* slot) thread-free))))
    ((= *slp-mode* 5)
     ;; Timed-sleeper wakeup under continuous non-blocking SVC polling (slot 44 polls, slot 45 wakes at deadline).
     (if (= slot 44)
         (progn
           (setq *slp-poll-calls* (+ *slp-poll-calls* 1))
           (when (or (/= *slp-timer-done* 0) (>= *slp-poll-calls* 1000000))
             (setf (aref *thr-state* slot) thread-free)))
         (progn
           (setq *slp-timer-done* 1)
           (setf (aref *thr-state* slot) thread-free))))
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
        (sched-lock-leave)
        (let ((rc (host-sched-start s)))
          (declare (type (signed-byte 32) rc))
          (sched-lock-enter +sched-lc-loop+)
          (slp-check (= rc 0) (+ 200 k)))))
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
    (sched-lock-leave)
    (let ((r5 (host-sched-start 5)) (r6 (host-sched-start 6)))
      (declare (type (signed-byte 32) r5 r6))
      (sched-lock-enter +sched-lc-loop+)
      (slp-check (= r5 0) 301)
      (slp-check (= r6 0) 302))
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
    (sched-lock-leave)
    (let ((r7 (host-sched-start 7)) (r8 (host-sched-start 8)))
      (declare (type (signed-byte 32) r7 r8))
      (sched-lock-enter +sched-lc-loop+)
      (slp-check (= r7 0) 601)
      (slp-check (= r8 0) 602))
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

  ;; 7. Virtual-core keep across non-blocking calls within quantum
  ;; 7a. Pure unit checks on sched-host-core-keep-turn-p & sched-host-core-higher-waiter-p
  (sched-lock-enter +sched-lc-loop+)
  (setq *slp-core-limit* 2 *sched-stop* sched-stop-running *sched-world-stop* 0 *sched-switch* 0)
  (setf (aref *thr-state* 50) thread-ready (aref *thr-prio* 50) 30 (aref *thr-mask* 50) 1
        (aref *thr-state* 51) thread-ready (aref *thr-prio* 51) 30 (aref *thr-mask* 51) 1
        (aref *thr-state* 52) thread-ready (aref *thr-prio* 52) 10 (aref *thr-mask* 52) 1
        (aref *thr-state* 53) thread-ready (aref *thr-prio* 53) 10 (aref *thr-mask* 53) 2)
  ;; Equal-prio waiter parked on core 0: keep when core-insns < q, release when core-insns >= q
  (sched-host-core-parked 51 t)
  (slp-check (sched-host-core-keep-turn-p 50 0 100 100000) 701)
  (slp-check (not (sched-host-core-keep-turn-p 50 0 100000 100000)) 702)
  ;; Explicit yield (*sched-switch* = 1) releases immediately even when core-insns < q
  (setq *sched-switch* 1)
  (slp-check (not (sched-host-core-keep-turn-p 50 0 100 100000)) 703)
  (setq *sched-switch* 0)
  ;; Affinity change removing core 0 releases immediately
  (setf (aref *thr-mask* 50) 2)
  (slp-check (not (sched-host-core-keep-turn-p 50 0 100 100000)) 704)
  (setf (aref *thr-mask* 50) 1)
  ;; Strictly higher-priority waiter on different core (core 1 only) does NOT preempt core 0
  (sched-host-core-parked 53 t)
  (slp-check (sched-host-core-keep-turn-p 50 0 100 100000) 705)
  (sched-host-core-parked 53 nil)
  ;; Strictly higher-priority waiter eligible for core 0 immediately preempts even at core-insns = 0
  (sched-host-core-parked 52 t)
  (slp-check (sched-host-core-higher-waiter-p 50 0 2) 706)
  (slp-check (not (sched-host-core-keep-turn-p 50 0 0 100000)) 707)
  (sched-host-core-parked 52 nil)
  (sched-host-core-parked 51 nil)
  ;; With no waiters parked, core-insns >= q still keeps core
  (slp-check (sched-host-core-keep-turn-p 50 0 100000 100000) 708)
  (setf (aref *thr-state* 50) thread-free (aref *thr-state* 51) thread-free
        (aref *thr-state* 52) thread-free (aref *thr-state* 53) thread-free)
  (sched-lock-leave)

  ;; 7b. Live oversubscribed 1-core equal-priority non-blocking SVC fairness + >= 5x handoff reduction
  (setq *slp-core-limit* 1 *slp-mode* 3 *slp-svc-a* 0 *slp-svc-b* 0
        *slp-last-slot* 0 *slp-run-len* 0 *slp-max-run* 0)
  (let ((before-futex *sched-conc-futex-sleeps*))
    (declare (type (unsigned-byte 64) before-futex))
    (sched-lock-enter +sched-lc-loop+)
    ;; Park both workers first so they contend simultaneously on core 0 from call 1.
    (setf (aref *thr-state* 40) thread-waiting (aref *thr-wait* 40) 12 (aref *thr-deadline* 40) no-deadline
          (aref *thr-prio* 40) 20 (aref *thr-mask* 40) 1 (aref *thr-host* 40) 1
          (aref *thr-state* 41) thread-waiting (aref *thr-wait* 41) 12 (aref *thr-deadline* 41) no-deadline
          (aref *thr-prio* 41) 20 (aref *thr-mask* 41) 1 (aref *thr-host* 41) 1)
    (sched-lock-leave)
    (let ((r40 (host-sched-start 40)) (r41 (host-sched-start 41)))
      (declare (type (signed-byte 32) r40 r41))
      (sched-lock-enter +sched-lc-loop+)
      (slp-check (= r40 0) 709)
      (slp-check (= r41 0) 710))
    (loop while (< (- *sched-conc-futex-sleeps* before-futex) 2) do
      (sched-lock-wait thread-max 500 +sched-lc-loop+))
    (let ((turns-before *sched-core-turn*))
      (declare (type (unsigned-byte 64) turns-before))
      (sched-wake 40 0)
      (sched-wake 41 0)
      (slp-wait-hosts-clear 40 2)
      (let ((core-turns (- *sched-core-turn* turns-before)))
        (declare (type (unsigned-byte 64) core-turns))
        (slp-check (= *slp-svc-a* 4096) 711)
        (slp-check (= *slp-svc-b* 4096) 712)
        ;; Without core-keep, 8192 calls cause >= 8192 core releases; with core-keep, 4 <= core-turns < 256
        ;; and max consecutive burst while peer is parked stays strictly bounded by 1 quantum (<= 514).
        (slp-check (< core-turns 256) 713)
        (slp-check (>= core-turns 4) 714)
        (slp-check (<= *slp-max-run* 514) 715)))
    (sched-lock-leave))

  ;; 7c. Live higher-priority preemption after 1 non-blocking os-call (tighter than 1 quantum = 513 calls)
  (setq *slp-core-limit* 1 *slp-mode* 4 *slp-lo-calls* 0 *slp-hi-done* 0 *slp-hi-seen-lo* 0)
  (let ((before-futex *sched-conc-futex-sleeps*))
    (declare (type (unsigned-byte 64) before-futex))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 43) thread-waiting (aref *thr-wait* 43) 12 (aref *thr-deadline* 43) no-deadline
          (aref *thr-prio* 43) 10 (aref *thr-mask* 43) 1 (aref *thr-host* 43) 1)
    (sched-lock-leave)
    (let ((r43 (host-sched-start 43)))
      (declare (type (signed-byte 32) r43))
      (sched-lock-enter +sched-lc-loop+)
      (slp-check (= r43 0) 721))
    (loop while (< (- *sched-conc-futex-sleeps* before-futex) 1) do
      (sched-lock-wait thread-max 500 +sched-lc-loop+))
    (setf (aref *thr-state* 42) thread-ready (aref *thr-prio* 42) 40 (aref *thr-mask* 42) 1 (aref *thr-host* 42) 0)
    (sched-spawn-arm)
    (sched-host-spawn-unlocked +sched-lc-loop+)
    (slp-wait-hosts-clear 42 2)
    (slp-check (= *slp-hi-done* 1) 722)
    (slp-check (= *slp-lo-calls* 2048) 723)
    (slp-check (< *slp-hi-seen-lo* 512) 724)
    (sched-lock-leave))

  ;; 7d. Live timed-sleeper wakeup under continuous non-blocking SVC polling (zero missed deadlines)
  (setq *slp-core-limit* 1 *slp-mode* 5 *slp-timer-done* 0 *slp-poll-calls* 0)
  (sched-lock-enter +sched-lc-loop+)
  (sched-block 45 12 0 2000)
  (setf (aref *thr-prio* 45) 10 (aref *thr-mask* 45) 1 (aref *thr-host* 45) 1
        (aref *thr-state* 44) thread-ready (aref *thr-prio* 44) 20 (aref *thr-mask* 44) 1 (aref *thr-host* 44) 0)
  (sched-lock-leave)
  (let ((r45 (host-sched-start 45)))
    (declare (type (signed-byte 32) r45))
    (sched-lock-enter +sched-lc-loop+)
    (slp-check (= r45 0) 731))
  (sched-spawn-arm)
  (sched-host-spawn-unlocked +sched-lc-loop+)
  (slp-wait-hosts-clear 44 2)
  (slp-check (= *slp-timer-done* 1) 732)
  (slp-check (< *slp-poll-calls* 1000000) 733)
  (sched-lock-leave)

  ;; 7e. *sched-switch* preserved across sched-host-spawn-unlocked (even when spawned thread runs) & sched-strengthen
  (setq *slp-core-limit* 0 *slp-mode* 1 *slp-done* 0)
  (sched-lock-enter +sched-lc-loop+)
  (setf (aref *thr-state* 46) thread-ready (aref *thr-host* 46) 0)
  (setq *sched-switch* 1)
  (sched-spawn-arm)
  (sched-host-spawn-unlocked +sched-lc-loop+)
  (slp-check (= *sched-switch* 1) 741)
  (setq *sched-switch* 0)
  (slp-wait-hosts-clear 46 1)
  (slp-check (= *slp-done* 1) 742)
  ;; sched-strengthen preserves *sched-switch* set after upgrade and rejects core keep
  (setq *sched-switch* 1)
  (sched-strengthen)
  (slp-check (= *sched-switch* 1) 743)
  (setf (aref *thr-state* 50) thread-ready (aref *thr-mask* 50) 1)
  (slp-check (not (sched-host-core-keep-turn-p 50 0 0 100000)) 744)
  (setf (aref *thr-state* 50) thread-free)
  (setq *sched-switch* 0)
  (sched-lock-leave)

  (host-write-string "lower_sched_lock_perf: PASS")
  (host-newline)
  nil)

;; Test 4b intentionally compares lock-held sched-host-spawn against sched-host-spawn-unlocked.
(lock-allow machine :thread sched-host-spawn :issue 5210)

#-ctil (main)
