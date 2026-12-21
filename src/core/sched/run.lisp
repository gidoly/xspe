;;;; run.lisp - the run loop: the deterministic scheduler on one host thread, or the host mode's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (sched-loop max) runs the process's threads for at most MAX
;;;; instructions in all and returns the number run, with the reason it
;;;; stopped in *SCHED-STOP*. A build with the threads-host switch carries
;;;; both modes, and each run picks one (*SCHED-HOST*: the system's options,
;;;; --deterministic the deterministic one); a build without it has the
;;;; deterministic mode alone (docs/design.md "Build switches"):
;;;;
;;;; deterministic: cooperative, on one host thread.
;;;;
;;;;   * A slice runs one ready thread for up to *SCHED-QUANTUM*
;;;;     instructions; it ends early when the thread blocks, yields, exits,
;;;;     starts or wakes a thread of higher priority, or when the next
;;;;     deadline is due.
;;;;   * The system picks the thread (os-pick): LV2 the best two ready
;;;;     threads in turn, Horizon the best ready thread of each core in turn.
;;;;   * Between slices, waits whose deadline has passed end (os-timeout) and
;;;;     the system's timers fire (os-expire). When no thread is ready the
;;;;     clock jumps to the next deadline; with none, the run stops:
;;;;     SCHED-STOP-DEADLOCK if threads wait, SCHED-STOP-EXIT if none is left.
;;;;   * What runs without a thread (os-busy-p: the PS3's SPUs) runs alone
;;;;     when no thread is ready, counted against MAX, the clock moving with
;;;;     it.
;;;;
;;;; host: each thread is a host thread (host.lisp); this loop keeps the
;;;; platform, the deadlines and the limits.

(in-package :sched)

(defconstant sched-stop-max-steps 0)
(defconstant sched-stop-exception 1)
(defconstant sched-stop-hle-todo 2)       ; a call the system has no body for
(defconstant sched-stop-hle-unknown 3)    ; a call the system does not know
(defconstant sched-stop-syscall-todo 4)
(defconstant sched-stop-syscall-unknown 5)
(defconstant sched-stop-exit 6)           ; the process exited, or every thread did
(defconstant sched-stop-deadlock 7)       ; threads wait for something nothing will do
(defconstant sched-stop-running 255)

(defconstant sched-idle-max 100000)       ; clock jumps in a row without a ready thread

(declaim (type (unsigned-byte 64) *sched-quantum* *sched-ran* *sched-stamp* *sched-until*)
         (type (unsigned-byte 8) *sched-stop*)
         (type (unsigned-byte 32) *sched-last* *sched-idle*))
(defparameter *sched-quantum* 10000)
(defparameter *sched-stop* 0)
(defparameter *sched-ran* 0)             ; instructions run by the current sched-loop
(defparameter *sched-stamp* 0)           ; slices run, the "last run" order
(defparameter *sched-last* thread-max)   ; the slot of the last slice (THREAD-MAX: none)
(defparameter *sched-idle* 0)
;; the slot + 1 of the thread whose own stop ended the run (its fault, a call it made), 0 for a stop of the loop's;
;; on host threads another thread may have run last, so a report reads this and not *thr-current*
(declaim (type (unsigned-byte 32) *sched-stop-slot*))
(defparameter *sched-stop-slot* 0)
;; 1: the host mode's loop runs os-stall-dump in its next turn, after a wait, so the units are seen at work
;; rather than parked between runs
(declaim (type (unsigned-byte 8) *sched-dump*))
(defparameter *sched-dump* 0)
;; a run loop pacing the machine to real time (src/run/pace.lisp) stops each
;; sched-loop at this virtual time: the run returns (SCHED-STOP-MAX-STEPS)
;; once the clock reaches it, and an idle clock jumps no further than it
(defparameter *sched-until* #xFFFFFFFFFFFFFFFF)

(defun sched-stop-thread ()
  "the slot of the thread whose own stop ended the run, else of the thread that ran last"
  (if (= *sched-stop-slot* 0) *thr-current* (- *sched-stop-slot* 1)))

(defun sched-reset ()
  (setq *sched-stop* 0 *sched-stop-slot* 0 *sched-ran* 0 *sched-stamp* 0 *sched-last* thread-max *sched-idle* 0
        *sched-world-stop* 0 *sched-unlocked* 0 *sched-spawn-pending* 1 *thr-ready-dirty* 1)
  (sched-conc-reset))

;;; ---- deadlines ------------------------------------------------------------------------------

(defun sched-expire (now)
  "end the waits due at NOW, then the system's timers"
  (declare (type (unsigned-byte 64) now))
  (when (sched-waiting-bits-any-p)
    (dotimes (word (length *thr-waiting-bits*))
      (let ((bits (aref *thr-waiting-bits* word)))
        (declare (type (unsigned-byte 64) bits))
        (loop while (/= bits 0) do
          (let ((i (+ (* word 64) (ctz 64 bits))))
            (declare (type (unsigned-byte 32) i))
            (setq bits (logand bits (- bits 1)))
            (if (= (aref *thr-state* i) thread-waiting)
                (when (<= (aref *thr-deadline* i) now)
                  (os-timeout i))
                (sched-wait-bit-clear i)))))))
  (os-expire now))

(defun sched-next-deadline ()
  "the earliest deadline of a wait or of the system, or NO-DEADLINE"
  (let ((next (os-next-deadline)))
    (declare (type (unsigned-byte 64) next))
    (when (sched-waiting-bits-any-p)
      (dotimes (word (length *thr-waiting-bits*))
        (let ((bits (aref *thr-waiting-bits* word)))
          (declare (type (unsigned-byte 64) bits))
          (loop while (/= bits 0) do
            (let ((i (+ (* word 64) (ctz 64 bits))))
              (declare (type (unsigned-byte 32) i))
              (setq bits (logand bits (- bits 1)))
              (if (= (aref *thr-state* i) thread-waiting)
                  (setq next (min next (aref *thr-deadline* i)))
                  (sched-wait-bit-clear i)))))))
    next))

;;; ---- a slice -------------------------------------------------------------------------------

(defun sched-budget (max)
  "the instructions the next slice may run: a quantum, at most MAX, and no
   further than the next deadline (the start of its microsecond)"
  (declare (type (unsigned-byte 64) max))
  (let ((n (min *sched-quantum* max))
        (next (sched-next-deadline))
        (now (clock-now)))
    (when (and (/= next no-deadline) (> next now) (<= next (floor #xFFFFFFFFFFFFFFFF *clock-ipus*)))
      (setq n (min n (max 1 (- (* next *clock-ipus*) (clock-steps))))))
    n))

(defun sched-slice (slot budget)
  "run thread SLOT for at most BUDGET instructions -> the number run"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget))
  (let ((n 0) (ran 1))
    (declare (type (unsigned-byte 64) n ran))
    (setq *thr-current* slot *sched-last* slot *sched-switch* 0 *sched-stamp* (+ *sched-stamp* 1))
    (setf (aref *thr-stamp* slot) *sched-stamp*)
    (when (= (aref *thr-fresh* slot) 1)
      (setf (aref *thr-fresh* slot) 0)
      (os-setup slot))
    (loop
      (when (or (>= n budget) (/= *sched-switch* 0) (/= *sched-stop* sched-stop-running)) (return))
      (setq ran 1)
      (if (os-call-p slot)
          (let ((r (os-call slot)))
            (unless (= r 0) (setq *sched-stop* r *sched-stop-slot* (+ slot 1))))
          (progn
            (setq ran (os-step slot (- budget n)))
            (when (os-fault-p slot) (setq *sched-stop* sched-stop-exception *sched-stop-slot* (+ slot 1)))))
      (setq n (+ n ran) *sched-steps* (wrap 64 (+ *sched-steps* ran))))
    n))

;;; ---- the loop -------------------------------------------------------------------------------

(defun sched-loop-sched (max)
  "the deterministic loop"
  (declare (type (unsigned-byte 64) max))
  (setq *sched-stop* sched-stop-running *sched-stop-slot* 0 *sched-ran* 0 *sched-idle* 0)
  (loop
    (when (os-exit-p)
      (sched-kill-all)
      (setq *sched-stop* sched-stop-exit))
    (when (/= *sched-stop* sched-stop-running) (return))
    (when (or (>= *sched-ran* max) (>= (clock-now) *sched-until*))
      (setq *sched-stop* sched-stop-max-steps)
      (return))
    (os-tick)
    (sched-expire (clock-now))
    (let ((slot (os-pick)))
      (declare (type (unsigned-byte 32) slot))
      (cond
        ((< slot thread-max)
         (setq *sched-idle* 0)
         (let* ((m (os-slice-begin)) (n (sched-slice slot (sched-budget (- max *sched-ran*)))))
           (setq *sched-ran* (+ *sched-ran* n))
           (os-slice-done slot n m)))
        ((os-busy-p)
         ;; only what runs without a thread: it counts against MAX, and time passes with it
         (setq *sched-idle* 0)
         (let ((n (os-idle-run)))
           (setq *sched-ran* (+ *sched-ran* n))
           (clock-skip (max 1 (floor n *clock-ipus*)))))
        (t
         (let ((next (sched-next-deadline)))
           (setq *sched-idle* (+ *sched-idle* 1))
           (cond ((and (/= next no-deadline) (< *sched-idle* sched-idle-max))
                  (clock-advance-to (min next *sched-until*)))
                 ((sched-waiting-p) (setq *sched-stop* sched-stop-deadlock))
                 (t (setq *sched-stop* sched-stop-exit)))))))))

(defun sched-loop (max)
  "run the process's threads for at most MAX instructions -> the number
   run; *SCHED-STOP* says why it stopped"
  (declare (type (unsigned-byte 64) max))
  (if (sched-host-mode-p)
      (sched-loop-host max)
      (sched-loop-sched max))
  *sched-ran*)
