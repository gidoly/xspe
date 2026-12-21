;;;; wait.lisp - blocking and waking: the futex form, a check under the lock, then the block.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A call running in thread *THR-CURRENT* checks what it waits for (a
;;;; word of guest memory, an object's state) and, when it must wait, calls
;;;; (sched-block slot kind obj timeout) and returns any value: the system
;;;; stores it where the call returns its result, and the call completes, so
;;;; the thread resumes after it. Whoever ends the wait calls (sched-wake
;;;; slot result), which puts the real result in place (os-set-result) and
;;;; makes the thread ready again.
;;;;
;;;; The check and the block are one step: in the deterministic mode nothing
;;;; else runs between them; in the host mode both happen under the machine
;;;; lock, which every waker holds too, so no wake is lost between them (the
;;;; futex form). The thread sleeps on its host thread only once its call
;;;; has returned and it sees itself waiting (host.lisp).

(in-package :sched)

(defun sched-block (slot kind obj timeout)
  "Thread SLOT waits for KIND on OBJ, for at most TIMEOUT microseconds (0:
   forever). The context words WARG0..2 are cleared; the caller sets them."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj timeout))
  (setq *sched-seq* (+ *sched-seq* 1))
  (setf (aref *thr-state* slot) thread-waiting
        (aref *thr-wait* slot) kind
        (aref *thr-wobj* slot) obj
        (aref *thr-deadline* slot) (clock-deadline timeout)
        (aref *thr-wait-start* slot) (if (sched-host-mode-p) (clock-now) 0)
        (aref *thr-seq* slot) *sched-seq*
        (aref *thr-warg0* slot) 0 (aref *thr-warg1* slot) 0 (aref *thr-warg2* slot) 0)
  (when (= slot *thr-current*) (setq *sched-switch* 1))
  nil)

(defun sched-signal (slot)
  "host mode: the host thread of SLOT looks at its state again"
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  (when (sched-host-mode-p)
    (host-sched-signal slot))
  nil)

(defun sched-resume (slot)
  "Thread SLOT, waiting, runs again with its registers untouched (a call it
   makes again)"
  (declare (type (unsigned-byte 32) slot))
  (when (sched-host-mode-p)
    (let ((kind (aref *thr-wait* slot)) (obj (aref *thr-wobj* slot)))
      (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
      (when (> kind 0)
        (let ((dt (wrap 64 (- (clock-now) (aref *thr-wait-start* slot)))))
          (declare (type (unsigned-byte 64) dt))
          (sched-conc-observe-wait kind (* 1000 (min dt #xFFFFFFFF)) (max 1 (sched-waiters kind obj)))))))
  (setf (aref *thr-state* slot) thread-ready
        (aref *thr-wait* slot) wait-none
        (aref *thr-deadline* slot) no-deadline)
  (when (= (aref *thr-host* slot) 0)
    (setq *sched-spawn-pending* 1))
  (sched-signal slot)
  nil)

(defun sched-requeue (slot kind obj)
  "Thread SLOT, waiting, now waits for KIND on OBJ without a deadline,
   keeping its context words (a signalled condition waiter going on to
   take the mutex back)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (setq *sched-seq* (+ *sched-seq* 1))
  (setf (aref *thr-wait* slot) kind
        (aref *thr-wobj* slot) obj
        (aref *thr-deadline* slot) no-deadline
        (aref *thr-seq* slot) *sched-seq*)
  nil)

(defun sched-wake (slot result)
  "End the wait of thread SLOT with RESULT (the system's result code)."
  (declare (type (unsigned-byte 32) slot result))
  (when (sched-host-mode-p)
    (let ((kind (aref *thr-wait* slot)) (obj (aref *thr-wobj* slot)))
      (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
      (when (> kind 0)
        (let ((dt (wrap 64 (- (clock-now) (aref *thr-wait-start* slot)))))
          (declare (type (unsigned-byte 64) dt))
          (sched-conc-observe-wait kind (* 1000 (min dt #xFFFFFFFF)) (max 1 (sched-waiters kind obj)))))))
  (os-set-result slot result)
  (setf (aref *thr-state* slot) thread-ready
        (aref *thr-wait* slot) wait-none
        (aref *thr-deadline* slot) no-deadline)
  (when (= (aref *thr-host* slot) 0)
    (setq *sched-spawn-pending* 1))
  ;; a woken thread of higher priority preempts the running one
  (when (< (aref *thr-prio* slot) (aref *thr-prio* *thr-current*))
    (setq *sched-switch* 1))
  (sched-signal slot)
  nil)

(defun sched-earlier (a b fifo)
  "T when waiter A is woken before waiter B: by blocking order (FIFO = 1),
   else by priority, then blocking order"
  (declare (type (unsigned-byte 32) a b) (type (unsigned-byte 8) fifo))
  (if (or (= fifo 1) (= (aref *thr-prio* a) (aref *thr-prio* b)))
      (< (aref *thr-seq* a) (aref *thr-seq* b))
      (< (aref *thr-prio* a) (aref *thr-prio* b))))

(defun sched-waiter (kind obj protocol)
  "the thread to wake first among those waiting for KIND on OBJ and not
   marked: in blocking order when PROTOCOL is 1 (LV2's SYS_SYNC_FIFO), else
   by priority, then blocking order; THREAD-MAX when there is none"
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj) (type (unsigned-byte 32) protocol))
  (let ((best thread-max) (fifo (if (= protocol 1) 1 0)))
    (declare (type (unsigned-byte 32) best))
    (dotimes (i thread-max)
      (when (and (= (aref *thr-state* i) thread-waiting) (= (aref *thr-wait* i) kind)
                 (= (aref *thr-wobj* i) obj) (= (aref *thr-mark* i) 0)
                 (or (= best thread-max) (sched-earlier i best fifo)))
        (setq best i)))
    best))

(defun sched-waiters (kind obj)
  "the number of threads waiting for KIND on OBJ"
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i thread-max)
      (when (and (= (aref *thr-state* i) thread-waiting) (= (aref *thr-wait* i) kind)
                 (= (aref *thr-wobj* i) obj))
        (setq n (+ n 1))))
    n))

(defun sched-clear-marks ()
  (dotimes (i thread-max) (setf (aref *thr-mark* i) 0)))

(defun sched-kill-all ()
  "the process ended: every thread is gone"
  (dotimes (i thread-max)
    (unless (= (aref *thr-state* i) thread-free)
      (setf (aref *thr-state* i) thread-free (aref *thr-wait* i) wait-none)))
  (when (sched-host-mode-p)
    (host-sched-broadcast))
  nil)

(defun sched-runs-before (a b)
  "T when ready thread A runs before ready thread B: by priority, then the
   one that ran least recently"
  (declare (type (unsigned-byte 32) a b))
  (if (= (aref *thr-prio* a) (aref *thr-prio* b))
      (< (aref *thr-stamp* a) (aref *thr-stamp* b))
      (< (aref *thr-prio* a) (aref *thr-prio* b))))

(defun sched-waiting-p ()
  (dotimes (i thread-max nil)
    (when (= (aref *thr-state* i) thread-waiting) (return t))))
