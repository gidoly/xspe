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

(defun sched-wait-bit-set (slot)
  "Record SLOT in the conservative waiting-thread bitmask."
  (declare (type (unsigned-byte 32) slot))
  (let ((word (ash slot -6)))
    (declare (type (unsigned-byte 32) word))
    (setf (aref *thr-waiting-bits* word) (bitset-set (aref *thr-waiting-bits* word) (logand slot 63))))
  nil)

(defun sched-wait-bit-clear (slot)
  "Clear SLOT from the conservative waiting-thread bitmask."
  (declare (type (unsigned-byte 32) slot))
  (let ((word (ash slot -6)))
    (declare (type (unsigned-byte 32) word))
    (setf (aref *thr-waiting-bits* word) (bitset-clear (aref *thr-waiting-bits* word) (logand slot 63))))
  nil)

(defun sched-waiting-bits-any-p ()
  "T when any word of *THR-WAITING-BITS* is non-zero."
  (/= (logior (aref *thr-waiting-bits* 0) (aref *thr-waiting-bits* 1)
              (aref *thr-waiting-bits* 2) (aref *thr-waiting-bits* 3))
      0))

(defun sched-wait-bucket (kind obj)
  "Hash wait KIND and object OBJ to a bucket index in 0..63."
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (logand (logxor kind
                  (logand obj 63)
                  (logand (ash obj -6) 63)
                  (logand (ash obj -12) 63))
          63))

(defun sched-wait-bucket-set (slot kind obj)
  "Record SLOT in the wait-object hash bucket for (KIND, OBJ)."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (let* ((bucket (sched-wait-bucket kind obj))
         (idx (+ (ash bucket 2) (ash slot -6)))
         (old (aref *thr-wait-buckets* idx))
         (new (bitset-set old (logand slot 63))))
    (declare (type (unsigned-byte 32) bucket idx) (type (unsigned-byte 64) old new))
    (when (/= new old)
      (setf (aref *thr-wait-buckets* idx) new)
      (host-sched-wait-bucket-add bucket 1)))
  nil)

(defun sched-wait-bucket-clear (slot kind obj)
  "Clear SLOT from the wait-object hash bucket for (KIND, OBJ)."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (let* ((bucket (sched-wait-bucket kind obj))
         (idx (+ (ash bucket 2) (ash slot -6)))
         (old (aref *thr-wait-buckets* idx))
         (new (bitset-clear old (logand slot 63))))
    (declare (type (unsigned-byte 32) bucket idx) (type (unsigned-byte 64) old new))
    (when (/= new old)
      (setf (aref *thr-wait-buckets* idx) new)
      (host-sched-wait-bucket-add bucket -1)))
  nil)

(defun sched-ready-bit-set (slot)
  "Record SLOT in the conservative ready-thread bitmask."
  (declare (type (unsigned-byte 32) slot))
  (let ((word (ash slot -6)))
    (declare (type (unsigned-byte 32) word))
    (setf (aref *thr-ready-bits* word) (bitset-set (aref *thr-ready-bits* word) (logand slot 63))))
  nil)

(defun sched-ready-bit-clear (slot)
  "Clear SLOT from the conservative ready-thread bitmask."
  (declare (type (unsigned-byte 32) slot))
  (let ((word (ash slot -6)))
    (declare (type (unsigned-byte 32) word))
    (setf (aref *thr-ready-bits* word) (bitset-clear (aref *thr-ready-bits* word) (logand slot 63))))
  nil)

(defun sched-ready-bits-sync ()
  "Rebuild *THR-READY-BITS* from *THR-STATE* and clear *THR-READY-DIRTY*."
  (dotimes (w (length *thr-ready-bits*))
    (setf (aref *thr-ready-bits* w) 0))
  (dotimes (i thread-max)
    (when (= (aref *thr-state* i) thread-ready)
      (sched-ready-bit-set i)))
  (setq *thr-ready-dirty* 0)
  nil)

(defun sched-mark-bit-set (slot)
  "Record SLOT in the conservative marked-thread bitmask."
  (declare (type (unsigned-byte 32) slot))
  (let ((word (ash slot -6)))
    (declare (type (unsigned-byte 32) word))
    (setf (aref *thr-marked-bits* word) (bitset-set (aref *thr-marked-bits* word) (logand slot 63))))
  nil)

(defun sched-mark-bit-clear (slot)
  "Clear SLOT from the conservative marked-thread bitmask."
  (declare (type (unsigned-byte 32) slot))
  (let ((word (ash slot -6)))
    (declare (type (unsigned-byte 32) word))
    (setf (aref *thr-marked-bits* word) (bitset-clear (aref *thr-marked-bits* word) (logand slot 63))))
  nil)

(defun sched-mark-set (slot)
  "Mark thread SLOT and record it in *THR-MARKED-BITS*."
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *thr-mark* slot) 1)
  (sched-mark-bit-set slot))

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
  (sched-ready-bit-clear slot)
  (sched-wait-bit-set slot)
  (sched-wait-bucket-set slot kind obj)
  (when (= slot *thr-current*) (setq *sched-switch* 1))
  nil)

(defun sched-signal (slot)
  "host mode: the host thread of SLOT looks at its state again; skip self-signal when already awake"
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  (when (and (sched-host-mode-p) (/= slot (host-sched-self)))
    (sched-lock-signal slot))
  nil)

(defun sched-resume (slot)
  "Thread SLOT, waiting, runs again with its registers untouched (a call it
   makes again)"
  (declare (type (unsigned-byte 32) slot))
  (let ((old-kind (aref *thr-wait* slot))
        (old-obj (aref *thr-wobj* slot)))
    (declare (type (unsigned-byte 8) old-kind) (type (unsigned-byte 64) old-obj))
    (when (and (sched-host-mode-p) (> old-kind 0))
      (let ((dt (wrap 64 (- (clock-now) (aref *thr-wait-start* slot)))))
        (declare (type (unsigned-byte 64) dt))
        (sched-conc-observe-wait old-kind (* 1000 (min dt #xFFFFFFFF)) (max 1 (sched-waiters old-kind old-obj)))))
    (setf (aref *thr-state* slot) thread-ready
          (aref *thr-wait* slot) wait-none
          (aref *thr-deadline* slot) no-deadline)
    (sched-wait-bit-clear slot)
    (sched-wait-bucket-clear slot old-kind old-obj))
  (sched-ready-bit-set slot)
  (when (= (aref *thr-host* slot) 0)
    (setq *sched-spawn-pending* 1))
  (sched-signal slot)
  nil)

(defun sched-requeue (slot kind obj)
  "Thread SLOT, waiting, now waits for KIND on OBJ without a deadline,
   keeping its context words (a signalled condition waiter going on to
   take the mutex back)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (let ((old-kind (aref *thr-wait* slot))
        (old-obj (aref *thr-wobj* slot)))
    (declare (type (unsigned-byte 8) old-kind) (type (unsigned-byte 64) old-obj))
    (sched-wait-bucket-clear slot old-kind old-obj))
  (setq *sched-seq* (+ *sched-seq* 1))
  (setf (aref *thr-wait* slot) kind
        (aref *thr-wobj* slot) obj
        (aref *thr-deadline* slot) no-deadline
        (aref *thr-seq* slot) *sched-seq*)
  (sched-wait-bucket-set slot kind obj)
  nil)

(defun sched-wake (slot result)
  "End the wait of thread SLOT with RESULT (the system's result code)."
  (declare (type (unsigned-byte 32) slot result))
  (let ((old-kind (aref *thr-wait* slot))
        (old-obj (aref *thr-wobj* slot)))
    (declare (type (unsigned-byte 8) old-kind) (type (unsigned-byte 64) old-obj))
    (when (and (sched-host-mode-p) (> old-kind 0))
      (let ((dt (wrap 64 (- (clock-now) (aref *thr-wait-start* slot)))))
        (declare (type (unsigned-byte 64) dt))
        (sched-conc-observe-wait old-kind (* 1000 (min dt #xFFFFFFFF)) (max 1 (sched-waiters old-kind old-obj)))))
    (os-set-result slot result)
    (setf (aref *thr-state* slot) thread-ready
          (aref *thr-wait* slot) wait-none
          (aref *thr-deadline* slot) no-deadline)
    (sched-wait-bit-clear slot)
    (sched-wait-bucket-clear slot old-kind old-obj))
  (sched-ready-bit-set slot)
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
  (let ((best thread-max)
        (fifo (if (= protocol 1) 1 0))
        (bucket (sched-wait-bucket kind obj)))
    (declare (type (unsigned-byte 32) best bucket))
    (let ((base (ash bucket 2)))
      (declare (type (unsigned-byte 32) base))
      (dotimes (word 4)
        (let ((idx (+ base word)))
          (declare (type (unsigned-byte 32) idx))
          (do-bits (b (aref *thr-wait-buckets* idx))
            (let ((i (+ (* word 64) b)))
              (declare (type (unsigned-byte 32) i))
              (if (/= (aref *thr-state* i) thread-waiting)
                  (progn
                    (sched-wait-bit-clear i)
                    (setf (aref *thr-wait-buckets* idx)
                          (bitset-clear (aref *thr-wait-buckets* idx) b))
                    (host-sched-wait-bucket-add bucket -1))
                  (if (/= (sched-wait-bucket (aref *thr-wait* i) (aref *thr-wobj* i)) bucket)
                      (progn
                        (setf (aref *thr-wait-buckets* idx)
                              (bitset-clear (aref *thr-wait-buckets* idx) b))
                        (host-sched-wait-bucket-add bucket -1))
                      (when (and (= (aref *thr-wait* i) kind)
                                 (= (aref *thr-wobj* i) obj) (= (aref *thr-mark* i) 0)
                                 (or (= best thread-max) (sched-earlier i best fifo)))
                        (setq best i)))))))))
    ;; Conservatively record returned candidates in *THR-MARKED-BITS* so callers
    ;; that set *THR-MARK* directly (e.g. sys_event_flag_set) are still cleared by
    ;; sched-clear-marks in O(marked) time.
    (when (< best thread-max)
      (sched-mark-bit-set best))
    best))

(defun sched-waiters (kind obj)
  "the number of threads waiting for KIND on OBJ"
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) obj))
  (let* ((n 0)
         (bucket (sched-wait-bucket kind obj))
         (base (ash bucket 2)))
    (declare (type (unsigned-byte 32) n bucket base))
    (dotimes (word 4 n)
      (let ((idx (+ base word)))
        (declare (type (unsigned-byte 32) idx))
        (do-bits (b (aref *thr-wait-buckets* idx))
          (let ((i (+ (* word 64) b)))
            (declare (type (unsigned-byte 32) i))
            (if (/= (aref *thr-state* i) thread-waiting)
                (progn
                  (sched-wait-bit-clear i)
                  (setf (aref *thr-wait-buckets* idx)
                        (bitset-clear (aref *thr-wait-buckets* idx) b))
                  (host-sched-wait-bucket-add bucket -1))
                (if (/= (sched-wait-bucket (aref *thr-wait* i) (aref *thr-wobj* i)) bucket)
                    (progn
                      (setf (aref *thr-wait-buckets* idx)
                            (bitset-clear (aref *thr-wait-buckets* idx) b))
                      (host-sched-wait-bucket-add bucket -1))
                    (when (and (= (aref *thr-wait* i) kind)
                               (= (aref *thr-wobj* i) obj))
                      (setq n (+ n 1)))))))))))

(defun sched-clear-marks ()
  "Clear every marked thread slot recorded in *THR-MARKED-BITS* in O(marked)."
  (dotimes (word (length *thr-marked-bits*))
    (let ((bits (aref *thr-marked-bits* word)))
      (declare (type (unsigned-byte 64) bits))
      (when (/= bits 0)
        (setf (aref *thr-marked-bits* word) 0)
        (do-bits (b bits)
          (setf (aref *thr-mark* (+ (* word 64) b)) 0)))))
  nil)

(defun sched-kill-all ()
  "the process ended: every thread is gone"
  (dotimes (i (length *thr-waiting-bits*))
    (setf (aref *thr-waiting-bits* i) 0
          (aref *thr-ready-bits* i) 0
          (aref *thr-marked-bits* i) 0))
  (dotimes (i (length *thr-wait-buckets*))
    (setf (aref *thr-wait-buckets* i) 0))
  (host-sched-wait-bucket-reset)
  (setq *thr-ready-dirty* 0)
  (dotimes (i thread-max)
    (setf (aref *thr-mark* i) 0)
    (unless (= (aref *thr-state* i) thread-free)
      (setf (aref *thr-state* i) thread-free (aref *thr-wait* i) wait-none)))
  (when (sched-host-mode-p)
    (sched-lock-broadcast))
  nil)

(defun sched-state-loaded ()
  "Rebuild C-side wait-bucket counts from *THR-WAIT-BUCKETS* after loading a saved state."
  (host-sched-wait-bucket-reset)
  (dotimes (bucket 64)
    (let ((cnt 0))
      (declare (type (signed-byte 32) cnt))
      (dotimes (w 4)
        (let ((bits (aref *thr-wait-buckets* (+ (ash bucket 2) w))))
          (declare (type (unsigned-byte 64) bits))
          (when (/= bits 0)
            (do-bits (b bits)
              (declare (ignore b))
              (incf cnt)))))
      (when (> cnt 0)
        (host-sched-wait-bucket-add bucket cnt))))
  nil)

(defun sched-runs-before (a b)
  "T when ready thread A runs before ready thread B: by priority, then the
   one that ran least recently"
  (declare (type (unsigned-byte 32) a b))
  (if (= (aref *thr-prio* a) (aref *thr-prio* b))
      (< (aref *thr-stamp* a) (aref *thr-stamp* b))
      (< (aref *thr-prio* a) (aref *thr-prio* b))))

(defun sched-waiting-p ()
  (do-bitset-words (i *thr-waiting-bits* (length *thr-waiting-bits*) nil)
    (if (= (aref *thr-state* i) thread-waiting)
        (return-from sched-waiting-p t)
        (sched-wait-bit-clear i))))
