;;;; epoch.lisp - per-resource-range submission-epoch hazard tracker.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Backend-neutral fixed-capacity table of tracked guest byte ranges with
;;;; monotonic submission and GPU-completion epochs (u64). Replaces
;;;; conservative global WaitIdle flushes with exact per-range epoch waits
;;;; across fence, timeline-semaphore, event, and seqno backends.

(in-package :core)

(defmacro +gfx-epoch-max-ranges+ () 256)
(defmacro +gfx-epoch-u64-max+ () #xFFFFFFFFFFFFFFFF)

(defstruct (gfx-epoch-tracker (:conc-name gxe-))
  (base (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (size (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (write-epoch (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (read-epoch (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (count 0 :type (unsigned-byte 32))
  (submit-epoch 0 :type (unsigned-byte 64))
  (completed-epoch 0 :type (unsigned-byte 64))
  (overflow-write-epoch 0 :type (unsigned-byte 64))
  (overflow-read-epoch 0 :type (unsigned-byte 64)))

(declaim (type gfx-epoch-tracker *gfx-epoch*))
(defparameter *gfx-epoch* (make-gfx-epoch-tracker))

(defun gfx-epoch-range-end (base size)
  "Compute saturating end offset BASE + SIZE within u64."
  (declare (type (unsigned-byte 64) base size))
  (if (> size (- (+gfx-epoch-u64-max+) base))
      (+gfx-epoch-u64-max+)
      (+ base size)))

(defun gfx-epoch-ranges-overlap-p (b0 e0 b1 e1)
  "Return T when half-open ranges [B0, E0) and [B1, E1) intersect."
  (declare (type (unsigned-byte 64) b0 e0 b1 e1))
  (and (< b0 e1) (< b1 e0)))

(defun gfx-epoch-reset (&optional (tr *gfx-epoch*))
  "Reset all tracked ranges and epoch counters."
  (declare (type gfx-epoch-tracker tr))
  (setf (gxe-count tr) 0
        (gxe-submit-epoch tr) 0
        (gxe-completed-epoch tr) 0
        (gxe-overflow-write-epoch tr) 0
        (gxe-overflow-read-epoch tr) 0)
  tr)

(defun gfx-epoch-count (&optional (tr *gfx-epoch*))
  "Return the number of currently tracked active ranges."
  (declare (type gfx-epoch-tracker tr))
  (gxe-count tr))

(defun gfx-epoch-advance (&optional (tr *gfx-epoch*))
  "Advance and return the next monotonic submission epoch."
  (declare (type gfx-epoch-tracker tr))
  (let ((next (1+ (gxe-submit-epoch tr))))
    (setf (gxe-submit-epoch tr) next)
    next))

(defun gfx-epoch-compact (tr)
  "Remove all tracked entries whose write and read epochs are <= completed-epoch."
  (declare (type gfx-epoch-tracker tr))
  (let ((done (gxe-completed-epoch tr))
        (bases (gxe-base tr))
        (sizes (gxe-size tr))
        (wep (gxe-write-epoch tr))
        (rep (gxe-read-epoch tr))
        (n (gxe-count tr))
        (out 0))
    (declare (type (unsigned-byte 64) done)
             (type (unsigned-byte 32) n out))
    (dotimes (i n)
      (let ((w (aref wep i))
            (r (aref rep i)))
        (when (or (> w done) (> r done))
          (unless (= out i)
            (setf (aref bases out) (aref bases i)
                  (aref sizes out) (aref sizes i)
                  (aref wep out) w
                  (aref rep out) r))
          (incf out))))
    (setf (gxe-count tr) out)
    (when (<= (gxe-overflow-write-epoch tr) done)
      (setf (gxe-overflow-write-epoch tr) 0))
    (when (<= (gxe-overflow-read-epoch tr) done)
      (setf (gxe-overflow-read-epoch tr) 0))
    out))

(defun gfx-epoch-complete (epoch &optional (tr *gfx-epoch*))
  "Mark GPU completion up to EPOCH and retire all completed range entries."
  (declare (type (unsigned-byte 64) epoch)
           (type gfx-epoch-tracker tr))
  (when (> epoch (gxe-completed-epoch tr))
    (setf (gxe-completed-epoch tr) epoch))
  (gfx-epoch-compact tr)
  (gxe-completed-epoch tr))

(defun gfx-epoch-record-access (tr base size epoch write-p)
  "Record a GPU write (when WRITE-P is true) or read on [BASE, BASE+SIZE) at EPOCH.
Reuses exact matches, coalesces identical-epoch overlaps and retired slots, and
falls back conservatively to overflow watermarks when the table is full."
  (declare (type gfx-epoch-tracker tr)
           (type (unsigned-byte 64) base size epoch))
  (when (or (zerop size) (<= epoch (gxe-completed-epoch tr)))
    (return-from gfx-epoch-record-access epoch))
  (let* ((end (gfx-epoch-range-end base size))
         (done (gxe-completed-epoch tr))
         (bases (gxe-base tr))
         (sizes (gxe-size tr))
         (wep (gxe-write-epoch tr))
         (rep (gxe-read-epoch tr))
         (n (gxe-count tr))
         (new-w (if write-p epoch 0))
         (new-r (if write-p 0 epoch)))
    ;; Fast path: exact match or identical-epoch overlap coalesce
    (dotimes (i n)
      (let* ((b (aref bases i))
             (s (aref sizes i))
             (e (gfx-epoch-range-end b s))
             (w (aref wep i))
             (r (aref rep i)))
        (cond
          ;; Exact range match: merge epochs in place.
          ((and (= b base) (= s size))
           (when write-p
             (when (> epoch w) (setf (aref wep i) epoch)))
           (unless write-p
             (when (> epoch r) (setf (aref rep i) epoch)))
           (return-from gfx-epoch-record-access epoch))
          ;; Existing active range fully contained with epochs <= new access:
          ;; absorb into the new range only if it is completely superseded.
          ((and (<= base b) (<= e end)
                (<= w new-w) (<= r new-r))
           (setf (aref bases i) base
                 (aref sizes i) size
                 (aref wep i) (if (> new-w w) new-w w)
                 (aref rep i) (if (> new-r r) new-r r))
           (return-from gfx-epoch-record-access epoch))
          ;; Overlapping range with identical epoch tuple: union without precision loss.
          ((and (gfx-epoch-ranges-overlap-p b e base end)
                (if write-p
                    (and (= w epoch) (<= r done))
                    (and (= r epoch) (<= w done))))
           (let ((ub (if (< base b) base b))
                 (ue (if (> end e) end e)))
             (setf (aref bases i) ub
                   (aref sizes i) (- ue ub))
             (return-from gfx-epoch-record-access epoch))))))
    ;; Need a new slot; compact retired entries if full.
    (when (>= n (+gfx-epoch-max-ranges+))
      (gfx-epoch-compact tr)
      (setf n (gxe-count tr)))
    (cond
      ((< n (+gfx-epoch-max-ranges+))
       (setf (aref bases n) base
             (aref sizes n) size
             (aref wep n) new-w
             (aref rep n) new-r
             (gxe-count tr) (1+ n)))
      (t
       ;; Table still full of unretired distinct ranges: escalate conservatively
       ;; to overflow watermarks so hazard queries never under-report a wait.
       (if write-p
           (when (> epoch (gxe-overflow-write-epoch tr))
             (setf (gxe-overflow-write-epoch tr) epoch))
           (when (> epoch (gxe-overflow-read-epoch tr))
             (setf (gxe-overflow-read-epoch tr) epoch)))))
    epoch))

(defun gfx-epoch-record-write (base size epoch &optional (tr *gfx-epoch*))
  "Record a GPU write on [BASE, BASE+SIZE) scheduled at submission EPOCH."
  (declare (type (unsigned-byte 64) base size epoch)
           (type gfx-epoch-tracker tr))
  (gfx-epoch-record-access tr base size epoch t))

(defun gfx-epoch-record-read (base size epoch &optional (tr *gfx-epoch*))
  "Record a GPU read on [BASE, BASE+SIZE) scheduled at submission EPOCH."
  (declare (type (unsigned-byte 64) base size epoch)
           (type gfx-epoch-tracker tr))
  (gfx-epoch-record-access tr base size epoch nil))

(defun gfx-epoch-wait-needed-for-cpu-read (base size &optional (tr *gfx-epoch*))
  "Return 0 if no overlapping GPU write is pending past completed-epoch,
otherwise return the exact maximum pending write-epoch to wait on."
  (declare (type (unsigned-byte 64) base size)
           (type gfx-epoch-tracker tr))
  (when (zerop size)
    (return-from gfx-epoch-wait-needed-for-cpu-read 0))
  (let* ((end (gfx-epoch-range-end base size))
         (done (gxe-completed-epoch tr))
         (ov (gxe-overflow-write-epoch tr))
         (best (if (> ov done) ov 0))
         (bases (gxe-base tr))
         (sizes (gxe-size tr))
         (wep (gxe-write-epoch tr))
         (n (gxe-count tr)))
    (dotimes (i n)
      (let* ((b (aref bases i))
             (e (gfx-epoch-range-end b (aref sizes i))))
        (when (gfx-epoch-ranges-overlap-p b e base end)
          (let ((w (aref wep i)))
            (when (and (> w done) (> w best))
              (setf best w))))))
    best))

(defun gfx-epoch-wait-needed-for-cpu-write (base size &optional (tr *gfx-epoch*))
  "Return 0 if no overlapping GPU read or write is pending past completed-epoch,
otherwise return the exact maximum pending epoch max(write-epoch, read-epoch)."
  (declare (type (unsigned-byte 64) base size)
           (type gfx-epoch-tracker tr))
  (when (zerop size)
    (return-from gfx-epoch-wait-needed-for-cpu-write 0))
  (let* ((end (gfx-epoch-range-end base size))
         (done (gxe-completed-epoch tr))
         (ow (gxe-overflow-write-epoch tr))
         (or-ep (gxe-overflow-read-epoch tr))
         (ov (if (> ow or-ep) ow or-ep))
         (best (if (> ov done) ov 0))
         (bases (gxe-base tr))
         (sizes (gxe-size tr))
         (wep (gxe-write-epoch tr))
         (rep (gxe-read-epoch tr))
         (n (gxe-count tr)))
    (dotimes (i n)
      (let* ((b (aref bases i))
             (e (gfx-epoch-range-end b (aref sizes i))))
        (when (gfx-epoch-ranges-overlap-p b e base end)
          (let* ((w (aref wep i))
                 (r (aref rep i))
                 (ep (if (> w r) w r)))
            (when (and (> ep done) (> ep best))
              (setf best ep))))))
    best))
