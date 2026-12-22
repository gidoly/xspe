;;;; usnap.lisp - backend-neutral in-pass uniform snapshot ring allocator.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Frame-ring transient uniform snapshot offset allocator with configurable
;;;; power-of-two alignment (e.g. 256 B) and per-frame epoch reclamation.
;;;; Lets any graphics backend snapshot mid-pass uniform updates into a
;;;; dynamic-offset slab without breaking active render passes or overwriting
;;;; unretired GPU epochs.

(in-package :core)

(defmacro +gfx-usnap-max-frames+ () 8)
(defmacro +gfx-usnap-default-cap+ () 4194304)
(defmacro +gfx-usnap-default-align+ () 256)

(defstruct (gfx-usnap-ring (:conc-name gxu-))
  (capacity 4194304 :type (unsigned-byte 64))
  (align 256 :type (unsigned-byte 64))
  (head 0 :type (unsigned-byte 64))
  (tail 0 :type (unsigned-byte 64))
  (used 0 :type (unsigned-byte 64))
  (cur-epoch 0 :type (unsigned-byte 64))
  (cur-slot -1 :type (signed-byte 32))
  (slot-count 0 :type (unsigned-byte 32))
  (slot-head 0 :type (unsigned-byte 32))
  (slot-tail 0 :type (unsigned-byte 32))
  (slot-epoch (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (slot-start (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (slot-bytes (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (alloc-count 0 :type (unsigned-byte 64))
  (wrap-count 0 :type (unsigned-byte 64))
  (fail-count 0 :type (unsigned-byte 64)))

(declaim (type gfx-usnap-ring *gfx-usnap*))
(defparameter *gfx-usnap* (make-gfx-usnap-ring))

(defun gfx-usnap-next-pow2 (x)
  "Return the smallest power of two >= max(1, X)."
  (declare (type (unsigned-byte 64) x))
  (let ((p 1))
    (declare (type (unsigned-byte 64) p))
    (loop while (< p x) do (setf p (ash p 1)))
    p))

(defun gfx-usnap-align-up (x align)
  "Round X up to the next multiple of power-of-two ALIGN."
  (declare (type (unsigned-byte 64) x align))
  (let ((mask (1- align)))
    (logand (+ x mask) (lognot mask))))

(defun gfx-usnap-init (cap align &optional (r *gfx-usnap*))
  "Initialize ring allocator with byte capacity CAP and alignment ALIGN."
  (declare (type (unsigned-byte 64) cap align)
           (type gfx-usnap-ring r))
  (let* ((a (gfx-usnap-next-pow2 (if (zerop align) 1 align)))
         (mask (1- a))
         (c (logand cap (lognot mask))))
    (setf (gxu-capacity r) c
          (gxu-align r) a
          (gxu-head r) 0
          (gxu-tail r) 0
          (gxu-used r) 0
          (gxu-cur-epoch r) 0
          (gxu-cur-slot r) -1
          (gxu-slot-count r) 0
          (gxu-slot-head r) 0
          (gxu-slot-tail r) 0
          (gxu-alloc-count r) 0
          (gxu-wrap-count r) 0
          (gxu-fail-count r) 0)
    (dotimes (i (+gfx-usnap-max-frames+))
      (setf (aref (gxu-slot-epoch r) i) 0
            (aref (gxu-slot-start r) i) 0
            (aref (gxu-slot-bytes r) i) 0))
    c))

(defun gfx-usnap-begin-frame (epoch &optional (r *gfx-usnap*))
  "Open a new frame slot tagged with EPOCH. Returns slot index (0..7),
or -1 if all frame slots are still unretired (backpressure)."
  (declare (type (unsigned-byte 64) epoch)
           (type gfx-usnap-ring r))
  (when (>= (gxu-slot-count r) (+gfx-usnap-max-frames+))
    (return-from gfx-usnap-begin-frame -1))
  (let ((idx (gxu-slot-tail r)))
    (setf (aref (gxu-slot-epoch r) idx) epoch
          (aref (gxu-slot-start r) idx) (gxu-head r)
          (aref (gxu-slot-bytes r) idx) 0
          (gxu-cur-slot r) idx
          (gxu-cur-epoch r) epoch
          (gxu-slot-tail r) (mod (1+ idx) (+gfx-usnap-max-frames+))
          (gxu-slot-count r) (1+ (gxu-slot-count r)))
    idx))

(defun gfx-usnap-retire (completed-epoch &optional (r *gfx-usnap*))
  "Reclaim all oldest frame slots whose epoch <= COMPLETED-EPOCH.
Returns the number of retired frame slots."
  (declare (type (unsigned-byte 64) completed-epoch)
           (type gfx-usnap-ring r))
  (let ((cap (gxu-capacity r))
        (retired 0))
    (loop while (and (> (gxu-slot-count r) 0)
                     (<= (aref (gxu-slot-epoch r) (gxu-slot-head r)) completed-epoch))
          do (let* ((h (gxu-slot-head r))
                    (b (aref (gxu-slot-bytes r) h)))
               (when (> cap 0)
                 (setf (gxu-tail r) (mod (+ (gxu-tail r) b) cap)))
               (if (<= b (gxu-used r))
                   (decf (gxu-used r) b)
                   (setf (gxu-used r) 0))
               (setf (aref (gxu-slot-epoch r) h) 0
                     (aref (gxu-slot-start r) h) 0
                     (aref (gxu-slot-bytes r) h) 0)
               (when (= (gxu-cur-slot r) h)
                 (setf (gxu-cur-slot r) -1))
               (setf (gxu-slot-head r) (mod (1+ h) (+gfx-usnap-max-frames+))
                     (gxu-slot-count r) (1- (gxu-slot-count r)))
               (incf retired)))
    (when (zerop (gxu-slot-count r))
      (setf (gxu-used r) 0
            (gxu-tail r) (gxu-head r)))
    retired))

(defun gfx-usnap-alloc (bytes &optional (r *gfx-usnap*))
  "Allocate BYTES rounded up to the ring alignment without overwriting unretired
epochs. Returns aligned byte offset in [0, capacity), or -1 if the ring is full
or BYTES exceeds capacity."
  (declare (type (unsigned-byte 64) bytes)
           (type gfx-usnap-ring r))
  (let ((cap (gxu-capacity r))
        (align (gxu-align r)))
    (when (zerop cap)
      (incf (gxu-fail-count r))
      (return-from gfx-usnap-alloc -1))
    (when (zerop bytes)
      (return-from gfx-usnap-alloc (gxu-head r)))
    (let ((sz (gfx-usnap-align-up bytes align)))
      (when (> sz cap)
        (incf (gxu-fail-count r))
        (return-from gfx-usnap-alloc -1))
      ;; When completely empty, snap cursor to 0 so full-capacity allocs fit cleanly.
      (when (zerop (gxu-used r))
        (setf (gxu-head r) 0
              (gxu-tail r) 0))
      (let* ((head (gxu-head r))
             (used (gxu-used r))
             (free (- cap used))
             (tail-space (- cap head))
             (slot (gxu-cur-slot r)))
        (cond
          ;; Fits contiguously before end of ring.
          ((<= sz tail-space)
           (when (> sz free)
             (incf (gxu-fail-count r))
             (return-from gfx-usnap-alloc -1))
           (let ((off head))
             (setf (gxu-head r) (mod (+ head sz) cap)
                   (gxu-used r) (+ used sz))
             (when (>= slot 0)
               (incf (aref (gxu-slot-bytes r) slot) sz))
             (incf (gxu-alloc-count r))
             off))
          ;; Must wrap to offset 0; charge end-of-ring padding so retirement stays exact.
          (t
           (let* ((pad tail-space)
                  (total (+ pad sz)))
             (when (> total free)
               (incf (gxu-fail-count r))
               (return-from gfx-usnap-alloc -1))
             (setf (gxu-head r) (mod sz cap)
                   (gxu-used r) (+ used total))
             (when (>= slot 0)
               (incf (aref (gxu-slot-bytes r) slot) total))
             (incf (gxu-wrap-count r))
             (incf (gxu-alloc-count r))
             0)))))))
