;;;; slab.lisp - Epoch-recycled fixed-size staging slab allocator for core:gfx.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Zero-allocation static-subset Lisp staging pool shared across all GPU
;;;; backends (DX12, Vulkan, Metal, raw amdgpu/nvrm/d3dkmt).  Default 512-byte
;;;; alignment satisfies both D3D12_TEXTURE_DATA_PLACEMENT_ALIGNMENT and
;;;; Vulkan optimalBufferCopyOffsetAlignment.

(in-package :core)

(defconstant +gfx-slab-default-size+ (* 64 1024 1024)
  "Default staging slab capacity in bytes (64 MiB).")

(defconstant +gfx-slab-max+ 8
  "Maximum number of staging slabs tracked in the pool.")

(defconstant +gfx-slab-default-align+ 512
  "Default byte alignment for slab sub-allocations (512 bytes).")

(defconstant +gfx-slab-state-free+ 0
  "Slab is idle and available for immediate reuse.")

(defconstant +gfx-slab-state-active+ 1
  "Slab is the current allocation target.")

(defconstant +gfx-slab-state-retired+ 2
  "Slab is full and awaiting completion of its recorded epoch.")

(defstruct (gfx-slab-pool (:conc-name gsp-))
  "Fixed-capacity pool of epoch-recycled staging slabs."
  (slab-size       +gfx-slab-default-size+ :type (unsigned-byte 64))
  (align           +gfx-slab-default-align+ :type (unsigned-byte 64))
  (active-idx      -1 :type (signed-byte 32))
  (last-idx        -1 :type (signed-byte 32))
  (last-off        0 :type (unsigned-byte 64))
  (completed-epoch 0 :type (unsigned-byte 64))
  (states  (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (offsets (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (epochs  (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8))))

(defparameter *gfx-slab-pool* (make-gfx-slab-pool))

(defun gfx-slab-reset ()
  "Reset all slabs in the global staging pool to the free state."
  (let ((pool *gfx-slab-pool*))
    (setf (gsp-active-idx pool) -1
          (gsp-last-idx pool) -1
          (gsp-last-off pool) 0
          (gsp-completed-epoch pool) 0)
    (dotimes (i +gfx-slab-max+)
      (setf (aref (gsp-states pool) i) +gfx-slab-state-free+
            (aref (gsp-offsets pool) i) 0
            (aref (gsp-epochs pool) i) 0)))
  t)

(defun gfx-slab-init (slab-size &optional (align +gfx-slab-default-align+))
  "Initialize the global staging slab pool with SLAB-SIZE byte slabs and ALIGN byte alignment."
  (declare (type (unsigned-byte 64) slab-size align))
  (let ((pool *gfx-slab-pool*)
        (eff-size (if (> slab-size 0) slab-size +gfx-slab-default-size+))
        (eff-align (if (and (> align 0) (= (logand align (1- align)) 0))
                       align
                       +gfx-slab-default-align+)))
    (declare (type (unsigned-byte 64) eff-size eff-align))
    (setf (gsp-slab-size pool) eff-size
          (gsp-align pool) eff-align)
    (gfx-slab-reset)))

(defun gfx-slab-last-idx ()
  "Slab index of the most recent GFX-SLAB-ALLOC call, or -1 on failure."
  (gsp-last-idx *gfx-slab-pool*))

(defun gfx-slab-last-off ()
  "Aligned byte offset within the slab of the most recent GFX-SLAB-ALLOC call."
  (gsp-last-off *gfx-slab-pool*))

(defun gfx-slab-active-count ()
  "Return the number of slabs currently marked active."
  (let ((states (gsp-states *gfx-slab-pool*))
        (n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i +gfx-slab-max+ n)
      (when (= (aref states i) +gfx-slab-state-active+)
        (setq n (1+ n))))))

(defun gfx-slab-in-flight-count ()
  "Return the number of slabs that are active or retired awaiting epoch completion."
  (let ((states (gsp-states *gfx-slab-pool*))
        (n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i +gfx-slab-max+ n)
      (when (/= (aref states i) +gfx-slab-state-free+)
        (setq n (1+ n))))))

(defun gfx-slab-retire (completed-epoch)
  "Mark any non-active slab with last-epoch <= COMPLETED-EPOCH as free.
Returns the number of slabs recycled."
  (declare (type (unsigned-byte 64) completed-epoch))
  (let* ((pool *gfx-slab-pool*)
         (states (gsp-states pool))
         (offsets (gsp-offsets pool))
         (epochs (gsp-epochs pool))
         (freed 0))
    (declare (type (unsigned-byte 32) freed))
    (when (> completed-epoch (gsp-completed-epoch pool))
      (setf (gsp-completed-epoch pool) completed-epoch))
    (dotimes (i +gfx-slab-max+ freed)
      (when (and (= (aref states i) +gfx-slab-state-retired+)
                 (<= (aref epochs i) (gsp-completed-epoch pool)))
        (setf (aref states i) +gfx-slab-state-free+
              (aref offsets i) 0
              (aref epochs i) 0
              freed (1+ freed))))))

(defun gfx-slab-try-fit (cur bytes align limit)
  "Return aligned offset in [0, LIMIT) for BYTES after CUR, or -1 if it does not fit."
  (declare (type (unsigned-byte 64) cur bytes align limit))
  (let ((mask (1- align)))
    (declare (type (unsigned-byte 64) mask))
    (if (> cur (- #xFFFFFFFFFFFFFFFF mask))
        -1
        (let ((aligned (logand (+ cur mask) (lognot mask))))
          (declare (type (unsigned-byte 64) aligned))
          (if (and (<= aligned limit) (<= bytes (- limit aligned)))
              aligned
              -1)))))

(defun gfx-slab-find-free (pool)
  "Return the index of a free or completed retired slab, or -1 if all slabs are in flight."
  (let ((states (gsp-states pool))
        (epochs (gsp-epochs pool))
        (done (gsp-completed-epoch pool)))
    (declare (type (unsigned-byte 64) done))
    (dotimes (i +gfx-slab-max+)
      (when (= (aref states i) +gfx-slab-state-free+)
        (return-from gfx-slab-find-free i)))
    (dotimes (i +gfx-slab-max+ -1)
      (when (and (= (aref states i) +gfx-slab-state-retired+)
                 (<= (aref epochs i) done))
        (setf (aref states i) +gfx-slab-state-free+
              (aref (gsp-offsets pool) i) 0
              (aref epochs i) 0)
        (return-from gfx-slab-find-free i)))))

(defun gfx-slab-alloc (bytes epoch)
  "Allocate BYTES tagged with submission EPOCH from the staging slab pool.
On success, stores slab index and aligned offset in GFX-SLAB-LAST-IDX /
GFX-SLAB-LAST-OFF and returns T. On failure (invalid size or all slabs in
flight), sets last-idx to -1, last-off to 0, and returns NIL."
  (declare (type (unsigned-byte 64) bytes epoch))
  (let* ((pool *gfx-slab-pool*)
         (slab-size (gsp-slab-size pool))
         (align (gsp-align pool))
         (states (gsp-states pool))
         (offsets (gsp-offsets pool))
         (epochs (gsp-epochs pool))
         (cur-idx (gsp-active-idx pool)))
    (declare (type (unsigned-byte 64) slab-size align)
             (type (signed-byte 32) cur-idx))
    (when (or (= bytes 0) (> bytes slab-size))
      (setf (gsp-last-idx pool) -1
            (gsp-last-off pool) 0)
      (return-from gfx-slab-alloc nil))
    (when (>= cur-idx 0)
      (let ((fit (gfx-slab-try-fit (aref offsets cur-idx) bytes align slab-size)))
        (declare (type (signed-byte 64) fit))
        (when (>= fit 0)
          (let ((off (the (unsigned-byte 64) fit)))
            (declare (type (unsigned-byte 64) off))
            (setf (aref offsets cur-idx) (+ off bytes))
            (when (> epoch (aref epochs cur-idx))
              (setf (aref epochs cur-idx) epoch))
            (setf (gsp-last-idx pool) cur-idx
                  (gsp-last-off pool) off)
            (return-from gfx-slab-alloc t)))))
    (let ((next-idx (gfx-slab-find-free pool)))
      (declare (type (signed-byte 32) next-idx))
      (when (< next-idx 0)
        (setf (gsp-last-idx pool) -1
              (gsp-last-off pool) 0)
        (return-from gfx-slab-alloc nil))
      (when (>= cur-idx 0)
        (setf (aref states cur-idx) +gfx-slab-state-retired+))
      (setf (aref states next-idx) +gfx-slab-state-active+
            (aref offsets next-idx) bytes
            (aref epochs next-idx) epoch
            (gsp-active-idx pool) next-idx
            (gsp-last-idx pool) next-idx
            (gsp-last-off pool) 0)
      t)))
