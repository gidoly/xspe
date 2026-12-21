;;;; input.lisp - the generic vertex input and constant buffers: a draw's buffers staged from guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine's derivation puts a draw's buffers into the abstract state
;;;; (src/core/gfx/gfx.lisp) by guest address and size: VERTEX-BUFFER b for each
;;;; VERTEX-BINDING in use, CONSTANT-BUFFER i for each that its programs may
;;;; read. PRESENT-STAGE-INPUTS copies their bytes into the frame's upload
;;;; buffer and sets their BUFFER and OFFSET there, as Vulkan binds them
;;;; (vkCmdBindVertexBuffers, a dynamic uniform buffer). It names no GPU: the
;;;; bytes come through (PRESENT-GUEST-PUT at address bytes), which does
;;;; nothing here and which a machine defines again over its own memory (the
;;;; Switch's GPU addresses: src/sys/nx/gpudraw.lisp).
;;;;
;;;;   (present-stage-inputs p gfx) -> the buffers staged; each one that is
;;;;                                not is counted (*PRESENT-INPUT-REFUSED*)
;;;;
;;;; The bound: a vertex buffer or constant buffer of at most
;;;; +PRESENT-INPUT-MOST+ bytes (64 KiB, a constant buffer's most on every
;;;; GPU described, and the most of the guest's vertex data that one draw
;;;; stages; a buffer the derivation gives as larger, as the Switch's
;;;; streams whose limit is the end of memory, is staged for its first 64 KiB
;;;; only and counted); offsets aligned to 256 bytes (Vulkan's
;;;; minUniformBufferOffsetAlignment, at most 256). The upload space is the
;;;; frame's: a buffer for which it has no room is not staged.

(in-package :present)

(defconstant +present-input-most+ #x10000)
(defmacro +present-bufcache-cap+ () 64)
(defmacro +present-bufcache-mask+ () 63)

(declaim (type u32 *present-input-staged* *present-input-refused* *present-input-cut* *present-input-hits*))
(defparameter *present-input-staged* 0) ; buffers staged
(defparameter *present-input-refused* 0); buffers not staged: no room, or the machine gave no bytes
(defparameter *present-input-cut* 0)    ; buffers staged for their first +PRESENT-INPUT-MOST+ bytes only
(defparameter *present-input-hits* 0)   ; staged buffer cache hits (reused within upload epoch)

(defstruct (present-bufcache (:conc-name pbc-))
  (uploads 0 :type u32)
  (last-upload 0 :type u32)
  (active 0 :type u32)
  (valid (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (address (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (bytes (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (offset (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (hits 0 :type u64)
  (misses 0 :type u64)
  (invalidated 0 :type u64)
  (evicts 0 :type u64))

(declaim (type present-bufcache *present-bufcache*))
(defparameter *present-bufcache* (make-present-bufcache))

(defun present-stage-invalidate ()
  "invalidate all cached staged-buffer entries in *PRESENT-BUFCACHE*"
  (let ((bc *present-bufcache*))
    (when (> (pbc-active bc) 0)
      (dotimes (i (+present-bufcache-cap+))
        (setf (aref (pbc-valid bc) i) 0))
      (setf (pbc-active bc) 0)))
  nil)

(defun present-stage-invalidate-range (address bytes)
  "invalidate cached staged-buffer entries overlapping [ADDRESS, ADDRESS + BYTES)"
  (declare (type u64 address bytes))
  (let ((bc *present-bufcache*))
    (when (and (> (pbc-active bc) 0) (> bytes 0))
      (let ((end (if (> bytes (- #xFFFFFFFFFFFFFFFF address))
                     #xFFFFFFFFFFFFFFFF
                     (+ address bytes))))
        (declare (type u64 end))
        (dotimes (i (+present-bufcache-cap+))
          (when (= (aref (pbc-valid bc) i) 1)
            (let* ((ea (aref (pbc-address bc) i))
                   (eb (aref (pbc-bytes bc) i))
                   (ee (if (> (the u64 eb) (- #xFFFFFFFFFFFFFFFF ea))
                           #xFFFFFFFFFFFFFFFF
                           (+ ea (the u64 eb)))))
              (declare (type u64 ea ee) (type u32 eb))
              (when (and (< ea end) (< address ee))
                (setf (aref (pbc-valid bc) i) 0
                      (pbc-active bc) (- (pbc-active bc) 1)
                      (pbc-invalidated bc) (+ (pbc-invalidated bc) 1)))))))))
  nil)

(defvar *present-idx-scratch* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 8) (65536)) *present-idx-scratch*))

(declaim (notinline present-guest-put present-guest-get))
(defun present-guest-put (at address bytes)
  "BYTES of guest memory at ADDRESS into the upload space at AT -> 1, or 0 when no machine gives them (here). A
   machine defines it again over its memory"
  (declare (type u32 at bytes) (type u64 address) (ignorable at address bytes))
  0)

(defun present-guest-get (address bytes)
  "BYTES of guest memory at ADDRESS into *PRESENT-IDX-SCRATCH* at 0 -> 1, or 0 when no machine gives them"
  (declare (type u64 address) (type u32 bytes) (ignorable address bytes))
  0)

(defun present-stage-slot (address bytes)
  "hash slot in [0, 64) for guest range (ADDRESS, BYTES)"
  (declare (type u64 address) (type u32 bytes))
  (logand (logxor (wrap 32 (ash address -6))
                  (wrap 32 (ash address -18))
                  bytes)
          (+present-bufcache-mask+)))

(defun present-stage (p address bytes)
  "BYTES at guest ADDRESS into the upload space -> its offset, or #xFFFFFFFF when not staged.
   Reuses a previously staged upload offset in the same upload epoch when valid and not invalidated."
  (declare (type present p) (type u64 address) (type u32 bytes))
  (let* ((bc *present-bufcache*)
         (up-gen (pr-uploads p))
         (cur-up (pr-upload p)))
    (declare (type u32 up-gen cur-up))
    (when (or (/= (pbc-uploads bc) up-gen) (< cur-up (pbc-last-upload bc)))
      (present-stage-invalidate)
      (setf (pbc-uploads bc) up-gen
            (pbc-last-upload bc) cur-up))
    (let ((base (present-stage-slot address bytes))
          (free #xFFFFFFFF))
      (declare (type u32 base free))
      (when (> (pbc-active bc) 0)
        (dotimes (k 4)
          (let ((s (logand (+ base k) (+present-bufcache-mask+))))
            (declare (type u32 s))
            (if (= (aref (pbc-valid bc) s) 1)
                (when (and (= (aref (pbc-address bc) s) address)
                           (= (aref (pbc-bytes bc) s) bytes)
                           (< (aref (pbc-offset bc) s) cur-up))
                  (setf (pbc-hits bc) (+ (pbc-hits bc) 1)
                        *present-input-hits* (+ *present-input-hits* 1))
                  (return-from present-stage (aref (pbc-offset bc) s)))
                (when (= free #xFFFFFFFF)
                  (setq free s))))))
      (setf (pbc-misses bc) (+ (pbc-misses bc) 1))
      (let ((at (present-upload-block p bytes)))
        (declare (type u32 at))
        (if (or (= at #xFFFFFFFF) (= (present-guest-put at address bytes) 0))
            (progn (setq *present-input-refused* (+ *present-input-refused* 1)) #xFFFFFFFF)
            (let ((slot (if (= free #xFFFFFFFF) base free)))
              (declare (type u32 slot))
              (if (= (aref (pbc-valid bc) slot) 0)
                  (setf (pbc-active bc) (+ (pbc-active bc) 1))
                  (setf (pbc-evicts bc) (+ (pbc-evicts bc) 1)))
              (setf (aref (pbc-valid bc) slot) 1
                    (aref (pbc-address bc) slot) address
                    (aref (pbc-bytes bc) slot) bytes
                    (aref (pbc-offset bc) slot) at
                    (pbc-last-upload bc) (pr-upload p)
                    *present-input-staged* (+ *present-input-staged* 1))
              at))))))

(defun present-upload-block (p bytes)
  "BYTES of the upload space, 256-byte aligned -> their offset, or #xFFFFFFFF when the frame has no room"
  (declare (type present p) (type u32 bytes))
  (present-upload-room p (+ bytes 256))
  (let ((at (logand (+ (pr-upload p) 255) (lognot 255))))
    (declare (type u32 at))
    (if (> (+ at bytes) (pr-upload-size p))
        #xFFFFFFFF
        (progn (setf (pr-upload p) (+ at bytes)) at))))

(defun present-stage-bytes (size)
  "the bytes a buffer of SIZE is staged for: at most +PRESENT-INPUT-MOST+ (counted when cut)"
  (declare (type u64 size))
  (if (> size +present-input-most+)
      (progn (setq *present-input-cut* (+ *present-input-cut* 1)) +present-input-most+)
      size))

(defun present-stage-vertices (p gfx)
  "the vertex buffers of the bindings in use of GFX staged: their BUFFER and OFFSET set -> the number staged"
  (declare (type present p) (type gfx gfx))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (b (gfx-ref gfx vertex-binding count))
      (let ((size (gfx-ref gfx vertex-buffer b size)) (address (gfx-ref gfx vertex-buffer b address)))
        (declare (type u64 size address))
        (setf (gfx-ref gfx vertex-buffer b buffer) 0 (gfx-ref gfx vertex-buffer b offset) 0)
        (unless (or (= size 0) (= address 0))
          (let ((at (present-stage p address (present-stage-bytes size))))
            (declare (type u32 at))
            (unless (= at #xFFFFFFFF)
              (setf (gfx-ref gfx vertex-buffer b buffer) (present-upload-buffer-of p at)
                    (gfx-ref gfx vertex-buffer b offset) (present-upload-local p at))
              (setq n (+ n 1)))))))
    n))

(defun present-stage-inputs (p gfx)
  "the vertex buffers of the bindings in use and the constant buffers of GFX staged: their BUFFER and OFFSET set ->
   the number staged"
  (declare (type present p) (type gfx gfx))
  (let ((n 0))
    (declare (type u32 n))
    (setq n (present-stage-vertices p gfx))
    (dotimes (i 90)
      (let ((size (gfx-ref gfx constant-buffer i size)) (address (gfx-ref gfx constant-buffer i address)))
        (declare (type u32 size) (type u64 address))
        (setf (gfx-ref gfx constant-buffer i buffer) 0 (gfx-ref gfx constant-buffer i offset) 0)
        (unless (or (= size 0) (= address 0))
          (let ((at (present-stage p address (present-stage-bytes size))))
            (declare (type u32 at))
            (unless (= at #xFFFFFFFF)
              (setf (gfx-ref gfx constant-buffer i buffer) (present-upload-buffer-of p at)
                    (gfx-ref gfx constant-buffer i offset) (present-upload-local p at))
              (setq n (+ n 1)))))))
    n))
