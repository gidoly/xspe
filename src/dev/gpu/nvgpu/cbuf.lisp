;;;; cbuf.lisp - the 3D engine's constant buffer bindings: BIND_GROUP_CONSTANT_BUFFER, and the abstract state's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SET_CONSTANT_BUFFER_SELECTOR_A to _C select a buffer (its size, its GPU
;;;; address); LOAD_CONSTANT_BUFFER writes into it (m3d.lisp). Each of the 5
;;;; bind groups (vertex, tessellation control and evaluation, geometry,
;;;; fragment: BIND_GROUP_CONSTANT_BUFFER(s), clb197.h [OPENGPUDOC]) binds
;;;; the selected buffer to its slot SHADER_SLOT (0 to 17) when VALID, or
;;;; frees the slot. The bindings are the channel's own state, as Eden's
;;;; Maxwell3D::ProcessCBBind and ScarletNX's draw state keep them
;;;; ([SCARLETNX] draw_state.c: the stage's bound buffers).
;;;;
;;;;   (mx-cb-reset ch)            no slot bound (a channel's start)
;;;;   (mx-derive-constants ch gfx)  CONSTANT-BUFFER 18 s + k of the abstract
;;;;                               state: group s's slot k (address, size)
;;;;
;;;; The bound: 128 channels x 5 groups x 18 slots, fixed arrays.

(in-package :dev.gpu.nvgpu)

(defconstant +mx-cb-groups+ 5)
(defconstant +mx-cb-slots+ 18)
;; GA10F root-table push constants (0x141 SET_ROOT_TABLE_SELECTOR, 0x142 LOAD_ROOT_TABLE;
;; 8 tables x 256 bytes = 64 u32 words per table, per channel, for 3D and compute engines;
;; Ounce UNVERIFIED on retail hardware, derived from ScarletNX docs/platforms/nx/ounce.md).
(defconstant +mx-root-tables+ 8)
(defconstant +mx-root-words+ 64)
(defconstant +mx-root-stride+ 512)

(declaim (type (simple-array (unsigned-byte 64) (11520)) *mx-cb-addr*)
         (type (simple-array (unsigned-byte 32) (11520)) *mx-cb-size*)
         (type (simple-array (unsigned-byte 8) (128)) *mx-cb-dirty*)
         (type (unsigned-byte 32) *mx-cb-last-ch*)
         (type (simple-array (unsigned-byte 32) (65536)) *mx-root-3d* *mx-root-comp*)
         (type (simple-array (unsigned-byte 32) (128)) *mx-root-tbl-3d* *mx-root-off-3d*
               *mx-root-tbl-comp* *mx-root-off-comp*))
(defparameter *mx-cb-addr* (make-array 11520 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-cb-dirty* (make-array 128 :element-type '(unsigned-byte 8) :initial-element #x1F))
(defparameter *mx-cb-last-ch* #xFFFFFFFF)
(defparameter *mx-cb-size* (make-array 11520 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-root-3d* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-root-comp* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-root-tbl-3d* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-root-off-3d* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-root-tbl-comp* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-root-off-comp* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro mx-cb-at (ch s k) `(+ (* ,ch 90) (* ,s 18) ,k))

(defun mx-root-reset (ch)
  "zero channel CH's 3D and compute root-table push constants and selectors"
  (declare (type (unsigned-byte 32) ch))
  (let ((base (* ch +mx-root-stride+)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i +mx-root-stride+)
      (setf (aref *mx-root-3d* (+ base i)) 0
            (aref *mx-root-comp* (+ base i)) 0)))
  (setf (aref *mx-root-tbl-3d* ch) 0
        (aref *mx-root-off-3d* ch) 0
        (aref *mx-root-tbl-comp* ch) 0
        (aref *mx-root-off-comp* ch) 0)
  nil)

(defun mx-root-select (ch compute-p v)
  "SET_ROOT_TABLE_SELECTOR (0x141): select root table (bits 2:0) and byte offset (bits 15:8) on channel CH"
  (declare (type (unsigned-byte 32) ch compute-p v))
  (let ((tbl (ldb (byte 3 0) v))
        (off (logand (ldb (byte 8 8) v) #xFC)))
    (declare (type (unsigned-byte 32) tbl off))
    (if (= compute-p 0)
        (setf (aref *mx-root-tbl-3d* ch) tbl
              (aref *mx-root-off-3d* ch) off)
        (setf (aref *mx-root-tbl-comp* ch) tbl
              (aref *mx-root-off-comp* ch) off)))
  nil)

(defun mx-root-load (ch compute-p v)
  "LOAD_ROOT_TABLE (0x142): write u32 word V at the selected root table and byte offset, advancing by 4"
  (declare (type (unsigned-byte 32) ch compute-p v))
  (let ((tbl (if (= compute-p 0) (aref *mx-root-tbl-3d* ch) (aref *mx-root-tbl-comp* ch)))
        (off (if (= compute-p 0) (aref *mx-root-off-3d* ch) (aref *mx-root-off-comp* ch))))
    (declare (type (unsigned-byte 32) tbl off))
    (when (and (< tbl +mx-root-tables+) (< off 256))
      (let ((idx (+ (* ch +mx-root-stride+) (* tbl +mx-root-words+) (ash off -2))))
        (declare (type (unsigned-byte 32) idx))
        (if (= compute-p 0)
            (setf (aref *mx-root-3d* idx) v
                  (aref *mx-root-off-3d* ch) (+ off 4))
            (setf (aref *mx-root-comp* idx) v
                  (aref *mx-root-off-comp* ch) (+ off 4))))))
  nil)

(defun mx-root-word (ch compute-p table word)
  "read u32 push-constant WORD (0..63) of root TABLE (0..7) on channel CH (COMPUTE-P: 0=3D, 1=compute)"
  (declare (type (unsigned-byte 32) ch compute-p table word))
  (if (and (< ch +channels+) (< table +mx-root-tables+) (< word +mx-root-words+))
      (let ((idx (+ (* ch +mx-root-stride+) (* table +mx-root-words+) word)))
        (declare (type (unsigned-byte 32) idx))
        (if (= compute-p 0)
            (aref *mx-root-3d* idx)
            (aref *mx-root-comp* idx)))
      0))

(defun mx-cb-reset (ch)
  (declare (type (unsigned-byte 32) ch))
  (dotimes (i 90) (setf (aref *mx-cb-addr* (+ (* ch 90) i)) 0 (aref *mx-cb-size* (+ (* ch 90) i)) 0))
  (setf (aref *mx-cb-dirty* ch) #x1F)
  (when (= ch *mx-cb-last-ch*) (setq *mx-cb-last-ch* #xFFFFFFFF))
  (mx-root-reset ch)
  nil)

(defun mx-cb-bind (ch s v)
  "BIND_GROUP_CONSTANT_BUFFER(S) of channel CH: the selected buffer bound to the slot V names, or the slot freed"
  (declare (type (unsigned-byte 32) ch s v))
  (let ((k (mxf :3d bind-group-constant-buffer shader-slot v)))
    (declare (type (unsigned-byte 32) k))
    (when (< k +mx-cb-slots+)
      (setf (aref *mx-cb-dirty* ch) (logior (aref *mx-cb-dirty* ch) (ash 1 s)))
      (if (mx-is :3d bind-group-constant-buffer valid true v)
          (setf (aref *mx-cb-addr* (mx-cb-at ch s k))
                (logior (ash (mxf :3d set-constant-buffer-selector-b address-upper
                                  (reg-3d ch set-constant-buffer-selector-b))
                             32)
                        (reg-3d ch set-constant-buffer-selector-c))
                (aref *mx-cb-size* (mx-cb-at ch s k))
                (mxf :3d set-constant-buffer-selector-a size (reg-3d ch set-constant-buffer-selector-a)))
          (setf (aref *mx-cb-addr* (mx-cb-at ch s k)) 0 (aref *mx-cb-size* (mx-cb-at ch s k)) 0))))
  nil)

(defmacro define-mx-cb-binds ()
  `(progn
     ,@(loop for s below +mx-cb-groups+
             collect `(defmethod-mx :3d (bind-group-constant-buffer 1 ,s) (ch v i last)
                        (mx-cb-bind ch ,s v)))))
(define-mx-cb-binds)

(mx-model-case
 (:ga10f
  ;; GA10F 3D root-table push constants (0x141 SET_ROOT_TABLE_SELECTOR, 0x142 LOAD_ROOT_TABLE;
  ;; Ounce UNVERIFIED on retail hardware).
  (defmethod-mx :3d set-root-table-selector (ch v i last)
    (mx-root-select ch 0 v))
  (defmethod-mx :3d load-root-table (ch v i last)
    (mx-root-load ch 0 v))))

(defun mx-derive-constants (ch gfx)
  "the abstract state's constant buffers from channel CH's bindings (dirty groups only)"
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (let ((mask (if (= ch *mx-cb-last-ch*) (aref *mx-cb-dirty* ch) #x1F)))
    (declare (type (unsigned-byte 8) mask))
    (when (= mask 0) (return-from mx-derive-constants nil))
    (let ((base (* ch 90)))
      (declare (type (unsigned-byte 32) base))
      (dotimes (s +mx-cb-groups+)
        (when (logbitp s mask)
          (let ((gbase (* s +mx-cb-slots+)))
            (declare (type (unsigned-byte 32) gbase))
            (dotimes (k +mx-cb-slots+)
              (let ((i (+ gbase k)))
                (declare (type (unsigned-byte 32) i))
                (setf (gs constant-buffer i address) (aref *mx-cb-addr* (+ base i))
                      (gs constant-buffer i size) (aref *mx-cb-size* (+ base i))
                      (gs constant-buffer i buffer) 0
                      (gs constant-buffer i offset) 0)))))))
    (setf (aref *mx-cb-dirty* ch) 0
          *mx-cb-last-ch* ch))
  nil)
