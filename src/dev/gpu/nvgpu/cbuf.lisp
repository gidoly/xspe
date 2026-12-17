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

(declaim (type (simple-array (unsigned-byte 64) (11520)) *mx-cb-addr*)
         (type (simple-array (unsigned-byte 32) (11520)) *mx-cb-size*))
(defparameter *mx-cb-addr* (make-array 11520 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-cb-size* (make-array 11520 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro mx-cb-at (ch s k) `(+ (* ,ch 90) (* ,s 18) ,k))

(defun mx-cb-reset (ch)
  (declare (type (unsigned-byte 32) ch))
  (dotimes (i 90) (setf (aref *mx-cb-addr* (+ (* ch 90) i)) 0 (aref *mx-cb-size* (+ (* ch 90) i)) 0))
  nil)

(defun mx-cb-bind (ch s v)
  "BIND_GROUP_CONSTANT_BUFFER(S) of channel CH: the selected buffer bound to the slot V names, or the slot freed"
  (declare (type (unsigned-byte 32) ch s v))
  (let ((k (mxf :3d bind-group-constant-buffer shader-slot v)))
    (declare (type (unsigned-byte 32) k))
    (when (< k +mx-cb-slots+)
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

(defun mx-derive-constants (ch gfx)
  "the abstract state's constant buffers from channel CH's bindings"
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (dotimes (i 90)
    (setf (gs constant-buffer i address) (aref *mx-cb-addr* (+ (* ch 90) i))
          (gs constant-buffer i size) (aref *mx-cb-size* (+ (* ch 90) i))
          (gs constant-buffer i buffer) 0
          (gs constant-buffer i offset) 0))
  nil)
