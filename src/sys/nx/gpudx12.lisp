;;;; gpudx12.lisp - Switch 3D engine events routed to the Maxwell Direct3D 12 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Thin machine glue binding SM53/Maxwell engine and Horizon display callbacks
;;;; (MX-WROTE, MX-BEFORE-READ, MX-FLUSH-TARGETS, MX-EVENT, MX-SHOW)
;;;; to src/isel/mxdx12.lisp (package MXDX12) and src/present/dx12*.lisp.

(in-package :dev.gpu.nvgpu)

(defun mx-wrote (gva bytes)
  "guest GPU memory write notification (texture and render-target cache invalidation)"
  (declare (type (unsigned-byte 64) gva bytes))
  (present::texcache-wrote gva bytes)
  (mxdx12:mx-dx12-wrote gva bytes)
  nil)

(defun mx-before-read (gva bytes)
  "hook before GPU or CPU reads guest memory at [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes))
  (mxdx12:mx-dx12-before-read gva bytes) nil)

(defun mx-flush-targets ()
  "write back dirty render targets and flush pending DX12 presenter work"
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0)) (mxdx12:mx-dx12-flush-targets p)))
  nil)

(defun mx-event (ch kind)
  "handle Maxwell clear/draw events from puller/draw.lisp on the DX12 presenter"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0))
      (case kind
        (#.+mx-event-clear+ (mxdx12:mx-dx12-clear p ch))
        (#.+mx-event-draw+ (mxdx12:mx-dx12-draw p ch)))))
  nil)

(defun mx-present-image (p img)
  (declare (type present:present p) (type (unsigned-byte 32) img))
  (if (/= img 0) (progn (present:present-frame-end p img) 1) (progn (present:present-show-black) 0)))

(defun mx-show (gva width height)
  "present the DX12 color target at guest VA GVA (or show black when GVA = 0)"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height) (ignorable width height))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0)) (return-from mx-show 0))
    (if (= gva 0)
        (mx-present-image p 0)
        (let ((img (mxdx12:mx-dx12-target-at gva)))
          (mx-present-image p (if (/= img 0) img mxdx12:*mx-dx12-last-image*))))))
