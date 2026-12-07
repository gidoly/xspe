;;;; rsxdx12.lisp - RSX -> Direct3D 12 lowering: clears, draws, surfaces and flips through the DX12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :rsxdx12
  (:use :cl :core :lib :isa.rsx :isa.dx12 :isa.dxil :present :isel)
  (:export #:rsxdx12-clear #:rsxdx12-draw #:rsxdx12-flip #:rsxdx12-sync
           #:rsxdx12-forget-uploads #:rsxdx12-status))

(in-package :rsxdx12)

(defun rsxdx12-show-display (p rsx)
  "Copy RSX display buffer from guest memory into DX12 picture and show it."
  (declare (type present p) (type rsx rsx) (ignore p))
  (let* ((b (ldb (byte 3 0) (rsx-flip-buffer rsx)))
         (w (aref (rsx-display-width rsx) b))
         (h (aref (rsx-display-height rsx) b))
         (ea (wrap 32 (+ (rsx-local-base rsx) (aref (rsx-display-offset rsx) b))))
         (pitch (aref (rsx-display-pitch rsx) b)))
    (declare (type u32 b w h ea pitch))
    (when (or (= w 0) (= h 0) (= ea 0) (= pitch 0) (>= b (max 1 (rsx-display-count rsx)))
              (= (present-picture w h) 0))
      (present-show-black)
      (return-from rsxdx12-show-display nil))
    (let ((bpr (max pitch (* w 4)))
          (idx 0))
      (declare (type u32 bpr idx))
      (dotimes (y h)
        (let ((row (wrap 32 (+ ea (* y bpr)))))
          (declare (type u32 row))
          (dotimes (x w)
            (let* ((argb (mem-read 32 (wrap 32 (+ row (* x 4))) :be))
                   (r (ldb (byte 8 16) argb))
                   (g (ldb (byte 8 8) argb))
                   (b (ldb (byte 8 0) argb))
                   (rgba (logior #xFF000000 (ash b 16) (ash g 8) r)))
              (declare (type u32 argb r g b rgba))
              (present-picture-put idx rgba)
              (setq idx (wrap 32 (+ idx 1))))))))
    (present-show)
    nil))

(defun rsxdx12-clear (p rsx)
  (declare (type present p) (type rsx rsx) (ignore p rsx))
  nil)

(defun rsxdx12-draw (p rsx)
  (declare (type present p) (type rsx rsx) (ignore p rsx))
  nil)

(defun rsxdx12-flip (p rsx)
  (declare (type present p) (type rsx rsx))
  (rsxdx12-show-display p rsx)
  nil)

(defun rsxdx12-sync (p rsx)
  (declare (type present p) (type rsx rsx) (ignore p rsx))
  (present-wait)
  nil)

(defun rsxdx12-forget-uploads ()
  (texcache-reset)
  (progs-reset)
  nil)

(defun rsxdx12-status ()
  (say-on 0 " frames " (udec (pr-frames *present*))
          " draws " (udec (pr-draws *present*))
          " skipped " (udec (pr-skipped *present*))
          " uploads " (udec (pr-uploads *present*))
          " modules " (udec (pgc-made *progs*))
          " failed " (udec (pgc-failed *progs*))
          " textures " (udec (tcx-uploads *texcache*)))
  nil)
