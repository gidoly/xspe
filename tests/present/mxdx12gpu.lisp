;;;; mxdx12gpu.lisp - live RTX 4090 D3D12 + DXIL execution of Switch/Maxwell 3D shaders and CBVs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm53)

(defun mxdx12-print-status (label v)
  (declare (type (unsigned-byte 64) v))
  (host-write-string label)
  (host-write-dec v))

(define-entry main "main" ()
  (mxdx12-setup)
  (let ((rc (present:present-open 64 64 2)))
    (declare (type (signed-byte 32) rc))
    (when (< rc 0)
      (host-write-string "FAIL: present-open") (host-newline)
      (return-from main 1))
    (progn
      ;; 1. Clear target to opaque black (0.0, 0.0, 0.0, 1.0) matching D3D12 optimized clear value -> #x000000FF
      (mxm (mxi set-color-clear-value 0) 0)
      (mxm (mxi set-color-clear-value 1) 0)
      (mxm (mxi set-color-clear-value 2) 0)
      (mxm (mxi set-color-clear-value 3) (f32-bits 1.0))
      (mxm (mxi clear-surface) #x3C)
      ;; 2. Direct draw left-half triangle (-1,-1) (0,-1) (-1,3): VS b1=(1,1,0,1) * PS b1=(1,0,1,1) -> #xFF0000FF
      (mxdx12-set-programs #xFFFFFFFF 0 #x400)
      (mxdx12-vertices -1.0 -1.0 0.0 -1.0 -1.0 3.0)
      (mxdx12-draw-direct)
      ;; 3. Update PS b1 to (1,1,1,1) and draw dual VertexA+VertexB indexed right strip: VS b0=(0,1,0,1) -> #x00FF00FF
      (mxdx12-put-f32 (+ #x2000000000 #x52004) 1.0)
      (mxdx12-set-programs #x800 #xC00 #x400)
      (mxdx12-vertices 0.6 -1.0 3.0 -1.0 0.6 3.0)
      (mxdx12-draw-indexed)
      (let ((shown (mx-show #x100000 64 64))
            (errs (present:present-debug-errors))
            (left (present:present-pixel 8 32))
            (bg (present:present-pixel 40 32))
            (right (present:present-pixel 58 32)))
        (declare (type (unsigned-byte 32) shown left bg right) (type (signed-byte 32) errs))
        (mxdx12-print-status "show=" shown)
        (mxdx12-print-status " errs=" (if (< errs 0) 999 errs))
        (mxdx12-print-status " drawn=" *mx-dx12-drawn*)
        (mxdx12-print-status " unshaded=" *mx-dx12-unshaded*)
        (host-write-string " left=#x") (host-write-hex left 8)
        (host-write-string " bg=#x") (host-write-hex bg 8)
        (host-write-string " right=#x") (host-write-hex right 8)
        (host-newline)
        (present:present-close)
        (if (and (= shown 1) (= errs 0) (= *mx-dx12-drawn* 2) (= *mx-dx12-unshaded* 0)
                 (= left #xFF0000FF) (= bg #x000000FF) (= right #x00FF00FF))
            0
            1)))))
