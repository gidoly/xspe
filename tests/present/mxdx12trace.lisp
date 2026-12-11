;;;; mxdx12trace.lisp - eval/reference tests for Switch gpudx12 (DXIL + D3D12 root sig + CBVs + draws).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm53)

(defun run-mxdx12-trace-test ()
  (mxdx12-setup)
  (setq mxdx12:*mx-dx12-drawn* 0
        mxdx12:*mx-dx12-unshaded* 0
        mxdx12:*mx-dx12-tex-made* 0
        mxdx12:*mx-dx12-tex-refused* 0)
  (dotimes (i 10) (setf (aref mxdx12:*mx-dx12-why* i) 0))
  (present::progs-reset)
  (assert (= (present:present-open 64 64 2) 0))
  (let ((p present:*present*))
    ;; Maxwell root signature must replace default root signature
    (assert (/= mxdx12:*mx-dx12-root-sig* 0))
    (assert (= (present:pr-root-sig p) mxdx12:*mx-dx12-root-sig*))
    ;; Clear color + depth/stencil
    (mxm (mxi set-color-clear-value 0) 0)
    (mxm (mxi set-color-clear-value 1) 0)
    (mxm (mxi set-color-clear-value 2) (f32-bits 1.0))
    (mxm (mxi set-color-clear-value 3) (f32-bits 1.0))
    (mxm (mxi set-z-clear-value) (f32-bits 1.0))
    (mxm (mxi clear-surface) #x3F)
    (assert (= *mx-clears* 1))
    ;; Draw 1: direct draw with VS b1 + PS b1
    (mxdx12-set-programs #xFFFFFFFF 0 #x400)
    (mxdx12-vertices -1.0 -1.0 0.0 -1.0 -1.0 3.0)
    (mxdx12-draw-direct)
    (assert (= mxdx12:*mx-dx12-drawn* 1))
    ;; VS b1 (bit 1) and PS b1 (bit 1) must be recorded
    (assert (/= (logand (aref mxdx12:*mx-dx12-mask* 0) 2) 0))
    (assert (/= (logand (aref mxdx12:*mx-dx12-mask* 1) 2) 0))
    ;; Draw 2: cache hit + indexed draw
    (mxdx12-draw-indexed)
    (assert (= mxdx12:*mx-dx12-drawn* 2))
    ;; Draw 3: dual VertexA + VertexB using VS b0
    (mxdx12-set-programs #x800 #xC00 #x400)
    (mxdx12-draw-direct)
    (assert (= mxdx12:*mx-dx12-drawn* 3))
    (assert (/= (logand (aref mxdx12:*mx-dx12-mask* 0) 1) 0))
    ;; Draw 4: invalid shader refused cleanly under reason 2
    (mxdx12-set-programs #xFFFFFFFF #x1000 #x400)
    (mxdx12-draw-direct)
    (assert (= mxdx12:*mx-dx12-drawn* 3))
    (assert (= mxdx12:*mx-dx12-unshaded* 1))
    (assert (= (aref mxdx12:*mx-dx12-why* 2) 1))
    ;; Draw 5: 2D pitch texture + scissor rect
    (mxm (mxi set-scissor-horizontal 0) (logior 8 (ash 28 16)))
    (mxm (mxi set-scissor-vertical 0) (logior 4 (ash 24 16)))
    (mxdx12-set-programs #xFFFFFFFF 0 #x1400)
    (mxdx12-vertices -0.9 0.9 0.2 0.9 -0.9 -0.2)
    (mxdx12-draw-direct)
    (assert (= mxdx12:*mx-dx12-drawn* 4))
    (assert (= mxdx12:*mx-dx12-tex-made* 1))
    (assert (logbitp 0 (mxdx12:mxdu-unit-mask mxdx12:*mx-dx12-units*)))
    ;; Draw 6: depth test + block-linear texture + alpha blend
    (mxm (mxi set-scissor-horizontal 0) (ash 64 16))
    (mxm (mxi set-scissor-vertical 0) (ash 64 16))
    (mxm (mxi set-depth-test) 1)
    (mxm (mxi set-depth-write) 1)
    (mxm (mxi set-depth-func) (mxv :3d set-depth-func v ogl-less))
    (mxm (mxi set-blend 0) 1)
    (mxm (mxi set-blend-color-op) (mxv :3d set-blend-color-op v ogl-func-add))
    (mxm (mxi set-blend-color-source-coeff) (mxv :3d set-blend-color-source-coeff v ogl-src-alpha))
    (mxm (mxi set-blend-color-dest-coeff) (mxv :3d set-blend-color-dest-coeff v ogl-one-minus-src-alpha))
    (mxdx12-set-programs #xFFFFFFFF 0 #x1800)
    (mxdx12-vertices 0.1 0.9 0.95 0.9 0.1 0.1 0.2)
    (mxdx12-draw-direct)
    (assert (= mxdx12:*mx-dx12-drawn* 5))
    (assert (= mxdx12:*mx-dx12-tex-made* 2))
    (assert (= mxdx12:*mx-dx12-tex-refused* 0))
    ;; Present target by guest address
    (assert (= (mx-show #x100000 64 64) 1))
    (assert (= (mx-show 0 64 64) 0))
    (present:present-close)
    (assert (= mxdx12:*mx-dx12-root-sig* 0))
    (format t "PASS: present_mxdx12_trace drawn=~D unshaded=~D clears=~D tex=~D draws=~D~%"
            mxdx12:*mx-dx12-drawn* mxdx12:*mx-dx12-unshaded* *mx-clears* mxdx12:*mx-dx12-tex-made* (present:pr-draws p))))

(run-mxdx12-trace-test)
