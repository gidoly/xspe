;;;; mxdx12trace.lisp - eval/reference tests for Switch gpudx12 (DXIL + D3D12 root sig + CBVs + draws).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm53)

(defun run-mxdx12-trace-test ()
  (mxdx12-setup)
  (setq *mx-dx12-drawn* 0
        *mx-dx12-unshaded* 0)
  (dotimes (i 10) (setf (aref *mx-dx12-why* i) 0))
  (present::progs-reset)
  (assert (= (present:present-open 64 64 2) 0))
  (let ((p present:*present*))
    ;; Maxwell root signature must replace default root signature
    (assert (/= *mx-dx12-root-sig* 0))
    (assert (= (present:pr-root-sig p) *mx-dx12-root-sig*))
    ;; Clear to solid blue
    (mxm (mxi set-color-clear-value 0) 0)
    (mxm (mxi set-color-clear-value 1) 0)
    (mxm (mxi set-color-clear-value 2) (f32-bits 1.0))
    (mxm (mxi set-color-clear-value 3) (f32-bits 1.0))
    (mxm (mxi clear-surface) #x3C)
    (assert (= *mx-clears* 1))
    ;; Draw 1: direct draw with VS b1 + PS b1
    (mxdx12-set-programs #xFFFFFFFF 0 #x400)
    (mxdx12-vertices -1.0 -1.0 0.0 -1.0 -1.0 3.0)
    (mxdx12-draw-direct)
    (assert (= *mx-dx12-drawn* 1))
    ;; VS b1 (bit 1) and PS b1 (bit 1) must be recorded
    (assert (/= (logand (aref *mx-dx12-mask* 0) 2) 0))
    (assert (/= (logand (aref *mx-dx12-mask* 1) 2) 0))
    ;; Draw 2: cache hit + indexed draw
    (mxdx12-draw-indexed)
    (assert (= *mx-dx12-drawn* 2))
    ;; Draw 3: dual VertexA + VertexB using VS b0
    (mxdx12-set-programs #x800 #xC00 #x400)
    (mxdx12-draw-direct)
    (assert (= *mx-dx12-drawn* 3))
    (assert (/= (logand (aref *mx-dx12-mask* 0) 1) 0))
    ;; Draw 4: invalid shader refused cleanly under reason 2
    (mxdx12-set-programs #xFFFFFFFF #x1000 #x400)
    (mxdx12-draw-direct)
    (assert (= *mx-dx12-drawn* 3))
    (assert (= *mx-dx12-unshaded* 1))
    (assert (= (aref *mx-dx12-why* 2) 1))
    ;; Present target by guest address
    (assert (= (mx-show #x100000 64 64) 1))
    (assert (= (mx-show 0 64 64) 0))
    (present:present-close)
    (assert (= *mx-dx12-root-sig* 0))
    (format t "PASS: present_mxdx12_trace drawn=~D unshaded=~D clears=~D draws=~D~%"
            *mx-dx12-drawn* *mx-dx12-unshaded* *mx-clears* (present:pr-draws p))))

(run-mxdx12-trace-test)
