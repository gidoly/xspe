;;;; gpugfx.lisp - Switch SM53 3D shader lowering through core:grv onto XSPE_PRESENT_SWRASTER + XSPE_PRESENT_GRV_FP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defmacro define-mx-grv-xl ()
  (if (gethash 'isa.nvsass::sm53 core::*isas*)
      `(progn
         (define-handle-tracker dev.gpu.nvgpu::mx-grv-track-handle
           :isa isa.nvsass::sm53 :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard
           :skip isa.nvsass::sm53-sched-p :arrays ((isa.nvsass::*sm53-cb* 16384)))
         (define-grv-stage-translator mxgrv :isa isa.nvsass::sm53
           :hosts (:grv-gpu-float-flush-any :grv-gpu-float-any)
           :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
           :combine isa.nvsass::*sm53-modifier-sets*
           :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
           :track-handle dev.gpu.nvgpu::mx-grv-track-handle
           :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 15))
           :names ,isa.nvsass:*sm53-xl-names*))
      nil))

(define-mx-grv-xl)

(in-package :dev.gpu.nvgpu)

(declaim (type (simple-array (unsigned-byte 32) (20)) *mx-grv-sph-a* *mx-grv-sph-b* *mx-grv-sph*)
         (type (unsigned-byte 64) *mx-grv-fp-addr* *mx-grv-fp-hash*))
(defvar *mx-grv-xl* (isel::make-mxgrv-xl))
(defvar *mx-grv-sph-a* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-grv-sph-b* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-grv-sph* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-grv-fp-addr* 0)
(defparameter *mx-grv-fp-hash* 0)

(defun mx-grv-load (x stage a b half)
  "Load SM53 shader header and code parts A, B into MXGRV translator X -> 1 on success, 0 on failure."
  (declare (type isel::mxgrv-xl x) (type (unsigned-byte 8) stage)
           (type (unsigned-byte 64) a b) (type (unsigned-byte 32) half))
  (let ((k (if (= a 0) 0 1))
        (code (isel::mxgrv-code x))
        (ent (isel::mxgrv-part-entry x))
        (end (isel::mxgrv-part-end x)))
    (declare (type (unsigned-byte 32) k))
    (if (= (isel:mxgfx-sph-prepare a b *mx-grv-sph-a* *mx-grv-sph-b* *mx-grv-sph* stage
                                   (isel::mxgrv-iface x) (isel::mxgrv-in-map x)
                                   (isel::mxgrv-in-scale x) (isel::mxgrv-out-word x)
                                   (isel::mxgrv-out-reg x))
           0)
        0
        (progn
          (unless (= a 0) (mx-load-shader-part a code ent end 0 0 half))
          (mx-load-shader-part b code ent end k (* k half) half)
          (setf (isel::mxgrv-parts x) (+ k 1))
          1))))

(defun present::present-grv-fp-hash ()
  "Identity hash of the active Switch SM53 fragment program, or 0."
  *mx-grv-fp-hash*)

(defun present::present-grv-fp-graph ()
  "Translate the active Switch SM53 fragment program into core:*grv-* -> 1 on success, 0 on failure."
  (if (= *mx-grv-fp-addr* 0)
      0
      (let ((x *mx-grv-xl*)
            (stage (gfx-code shade-stage fragment)))
        (declare (type (unsigned-byte 8) stage))
        (multiple-value-bind (ubase ucount) (isel:mxgfx-stage-unit-range stage)
          (declare (type (unsigned-byte 32) ubase ucount))
          (setf (isel::mxgrv-stage x) stage
                (isel::mxgrv-tex-types x) 0
                (isel::mxgrv-unit-base x) ubase
                (isel::mxgrv-unit-count x) ucount
                (isel::mxgrv-in-attr-types x) 0
                (isel::mxgrv-out-rt-types x) (isel:mxgfx-bound-rt-types *mx-gfx*)))
        (if (= (mx-grv-load x stage 0 *mx-grv-fp-addr* 4096) 0)
            0
            (let ((len (isel::mxgrv-translate-parts x 0)))
              (declare (type (unsigned-byte 32) len))
              (if (> len 0) 1 0))))))

(defun present::present-sw-program-begin (gfx)
  "Capture the draw's SM53 fragment program identity for GRV_FP compilation -> 1 if present, else 0."
  (declare (type gfx gfx))
  (let ((b (gs program (gfx-code shade-stage fragment) identity)))
    (declare (type (unsigned-byte 64) b))
    (setq *mx-grv-fp-addr* b
          *mx-grv-fp-hash* (if (= b 0) 0 (isel:mxgfx-program-hash b 20 0 0)))
    (if (/= b 0) 1 0)))

(defun present::present-sw-vertex (gfx w v)
  "Pass-through vertex stub while VS runs via grvrun in the next slice."
  (declare (type gfx gfx) (type (unsigned-byte 32) w v) (ignore gfx w v))
  nil)

(defun present::present-sw-fragment (w)
  "Fallback CPU fragment stub while GPU SM89 compilation runs in present-sw-gpu-draw."
  (declare (type (unsigned-byte 32) w) (ignore w))
  1)

(defun mx-event (ch kind)
  "Forward 3D and compute engine events onto the shared swraster + GRV_FP presenter."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (mx-comp-launch p ch))
          ((= (present:pr-open p) 1)
           (cond ((= kind +mx-event-clear+) (present:present-sw-clear *mx-gfx*))
                 ((= kind +mx-event-draw+) (present:present-sw-draw *mx-gfx*))
                 ((= kind +mx-event-draw-texture+) (present:present-skip p 0))))))
  nil)

(defun mx-show (gva width height)
  "Show the rendered surface at GVA through the shared swraster presenter."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height))
  (present:present-sw-flip gva width height))

(defun mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                       crop-l crop-t crop-r crop-b transform cpu-bytes)
  "Show a rendered surface at CPU-ADDR or fall back to guest CPU surface presentation."
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (if (or (= (present:pr-open present:*present*) 0) (= cpu-addr 0))
      0
      (if (= (present:present-sw-flip cpu-addr width height) 1)
          1
          (mx-show-cpu-buffer cpu-addr width height pitch layout block-height-log2 format
                              crop-l crop-t crop-r crop-b transform cpu-bytes))))
