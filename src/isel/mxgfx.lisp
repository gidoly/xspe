;;;; mxgfx.lisp - backend-neutral Maxwell/Ampere 3D -> core:gfx state sync, operations, and interface helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bridges the Switch 1 (GM20B) and Switch 2 (GA10F) 3D engine registers
;;;; (src/isa/sm53) directly to the abstract graphics machine (src/core/gfx.lisp,
;;;; src/core/texfmt.lisp) with zero graphics-API dependencies. Any presenter
;;;; backend can consume the resulting core:gfx state and operations.
;;;;
;;;; Everything here is statically typed and C99-lowerable through ctil with
;;;; zero run-time heap allocation in hot paths.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export
    '(;; state synchronization (channel registers -> arbitrary core:gfx)
      #:mxgfx-sync-targets #:mxgfx-sync-viewports #:mxgfx-sync-raster
      #:mxgfx-sync-tests #:mxgfx-sync-blend #:mxgfx-sync-input
      #:mxgfx-sync-constants #:mxgfx-sync-stream-out #:mxgfx-sync-condition
      #:mxgfx-sync-texture #:mxgfx-sync
      #:mxgfx-normalize-viewports #:mxgfx-copy
      ;; abstract core:gfx operations (draw, draw-indirect, clear, clear-masked, flip, dispatch)
      #:mxgfx-draw #:mxgfx-draw-indirect #:mxgfx-clear #:mxgfx-clear-masked
      #:mxgfx-clear-surface #:mxgfx-nv-color-texfmt #:mxgfx-flip
      #:mxgfx-dispatch #:mxgfx-dispatch-indirect
      ;; format and numeric-type classification (compile-time derived from core:*texfmts*)
      #:mxgfx-texfmt-num-kind #:mxgfx-texfmt-bytes
      #:mxgfx-attr-types #:mxgfx-rt-types
      #:mxgfx-index-bytes #:mxgfx-topology-direct-p
      ;; bindless texture handle descriptors and constant-buffer evaluation
      #:mxgfx-btag-make #:mxgfx-btag-mode #:mxgfx-btag-op
      #:mxgfx-btag-bank1 #:mxgfx-btag-off1 #:mxgfx-btag-bank2 #:mxgfx-btag-off2
      #:mxgfx-btag-imm #:mxgfx-combine-tags
      #:mxgfx-cbuf-word #:mxgfx-eval-bindless
      ;; block-linear mip geometry and program hashing
      #:mxgfx-mip-bh #:mxgfx-mip-bd #:mxgfx-target-span
      #:mxgfx-code-hash #:mxgfx-program-hash)
    :isel))

;;; ---- compile-time format classification tables -----------------------------------------------------

(defmacro define-mxgfx-format-tables ()
  "Generate C99-lowerable numeric-kind (0 float/norm, 1 uint, 2 sint) and block-byte lookups from core:*texfmts*."
  (let ((num-clauses nil)
        (byte-clauses nil))
    (dolist (f core::*texfmts*)
      (let ((code (core::tf-code f)))
        (when (>= code isa.sm53::+mx-texfmt-first+)
          (let* ((fields (core::texfmt-fields f))
                 (first-kind (and fields (third (first fields))))
                 (kname (and first-kind (symbol-name first-kind)))
                 (nk (cond ((and kname (string= kname "UINT")) 1)
                           ((and kname (string= kname "SINT")) 2)
                           (t 0)))
                 (bytes (core::texfmt-block-bytes f)))
            (when (/= nk 0)
              (push `(,code ,nk) num-clauses))
            (when (> bytes 0)
              (push `(,code ,bytes) byte-clauses))))))
    `(progn
       (defun mxgfx-texfmt-num-kind (code)
         "Numeric kind of Maxwell texel format CODE: 0 float/norm, 1 uint, 2 sint."
         (declare (type (unsigned-byte 32) code))
         (case code
           ,@(nreverse num-clauses)
           (otherwise 0)))
       (defun mxgfx-texfmt-bytes (code)
         "Block byte size of Maxwell texel format CODE, or 0 if unknown."
         (declare (type (unsigned-byte 32) code))
         (case code
           ,@(nreverse byte-clauses)
           (otherwise 0))))))

(define-mxgfx-format-tables)

(defmacro define-mxgfx-copy ()
  "Generate a typed, allocation-free full copy between two core:gfx states."
  `(defun mxgfx-copy (dst src)
     "Copy every field of core:gfx state SRC into DST."
     (declare (type gfx dst src))
     ,@(mapcar (lambda (f)
                 (let ((acc (core::gfx-sym 'gfx (core::gff-slot f))))
                   (if (and (core::gff-index f) (not (core::gff-count f)))
                       `(dotimes (i ,(core::gff-index f))
                          (setf (aref (,acc dst) i) (aref (,acc src) i)))
                       `(setf (,acc dst) (,acc src)))))
               core::*gfx-fields*)
     nil))

(define-mxgfx-copy)

;;; ---- state synchronization (channel 3D registers -> core:gfx) --------------------------------------

(defun mxgfx-sync-targets (ch gfx)
  "Sync Maxwell color targets, depth-stencil target, and pass bounds of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-targets ch gfx))

(defun mxgfx-clamp01 (v)
  "Clamp single-float V to [0.0, 1.0]."
  (declare (type single-float v))
  (if (< v 0.0) 0.0 (if (> v 1.0) 1.0 v)))

(defun mxgfx-sync-viewports (ch gfx)
  "Sync Maxwell viewports (0..15, including coordinate swizzles), scissors (0..15), and window origin of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (let* ((on (isa.sm53:mxf :3d isa.sm53::set-viewport-scale-offset isa.sm53::enable
                           (isa.sm53::reg-3d ch isa.sm53::set-viewport-scale-offset)))
         (from0 (isa.sm53::mx-is :3d isa.sm53::set-viewport-z-clip isa.sm53::range isa.sm53::zero-to-positive-w
                                 (isa.sm53::reg-3d ch isa.sm53::set-viewport-z-clip)))
         (hz (isa.sm53::reg-3d ch isa.sm53::set-surface-clip-horizontal))
         (vt (isa.sm53::reg-3d ch isa.sm53::set-surface-clip-vertical))
         (origin (isa.sm53::reg-3d ch isa.sm53::set-window-origin))
         (negy (isa.sm53:mxw :3d isa.sm53::set-viewport-coordinate-swizzle
                             (isa.sm53::x isa.sm53::pos-x) (isa.sm53::y isa.sm53::neg-y)
                             (isa.sm53::z isa.sm53::pos-z) (isa.sm53::w isa.sm53::pos-w))))
    (declare (type (unsigned-byte 32) on hz vt origin negy))
    (setf (gfx-ref gfx viewport count) 16
          (gfx-ref gfx scissor count) 16
          (gfx-ref gfx raster depth-negative-one) (if from0 0 1)
          (gfx-ref gfx coordinates origin-bottom) (isa.sm53:mxf :3d isa.sm53::set-window-origin isa.sm53::mode origin)
          (gfx-ref gfx coordinates origin-height) (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::height vt))
    (dotimes (i 16)
      (if (= on 1)
          (let* ((sx (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-scale-x i)))
                 (sy (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-scale-y i)))
                 (sz (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-scale-z i)))
                 (tx (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-offset-x i)))
                 (ty (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-offset-y i)))
                 (tz (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-offset-z i)))
                 (sw-raw (isa.sm53::reg-3d ch isa.sm53::set-viewport-coordinate-swizzle i))
                 (sw (logand sw-raw #x7777))
                 ;; UNVERIFIED: derived from ScarletNX vk/render.c (z_near/z_far fallback when scale_z=offset_z=0).
                 (use-clip (and (= sz 0.0) (= tz 0.0)))
                 (zn (if use-clip
                         (mxgfx-clamp01 (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-clip-min-z i)))
                         (if from0 tz (- tz sz))))
                 (zf (if use-clip
                         (mxgfx-clamp01 (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-clip-max-z i)))
                         (+ tz sz))))
            (declare (type single-float sx sy sz tx ty tz zn zf) (type (unsigned-byte 32) sw-raw sw))
            (setf (gfx-ref gfx viewport i x) (- tx sx)
                  (gfx-ref gfx viewport i width) (* 2.0 sx)
                  (gfx-ref gfx viewport i y) (- ty sy)
                  (gfx-ref gfx viewport i height) (* 2.0 sy)
                  (gfx-ref gfx viewport i min-depth) zn
                  (gfx-ref gfx viewport i max-depth) zf
                  (gfx-ref gfx viewport i swizzle-x) (isa.sm53:mxf :3d isa.sm53::set-viewport-coordinate-swizzle isa.sm53::x sw-raw)
                  (gfx-ref gfx viewport i swizzle-y) (isa.sm53:mxf :3d isa.sm53::set-viewport-coordinate-swizzle isa.sm53::y sw-raw)
                  (gfx-ref gfx viewport i swizzle-z) (isa.sm53:mxf :3d isa.sm53::set-viewport-coordinate-swizzle isa.sm53::z sw-raw)
                  (gfx-ref gfx viewport i swizzle-w) (isa.sm53:mxf :3d isa.sm53::set-viewport-coordinate-swizzle isa.sm53::w sw-raw))
            (when (= sw negy)
              (setf (gfx-ref gfx viewport i y) (+ (gfx-ref gfx viewport i y) (gfx-ref gfx viewport i height))
                    (gfx-ref gfx viewport i height) (- 0.0 (gfx-ref gfx viewport i height)))))
          (setf (gfx-ref gfx viewport i x) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-horizontal isa.sm53::x hz) 1.0)
                (gfx-ref gfx viewport i y) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::y vt) 1.0)
                (gfx-ref gfx viewport i width) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-horizontal isa.sm53::width hz) 1.0)
                (gfx-ref gfx viewport i height) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::height vt) 1.0)
                (gfx-ref gfx viewport i min-depth) 0.0
                (gfx-ref gfx viewport i max-depth) 1.0
                (gfx-ref gfx viewport i swizzle-x) (gfx-code viewport-swizzle positive-x)
                (gfx-ref gfx viewport i swizzle-y) (gfx-code viewport-swizzle positive-y)
                (gfx-ref gfx viewport i swizzle-z) (gfx-code viewport-swizzle positive-z)
                (gfx-ref gfx viewport i swizzle-w) (gfx-code viewport-swizzle positive-w)))
      (let ((sh (isa.sm53::reg-3d ch isa.sm53::set-scissor-horizontal i))
            (sv (isa.sm53::reg-3d ch isa.sm53::set-scissor-vertical i)))
        (declare (type (unsigned-byte 32) sh sv))
        (if (= (isa.sm53:mxf :3d isa.sm53::set-scissor-enable isa.sm53::v
                             (isa.sm53::reg-3d ch isa.sm53::set-scissor-enable i))
               1)
            (let ((x0 (isa.sm53:mxf :3d isa.sm53::set-scissor-horizontal isa.sm53::xmin sh))
                  (x1 (isa.sm53:mxf :3d isa.sm53::set-scissor-horizontal isa.sm53::xmax sh))
                  (y0 (isa.sm53:mxf :3d isa.sm53::set-scissor-vertical isa.sm53::ymin sv))
                  (y1 (isa.sm53:mxf :3d isa.sm53::set-scissor-vertical isa.sm53::ymax sv)))
              (declare (type (unsigned-byte 32) x0 x1 y0 y1))
              (setf (gfx-ref gfx scissor i x) x0
                    (gfx-ref gfx scissor i y) y0
                    (gfx-ref gfx scissor i width) (if (> x1 x0) (- x1 x0) 0)
                    (gfx-ref gfx scissor i height) (if (> y1 y0) (- y1 y0) 0)))
            (setf (gfx-ref gfx scissor i x) 0
                  (gfx-ref gfx scissor i y) 0
                  (gfx-ref gfx scissor i width) isa.sm53::+mx-scissor-full+
                  (gfx-ref gfx scissor i height) isa.sm53::+mx-scissor-full+)))))
  nil)

(defun mxgfx-sync-raster (ch gfx)
  "Sync Maxwell rasterizer, conservative rasterization, depth-bias, and multisample state of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-raster ch gfx)
  (setf (gfx-ref gfx raster conservative)
        (if (= (isa.sm53:mxf :3d isa.sm53::set-conservative-raster isa.sm53::enable
                             (isa.sm53::reg-3d ch isa.sm53::set-conservative-raster))
               1)
            (gfx-code conservative-raster overestimate)
            (gfx-code conservative-raster disabled)))
  nil)

(defun mxgfx-sync-tests (ch gfx)
  "Sync Maxwell depth, two-sided stencil, and alpha-test state of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-tests ch gfx))

(defun mxgfx-sync-blend (ch gfx)
  "Sync Maxwell per-RT/common blend, write masks, blend constant, and logic-op of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-blend ch gfx))

(defun mxgfx-stage-prog (ch slot)
  "Address of enabled 3D pipeline program slot SLOT of channel CH, or 0."
  (declare (type (unsigned-byte 32) ch slot))
  (if (= (isa.sm53:mxf :3d isa.sm53::set-pipeline-shader isa.sm53::enable
                       (isa.sm53::reg-3d ch isa.sm53::set-pipeline-shader slot))
         1)
      (isa.sm53::mx-program-address ch slot)
      0))

(defun mxgfx-sync-input (ch gfx topology)
  "Sync Maxwell primitive, all 5 graphics program stages, vertex bindings/buffers/attributes (0..31), and index buffer of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch topology) (type gfx gfx))
  (let ((top 0)
        (vs (mxgfx-stage-prog ch 1)))
    (declare (type (unsigned-byte 32) top) (type (unsigned-byte 64) vs))
    (setf (gfx-ref gfx primitive topology) topology
          (gfx-ref gfx primitive restart) (isa.sm53:mxf :3d isa.sm53::set-da-primitive-restart isa.sm53::enable
                                                        (isa.sm53::reg-3d ch isa.sm53::set-da-primitive-restart))
          (gfx-ref gfx primitive restart-index) (isa.sm53::reg-3d ch isa.sm53::set-da-primitive-restart-index)
          (gfx-ref gfx primitive patch-points) (isa.sm53:mxf :3d isa.sm53::set-patch isa.sm53::size
                                                             (isa.sm53::reg-3d ch isa.sm53::set-patch))
          (gfx-ref gfx program (gfx-code shade-stage vertex) identity) vs
          (gfx-ref gfx program (gfx-code shade-stage vertex) prefix) (if (/= vs 0) (mxgfx-stage-prog ch 0) 0)
          (gfx-ref gfx program (gfx-code shade-stage tess-control) identity) (mxgfx-stage-prog ch 2)
          (gfx-ref gfx program (gfx-code shade-stage tess-eval) identity) (mxgfx-stage-prog ch 3)
          (gfx-ref gfx program (gfx-code shade-stage geometry) identity) (mxgfx-stage-prog ch 4)
          (gfx-ref gfx program (gfx-code shade-stage fragment) identity) (mxgfx-stage-prog ch 5))
    (dotimes (s 16)
      (let* ((f (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-a-format s))
             (on (isa.sm53:mxf :3d isa.sm53::set-vertex-stream-a-format isa.sm53::enable f))
             (start (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-a-location-a s)
                                       (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-a-location-b s)))
             (size (isa.sm53::mx-vertex-stream-size ch s start)))
        (declare (type (unsigned-byte 32) f on) (type (unsigned-byte 64) start size))
        (when (= on 1) (setq top (+ s 1)))
        (setf (gfx-ref gfx vertex-binding s stride) (if (= on 1) (isa.sm53:mxf :3d isa.sm53::set-vertex-stream-a-format isa.sm53::stride f) 0)
              (gfx-ref gfx vertex-binding s input-rate) (if (= (isa.sm53:mxf :3d isa.sm53::set-vertex-stream-instance-a isa.sm53::is-instanced
                                                                             (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-instance-a s))
                                                               1)
                                                            (gfx-code input-rate instance)
                                                            (gfx-code input-rate vertex))
              (gfx-ref gfx vertex-binding s divisor) (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-a-frequency s)
              (gfx-ref gfx vertex-buffer s address) (if (= on 1) start 0)
              (gfx-ref gfx vertex-buffer s size) (if (= on 1) size 0))))
    (setf (gfx-ref gfx vertex-binding count) top)
    (dotimes (i 32)
      (let* ((a (isa.sm53::reg-3d ch isa.sm53::set-vertex-attribute-a i))
             (active (isa.sm53::mx-is :3d isa.sm53::set-vertex-attribute-a isa.sm53::source isa.sm53::active a))
             (code (isa.sm53::mx-vertex-texfmt
                     (logior (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::component-bit-widths a)
                             (ash (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::numerical-type a) 6)
                             (ash (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::swap-r-and-b a) 9)))))
        (declare (type (unsigned-byte 32) a code))
        (when (and active (= code 0)) (isa.sm53::mx-undrawn 5))
        (setf (gfx-ref gfx vertex-attribute i enable) (if (and active (/= code 0)) 1 0)
              (gfx-ref gfx vertex-attribute i binding) (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::stream a)
              (gfx-ref gfx vertex-attribute i offset) (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::offset a)
              (gfx-ref gfx vertex-attribute i format) code)))
    (let ((start (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-index-buffer-a)
                                    (isa.sm53::reg-3d ch isa.sm53::set-index-buffer-b))))
      (declare (type (unsigned-byte 64) start))
      (setf (gfx-ref gfx index address) start
            (gfx-ref gfx index size) (isa.sm53::mx-index-buffer-size ch start)
            (gfx-ref gfx index type) (isa.sm53::mx-value-case :3d isa.sm53::set-index-buffer-e isa.sm53::index-size
                                           (isa.sm53:mxf :3d isa.sm53::set-index-buffer-e isa.sm53::index-size
                                                         (isa.sm53::reg-3d ch isa.sm53::set-index-buffer-e))
                                         ((isa.sm53::one-byte) (gfx-code index-type uint8))
                                         ((isa.sm53::two-bytes) (gfx-code index-type uint16))
                                         (otherwise (gfx-code index-type uint32))))))
  nil)

(defun mxgfx-sync-constants (ch gfx)
  "Sync Maxwell 5x18 constant-buffer bindings of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-constants ch gfx))

(defun mxgfx-sync-stream-out (ch gfx)
  "Sync Maxwell stream-out enable and up to 4 transform feedback output buffer bindings of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (let ((en (isa.sm53:mxf :3d isa.sm53::set-stream-output isa.sm53::enable
                          (isa.sm53::reg-3d ch isa.sm53::set-stream-output))))
    (declare (type (unsigned-byte 32) en))
    (setf (gfx-ref gfx stream-out enable) en)
    (dotimes (i 4)
      (let* ((on (isa.sm53:mxf :3d isa.sm53::set-stream-out-buffer-enable isa.sm53::v
                               (isa.sm53::reg-3d ch isa.sm53::set-stream-out-buffer-enable i)))
             (addr (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-stream-out-buffer-address-a i)
                                      (isa.sm53::reg-3d ch isa.sm53::set-stream-out-buffer-address-b i)))
             (sz (isa.sm53::reg-3d ch isa.sm53::set-stream-out-buffer-size i))
             (off (isa.sm53::reg-3d ch isa.sm53::set-stream-out-buffer-load-write-pointer i))
             (stride (isa.sm53::reg-3d ch isa.sm53::set-stream-out-control-stride i)))
        (declare (type (unsigned-byte 32) on sz off stride) (type (unsigned-byte 64) addr))
        (setf (gfx-ref gfx stream-out-buffer i buffer) (if (= on 1) addr 0)
              (gfx-ref gfx stream-out-buffer i address) (if (= on 1) addr 0)
              (gfx-ref gfx stream-out-buffer i offset) (if (= on 1) off 0)
              (gfx-ref gfx stream-out-buffer i size) (if (= on 1) sz 0)
              (gfx-ref gfx stream-out-buffer i stride) (if (= on 1) stride 0)))))
  nil)

(defun mxgfx-sync-condition (ch gfx)
  "Sync Maxwell conditional rendering predicate state of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (let ((ov (isa.sm53:mxf :3d isa.sm53::set-render-enable-override isa.sm53::mode
                          (isa.sm53::reg-3d ch isa.sm53::set-render-enable-override)))
        (c (isa.sm53:mxf :3d isa.sm53::set-render-enable-c isa.sm53::mode
                         (isa.sm53::reg-3d ch isa.sm53::set-render-enable-c)))
        (addr (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-render-enable-a)
                                 (isa.sm53::reg-3d ch isa.sm53::set-render-enable-b))))
    (declare (type (unsigned-byte 32) ov c) (type (unsigned-byte 64) addr))
    (setf (gfx-ref gfx condition address) addr
          (gfx-ref gfx condition buffer) addr
          (gfx-ref gfx condition offset) 0
          (gfx-ref gfx condition invert) 0
          (gfx-ref gfx condition mode)
          (cond ((= ov (isa.sm53:mxv :3d isa.sm53::set-render-enable-override isa.sm53::mode isa.sm53::always-render))
                 (gfx-code condition-mode always))
                ((= ov (isa.sm53:mxv :3d isa.sm53::set-render-enable-override isa.sm53::mode isa.sm53::never-render))
                 (gfx-code condition-mode never))
                ((= c (isa.sm53:mxv :3d isa.sm53::set-render-enable-c isa.sm53::mode isa.sm53::false))
                 (gfx-code condition-mode never))
                ((= c (isa.sm53:mxv :3d isa.sm53::set-render-enable-c isa.sm53::mode isa.sm53::conditional))
                 (gfx-code condition-mode non-zero))
                ((= c (isa.sm53:mxv :3d isa.sm53::set-render-enable-c isa.sm53::mode isa.sm53::render-if-equal))
                 (gfx-code condition-mode equal))
                ((= c (isa.sm53:mxv :3d isa.sm53::set-render-enable-c isa.sm53::mode isa.sm53::render-if-not-equal))
                 (setf (gfx-ref gfx condition invert) 1)
                 (gfx-code condition-mode not-equal))
                (t (gfx-code condition-mode always)))))
  nil)

(defun mxgfx-tic-populate (gfx u h kind layers ms bl)
  "Populate texture unit U of GFX from block-linear or pitch TIC header H -> 1 on success, 0 refused."
  (declare (type gfx gfx) (type (unsigned-byte 32) u layers ms) (type (unsigned-byte 8) kind bl)
           (type (simple-array (unsigned-byte 32) (8)) h))
  (let* ((comps (isa.sm53::mxt :tic-bl h isa.sm53::components))
         (rt (isa.sm53::mxt :tic-bl h isa.sm53::r-data-type))
         (fmt (isa.sm53::mx-texture-texfmt (logior comps (ash rt 7)))))
    (declare (type (unsigned-byte 32) comps rt fmt))
    (when (= fmt 0)
      (return-from mxgfx-tic-populate (isa.sm53::mx-tex-refuse gfx u 2)))
    (when (and (not (isa.sm53::mx-tic-any-type-p comps))
               (not (and (= (isa.sm53::mxt :tic-bl h isa.sm53::g-data-type) rt)
                         (= (isa.sm53::mxt :tic-bl h isa.sm53::b-data-type) rt)
                         (= (isa.sm53::mxt :tic-bl h isa.sm53::a-data-type) rt))))
      (return-from mxgfx-tic-populate (isa.sm53::mx-tex-refuse gfx u 3)))
    (let ((w (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::width-minus-one)))
          (ttype (isa.sm53::mxt :tic-bl h isa.sm53::texture-type))
          (addr (if (= bl 1)
                    (logior (ash (isa.sm53::mxt :tic-bl h isa.sm53::address-bits47to32) 32)
                            (ash (isa.sm53::mxt :tic-bl h isa.sm53::address-bits31to9) 9))
                    (logior (ash (isa.sm53::mxt :tic-pitch h isa.sm53::address-bits47to32) 32)
                            (ash (isa.sm53::mxt :tic-pitch h isa.sm53::address-bits31to5) 5)))))
      (declare (type (unsigned-byte 32) w ttype) (type (unsigned-byte 64) addr))
      (setf (gfx-ref gfx texture u enable) 1
            (gfx-ref gfx texture u kind) kind
            (gfx-ref gfx texture u format) fmt
            (gfx-ref gfx texture u address) addr
            (gfx-ref gfx texture u layout) (if (= bl 1) (gfx-code texture-layout block-linear) (gfx-code texture-layout linear))
            (gfx-ref gfx texture u tile-mode) (if (= bl 1)
                                                  (logior (isa.sm53::mxt :tic-bl h isa.sm53::gobs-per-block-height)
                                                          (ash (isa.sm53::mxt :tic-bl h isa.sm53::gobs-per-block-depth) 4))
                                                  0)
            (gfx-ref gfx texture u pitch) (if (= bl 1)
                                              (isa.sm53::mx-tex-row-bytes comps w)
                                              (ash (isa.sm53::mxt :tic-pitch h isa.sm53::pitch-bits20to5) 5))
            (gfx-ref gfx texture u width) w
            (gfx-ref gfx texture u height) (if (or (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d))
                                                   (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d-array)))
                                               1
                                               (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::height-minus-one)))
            (gfx-ref gfx texture u depth) (if (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::three-d))
                                              (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::depth-minus-one))
                                              1)
            (gfx-ref gfx texture u levels) (if (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::two-d-no-mipmap))
                                               1
                                               (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::max-mip-level)))
            (gfx-ref gfx texture u layers) layers
            (gfx-ref gfx texture u base-layer) 0
            (gfx-ref gfx texture u base-level) (isa.sm53::mxt :tic-bl h isa.sm53::res-view-min-mip-level)
            (gfx-ref gfx texture u samples) ms
            (gfx-ref gfx texture u srgb) (if (= (isa.sm53::mxt :tic-bl h isa.sm53::s-r-g-b-conversion) 1) 7 0)
            (gfx-ref gfx texture u unnormalized) (if (= (isa.sm53::mxt :tic-bl h isa.sm53::normalized-coords) 0) 1 0)
            (gfx-ref gfx texture u border) (if (= (isa.sm53::mxt :tic-bl h isa.sm53::border-size)
                                                  (isa.sm53::mxtv :tic-bl isa.sm53::border-size isa.sm53::border-sampler-color))
                                               1 0)
            (gfx-ref gfx texture u swizzle-r) (isa.sm53::mx-tic-swizzle (isa.sm53::mxt :tic-bl h isa.sm53::x-source))
            (gfx-ref gfx texture u swizzle-g) (isa.sm53::mx-tic-swizzle (isa.sm53::mxt :tic-bl h isa.sm53::y-source))
            (gfx-ref gfx texture u swizzle-b) (isa.sm53::mx-tic-swizzle (isa.sm53::mxt :tic-bl h isa.sm53::z-source))
            (gfx-ref gfx texture u swizzle-a) (isa.sm53::mx-tic-swizzle (isa.sm53::mxt :tic-bl h isa.sm53::w-source))))
    1))

(defun mxgfx-sync-texture (ch gfx u handle)
  "Derive texture unit U and sampler U of GFX from HANDLE via channel CH's TIC/TSC pools (including Wave 2 array, buffer, base-level, layers, and samples) -> 1 on success, 0 refused."
  (declare (type (unsigned-byte 32) ch u handle) (type gfx gfx))
  (let* ((tic (logand handle #xFFFFF))
         (tsc (if (isa.sm53::mx-is :3d isa.sm53::set-sampler-binding isa.sm53::v isa.sm53::via-header-binding
                                   (isa.sm53::reg-3d ch isa.sm53::set-sampler-binding))
                  tic
                  (ash handle -20)))
         (tic-pool (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-a)
                                      (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-b)))
         (tsc-pool (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-tex-sampler-pool-a)
                                      (isa.sm53::reg-3d ch isa.sm53::set-tex-sampler-pool-b))))
    (declare (type (unsigned-byte 32) tic tsc) (type (unsigned-byte 64) tic-pool tsc-pool))
    (if (or (> tic (isa.sm53:mxf :3d isa.sm53::set-tex-header-pool-c isa.sm53::maximum-index
                                (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-c)))
            (> tsc (isa.sm53:mxf :3d isa.sm53::set-tex-sampler-pool-c isa.sm53::maximum-index
                                (isa.sm53::reg-3d ch isa.sm53::set-tex-sampler-pool-c))))
        (isa.sm53::mx-tex-refuse gfx u 5)
        (progn
          (isa.sm53::mx-pool-read isa.sm53::*mx-tic* tic-pool tic)
          (isa.sm53::mx-pool-read isa.sm53::*mx-tsc* tsc-pool tsc)
          (let* ((h isa.sm53::*mx-tic*)
                 (nz (if (/= (logior (aref h 0) (aref h 1) (aref h 2) (aref h 3)
                                     (aref h 4) (aref h 5) (aref h 6) (aref h 7))
                             0)
                         1 0))
                 (ver (isa.sm53::mxt :tic-bl h isa.sm53::header-version))
                 (bl (if (= ver (isa.sm53::mxtv :tic-bl isa.sm53::header-version isa.sm53::select-blocklinear)) 1 0))
                 (buf (if (= ver (isa.sm53::mxtv :tic-bl isa.sm53::header-version isa.sm53::select-one-d-buffer)) 1 0))
                 (pitch-v (if (= ver (isa.sm53::mxtv :tic-bl isa.sm53::header-version isa.sm53::select-pitch)) 1 0))
                 (ttype (isa.sm53::mxt :tic-bl h isa.sm53::texture-type))
                 (array-p (if (and (= nz 1) (or (= bl 1) (= pitch-v 1))
                                   (or (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d-array))
                                       (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::two-d-array))
                                       (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::cubemap-array))))
                              1 0))
                 (ms (if (and (= nz 1) (= bl 1))
                         (let ((mc (isa.sm53::mxt :tic-bl h isa.sm53::multi-sample-count)))
                           (declare (type (unsigned-byte 32) mc))
                           (cond ((= mc (isa.sm53::mxtv :tic-bl isa.sm53::multi-sample-count isa.sm53::mode-2x1)) 2)
                                 ((= mc (isa.sm53::mxtv :tic-bl isa.sm53::multi-sample-count isa.sm53::mode-2x2)) 4)
                                 ((= mc (isa.sm53::mxtv :tic-bl isa.sm53::multi-sample-count isa.sm53::mode-4x2)) 8)
                                 ((= mc (isa.sm53::mxtv :tic-bl isa.sm53::multi-sample-count isa.sm53::mode-4x4)) 16)
                                 (t 1)))
                         1))
                 (ok 0))
            (declare (type (unsigned-byte 8) nz bl buf pitch-v array-p)
                     (type (unsigned-byte 32) ok ver ttype ms))
            (cond
              ((= array-p 1)
               (let* ((d (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::depth-minus-one)))
                      (cube-p (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::cubemap-array))))
                 (declare (type (unsigned-byte 32) d))
                 (setq ok (mxgfx-tic-populate gfx u h
                                              (if cube-p (gfx-code texture-kind cube-array) (gfx-code texture-kind d2-array))
                                              (if cube-p (* d 6) d) ms bl))))
              ((and (= nz 1) (= bl 1) (> ms 1)
                    (or (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::two-d))
                        (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::two-d-no-mipmap))))
               ;; UNVERIFIED: 2D MSAA TIC layout handled directly for core:gfx; end-to-end presenter MSAA wiring pending.
               (setq ok (mxgfx-tic-populate gfx u h (gfx-code texture-kind d2) 1 ms 1)))
              (t
               (setq ok (isa.sm53::mx-tic-texture gfx u h))
               (when (= ok 1)
                 (setf (gfx-ref gfx texture u base-level)
                       (if (or (= nz 0) (= buf 1)) 0 (isa.sm53::mxt :tic-bl h isa.sm53::res-view-min-mip-level))
                       (gfx-ref gfx texture u base-layer) 0
                       (gfx-ref gfx texture u layers) 1
                       (gfx-ref gfx texture u samples) ms)
                 (when (and (= nz 1) (= buf 1) (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d-buffer)))
                   (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind buffer))))))
            (let ((pre-kind (gfx-ref gfx texture u kind)))
              (declare (type (unsigned-byte 8) pre-kind))
              (isa.sm53::mx-tsc-sampler gfx u isa.sm53::*mx-tsc*)
              (when (= ok 1)
                (cond ((= pre-kind (gfx-code texture-kind buffer))
                       (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind buffer)))
                      ((= (isa.sm53::mxt :tsc isa.sm53::*mx-tsc* isa.sm53::depth-compare) 1)
                       (cond ((= pre-kind (gfx-code texture-kind d2-array))
                              (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind d2-array-shadow)))
                             ((= pre-kind (gfx-code texture-kind cube-array))
                              (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind cube-array-shadow))))))))
            ok)))))

(defun mxgfx-sync (ch gfx topology)
  "Sync all Maxwell 3D fixed-function, target, program, input, stream-out, condition, and constant state of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch topology) (type gfx gfx))
  (mxgfx-sync-targets ch gfx)
  (mxgfx-sync-viewports ch gfx)
  (mxgfx-sync-raster ch gfx)
  (mxgfx-sync-tests ch gfx)
  (mxgfx-sync-blend ch gfx)
  (mxgfx-sync-input ch gfx topology)
  (mxgfx-sync-constants ch gfx)
  (mxgfx-sync-stream-out ch gfx)
  (mxgfx-sync-condition ch gfx)
  nil)

(defun mxgfx-normalize-viewports (gfx)
  "Flip any negative viewport width/height in GFX into positive extents while adjusting origin x/y."
  (declare (type gfx gfx))
  (let ((n (max 1 (min (gfx-ref gfx viewport count) 16))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n)
      (let ((vw (gfx-ref gfx viewport i width))
            (vh (gfx-ref gfx viewport i height)))
        (declare (type single-float vw vh))
        (when (< vw 0.0)
          (setf (gfx-ref gfx viewport i x) (+ (gfx-ref gfx viewport i x) vw)
                (gfx-ref gfx viewport i width) (- 0.0 vw)))
        (when (< vh 0.0)
          (setf (gfx-ref gfx viewport i y) (+ (gfx-ref gfx viewport i y) vh)
                (gfx-ref gfx viewport i height) (- 0.0 vh))))))
  nil)

;;; ---- abstract core:gfx operations (draw, draw-indirect, clear, flip) -------------------------------

(defun mxgfx-draw (ch gfx indexed op first count instances vertex-offset first-instance)
  "Sync channel CH into GFX and record a direct (INDEXED 0) or indexed (INDEXED 1) core:gfx draw -> 1 drawn, 0 skipped."
  (declare (type (unsigned-byte 32) ch indexed op first count instances vertex-offset first-instance)
           (type gfx gfx))
  (unless (isa.sm53::mx-render-on-p ch)
    (return-from mxgfx-draw 0))
  (let ((topo (isa.sm53::mx-draw-topology ch op)))
    (declare (type (unsigned-byte 32) topo))
    (mxgfx-sync ch gfx topo)
    (gfx-draw gfx
              (if (= indexed 1) (gfx-code draw-kind indexed) (gfx-code draw-kind direct))
              count (max 1 instances) first (sext 32 vertex-offset) first-instance))
  1)

(defun mxgfx-draw-indirect (ch gfx indexed op buffer offset draw-count stride)
  "Sync channel CH into GFX and record an indirect core:gfx draw -> 1 drawn, 0 skipped."
  (declare (type (unsigned-byte 32) ch indexed op draw-count stride)
           (type (unsigned-byte 64) buffer offset)
           (type gfx gfx))
  (unless (isa.sm53::mx-render-on-p ch)
    (return-from mxgfx-draw-indirect 0))
  (let ((topo (isa.sm53::mx-draw-topology ch op)))
    (declare (type (unsigned-byte 32) topo))
    (mxgfx-sync ch gfx topo)
    (gfx-draw-indirect gfx
                       (if (= indexed 1) (gfx-code draw-kind indexed-indirect) (gfx-code draw-kind indirect))
                       buffer offset draw-count stride))
  1)

(defun mxgfx-clear (ch gfx aspects attachment r g b a depth stencil x y width height)
  "Sync channel CH targets into GFX and record an unmasked core:gfx clear -> 1."
  (declare (type (unsigned-byte 32) ch stencil width height)
           (type (unsigned-byte 8) aspects attachment)
           (type (signed-byte 32) x y)
           (type single-float r g b a depth)
           (type gfx gfx))
  (mxgfx-sync-targets ch gfx)
  (gfx-clear gfx aspects attachment r g b a depth stencil x y width height)
  1)

(defun mxgfx-clear-masked (ch gfx aspects attachment mask r g b a depth stencil x y width height)
  "Sync channel CH targets into GFX and record a channel-masked core:gfx clear -> 1."
  (declare (type (unsigned-byte 32) ch stencil width height)
           (type (unsigned-byte 8) aspects attachment mask)
           (type (signed-byte 32) x y)
           (type single-float r g b a depth)
           (type gfx gfx))
  (mxgfx-sync-targets ch gfx)
  (gfx-clear-masked gfx aspects attachment mask r g b a depth stencil x y width height)
  1)

(defun mxgfx-clear-surface (ch gfx v)
  "Decode Maxwell CLEAR_SURFACE word V for channel CH, clip against CLEAR_SURFACE_CONTROL rects, sync GFX, and emit gfx-clear-masked -> 1 cleared, 0 skipped."
  (declare (type (unsigned-byte 32) ch v) (type gfx gfx))
  (unless (isa.sm53::mx-render-on-p ch)
    (return-from mxgfx-clear-surface 0))
  (let* ((ctl (isa.sm53::reg-3d ch isa.sm53::set-clear-surface-control))
         (hz (isa.sm53::reg-3d ch isa.sm53::set-surface-clip-horizontal))
         (vt (isa.sm53::reg-3d ch isa.sm53::set-surface-clip-vertical))
         (x0 (isa.sm53:mxf :3d isa.sm53::set-surface-clip-horizontal isa.sm53::x hz))
         (y0 (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::y vt))
         (x1 (+ x0 (isa.sm53:mxf :3d isa.sm53::set-surface-clip-horizontal isa.sm53::width hz)))
         (y1 (+ y0 (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::height vt)))
         (mask (logior (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::r-enable v)
                       (ash (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::g-enable v) 1)
                       (ash (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::b-enable v) 2)
                       (ash (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::a-enable v) 3)))
         (aspects (logior (if (/= mask 0) 1 0)
                          (ash (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::z-enable v) 1)
                          (ash (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::stencil-enable v) 2)))
         (layer (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::rt-array-index v))
         (smask (if (isa.sm53::mx-is :3d isa.sm53::set-clear-surface-control isa.sm53::respect-stencil-mask
                                     isa.sm53::true ctl)
                    (logand (isa.sm53:mxf :3d isa.sm53::set-stencil-mask isa.sm53::v
                                          (isa.sm53::reg-3d ch isa.sm53::set-stencil-mask))
                            #xFF)
                    #xFF)))
    (declare (type (unsigned-byte 32) ctl hz vt x0 y0 x1 y1 mask aspects layer smask))
    (macrolet ((cut (hform vform)
                 `(let ((h ,hform) (w ,vform))
                    (declare (type (unsigned-byte 32) h w))
                    (setq x0 (max x0 (ldb (byte 16 0) h)) x1 (min x1 (ldb (byte 16 16) h))
                          y0 (max y0 (ldb (byte 16 0) w)) y1 (min y1 (ldb (byte 16 16) w))))))
      (when (isa.sm53::mx-is :3d isa.sm53::set-clear-surface-control isa.sm53::use-clear-rect isa.sm53::true ctl)
        (cut (isa.sm53::reg-3d ch isa.sm53::set-clear-rect-horizontal)
             (isa.sm53::reg-3d ch isa.sm53::set-clear-rect-vertical)))
      (when (and (isa.sm53::mx-is :3d isa.sm53::set-clear-surface-control isa.sm53::use-scissor0 isa.sm53::true ctl)
                 (= (isa.sm53:mxf :3d isa.sm53::set-scissor-enable isa.sm53::v
                                  (isa.sm53::reg-3d ch isa.sm53::set-scissor-enable 0))
                    1))
        (cut (isa.sm53::reg-3d ch isa.sm53::set-scissor-horizontal 0)
             (isa.sm53::reg-3d ch isa.sm53::set-scissor-vertical 0)))
      (when (isa.sm53::mx-is :3d isa.sm53::set-clear-surface-control isa.sm53::use-viewport-clip0 isa.sm53::true ctl)
        (let ((h (isa.sm53::reg-3d ch isa.sm53::set-viewport-clip-horizontal 0))
              (w (isa.sm53::reg-3d ch isa.sm53::set-viewport-clip-vertical 0)))
          (declare (type (unsigned-byte 32) h w))
          (cut (logior (ldb (byte 16 0) h)
                       (ash (ldb (byte 16 0) (+ (ldb (byte 16 0) h) (ldb (byte 16 16) h))) 16))
               (logior (ldb (byte 16 0) w)
                       (ash (ldb (byte 16 0) (+ (ldb (byte 16 0) w) (ldb (byte 16 16) w))) 16))))))
    (when (= smask 0)
      (setq aspects (logand aspects (lognot 4))))
    (mxgfx-sync ch gfx (gfx-ref gfx primitive topology))
    (gfx-clear-masked gfx aspects (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::mrt-select v) mask
                      (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 0))
                      (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 1))
                      (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 2))
                      (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 3))
                      (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-z-clear-value))
                      (isa.sm53::reg-3d ch isa.sm53::set-stencil-clear-value)
                      x0 y0 (if (> x1 x0) (- x1 x0) 0) (if (> y1 y0) (- y1 y0) 0))
    (setf (gfx-ref gfx clear stencil-mask) smask
          (gfx-ref gfx clear layer) layer))
  1)

(defun mxgfx-nv-color-texfmt (nv-fmt)
  "Map Horizon NvColorFormat (1 A8B8G8R8, 2 X8B8G8R8, 3 A8R8G8B8, 4 R5G6B5, 5 A8B8G8R8_SRGB) to canonical texfmt code."
  (declare (type (unsigned-byte 32) nv-fmt))
  (case nv-fmt
    (1 (isa.sm53::mx-color-texfmt (isa.sm53:mxv :3d isa.sm53::set-color-target-format isa.sm53::v isa.sm53::a8b8g8r8)))
    (2 (isa.sm53::mx-color-texfmt (isa.sm53:mxv :3d isa.sm53::set-color-target-format isa.sm53::v isa.sm53::x8b8g8r8)))
    (3 (isa.sm53::mx-color-texfmt (isa.sm53:mxv :3d isa.sm53::set-color-target-format isa.sm53::v isa.sm53::a8r8g8b8)))
    (4 (isa.sm53::mx-color-texfmt (isa.sm53:mxv :3d isa.sm53::set-color-target-format isa.sm53::v isa.sm53::r5g6b5)))
    (5 (isa.sm53::mx-color-texfmt (isa.sm53:mxv :3d isa.sm53::set-color-target-format isa.sm53::v isa.sm53::a8bl8gl8rl8)))
    (otherwise 0)))

(defun mxgfx-flip (gfx buffer address width height pitch nv-fmt)
  "Emit an abstract core:gfx flip for display buffer BUFFER using canonical texfmt for NV-FMT."
  (declare (type gfx gfx) (type (unsigned-byte 8) buffer)
           (type (unsigned-byte 64) address) (type (unsigned-byte 32) width height pitch nv-fmt))
  (gfx-flip gfx buffer address width height pitch (mxgfx-nv-color-texfmt nv-fmt))
  nil)

(defun mxgfx-dispatch (gfx x y z block-x block-y block-z shared-memory &optional (base-x 0) (base-y 0) (base-z 0))
  "Emit a direct core:gfx compute dispatch with workgroup dimensions and shared memory size."
  (declare (type gfx gfx) (type (unsigned-byte 32) x y z block-x block-y block-z shared-memory base-x base-y base-z))
  (setf (gfx-ref gfx dispatch block-x) block-x
        (gfx-ref gfx dispatch block-y) block-y
        (gfx-ref gfx dispatch block-z) block-z
        (gfx-ref gfx dispatch shared-memory) shared-memory)
  (gfx-dispatch gfx x y z)
  (setf (gfx-ref gfx dispatch base-x) base-x
        (gfx-ref gfx dispatch base-y) base-y
        (gfx-ref gfx dispatch base-z) base-z)
  nil)

(defun mxgfx-dispatch-indirect (gfx buffer offset block-x block-y block-z shared-memory)
  "Emit an indirect core:gfx compute dispatch with workgroup dimensions and shared memory size."
  (declare (type gfx gfx) (type (unsigned-byte 64) buffer offset)
           (type (unsigned-byte 32) block-x block-y block-z shared-memory))
  (setf (gfx-ref gfx dispatch block-x) block-x
        (gfx-ref gfx dispatch block-y) block-y
        (gfx-ref gfx dispatch block-z) block-z
        (gfx-ref gfx dispatch shared-memory) shared-memory)
  (gfx-dispatch-indirect gfx buffer offset)
  nil)

;;; ---- backend-neutral shader & resource interface helpers -------------------------------------------

(defun mxgfx-attr-types (gfx)
  "Packed 64-bit numeric-kind mask (2 bits per attribute 0..31: 0 float, 1 uint, 2 sint) from GFX."
  (declare (type gfx gfx))
  (let ((mask 0))
    (declare (type (unsigned-byte 64) mask))
    (dotimes (i 32 mask)
      (when (= (gfx-ref gfx vertex-attribute i enable) 1)
        (let ((nk (mxgfx-texfmt-num-kind (gfx-ref gfx vertex-attribute i format))))
          (declare (type (unsigned-byte 32) nk))
          (when (/= nk 0)
            (setq mask (logior mask (ash nk (* 2 i))))))))))

(defun mxgfx-rt-types (gfx)
  "Packed 16-bit numeric-kind mask (2 bits per color target 0..7: 0 float, 1 uint, 2 sint) from GFX."
  (declare (type gfx gfx))
  (let ((mask 0)
        (n (min 8 (gfx-ref gfx color-target count))))
    (declare (type (unsigned-byte 32) mask n))
    (dotimes (i n mask)
      (let ((nk (mxgfx-texfmt-num-kind (gfx-ref gfx color-target i format))))
        (declare (type (unsigned-byte 32) nk))
        (when (/= nk 0)
          (setq mask (logior mask (ash nk (* 2 i)))))))))

(defun mxgfx-index-bytes (itype)
  "Byte width (1, 2, or 4) of canonical core:gfx INDEX-TYPE code."
  (declare (type (unsigned-byte 8) itype))
  (cond ((= itype (gfx-code index-type uint8)) 1)
        ((= itype (gfx-code index-type uint16)) 2)
        (t 4)))

(defun mxgfx-topology-direct-p (topology)
  "1 when canonical TOPOLOGY can draw without tessellation or geometry stages, 0 for patch/adjacency."
  (declare (type (unsigned-byte 8) topology))
  (if (or (= topology (gfx-code topology patch-list))
          (= topology (gfx-code topology line-list-with-adjacency))
          (= topology (gfx-code topology line-strip-with-adjacency))
          (= topology (gfx-code topology triangle-list-with-adjacency))
          (= topology (gfx-code topology triangle-strip-with-adjacency)))
      0
      1))

;;; ---- bindless texture handle descriptors & constant-buffer evaluation ------------------------------

(defun mxgfx-btag-make (mode op bank1 off1 bank2 off2 imm)
  "Encode a bindless texture handle descriptor into u64: bit 63=1, 60..62 mode, 59 op, 0..18 bank1|off1, 20..51."
  (declare (type (unsigned-byte 8) mode op bank1 bank2)
           (type (unsigned-byte 32) off1 off2 imm))
  (logior (ash 1 63)
          (ash (logand mode 7) 60)
          (ash (logand op 1) 59)
          (logand bank1 31)
          (ash (logand off1 #x3FFF) 5)
          (if (or (= mode 3) (= mode 4))
              (ash (logand imm #xFFFFFFFF) 20)
              (logior (ash (logand bank2 31) 20) (ash (logand off2 #x3FFF) 25)))))

(defun mxgfx-btag-mode (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 3 60) tag))
(defun mxgfx-btag-op (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 1 59) tag))
(defun mxgfx-btag-bank1 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 5 0) tag))
(defun mxgfx-btag-off1 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 14 5) tag))
(defun mxgfx-btag-bank2 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 5 20) tag))
(defun mxgfx-btag-off2 (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 14 25) tag))
(defun mxgfx-btag-imm (tag) (declare (type (unsigned-byte 64) tag)) (ldb (byte 32 20) tag))

(defun mxgfx-combine-tags (op t1 t2)
  "Combine two bindless handle tags T1 and T2 by OP (0 OR, 1 ADD), returning 0 when unrepresentable."
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 64) t1 t2))
  (when (or (= t1 0) (= t2 0)) (return-from mxgfx-combine-tags 0))
  (let ((m1 (mxgfx-btag-mode t1)) (m2 (mxgfx-btag-mode t2)))
    (declare (type (unsigned-byte 8) m1 m2))
    (when (and (= m1 3) (= m2 3))
      (let* ((a (mxgfx-btag-imm t1)) (b (mxgfx-btag-imm t2))
             (v (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF)))
        (declare (type (unsigned-byte 32) a b v))
        (return-from mxgfx-combine-tags (mxgfx-btag-make 3 0 0 0 0 0 v))))
    (when (and (= m2 3) (= (mxgfx-btag-imm t2) 0)) (return-from mxgfx-combine-tags t1))
    (when (and (= m1 3) (= (mxgfx-btag-imm t1) 0)) (return-from mxgfx-combine-tags t2))
    (when (and (= m1 3) (/= m2 3))
      (let ((tmp t1)) (setq t1 t2 t2 tmp m1 m2 m2 3)))
    (cond ((and (= m1 1) (= m2 1))
           (mxgfx-btag-make 2 op (mxgfx-btag-bank1 t1) (mxgfx-btag-off1 t1)
                            (mxgfx-btag-bank1 t2) (mxgfx-btag-off1 t2) 0))
          ((and (= m1 1) (= m2 3))
           (mxgfx-btag-make 4 op (mxgfx-btag-bank1 t1) (mxgfx-btag-off1 t1) 0 0 (mxgfx-btag-imm t2)))
          ((and (= m1 4) (= m2 3) (= (mxgfx-btag-op t1) op))
           (let* ((a (mxgfx-btag-imm t1)) (b (mxgfx-btag-imm t2))
                  (v (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF)))
             (declare (type (unsigned-byte 32) a b v))
             (mxgfx-btag-make 4 op (mxgfx-btag-bank1 t1) (mxgfx-btag-off1 t1) 0 0 v)))
          (t 0))))

(defun mxgfx-cbuf-word (gfx stage bank word-off)
  "Read 32-bit word WORD-OFF from GFX's constant buffer (bind group for STAGE, slot BANK) via GMMU, or 0."
  (declare (type gfx gfx) (type (unsigned-byte 32) stage bank word-off))
  (let* ((grp (cond ((= stage (gfx-code shade-stage fragment)) 4)
                    ((= stage (gfx-code shade-stage tess-control)) 1)
                    ((= stage (gfx-code shade-stage tess-eval)) 2)
                    ((= stage (gfx-code shade-stage geometry)) 3)
                    (t 0)))
         (slot (+ (* grp 18) bank)))
    (declare (type (unsigned-byte 32) grp slot))
    (when (>= bank 18) (return-from mxgfx-cbuf-word 0))
    (let ((addr (gfx-ref gfx constant-buffer slot address))
          (sz (gfx-ref gfx constant-buffer slot size))
          (off (* word-off 4)))
      (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) sz off))
      (if (or (= addr 0) (< sz (+ off 4)))
          0
          (isa.sm53:mx-read32 (+ addr off))))))

(defun mxgfx-eval-bindless (gfx stage tag)
  "Evaluate bindless handle descriptor TAG against GFX's bound constant buffers -> u32 handle."
  (declare (type gfx gfx) (type (unsigned-byte 32) stage) (type (unsigned-byte 64) tag))
  (let ((mode (mxgfx-btag-mode tag))
        (op (mxgfx-btag-op tag)))
    (declare (type (unsigned-byte 8) mode op))
    (cond ((= mode 1)
           (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank1 tag) (mxgfx-btag-off1 tag)))
          ((= mode 2)
           (let ((a (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank1 tag) (mxgfx-btag-off1 tag)))
                 (b (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank2 tag) (mxgfx-btag-off2 tag))))
             (declare (type (unsigned-byte 32) a b))
             (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF)))
          ((= mode 3)
           (mxgfx-btag-imm tag))
          ((= mode 4)
           (let ((a (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank1 tag) (mxgfx-btag-off1 tag)))
                 (b (mxgfx-btag-imm tag)))
             (declare (type (unsigned-byte 32) a b))
             (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF)))
          (t 0))))

;;; ---- block-linear mip geometry & program hashing ---------------------------------------------------

(defun mxgfx-mip-bh (bh rows level)
  "Per-mip block-linear height (log2 GOBs) for level LEVEL with ROWS texel rows."
  (declare (type (unsigned-byte 32) bh rows level))
  (let ((b bh))
    (declare (type (unsigned-byte 32) b))
    (when (> level 0)
      (loop while (and (> b 0) (<= rows (ash 4 b)))
            do (setq b (- b 1))))
    b))

(defun mxgfx-mip-bd (bd depth level)
  "Per-mip block-linear depth (log2 GOBs) for level LEVEL with DEPTH slices."
  (declare (type (unsigned-byte 32) bd depth level))
  (let ((b bd))
    (declare (type (unsigned-byte 32) b))
    (when (> level 0)
      (loop while (and (> b 0) (<= depth (ash 1 (- b 1))))
            do (setq b (- b 1))))
    b))

(defun mxgfx-target-span (width height pitch layout tile-mode bpp)
  "Guest memory byte span of a render target (linear or block-linear)."
  (declare (type (unsigned-byte 32) width height pitch layout tile-mode bpp))
  (if (= layout (gfx-code texture-layout block-linear))
      (let ((wb (if (> pitch 0) pitch (* width bpp)))
            (bh (logand tile-mode #xF))
            (bd (logand (ash tile-mode -4) #xF)))
        (declare (type (unsigned-byte 32) wb bh bd))
        (isa.sm53:mx-bl-size wb height 1 bh bd))
      (* (if (> pitch 0) pitch (* width bpp)) height)))

(defun mxgfx-code-hash (h gva words)
  "FNV-1a 64-bit hash over WORDS 32-bit shader words at GPU address GVA."
  (declare (type (unsigned-byte 64) h gva) (type (unsigned-byte 32) words))
  (let ((acc h))
    (declare (type (unsigned-byte 64) acc))
    (dotimes (i words acc)
      (setq acc (wrap 64 (* (logxor acc (isa.sm53:mx-read32 (+ gva (* i 4)))) #x100000001B3))))))

(defun mxgfx-program-hash (b-gva b-words a-gva a-words)
  "Combined FNV-1a 64-bit hash for a program (B-GVA/B-WORDS, optional VertexA prefix A-GVA/A-WORDS)."
  (declare (type (unsigned-byte 64) b-gva a-gva) (type (unsigned-byte 32) b-words a-words))
  (let ((h (mxgfx-code-hash #xCBF29CE484222325 b-gva b-words)))
    (declare (type (unsigned-byte 64) h))
    (if (= a-gva 0)
        h
        (mxgfx-code-hash (wrap 64 (* (logxor h #x9E3779B97F4A7C15) #x100000001B3)) a-gva a-words))))
