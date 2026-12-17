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
      #:mxgfx-reset-defaults #:mxgfx-sync-targets #:mxgfx-sync-viewports #:mxgfx-sync-raster
      #:mxgfx-sync-tests #:mxgfx-sync-blend #:mxgfx-sync-input
      #:mxgfx-sync-constants #:mxgfx-sync-stream-out #:mxgfx-sync-condition
      #:mxgfx-sync-texture #:mxgfx-sync
      #:mxgfx-normalize-viewports #:mxgfx-copy #:mxgfx-clamp-rect #:mxgfx-init-overlay-gfx
      #:+mxgfx-va-limit+ #:mxgfx-valid-va-p #:mxgfx-clamp-span #:mxgfx-decode-pb-header
      ;; abstract core:gfx operations (draw, draw-indirect, clear, clear-masked, flip, dispatch)
      #:mxgfx-draw #:mxgfx-draw-indirect #:mxgfx-clear #:mxgfx-clear-masked
      #:mxgfx-clear-surface #:mxgfx-nv-color-texfmt #:mxgfx-nv-color-bpp #:mxgfx-decode-nv-pixel #:mxgfx-flip
      #:mxgfx-dispatch #:mxgfx-dispatch-indirect
      ;; format and numeric-type classification (compile-time derived from core:*texfmts*)
      #:mxgfx-texfmt-num-kind #:mxgfx-texfmt-bytes
      #:mxgfx-attr-types #:mxgfx-rt-types #:mxgfx-bound-rt-types
      #:mxgfx-index-bytes #:mxgfx-topology-direct-p
      ;; bindless texture handle descriptors and constant-buffer evaluation
      #:mxgfx-btag-make #:mxgfx-btag-mode #:mxgfx-btag-op
      #:mxgfx-btag-bank1 #:mxgfx-btag-off1 #:mxgfx-btag-bank2 #:mxgfx-btag-off2
      #:mxgfx-btag-imm #:mxgfx-combine-tags
      #:mxgfx-stage-cbuf-group #:mxgfx-cbuf-word #:mxgfx-eval-bindless #:mxgfx-unit-handle
      #:mxgfx-stage-unit-range #:mxgfx-prog-key #:mxgfx-part-words #:mxgfx-pack-unit-word
      ;; block-linear mip geometry and program hashing
      #:mxgfx-mip-bh #:mxgfx-mip-bd #:mxgfx-target-span
      #:mxgfx-code-hash #:mxgfx-program-hash #:mxgfx-sph-read #:mxgfx-sph-prepare #:mxgfx-load-shader-part
      ;; guest GMMU memory access, hashing, texture geometry, stencil classification, and max vertex
      #:mxgfx-read8 #:mxgfx-read16 #:mxgfx-read32 #:mxgfx-read64
      #:mxgfx-write8 #:mxgfx-write16 #:mxgfx-write32 #:mxgfx-bytes-hash
      #:mxgfx-tex-shape #:mxgfx-tex-comps #:mxgfx-stencil-offset
      #:mxgfx-stencil-component #:mxgfx-reads-stencil-p
      #:mxgfx-tex-dim-kind #:mxgfx-tex-view-type #:mxgfx-tex-cache-key #:mxgfx-batch-cap
      #:mxgfx-surface-row-bytes #:mxgfx-tex-layers #:mxgfx-unit-dim-ok-p
      #:mxgfx-tsc-sampler-key #:mxgfx-with-clamped-sampler #:mxgfx-clear-rect-info
      #:mxgfx-ds-repack-p #:mxgfx-ds-repack-bits
      #:mxgfx-depth-bpp #:mxgfx-depth-wb-info #:mxgfx-wb-depth-texel #:mxgfx-wb-stencil-texel #:mxgfx-wb-color-texel
      #:mxgfx-do-wb-pixels
      #:mxgfx-depth-swizzle-component #:mxgfx-map-swizzle
      #:mxgfx-guest-put #:mxgfx-put-bl-slice #:mxgfx-put-linear-slice #:mxgfx-put-stencil-slice
      #:mxgfx-widen-u8-indices #:mxgfx-bswap-copy
      #:mxgfx-tex-level-geom #:mxgfx-tex-level-bytes #:mxgfx-tex-layer-bytes
      #:mxgfx-surface-va #:mxgfx-tex-src-va #:mxgfx-max-vertex #:mxgfx-index-stage-info
      #:mxgfx-alpha-test-code #:mxgfx-prog-span-hash #:mxgfx-load-shader-parts
      #:mxgfx-pool-ok-p #:mxgfx-tic-peek #:mxgfx-pack-stage-tex-key #:mxgfx-sync-draw-texture
      #:+mxgfx-corner-wrap+ #:+mxgfx-corner-filter+ #:+mxgfx-corner-aniso+
      #:+mxgfx-corner-reduction+ #:+mxgfx-corner-compare+ #:+mxgfx-corner-unnorm+
      #:+mxgfx-corner-target+ #:+mxgfx-corner-ok+
      #:mxgfx-corner-share #:mxgfx-corner-edge #:mxgfx-corner-refusal
      #:mxgfx-region-full-fits-p #:mxgfx-region-band-fits-p #:mxgfx-band-step
      #:mxgfx-region-slice-fits-p #:mxgfx-stage-bl-gob-rows #:mxgfx-stage-bl-slice
      #:mxgfx-sync-gen #:mxgfx-fixed-point-size-p #:mxgfx-vs-swizzle-key
      #:mxgfx-pass-targets-key #:mxgfx-stage-unit-key #:mxgfx-sync-draw-inputs
      #:mxgfx-depth-samples #:mxgfx-raster-samples #:mxgfx-sample-pos-byte #:mxgfx-ms-special-p)
    :isel))

;;; ---- compile-time format classification tables -----------------------------------------------------

(define-texfmt-num-kind-fn mxgfx-texfmt-num-kind
  :min-code isa.sm53::+mx-texfmt-first+
  :doc "Numeric kind of Maxwell texel format CODE: 0 float/norm, 1 uint, 2 sint.")

(define-texfmt-bytes-fn mxgfx-texfmt-bytes
  :min-code isa.sm53::+mx-texfmt-first+
  :doc "Block byte size of Maxwell texel format CODE, or 0 if unknown.")

(define-gfx-copy-fn mxgfx-copy :doc "Copy every field of core:gfx state SRC into DST.")

(defun mxgfx-clamp-rect (gx gy gw gh pw ph)
  "Clamp signed rectangle (GX, GY, GW, GH) against pass bounds PW x PH -> (values x0 y0 cw ch)."
  (declare (type (signed-byte 32) gx gy) (type (unsigned-byte 32) gw gh pw ph))
  (gfx-clamp-rect gx gy gw gh pw ph))

(defun mxgfx-init-overlay-gfx (dst src width height color-fmt color-view vs ps)
  "Configure DST from SRC as a single-target fullscreen/quad overlay pass of WIDTH x HEIGHT."
  (declare (type gfx dst src) (type (unsigned-byte 32) width height color-fmt)
           (type (unsigned-byte 64) color-view vs ps))
  (gfx-init-overlay-gfx dst src width height color-fmt color-view vs ps))

;;; ---- 40-bit GMMU VA safety bounds, reset defaults, and pushbuffer header decoding ----------------

(defconstant +mxgfx-va-limit+ #x10000000000
  "First out-of-range byte past Maxwell's 40-bit GMMU virtual address space (1 TiB).")

(defun mxgfx-valid-va-p (addr)
  "1 when ADDR is a non-zero 40-bit Maxwell GMMU virtual address, else 0."
  (declare (type (unsigned-byte 64) addr))
  (if (and (/= addr 0) (< addr +mxgfx-va-limit+)) 1 0))

(defun mxgfx-clamp-span (addr size)
  "Clamp byte span [ADDR, ADDR + SIZE) inside Maxwell 40-bit GMMU VA space, returning 0 if invalid or empty."
  (declare (type (unsigned-byte 64) addr size))
  (gfx-clamp-va-span addr size +mxgfx-va-limit+))

(defun mxgfx-finite-f32 (v fallback)
  "Return single-float V when finite, else FALLBACK."
  (declare (type single-float v fallback))
  (gfx-finite-f32 v fallback))

(defun mxgfx-normalize-cmp (ch m val)
  "Write default compare VAL to channel CH register M and its shadow when still 0."
  (declare (type (unsigned-byte 32) ch m val))
  (when (and (< ch isa.sm53::+channels+) (= (isa.sm53::mx-r3d ch m) 0))
    (setf (isa.sm53::mx-r3d ch m) val)
    (when (< m isa.sm53::+m3d-shadow-regs+)
      (setf (isa.sm53::mx-r3d-shadow ch m) val)))
  nil)

(defun mxgfx-reset-defaults (ch)
  "Populate Maxwell 3D reset defaults omitted by mx-3d-reset (e.g. SET_ALPHA_FUNC -> OGL_ALWAYS) on channel CH."
  (declare (type (unsigned-byte 32) ch))
  (when (< ch isa.sm53::+channels+)
    (let ((always (isa.sm53:mxv :3d isa.sm53::set-alpha-func isa.sm53::v isa.sm53::ogl-always)))
      (declare (type (unsigned-byte 32) always))
      (mxgfx-normalize-cmp ch (isa.sm53:mxr :3d isa.sm53::set-alpha-func) always)
      (mxgfx-normalize-cmp ch (isa.sm53:mxr :3d isa.sm53::set-depth-func) always)
      (mxgfx-normalize-cmp ch (isa.sm53:mxr :3d isa.sm53::set-stencil-func) always)
      (mxgfx-normalize-cmp ch (isa.sm53:mxr :3d isa.sm53::set-back-stencil-func) always)))
  nil)

(defun mxgfx-decode-pb-header (w)
  "Decode Maxwell pushbuffer header word W -> packed u64:
   bits 0..11 method, 12..14 subchannel, 16..28 trailing payload word count (0 for old modes 0/2 and inline mode 4),
   32..34 mode, bit 61 inline, bit 62 old-mode skipped (non-zero W in modes 0/2 e.g. 0x0001FFF0), bit 63 active."
  (declare (type (unsigned-byte 32) w))
  (let ((mode (isa.sm53:pb-header-mode w))
        (sub (isa.sm53:pb-header-subchannel w))
        (m (isa.sm53:pb-header-method w))
        (cnt (isa.sm53:pb-header-count w)))
    (declare (type (unsigned-byte 32) mode sub m cnt))
    (cond ((or (= mode isa.sm53:+pb-increasing+)
               (= mode isa.sm53:+pb-non-increasing+)
               (= mode isa.sm53:+pb-increase-once+))
           (logior (ash 1 63) (ash mode 32) (ash cnt 16) (ash sub 12) m))
          ((= mode isa.sm53:+pb-inline+)
           (logior (ash 1 63) (ash 1 61) (ash mode 32) (ash sub 12) m))
          (t
           ;; Old Fermi modes (0/2) carry no trailing data words in Maxwell streams; never consume following methods.
           (logior (if (/= w 0) (ash 1 62) 0) (ash mode 32) (ash sub 12) m)))))

;;; ---- state synchronization (channel 3D registers -> core:gfx) --------------------------------------

(defun mxgfx-sync-targets (ch gfx)
  "Sync Maxwell color targets, depth-stencil target, and pass bounds of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-targets ch gfx)
  (dotimes (i 8)
    (when (>= (gfx-ref gfx attachment i address) +mxgfx-va-limit+)
      (setf (gfx-ref gfx attachment i address) 0)))
  (when (>= (gfx-ref gfx depth-attachment address) +mxgfx-va-limit+)
    (setf (gfx-ref gfx depth-attachment address) 0))
  nil)

(defun mxgfx-clamp01 (v)
  "Clamp single-float V to [0.0, 1.0], mapping NaN to 0.0."
  (declare (type single-float v))
  (gfx-clamp01 v))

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
          (macrolet ((freg (r) `(mxgfx-finite-f32 (bits-f32 (isa.sm53::reg-3d ch ,r i)) 0.0))
                     (swz (f) `(isa.sm53:mxf :3d isa.sm53::set-viewport-coordinate-swizzle ,f sw-raw)))
            (let* ((sx (freg isa.sm53::set-viewport-scale-x))
                   (sy (freg isa.sm53::set-viewport-scale-y))
                   (sz (freg isa.sm53::set-viewport-scale-z))
                   (tx (freg isa.sm53::set-viewport-offset-x))
                   (ty (freg isa.sm53::set-viewport-offset-y))
                   (tz (freg isa.sm53::set-viewport-offset-z))
                   (sw-raw (isa.sm53::reg-3d ch isa.sm53::set-viewport-coordinate-swizzle i))
                   (sw (logand sw-raw #x7777))
                 ;; UNVERIFIED: derived from ScarletNX vk/render.c (z_near/z_far fallback when scale_z=offset_z=0).
                   (use-clip (and (= sz 0.0) (= tz 0.0)))
                   (zn (mxgfx-clamp01 (if use-clip
                                          (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-clip-min-z i))
                                          (if from0 tz (- tz sz)))))
                   (zf (mxgfx-clamp01 (if use-clip
                                          (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-viewport-clip-max-z i))
                                          (+ tz sz)))))
              (declare (type single-float sx sy sz tx ty tz zn zf) (type (unsigned-byte 32) sw-raw sw))
              (setf (gfx-ref gfx viewport i x) (- tx sx) (gfx-ref gfx viewport i width) (* 2.0 sx)
                    (gfx-ref gfx viewport i y) (- ty sy) (gfx-ref gfx viewport i height) (* 2.0 sy)
                    (gfx-ref gfx viewport i min-depth) zn (gfx-ref gfx viewport i max-depth) zf
                    (gfx-ref gfx viewport i swizzle-x) (swz isa.sm53::x) (gfx-ref gfx viewport i swizzle-y) (swz isa.sm53::y)
                    (gfx-ref gfx viewport i swizzle-z) (swz isa.sm53::z) (gfx-ref gfx viewport i swizzle-w) (swz isa.sm53::w))
              (when (= sw negy)
                (setf (gfx-ref gfx viewport i y) (+ (gfx-ref gfx viewport i y) (gfx-ref gfx viewport i height))
                      (gfx-ref gfx viewport i height) (- 0.0 (gfx-ref gfx viewport i height))))))
          (setf (gfx-ref gfx viewport i x) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-horizontal isa.sm53::x hz) 1.0)
                (gfx-ref gfx viewport i y) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::y vt) 1.0)
                (gfx-ref gfx viewport i width) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-horizontal isa.sm53::width hz) 1.0)
                (gfx-ref gfx viewport i height) (float (isa.sm53:mxf :3d isa.sm53::set-surface-clip-vertical isa.sm53::height vt) 1.0)
                (gfx-ref gfx viewport i min-depth) 0.0 (gfx-ref gfx viewport i max-depth) 1.0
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
  "Sync Maxwell depth, two-sided stencil, and alpha-test state of channel CH into GFX.
   Normalizes omitted SET_ALPHA_FUNC reset state (0x0000 -> OGL_ALWAYS) when alpha-test is disabled."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (when (and (< ch isa.sm53::+channels+)
             (= (isa.sm53:mxf :3d isa.sm53::set-alpha-test isa.sm53::enable
                              (isa.sm53::reg-3d ch isa.sm53::set-alpha-test))
                0))
    (mxgfx-normalize-cmp ch (isa.sm53:mxr :3d isa.sm53::set-alpha-func)
                         (isa.sm53:mxv :3d isa.sm53::set-alpha-func isa.sm53::v isa.sm53::ogl-always)))
  (isa.sm53::mx-derive-tests ch gfx))

(defun mxgfx-sync-blend (ch gfx)
  "Sync Maxwell per-RT/common blend, write masks, blend constant, and logic-op of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-blend ch gfx))

(defun mxgfx-stage-prog (ch slot)
  "Address of enabled 3D pipeline program slot SLOT of channel CH within 40-bit GMMU space, or 0."
  (declare (type (unsigned-byte 32) ch slot))
  (if (= (isa.sm53:mxf :3d isa.sm53::set-pipeline-shader isa.sm53::enable
                       (isa.sm53::reg-3d ch isa.sm53::set-pipeline-shader slot))
         1)
      (let ((addr (isa.sm53::mx-program-address ch slot)))
        (declare (type (unsigned-byte 64) addr))
        (if (= (mxgfx-valid-va-p addr) 1) addr 0))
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
             (size (if (= on 1) (mxgfx-clamp-span start (isa.sm53::mx-vertex-stream-size ch s start)) 0))
             (buf-ok (and (= on 1) (/= size 0))))
        (declare (type (unsigned-byte 32) f on) (type (unsigned-byte 64) start size))
        (when (= on 1) (setq top (+ s 1)))
        (setf (gfx-ref gfx vertex-binding s stride) (if (= on 1) (isa.sm53:mxf :3d isa.sm53::set-vertex-stream-a-format isa.sm53::stride f) 0)
              (gfx-ref gfx vertex-binding s input-rate) (if (= (isa.sm53:mxf :3d isa.sm53::set-vertex-stream-instance-a isa.sm53::is-instanced
                                                                             (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-instance-a s))
                                                               1)
                                                            (gfx-code input-rate instance)
                                                            (gfx-code input-rate vertex))
              (gfx-ref gfx vertex-binding s divisor) (isa.sm53::reg-3d ch isa.sm53::set-vertex-stream-a-frequency s)
              (gfx-ref gfx vertex-buffer s address) (if buf-ok start 0)
              (gfx-ref gfx vertex-buffer s size) (if buf-ok size 0))))
    (setf (gfx-ref gfx vertex-binding count) top)
    (dotimes (i 32)
      (let* ((a (isa.sm53::reg-3d ch isa.sm53::set-vertex-attribute-a i))
             (active (isa.sm53::mx-is :3d isa.sm53::set-vertex-attribute-a isa.sm53::source isa.sm53::active a))
             (stream (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::stream a))
             (code (isa.sm53::mx-vertex-texfmt
                     (logior (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::component-bit-widths a)
                             (ash (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::numerical-type a) 6)
                             (ash (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::swap-r-and-b a) 9)))))
        (declare (type (unsigned-byte 32) a stream code))
        (when (and active (or (= code 0) (>= stream 16))) (isa.sm53::mx-undrawn 5))
        (let ((ok (and active (/= code 0) (< stream 16))))
          (setf (gfx-ref gfx vertex-attribute i enable) (if ok 1 0)
                (gfx-ref gfx vertex-attribute i binding) (if ok stream 0)
                (gfx-ref gfx vertex-attribute i offset) (if ok (isa.sm53:mxf :3d isa.sm53::set-vertex-attribute-a isa.sm53::offset a) 0)
                (gfx-ref gfx vertex-attribute i format) (if ok code 0)))))
    (let* ((start (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-index-buffer-a)
                                     (isa.sm53::reg-3d ch isa.sm53::set-index-buffer-b)))
           (span (mxgfx-clamp-span start (isa.sm53::mx-index-buffer-size ch start))))
      (declare (type (unsigned-byte 64) start span))
      (setf (gfx-ref gfx index address) (if (= span 0) 0 start)
            (gfx-ref gfx index size) span
            (gfx-ref gfx index type) (isa.sm53::mx-value-case :3d isa.sm53::set-index-buffer-e isa.sm53::index-size
                                           (isa.sm53:mxf :3d isa.sm53::set-index-buffer-e isa.sm53::index-size
                                                         (isa.sm53::reg-3d ch isa.sm53::set-index-buffer-e))
                                         ((isa.sm53::one-byte) (gfx-code index-type uint8))
                                         ((isa.sm53::two-bytes) (gfx-code index-type uint16))
                                         (otherwise (gfx-code index-type uint32))))))
  nil)

(defun mxgfx-sync-constants (ch gfx)
  "Sync Maxwell 5x18 constant-buffer bindings of channel CH into GFX, clamping spans to 40-bit GMMU space."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (isa.sm53::mx-derive-constants ch gfx)
  (dotimes (i 90)
    (let* ((addr (gfx-ref gfx constant-buffer i address))
           (sz (gfx-ref gfx constant-buffer i size))
           (span (mxgfx-clamp-span addr sz)))
      (declare (type (unsigned-byte 64) addr sz span))
      (if (= span 0)
          (setf (gfx-ref gfx constant-buffer i address) 0
                (gfx-ref gfx constant-buffer i size) 0)
          (when (< span sz)
            (setf (gfx-ref gfx constant-buffer i size) span)))))
  nil)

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
             (stride (isa.sm53::reg-3d ch isa.sm53::set-stream-out-control-stride i))
             (span (if (and (= en 1) (= on 1)) (mxgfx-clamp-span addr sz) 0))
             (active (/= span 0)))
        (declare (type (unsigned-byte 32) on sz off stride) (type (unsigned-byte 64) addr span))
        (setf (gfx-ref gfx stream-out-buffer i buffer) (if active addr 0)
              (gfx-ref gfx stream-out-buffer i address) (if active addr 0)
              (gfx-ref gfx stream-out-buffer i offset) (if active (min off (wrap 32 span)) 0)
              (gfx-ref gfx stream-out-buffer i size) (if active span 0)
              (gfx-ref gfx stream-out-buffer i stride) (if active stride 0)))))
  nil)

(defun mxgfx-sync-condition (ch gfx)
  "Sync Maxwell conditional rendering predicate state of channel CH into GFX."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (let* ((ov (isa.sm53:mxf :3d isa.sm53::set-render-enable-override isa.sm53::mode
                           (isa.sm53::reg-3d ch isa.sm53::set-render-enable-override)))
         (c (isa.sm53:mxf :3d isa.sm53::set-render-enable-c isa.sm53::mode
                          (isa.sm53::reg-3d ch isa.sm53::set-render-enable-c)))
         (addr (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-render-enable-a)
                                  (isa.sm53::reg-3d ch isa.sm53::set-render-enable-b)))
         (mode (cond ((= ov (isa.sm53:mxv :3d isa.sm53::set-render-enable-override isa.sm53::mode isa.sm53::always-render))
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
                      (gfx-code condition-mode not-equal))
                     (t (gfx-code condition-mode always))))
         (needs-addr (and (/= mode (gfx-code condition-mode always))
                          (/= mode (gfx-code condition-mode never))
                          (= (mxgfx-valid-va-p addr) 1))))
    (declare (type (unsigned-byte 32) ov c) (type (unsigned-byte 8) mode) (type (unsigned-byte 64) addr))
    (setf (gfx-ref gfx condition address) (if needs-addr addr 0)
          (gfx-ref gfx condition buffer) (if needs-addr addr 0)
          (gfx-ref gfx condition offset) 0
          (gfx-ref gfx condition invert) (if (= mode (gfx-code condition-mode not-equal)) 1 0)
          (gfx-ref gfx condition mode) mode))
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
    (let* ((w (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::width-minus-one)))
           (ttype (isa.sm53::mxt :tic-bl h isa.sm53::texture-type))
           (ht (if (or (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d))
                       (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d-array)))
                   1
                   (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::height-minus-one))))
           (dp (if (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::three-d))
                   (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::depth-minus-one))
                   1))
           (lvls (let ((mx (max w ht dp)) (lim 1))
                   (declare (type (unsigned-byte 32) mx lim))
                   (loop while (> mx 1) do (setq mx (ash mx -1) lim (+ lim 1)))
                   (if (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::two-d-no-mipmap))
                       1
                       (min (+ 1 (isa.sm53::mxt :tic-bl h isa.sm53::max-mip-level)) lim))))
           (base-lvl (min (- lvls 1) (isa.sm53::mxt :tic-bl h isa.sm53::res-view-min-mip-level)))
           (pitch (if (= bl 1)
                      (isa.sm53::mx-tex-row-bytes comps w)
                      (ash (isa.sm53::mxt :tic-pitch h isa.sm53::pitch-bits20to5) 5)))
           (addr (if (= bl 1)
                     (logior (ash (isa.sm53::mxt :tic-bl h isa.sm53::address-bits47to32) 32)
                             (ash (isa.sm53::mxt :tic-bl h isa.sm53::address-bits31to9) 9))
                     (logior (ash (isa.sm53::mxt :tic-pitch h isa.sm53::address-bits47to32) 32)
                             (ash (isa.sm53::mxt :tic-pitch h isa.sm53::address-bits31to5) 5)))))
      (declare (type (unsigned-byte 32) w ttype ht dp lvls base-lvl pitch) (type (unsigned-byte 64) addr))
      (when (or (= (mxgfx-valid-va-p addr) 0) (= w 0) (= ht 0) (= dp 0) (= layers 0)
                (and (= bl 0) (= pitch 0)))
        (return-from mxgfx-tic-populate (isa.sm53::mx-tex-refuse gfx u 1)))
      (setf (gfx-ref gfx texture u enable) 1
            (gfx-ref gfx texture u kind) kind
            (gfx-ref gfx texture u format) fmt
            (gfx-ref gfx texture u address) addr
            (gfx-ref gfx texture u layout) (if (= bl 1) (gfx-code texture-layout block-linear) (gfx-code texture-layout linear))
            (gfx-ref gfx texture u tile-mode) (if (= bl 1)
                                                  (logior (isa.sm53::mxt :tic-bl h isa.sm53::gobs-per-block-height)
                                                          (ash (isa.sm53::mxt :tic-bl h isa.sm53::gobs-per-block-depth) 4))
                                                  0)
            (gfx-ref gfx texture u pitch) pitch
            (gfx-ref gfx texture u width) w
            (gfx-ref gfx texture u height) ht
            (gfx-ref gfx texture u depth) dp
            (gfx-ref gfx texture u levels) lvls
            (gfx-ref gfx texture u layers) layers
            (gfx-ref gfx texture u base-layer) 0
            (gfx-ref gfx texture u base-level) base-lvl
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
                                      (isa.sm53::reg-3d ch isa.sm53::set-tex-sampler-pool-b)))
         (tic64 tic)
         (tsc64 tsc))
    (declare (type (unsigned-byte 32) tic tsc) (type (unsigned-byte 64) tic-pool tsc-pool tic64 tsc64))
    (if (or (> tic (isa.sm53:mxf :3d isa.sm53::set-tex-header-pool-c isa.sm53::maximum-index
                                (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-c)))
            (> tsc (isa.sm53:mxf :3d isa.sm53::set-tex-sampler-pool-c isa.sm53::maximum-index
                                (isa.sm53::reg-3d ch isa.sm53::set-tex-sampler-pool-c)))
            (= (mxgfx-valid-va-p tic-pool) 0)
            (= (mxgfx-valid-va-p tsc-pool) 0)
            (> (+ tic-pool (* tic64 32) 32) +mxgfx-va-limit+)
            (> (+ tsc-pool (* tsc64 32) 32) +mxgfx-va-limit+))
        (progn
          (setf (gfx-ref gfx texture u address) 0 (gfx-ref gfx texture u width) 0 (gfx-ref gfx texture u height) 0)
          (isa.sm53::mx-tex-refuse gfx u 5))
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
                 (if (and (= nz 1) (= (mxgfx-valid-va-p (gfx-ref gfx texture u address)) 0))
                     (setq ok (isa.sm53::mx-tex-refuse gfx u 1))
                     (progn
                       (setf (gfx-ref gfx texture u base-level)
                             (if (or (= nz 0) (= buf 1)) 0 (isa.sm53::mxt :tic-bl h isa.sm53::res-view-min-mip-level))
                             (gfx-ref gfx texture u base-layer) 0
                             (gfx-ref gfx texture u layers) 1
                             (gfx-ref gfx texture u samples) ms)
                       (when (and (= nz 1) (= buf 1) (= ttype (isa.sm53::mxtv :tic-bl isa.sm53::texture-type isa.sm53::one-d-buffer)))
                         (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind buffer))))))))
            (if (= ok 1)
                (let ((pre-kind (gfx-ref gfx texture u kind)))
                  (declare (type (unsigned-byte 8) pre-kind))
                  (isa.sm53::mx-tsc-sampler gfx u isa.sm53::*mx-tsc*)
                  (cond ((= pre-kind (gfx-code texture-kind buffer))
                         (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind buffer)))
                        ((= (isa.sm53::mxt :tsc isa.sm53::*mx-tsc* isa.sm53::depth-compare) 1)
                         (cond ((= pre-kind (gfx-code texture-kind d2-array))
                                (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind d2-array-shadow)))
                               ((= pre-kind (gfx-code texture-kind cube-array))
                                (setf (gfx-ref gfx texture u kind) (gfx-code texture-kind cube-array-shadow)))))))
                (setf (gfx-ref gfx texture u address) 0
                      (gfx-ref gfx texture u width) 0
                      (gfx-ref gfx texture u height) 0))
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
  "Flip any negative viewport width/height in GFX into positive extents while adjusting origin x/y and clamping depths."
  (declare (type gfx gfx))
  (gfx-normalize-viewports gfx))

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
  (when (or (not (isa.sm53::mx-render-on-p ch))
            (= (mxgfx-valid-va-p buffer) 0)
            (>= offset (- +mxgfx-va-limit+ buffer)))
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
                       (ash (min #xFFFF (+ (ldb (byte 16 0) h) (ldb (byte 16 16) h))) 16))
               (logior (ldb (byte 16 0) w)
                       (ash (min #xFFFF (+ (ldb (byte 16 0) w) (ldb (byte 16 16) w))) 16))))))
    (when (= smask 0)
      (setq aspects (logand aspects (lognot 4))))
    (let ((cw (if (> x1 x0) (- x1 x0) 0))
          (ch-px (if (> y1 y0) (- y1 y0) 0)))
      (declare (type (unsigned-byte 32) cw ch-px))
      (when (or (= aspects 0) (= cw 0) (= ch-px 0))
        (return-from mxgfx-clear-surface 0))
      (mxgfx-sync ch gfx (gfx-ref gfx primitive topology))
      (gfx-clear-masked gfx aspects (isa.sm53:mxf :3d isa.sm53::clear-surface isa.sm53::mrt-select v) mask
                        (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 0))
                        (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 1))
                        (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 2))
                        (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-color-clear-value 3))
                        (bits-f32 (isa.sm53::reg-3d ch isa.sm53::set-z-clear-value))
                        (isa.sm53::reg-3d ch isa.sm53::set-stencil-clear-value)
                        x0 y0 cw ch-px)
      (setf (gfx-ref gfx clear stencil-mask) smask
            (gfx-ref gfx clear layer) layer)))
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

(defun mxgfx-nv-color-bpp (nv-fmt)
  "Bytes per pixel (2 or 4) for CPU-presentable Horizon NvColorFormat NV-FMT, or 0 if unsupported."
  (declare (type (unsigned-byte 32) nv-fmt))
  (case nv-fmt
    ((1 2 5) 4)
    ((4 6 7) 2)
    (otherwise 0)))

(defun mxgfx-decode-nv-pixel (nv-fmt v)
  "Decode Horizon NvColorFormat pixel V (1 RGBA8, 2 RGBX8, 4 RGB565, 5 BGRA8, 6 RGBA5551, 7 RGBA4444) into packed RGBA8."
  (declare (type (unsigned-byte 32) nv-fmt v))
  (flet ((e5 (c) (logior (ash c 3) (ash c -2))))
    (case nv-fmt
      (1 (wrap 32 v))
      (2 (wrap 32 (logior v #xFF000000)))
      (4 (let ((r (ldb (byte 5 11) v)) (g (ldb (byte 6 5) v)) (b (ldb (byte 5 0) v)))
           (declare (type (unsigned-byte 32) r g b))
           (logior (e5 r) (ash (logior (ash g 2) (ash g -4)) 8) (ash (e5 b) 16) #xFF000000)))
      (5 (logior (logand v #xFF00FF00) (ash (logand v #xFF) 16) (ldb (byte 8 16) v)))
      (6 (let ((r (ldb (byte 5 11) v)) (g (ldb (byte 5 6) v)) (b (ldb (byte 5 1) v))
               (a (if (/= (logand v 1) 0) #xFF000000 0)))
           (declare (type (unsigned-byte 32) r g b a))
           (logior (e5 r) (ash (e5 g) 8) (ash (e5 b) 16) a)))
      (7 (let ((r (* (ldb (byte 4 12) v) 17)) (g (* (ldb (byte 4 8) v) 17))
               (b (* (ldb (byte 4 4) v) 17)) (a (* (ldb (byte 4 0) v) 17)))
           (declare (type (unsigned-byte 32) r g b a))
           (logior r (ash g 8) (ash b 16) (ash a 24))))
      (otherwise 0))))

(defun mxgfx-flip (gfx buffer address width height pitch nv-fmt)
  "Emit an abstract core:gfx flip for display buffer BUFFER using canonical texfmt for NV-FMT."
  (declare (type gfx gfx) (type (unsigned-byte 8) buffer)
           (type (unsigned-byte 64) address) (type (unsigned-byte 32) width height pitch nv-fmt))
  (gfx-flip gfx buffer address width height pitch (mxgfx-nv-color-texfmt nv-fmt))
  nil)

(defun mxgfx-set-dispatch-dims (gfx block-x block-y block-z shared-memory)
  "Set workgroup dimensions and shared memory size on GFX's dispatch state."
  (declare (type gfx gfx) (type (unsigned-byte 32) block-x block-y block-z shared-memory))
  (setf (gfx-ref gfx dispatch block-x) block-x
        (gfx-ref gfx dispatch block-y) block-y
        (gfx-ref gfx dispatch block-z) block-z
        (gfx-ref gfx dispatch shared-memory) shared-memory)
  nil)

(defun mxgfx-dispatch (gfx x y z block-x block-y block-z shared-memory &optional (base-x 0) (base-y 0) (base-z 0))
  "Emit a direct core:gfx compute dispatch with workgroup dimensions and shared memory size."
  (declare (type gfx gfx) (type (unsigned-byte 32) x y z block-x block-y block-z shared-memory base-x base-y base-z))
  (mxgfx-set-dispatch-dims gfx block-x block-y block-z shared-memory)
  (gfx-dispatch gfx x y z)
  (setf (gfx-ref gfx dispatch base-x) base-x
        (gfx-ref gfx dispatch base-y) base-y
        (gfx-ref gfx dispatch base-z) base-z)
  nil)

(defun mxgfx-dispatch-indirect (gfx buffer offset block-x block-y block-z shared-memory)
  "Emit an indirect core:gfx compute dispatch with workgroup dimensions and shared memory size."
  (declare (type gfx gfx) (type (unsigned-byte 64) buffer offset)
           (type (unsigned-byte 32) block-x block-y block-z shared-memory))
  (when (or (= (mxgfx-valid-va-p buffer) 0) (>= offset (- +mxgfx-va-limit+ buffer)))
    (return-from mxgfx-dispatch-indirect nil))
  (mxgfx-set-dispatch-dims gfx block-x block-y block-z shared-memory)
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

(defun mxgfx-bound-rt-types (gfx)
  "Packed 16-bit numeric-kind mask (2 bits per bound color target 0..7 with non-zero attachment address and format)."
  (declare (type gfx gfx))
  (let ((mask 0)
        (n (min 8 (gfx-ref gfx color-target count))))
    (declare (type (unsigned-byte 32) mask n))
    (dotimes (i n mask)
      (when (and (/= (gfx-ref gfx attachment i address) 0)
                 (/= (gfx-ref gfx color-target i format) 0))
        (let ((nk (mxgfx-texfmt-num-kind (gfx-ref gfx color-target i format))))
          (declare (type (unsigned-byte 32) nk))
          (when (/= nk 0)
            (setq mask (logior mask (ash nk (* 2 i))))))))))

(defun mxgfx-index-bytes (itype)
  "Byte width (1, 2, or 4) of canonical core:gfx INDEX-TYPE code."
  (declare (type (unsigned-byte 8) itype))
  (gfx-index-bytes itype))

(defun mxgfx-topology-direct-p (topology)
  "1 when canonical TOPOLOGY can draw without tessellation or geometry stages, 0 for patch/adjacency."
  (declare (type (unsigned-byte 8) topology))
  (gfx-topology-direct-p topology))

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

(defun mxgfx-btag-apply (op a b)
  "Apply bindless handle combine OP (0 OR, 1 ADD) over 32-bit operands A and B."
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) a b))
  (logand (if (= op 0) (logior a b) (+ a b)) #xFFFFFFFF))

(defun mxgfx-combine-tags (op t1 t2)
  "Combine two bindless handle tags T1 and T2 by OP (0 OR, 1 ADD), returning 0 when unrepresentable."
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 64) t1 t2))
  (when (or (= t1 0) (= t2 0)) (return-from mxgfx-combine-tags 0))
  (let ((m1 (mxgfx-btag-mode t1)) (m2 (mxgfx-btag-mode t2)))
    (declare (type (unsigned-byte 8) m1 m2))
    (when (and (= m1 3) (= m2 3))
      (return-from mxgfx-combine-tags
        (mxgfx-btag-make 3 0 0 0 0 0 (mxgfx-btag-apply op (mxgfx-btag-imm t1) (mxgfx-btag-imm t2)))))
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
           (mxgfx-btag-make 4 op (mxgfx-btag-bank1 t1) (mxgfx-btag-off1 t1) 0 0
                            (mxgfx-btag-apply op (mxgfx-btag-imm t1) (mxgfx-btag-imm t2))))
          (t 0))))

(defun mxgfx-stage-cbuf-group (stage)
  "Maxwell bind-group index (0..4) for canonical core:gfx shade-stage STAGE."
  (declare (type (unsigned-byte 32) stage))
  (cond ((= stage (gfx-code shade-stage fragment)) 4)
        ((= stage (gfx-code shade-stage tess-control)) 1)
        ((= stage (gfx-code shade-stage tess-eval)) 2)
        ((= stage (gfx-code shade-stage geometry)) 3)
        (t 0)))

(defun mxgfx-cbuf-word (gfx stage bank word-off)
  "Read 32-bit word WORD-OFF from GFX's constant buffer (bind group for STAGE, slot BANK) via GMMU, or 0."
  (declare (type gfx gfx) (type (unsigned-byte 32) stage bank word-off))
  (when (or (>= bank 18) (>= word-off #x4000))
    (return-from mxgfx-cbuf-word 0))
  (let* ((slot (+ (* (mxgfx-stage-cbuf-group stage) 18) bank))
         (addr (gfx-ref gfx constant-buffer slot address))
         (sz (gfx-ref gfx constant-buffer slot size)))
    (declare (type (unsigned-byte 32) slot sz) (type (unsigned-byte 64) addr))
    (if (gfx-cbuf-span-ok-p addr sz word-off +mxgfx-va-limit+)
        (mxgfx-read32 (+ addr (* word-off 4)))
        0)))

(defun mxgfx-eval-bindless (gfx stage tag)
  "Evaluate bindless handle descriptor TAG against GFX's bound constant buffers -> u32 handle."
  (declare (type gfx gfx) (type (unsigned-byte 32) stage) (type (unsigned-byte 64) tag))
  (let ((mode (mxgfx-btag-mode tag))
        (op (mxgfx-btag-op tag)))
    (declare (type (unsigned-byte 8) mode op))
    (cond ((= mode 1)
           (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank1 tag) (mxgfx-btag-off1 tag)))
          ((or (= mode 2) (= mode 4))
           (mxgfx-btag-apply
            op
            (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank1 tag) (mxgfx-btag-off1 tag))
            (if (= mode 2)
                (mxgfx-cbuf-word gfx stage (mxgfx-btag-bank2 tag) (mxgfx-btag-off2 tag))
                (mxgfx-btag-imm tag))))
          ((= mode 3)
           (mxgfx-btag-imm tag))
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
  (let* ((bl (= layout (gfx-code texture-layout block-linear)))
         (wb (gfx-surface-row-bytes width pitch (not bl) bpp)))
    (declare (type (unsigned-byte 32) wb))
    (if bl
        (isa.sm53:mx-bl-size wb height 1 (logand tile-mode #xF) (logand (ash tile-mode -4) #xF))
        (* (the (unsigned-byte 64) wb) height))))

(defun mxgfx-code-hash (h gva words)
  "FNV-1a 64-bit hash over WORDS 32-bit shader words at GPU address GVA within 40-bit GMMU space."
  (declare (type (unsigned-byte 64) h gva) (type (unsigned-byte 32) words))
  (let ((acc h))
    (declare (type (unsigned-byte 64) acc))
    (when (or (= (mxgfx-valid-va-p gva) 0) (= words 0))
      (return-from mxgfx-code-hash acc))
    (let* ((w64 words)
           (max-w (ash (- +mxgfx-va-limit+ gva) -2))
           (n (if (< w64 max-w) w64 max-w)))
      (declare (type (unsigned-byte 64) w64 max-w n))
      (dotimes (i (wrap 32 n) acc)
        (setq acc (gfx-mix acc (isa.sm53:mx-read32 (+ gva (* i 4)))))))))

(defun mxgfx-program-hash (b-gva b-words a-gva a-words)
  "Combined FNV-1a 64-bit hash for a program (B-GVA/B-WORDS, optional VertexA prefix A-GVA/A-WORDS)."
  (declare (type (unsigned-byte 64) b-gva a-gva) (type (unsigned-byte 32) b-words a-words))
  (let ((h (mxgfx-code-hash +gfx-fnv-offset+ b-gva b-words)))
    (declare (type (unsigned-byte 64) h))
    (if (= a-gva 0)
        h
        (mxgfx-code-hash (gfx-mix h #x9E3779B97F4A7C15) a-gva a-words))))

;;; ---- guest GMMU memory access, hashing, texture geometry, stencil classification, and draw bounds ---

(defun mxgfx-read8 (gva)
  (declare (type (unsigned-byte 64) gva))
  (pt-read isa.sm53::gmmu 8 gva))

(defun mxgfx-write8 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (pt-write isa.sm53::gmmu 8 gva (logand v #xFF))
  nil)

(macrolet ((def-mxgfx-gmem-rw (bits mask limit)
             (let ((rname (intern (format nil "MXGFX-READ~D" bits)))
                   (wname (intern (format nil "MXGFX-WRITE~D" bits)))
                   (bytes (floor bits 8)))
               `(progn
                  (defun ,rname (gva)
                    (declare (type (unsigned-byte 64) gva))
                    (if (and (= (logand gva ,mask) 0) (<= (logand gva #xFFF) ,limit))
                        (pt-read isa.sm53::gmmu ,bits gva)
                        (let ((acc 0))
                          (declare (type (unsigned-byte 32) acc))
                          (dotimes (k ,bytes acc)
                            (setq acc (logior acc (ash (mxgfx-read8 (wrap 64 (+ gva k))) (* 8 k))))))))
                  (defun ,wname (gva v)
                    (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
                    (if (and (= (logand gva ,mask) 0) (<= (logand gva #xFFF) ,limit))
                        (pt-write isa.sm53::gmmu ,bits gva (logand v ,(1- (ash 1 bits))))
                        (dotimes (k ,bytes)
                          (mxgfx-write8 (wrap 64 (+ gva k)) (logand (ash v (* -8 k)) #xFF))))
                    nil)))))
  (def-mxgfx-gmem-rw 16 1 #xFFE)
  (def-mxgfx-gmem-rw 32 3 #xFFC))

(defun mxgfx-read64 (gva)
  (declare (type (unsigned-byte 64) gva))
  (logior (mxgfx-read32 gva) (ash (mxgfx-read32 (wrap 64 (+ gva 4))) 32)))

(defun mxgfx-bytes-hash (gva bytes)
  "64-bit FNV-1a hash of BYTES bytes starting at guest GPU VA GVA."
  (declare (type (unsigned-byte 64) gva bytes))
  (let ((h +gfx-fnv-offset+)
        (done 0)
        (cur-gva gva)
        (n (wrap 32 bytes)))
    (declare (type (unsigned-byte 64) h cur-gva) (type (unsigned-byte 32) done n))
    (loop while (< done n) do
      (let* ((rem (- #x1000 (logand cur-gva #xFFF)))
             (chunk (min (- n done) rem))
             (cpu (isa.sm53::gmmu-translate cur-gva))
             (pos 0))
        (declare (type (unsigned-byte 32) rem chunk pos) (type (unsigned-byte 64) cpu))
        (if (= cpu 0)
            (progn
              (loop while (<= (+ pos 4) chunk) do
                (setq h (wrap 64 (* h +gfx-fnv-prime+)) pos (+ pos 4)))
              (loop while (< pos chunk) do
                (setq h (wrap 64 (* h +gfx-fnv-prime+)) pos (+ pos 1))))
            (let ((pa (ldb (byte 39 0) cpu)))
              (declare (type (unsigned-byte 64) pa))
              (loop while (and (< pos chunk) (/= (logand (+ pa pos) 3) 0)) do
                (setq h (gfx-mix h (wmem-read 8 (+ pa pos))) pos (+ pos 1)))
              (loop while (<= (+ pos 4) chunk) do
                (setq h (gfx-mix h (wmem-read 32 (+ pa pos))) pos (+ pos 4)))
              (loop while (< pos chunk) do
                (setq h (gfx-mix h (wmem-read 8 (+ pa pos))) pos (+ pos 1)))))
        (setq done (+ done chunk) cur-gva (wrap 64 (+ cur-gva chunk)))))
    h))

(defun mxgfx-tex-shape (kind)
  "Decode canonical texture KIND -> (values d3-p cube-p)."
  (declare (type (unsigned-byte 8) kind))
  (values (gfx-texture-3d-p kind) (gfx-texture-cube-p kind)))

(defun mxgfx-tex-comps (code)
  "TIC components code for canonical texture format CODE."
  (declare (type (unsigned-byte 32) code))
  (logand (isa.sm53::mx-texfmt-gpu code) #x7F))

(defun mxgfx-stencil-offset (comps)
  "Guest byte offset of the stencil byte within a texel of TIC COMPONENTS code COMPS, or -1 if none."
  (declare (type (unsigned-byte 32) comps))
  (case comps (#x29 0) (#x2B 3) (#x30 4) (otherwise -1)))

(defun mxgfx-stencil-component (comps)
  "Canonical component-swizzle of the stencil channel in TIC COMPONENTS code COMPS, or 0 for none."
  (declare (type (unsigned-byte 32) comps))
  (case comps
    ((#x0E #x29) (gfx-code component-swizzle r))
    ((#x0D #x2B #x30) (gfx-code component-swizzle g))
    (otherwise 0)))

(defun mxgfx-reads-stencil-p (gfx u comps)
  "Non-nil when unit U of GFX samples the stencil channel of a depth/stencil format."
  (declare (type gfx gfx) (type (unsigned-byte 32) u comps))
  (let ((sc (mxgfx-stencil-component comps)))
    (declare (type (unsigned-byte 32) sc))
    (and (/= sc 0) (= (gfx-ref gfx texture u swizzle-r) sc))))

(defun mxgfx-tex-level-geom (comps w h d level)
  "Compute mip LEVEL dimensions and guest pitch/rows -> (values lw lh ld lwb lrows)."
  (declare (type (unsigned-byte 32) comps w h d level))
  (let* ((lw (max 1 (ash w (- level))))
         (lh (max 1 (ash h (- level))))
         (ld (max 1 (ash d (- level))))
         (lwb (isa.sm53::mx-tex-row-bytes comps lw))
         (lrows (isa.sm53::mx-tex-block-rows comps lh)))
    (declare (type (unsigned-byte 32) lw lh ld lwb lrows))
    (values lw lh ld lwb lrows)))

(defun mxgfx-tex-level-bytes (comps w h d bl pitch bh bd level)
  "Guest byte size of mip LEVEL of a texture W x H x D."
  (declare (type (unsigned-byte 32) comps w h d pitch bh bd level))
  (multiple-value-bind (lw lh ld lwb lrows) (mxgfx-tex-level-geom comps w h d level)
    (declare (ignore lw lh) (type (unsigned-byte 32) ld lwb lrows))
    (if bl
        (isa.sm53:mx-bl-size lwb lrows ld (gfx-bl-level-bh lrows bh) (gfx-bl-level-bd d bd level))
        (* (if (= pitch 0) lwb pitch) lrows ld))))

(defun mxgfx-unit-handle (gfx ch stage tag word)
  "Resolve Maxwell texture/sampler handle word for STAGE from bindless TAG or constant buffer WORD."
  (declare (type gfx gfx) (type (unsigned-byte 32) ch word) (type (unsigned-byte 8) stage)
           (type (unsigned-byte 64) tag))
  (if (= tag 0)
      (let ((bank (isa.sm53:mxf :3d isa.sm53::set-bindless-texture isa.sm53::constant-buffer-slot-select
                                (isa.sm53::reg-3d ch isa.sm53::set-bindless-texture)))
            (w (logand word #xFFFF)))
        (declare (type (unsigned-byte 32) bank w))
        (mxgfx-cbuf-word gfx stage bank w))
      (mxgfx-eval-bindless gfx stage tag)))

(defun mxgfx-ds-repack-p (comps)
  "Non-nil when TIC COMPONENTS code COMPS requires 32-bit depth/stencil unpack on upload."
  (declare (type (unsigned-byte 32) comps))
  (or (= comps #x29) (= comps #x2A) (= comps #x2B) (= comps #x30)))

(defun mxgfx-ds-repack-bits (comps raw32)
  "Extract 24-bit depth bits from guest depth/stencil word RAW32 for TIC COMPONENTS COMPS."
  (declare (type (unsigned-byte 32) comps raw32))
  (case comps
    (#x29 (ldb (byte 24 8) raw32))
    ((#x2A #x2B) (logand raw32 #xFFFFFF))
    (otherwise raw32)))

(defun mxgfx-depth-bpp (mxfmt)
  "Guest bytes per pixel for Maxwell depth/stencil surface format MXFMT."
  (declare (type (unsigned-byte 32) mxfmt))
  (case (isa.sm53::mx-texfmt-gpu mxfmt) (#x13 2) (#x17 1) (#x19 8) (otherwise 4)))

(defun mxgfx-depth-wb-info (mxfmt)
  "Guest depth/stencil writeback geometry for MXFMT -> (values zcode d-hbpp s-hbpp)."
  (declare (type (unsigned-byte 32) mxfmt))
  (let ((zcode (isa.sm53::mx-texfmt-gpu mxfmt)))
    (declare (type (unsigned-byte 32) zcode))
    (values zcode
            (case zcode (#x13 2) (#x17 0) (otherwise 4))
            (case zcode ((#x14 #x16 #x17 #x19) 1) (otherwise 0)))))

(defun mxgfx-wb-depth-texel (zcode dst raw-d d32f-p)
  "Write back one host depth sample RAW-D into guest surface address DST for Maxwell ZCODE."
  (declare (type (unsigned-byte 32) zcode raw-d) (type (unsigned-byte 64) dst))
  (case zcode
    (#x13 (mxgfx-write16 dst raw-d))
    ((#x0A #x19) (mxgfx-write32 dst raw-d))
    (otherwise
     (let ((d24 (if d32f-p
                    (let ((f (min 1.0 (max 0.0 (bits-f32 raw-d)))))
                      (ldb (byte 24 0) (fcvt-to-int :f32 :rne (f32-bits (* f 16777215.0)) 0 #xFFFFFF)))
                    (logand raw-d #xFFFFFF))))
       (declare (type (unsigned-byte 32) d24))
       (case zcode
         (#x14 (mxgfx-write32 dst (logior (ash d24 8) (mxgfx-read8 dst))))
         (#x16 (mxgfx-write32 dst (logior d24 (ash (mxgfx-read8 (wrap 64 (+ dst 3))) 24))))
         (otherwise (mxgfx-write32 dst d24))))))
  nil)

(defun mxgfx-wb-stencil-texel (zcode dst s)
  "Write back one host stencil byte S into guest surface address DST for Maxwell ZCODE."
  (declare (type (unsigned-byte 32) zcode s) (type (unsigned-byte 64) dst))
  (case zcode
    ((#x14 #x17) (mxgfx-write8 dst s))
    (#x19 (mxgfx-write32 (wrap 64 (+ dst 4)) s))
    (#x16 (mxgfx-write8 (wrap 64 (+ dst 3)) s)))
  nil)

(defun mxgfx-depth-swizzle-component (s sc stencil-p &optional (stencil-chan (gfx-code component-swizzle g)))
  "Map canonical swizzle channel S of a depth/stencil texture given stencil channel SC and STENCIL-P."
  (declare (type (unsigned-byte 32) s sc stencil-chan))
  (gfx-depth-swizzle-component s sc stencil-p stencil-chan))

(defmacro mxgfx-map-swizzle (gfx u s-var pack-fn &body map-expr)
  "Evaluate MAP-EXPR across the 4 swizzle channels of GFX texture U and combine via PACK-FN."
  `(gfx-map-swizzle ,gfx ,u ,s-var ,pack-fn ,@map-expr))

(defmacro mxgfx-guest-put (put32-fn put8-fn off gva bytes)
  "Copy BYTES from guest GPU VA GVA via PUT32-FN / PUT8-FN starting at offset OFF, zeroing unmapped pages."
  `(gpu-page-walk (,gva ,bytes isa.sm53::gmmu-translate pa pos :off ,off :off-var cur-off)
     :unmap-w (,put32-fn (wrap 32 (+ cur-off pos)) 0)
     :unmap-b (,put8-fn (wrap 32 (+ cur-off pos)) 0)
     :word-form (,put32-fn (wrap 32 (+ cur-off pos)) (wmem-read 32 (+ pa pos)))
     :byte-form (,put8-fn (wrap 32 (+ cur-off pos)) (wmem-read 8 (+ pa pos)))))

(defmacro mxgfx-put-bl-slice (put32-fn put8-fn off gva wb rows z0 batch-d full-rows bh bd)
  "Detile block-linear slice range [Z0, Z0 + BATCH-D) at GVA into upload offset OFF via PUT32-FN / PUT8-FN."
  `(let ((fast (if (and (= (logand ,gva 3) 0) (= (logand ,wb 3) 0)) 1 0)))
     (declare (type (unsigned-byte 8) fast))
     (dotimes (zi ,batch-d)
       (let ((z (+ ,z0 zi)))
         (declare (type (unsigned-byte 32) z))
         (dotimes (y ,rows)
           (let ((row-off (wrap 32 (+ ,off (* (+ (* zi ,rows) y) ,wb)))))
             (declare (type (unsigned-byte 32) row-off))
             (if (/= fast 0)
                 (let ((x 0))
                   (declare (type (unsigned-byte 32) x))
                   (loop while (< x ,wb) do
                     (,put32-fn (wrap 32 (+ row-off x))
                                (mxgfx-read32 (wrap 64 (+ ,gva (isa.sm53::mx-bl-offset x y z ,wb ,full-rows ,bh ,bd)))))
                     (setq x (+ x 4))))
                 (dotimes (x ,wb)
                   (,put8-fn (wrap 32 (+ row-off x))
                             (mxgfx-read8 (wrap 64 (+ ,gva (isa.sm53::mx-bl-offset x y z ,wb ,full-rows ,bh ,bd)))))))))))))

(defmacro mxgfx-put-linear-slice (put32-fn put8-fn off level-gva z0 batch-d lrows lwb lpitch)
  "Copy linear mip slice range [Z0, Z0 + BATCH-D) from LEVEL-GVA into upload offset OFF."
  `(if (= ,lpitch ,lwb)
       (mxgfx-guest-put ,put32-fn ,put8-fn ,off (wrap 64 (+ ,level-gva (* ,z0 ,lpitch ,lrows)))
                        (wrap 32 (* ,batch-d ,lwb ,lrows)))
       (dotimes (zi ,batch-d)
         (let ((z (+ ,z0 zi)))
           (declare (type (unsigned-byte 32) z))
           (dotimes (y ,lrows)
             (mxgfx-guest-put ,put32-fn ,put8-fn (wrap 32 (+ ,off (* (+ (* zi ,lrows) y) ,lwb)))
                              (wrap 64 (+ ,level-gva (* (+ (* z ,lrows) y) ,lpitch))) ,lwb))))))

(defmacro mxgfx-widen-u8-indices (put16-fn off iaddr icnt)
  "Widen ICNT 8-bit guest indices at IADDR to 16-bit values via PUT16-FN starting at OFF."
  `(dotimes (k ,icnt)
     (,put16-fn (wrap 32 (+ ,off (* 2 k))) (mxgfx-read8 (wrap 64 (+ ,iaddr k))))))

(defmacro mxgfx-bswap-copy (bytes xfm put8-fn read8-fn dst-base src-base)
  "Copy BYTES bytes from SRC-BASE to DST-BASE reversing each XFM-byte group."
  `(loop for k from 0 below ,bytes by ,xfm do
     (dotimes (b ,xfm)
       (,put8-fn (wrap 32 (+ ,dst-base k b))
                 (,read8-fn (wrap 64 (+ ,src-base k (- ,xfm 1 b))))))))

(defun mxgfx-sph-read (gva out)
  "Read the 20-dword Maxwell SPH header at GPU address GVA into OUT."
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (20)) out))
  (dotimes (i 20) (setf (aref out i) (mxgfx-read32 (wrap 64 (+ gva (* 4 i))))))
  out)

(defun mxgfx-sph-prepare (a b sph-a sph-b sph-out stage iface in-map in-scale out-word out-reg)
  "Read SPH headers for program B (and optional VertexA prefix A) and derive stage interface -> 1 or 0."
  (declare (type (unsigned-byte 64) a b)
           (type (simple-array (unsigned-byte 32) (20)) sph-a sph-b sph-out)
           (type (unsigned-byte 8) stage) (type shade-iface iface)
           (type (simple-array (unsigned-byte 16) (256)) in-map in-scale)
           (type (simple-array (unsigned-byte 16) (128)) out-word out-reg))
  (mxgfx-sph-read b sph-b)
  (if (= a 0)
      (dotimes (i 20) (setf (aref sph-out i) (aref sph-b i)))
      (isa.sm53::mx-sph-dual (mxgfx-sph-read a sph-a) sph-b sph-out))
  (isa.sm53::mx-sph-iface sph-out stage iface in-map in-scale out-word out-reg))

(defmacro mxgfx-load-shader-part (gva code-arr entry-arr end-arr slot base words)
  "Load WORDS 64-bit SM53 instruction words from GPU VA GVA+80 into CODE-ARR[BASE..] and record entry/end."
  `(progn
     (dotimes (i ,words)
       (setf (aref ,code-arr (+ ,base i))
             (logior (mxgfx-read32 (wrap 64 (+ ,gva 80 (* 8 i))))
                     (ash (mxgfx-read32 (wrap 64 (+ ,gva 84 (* 8 i)))) 32))))
     (setf (aref ,entry-arr ,slot) ,base
           (aref ,end-arr ,slot) (+ ,base ,words))))

(defmacro mxgfx-load-shader-parts (a b half code-arr entry-arr end-arr)
  "Load SM53 program B (and optional VertexA prefix A) into CODE-ARR/ENTRY-ARR/END-ARR -> part count."
  (let ((k (gensym "K")))
    `(let ((,k 0))
       (declare (type (unsigned-byte 32) ,k))
       (unless (= ,a 0)
         (mxgfx-load-shader-part ,a ,code-arr ,entry-arr ,end-arr 0 0 ,half)
         (setq ,k 1))
       (mxgfx-load-shader-part ,b ,code-arr ,entry-arr ,end-arr ,k (* ,k ,half) ,half)
       (+ ,k 1))))

(defun mxgfx-prog-span-hash (a b hdr stride half why fpc last-e last-last first-last)
  "Compute read dword counts, FNV-1a program hash, and VA span -> (values wb wa hash lo span)."
  (declare (type (unsigned-byte 64) a b)
           (type (unsigned-byte 32) hdr stride half why fpc last-e last-last first-last))
  (let* ((wb (cond ((= why 0) (+ hdr (* stride (+ 1 (- last-last last-e)))))
                   ((= why 255) hdr)
                   (t (+ hdr (* stride (+ 1 (min (- half 1) (if (>= fpc last-e) (- fpc last-e) 15))))))))
         (wa (cond ((or (= a 0) (= why 255)) hdr)
                   ((= why 0) (+ hdr (* stride (+ 1 first-last))))
                   (t (+ hdr (* stride (+ 1 (min (- half 1) (if (< fpc half) fpc 15))))))))
         (hash (mxgfx-program-hash b wb a wa))
         (lo (if (= a 0) b (min a b)))
         (hi (if (= a 0) (+ b (* 4 wb)) (max (+ a (* 4 wa)) (+ b (* 4 wb))))))
    (declare (type (unsigned-byte 32) wb wa) (type (unsigned-byte 64) hash lo hi))
    (values wb wa hash lo (- hi lo))))

(defun mxgfx-tex-layer-bytes (comps w h d levels bl pitch bh bd &optional (is-3d (> d 1)) (shrink-l0 t))
  "Guest byte stride from one array/cube layer to the next across LEVELS mip levels."
  (declare (type (unsigned-byte 32) comps w h d levels pitch bh bd))
  (let ((ed (if is-3d d 1))
        (sz 0))
    (declare (type (unsigned-byte 32) ed) (type (unsigned-byte 64) sz))
    (dotimes (l levels)
      (setq sz (+ sz (if (or shrink-l0 (not bl))
                         (mxgfx-tex-level-bytes comps w h ed bl pitch bh bd l)
                         (multiple-value-bind (lw lh ld lwb lrows) (mxgfx-tex-level-geom comps w h ed l)
                           (declare (ignore lw lh) (type (unsigned-byte 32) ld lwb lrows))
                           (isa.sm53:mx-bl-size lwb lrows ld (mxgfx-mip-bh bh lrows l)
                                                (if is-3d (mxgfx-mip-bd bd ld l) 0)))))))
    (if (and bl (not is-3d) (> levels 1))
        (let* ((rows0 (isa.sm53::mx-tex-block-rows comps h))
               (abh (if shrink-l0 (gfx-bl-level-bh rows0 bh) bh))
               (al (ash 512 abh)))
          (declare (type (unsigned-byte 32) rows0 abh) (type (unsigned-byte 64) al))
          (* (floor (+ sz al -1) al) al))
        sz)))

(defun mxgfx-surface-va (gva gx gy bpp wb h bh bd linear-p)
  "Guest VA of pixel (GX, GY) in a linear or block-linear 2D surface."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) gx gy bpp wb h bh bd linear-p))
  (if (/= linear-p 0)
      (wrap 64 (+ gva (* gy wb) (* gx bpp)))
      (wrap 64 (+ gva (isa.sm53::mx-bl-offset (* gx bpp) gy 0 wb h bh bd)))))

(defun mxgfx-tex-src-va (level-gva x y z gbytes lwb lrows lpitch bl lbh lbd)
  "Guest VA of block/texel (X, Y, Z) within a texture mip level."
  (declare (type (unsigned-byte 64) level-gva)
           (type (unsigned-byte 32) x y z gbytes lwb lrows lpitch lbh lbd))
  (wrap 64 (+ level-gva
              (if bl
                  (isa.sm53::mx-bl-offset (* x gbytes) y z lwb lrows lbh lbd)
                  (+ (* z lpitch lrows) (* y lpitch) (* x gbytes))))))

(defun mxgfx-max-vertex (gfx)
  "Upper bound on referenced vertex index (+ 1) from GFX direct/indexed draw state."
  (declare (type gfx gfx))
  (if (/= (gfx-ref gfx draw kind) (gfx-code draw-kind indexed))
      (the (unsigned-byte 32) (min #x100000 (+ (the (unsigned-byte 64) (gfx-ref gfx draw first))
                                                (max 1 (gfx-ref gfx draw count)))))
      (let* ((iaddr (gfx-ref gfx index address))
             (itype (gfx-ref gfx index type))
             (elem (mxgfx-index-bytes itype))
             (base (wrap 64 (+ iaddr (* (the (unsigned-byte 64) (gfx-ref gfx draw first)) elem))))
             (icnt (gfx-ref gfx draw count))
             (mx 0))
        (declare (type (unsigned-byte 8) itype) (type (unsigned-byte 32) elem icnt mx)
                 (type (unsigned-byte 64) iaddr base))
        (when (or (= (mxgfx-valid-va-p iaddr) 0) (= icnt 0))
          (return-from mxgfx-max-vertex 1))
        (when (> icnt 65536)
          (return-from mxgfx-max-vertex 65536))
        (dotimes (k icnt)
          (let* ((a (wrap 64 (+ base (* (the (unsigned-byte 64) k) elem))))
                 (idx (cond ((= itype (gfx-code index-type uint8)) (mxgfx-read8 a))
                            ((= itype (gfx-code index-type uint16)) (mxgfx-read16 a))
                            (t (mxgfx-read32 a)))))
            (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) idx))
            (when (> idx mx)
              (setq mx idx))))
        (the (unsigned-byte 32)
             (min #x100000 (+ (the (unsigned-byte 64) (max 0 (gfx-ref gfx draw vertex-offset))) mx 1))))))

(defun mxgfx-stage-unit-range (stage)
  "Texture unit window (values base count) for Maxwell shader STAGE."
  (declare (type (unsigned-byte 8) stage))
  (if (= stage (gfx-code shade-stage vertex)) (values 16 4) (values 0 16)))

(defun mxgfx-prog-key (stage base-key tex-types)
  "Pack program translation cache key from STAGE, vertex/RT BASE-KEY, and per-unit TEX-TYPES."
  (declare (type (unsigned-byte 8) stage)
           (type (unsigned-byte 32) base-key)
           (type (unsigned-byte 64) tex-types))
  (if (= stage (gfx-code shade-stage vertex))
      (logior base-key (ash (ldb (byte 8 32) tex-types) 32))
      (logior base-key (ash (ldb (byte 32 0) tex-types) 16))))

(defun mxgfx-part-words (entry last)
  "Translated shader word span including 20-dword SPH header for part ENTRY..LAST."
  (declare (type (unsigned-byte 32) entry last))
  (+ 20 (* 2 (- last entry -1))))

(defun mxgfx-pack-unit-word (tw flags dim)
  "Pack texture unit word, sample flags, and dimension into a 32-bit progs unit descriptor."
  (declare (type (unsigned-byte 32) tw flags dim))
  (logior (logand tw #xFFFF) (ash flags 16) (ash dim 24)))

(defun mxgfx-tex-dim-kind (d3 is-cube)
  "Encode texture dimension class (0=2D, 2=3D, 4=cube)."
  (cond (d3 2) (is-cube 4) (t 0)))

(defun mxgfx-tex-view-type (d3 is-cube is-array)
  "Encode SRV view-type (0=2D, 1=3D, 2=cube, 4=2D-array)."
  (cond (d3 1) (is-cube 2) (is-array 4) (t 0)))

(defun mxgfx-tex-cache-key (tile layers srgb-bit is-cube)
  "Pack texcache tile-key from TILE mode, LAYERS, SRGB-BIT, and IS-CUBE."
  (declare (type (unsigned-byte 32) tile layers) (type (unsigned-byte 8) srgb-bit))
  (logior tile (ash (if (> layers 1) (logand layers #xFFFF) 0) 8)
          (ash srgb-bit 24) (ash (if is-cube 1 0) 25)))

(defun mxgfx-batch-cap (ring-slice stage-limit up st)
  "Maximum depth slices per upload batch bounded by RING-SLICE and STAGE-LIMIT."
  (declare (type (unsigned-byte 64) ring-slice stage-limit up st))
  (max 1 (min (floor ring-slice (max 1 up)) (floor stage-limit (max 1 st)))))

(defun mxgfx-index-stage-info (gfx)
  "Validate and size indexed draw span of GFX -> (values ok itype icnt iaddr u8-p bytes)."
  (declare (type gfx gfx))
  (let* ((itype (gfx-ref gfx index type))
         (elem (mxgfx-index-bytes itype))
         (icnt (gfx-ref gfx draw count))
         (first-idx (gfx-ref gfx draw first))
         (base-va (gfx-ref gfx index address))
         (iaddr (wrap 64 (+ base-va (* (the (unsigned-byte 64) first-idx) elem))))
         (u8-p (= itype (gfx-code index-type uint8)))
         (bytes64 (* (the (unsigned-byte 64) icnt) (if u8-p 2 elem)))
         (ok (and (/= (mxgfx-valid-va-p base-va) 0) (> icnt 0) (<= bytes64 #xFFFFFFFF))))
    (declare (type (unsigned-byte 8) itype)
             (type (unsigned-byte 32) elem icnt first-idx)
             (type (unsigned-byte 64) base-va iaddr bytes64))
    (values ok itype icnt iaddr u8-p (if ok (the (unsigned-byte 32) bytes64) 0))))

(defmacro mxgfx-put-stencil-slice (put8-fn sat level-gva z0 batch-d lw lh gbytes lwb lrows lpitch bl lbh lbd st-off)
  "Extract and stage stencil bytes for depth/stencil mip slice range [Z0, Z0 + BATCH-D)."
  `(dotimes (zi ,batch-d)
     (let ((z (+ ,z0 zi)))
       (declare (type (unsigned-byte 32) z))
       (dotimes (y ,lh)
         (dotimes (x ,lw)
           (,put8-fn
            (wrap 32 (+ ,sat x (* y ,lw) (* zi ,lw ,lh)))
            (mxgfx-read8 (wrap 64 (+ (mxgfx-tex-src-va ,level-gva x y z ,gbytes ,lwb ,lrows ,lpitch ,bl ,lbh ,lbd)
                                      ,st-off)))))))))

(defmacro mxgfx-wb-color-texel (hpp xfm get-fn dst src)
  "Write back one host color texel of HPP bytes (transform XFM) from staging offset SRC into guest VA DST."
  `(if (= ,xfm 0)
       (case ,hpp
         (1 (mxgfx-write8 ,dst (,get-fn ,src 1)))
         (2 (mxgfx-write16 ,dst (,get-fn ,src 2)))
         (otherwise
          (loop for k from 0 below ,hpp by 4 do
            (mxgfx-write32 (wrap 64 (+ ,dst k)) (,get-fn (wrap 32 (+ ,src k)) 4)))))
       (macrolet ((rd8 (off) `(,',get-fn (wrap 32 ,off) 1)))
         (mxgfx-bswap-copy ,hpp ,xfm mxgfx-write8 rd8 ,dst ,src))))

(defmacro mxgfx-do-wb-pixels ((tile-w max-h img w h bpp plane gva sbpp wb bh bd linear-p dst idx
                               frame-fn read-fn flush-fn wait-fn)
                              &body body)
  "Read back surface IMG into guest VA GVA in TILE-W x MAX-H tiles, evaluating BODY per texel with DST and IDX."
  (let ((ym (gensym "YM")) (xm (gensym "XM")))
    `(let ((ty 0) (,ym ,max-h) (,xm ,tile-w))
       (declare (type (unsigned-byte 32) ty ,ym ,xm))
       (loop while (< ty ,h) do
         (let ((th (min ,ym (- ,h ty))) (tx 0))
           (declare (type (unsigned-byte 32) th tx))
           (loop while (< tx ,w) do
             (let ((tw (min ,xm (- ,w tx))))
               (declare (type (unsigned-byte 32) tw))
               (,frame-fn)
               (when (= (,read-fn ,img tx ty tw th 0 ,bpp ,plane) 0)
                 (,flush-fn)
                 (,wait-fn)
                 (dotimes (y th)
                   (dotimes (x tw)
                     (let ((,dst (mxgfx-surface-va ,gva (+ tx x) (+ ty y) ,sbpp ,wb ,h ,bh ,bd ,linear-p))
                           (,idx (+ x (* y tw))))
                       (declare (type (unsigned-byte 32) ,idx) (type (unsigned-byte 64) ,dst))
                       ,@body))))
               (setq tx (+ tx tw))))
           (setq ty (+ ty th)))))))

(defun mxgfx-surface-row-bytes (width pitch linear-p bpp)
  "Byte stride of one surface row given WIDTH, PITCH, LINEAR-P (0/1), and BPP."
  (declare (type (unsigned-byte 32) width pitch linear-p bpp))
  (gfx-surface-row-bytes width pitch (= linear-p 1) bpp))

(defun mxgfx-tex-layers (d3 is-cube raw-d)
  "Layer count of a texture given D3, IS-CUBE, and RAW-D depth/layers field."
  (declare (type (unsigned-byte 32) raw-d))
  (cond (is-cube 6) ((not d3) (max 1 raw-d)) (t 1)))

(defun mxgfx-unit-dim-ok-p (d3 is-cube is-array dim &optional (arrayed is-array))
  "Non-nil when texture shape (D3, IS-CUBE, IS-ARRAY) matches shader sample dimension DIM and ARRAYED."
  (declare (type (unsigned-byte 8) dim))
  (and (not (and is-array d3))
       (eq d3 (= dim (gfx-code shade-dim dim-3d)))
       (eq is-cube (= dim (gfx-code shade-dim dim-cube)))
       (eq (not is-array) (not arrayed))))

(defun mxgfx-tsc-sampler-key (force-cmp int-p tsc)
  "64-bit FNV-1a key for FORCE-CMP, INT-P, and 8-word Maxwell TSC descriptor array TSC."
  (declare (type (unsigned-byte 8) force-cmp int-p)
           (type (simple-array (unsigned-byte 32) (8)) tsc))
  (let ((key (gfx-mix +gfx-fnv-offset+ (logior force-cmp (ash int-p 8)))))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i 8 key)
      (setq key (gfx-mix key (aref tsc i))))))

(defmacro mxgfx-with-clamped-sampler (gfx u force-cmp int-p &body body)
  "Temporarily clamp sampler U in GFX for FORCE-CMP / INT-P while evaluating BODY, then restore."
  (let ((sc (gensym "SC")) (sn (gensym "SN")) (sg (gensym "SG")) (sp (gensym "SP")) (sa (gensym "SA"))
        (sau (gensym "SAU")) (sav (gensym "SAV")) (saw (gensym "SAW")))
    `(let ((,sc (gfx-ref ,gfx sampler ,u compare-enable))
           (,sn (gfx-ref ,gfx sampler ,u min-filter))
           (,sg (gfx-ref ,gfx sampler ,u mag-filter))
           (,sp (gfx-ref ,gfx sampler ,u mipmap-mode))
           (,sa (gfx-ref ,gfx sampler ,u anisotropy))
           (,sau (gfx-ref ,gfx sampler ,u address-u))
           (,sav (gfx-ref ,gfx sampler ,u address-v))
           (,saw (gfx-ref ,gfx sampler ,u address-w)))
       (declare (type (unsigned-byte 8) ,sc ,sn ,sg ,sp ,sau ,sav ,saw) (type single-float ,sa))
       (when (or (= ,force-cmp 0) (/= ,int-p 0))
         (setf (gfx-ref ,gfx sampler ,u compare-enable) 0))
       (when (/= ,int-p 0)
         (setf (gfx-ref ,gfx sampler ,u min-filter) (gfx-code filter nearest)
               (gfx-ref ,gfx sampler ,u mag-filter) (gfx-code filter nearest)
               (gfx-ref ,gfx sampler ,u anisotropy) 1.0)
         (when (= ,sp (gfx-code mipmap-mode linear))
           (setf (gfx-ref ,gfx sampler ,u mipmap-mode) (gfx-code mipmap-mode nearest)))
         (when (= ,sau (gfx-code address-mode clamp-to-border))
           (setf (gfx-ref ,gfx sampler ,u address-u) (gfx-code address-mode clamp-to-edge)))
         (when (= ,sav (gfx-code address-mode clamp-to-border))
           (setf (gfx-ref ,gfx sampler ,u address-v) (gfx-code address-mode clamp-to-edge)))
         (when (= ,saw (gfx-code address-mode clamp-to-border))
           (setf (gfx-ref ,gfx sampler ,u address-w) (gfx-code address-mode clamp-to-edge))))
       (prog1 (progn ,@body)
         (setf (gfx-ref ,gfx sampler ,u compare-enable) ,sc
               (gfx-ref ,gfx sampler ,u min-filter) ,sn
               (gfx-ref ,gfx sampler ,u mag-filter) ,sg
               (gfx-ref ,gfx sampler ,u mipmap-mode) ,sp
               (gfx-ref ,gfx sampler ,u anisotropy) ,sa
               (gfx-ref ,gfx sampler ,u address-u) ,sau
               (gfx-ref ,gfx sampler ,u address-v) ,sav
               (gfx-ref ,gfx sampler ,u address-w) ,saw)))))

(defun mxgfx-clear-rect-info (gfx)
  "Compute clamped clear rectangle and active masks -> (values x0 y0 cw ch pw ph cmask aspects)."
  (declare (type gfx gfx))
  (let* ((cmask (logand (gs clear write-mask) #xF))
         (aspects (logand (gs clear aspects) (if (= (gs clear stencil-mask) 0) (lognot 4) #xFF)))
         (pw (max 1 (gs pass width)))
         (ph (max 1 (gs pass height))))
    (declare (type (unsigned-byte 8) cmask aspects) (type (unsigned-byte 32) pw ph))
    (multiple-value-bind (x0 y0 cw ch-px)
        (mxgfx-clamp-rect (gs clear x) (gs clear y) (gs clear width) (gs clear height) pw ph)
      (values x0 y0 cw ch-px pw ph cmask aspects))))

(defun mxgfx-alpha-test-code (gfx)
  "0 when alpha test is off or ALWAYS, else 1..7 for compare-op 0..6 (NEVER..GREATER-OR-EQUAL)."
  (declare (type gfx gfx))
  (if (= (gfx-ref gfx alpha-test enable) 1)
      (let ((c (logand (gfx-ref gfx alpha-test compare) 7)))
        (declare (type (unsigned-byte 8) c))
        (if (< c 7) (+ c 1) 0))
      0))

(defun mxgfx-pool-ok-p (pool idx)
  "Non-nil when TIC/TSC entry IDX in POOL lies inside Maxwell's 40-bit GMMU VA space."
  (declare (type (unsigned-byte 64) pool) (type (unsigned-byte 32) idx))
  (let ((i64 idx))
    (declare (type (unsigned-byte 64) i64))
    (and (/= (mxgfx-valid-va-p pool) 0) (<= (+ pool (* i64 32) 32) +mxgfx-va-limit+))))

(defun mxgfx-tic-peek (ch tic tic-out)
  "Read TIC entry TIC of channel CH into TIC-OUT -> (values ok code comps taddr swz-r)."
  (declare (type (unsigned-byte 32) ch tic) (type (simple-array (unsigned-byte 32) (8)) tic-out))
  (let ((tic-max (isa.sm53:mxf :3d isa.sm53::set-tex-header-pool-c isa.sm53::maximum-index
                               (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-c)))
        (tic-pool (isa.sm53::mx-addr (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-a)
                                     (isa.sm53::reg-3d ch isa.sm53::set-tex-header-pool-b))))
    (declare (type (unsigned-byte 32) tic-max) (type (unsigned-byte 64) tic-pool))
    (when (or (> tic tic-max) (not (mxgfx-pool-ok-p tic-pool tic)))
      (return-from mxgfx-tic-peek (values nil 0 0 0 0)))
    (isa.sm53::mx-pool-read tic-out tic-pool tic)
    (let* ((hv (isa.sm53::mxt :tic-bl tic-out isa.sm53::header-version))
           (bl (= hv (isa.sm53::mxtv :tic-bl isa.sm53::header-version isa.sm53::select-blocklinear)))
           (buf (= hv (isa.sm53::mxtv :tic-bl isa.sm53::header-version isa.sm53::select-one-d-buffer)))
           (comps (isa.sm53::mxt :tic-bl tic-out isa.sm53::components))
           (rt (isa.sm53::mxt :tic-bl tic-out isa.sm53::r-data-type))
           (code (isa.sm53::mx-texture-texfmt (logior comps (ash rt 7))))
           (taddr (cond (bl (logior (ash (isa.sm53::mxt :tic-bl tic-out isa.sm53::address-bits47to32) 32)
                                    (ash (isa.sm53::mxt :tic-bl tic-out isa.sm53::address-bits31to9) 9)))
                        (buf (logior (ash (isa.sm53::mxt :tic-1d tic-out isa.sm53::address-bits47to32) 32)
                                     (isa.sm53::mxt :tic-1d tic-out isa.sm53::address-bits31to0)))
                        (t (logior (ash (isa.sm53::mxt :tic-pitch tic-out isa.sm53::address-bits47to32) 32)
                                   (ash (isa.sm53::mxt :tic-pitch tic-out isa.sm53::address-bits31to5) 5)))))
           (swz-r (isa.sm53::mx-tic-swizzle (isa.sm53::mxt :tic-bl tic-out isa.sm53::x-source))))
      (declare (type (unsigned-byte 32) hv comps rt code swz-r) (type (unsigned-byte 64) taddr))
      (values t code comps taddr swz-r))))

(defmacro mxgfx-pack-stage-tex-key ((stage u-var word-var unit-word-form bit-base) &body nk-body)
  "Accumulate 2-bit per-unit texture numeric kinds for STAGE starting at BIT-BASE."
  (let ((ubase (gensym "UBASE")) (ucount (gensym "UCOUNT")) (key (gensym "KEY"))
        (k (gensym "K")) (nk (gensym "NK")))
    `(multiple-value-bind (,ubase ,ucount) (mxgfx-stage-unit-range ,stage)
       (let ((,key 0))
         (declare (type (unsigned-byte 32) ,ubase ,ucount) (type (unsigned-byte 64) ,key))
         (dotimes (,k ,ucount ,key)
           (let* ((,u-var (+ ,ubase ,k))
                  (,word-var ,unit-word-form))
             (declare (type (unsigned-byte 32) ,u-var ,word-var))
             (unless (= ,word-var #xFFFFFFFF)
               (let ((,nk (progn ,@nk-body)))
                 (declare (type (unsigned-byte 8) ,nk))
                 (unless (= ,nk 0)
                   (setq ,key (logior ,key (ash ,nk (+ ,bit-base (* 2 ,k))))))))))))))

(defun mxgfx-sync-draw-texture (ch gfx)
  "Synchronize Maxwell 3D target, viewport, raster, depth/alpha test, and blend state for DRAW_TEXTURE."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (mxgfx-sync-targets ch gfx)
  (mxgfx-sync-viewports ch gfx)
  (mxgfx-sync-raster ch gfx)
  (mxgfx-sync-tests ch gfx)
  (mxgfx-sync-blend ch gfx)
  nil)

;;; ---- texture upload window/band/slice sizing & block-linear staging --------------------------------

(defun mxgfx-region-full-fits-p (window bl has-fmt dec-kind tx-mode d size lin-bytes dec-bytes repack-bytes)
  "Non-nil when a texture level region fits in one upload/detile WINDOW without per-slice or per-band splitting."
  (declare (type (unsigned-byte 32) dec-kind tx-mode d)
           (type (unsigned-byte 64) window size lin-bytes dec-bytes repack-bytes))
  (and (<= size (- window 64))
       (<= lin-bytes window)
       (or (not has-fmt) (= tx-mode 0) (<= repack-bytes (- window 64)))
       (or (not bl) (/= dec-kind 0)
           (<= (+ 80 size lin-bytes) window))
       (or (= dec-kind 0)
           (<= (+ (if bl size lin-bytes) (* 256 (+ d 1))
                  (* 4 (logand (+ (floor (+ lin-bytes 3) 4) 3) (lognot 3))) dec-bytes)
               window))))

(defun mxgfx-region-band-fits-p (window bl has-fmt dec-kind tx-mode band-size band-lin band-dec band-repack)
  "Non-nil when a 2D horizontal band fits in one upload/detile WINDOW."
  (declare (type (unsigned-byte 32) dec-kind tx-mode)
           (type (unsigned-byte 64) window band-size band-lin band-dec band-repack))
  (let ((limit (- window 1024)))
    (declare (type (unsigned-byte 64) limit))
    (and (<= band-size limit)
         (<= band-lin limit)
         (or (not has-fmt) (= tx-mode 0) (<= band-repack limit))
         (or (not bl) (/= dec-kind 0)
             (<= (+ 80 band-size band-lin) limit))
         (or (= dec-kind 0)
             (<= (+ (if bl band-size band-lin)
                    (if bl 512 256)
                    (* 4 (logand (+ (floor (+ band-lin 3) 4) 3) (lognot 3)))
                    band-dec)
                 limit)))))

(defun mxgfx-band-step (window bl has-fmt dec-kind tx-mode lw lh lwb lrows lbh fmt-bh out-bpp host-bpp)
  "Choose Y-band height in block-rows for a 2D level; returns (step | gather-flag << 31), or 0 if 1 band cannot fit."
  (declare (type (unsigned-byte 32) dec-kind tx-mode lw lh lwb lrows lbh fmt-bh out-bpp host-bpp)
           (type (unsigned-byte 64) window))
  (let ((lw64 lw) (lwb64 lwb) (out64 out-bpp) (host64 host-bpp))
    (declare (type (unsigned-byte 64) lw64 lwb64 out64 host64))
    (flet ((fits-whole (r)
             (declare (type (unsigned-byte 32) r))
             (let* ((rr (min lrows r))
                    (bh-tex (min lh (* rr fmt-bh)))
                    (r64 rr) (h64 bh-tex)
                    (bsz (if bl (isa.sm53:mx-bl-size lwb rr 1 lbh 0) (* lwb64 r64)))
                    (blin (* lwb64 r64))
                    (bdec (* lw64 h64 out64))
                    (brep (* lw64 h64 host64)))
               (declare (type (unsigned-byte 32) rr bh-tex)
                        (type (unsigned-byte 64) r64 h64 bsz blin bdec brep))
               (mxgfx-region-band-fits-p window bl has-fmt dec-kind tx-mode bsz blin bdec brep)))
           (fits-gob (r)
             (declare (type (unsigned-byte 32) r))
             (let* ((rr (min lrows r))
                    (bh-tex (min lh (* rr fmt-bh)))
                    (r64 rr) (h64 bh-tex)
                    (bsz (isa.sm53:mx-bl-size lwb rr 1 0 0))
                    (blin (* lwb64 r64))
                    (bdec (* lw64 h64 out64))
                    (brep (* lw64 h64 host64)))
               (declare (type (unsigned-byte 32) rr bh-tex)
                        (type (unsigned-byte 64) r64 h64 bsz blin bdec brep))
               (mxgfx-region-band-fits-p window t has-fmt dec-kind tx-mode bsz blin bdec brep))))
      (cond
        ((not bl)
         (let ((step (min lrows (max 1 (floor (+ lrows 63) 64)))))
           (declare (type (unsigned-byte 32) step))
           (when (< step 256) (setq step (min lrows 256)))
           (loop while (and (> step 1) (not (fits-whole step)))
                 do (setq step (ash step -1)))
           (if (fits-whole step) step 0)))
        ((= tx-mode 0)
         (let ((unit (ash 8 lbh)))
           (declare (type (unsigned-byte 32) unit))
           (if (fits-whole unit)
               (let ((step unit))
                 (declare (type (unsigned-byte 32) step))
                 (loop while (and (< step lrows) (<= (* 2 step) lrows) (fits-whole (* 2 step)))
                       do (setq step (* 2 step)))
                 step)
               (if (fits-gob 8)
                   (let ((step 8))
                     (declare (type (unsigned-byte 32) step))
                     (loop while (and (< step lrows) (<= (* 2 step) lrows) (fits-gob (* 2 step)))
                           do (setq step (* 2 step)))
                     (logior step #x80000000))
                   0))))
        (t
         (let ((step (min lrows 256)))
           (declare (type (unsigned-byte 32) step))
           (loop while (and (> step 1) (not (fits-gob step)))
                 do (setq step (ash step -1)))
           (if (fits-gob step) (logior step #x80000000) 0)))))))

(defun mxgfx-region-slice-fits-p (window bl has-fmt dec-kind tx-mode d slice-size slice-lin-bytes slice-dec-bytes slice-repack-bytes)
  "Non-nil when a 3D level region can be uploaded one Z slice at a time within WINDOW."
  (declare (type (unsigned-byte 32) dec-kind tx-mode d)
           (type (unsigned-byte 64) window slice-size slice-lin-bytes slice-dec-bytes slice-repack-bytes))
  (and (> d 1)
       (<= slice-size (- window 64))
       (<= slice-lin-bytes window)
       (or (not has-fmt) (= tx-mode 0) (<= slice-repack-bytes (- window 64)))
       (or (not bl) (/= dec-kind 0)
           (<= (+ 80 slice-size slice-lin-bytes) window))
       (or (= dec-kind 0)
           (<= (+ (if bl slice-size slice-lin-bytes)
                  (if bl 512 256)
                  (* 4 (logand (+ (floor (+ slice-lin-bytes 3) 4) 3) (lognot 3)))
                  slice-dec-bytes)
               window))))

(defmacro mxgfx-stage-bl-gob-rows (put-fn dst-at gva wb bh gy0 ngobs)
  "Gather NGOBS GOB-rows starting at GY0 from a 2D bd=0 block-linear surface into bh=0 layout at DST-AT via PUT-FN."
  (let ((da (gensym "DA")) (gv (gensym "GV")) (w (gensym "WB")) (b (gensym "BH"))
        (y0 (gensym "GY0")) (ng (gensym "NG"))
        (gobs-x (gensym "GX")) (block-bytes (gensym "BB")) (gx64 (gensym "GX64"))
        (bb64 (gensym "BB64")) (row-blk (gensym "RBB")) (bh-mask (gensym "BHM"))
        (g (gensym "G")) (gy (gensym "GY")) (by (gensym "BY")) (gl (gensym "GL"))
        (by64 (gensym "BY64")) (gl64 (gensym "GL64")) (row-base (gensym "RBASE"))
        (dst-row (gensym "DROW")) (bx (gensym "BX")) (bx64 (gensym "BX64")))
    `(let* ((,da ,dst-at) (,gv ,gva) (,w ,wb) (,b ,bh) (,y0 ,gy0) (,ng ,ngobs)
            (,gobs-x (isa.sm53::mx-bl-gobs-x ,w))
            (,block-bytes (ash 512 ,b))
            (,gx64 ,gobs-x) (,bb64 ,block-bytes)
            (,row-blk (* ,gx64 ,bb64))
            (,bh-mask (- (ash 1 ,b) 1)))
       (declare (type (unsigned-byte 32) ,da ,w ,b ,y0 ,ng ,gobs-x ,block-bytes ,bh-mask)
                (type (unsigned-byte 64) ,gv ,gx64 ,bb64 ,row-blk))
       (dotimes (,g ,ng)
         (let* ((,gy (+ ,y0 ,g))
                (,by (ash ,gy (- ,b)))
                (,gl (logand ,gy ,bh-mask))
                (,by64 ,by) (,gl64 ,gl)
                (,row-base (wrap 64 (+ ,gv (* ,by64 ,row-blk) (* ,gl64 512))))
                (,dst-row (+ ,da (* ,g ,gobs-x 512))))
           (declare (type (unsigned-byte 32) ,gy ,by ,gl ,dst-row)
                    (type (unsigned-byte 64) ,by64 ,gl64 ,row-base))
           (dotimes (,bx ,gobs-x)
             (let ((,bx64 ,bx))
               (declare (type (unsigned-byte 64) ,bx64))
               (,put-fn (+ ,dst-row (* ,bx 512))
                        (wrap 64 (+ ,row-base (* ,bx64 ,bb64)))
                        512)))))
       nil)))

(defmacro mxgfx-stage-bl-slice (put-fn dst-at gva slice-size wb rows bh bd z)
  "Stage block-linear slice Z into upload offset DST-AT as a 1-slice bd=0 block-linear surface via PUT-FN."
  (let ((da (gensym "DA")) (gv (gensym "GV")) (ssz (gensym "SSZ")) (w (gensym "WB"))
        (r (gensym "ROWS")) (b (gensym "BH")) (d (gensym "BD")) (zv (gensym "Z"))
        (z64 (gensym "Z64")) (gobs-x (gensym "GX")) (block-rows (gensym "BR"))
        (slice-blk (gensym "SBB")) (blk-sz (gensym "BSZ")) (gx64 (gensym "GX64"))
        (br64 (gensym "BR64")) (bs64 (gensym "BS64")) (sb64 (gensym "SB64"))
        (slab-bytes (gensym "SLAB")) (z-slab (gensym "ZSLAB")) (z-local (gensym "ZLOC"))
        (zs64 (gensym "ZS64")) (zl64 (gensym "ZL64")) (slab-base (gensym "SBASE"))
        (nblocks (gensym "NBLK")) (bi (gensym "BI")) (b64 (gensym "B64")))
    `(let ((,da ,dst-at) (,gv ,gva) (,ssz ,slice-size) (,w ,wb) (,r ,rows) (,b ,bh) (,d ,bd) (,zv ,z))
       (declare (type (unsigned-byte 32) ,da ,w ,r ,b ,d ,zv)
                (type (unsigned-byte 64) ,gv ,ssz))
       (if (= ,d 0)
           (let ((,z64 ,zv))
             (declare (type (unsigned-byte 64) ,z64))
             (,put-fn ,da (wrap 64 (+ ,gv (* ,z64 ,ssz))) (wrap 32 ,ssz)))
           (let* ((,gobs-x (isa.sm53::mx-bl-gobs-x ,w))
                  (,block-rows (isa.sm53::mx-bl-block-rows ,r ,b))
                  (,slice-blk (ash 512 ,b))
                  (,blk-sz (ash ,slice-blk ,d))
                  (,gx64 ,gobs-x) (,br64 ,block-rows) (,bs64 ,blk-sz) (,sb64 ,slice-blk)
                  (,slab-bytes (* ,gx64 ,br64 ,bs64))
                  (,z-slab (ash ,zv (- ,d)))
                  (,z-local (logand ,zv (- (ash 1 ,d) 1)))
                  (,zs64 ,z-slab) (,zl64 ,z-local)
                  (,slab-base (wrap 64 (+ ,gv (* ,zs64 ,slab-bytes))))
                  (,nblocks (* ,gobs-x ,block-rows)))
             (declare (type (unsigned-byte 32) ,gobs-x ,block-rows ,slice-blk ,blk-sz ,z-slab ,z-local ,nblocks)
                      (type (unsigned-byte 64) ,gx64 ,br64 ,bs64 ,sb64 ,slab-bytes ,zs64 ,zl64 ,slab-base))
             (dotimes (,bi ,nblocks)
               (let ((,b64 ,bi))
                 (declare (type (unsigned-byte 64) ,b64))
                 (,put-fn (+ ,da (* ,bi ,slice-blk))
                          (wrap 64 (+ ,slab-base (* ,b64 ,bs64) (* ,zl64 ,sb64)))
                          ,slice-blk)))))
       nil)))

;;; ---- render-target corner read-in-place math & refusal ----------------------------------------------

(defmacro +mxgfx-corner-wrap+ () 0)
(defmacro +mxgfx-corner-filter+ () 1)
(defmacro +mxgfx-corner-aniso+ () 2)
(defmacro +mxgfx-corner-reduction+ () 3)
(defmacro +mxgfx-corner-compare+ () 4)
(defmacro +mxgfx-corner-unnorm+ () 5)
(defmacro +mxgfx-corner-target+ () 6)
(defmacro +mxgfx-corner-ok+ () 7)

(defun mxgfx-corner-share (n size)
  "IEEE-754 single-float bits of N / SIZE."
  (declare (type (unsigned-byte 32) n size))
  (core:f32-bits (float (/ (float n 1d0) (float (max 1 size) 1d0)) 1.0)))

(defun mxgfx-corner-edge (n size)
  "Bits of smallest single-float >= (N - 0.5) / SIZE."
  (declare (type (unsigned-byte 32) n size))
  (when (or (= n 0) (= size 0)) (return-from mxgfx-corner-edge 0))
  (let* ((centre (- (float n 1d0) 0.5d0))
         (dsize (float size 1d0))
         (edge (float (/ centre dsize) 1.0))
         (bits (core:f32-bits edge)))
    (declare (type double-float centre dsize) (type single-float edge) (type (unsigned-byte 32) bits))
    (if (< (* (float (core:bits-f32 bits) 1d0) dsize) centre) (+ bits 1) bits)))

(defun mxgfx-corner-refusal (gfx u rw rh fmt-ok-p tsc)
  "Reason code (+MXGFX-CORNER-*+) why target corner RW x RH on unit U cannot be read in place."
  (declare (type gfx gfx) (type (unsigned-byte 32) u rw rh)
           (type (simple-array (unsigned-byte 32) (8)) tsc))
  (let ((w (gs texture u width)) (h (gs texture u height)))
    (declare (type (unsigned-byte 32) w h))
    (cond ((not (and (gfx-clamp-edge-p (gs sampler u address-u))
                     (gfx-clamp-edge-p (gs sampler u address-v))))
           (+mxgfx-corner-wrap+))
          ((/= (gs sampler u mag-filter) (gs sampler u min-filter)) (+mxgfx-corner-filter+))
          ((> (gs sampler u anisotropy) 1.0) (+mxgfx-corner-aniso+))
          ((/= (isa.sm53::mxt :tsc tsc isa.sm53::reduction-filter)
               (isa.sm53::mxtv :tsc isa.sm53::reduction-filter isa.sm53::red-none))
           (+mxgfx-corner-reduction+))
          ((/= (gs sampler u compare-enable) 0) (+mxgfx-corner-compare+))
          ((/= (gs texture u unnormalized) 0) (+mxgfx-corner-unnorm+))
          ((not (and (= (gs texture u kind) (gfx-code texture-kind d2)) (= (gs texture u depth) 1)
                     (= (gs texture u levels) 1) fmt-ok-p (<= w rw) (<= h rh)))
           (+mxgfx-corner-target+))
          (t (+mxgfx-corner-ok+)))))

;;; ---- draw-input sync, program/pass/unit keys, and multisample state helpers ------------------------

(defun mxgfx-sync-gen (uploads jobs now)
  "Non-zero generation key used to revalidate CPU-writable texture cache entries."
  (declare (type (unsigned-byte 32) uploads) (type (unsigned-byte 64) jobs now))
  (let ((g (wrap 64 (+ 1 (logxor uploads (ash jobs 20) (ash now 36))))))
    (declare (type (unsigned-byte 64) g))
    (if (= g 0) 1 g)))

(defun mxgfx-fixed-point-size-p (ch gfx)
  "0 for non-point draws, 1 for point draws with SET_ATTRIBUTE_POINT_SIZE on, 2 when off."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (if (or (= (gs primitive topology) (gfx-code topology point-list))
          (= (gs raster polygon-mode-front) (gfx-code polygon-mode point))
          (= (gs raster polygon-mode-back) (gfx-code polygon-mode point)))
      (if (= (isa.sm53:mxf :3d isa.sm53::set-attribute-point-size isa.sm53::enable
                           (isa.sm53::reg-3d ch isa.sm53::set-attribute-point-size))
             0)
          2 1)
      0))

(defun mxgfx-vs-swizzle-key (ch)
  "Encode non-identity, non-negY viewport coordinate swizzle bits (bits 44..60) for channel CH."
  (declare (type (unsigned-byte 32) ch))
  (if (= (isa.sm53:mxf :3d isa.sm53::set-viewport-scale-offset isa.sm53::enable
                       (isa.sm53::reg-3d ch isa.sm53::set-viewport-scale-offset))
         1)
      (let ((sw (logand (isa.sm53::reg-3d ch isa.sm53::set-viewport-coordinate-swizzle 0) #x7777))
            (id (isa.sm53:mxw :3d isa.sm53::set-viewport-coordinate-swizzle
                              (isa.sm53::x isa.sm53::pos-x) (isa.sm53::y isa.sm53::pos-y)
                              (isa.sm53::z isa.sm53::pos-z) (isa.sm53::w isa.sm53::pos-w)))
            (ny (isa.sm53:mxw :3d isa.sm53::set-viewport-coordinate-swizzle
                              (isa.sm53::x isa.sm53::pos-x) (isa.sm53::y isa.sm53::neg-y)
                              (isa.sm53::z isa.sm53::pos-z) (isa.sm53::w isa.sm53::pos-w))))
        (declare (type (unsigned-byte 32) sw id ny))
        (if (and (/= sw id) (/= sw ny))
            (logior (ash sw 44) (ash 1 60))
            0))
      0))

(defun mxgfx-pass-targets-key (gfx target-count target-next)
  "64-bit FNV-1a key of GFX render target addresses, formats, dimensions, and presenter target ring cursors."
  (declare (type gfx gfx) (type (unsigned-byte 32) target-count target-next))
  (let* ((n (min 4 (gs color-target count)))
         (h (gfx-mix +gfx-fnv-offset+ (logior (ash n 48) (ash (gs pass width) 24) (gs pass height)))))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) h))
    (setq h (gfx-mix h (logior target-count (ash target-next 32))))
    (dotimes (i n)
      (setq h (gfx-mix h (gs attachment i address)))
      (setq h (gfx-mix h (gs color-target i format))))
    (setq h (gfx-mix h (gs depth-attachment address)))
    (gfx-mix h (gs depth-target format))))

(defmacro mxgfx-stage-unit-key (gfx ch stage entry fs-corner unit-fn target-p-fn tic-buf tsc-buf)
  "Hash STAGE's active texture units for program cache ENTRY -> 0 uncacheable, 1 no units, else >= 2."
  (let ((gv (gensym "GFX")) (cv (gensym "CH")) (sv (gensym "STG")) (ev (gensym "ENT"))
        (sbind (gensym "SBIND")) (via-hdr (gensym "VIA")) (tic-pool (gensym "TICP"))
        (tsc-pool (gensym "TSCP")) (tsc-max (gensym "TSCM")) (h (gensym "H")) (nu (gensym "NU"))
        (u (gensym "U")) (word (gensym "W")) (handle (gensym "HND")) (tic (gensym "TIC")) (tsc (gensym "TSC"))
        (ok (gensym "OK")) (code (gensym "CODE")) (comps (gensym "COMPS")) (taddr (gensym "TADDR"))
        (swz-r (gensym "SWZR")) (k (gensym "K")) (ret (gensym "RET")))
    `(block ,ret
       (let ((,gv ,gfx) (,cv ,ch) (,sv ,stage) (,ev ,entry))
         (declare (type gfx ,gv) (type (unsigned-byte 32) ,cv ,ev) (type (unsigned-byte 8) ,sv))
         (when (and (= ,sv (gfx-code shade-stage fragment)) (/= ,fs-corner 0))
           (return-from ,ret 0))
         (let* ((,sbind (isa.sm53::reg-3d ,cv isa.sm53::set-sampler-binding))
                (,via-hdr (isa.sm53::mx-is :3d isa.sm53::set-sampler-binding isa.sm53::v
                                           isa.sm53::via-header-binding ,sbind))
                (,tic-pool (isa.sm53::mx-addr (isa.sm53::reg-3d ,cv isa.sm53::set-tex-header-pool-a)
                                              (isa.sm53::reg-3d ,cv isa.sm53::set-tex-header-pool-b)))
                (,tsc-pool (isa.sm53::mx-addr (isa.sm53::reg-3d ,cv isa.sm53::set-tex-sampler-pool-a)
                                              (isa.sm53::reg-3d ,cv isa.sm53::set-tex-sampler-pool-b)))
                (,tsc-max (isa.sm53:mxf :3d isa.sm53::set-tex-sampler-pool-c isa.sm53::maximum-index
                                        (isa.sm53::reg-3d ,cv isa.sm53::set-tex-sampler-pool-c)))
                (,h (gfx-mix +gfx-fnv-offset+ ,ev))
                (,nu 0))
           (declare (type (unsigned-byte 32) ,sbind ,tsc-max ,nu)
                    (type (unsigned-byte 64) ,tic-pool ,tsc-pool ,h))
           (setq ,h (gfx-mix ,h (logior (if ,via-hdr 1 0) (ash (isa.sm53::reg-3d ,cv isa.sm53::set-bindless-texture) 1))))
           (setq ,h (gfx-mix ,h ,tic-pool))
           (setq ,h (gfx-mix ,h ,tsc-pool))
           (dotimes (,u 20)
             (let ((,word (,unit-fn ,ev ,u)))
               (declare (type (unsigned-byte 32) ,word))
               (unless (= ,word #xFFFFFFFF)
                 (let* ((,handle (mxgfx-unit-handle ,gv ,cv ,sv ,ev ,u ,word))
                        (,tic (logand ,handle #xFFFFF))
                        (,tsc (if ,via-hdr ,tic (ash ,handle -20))))
                   (declare (type (unsigned-byte 32) ,handle ,tic ,tsc))
                   (when (or (> ,tsc ,tsc-max) (not (mxgfx-pool-ok-p ,tsc-pool ,tsc)))
                     (return-from ,ret 0))
                   (multiple-value-bind (,ok ,code ,comps ,taddr ,swz-r) (mxgfx-tic-peek ,cv ,tic ,tic-buf)
                     (declare (ignore ,code ,comps ,swz-r) (type (unsigned-byte 64) ,taddr))
                     (when (or (not ,ok) (,target-p-fn ,taddr))
                       (return-from ,ret 0)))
                   (isa.sm53::mx-pool-read ,tsc-buf ,tsc-pool ,tsc)
                   (setq ,h (gfx-mix ,h (logior (ash ,u 48) (ash ,word 16))))
                   (setq ,h (gfx-mix ,h ,handle))
                   (dotimes (,k 8)
                     (setq ,h (gfx-mix ,h (logior (aref ,tic-buf ,k) (ash (aref ,tsc-buf ,k) 32)))))
                   (setq ,nu (+ ,nu 1))))))
           (if (= ,nu 0) 1 (logior ,h 2)))))))

(defmacro mxgfx-sync-draw-inputs (gfx dirty-p before-read-fn)
  "Clamp out-of-range vertex/index addresses in GFX and flush dirty targets overlapping read buffers."
  (let ((gv (gensym "GFX")) (i (gensym "I")) (addr (gensym "ADDR")) (sz (gensym "SZ"))
        (kind (gensym "KIND")) (isz (gensym "ISZ")) (span (gensym "SPAN")) (e (gensym "E")))
    `(let ((,gv ,gfx))
       (dotimes (,i 16)
         (when (>= (gfx-ref ,gv vertex-buffer ,i address) +mxgfx-va-limit+)
           (setf (gfx-ref ,gv vertex-buffer ,i address) 0 (gfx-ref ,gv vertex-buffer ,i size) 0)))
       (when (>= (gfx-ref ,gv index address) +mxgfx-va-limit+)
         (setf (gfx-ref ,gv index address) 0 (gfx-ref ,gv index size) 0))
       (when ,dirty-p
         (dotimes (,i 16)
           (let* ((,addr (gfx-ref ,gv vertex-buffer ,i address))
                  (,sz (mxgfx-clamp-span ,addr (gfx-ref ,gv vertex-buffer ,i size))))
             (declare (type (unsigned-byte 64) ,addr ,sz))
             (when (> ,sz 0)
               (,before-read-fn ,addr ,sz))))
         (let ((,kind (gfx-ref ,gv draw kind)))
           (declare (type (unsigned-byte 8) ,kind))
           (when (and (or (= ,kind (gfx-code draw-kind indexed))
                          (= ,kind (gfx-code draw-kind indexed-indirect)))
                      (/= (gfx-ref ,gv index address) 0))
             (let* ((,isz (gfx-ref ,gv index size))
                    (,span (mxgfx-clamp-span (gfx-ref ,gv index address)
                                             (if (> ,isz 0) ,isz (* (max 1 (gfx-ref ,gv draw count)) 4)))))
               (declare (type (unsigned-byte 32) ,isz) (type (unsigned-byte 64) ,span))
               (when (> ,span 0)
                 (,before-read-fn (gfx-ref ,gv index address) ,span)))))
         (dotimes (,e 90)
           (let* ((,addr (gfx-ref ,gv constant-buffer ,e address))
                  (,sz (mxgfx-clamp-span ,addr (min (gfx-ref ,gv constant-buffer ,e size) #x10000))))
             (declare (type (unsigned-byte 64) ,addr ,sz))
             (when (> ,sz 0)
               (,before-read-fn ,addr ,sz)))))
       nil)))

(defun mxgfx-depth-samples (ch gfx)
  "Depth target sample count (1, 2, 4, 8, or 16) from SET_ZT_SIZE_A/B vs pass dimensions."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (when (or (= (gs depth-attachment address) 0) (= (gs depth-target format) 0))
    (return-from mxgfx-depth-samples 1))
  (let* ((pw (gs pass width)) (ph (gs pass height))
         (zw (isa.sm53:mxf :3d isa.sm53::set-zt-size-a isa.sm53::width (isa.sm53::reg-3d ch isa.sm53::set-zt-size-a)))
         (zh (isa.sm53:mxf :3d isa.sm53::set-zt-size-b isa.sm53::height (isa.sm53::reg-3d ch isa.sm53::set-zt-size-b))))
    (declare (type (unsigned-byte 32) pw ph zw zh))
    (if (and (> pw 0) (> ph 0)
             (or (= zw (* 2 pw)) (= zw (* 4 pw)))
             (or (= zh ph) (= zh (* 2 ph)) (= zh (* 4 ph))))
        (let ((s (* (floor zw pw) (floor zh ph))))
          (declare (type (unsigned-byte 32) s))
          (if (or (= s 2) (= s 4) (= s 8) (= s 16)) s 1))
        1)))

(defun mxgfx-raster-samples (ch)
  "Active raster sample count (1, 2, 4, 8, or 16) for Maxwell channel CH."
  (declare (type (unsigned-byte 32) ch))
  (let ((tir (= (isa.sm53:mxf :3d isa.sm53::set-tir isa.sm53::mode (isa.sm53::reg-3d ch isa.sm53::set-tir)) 1))
        (aa-en (= (isa.sm53:mxf :3d isa.sm53::set-anti-alias-enable isa.sm53::v
                                (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-enable)) 1)))
    (cond
      (tir
       (case (isa.sm53:mxf :3d isa.sm53::set-anti-alias-raster isa.sm53::samples
                           (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-raster))
         ((#x5) 2)
         ((#x2) 4)
         ((#x4) 8)
         ((#x6) 16)
         (otherwise 1)))
      (aa-en
       (isa.sm53::mx-samples (isa.sm53:mxf :3d isa.sm53::set-anti-alias isa.sm53::samples
                                           (isa.sm53::reg-3d ch isa.sm53::set-anti-alias))))
      (t 1))))

(defun mxgfx-sample-pos-byte (ch n-samples q s)
  "Sample S position byte (x:4 | y:4<<4) at 2x2 pixel parity Q = (px&1)|((py&1)<<1)."
  (declare (type (unsigned-byte 32) ch n-samples q s))
  (let* ((w0 (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-sample-positions 0))
         (w1 (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-sample-positions 1))
         (w2 (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-sample-positions 2))
         (w3 (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-sample-positions 3))
         (all-zero (= (logior w0 w1 w2 w3) 0))
         (slot (if (= n-samples 4) q 0))
         (idx (mod (+ (* slot n-samples) s) 16))
         (word (if all-zero
                   (case n-samples
                     (2 #x44CC44CC)
                     (4 #xEAA26E26)
                     (8 (if (= (logand (ash idx -2) 1) 0) #x359DB759 #x1FFB71D3))
                     (otherwise #x88888888))
                   (case (ash idx -2)
                     (0 w0) (1 w1) (2 w2) (otherwise w3)))))
    (declare (type (unsigned-byte 32) w0 w1 w2 w3 slot idx word))
    (logand (ash word (- (* 8 (logand idx 3)))) #xFF)))

(defun mxgfx-ms-special-p (ch gfx)
  "Non-nil when channel CH uses multisample TIR, coverage-to-color, modulation, a2c/a2o, sample-mask, or MS depth."
  (declare (type (unsigned-byte 32) ch) (type gfx gfx))
  (let* ((ns (mxgfx-raster-samples ch))
         (zt-ms (mxgfx-depth-samples ch gfx))
         (tir (= (isa.sm53:mxf :3d isa.sm53::set-tir isa.sm53::mode (isa.sm53::reg-3d ch isa.sm53::set-tir)) 1))
         (c2c (= (isa.sm53:mxf :3d isa.sm53::set-coverage-to-color isa.sm53::enable
                               (isa.sm53::reg-3d ch isa.sm53::set-coverage-to-color)) 1))
         (mod-mode (if tir
                       (isa.sm53:mxf :3d isa.sm53::set-tir-modulation isa.sm53::component-select
                                     (isa.sm53::reg-3d ch isa.sm53::set-tir-modulation))
                       0))
         (aac (isa.sm53::reg-3d ch isa.sm53::set-anti-alias-alpha-control))
         (a2c (= (isa.sm53:mxf :3d isa.sm53::set-anti-alias-alpha-control isa.sm53::alpha-to-coverage aac) 1))
         (a2o (= (isa.sm53:mxf :3d isa.sm53::set-anti-alias-alpha-control isa.sm53::alpha-to-one aac) 1))
         (all-mask (- (ash 1 ns) 1))
         (sm00 (logand (isa.sm53::reg-3d ch isa.sm53::set-sample-mask-x0-y0) all-mask))
         (sm10 (logand (isa.sm53::reg-3d ch isa.sm53::set-sample-mask-x1-y0) all-mask))
         (sm01 (logand (isa.sm53::reg-3d ch isa.sm53::set-sample-mask-x0-y1) all-mask))
         (sm11 (logand (isa.sm53::reg-3d ch isa.sm53::set-sample-mask-x1-y1) all-mask)))
    (declare (type (unsigned-byte 32) ns zt-ms mod-mode aac all-mask sm00 sm10 sm01 sm11))
    (or (> ns 1) (> zt-ms 1) c2c (/= mod-mode 0) a2c a2o
        (/= sm00 all-mask) (/= sm10 all-mask) (/= sm01 all-mask) (/= sm11 all-mask))))
