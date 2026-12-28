;;;; emit.lisp - the run-time Metal emitter: abstract state -> Metal structs and calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Static Lisp only; fills MTLViewport, MTLScissorRect, and flat bridge
;;;; descriptors (layout.lisp) in an MTL-ARENA (arena.lisp) and emits calls
;;;; through HOST-MTL-* (host.lisp).

(in-package :isa.mtl)

(defun mtl-emit-viewport (a enc x y width height znear zfar)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type single-float x y width height znear zfar))
  (let ((vp (mtl-alloc a MTLViewport)))
    (mtl-set a MTLViewport vp
             :origin-x (float x 1.0d0) :origin-y (float y 1.0d0)
             :width (float width 1.0d0) :height (float height 1.0d0)
             :znear (float znear 1.0d0) :zfar (float zfar 1.0d0))
    (host-mtl-4-render-command-encoder-set-viewports-count enc vp 1)))

(defun mtl-emit-scissor (a enc x y width height)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type (unsigned-byte 32) x y width height))
  (let ((r (mtl-alloc a MTLScissorRect)))
    (mtl-set a MTLScissorRect r :x x :y y :width width :height height)
    (host-mtl-4-render-command-encoder-set-scissor-rects-count enc r 1)))

(defun mtl-emit-raster (a enc cull face)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type (unsigned-byte 8) cull face) (ignorable a))
  (host-mtl-4-render-command-encoder-set-cull-mode enc (gfx->mtl cull-mode cull))
  (host-mtl-4-render-command-encoder-set-front-facing-winding enc (gfx->mtl front-face face)))

(defun mtl-emit-fill-mode (a enc mode)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type (unsigned-byte 8) mode) (ignorable a))
  (host-mtl-4-render-command-encoder-set-triangle-fill-mode enc (gfx->mtl polygon-mode mode)))

(defun mtl-emit-depth-clip (a enc clamp)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type (unsigned-byte 1) clamp) (ignorable a))
  (host-mtl-4-render-command-encoder-set-depth-clip-mode
   enc (if (= clamp 1) (mtl-value MTLDepthClipModeClamp) (mtl-value MTLDepthClipModeClip))))

(defun mtl-emit-depth-bias (a enc bias slope clamp)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type single-float bias slope clamp) (ignorable a))
  (host-mtl-4-render-command-encoder-set-depth-bias-slope-scale-clamp enc bias slope clamp))

(defun mtl-emit-depth-bounds (a enc min-b max-b)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type single-float min-b max-b) (ignorable a))
  (host-mtl-4-render-command-encoder-set-depth-test-min-bound-max-bound enc min-b max-b))

(defun mtl-emit-stencil-reference (a enc front back)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type (unsigned-byte 32) front back) (ignorable a))
  (host-mtl-4-render-command-encoder-set-stencil-front-reference-value-back-reference-value enc front back))

(defun mtl-emit-blend-constants (a enc r g b alpha)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type single-float r g b alpha) (ignorable a))
  (host-mtl-4-render-command-encoder-set-blend-color-red-green-blue-alpha enc r g b alpha))

(defun mtl-emit-bind-pipeline (a enc pipeline)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc pipeline) (ignorable a))
  (host-mtl-4-render-command-encoder-set-render-pipeline-state enc pipeline))

(defun mtl-emit-bind-depth-stencil (a enc ds)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc ds) (ignorable a))
  (host-mtl-4-render-command-encoder-set-depth-stencil-state enc ds))

(defun mtl-emit-vertex-buffer (a table index addr stride)
  (declare (type mtl-arena a) (type (unsigned-byte 64) table addr stride)
           (type (unsigned-byte 32) index) (ignorable a))
  (host-mtl-4-argument-table-set-address-attribute-stride-at-index table addr stride index))

(defun mtl-emit-argument-buffer (a table index addr)
  (declare (type mtl-arena a) (type (unsigned-byte 64) table addr)
           (type (unsigned-byte 32) index) (ignorable a))
  (host-mtl-4-argument-table-set-address-at-index table addr index))

(defun mtl-emit-begin-rendering (a cb gfx clear)
  "Begin a Metal 4 render pass from GFX, with TBDR load/store actions and storage modes.
   CLEAR: 0 loads every attachment, 1 clears every one, 2 clears depth and stencil and loads the colours"
  (declare (type mtl-arena a) (type (unsigned-byte 64) cb) (type gfx gfx)
           (type (unsigned-byte 2) clear))
  (let* ((n (gs color-target count))
         (colors (mtl-alloc a MtlRenderPassColorDesc n))
         (has-d (/= (gs depth-attachment view) 0))
         (has-s (/= (gs depth-attachment stencil-view) 0))
         (depth (if has-d (mtl-alloc a MtlRenderPassDepthDesc) 0))
         (stencil (if has-s (mtl-alloc a MtlRenderPassStencilDesc) 0))
         (desc (mtl-alloc a MtlRenderPassDesc))
         (load (if (= clear 1) (mtl-value MTLLoadActionClear) (mtl-value MTLLoadActionLoad)))
         (depth-load (if (= clear 0) (mtl-value MTLLoadActionLoad) (mtl-value MTLLoadActionClear))))
    (when (= (mtla-overflow a) 1)
      (return-from mtl-emit-begin-rendering 0))
    (dotimes (i n)
      (mtl-set a MtlRenderPassColorDesc (mtl-elt MtlRenderPassColorDesc colors i)
               :texture (gs attachment i view)
               :load-action load
               :store-action (mtl-value MTLStoreActionStore)
               :storage-mode (mtl-storage-mode-for-usage :gpu-only)
               :read-in-place (gs attachment i read)
               :clear-color.red (float (gs clear r) 1.0d0)
               :clear-color.green (float (gs clear g) 1.0d0)
               :clear-color.blue (float (gs clear b) 1.0d0)
               :clear-color.alpha (float (gs clear a) 1.0d0)))
    (unless (= depth 0)
      (mtl-set a MtlRenderPassDepthDesc depth
               :texture (gs depth-attachment view)
               :load-action depth-load
               :store-action (mtl-value MTLStoreActionStore)
               :storage-mode (mtl-storage-mode-for-usage :gpu-only)
               :clear-depth (float (gs clear depth) 1.0d0)))
    (unless (= stencil 0)
      (mtl-set a MtlRenderPassStencilDesc stencil
               :texture (gs depth-attachment stencil-view)
               :load-action depth-load
               :store-action (mtl-value MTLStoreActionStore)
               :storage-mode (mtl-storage-mode-for-usage :gpu-only)
               :clear-stencil (gs clear stencil)))
    (mtl-set a MtlRenderPassDesc desc
             :render-target-width (gs pass width)
             :render-target-height (gs pass height)
             :render-target-array-length (max 1 (gs pass layers))
             :default-raster-sample-count (max 1 (gs multisample samples))
             :color-attachment-count n
             :color-attachments colors
             :depth-attachment depth
             :stencil-attachment stencil)
    (host-mtl-4-command-buffer-render-command-encoder-with-descriptor cb desc)))

(defun mtl-emit-end-rendering (a enc)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc) (ignorable a))
  (host-mtl-4-command-encoder-end-encoding enc))

(defun mtl-emit-draw (a enc topology first count instances base-instance)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc)
           (type (unsigned-byte 8) topology)
           (type (unsigned-byte 32) first count instances base-instance) (ignorable a))
  (host-mtl-4-render-command-encoder-draw-primitives-vertex-start-vertex-count-instance-count-base-instance
   enc (gfx->mtl topology topology) first count instances base-instance))

(defun mtl-emit-draw-indexed (a enc topology count index-type ibuf ilen instances base-vertex base-instance)
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc ibuf ilen)
           (type (unsigned-byte 8) topology index-type)
           (type (unsigned-byte 32) count instances base-instance)
           (type (signed-byte 32) base-vertex) (ignorable a))
  (host-mtl-4-render-command-encoder-draw-indexed-primitives-index-count-index-type-index-buffer-index-buffer-length-instance-count-base-vertex-base-instance
   enc (gfx->mtl topology topology) count (gfx->mtl index-type index-type) ibuf ilen
   instances base-vertex base-instance))

(defun mtl-emit-render-pipeline (a device gfx)
  "Create a Metal render pipeline state from GFX (depth-stencil state is separate)"
  (declare (type mtl-arena a) (type (unsigned-byte 64) device) (type gfx gfx))
  (let ((desc (mtl-alloc a MtlRenderPipelineDesc))
        (layouts (mtl-alloc a MtlVertexLayoutDesc 16))
        (attrs (mtl-alloc a MtlVertexAttrDesc 16))
        (atts (mtl-alloc a MtlColorAttachmentPipelineDesc 8))
        (nlay 0) (nattr 0))
    (declare (type (unsigned-byte 32) nlay nattr))
    (when (= (mtla-overflow a) 1)
      (return-from mtl-emit-render-pipeline 0))
    (dotimes (l 16)
      (when (= (gs vertex-attribute l enable) 1)
        (let* ((b (gs vertex-attribute l binding)) (seen 0))
          (declare (type u32 b seen))
          (dotimes (k l)
            (when (and (= (gs vertex-attribute k enable) 1)
                       (= (gs vertex-attribute k binding) b))
              (setq seen 1)))
          (when (= seen 0)
            (let ((step (gfx->mtl input-rate (gs vertex-binding b input-rate)
                                  (mtl-value MTLVertexStepFunctionPerVertex))))
              (mtl-set a MtlVertexLayoutDesc (mtl-elt MtlVertexLayoutDesc layouts nlay)
                       :binding b
                       :stride (gs vertex-binding b stride)
                       :step-function step
                       ;; Metal requires a constant step function to have step rate 0
                       :step-rate (if (= step (mtl-value MTLVertexStepFunctionConstant))
                                      0
                                      (gs vertex-binding b divisor))))
            (setq nlay (+ nlay 1))))
        (mtl-set a MtlVertexAttrDesc (mtl-elt MtlVertexAttrDesc attrs nattr)
                 :location l
                 :buffer-index (gs vertex-attribute l binding)
                 :format (gs vertex-attribute l format)
                 :offset (gs vertex-attribute l offset))
        (setq nattr (+ nattr 1))))
    (dotimes (c (gs color-target count))
      (mtl-set a MtlColorAttachmentPipelineDesc (mtl-elt MtlColorAttachmentPipelineDesc atts c)
               :pixel-format (gs color-target c format)
               :blending-enabled (gs blend c enable)
               :source-rgb-blend-factor (gfx->mtl blend-factor (gs blend c src-color) (mtl-value MTLBlendFactorOne))
               :destination-rgb-blend-factor (gfx->mtl blend-factor (gs blend c dst-color))
               :rgb-blend-operation (gfx->mtl blend-op (gs blend c color-op))
               :source-alpha-blend-factor (gfx->mtl blend-factor (gs blend c src-alpha) (mtl-value MTLBlendFactorOne))
               :destination-alpha-blend-factor (gfx->mtl blend-factor (gs blend c dst-alpha))
               :alpha-blend-operation (gfx->mtl blend-op (gs blend c alpha-op))
               :write-mask (if (= (gs program (gfx-code shade-stage fragment) identity) 0)
                               0
                               (gfx->mtl-write-mask (gs blend c write-mask)))
               :write-enabled (if (= (gs program (gfx-code shade-stage fragment) identity) 0)
                                  0
                                  (gs blend c write-enable))
               :programmable-blending (if (and (mtl-programmable-blending-p)
                                               (= (gs attachment c read) 1))
                                          1 0)))
    (mtl-set a MtlRenderPipelineDesc desc
             :vertex-function (gs program (gfx-code shade-stage vertex) identity)
             :fragment-function (gs program (gfx-code shade-stage fragment) identity)
             :vertex-layout-count nlay :vertex-layouts layouts
             :vertex-attr-count nattr :vertex-attrs attrs
             ;; Metal needs the class to render to layers and to draw points. Given one of lines or triangles, it
             ;; refuses a vertex stage that writes a point size, which a guest's does whatever it draws
             :input-primitive-topology (if (or (> (gs pass layers) 1)
                                               (= (gs primitive topology) (gfx-code topology point-list)))
                                           (mtl-topology-class (gs primitive topology))
                                           (mtl-value MTLPrimitiveTopologyClassUnspecified))
             :raster-sample-count (max 1 (gs multisample samples))
             :alpha-to-coverage-enabled (gs multisample alpha-to-coverage)
             :alpha-to-one-enabled (gs multisample alpha-to-one)
             :rasterization-enabled (- 1 (gs raster discard))
             :color-attachment-count (gs color-target count) :color-attachments atts
             :depth-attachment-pixel-format (gs depth-target format)
             :stencil-attachment-pixel-format (if (= (gs depth-attachment stencil-view) 0)
                                                   0
                                                   (gs depth-target stencil-format)))
    (host-mtl-device-new-render-pipeline-state-with-descriptor-error device desc 0)))

(defun mtl-emit-depth-stencil (a device gfx)
  "Create a standalone MTLDepthStencilState from GFX"
  (declare (type mtl-arena a) (type (unsigned-byte 64) device) (type gfx gfx))
  (let ((desc (mtl-alloc a MtlDepthStencilDesc)))
    (when (= (mtla-overflow a) 1)
      (return-from mtl-emit-depth-stencil 0))
    (mtl-set a MtlDepthStencilDesc desc
             :depth-test-enabled (gs depth test)
             :depth-write-enabled (gs depth write)
             :depth-compare-function (if (= (gs depth test) 1)
                                         (gfx->mtl compare-op (gs depth compare))
                                         (mtl-value MTLCompareFunctionAlways))
             :stencil-test-enabled (gs stencil test)
             :front-face-stencil.stencil-compare-function (gfx->mtl compare-op (gs stencil-face 0 compare))
             :front-face-stencil.stencil-failure-operation (gfx->mtl stencil-op (gs stencil-face 0 fail-op))
             :front-face-stencil.depth-failure-operation (gfx->mtl stencil-op (gs stencil-face 0 depth-fail-op))
             :front-face-stencil.depth-stencil-pass-operation (gfx->mtl stencil-op (gs stencil-face 0 pass-op))
             :front-face-stencil.read-mask (gs stencil-face 0 compare-mask)
             :front-face-stencil.write-mask (gs stencil-face 0 write-mask)
             :back-face-stencil.stencil-compare-function (gfx->mtl compare-op (gs stencil-face 1 compare))
             :back-face-stencil.stencil-failure-operation (gfx->mtl stencil-op (gs stencil-face 1 fail-op))
             :back-face-stencil.depth-failure-operation (gfx->mtl stencil-op (gs stencil-face 1 depth-fail-op))
             :back-face-stencil.depth-stencil-pass-operation (gfx->mtl stencil-op (gs stencil-face 1 pass-op))
             :back-face-stencil.read-mask (gs stencil-face 1 compare-mask)
             :back-face-stencil.write-mask (gs stencil-face 1 write-mask))
    (host-mtl-device-new-depth-stencil-state-with-descriptor device desc)))

(defun mtl-emit-library (a device code bytes)
  "Load a binary Metal IR (metallib / AIR) shader library from CODE, BYTES long"
  (declare (type mtl-arena a) (type (unsigned-byte 64) device code)
           (type (unsigned-byte 64) bytes))
  (let ((desc (mtl-alloc a MtlLibraryDataDesc)))
    (when (= (mtla-overflow a) 1)
      (return-from mtl-emit-library 0))
    (mtl-set a MtlLibraryDataDesc desc
             :data code
             :size bytes)
    (host-mtl-device-new-library-with-data-error device desc 0)))

(defun mtl-emit-residency-set (a cb rset alloc)
  (declare (type mtl-arena a) (type (unsigned-byte 64) cb rset alloc) (ignorable a))
  (host-mtl-residency-set-add-allocation rset alloc)
  (host-mtl-residency-set-commit rset)
  (host-mtl-4-command-buffer-use-residency-set cb rset))
