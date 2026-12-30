;;;; emit.lisp - the run-time emitter: abstract state -> Vulkan structs and calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the RSX translation runs once it has chosen its commands
;;;; (cost.lisp): fill the structs a command takes in an arena (arena.lisp)
;;;; and call it through its host interface (host.lisp). Each function takes
;;;; the arena, the command buffer (or device) and canonical values or a
;;;; graphics state (src/core/gfx.lisp), and converts to Vulkan's values with
;;;; GFX->VK. Static Lisp only; the arena is reset by the caller once the
;;;; recorded commands no longer need it (Vulkan copies what it is given
;;;; during the call).

(in-package :isa.vk)

(defun vk-emit-viewport (a cb index x y width height min-depth max-depth)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 32) index)
           (type single-float x y width height min-depth max-depth))
  (let ((vp (vk-alloc a VkViewport)))
    (vk-set a VkViewport vp :x x :y y :width width :height height :min-depth min-depth :max-depth max-depth)
    (host-vk-cmd-set-viewport cb index 1 vp)))

(defun vk-emit-scissor (a cb index x y width height)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 32) index width height)
           (type (signed-byte 32) x y))
  (let ((r (vk-alloc a VkRect2D)))
    (vk-set a VkRect2D r :offset.x x :offset.y y :extent.width width :extent.height height)
    (host-vk-cmd-set-scissor cb index 1 r)))

(defun vk-emit-depth (a cb test write compare)
  "the depth test: enables (u1) and the canonical compare-op"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 1) test write)
           (type (unsigned-byte 8) compare) (ignorable a))
  (host-vk-cmd-set-depth-test-enable cb test)
  (host-vk-cmd-set-depth-write-enable cb write)
  (host-vk-cmd-set-depth-compare-op cb (gfx->vk compare-op compare)))

(defun vk-emit-raster (a cb cull face)
  "cull mode and front face, canonical codes"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 8) cull face) (ignorable a))
  (host-vk-cmd-set-cull-mode cb (gfx->vk cull-mode cull))
  (host-vk-cmd-set-front-face cb (gfx->vk front-face face)))

(defun vk-emit-stencil-reference (a cb faces reference)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 2) faces)
           (type (unsigned-byte 32) reference) (ignorable a))
  (host-vk-cmd-set-stencil-reference cb faces reference))

(defun vk-emit-blend-constants (a cb r g b alpha)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type single-float r g b alpha))
  (let ((k (vk-alloc a "float" 4)))
    (vk-set a "float" k r)
    (vk-set a "float" (vk-elt "float" k 1) g)
    (vk-set a "float" (vk-elt "float" k 2) b)
    (vk-set a "float" (vk-elt "float" k 3) alpha)
    (host-vk-cmd-set-blend-constants cb k)))

(defun vk-emit-blend-equation (a cb gfx attachment)
  "the blend equation of colour attachment ATTACHMENT of state GFX"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type gfx gfx) (type (unsigned-byte 3) attachment))
  (let ((e (vk-alloc a VkColorBlendEquationEXT)))
    (vk-set a VkColorBlendEquationEXT e
            :src-color-blend-factor (gfx->vk blend-factor (gs blend attachment src-color))
            :dst-color-blend-factor (gfx->vk blend-factor (gs blend attachment dst-color))
            :color-blend-op (gfx->vk blend-op (gs blend attachment color-op))
            :src-alpha-blend-factor (gfx->vk blend-factor (gs blend attachment src-alpha))
            :dst-alpha-blend-factor (gfx->vk blend-factor (gs blend attachment dst-alpha))
            :alpha-blend-op (gfx->vk blend-op (gs blend attachment alpha-op)))
    (host-vk-cmd-set-color-blend-equation-ext cb attachment 1 e)))

(defun vk-emit-bind-pipeline (a cb pipeline)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb pipeline) (ignorable a))
  (host-vk-cmd-bind-pipeline cb (vk-value VK_PIPELINE_BIND_POINT_GRAPHICS) pipeline))

(defun vk-emit-vertex-buffer (a cb binding buffer offset)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb buffer offset) (type (unsigned-byte 32) binding))
  (let ((bufs (vk-alloc a VkBuffer)) (offs (vk-alloc a VkDeviceSize)))
    (vk-set a VkBuffer bufs buffer)
    (vk-set a VkDeviceSize offs offset)
    (host-vk-cmd-bind-vertex-buffers cb binding 1 bufs offs)))

(defun vk-emit-index-buffer (a cb buffer offset type)
  "TYPE is the canonical index-type"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb buffer offset) (type (unsigned-byte 8) type)
           (ignorable a))
  (host-vk-cmd-bind-index-buffer cb buffer offset (gfx->vk index-type type)))

(defun vk-emit-begin-rendering (a cb gfx clear)
  "begin rendering to the attachments and area of state GFX; with CLEAR (u1)
   the colour attachments load as the colour of (gs clear r..a) and depth as
   (gs clear depth), else they load their contents. A colour attachment the draws read in place
   ((gs attachment i read)) is in GENERAL, the others in COLOR_ATTACHMENT_OPTIMAL"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type gfx gfx) (type (unsigned-byte 1) clear))
  (let* ((n (gs color-target count))
         (colors (vk-alloc a VkRenderingAttachmentInfo n))
         (depth (if (= (gs depth-attachment view) 0) 0 (vk-alloc a VkRenderingAttachmentInfo)))
         (depth-only (= (gs depth-target stencil-format) 0))
         (info (vk-alloc a VkRenderingInfo))
         (load (if (= clear 1) (vk-value VK_ATTACHMENT_LOAD_OP_CLEAR) (vk-value VK_ATTACHMENT_LOAD_OP_LOAD))))
    (dotimes (i n)
      (vk-set a VkRenderingAttachmentInfo (vk-elt VkRenderingAttachmentInfo colors i)
              :image-view (gs attachment i view)
              :image-layout (if (= (gs attachment i read) 1)
                                (vk-value VK_IMAGE_LAYOUT_GENERAL)
                                (vk-value VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL))
              :load-op load :store-op (vk-value VK_ATTACHMENT_STORE_OP_STORE)
              :clear-value.color.float32.0 (gs clear r) :clear-value.color.float32.1 (gs clear g)
              :clear-value.color.float32.2 (gs clear b) :clear-value.color.float32.3 (gs clear a)))
    ;; a depth format with stencil: one view in DEPTH_STENCIL_ATTACHMENT_OPTIMAL is both attachments
    (unless (= depth 0)
      (vk-set a VkRenderingAttachmentInfo depth
              :image-view (gs depth-attachment view)
              :image-layout (if depth-only
                                (vk-value VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL)
                                (vk-value VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL))
              :load-op load :store-op (vk-value VK_ATTACHMENT_STORE_OP_STORE)
              :clear-value.depth-stencil.depth (gs clear depth)
              :clear-value.depth-stencil.stencil (gs clear stencil)))
    (vk-set a VkRenderingInfo info
            :render-area.offset.x (gs pass x) :render-area.offset.y (gs pass y)
            :render-area.extent.width (gs pass width) :render-area.extent.height (gs pass height)
            :layer-count (gs pass layers) :color-attachment-count n :p-color-attachments colors
            :p-depth-attachment depth :p-stencil-attachment (if depth-only 0 depth))
    (host-vk-cmd-begin-rendering cb info)))

(defun vk-load-op-value (code)
  "0 = LOAD, 1 = CLEAR, 2 = DONT_CARE -> VkAttachmentLoadOp"
  (declare (type (unsigned-byte 8) code))
  (case code
    (1 (vk-value VK_ATTACHMENT_LOAD_OP_CLEAR))
    (2 (vk-value VK_ATTACHMENT_LOAD_OP_DONT_CARE))
    (otherwise (vk-value VK_ATTACHMENT_LOAD_OP_LOAD))))

(defun vk-emit-begin-rendering-ops (a cb gfx color-clear-mask depth-load stencil-load clear-rgba clear-depth clear-stencil)
  "begin rendering to the attachments and area of state GFX with per-attachment load ops:
   COLOR-CLEAR-MASK bit i = 1 -> colour attachment i uses LOAD_OP_CLEAR from CLEAR-RGBA[4*i..4*i+3],
   else LOAD_OP_LOAD; DEPTH-LOAD and STENCIL-LOAD: 0 LOAD, 1 CLEAR, 2 DONT_CARE."
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type gfx gfx)
           (type (unsigned-byte 8) color-clear-mask depth-load stencil-load)
           (type (simple-array single-float (32)) clear-rgba)
           (type single-float clear-depth) (type (unsigned-byte 32) clear-stencil))
  (let* ((n (gs color-target count))
         (colors (vk-alloc a VkRenderingAttachmentInfo n))
         (has-depth (/= (gs depth-attachment view) 0))
         (depth-only (= (gs depth-target stencil-format) 0))
         (depth (if has-depth (vk-alloc a VkRenderingAttachmentInfo) 0))
         (stencil (cond ((or (not has-depth) depth-only) 0)
                        ((= depth-load stencil-load) depth)
                        (t (vk-alloc a VkRenderingAttachmentInfo))))
         (info (vk-alloc a VkRenderingInfo)))
    (dotimes (i n)
      (let* ((c (logbitp i color-clear-mask))
             (base (* i 4)))
        (vk-set a VkRenderingAttachmentInfo (vk-elt VkRenderingAttachmentInfo colors i)
                :image-view (gs attachment i view)
                :image-layout (if (= (gs attachment i read) 1)
                                  (vk-value VK_IMAGE_LAYOUT_GENERAL)
                                  (vk-value VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL))
                :load-op (if c (vk-value VK_ATTACHMENT_LOAD_OP_CLEAR) (vk-value VK_ATTACHMENT_LOAD_OP_LOAD))
                :store-op (vk-value VK_ATTACHMENT_STORE_OP_STORE)
                :clear-value.color.float32.0 (if c (aref clear-rgba base) 0.0)
                :clear-value.color.float32.1 (if c (aref clear-rgba (+ base 1)) 0.0)
                :clear-value.color.float32.2 (if c (aref clear-rgba (+ base 2)) 0.0)
                :clear-value.color.float32.3 (if c (aref clear-rgba (+ base 3)) 0.0))))
    (unless (= depth 0)
      (let ((layout (if depth-only
                        (vk-value VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL)
                        (vk-value VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL))))
        (vk-set a VkRenderingAttachmentInfo depth
                :image-view (gs depth-attachment view)
                :image-layout layout
                :load-op (vk-load-op-value depth-load)
                :store-op (vk-value VK_ATTACHMENT_STORE_OP_STORE)
                :clear-value.depth-stencil.depth (if (= depth-load 1) clear-depth 0.0)
                :clear-value.depth-stencil.stencil (if (= stencil-load 1) clear-stencil 0))
        (when (and (/= stencil 0) (/= stencil depth))
          (vk-set a VkRenderingAttachmentInfo stencil
                  :image-view (gs depth-attachment view)
                  :image-layout layout
                  :load-op (vk-load-op-value stencil-load)
                  :store-op (vk-value VK_ATTACHMENT_STORE_OP_STORE)
                  :clear-value.depth-stencil.depth (if (= depth-load 1) clear-depth 0.0)
                  :clear-value.depth-stencil.stencil (if (= stencil-load 1) clear-stencil 0)))))
    (vk-set a VkRenderingInfo info
            :render-area.offset.x (gs pass x) :render-area.offset.y (gs pass y)
            :render-area.extent.width (gs pass width) :render-area.extent.height (gs pass height)
            :layer-count (gs pass layers) :color-attachment-count n :p-color-attachments colors
            :p-depth-attachment depth :p-stencil-attachment stencil)
    (host-vk-cmd-begin-rendering cb info)))

(defun vk-emit-clear (a cb gfx)
  "the last clear of state GFX, (gs clear ...), inside the rendering: colour
   attachment (gs clear attachment), depth/stencil, or both, within its rectangle"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type gfx gfx))
  (let* ((aspects (gs clear aspects))
         (has-color (logbitp 0 aspects))
         (ds-mask (logand aspects 6))
         (has-ds (/= ds-mask 0))
         (count (+ (if has-color 1 0) (if has-ds 1 0))))
    (declare (type (unsigned-byte 32) aspects ds-mask count))
    (when (= count 0)
      (return-from vk-emit-clear nil))
    (let ((atts (vk-alloc a VkClearAttachment count))
          (rect (vk-alloc a VkClearRect))
          (idx 0))
      (declare (type (unsigned-byte 32) idx))
      (when has-color
        (vk-set a VkClearAttachment (vk-elt VkClearAttachment atts idx)
                :aspect-mask (vk-value VK_IMAGE_ASPECT_COLOR_BIT) :color-attachment (gs clear attachment)
                :clear-value.color.float32.0 (gs clear r) :clear-value.color.float32.1 (gs clear g)
                :clear-value.color.float32.2 (gs clear b) :clear-value.color.float32.3 (gs clear a))
        (setq idx (+ idx 1)))
      (when has-ds
        (vk-set a VkClearAttachment (vk-elt VkClearAttachment atts idx)
                :aspect-mask ds-mask                  ; DEPTH_BIT 2, STENCIL_BIT 4, as the state's
                :clear-value.depth-stencil.depth (gs clear depth)
                :clear-value.depth-stencil.stencil (gs clear stencil)))
      (vk-set a VkClearRect rect
              :rect.offset.x (gs clear x) :rect.offset.y (gs clear y)
              :rect.extent.width (gs clear width) :rect.extent.height (gs clear height)
              :base-array-layer (gs clear layer) :layer-count 1)
      (host-vk-cmd-clear-attachments cb count atts 1 rect))))

(defun vk-emit-shader-module (a device code bytes)
  "a shader module of the SPIR-V at CODE (an arena address), BYTES long -> its handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device code) (type (unsigned-byte 32) bytes))
  (let ((info (vk-alloc a VkShaderModuleCreateInfo)) (out (vk-alloc a VkShaderModule)))
    (when (= (vka-overflow a) 1)
      (return-from vk-emit-shader-module 0))
    (vk-set a VkShaderModuleCreateInfo info :code-size bytes :p-code code)
    (if (= (host-vk-create-shader-module device info 0 out) (vk-value VK_SUCCESS))
        (vk-read a VkShaderModule out)
        0)))

(defun vk-emit-end-rendering (a cb)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (ignorable a))
  (host-vk-cmd-end-rendering cb))

(defun vk-emit-draw (a cb count instances first first-instance)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 32) count instances first first-instance)
           (ignorable a))
  (host-vk-cmd-draw cb count instances first first-instance))

(defun vk-emit-draw-indexed (a cb count instances first vertex-offset first-instance)
  (declare (type vk-arena a) (type (unsigned-byte 64) cb) (type (unsigned-byte 32) count instances first first-instance)
           (type (signed-byte 32) vertex-offset) (ignorable a))
  (host-vk-cmd-draw-indexed cb count instances first vertex-offset first-instance))

;;; ---- a pipeline from the abstract state ------------------------------------------------------------

(defmacro vk-dynamic-value (bit)
  "the VkDynamicState of dynamic-state bit BIT (VK-DYNAMIC-BIT)"
  `(case ,bit
     ,@(let ((i -1))
         (mapcar (lambda (d) (incf i) `(,i ,(vk-find-value (car d)))) (vk-dynamic-list)))
     (otherwise 0)))

(defmacro vk-dynamic-count () (length (vk-dynamic-list)))

(defun vk-emit-graphics-pipeline (a device layout gfx dynamic)
  "Create a graphics pipeline holding the state GFX, with the dynamic states
   in the bit set DYNAMIC (VK-DYNAMIC-BIT) left to commands -> its handle (0 on failure)"
  (declare (type vk-arena a) (type (unsigned-byte 64) device layout dynamic) (type gfx gfx))
  (let ((info (vk-alloc a VkGraphicsPipelineCreateInfo))
        (stages (vk-alloc a VkPipelineShaderStageCreateInfo 5))
        (entry (vk-alloc a "uint32_t" 2))
        (vi (vk-alloc a VkPipelineVertexInputStateCreateInfo))
        (bindings (vk-alloc a VkVertexInputBindingDescription 16))
        (attributes (vk-alloc a VkVertexInputAttributeDescription 16))
        (ia (vk-alloc a VkPipelineInputAssemblyStateCreateInfo))
        (ts (vk-alloc a VkPipelineTessellationStateCreateInfo))
        (vs (vk-alloc a VkPipelineViewportStateCreateInfo))
        (dcc (vk-alloc a VkPipelineViewportDepthClipControlCreateInfoEXT))
        (viewports (vk-alloc a VkViewport 16))
        (scissors (vk-alloc a VkRect2D 16))
        (rs (vk-alloc a VkPipelineRasterizationStateCreateInfo))
        (clip (vk-alloc a VkPipelineRasterizationDepthClipStateCreateInfoEXT))
        (provoking (vk-alloc a VkPipelineRasterizationProvokingVertexStateCreateInfoEXT))
        (line (vk-alloc a VkPipelineRasterizationLineStateCreateInfo))
        (ms (vk-alloc a VkPipelineMultisampleStateCreateInfo))
        (mask (vk-alloc a VkSampleMask))
        (ds (vk-alloc a VkPipelineDepthStencilStateCreateInfo))
        (cb (vk-alloc a VkPipelineColorBlendStateCreateInfo))
        (atts (vk-alloc a VkPipelineColorBlendAttachmentState 8))
        (cw (vk-alloc a VkPipelineColorWriteCreateInfoEXT))
        (writes (vk-alloc a VkBool32 8))
        (dyn (vk-alloc a VkPipelineDynamicStateCreateInfo))
        (states (vk-alloc a VkDynamicState (vk-dynamic-count)))
        (rend (vk-alloc a VkPipelineRenderingCreateInfo))
        (formats (vk-alloc a VkFormat 8))
        (out (vk-alloc a VkPipeline))
        (nstates 0) (nbind 0) (ndiv 0) (nattr 0) (nstage 0)
        (tcs (gs program (gfx-code shade-stage tess-control) identity))
        (tes (gs program (gfx-code shade-stage tess-eval) identity))
        (geo (gs program (gfx-code shade-stage geometry) identity))
        (fs (gs program (gfx-code shade-stage fragment) identity))
        (pp (gs primitive patch-points)))
    (declare (type (unsigned-byte 32) nstates nbind ndiv nattr nstage)
             (type (unsigned-byte 64) tcs tes geo fs)
             (type (unsigned-byte 8) pp))
    (when (= (vka-overflow a) 1)
      (return-from vk-emit-graphics-pipeline 0))
    (when (and (or (/= tcs 0) (/= tes 0) (= (gs primitive topology) (gfx-code topology patch-list)))
               (or (= tcs 0) (= tes 0) (/= (gs primitive topology) (gfx-code topology patch-list)) (< pp 1) (> pp 32)))
      (return-from vk-emit-graphics-pipeline 0))
    ;; shaders: the program's modules, entry point "main"
    (vk-set a "uint32_t" entry #x6E69616D)              ; "main", then a zero word
    (vk-set a VkPipelineShaderStageCreateInfo (vk-elt VkPipelineShaderStageCreateInfo stages nstage)
            :stage (vk-value VK_SHADER_STAGE_VERTEX_BIT) :module (gs program (gfx-code shade-stage vertex) identity) :p-name entry)
    (setq nstage (+ nstage 1))
    (when (/= tcs 0)
      (vk-set a VkPipelineShaderStageCreateInfo (vk-elt VkPipelineShaderStageCreateInfo stages nstage)
              :stage (vk-value VK_SHADER_STAGE_TESSELLATION_CONTROL_BIT) :module tcs :p-name entry)
      (setq nstage (+ nstage 1)))
    (when (/= tes 0)
      (vk-set a VkPipelineShaderStageCreateInfo (vk-elt VkPipelineShaderStageCreateInfo stages nstage)
              :stage (vk-value VK_SHADER_STAGE_TESSELLATION_EVALUATION_BIT) :module tes :p-name entry)
      (setq nstage (+ nstage 1)))
    (when (/= geo 0)
      (vk-set a VkPipelineShaderStageCreateInfo (vk-elt VkPipelineShaderStageCreateInfo stages nstage)
              :stage (vk-value VK_SHADER_STAGE_GEOMETRY_BIT) :module geo :p-name entry)
      (setq nstage (+ nstage 1)))
    (when (/= fs 0)
      (vk-set a VkPipelineShaderStageCreateInfo (vk-elt VkPipelineShaderStageCreateInfo stages nstage)
              :stage (vk-value VK_SHADER_STAGE_FRAGMENT_BIT) :module fs :p-name entry)
      (setq nstage (+ nstage 1)))
    ;; vertex input
    (let ((div-info 0) (div-descs 0) (has-div (vk-on "VK_EXT_vertex_attribute_divisor"))
          (has-zdiv (vk-on "VK_EXT_vertex_attribute_divisor:zero")))
      (declare (type (unsigned-byte 64) div-info div-descs) (type (unsigned-byte 32) has-div has-zdiv))
      (dotimes (b (gs vertex-binding count))
        (let ((rate (gs vertex-binding b input-rate))
              (div (gs vertex-binding b divisor)))
          (declare (type (unsigned-byte 32) rate div))
          (vk-set a VkVertexInputBindingDescription (vk-elt VkVertexInputBindingDescription bindings nbind)
                  :binding b :stride (gs vertex-binding b stride)
                  :input-rate (gfx->vk input-rate rate))
          (setq nbind (+ nbind 1))
          (when (and (= rate (gfx-code input-rate instance))
                     (/= div 1)
                     (= has-div 1)
                     (or (/= div 0) (= has-zdiv 1)))
            (when (= div-info 0)
              (setq div-info (vk-alloc a VkPipelineVertexInputDivisorStateCreateInfoEXT)
                    div-descs (vk-alloc a VkVertexInputBindingDivisorDescriptionEXT 16))
              (when (= (vka-overflow a) 1)
                (return-from vk-emit-graphics-pipeline 0)))
            (vk-set a VkVertexInputBindingDivisorDescriptionEXT
                    (vk-elt VkVertexInputBindingDivisorDescriptionEXT div-descs ndiv)
                    :binding b :divisor div)
            (setq ndiv (+ ndiv 1)))))
      (dotimes (l 16)
        (when (= (gs vertex-attribute l enable) 1)
          (vk-set a VkVertexInputAttributeDescription (vk-elt VkVertexInputAttributeDescription attributes nattr)
                  :location l :binding (gs vertex-attribute l binding) :format (gs vertex-attribute l format)
                  :offset (gs vertex-attribute l offset))
          (setq nattr (+ nattr 1))))
      (when (> ndiv 0)
        (vk-set a VkPipelineVertexInputDivisorStateCreateInfoEXT div-info
                :vertex-binding-divisor-count ndiv :p-vertex-binding-divisors div-descs))
      (vk-set a VkPipelineVertexInputStateCreateInfo vi
              :p-next (if (> ndiv 0) div-info 0)
              :vertex-binding-description-count nbind :p-vertex-binding-descriptions bindings
              :vertex-attribute-description-count nattr :p-vertex-attribute-descriptions attributes))
    ;; input assembly, tessellation
    (vk-set a VkPipelineInputAssemblyStateCreateInfo ia
            :topology (gfx->vk topology (gs primitive topology)) :primitive-restart-enable (gs primitive restart))
    (vk-set a VkPipelineTessellationStateCreateInfo ts :patch-control-points (if (/= tcs 0) pp 0))
    ;; viewports and scissors
    (dotimes (v (gs viewport count))
      (vk-set a VkViewport (vk-elt VkViewport viewports v)
              :x (gs viewport v x) :y (gs viewport v y) :width (gs viewport v width)
              :height (gs viewport v height) :min-depth (gs viewport v min-depth)
              :max-depth (gs viewport v max-depth)))
    (dotimes (s (gs scissor count))
      (vk-set a VkRect2D (vk-elt VkRect2D scissors s)
              :offset.x (gs scissor s x) :offset.y (gs scissor s y)
              :extent.width (gs scissor s width) :extent.height (gs scissor s height)))
    ;; clip z in [-w, w] (VK_EXT_depth_clip_control): chained only when asked for and enabled on the device
    (let ((dcc-on (if (and (= (gs raster depth-negative-one) 1)
                           (= (vk-on "VK_EXT_depth_clip_control") 1))
                      1 0)))
      (declare (type (unsigned-byte 32) dcc-on))
      (vk-set a VkPipelineViewportDepthClipControlCreateInfoEXT dcc :negative-one-to-one dcc-on)
      (vk-set a VkPipelineViewportStateCreateInfo vs :p-next (if (= dcc-on 1) dcc 0)
              :viewport-count (gs viewport count) :p-viewports viewports
              :scissor-count (gs scissor count) :p-scissors scissors))
    ;; rasterization, with depth clip, provoking vertex and line stipple chained
    (vk-set a VkPipelineRasterizationLineStateCreateInfo line
            :stippled-line-enable (gs raster line-stipple) :line-stipple-factor (gs raster line-stipple-factor)
            :line-stipple-pattern (gs raster line-stipple-pattern))
    (vk-set a VkPipelineRasterizationProvokingVertexStateCreateInfoEXT provoking :p-next line
            :provoking-vertex-mode (gfx->vk provoking-vertex (gs raster provoking-vertex)))
    (vk-set a VkPipelineRasterizationDepthClipStateCreateInfoEXT clip :p-next provoking
            :depth-clip-enable (gs raster depth-clip))
    (vk-set a VkPipelineRasterizationStateCreateInfo rs :p-next clip
            :depth-clamp-enable (gs raster depth-clamp) :rasterizer-discard-enable (gs raster discard)
            :polygon-mode (gfx->vk polygon-mode (gs raster polygon-mode-front))
            :cull-mode (gfx->vk cull-mode (gs raster cull-mode))
            :front-face (gfx->vk front-face (gs raster front-face))
            :depth-bias-enable (gs depth-bias enable) :depth-bias-constant-factor (gs depth-bias constant)
            :depth-bias-clamp (gs depth-bias clamp) :depth-bias-slope-factor (gs depth-bias slope)
            :line-width (gs raster line-width))
    ;; multisampling
    (vk-set a VkSampleMask mask (gs multisample sample-mask))
    (vk-set a VkPipelineMultisampleStateCreateInfo ms
            :rasterization-samples (gs multisample samples) :p-sample-mask mask
            :alpha-to-coverage-enable (gs multisample alpha-to-coverage)
            :alpha-to-one-enable (gs multisample alpha-to-one))
    ;; depth and stencil
    (vk-set a VkPipelineDepthStencilStateCreateInfo ds
            :depth-test-enable (gs depth test) :depth-write-enable (gs depth write)
            :depth-compare-op (gfx->vk compare-op (gs depth compare))
            :depth-bounds-test-enable (gs depth bounds-test) :stencil-test-enable (gs stencil test)
            :min-depth-bounds (gs depth bounds-min) :max-depth-bounds (gs depth bounds-max)
            :front.fail-op (gfx->vk stencil-op (gs stencil-face 0 fail-op))
            :front.pass-op (gfx->vk stencil-op (gs stencil-face 0 pass-op))
            :front.depth-fail-op (gfx->vk stencil-op (gs stencil-face 0 depth-fail-op))
            :front.compare-op (gfx->vk compare-op (gs stencil-face 0 compare))
            :front.compare-mask (gs stencil-face 0 compare-mask) :front.write-mask (gs stencil-face 0 write-mask)
            :front.reference (gs stencil-face 0 reference)
            :back.fail-op (gfx->vk stencil-op (gs stencil-face 1 fail-op))
            :back.pass-op (gfx->vk stencil-op (gs stencil-face 1 pass-op))
            :back.depth-fail-op (gfx->vk stencil-op (gs stencil-face 1 depth-fail-op))
            :back.compare-op (gfx->vk compare-op (gs stencil-face 1 compare))
            :back.compare-mask (gs stencil-face 1 compare-mask) :back.write-mask (gs stencil-face 1 write-mask)
            :back.reference (gs stencil-face 1 reference))
    ;; colour blending, with the colour write enables chained
    (dotimes (c (gs blend count))
      (vk-set a VkPipelineColorBlendAttachmentState (vk-elt VkPipelineColorBlendAttachmentState atts c)
              :blend-enable (gs blend c enable)
              :src-color-blend-factor (gfx->vk blend-factor (gs blend c src-color))
              :dst-color-blend-factor (gfx->vk blend-factor (gs blend c dst-color))
              :color-blend-op (gfx->vk blend-op (gs blend c color-op))
              :src-alpha-blend-factor (gfx->vk blend-factor (gs blend c src-alpha))
              :dst-alpha-blend-factor (gfx->vk blend-factor (gs blend c dst-alpha))
              :alpha-blend-op (gfx->vk blend-op (gs blend c alpha-op))
              :color-write-mask (if (= fs 0) 0 (gs blend c write-mask)))
      (vk-set a VkBool32 (vk-elt VkBool32 writes c) (if (= fs 0) 0 (gs blend c write-enable))))
    (vk-set a VkPipelineColorWriteCreateInfoEXT cw :attachment-count (gs blend count) :p-color-write-enables writes)
    (vk-set a VkPipelineColorBlendStateCreateInfo cb :p-next cw
            :logic-op-enable (gs logic-op enable) :logic-op (gfx->vk logic-op (gs logic-op op))
            :attachment-count (gs blend count) :p-attachments atts
            :blend-constants.0 (gs blend-constant r) :blend-constants.1 (gs blend-constant g)
            :blend-constants.2 (gs blend-constant b) :blend-constants.3 (gs blend-constant a))
    ;; dynamic states
    (dotimes (bit (vk-dynamic-count))
      (when (logbitp bit dynamic)
        (vk-set a VkDynamicState (vk-elt VkDynamicState states nstates) (vk-dynamic-value bit))
        (setq nstates (+ nstates 1))))
    (vk-set a VkPipelineDynamicStateCreateInfo dyn :dynamic-state-count nstates :p-dynamic-states states)
    ;; dynamic rendering: the attachment formats
    (dotimes (c (gs color-target count))
      (vk-set a VkFormat (vk-elt VkFormat formats c) (gs color-target c format)))
    (vk-set a VkPipelineRenderingCreateInfo rend
            :color-attachment-count (gs color-target count) :p-color-attachment-formats formats
            :depth-attachment-format (gs depth-target format)
            :stencil-attachment-format (gs depth-target stencil-format))
    (vk-set a VkGraphicsPipelineCreateInfo info :p-next rend
            :stage-count nstage :p-stages stages
            :p-vertex-input-state vi :p-input-assembly-state ia :p-tessellation-state (if (/= tcs 0) ts 0)
            :p-viewport-state vs :p-rasterization-state rs :p-multisample-state ms
            :p-depth-stencil-state ds :p-color-blend-state cb :p-dynamic-state dyn
            :layout layout :base-pipeline-index -1)
    (if (= (host-vk-create-graphics-pipelines device 0 1 info 0 out) (vk-value VK_SUCCESS))
        (vk-read a VkPipeline out)
        0)))
