;;;; vkdx12.lisp - eval/trace test for thin Vulkan -> Direct3D 12 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :vkdx12)

(setq *print-pretty* nil)

;; 1. Derived core:texfmt format mappings
(dolist (fmt-name '("VK_FORMAT_R8G8B8A8_UNORM"
                    "VK_FORMAT_R8G8B8A8_SRGB"
                    "VK_FORMAT_B8G8R8A8_UNORM"
                    "VK_FORMAT_R32G32B32A32_SFLOAT"
                    "VK_FORMAT_D32_SFLOAT"
                    "VK_FORMAT_D24_UNORM_S8_UINT"))
  (let* ((vk-code (isa.vk::vk-find-value fmt-name))
         (dx-code (vk->dx12-format vk-code)))
    (format t "fmt ~A (~D) -> dxgi ~D~%" fmt-name vk-code dx-code)))

;; 2. Derived state-change planning: isa.vk writes -> isa.dx12:dx12-state-change-plan
(dolist (cmd '("vkCmdSetViewport" "vkCmdSetScissor" "vkCmdBindVertexBuffers2"
               "vkCmdBeginRendering" "vkCmdBindPipeline"))
  (let ((plan (isa.dx12:dx12-state-change-plan
               (vkdx12-dx12-fields (isa.vk:vk-writes cmd))
               :pipeline-cached t)))
    (format t "plan ~A -> ~S (cost ~S)~%" cmd (getf plan :commands) (getf plan :cost))))

;; 3. Guest Vulkan command sequence lowered onto DX12 presenter trace
(present:present-dx12-trace-reset t)
(setq isa.dx12:*dx12-trace* (list :start))
(let* ((rc (present:present-open 64 64 2))
       (img (present:present-target 64 64 (isa.dx12:dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
       (m (vkdx12-vk))
       (a (vkdx12-arena)))
  (vkdx12-reset)
  (isa.vk:vka-reset a)
  (vkdx12-set-targets img 0)
  (present:present-frame present:*present*)
  (let* ((vb-off (present:present-upload 96 16))
         (vb-va (present:present-upload-gpu-va vb-off))
         (info (isa.vk:vk-alloc a "VkGraphicsPipelineCreateInfo"))
         (ia (isa.vk:vk-alloc a "VkPipelineInputAssemblyStateCreateInfo"))
         (vs (isa.vk:vk-alloc a "VkPipelineViewportStateCreateInfo"))
         (vp (isa.vk:vk-alloc a "VkViewport"))
         (sc (isa.vk:vk-alloc a "VkRect2D"))
         (rs (isa.vk:vk-alloc a "VkPipelineRasterizationStateCreateInfo"))
         (cb (isa.vk:vk-alloc a "VkPipelineColorBlendStateCreateInfo"))
         (att (isa.vk:vk-alloc a "VkPipelineColorBlendAttachmentState"))
         (rend (isa.vk:vk-alloc a "VkPipelineRenderingCreateInfo"))
         (fmts (isa.vk:vk-alloc a "VkFormat" 1))
         (pout (isa.vk:vk-alloc a "VkPipeline")))
    (isa.vk:vk-set a "VkPipelineInputAssemblyStateCreateInfo" ia
                   :topology (isa.vk:vk-value "VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST"))
    (isa.vk:vk-set a "VkViewport" vp :x 0.0 :y 0.0 :width 64.0 :height 64.0 :min-depth 0.0 :max-depth 1.0)
    (isa.vk:vk-set a "VkRect2D" sc :offset.x 0 :offset.y 0 :extent.width 64 :extent.height 64)
    (isa.vk:vk-set a "VkPipelineViewportStateCreateInfo" vs :viewport-count 1 :p-viewports vp :scissor-count 1 :p-scissors sc)
    (isa.vk:vk-set a "VkPipelineRasterizationStateCreateInfo" rs
                   :cull-mode (isa.vk:vk-value "VK_CULL_MODE_NONE"))
    (isa.vk:vk-set a "VkPipelineColorBlendAttachmentState" att
                   :blend-enable 0 :color-write-mask #xF)
    (isa.vk:vk-set a "VkPipelineColorBlendStateCreateInfo" cb :attachment-count 1 :p-attachments att)
    (isa.vk:vk-set a "VkFormat" fmts (isa.vk:vk-value "VK_FORMAT_R8G8B8A8_UNORM"))
    (isa.vk:vk-set a "VkPipelineRenderingCreateInfo" rend
                   :color-attachment-count 1 :p-color-attachment-formats fmts)
    (isa.vk:vk-set a "VkGraphicsPipelineCreateInfo" info
                   :p-next rend :p-input-assembly-state ia :p-viewport-state vs
                   :p-rasterization-state rs :p-color-blend-state cb)
    (isa.vk::vk/create-graphics-pipelines m 0 0 1 info 0 pout)
    (let ((ph (isa.vk:vk-read a "VkPipeline" pout))
          (b (isa.vk:vk-alloc a "VkVertexInputBindingDescription2EXT"))
          (at (isa.vk:vk-alloc a "VkVertexInputAttributeDescription2EXT" 2))
          (bufs (isa.vk:vk-alloc a "VkBuffer" 1))
          (offs (isa.vk:vk-alloc a "VkDeviceSize" 1))
          (szs (isa.vk:vk-alloc a "VkDeviceSize" 1))
          (strs (isa.vk:vk-alloc a "VkDeviceSize" 1))
          (ri (isa.vk:vk-alloc a "VkRenderingInfo"))
          (ca (isa.vk:vk-alloc a "VkRenderingAttachmentInfo" 1)))
      (isa.vk::vk/cmd-bind-pipeline m (isa.vk:vk-value "VK_PIPELINE_BIND_POINT_GRAPHICS") ph)
      (vkdx12-step 1)
      (isa.vk::vk/cmd-set-viewport m 0 1 vp)
      (isa.vk::vk/cmd-set-scissor m 0 1 sc)
      (isa.vk:vk-set a "VkVertexInputBindingDescription2EXT" b
                     :binding 0 :stride 32 :input-rate (isa.vk:vk-value "VK_VERTEX_INPUT_RATE_VERTEX") :divisor 1)
      (isa.vk:vk-set a "VkVertexInputAttributeDescription2EXT" at
                     :location 0 :binding 0 :format (isa.vk:vk-value "VK_FORMAT_R32G32B32A32_SFLOAT") :offset 0)
      (isa.vk:vk-set a "VkVertexInputAttributeDescription2EXT"
                     (isa.vk:vk-elt "VkVertexInputAttributeDescription2EXT" at 1)
                     :location 1 :binding 0 :format (isa.vk:vk-value "VK_FORMAT_R32G32B32A32_SFLOAT") :offset 16)
      (isa.vk::vk/cmd-set-vertex-input-ext m 1 b 2 at)
      (isa.vk:vk-set a "VkBuffer" bufs vb-va)
      (isa.vk:vk-set a "VkDeviceSize" offs 0)
      (isa.vk:vk-set a "VkDeviceSize" szs 96)
      (isa.vk:vk-set a "VkDeviceSize" strs 32)
      (isa.vk::vk/cmd-bind-vertex-buffers2 m 0 1 bufs offs szs strs)
      (isa.vk:vk-set a "VkRenderingAttachmentInfo" ca
                     :image-view (present:present-target-view img)
                     :load-op (isa.vk:vk-value "VK_ATTACHMENT_LOAD_OP_CLEAR")
                     :clear-value.color.float32.0 0.0
                     :clear-value.color.float32.1 0.0
                     :clear-value.color.float32.2 0.0
                     :clear-value.color.float32.3 1.0)
      (isa.vk:vk-set a "VkRenderingInfo" ri
                     :render-area.extent.width 64 :render-area.extent.height 64
                     :layer-count 1 :color-attachment-count 1 :p-color-attachments ca)
      (isa.vk::vk/cmd-begin-rendering m ri)
      (vkdx12-step 0)
      (isa.vk::vk/cmd-draw m 3 1 0 0)
      (vkdx12-step 0)
      (isa.vk::vk/cmd-end-rendering m)))
  (present:present-frame-end present:*present* img)
  (present:present-target-free img)
  (present:present-close)
  (format t "open=~D frames=~D draws=~D dxgi-rtv=~D dxgi-vtx=~D~%"
          rc (present:pr-frames present:*present*) (present:pr-draws present:*present*)
          (core:gfx-ref (vkdx12-gfx) color-target 0 format)
          (core:gfx-ref (vkdx12-gfx) vertex-attribute 0 format))
  (dolist (e (reverse (butlast present:*present-dx12-trace*)))
    (format t "dx12p: ~{~S~^ ~}~%" e))
  (dolist (e (reverse (butlast isa.dx12:*dx12-trace*)))
    (format t "dx12: ~A~%" (car e))))

;; 4. Derived SPIR-V -> DXIL shader container check
(multiple-value-bind (bytes len)
    (isel:spv->dxil-translate
     '((r1 "OpIAdd" :u32 (:u32 :u32) (a b))
       (r2 "OpBitwiseXor" :u32 (:u32 :u32) (r1 #x0F0F0F0F))))
  (let ((magic (logior (aref bytes 0)
                       (ash (aref bytes 1) 8)
                       (ash (aref bytes 2) 16)
                       (ash (aref bytes 3) 24))))
    (format t "spv->dxil: ok=~D magic=#x~8,'0X nonzero=~D~%"
            (if (and (> len 64) (= magic #x43425844)) 1 0) magic (if (> len 0) 1 0))))
