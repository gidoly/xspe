;;;; dx12vk.lisp - eval/trace test for thin Direct3D 12 -> Vulkan lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dx12vk)

(setq *print-pretty* nil)

;; 1. Derived core:texfmt format mappings
(dolist (fmt-name '("DXGI_FORMAT_R8G8B8A8_UNORM"
                    "DXGI_FORMAT_R8G8B8A8_UNORM_SRGB"
                    "DXGI_FORMAT_B8G8R8A8_UNORM"
                    "DXGI_FORMAT_R32G32B32A32_FLOAT"
                    "DXGI_FORMAT_D32_FLOAT"
                    "DXGI_FORMAT_D24_UNORM_S8_UINT"))
  (let* ((dx-code (isa.dx12::dx12-find-value fmt-name))
         (vk-code (dx12->vk-format dx-code)))
    (format t "fmt ~A (~D) -> vk ~D~%" fmt-name dx-code vk-code)))

;; 2. Derived state-change planning: isa.dx12 writes -> isa.vk:vk-state-change-plan
(dolist (pair '(("ID3D12GraphicsCommandList" "RSSetViewports")
                ("ID3D12GraphicsCommandList" "RSSetScissorRects")
                ("ID3D12GraphicsCommandList" "IASetVertexBuffers")
                ("ID3D12GraphicsCommandList" "OMSetRenderTargets")
                ("ID3D12GraphicsCommandList" "SetPipelineState")))
  (let ((plan (isa.vk:vk-state-change-plan
               (dx12vk-vk-fields (isa.dx12:dx12-command-writes (first pair) (second pair)))
               :dynamic present::*present-dynamic-states*)))
    (format t "plan ~A::~A -> ~S~%" (first pair) (second pair) plan)))

;; 3. Guest DX12 commands lowered onto Vulkan presenter trace
(defvar *dx12vk-ref-model* (isa.vk:make-vk-model))
(setq present:*present-arena* (isa.vk:vkm-arena *dx12vk-ref-model*)
      isa.vk:*vk-reference-model* *dx12vk-ref-model*
      isa.vk:*vk-trace* present:*present-arena*
      present:*present-trace* t)
(let ((rc (dx12vk-open 64 64 2)))
  (let* ((a (dx12vk-arena))
         (vk-fmt (dx12->vk-format (isa.dx12:dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
         (img (present:host-vkp-image 64 64 vk-fmt))
         (rtv (present:host-vkp-image-view img))
         (rtvs (isa.dx12:dx12-alloc a "D3D12_CPU_DESCRIPTOR_HANDLE" 1))
         (vp (isa.dx12:dx12-alloc a "D3D12_VIEWPORT" 1))
         (sc (isa.dx12:dx12-alloc a "D3D12_RECT" 1))
         (elts (isa.dx12:dx12-alloc a "Dx12InputElementDesc" 2))
         (desc (isa.dx12:dx12-alloc a "Dx12GraphicsPipelineDesc"))
         (vbv (isa.dx12:dx12-alloc a "Dx12VertexBufferView" 1)))
    (dx12vk-set-target img 64 64)
    (isa.dx12:dx12-set a "Dx12InputElementDesc" elts
                       :semantic-index 0 :format (isa.dx12:dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")
                       :input-slot 0 :aligned-byte-offset 0 :input-slot-class 0)
    (isa.dx12:dx12-set a "Dx12InputElementDesc" (isa.dx12:dx12-elt "Dx12InputElementDesc" elts 1)
                       :semantic-index 0 :format (isa.dx12:dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")
                       :input-slot 0 :aligned-byte-offset 16 :input-slot-class 0)
    (isa.dx12:dx12-set a "Dx12GraphicsPipelineDesc" desc
                       :primitive-topology-type 3
                       :cull-mode (isa.dx12:dx12-value "D3D12_CULL_MODE_NONE")
                       :num-render-targets 1
                       "rtv_formats[0]" (isa.dx12:dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
                       :num-input-elements 2 :input-elements elts
                       :sample-count 1)
    (let ((pso (dx12vk-create-graphics-pipeline desc)))
      (dx12vk-set-pipeline pso)
      (isa.dx12:dx12-set a "D3D12_VIEWPORT" vp :top-left-x 0.0 :top-left-y 0.0 :width 64.0 :height 64.0 :min-depth 0.0 :max-depth 1.0)
      (dx12vk-rs-set-viewports 1 vp)
      (isa.dx12:dx12-set a "D3D12_RECT" sc :left 0 :top 0 :right 64 :bottom 64)
      (dx12vk-rs-set-scissor-rects 1 sc)
      (isa.dx12:dx12-set a "D3D12_CPU_DESCRIPTOR_HANDLE" rtvs :ptr rtv)
      (dx12vk-om-set-render-targets 1 rtvs 0)
      (dx12vk-ia-set-primitive-topology 4)
      (isa.dx12:dx12-set a "Dx12VertexBufferView" vbv :buffer-location #x1000 :size-in-bytes 96 :stride-in-bytes 32)
      (dx12vk-ia-set-vertex-buffers 0 1 vbv (present:pr-upload-buffer present:*present*) 0)
      (dx12vk-clear-rtv rtv 0.0 0.0 0.0 1.0 0 0 64 64)
      (dx12vk-flush-ops)
      (dx12vk-draw-instanced 3 1 0 0)
      (dx12vk-flush-ops)
      (dx12vk-end-frame))
    (present:host-vkp-image-free img)
    (dx12vk-close)
    (format t "open=~D frames=~D draws=~D vk-rtv=~D vk-vtx=~D~%"
            rc (present:pr-frames present:*present*) (present:pr-draws present:*present*)
            (core:gfx-ref (dx12vk-vg) color-target 0 format)
            (core:gfx-ref (dx12vk-vg) vertex-attribute 0 format))))

;; 4. Derived DXIL -> SPIR-V shader module check
(multiple-value-bind (words nwords)
    (isel:dxil->spv-translate
     '((r1 "add" :u32 (:u32 :u32) (#x10203040 #x01020304))
       (r2 "xor" :u32 (:u32 :u32) (r1 #x0F0F0F0F))))
  (format t "dxil->spv: ok=~D magic=#x~8,'0X nwords=~D~%"
          (if (and (> nwords 5) (= (aref words 0) #x07230203)) 1 0)
          (aref words 0) nwords))
