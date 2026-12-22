;;;; sampler.lisp - Direct3D 12 sampler and shader resource view helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(defdx12 ("ID3D12Device" "CreateSampler") (p-desc dest-descriptor)
  "create a sampler descriptor at CPU descriptor handle DEST-DESCRIPTOR from P-DESC"
  (:cost :bake)
  (let* ((a (dx12-model-arena m))
         (flt (dx12-read a "D3D12_SAMPLER_DESC" p-desc "Filter"))
         (au (dx12-read a "D3D12_SAMPLER_DESC" p-desc "AddressU"))
         (av (dx12-read a "D3D12_SAMPLER_DESC" p-desc "AddressV"))
         (aw (dx12-read a "D3D12_SAMPLER_DESC" p-desc "AddressW"))
         (bias (dx12-read a "D3D12_SAMPLER_DESC" p-desc "MipLODBias"))
         (aniso (dx12-read a "D3D12_SAMPLER_DESC" p-desc "MaxAnisotropy"))
         (cmp (dx12-read a "D3D12_SAMPLER_DESC" p-desc "ComparisonFunc"))
         (b0 (dx12-read a "D3D12_SAMPLER_DESC" p-desc "BorderColor[0]"))
         (b1 (dx12-read a "D3D12_SAMPLER_DESC" p-desc "BorderColor[1]"))
         (b2 (dx12-read a "D3D12_SAMPLER_DESC" p-desc "BorderColor[2]"))
         (b3 (dx12-read a "D3D12_SAMPLER_DESC" p-desc "BorderColor[3]"))
         (min-lod (dx12-read a "D3D12_SAMPLER_DESC" p-desc "MinLOD"))
         (max-lod (dx12-read a "D3D12_SAMPLER_DESC" p-desc "MaxLOD")))
    ;; the static record keeps the filter and the three address modes (aux: U + 16 V + 256 W); the full description
    ;; stays in the host table below
    (dx12-view-put m dest-descriptor 6 flt (+ au (* 16 av) (* 256 aw)) 0)
    (setf (gethash dest-descriptor (dx12-model-views m))
          (list :sampler t :filter flt
                :address-u au :address-v av :address-w aw
                :lod-bias bias :max-anisotropy aniso :compare cmp
                :border (list b0 b1 b2 b3)
                :min-lod min-lod :max-lod max-lod))))

(defun dx12-address-mode (mode)
  "canonical address-mode code -> D3D12_TEXTURE_ADDRESS_MODE"
  (cond
    ((= mode (gfx-code address-mode clamp)) (dx12-value "D3D12_TEXTURE_ADDRESS_MODE_CLAMP"))
    ((or (= mode (gfx-code address-mode mirror-once-clamp-to-border))
         (= mode (gfx-code address-mode mirror-once-clamp)))
     (dx12-value "D3D12_TEXTURE_ADDRESS_MODE_MIRROR_ONCE"))
    (t (gfx->dx12 address-mode mode))))

(defun dx12-filter (min-filter mag-filter mip-mode anisotropy compare-enable &optional (reduction 0))
  "encode D3D12_FILTER bitmask from canonical min/mag/mip filters, anisotropy, compare flag, and reduction mode"
  (let* ((red (cond ((/= compare-enable 0) #x80)
                    ((= reduction (gfx-code reduction-mode min)) #x100)
                    ((= reduction (gfx-code reduction-mode max)) #x180)
                    (t 0)))
         (base (if (> anisotropy 1.0)
                   (dx12-value "D3D12_FILTER_ANISOTROPIC")
                   (logior (if (= min-filter (gfx-code filter linear)) #x10 0)
                           (if (= mag-filter (gfx-code filter linear)) #x04 0)
                           (if (= mip-mode (gfx-code mipmap-mode linear)) #x01 0)))))
    (logior base red)))

(defun dx12-swizzle-component (swizzle identity-slot)
  "canonical component-swizzle -> D3D12_SHADER_COMPONENT_MAPPING (0..5)"
  (cond
    ((= swizzle (gfx-code component-swizzle identity)) identity-slot)
    ((= swizzle (gfx-code component-swizzle zero)) (dx12-value "D3D12_SHADER_COMPONENT_MAPPING_FORCE_VALUE_0"))
    ((= swizzle (gfx-code component-swizzle one)) (dx12-value "D3D12_SHADER_COMPONENT_MAPPING_FORCE_VALUE_1"))
    ((= swizzle (gfx-code component-swizzle r)) (dx12-value "D3D12_SHADER_COMPONENT_MAPPING_FROM_MEMORY_COMPONENT_0"))
    ((= swizzle (gfx-code component-swizzle g)) (dx12-value "D3D12_SHADER_COMPONENT_MAPPING_FROM_MEMORY_COMPONENT_1"))
    ((= swizzle (gfx-code component-swizzle b)) (dx12-value "D3D12_SHADER_COMPONENT_MAPPING_FROM_MEMORY_COMPONENT_2"))
    ((= swizzle (gfx-code component-swizzle a)) (dx12-value "D3D12_SHADER_COMPONENT_MAPPING_FROM_MEMORY_COMPONENT_3"))
    (t identity-slot)))

(defun dx12-shader-component-mapping (sr sg sb sa)
  "D3D12_ENCODE_SHADER_4_COMPONENT_MAPPING(r, g, b, a)"
  (logior (dx12-swizzle-component sr 0)
          (ash (dx12-swizzle-component sg 1) 3)
          (ash (dx12-swizzle-component sb 2) 6)
          (ash (dx12-swizzle-component sa 3) 9)
          (ash 1 12)))

(defun dx12-fill-sampler-desc (a desc g i &optional (force-cmp 0))
  "populate Dx12SamplerDesc at arena address DESC from core:gfx sampler I"
  (let* ((cmp-en (if (/= force-cmp 0) 1 (gfx-ref g sampler i compare-enable)))
         (aniso (gfx-ref g sampler i anisotropy))
         (flt (dx12-filter (gfx-ref g sampler i min-filter)
                           (gfx-ref g sampler i mag-filter)
                           (gfx-ref g sampler i mipmap-mode)
                           aniso cmp-en (gfx-ref g sampler i reduction)))
         (cmp-src (gfx-ref g sampler i compare))
         (cmp (cond ((zerop cmp-en) (dx12-value "D3D12_COMPARISON_FUNC_NEVER"))
                    ((/= (gfx-ref g sampler i compare-enable) 0) (gfx->dx12 compare-op cmp-src))
                    (t (dx12-value "D3D12_COMPARISON_FUNC_LESS_EQUAL"))))
         (max-aniso (if (> aniso 1.0) (min 16 (max 1 (truncate aniso))) 1))
         (mip-none (= (gfx-ref g sampler i mipmap-mode) (gfx-code mipmap-mode none)))
         (min-lod (if mip-none 0.0 (gfx-ref g sampler i min-lod)))
         (max-lod (if mip-none 0.0 (gfx-ref g sampler i max-lod))))
    (dx12-set a "Dx12SamplerDesc" desc
              :filter flt
              :address-u (dx12-address-mode (gfx-ref g sampler i address-u))
              :address-v (dx12-address-mode (gfx-ref g sampler i address-v))
              :address-w (dx12-address-mode (gfx-ref g sampler i address-w))
              :mip-lod-bias (gfx-ref g sampler i lod-bias)
              :max-anisotropy max-aniso
              :comparison-func cmp
              :border-color[0] (gfx-ref g sampler i border-r)
              :border-color[1] (gfx-ref g sampler i border-g)
              :border-color[2] (gfx-ref g sampler i border-b)
              :border-color[3] (gfx-ref g sampler i border-a)
              :min-lod (gfx-ref g sampler i min-lod)
              :max-lod max-lod)
    desc))

(defun dx12-emit-sampler (a device g i cpu-handle)
  "allocate a Dx12SamplerDesc from core:gfx sampler I and call host_dx12_create_sampler"
  (let ((desc (dx12-alloc a "Dx12SamplerDesc")))
    (dx12-fill-sampler-desc a desc g i 0)
    (host-dx12-create-sampler device desc cpu-handle)
    desc))

(defun dx12-emit-srv (a device resource format mip-levels sr sg sb sa cpu-handle)
  "allocate a D3D12_SHADER_RESOURCE_VIEW_DESC for Texture2D and bind at CPU-HANDLE"
  (let ((desc (dx12-alloc a "D3D12_SHADER_RESOURCE_VIEW_DESC")))
    (dx12-set a "D3D12_SHADER_RESOURCE_VIEW_DESC" desc
              :format format
              :view-dimension (dx12-value "D3D12_SRV_DIMENSION_TEXTURE2D")
              :shader4-component-mapping (dx12-shader-component-mapping sr sg sb sa))
    (dx12-set a "D3D12_TEX2D_SRV"
              (+ desc (dx12-offsetof "D3D12_SHADER_RESOURCE_VIEW_DESC" "Texture2D"))
              :most-detailed-mip 0
              :mip-levels mip-levels
              :plane-slice 0
              :resource-min-lod-clamp 0.0)
    (host-dx12-create-shader-resource-view device resource desc cpu-handle)
    desc))
