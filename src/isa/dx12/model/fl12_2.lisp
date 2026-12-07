;;;; fl12_2.lisp - Direct3D 12 Feature Level 12_2 (DirectX 12 Ultimate) [D3D12SPEC].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(defmodel fl12_2 :family dx12 :isa dx12 :role :gpu
  :doc "Direct3D 12 Feature Level 12_2 (DirectX 12 Ultimate)"
  :endian :little
  :feature-level #xC200
  :shader-model 65
  :resource-binding-tier 3
  :tiled-resources-tier 3
  :max-color-attachments 8
  :max-viewports 16
  :max-texture-2d 16384
  :features (:dx12 :resource-binding-tier2 :resource-binding-tier3
             :tiled-resources-tier2 :tiled-resources-tier3
             :typed-uav-load-additional-formats :shader-model-5-1 :shader-model-6-5
             :bc-pixel-formats :d24s8-depth-stencil
             :conservative-rasterization-tier1 :conservative-rasterization-tier3
             :rasterizer-ordered-views :raytracing-tier1-1 :mesh-shader-tier1
             :variable-shading-rate-tier2 :sampler-feedback-tier0-9
             :enhanced-barriers))
