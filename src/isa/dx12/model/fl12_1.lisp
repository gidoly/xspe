;;;; fl12_1.lisp - Direct3D 12 Feature Level 12_1 [D3D12SPEC].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(defmodel fl12_1 :family dx12 :isa dx12 :role :gpu
  :doc "Direct3D 12 Feature Level 12_1 (conservative rasterization tier 1, ROVs)"
  :endian :little
  :feature-level #xC100
  :shader-model 51
  :resource-binding-tier 2
  :tiled-resources-tier 2
  :max-color-attachments 8
  :max-viewports 16
  :max-texture-2d 16384
  :features (:dx12 :resource-binding-tier2 :tiled-resources-tier2
             :typed-uav-load-additional-formats :shader-model-5-1
             :bc-pixel-formats :d24s8-depth-stencil
             :conservative-rasterization-tier1 :rasterizer-ordered-views))
