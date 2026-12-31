;;;; package.lisp - the ISA.VK package: host target Vulkan, described as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.vk
  (:use :cl :core)
  (:export
    ;; the Vulkan ISA (defvk.lisp, cost.lisp)
    #:defvk #:vk-sem-body #:vk-writes #:vk-cost #:*vk-cost-hook* #:vk-cost-hook-from-model
    #:vk-derive-pass-host-props #:vk-register-calibrated-pass-host #:vk-active-pass-host
    #:vk-descriptor-plan
    #:vk-bar-upload-cap-bytes #:vk-upload-ring-cap-bytes
    #:vk-state-change-plan #:vk-op-commands #:vk-op-plan #:vk-format-op-plan
    ;; the registry and layouts (registry.lisp, layout.lisp)
    #:vk-value #:vk-sizeof #:vk-offsetof #:vk-find-type #:vk-find-command
    ;; the build's limits, features and extensions (limits.lisp, gen/limits.lisp)
    #:vk-limit #:vk-feature #:vk-extension #:vk-limit-rt #:vk-feature-rt #:vk-extension-rt
    #:host-vk-feature #:host-vk-limit-f32 #:host-vk-limit-u64
    ;; the run-time emitter and its arena (emit.lisp, arena.lisp, host.lisp, defvk.lisp)
    #:vk-arena #:make-vk-arena #:vka-init #:vka-reset #:vka-overflow #:vk-alloc #:vk-set #:vk-read #:vk-elt
    #:gfx->vk #:vk-dynamic-bit-of #:*vk-trace* #:*vk-reference-model* #:*vk-reference-off* #:make-vk-model #:vk-model-reset #:vkm-arena #:vkm-gfx
    #:vk-emit-viewport #:vk-emit-scissor #:vk-emit-depth #:vk-emit-raster #:vk-emit-stencil-reference
    #:vk-emit-blend-constants #:vk-emit-bind-pipeline #:vk-emit-vertex-buffer #:vk-emit-index-buffer
    #:vk-emit-begin-rendering #:vk-emit-begin-rendering-ops #:vk-emit-end-rendering #:vk-emit-clear #:vk-emit-draw #:vk-emit-draw-indexed
    #:vk-emit-graphics-pipeline #:vk-emit-shader-module
    #:host-vk-destroy-pipeline #:host-vk-destroy-shader-module
    ;; formats (format.lisp): guest formats lowered to Vulkan's, derived
    #:vk-format-of #:vk-decode-format-of #:vk-decode-bytes-of #:vk-decode-float-p #:vk-decode-plan #:vk-bc7-supported-p #:vk-format-transform #:vk-format-host-bytes #:vk-format-zero-pad-repack-p #:vk-texture-channel #:vk-repack #:vk-repack-span #:vk-unpack
    #:*vk-depth-pick* #:*vk-depth-has* #:*vk-spec-one-of* #:vk-depth-alternatives #:*vk-format-on* #:vk-optional-hosts #:vk-optional-plan
    #:vk-srgb-format #:vk-srgb-format-p #:vk-compare-format-p #:vk-depth-format-p #:vk-color-compat-class #:vk-format-numeric-kind #:vk-format-report #:vk-format-feature-p
    ;; samplers, views, pushed textures (sampler.lisp)
    #:vk-emit-sampler #:vk-emit-image-view #:vk-texture-writes #:vk-frag-sto-writes #:vk-emit-descriptors #:vk-emit-descriptor-set #:vk-destroy-sampler #:vk-destroy-image-view
    ;; the plans the device takes (cost.lisp)
    #:vk-on #:vk-op-case #:vk-op-plans #:host-vk-on #:vk-key-hash
    ;; wait pricing and timeline semaphore capability (wait.lisp)
    #:vk-wait-price-resolve #:vk-wait-cpu-ns #:vk-wait-refresh-prices
    #:vk-timeline-semaphore-available-p #:vk-wait-feature #:vk-wait-available-p
    ;; a GPU's chip, family and cost model (gpus.lisp)
    #:vk-gpu-cost-model))
