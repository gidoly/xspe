;;;; package.lisp - the ISA.DX12 package: Direct3D 12 GPU host described as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.dx12
  (:use :cl :core)
  (:export
    ;; registry, commands, formats, and limits (registry.lisp)
    #:dx12-value #:dx12-find-type #:dx12-find-value #:dx12-find-member
    #:dx12-find-command #:dx12-find-format
    #:dx12-limit #:dx12-feature #:dx12-feature-level-at-least
    #:*dx12-types* #:*dx12-type-list* #:*dx12-commands* #:*dx12-command-list*
    #:*dx12-formats* #:*dx12-limits* #:*dx12-features*
    #:dx12c-iface #:dx12c-name #:dx12c-params #:dx12c-sem
    #:dx12m-name #:dx12m-type #:dx12m-ptr #:dx12m-array
    #:dx12t-name #:dx12t-kind #:dx12t-base #:dx12t-members #:dx12t-values
    ;; C ABI struct/union layouts (layout.lisp)
    #:dx12-layout #:dx12-sizeof #:dx12-offsetof
    ;; DXGI formats as core texel formats (format.lisp)
    #:dx12-plan #:dx12-decode-plan #:dx12-guest-formats #:dx12-format-of #:dx12-format-transform
    #:dx12-format-host-bytes #:dx12-format-guest-bytes #:dx12-format-zero-pad-repack-p #:dx12-format-gpu-vrepack-kind #:dx12-texture-channel #:dx12-repack #:dx12-repack-span
    #:dx12-decode-format-of #:dx12-decode-host-bytes #:dx12-decode-channel
    #:dx12-srgb-format #:dx12-srgb-format-p #:dx12-depth-format-p #:dx12-vertex-format-align #:dx12-format-report
    ;; bump arena (arena.lisp)
    #:dx12-arena #:make-dx12-arena #:dx12-arena-p #:dx12-arena-capacity
    #:dx12a-bytes #:dx12a-base #:dx12a-ptr #:dx12a-overflow #:dx12a-init #:dx12a-reset #:dx12a-off #:dx12a-alloc
    #:dx12a-get8 #:dx12a-get16 #:dx12a-get32 #:dx12a-get64
    #:dx12a-put8 #:dx12a-put16 #:dx12a-put32 #:dx12a-put64
    #:dx12-elt #:dx12-alloc #:dx12-read #:dx12-set #:host-dx12-arena-base
    ;; machine state, enum maps, and semantics (defdx12.lisp, sem.lisp)
    #:dx12-model #:make-dx12-model #:dx12-model-p #:dx12-model-gfx #:dx12-model-arena
    #:dx12-model-pipes #:dx12-model-pipe-root-sigs #:dx12-model-pipe-count #:dx12-model-current-pso
    #:dx12-model-root-sigs #:dx12-model-root-sig-count #:dx12-model-graphics-root-sig
    #:dx12-model-compute-root-sig #:dx12-model-desc-heaps #:dx12-model-rtvs #:dx12-model-rtv-count
    #:dx12-model-dsv #:dx12-model-views #:dx12-model-render-pass-active
    #:dx12-model-predication-buffer #:dx12-model-predication-offset #:dx12-model-predication-op
    #:dx12-bool #:dx12->gfx #:gfx->dx12 #:dx12-topology-type
    #:defdx12 #:dx12-in #:dx12-out #:dx12-sem-cmds
    #:dx12-command-writes #:dx12-command-cost #:dx12-command-inputs #:dx12-command-fn
    #:dx12/rs-set-viewports #:dx12/rs-set-scissor-rects #:dx12/ia-set-primitive-topology
    #:dx12/ia-set-vertex-buffers #:dx12/ia-set-index-buffer #:dx12/ia-set-index-buffer-strip-cut-value
    #:dx12/om-set-blend-factor
    #:dx12/om-set-stencil-ref #:dx12/om-set-depth-bounds #:dx12/om-set-front-and-back-stencil-ref
    #:dx12/rs-set-depth-bias #:dx12/om-set-render-targets #:dx12/begin-render-pass #:dx12/end-render-pass
    #:dx12/set-descriptor-heaps #:dx12/set-graphics-root-descriptor-table
    #:dx12/set-graphics-root32bit-constants #:dx12/set-graphics-root-constant-buffer-view
    #:dx12/set-graphics-root-shader-resource-view #:dx12/clear-render-target-view
    #:dx12/clear-depth-stencil-view #:dx12/draw-instanced #:dx12/draw-indexed-instanced
    #:dx12/execute-indirect #:dx12/dispatch #:dx12/set-predication
    ;; PSO and root signature baking (pipe.lisp)
    #:*dx12-pipeline-writes* #:dx12-pipeline-writes #:dx12-pipeline-bake #:dx12-pipeline-apply
    ;; state helpers and value-taking cores (defdx12.lisp), for the D3D12X bridge (src/os/xbox/hle)
    #:dx12-alloc-handle #:dx12-register-resource #:dx12-register-heap #:dx12-register-dheap #:dx12-register-fence
    #:dx12-register-resource-from-desc
    #:dx12-queue-set-desc #:dx12-queue-execute #:dx12-queue-signal #:dx12-queue-wait
    #:dx12-pipe-add #:dx12-rootsig-add #:dx12-view-put #:dx12-view-copy
    #:dx12-resource-create #:dx12-dheap-cpu-start #:dx12-dheap-gpu-start #:dx12-copy-range
    #:dx12-resource-room #:dx12-dheap-room #:dx12-resource-gpu-va
    #:dx12-surf-bytes #:dx12-surf-compressed-p #:dx12-surf-block-bytes #:dx12-surf-block-dims
    #:dx12-surf-elements #:dx12-surf-size #:dx12-resource-size #:dx12-resource-servable-p
    #:dx12-fence-completed #:dx12-fence-set-event #:dx12-fence-set-value
    #:dx12-cmdlist-open-as #:dx12-cmdlist-close #:dx12-cmdlist-reset
    #:dx12-register-queue #:dx12-register-cmdlist #:dx12-queue-slot #:dx12-cmdlist-slot
    #:dx12-cmdlist-close-at #:dx12-cmdlist-reset-at
    #:dx12-root-sig-bake #:dx12/create-graphics-pipeline-state #:dx12/create-root-signature
    #:dx12/set-pipeline-state #:dx12/set-graphics-root-signature #:dx12/set-compute-root-signature
    ;; cost model and build-time plan selector (cost.lisp)
    #:*dx12-cost-classes* #:*dx12-cost-hook* #:*dx12-root-signature-max-dwords*
    #:dx12-cost-class #:dx12-cost
    #:dx12-measured-command-ns #:dx12-cost-hook-from-model
    #:dx12-derive-pass-host-props #:dx12-register-calibrated-pass-host
    #:dx12-binding-plan
    #:dx12-bar-upload-cap-bytes #:dx12-upload-ring-cap-bytes
    #:dx12-field-writers #:dx12-pipeline-field-p #:dx12-state-change-plan
    #:dx12-op-commands #:dx12-op-plans #:dx12-op-plan #:dx12-key-hash #:dx12-on #:dx12-op-case
    ;; resolute host interface (host.lisp)
    #:*dx12-trace* #:*dx12-reference-model* #:*dx12-reference-off* #:*dx12-hosts*
    #:*dx12-reference-features* #:*dx12-capability-keys*
    #:dx12-capability-hash-known-p #:dx12-probe-host-features
    #:dx12-trace-call #:dx12-reference-call
    #:host-dx12-on #:host-dx12-debug-active #:host-dx12-debug-check
    #:host-dx12-wave-lane-count-min #:host-dx12-wave-lane-count-max
    #:host-dx12-create-command-queue #:host-dx12-create-command-allocator
    #:host-dx12-command-allocator-reset #:host-dx12-create-command-list
    #:host-dx12-command-list-close #:host-dx12-command-list-reset
    #:host-dx12-command-queue-execute-command-lists #:host-dx12-create-fence
    #:host-dx12-command-queue-signal #:host-dx12-fence-wait #:host-dx12-fence-get-completed-value
    #:host-dx12-create-descriptor-heap #:host-dx12-get-descriptor-handle-increment-size
    #:host-dx12-descriptor-heap-cpu-start #:host-dx12-descriptor-heap-gpu-start
    #:host-dx12-create-heap #:host-dx12-create-committed-buffer
    #:host-dx12-create-committed-texture-2d #:host-dx12-create-committed-texture-2d-shared
    #:host-dx12-create-shared-handle #:host-dx12-open-shared-handle #:host-dx12-close-shared-handle
    #:host-dx12-resource-gpu-virtual-address #:host-dx12-resource-map #:host-dx12-resource-unmap
    #:host-dx12-create-render-target-view #:host-dx12-create-depth-stencil-view
    #:host-dx12-create-shader-resource-view #:host-dx12-create-constant-buffer-view
    #:host-dx12-create-unordered-access-view #:host-dx12-create-sampler
    #:host-dx12-create-root-signature #:host-dx12-create-root-signature-blob
    #:host-dx12-create-graphics-pipeline-state #:host-dx12-create-compute-pipeline-state
    #:host-dx12-release #:host-dx12-cmd-set-pipeline-state
    #:host-dx12-cmd-set-graphics-root-signature #:host-dx12-cmd-set-compute-root-signature
    #:host-dx12-cmd-set-descriptor-heaps #:host-dx12-cmd-set-graphics-root-descriptor-table
    #:host-dx12-cmd-set-graphics-root-32bit-constants #:host-dx12-cmd-set-graphics-root-constant-buffer-view
    #:host-dx12-cmd-set-graphics-root-shader-resource-view
    #:host-dx12-cmd-set-compute-root-descriptor-table #:host-dx12-cmd-set-compute-root-32bit-constants
    #:host-dx12-cmd-set-compute-root-constant-buffer-view #:host-dx12-cmd-set-compute-root-shader-resource-view
    #:host-dx12-cmd-set-compute-root-unordered-access-view
    #:host-dx12-cmd-rs-set-viewports #:host-dx12-cmd-rs-set-scissor-rects
    #:host-dx12-cmd-rs-set-depth-bias
    #:host-dx12-cmd-om-set-render-targets #:host-dx12-cmd-begin-render-pass
    #:host-dx12-cmd-end-render-pass #:host-dx12-cmd-om-set-blend-factor
    #:host-dx12-cmd-om-set-stencil-ref #:host-dx12-cmd-om-set-front-and-back-stencil-ref
    #:host-dx12-cmd-om-set-depth-bounds #:host-dx12-cmd-ia-set-primitive-topology
    #:host-dx12-cmd-ia-set-vertex-buffers #:host-dx12-cmd-ia-set-index-buffer
    #:host-dx12-cmd-ia-set-index-buffer-strip-cut-value
    #:host-dx12-cmd-set-predication
    #:host-dx12-cmd-clear-render-target-view #:host-dx12-cmd-clear-depth-stencil-view
    #:host-dx12-cmd-resource-barrier-transition #:host-dx12-cmd-resource-barrier-uav
    #:host-dx12-cmd-barrier-global #:host-dx12-cmd-barrier-buffer #:host-dx12-cmd-barrier-texture
    #:host-dx12-cmd-draw-instanced #:host-dx12-cmd-draw-indexed-instanced #:host-dx12-cmd-dispatch
    #:host-dx12-cmd-copy-buffer-region #:host-dx12-cmd-copy-texture-region #:host-dx12-cmd-copy-resource
    ;; emitters & samplers (emit.lisp, sampler.lisp)
    #:dx12-emit-viewport #:dx12-emit-viewports #:dx12-emit-scissor #:dx12-emit-scissors
    #:dx12-emit-topology #:dx12-emit-blend-factor #:dx12-emit-stencil-ref
    #:dx12-emit-front-and-back-stencil-ref #:dx12-emit-depth-bounds
    #:dx12-emit-depth-bias #:dx12-emit-index-buffer-strip-cut-value
    #:dx12-emit-set-predication
    #:dx12-resolve-strip-cut
    #:dx12-emit-vertex-buffer #:dx12-emit-vertex-buffers #:dx12-emit-index-buffer
    #:dx12-emit-bind-pipeline #:dx12-emit-bind-root-signature #:dx12-emit-render-targets
    #:dx12-emit-begin-render-pass #:dx12-emit-end-render-pass
    #:dx12-emit-clear-rtv #:dx12-emit-clear-dsv #:dx12-emit-draw #:dx12-emit-draw-indexed
    #:dx12-emit-empty-root-signature #:dx12-emit-graphics-pipeline #:dx12-emit-state
    #:dx12-address-mode #:dx12-filter #:dx12-swizzle-component #:dx12-shader-component-mapping
    #:dx12-fill-sampler-desc #:dx12-emit-sampler #:dx12-emit-srv #:dx12/create-sampler
    ;; static guest command-stream -> core:gfx recorder & clear packer (stream.lisp)
    #:dx12-stream #:make-dx12-stream #:*dx12-stream* #:dxs-arena #:dxs-gfx #:dxs-rtvs #:dxs-rtv-count
    #:dxs-t-ea #:dxs-t-pitch #:dxs-t-w #:dxs-t-h #:dxs-t-fmt #:dxs-vb-bufs #:dxs-vb-offs
    #:dxs-clear-serial #:dxs-draw-serial #:dxs-pso-dirty
    #:dx12-stream-reset #:dx12-stream-set-guest-target #:dx12-stream-create-pipeline #:dx12-stream-set-pipeline
    #:dx12-stream-rs-set-viewports #:dx12-stream-rs-set-scissor-rects
    #:dx12-stream-om-set-render-targets #:dx12-stream-ia-set-primitive-topology
    #:dx12-stream-ia-set-vertex-buffers #:dx12-stream-clear-rtv #:dx12-stream-draw-instanced
    #:dx12-pack-plans #:dx12-unorm #:dx12-clear-format-p #:dx12-pack-clear))
