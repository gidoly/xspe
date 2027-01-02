;;;; package.lisp - the PRESENT package: the abstract graphics state on Vulkan, whatever GPU wrote it; frames shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present
  (:use :cl :core :isa.vk)
  (:export
    ;; the presenter (frame.lisp): open it, render the state's targets, clears, pipelines, show
    #:present #:*present* #:*present-arena* #:*present-gfx* #:present-open #:present-close #:present-poll
    #:present-frame #:present-frame-end #:present-end-pass #:present-pass #:+present-pass-whole+ #:present-clear #:present-pipeline #:present-use-pipeline #:present-pipeline-key
    #:present-copy-gfx #:present-align #:present-skip #:present-mix #:present-texture-hash #:present-texture-sums-kib
    #:present-note-depth-clip-control #:*present-depth-clip-control-dropped* #:*present-depth-clip-control-said*
    #:texrefusal-count #:texrefusal-said
    #:present-sampler-key #:present-surface-vk-format
    #:present-image-attach #:present-max-images #:present-gpu-open #:present-gpu-close #:present-pair-reset #:present-target-forget #:present-target-layers-swap #:present-target-drop-image #:present-prepare-targets
    #:present-retire-shader #:present-texture-fs #:present-read-tile-w #:present-read-tile-h
    #:present-read-rect #:present-read-rect-enqueue #:present-read-rect-enqueue-active #:present-read-flush-wait
    #:present-read-depth-stencil-rect #:present-read-image-wait
    #:present-writeback-sync-p #:present-writeback-ask #:present-writeback-put #:present-writeback-piece
    #:present-writeback-units #:present-writeback-display
    #:present-read-target-at
    #:present-clear-pass-rect #:present-reset-vertex-input #:present-reset-blend-default
    #:present-emit-rewritten-draw #:present-readback-compute-buffers #:present-compute-dispatch
    #:present-compute-dispatch-indirect #:present-dispatch-indirect #:present-write-gpu-semaphore
    #:present-mesh-supported #:present-mesh-pipeline #:present-mesh-pipeline-free #:present-draw-mesh-tasks
    #:+gfx-win-cap+ #:+gfx-win-wb-cap+ #:gfx-win-reset #:gfx-win-add #:gfx-win-count #:gfx-win-addr #:gfx-win-size
    #:gfx-win-wb-reset #:gfx-win-wb-find #:gfx-win-wb-locate #:gfx-win-wb-span-from #:gfx-win-wb-gap-from #:gfx-win-wb-next-piece #:gfx-win-wb-next-word #:gfx-win-wb-set-next-word
    #:gfx-win-wb-record #:gfx-win-wb-prune-covered #:gfx-win-wb-count #:gfx-win-wb-gen #:gfx-win-wb-write-gen #:gfx-win-wb-write-gen-bump #:gfx-win-wb-addr #:gfx-win-wb-size #:gfx-win-wb-off #:gfx-win-wb-set-off
    #:gfx-win-wb-span #:gfx-win-wb-span-range #:gfx-win-wb-extract-range
    #:gfx-win-wb-mark-clear #:gfx-win-wb-mark-set #:gfx-win-wb-close-marks #:gfx-win-wb-extract-marked
    #:gfx-win-wb-pack-off #:gfx-win-wb-set-pack-off #:gfx-win-wb-mark-p #:gfx-win-wb-marked-overlaps-p
    #:gfx-win-wb-entry-gen #:gfx-win-wb-flushed-gen #:gfx-win-wb-set-flushed-gen #:gfx-win-wb-touch-range
    #:gfx-win-wb-dirty-overlaps-p #:gfx-win-wb-mark-dirty-range #:gfx-win-wb-prune-clean-range
    #:gfx-win-wb-live-bytes #:gfx-win-wb-live-bytes-range
    #:gfx-win-sel-addr #:gfx-win-sel-size #:gfx-win-sel-off
    #:gfx-win-wb-overlaps-p #:gfx-win-wb-stats-reset #:gfx-win-wb-note-dispatch #:gfx-win-wb-stats
    #:present-vk-flush-win-wb #:present-vk-flush-win-wb-range #:present-vk-flush-win-wb-marked #:present-vk-enqueue-win-wb-marked #:present-before-flush #:*present-ssbo-staging*
    #:present-vk-timeline-submitted #:present-vk-timeline-completed #:present-vk-wait-timeline
    #:gfx-win-wb-note-direct-bind #:gfx-win-wb-direct-stats #:gfx-paged-wb-wmem
    #:*gfx-rt-mip-offs* #:gfx-rt-mip-offs-reset #:gfx-rt-mip-offs-set #:gfx-rt-mip-offs-get #:gfx-rt-mip-offs-count
    #:define-present-skip #:present-valid-viewport-p #:present-set-sampler
    #:present-reserve-gcn-data #:present-prepare-pipeline-gfx
    #:present-reserve-upload #:present-upload-block #:present-with-image-upload
    #:present-emit-dynamic-state #:present-emit-vertex-buffer #:present-emit-upload-vb
    #:+present-dyn-vp+ #:+present-dyn-sc+ #:+present-dyn-depth+ #:+present-dyn-raster+
    #:+present-dyn-stencil+ #:+present-dyn-blend+ #:+present-dyn-all+
    #:present-dyn-hint-set #:present-dyn-hint-reset #:present-dyn-hint-get #:*present-draw-mutated-vfmt*
    #:*present-vfmt-stamp-hits* #:*present-vfmt-stamp-misses* #:*present-vb-stamp-hits* #:*present-vb-stamp-misses*
    #:present-vk-pass-targets-key
    #:present-cbuf-gen-hint-set #:present-cbuf-gen-hint-reset
    #:pr-dyn-draws #:pr-dyn-emitted #:pr-dyn-skipped
    #:present-ubo-align #:present-ubo-alloc #:present-nan-preserve
    #:present-sample-image #:present-quad-vertices #:present-init-quad-gfx #:present-draw-texture-quad
    #:present-target-at #:present-color-target-at #:present-depth-target-at #:present-target-at-sized #:present-color-target-image #:present-has-target-image-p
    #:present-target-touch #:present-target-touch-image #:present-target-active-p #:present-target-check-lost
    #:present-refresh-crop #:present-copy-image-rect #:present-ensure-color-target #:present-ensure-depth-target
    #:present-image-layers #:present-color-direct-p #:present-put-wmem #:present-upload-2d-begin #:present-upload-2d-end
    #:present-stage-cwb-image #:present-free-cwb-image
    #:host-vkp-blit-image-rect #:host-vkp-image-geom #:host-vkp-copy-image-all #:present-show-target
    #:present-invalidate-targets #:present-note-target-writes
    #:+texcache-entries+ #:+texcache-recheck-max-bytes+ #:texcache-evict-lru #:texcache-pin-reset #:texcache-pin-image #:texcache-pinned-p #:texcache-hash #:texcache-set-hash #:texcache-check-serial
    #:texcache-set-check-serial #:texcache-invalidate #:texcache-rt-gen #:texcache-set-rt-gen #:texcache-cwb-gen #:texcache-set-cwb-gen
    #:texcache-nonrt-hash #:texcache-set-nonrt-hash #:texcache-seed-nonrt-hash #:present-guest-bytes-hash
    #:texcache-probe #:texcache-image #:texcache-valid #:texcache-rt-overlay-plan #:*texcache-rt-ov-attached* #:*texcache-rt-ov-alias*
    #:texcache-dirty-lo #:texcache-dirty-hi #:texcache-clear-dirty #:texcache-mark-dirty
    #:texcache-dirty-row-band #:texcache-watch-seen #:texcache-set-watch-seen
    #:texcache-wmem-arm-range #:texcache-wmem-arm #:texcache-wmem-recheck
    #:texcache-wmem-prepare-upload #:present-wpg-guest-dirty-span
    #:texcache-pitch-find #:texcache-pitch-alloc #:texcache-pitch-drop
    #:texcache-pitch-nbands #:texcache-pitch-hash #:texcache-set-pitch-hash
    #:texcache-wrote #:texcache-mark-dirty-range #:texcache-sync-gen
    #:texcache-needs-recheck-p #:texcache-note-clean #:texcache-reset-clean
    #:texcache-signal #:texcache-look-gen #:texcache-look-epoch #:texcache-submit-epoch
    ;; generic render-target cache (rtcache.lisp)
    #:+rtcache-entries+ #:*rtcache* #:rtcache #:rtc-address #:rtc-width #:rtc-height #:rtc-host-fmt
    #:rtc-guest-fmt #:rtc-image #:rtc-layout #:rtc-pitch #:rtc-tile-mode #:rtc-span-bytes
    #:rtc-depth-p #:rtc-dirty #:rtc-write-gen #:rtc-next
    #:rtc-use #:rtc-use-stamp #:rtc-evicted #:rtc-evicted-dirty
    #:rtcache-clear-slot #:rtcache-reset #:rtcache-slot-of #:rtcache-at #:rtcache-dims
    #:rtcache-host-fmt #:rtcache-write-gen #:rtcache-epoch #:rtcache-dirty-p #:rtcache-dirty-set-gen #:rtcache-occupied-p #:rtcache-mark-dirty
    #:rtcache-touch-slot #:rtcache-touch #:rtcache-oldest-of
    #:rtcache-active-clear #:rtcache-active-set #:rtcache-active-p
    #:rtcache-finish-writeback #:rtcache-overlaps-p #:rtcache-find-match #:rtcache-pick-slot
    #:rtcache-record #:rtcache-attached-p #:do-rtcache-overlapping #:rtcache-find-for-cpu
    #:rtcache-full-color-clear-p #:rtcache-full-depth-clear-p #:rtcache-evict-covered
    #:*rtcache-evict-slots* #:*rtcache-evict-imgs* #:*rtcache-evict-addrs*
    #:with-rtcache-slot
    #:present-video-mode #:present-fit-rect #:pr-aspect-w #:pr-aspect-h
    ;; the texture-environment stages as shaders (envshade.lisp) and coverage resolve shaders (covshade.lisp)
    #:present-env-key #:present-env-module #:present-gx-key #:present-gx-module #:present-gx-copy-key
    #:present-gx-copy-module #:present-texture-shader-module
    #:present-vk-module #:present-vk-storage-format #:present-vk-compute-writes
    #:present-tex-swizzle #:present-shader-module
    #:present-cov-open #:present-cov-close #:present-cov-sampler #:present-cov-bit-fs #:present-cov-resolve-fs
    #:present-cov-set-sample-pos #:present-cov-set-mod-coeff #:present-cov-clear-ms-depth #:present-cov-draw
    #:present-spv-rebind-table #:present-spv-adapt-interface
    ;; generic Vulkan view/sampler/crop, constant-bank & texture-unit continuation caches (vkcache.lisp)
    #:*present-vkcache* #:vkc-views #:vkc-samplers #:vkc-layouts
    #:present-tex-views-drop #:present-tex-view
    #:present-tex-sampler-find #:present-tex-sampler-make
    #:present-tex-format #:present-target-surface-format #:present-format-float-p #:present-format-d24s8-p
    #:present-format-d32fs8-p #:present-tex-host-bytes #:present-tex-host-transform #:present-readback-get
    #:present-unpack-color #:present-gpu-wait #:present-wait-gen #:present-query-count #:present-query-clear #:present-query-room
    #:+pconc-wait-site-generic+ #:+pconc-wait-site-rt-read+ #:+pconc-wait-site-rt-batch+
    #:+pconc-wait-site-teardown+ #:+pconc-wait-site-raster+ #:+pconc-wait-site-comp-wb+
    #:+pconc-wait-site-comp-wb-sel+
    #:present-query-mark #:present-query-mark-read #:present-query-marks-reset
    #:present-query-eval-pred #:present-query-eval-cmp #:present-query-pred-open #:present-query-pred-close
    #:*present-query-pred-buf* #:*present-query-pred-off*
    #:present-format-numeric-kind #:present-format-srgb-p #:present-format-is-srgb-p
    #:present-blit-needs-srgb-preserve-p #:present-format-compare-p #:present-vertex-format #:present-surface-format
    #:present-tex-image-bytes #:present-tex-image-transform #:present-tex-decode-format #:present-tex-decode-bytes
    #:present-vk-astc-bc7-p #:present-tex-dec-slice-bytes
    #:present-tex-set-unit #:present-draw-unit-quad #:present-vkcache-sampler-store
    #:present-vk-null-unit #:present-vk-null-reset #:*vkcache-null-bind-fallbacks*
    #:present-target-crop #:present-vkcache-invalidate-rt #:present-vkcache-set-unit
    #:present-vkcache-stage-alive-p #:present-vkcache-pin-stage #:present-vkcache-bind #:present-vkcache-invalidate-binds #:present-tex-caches-close
    #:present-vkcache-crop-invalidate #:present-vkcache-crop-pins-reset #:present-vkcache-uav-srv-resolve
    #:present-cb-table-bytes #:present-gcn-data-bytes #:present-gcn-data-bytes-for
    #:present-stage-cbufs #:present-win-reset #:present-win-add #:present-reset-caches #:present-close-progs
    #:*present-input-hits* #:*present-bufcache* #:pbc-active #:pbc-hits #:pbc-misses #:pbc-invalidated #:pbc-evicts
    #:*present-ro-ssbo* #:pros-active #:pros-hits #:pros-misses #:pros-invalidated
    #:present-ro-ssbo-reset #:present-ro-ssbo-lookup #:present-ro-ssbo-store
    #:present-stage-invalidate #:present-stage-invalidate-range #:present-stage-signal
    #:present-wpg-tracked-p #:present-wpg-set-tracked #:present-wpg-set-hw #:present-wpg-reset #:present-wpg-now
    #:present-wpg-arm-and-now #:present-wpg-arm-or-intrajob #:present-wpg-mark-all #:present-wpg-mark-range #:present-wpg-written-since-p
    #:present-flat-watch-open #:present-flat-watch-close
    #:present-kept-wanted #:present-kept-kib #:present-kept-drains
    #:present-kept-find #:present-kept-indices #:present-kept-note #:present-kept-set-note
    #:present-pbufcache-invalidate-range #:present-pbufcache-open #:present-pbufcache-reset
    #:*present-pbufcache* #:pbc1-active #:pbc1-hits #:pbc1-ring-survivals #:pbc1-patches
    #:pbc1-patch-bytes #:pbc1-saved-bytes #:pbc1-promotes #:pbc1-evicts #:pbc1-invalidated
    #:present-vrepack-lookup #:present-vrepack-store
    #:present-tmemo-invalidate #:present-tmemo-lookup #:present-tmemo-store
    #:present-tmemo-bloom-mark #:present-tmemo-img-aliased-p #:present-tmemo-invalidate-if-aliased
    #:present-rt-tmemo-invalidate #:present-rt-tmemo-lookup #:present-rt-tmemo-store
    #:present-tkind-lookup #:present-tkind-store
    #:*present-cbufcache* #:pcb-valid #:pcb-hits #:pcb-misses #:pcb-dedups #:pcb-invalidated
    #:pcb-tcb-active #:pcb-tcb-used #:pcb-tcb-hits #:pcb-tcb-misses #:pcb-tcb-invalidated
    #:present-cbuf-invalidate #:present-cbuf-invalidate-range #:present-cbuf-signal #:present-patch-cb-from-indirect
    #:present-paged-put #:present-paged-put-wmem #:present-paged-get #:present-paged-get-wmem #:present-texpart-resolve #:present-wb-to-wmem #:host-vkp-wb-to-wmem
    #:*present-texpart* #:ptp-stage-entry #:ptp-stage-key #:ptp-stage-mask
    #:present-texpart-invalidate #:present-texpart-env-ok-p #:present-texpart-miss-why #:present-texpart-commit
    ;; generic Vulkan texture upload, RT alias/crop lookup & cache sync (texup.lisp)
    #:present-vk-convert-le #:present-vk-convert-be #:present-vk-texture-shape-key #:present-vk-depth-swizzle #:pair-upload-blocks-le
    #:present-tex-view-type #:present-tex-aspect #:present-vk-tex-ds-stencil-p
    #:present-resolve-tex-format #:present-corner-put
    #:present-vk-tex-reserve #:present-vk-tex-pitch-stage #:present-vk-tex-decode-slices
    #:present-vk-tex-commit #:present-vk-color-compat-class #:present-vk-rt-fmt-alias-p #:present-vk-tex-cwb-copy #:present-tex-rt-lookup #:present-tex-rt-overlay #:present-tex-rt-3d-comp-overlay #:present-vk-tex-find #:present-vk-tex-finish
    #:present-upload-region-body #:present-tex-cache-sync
    ;; program cache (progs.lisp)
    #:+progs-entries+ #:+progs-units+ #:*progs* #:*progs-evicted* #:*progs-verbose*
    #:progs-count #:progs-live #:progs-cap #:progs-budget #:progs-set-budget #:progs-entry-bytes
    #:progs-address #:progs-prefix #:progs-key #:progs-hash #:progs-serial #:progs-set-mask #:progs-entry-gen #:progs-last-frame
    #:progs-reset #:progs-invalidate-code #:progs-fast-hit-p #:progs-find #:progs-check #:progs-store
    #:progs-find-by-hash #:progs-prestore #:progs-adopt-hash #:progs-handle-first-p #:pgc-hash-hits #:pgc-prestored
    #:progs-gen #:progs-handle #:progs-mask
    #:progs-extra #:progs-corner #:progs-set-corner #:progs-in-mask #:progs-set-in-mask #:progs-iface-attr-mask #:progs-prune-attrs #:progs-start #:progs-bytes #:progs-unit #:progs-unit-mask #:progs-set-unit
    #:progs-unit-bindless #:progs-set-unit-bindless #:progs-note-refusal #:progs-say #:progs-say-prof
    #:progs-note-create-ns #:progs-create-ns #:progs-frame-create-ns #:progs-last-create-ns #:progs-frame-roll
    #:+progs-win-cb-cap+ #:progs-win-cb-count #:progs-win-cb-dynamic #:progs-win-cb-slot
    #:progs-set-win-cb #:progs-set-win-cb-slot
    #:pgc-total-hits #:pgc-total-misses #:pgc-total-created #:pgc-total-evicted
    #:pgc-frame-hits #:pgc-frame-misses #:pgc-frame-created #:pgc-frame-evicted
    #:pgc-last-hits #:pgc-last-misses #:pgc-last-created #:pgc-last-evicted
    #:pgc-why-counts
    #:+progs-disk-cap+ #:+progs-disk-payload-cap+ #:+progs-disk-hdr-bytes+ #:+progs-disk-hdr-version+
    #:*progs-disk-buf* #:*progs-disk-payload* #:*progs-disk-meta*
    #:progs-disk-meta #:make-progs-disk-meta
    #:pdk-mask #:pdk-extra #:pdk-corner #:pdk-nunits #:pdk-blob-len
    #:pdk-units #:pdk-unit-bindless #:pdk-cbfold-n #:pdk-cbfold-bank #:pdk-cbfold-word
    #:pdk-hits #:pdk-misses #:pdk-saves
    #:host-blobcache-kit-get #:host-blobcache-kit-put
    #:progs-disk-reset #:progs-disk-key-lo #:progs-disk-key-hi
    #:progs-disk-pack #:progs-disk-unpack #:progs-disk-load #:progs-disk-save
    #:progs-disk-apply-meta #:progs-disk-save-entry
    #:+progs-async-cap+ #:+progs-async-mask+
    #:+progs-async-state-idle+ #:+progs-async-state-queued+ #:+progs-async-state-compiling+
    #:+progs-async-state-ready+ #:+progs-async-state-failed+
    #:*progs-async* #:*progs-async-enabled*
    #:progs-async #:make-progs-async
    #:paq-enqueued #:paq-dedup-hits #:paq-completed #:paq-failed
    #:paq-evicted #:paq-full #:paq-sync-bypasses
    #:progs-async-reset #:progs-async-find #:progs-async-enqueue #:progs-async-poll
    #:progs-async-state #:progs-async-handle #:progs-async-error
    #:progs-async-take-next #:progs-async-complete #:progs-async-fail
    #:progs-async-pending-count #:progs-async-stats
    #:progs-submit-gen #:progs-advance-submit
    ;; runtime constant-bank word folding manager (core/gfx/progscbfold.lisp)
    #:+progs-cbfold-progs+ #:+progs-cbfold-max-vars+ #:+progs-cbfold-words+
    #:+progs-cbfold-act-base+ #:+progs-cbfold-act-hit+ #:+progs-cbfold-act-compile+
    #:progs-cbfold #:make-progs-cbfold #:*progs-cbfold* #:*progs-cbfold-enabled* #:*progs-cbfold-cost*
    #:pcf-tracked #:pcf-variants-made #:pcf-variant-hits #:pcf-base-fallbacks
    #:pcf-gpu-owned-skips #:pcf-refused #:pcf-compile-fails #:pcf-last-decision
    #:progs-cbfold-reset #:progs-cbfold-find #:progs-cbfold-record-loads
    #:progs-cbfold-record-baseline #:progs-cbfold-record-from-disk #:progs-cbfold-export-disk-meta
    #:progs-cbfold-select #:progs-cbfold-selected-entry #:progs-cbfold-selected-slot
    #:progs-cbfold-selected-key #:progs-cbfold-begin-compile #:progs-cbfold-end-compile
    #:progs-cbfold-commit-variant #:progs-cbfold-fail-compile
    #:progs-cbfold-stats #:progs-cbfold-summary
    ;; a pair's caches (core/gfx/pairtab.lisp, paircache.lisp)
    #:pair-textures #:pair-textures-stale #:pair-cache #:make-pair-cache #:pair-cache-open #:pair-cache-close #:pair-module-find #:pair-module-store
    #:pair-module-at #:define-pair-module #:pair-sampler #:pair-sampler-key #:pair-cs-pipeline
    #:pair-view #:pair-view-of #:pair-forget-views #:pair-dummy #:pair-dummy-kind
    #:pair-gfx-attaches-addr-p #:pair-target-snapshot #:pair-rtt-view-format #:pair-texture-find
    #:pair-texture-check #:pair-texture-new #:pair-texture-ensure #:pair-ready-mask #:pair-bind-textures
    #:pair-prepare-sampled-unit #:pair-prepare-storage-images #:pair-run-compute-dispatch
    #:pair-vertex-binding-set #:pair-bind-upload-vbs #:pair-upload-vertex-stream
    #:pair-dispatch-compute #:pair-stage-compute-data #:pair-stage-draw-data #:pair-storage-image-view
    #:pc-mod-count #:pc-tex-count #:pc-tex-hash #:pc-tex-image
    #:pc-tex-uploads #:pc-tex-hits #:pc-tex-rtt #:pc-tex-full #:pc-tex-failed
    #:pc-sto-image #:pc-sto-target #:pc-sto-view #:pc-cs-buf-off
    #:pc-vb-offsets #:pc-vb-count
    #:stage-cache #:make-stage-cache #:sc-handle #:sc-inputs #:sc-samplers #:sc-aux
    #:stage-cache-reset #:stage-cache-find #:stage-cache-store
    #:pc-tex-address #:pc-tex-key #:pc-tex-format #:pc-tex-checked #:pc-views #:pc-samplers #:pc-layouts #:present-target
    #:pair-texture-recheck #:pair-depth-texel #:pair-depth-to-bits #:pair-depth-from-bits
    #:pair-put-depth-texel #:pair-get-depth-texel
    #:pr-open #:pr-quit #:pr-device #:pr-layout #:pr-cb #:pr-upload #:pr-upload-buffer #:pr-upload-size
    #:present-input-buffer-of #:present-input-local
    #:present-upload-buffer-of #:present-upload-local #:present-upload-room
    #:pr-pass-color #:pr-pass-read #:pr-want-read #:pr-pass-depth #:pr-pass-width #:pr-pass-height #:pr-pipeline #:pr-sampled
    #:pr-target-address #:pr-target-count #:pr-target-next #:pr-target-format #:pr-target-width #:pr-target-height
    #:pr-target-pitch #:pr-target-new #:pr-target-offset #:pr-target-lost #:pr-target-lost-reads #:pr-target-made #:pr-target-evicted
    #:present-target-drawn #:present-target-drop #:present-target-oldest #:present-target-lose #:present-target-find
    #:pr-target-image #:pr-target-use #:pr-target-stamp #:pr-frames #:pr-uploads #:pr-draws #:pr-clears #:pr-skipped #:pr-skip-why
    #:pr-pipe-hits #:pr-pipe-misses #:pr-pipe-created #:pr-pipe-evicted #:pr-pipe-create-ns
    #:pr-pipe-frame-hits #:pr-pipe-frame-misses #:pr-pipe-frame-created #:pr-pipe-frame-evicted #:pr-pipe-frame-create-ns
    #:pr-pipe-last-hits #:pr-pipe-last-misses #:pr-pipe-last-created #:pr-pipe-last-evicted #:pr-pipe-last-create-ns
    #:present-pipe-note-hit #:present-pipe-note-miss #:present-pipe-note-created #:present-pipe-note-evicted
    #:present-pipe-frame-roll #:present-pipe-say
    #:present-pipe-cap #:present-pipe-live #:present-pipe-budget #:present-pipe-set-budget #:present-pipe-entry-bytes
    #:present-pipe-key-at #:present-pipe-handle-at #:present-pipe-alive-p #:present-pipe-last-frame-at
    #:pr-pipe-kept-slot #:present-pipe-kept-record #:present-pipe-kept-touch
    #:present-pipe-retired-at #:present-pipe-retired-prev-at #:present-pipe-retired-2-at
    #:present-mod-retired-at #:present-mod-retired-prev-at
    #:present-pipe-retire-push #:present-mod-retire-push
    #:+gfxc-none+ #:host-ram-bytes
    #:present-prog-note-create-ns #:present-prog-create-ns-roll #:present-prog-create-ns-reset
    #:pr-pass-serial #:pr-pass-hits #:pr-kept-valid #:pr-kept-key #:pr-kept-pipeline
    #:pr-cont-taken #:pr-cont-why #:pr-ib-binds #:pr-ib-kept #:pr-ib-why #:pr-zpass-count
    #:pr-pp-clears-folded #:pr-pp-clears-dead #:pr-pp-barriers-surgical #:pr-pp-barriers-elided
    ;; pictures a machine makes itself (picture.lisp)
    #:present-surface-depth-p
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    #:present-show-image
    #:present-shot
    ;; a rasterizer's primitives drawn exactly by compute shaders (raster.lisp, sx.lisp)
    #:present-flush #:present-flush-drain #:present-raster-open #:present-raster-draw #:present-raster-upload-begin
    #:present-raster-upload #:present-raster-show #:present-raster-read #:*raster* #:rs-open
    #:present-raster-put16 #:present-raster-put32 #:present-raster-put64 #:present-raster-put-wmem #:present-raster-up-get64
    #:present-raster-put-words
    #:present-raster-put-span #:present-raster-put-pages #:present-raster-put-span64 #:present-raster-get #:present-raster-get-span
    #:present-raster-read-older-pages
    #:present-raster-xfer-in-place-p #:present-raster-recs-in-place-p #:present-raster-tail-shadow-p
    #:present-raster-up-alloc #:present-raster-up-grow #:present-raster-up-shrink
    #:present-raster-up-word #:present-raster-up-same-chunk-p #:present-raster-xfer-slice-cap
    #:present-raster-recs-begin #:present-raster-recs-room-p #:present-raster-recs-flush
    #:present-raster-recs-alloc #:present-raster-recs-alloc-state
    #:present-raster-recs-put32 #:present-raster-recs-put-span #:present-raster-recs-word #:present-raster-dispatch-recs
    #:present-raster-want-x #:present-raster-want-y
    #:present-raster-want-w #:present-raster-want-h
    #:rs-dispatches
    #:present-raster-int64-p #:present-raster-memory #:present-raster-module-pipeline
    #:present-raster-module-failed #:present-raster-block #:present-raster-block-data #:present-raster-block-room
    #:present-raster-data-word #:present-raster-dispatch #:rs-bits #:present-raster-output
    #:present-raster-hash-rgb #:present-raster-hash-later #:present-raster-hashes
    #:present-raster-hash-take #:present-raster-hashes-settle
    ;; integer shader expressions (sx.lisp), for a GPU's pair that writes its own shaders
    #:sx #:define-sx #:define-sx-params #:sx-param-index #:param #:up #:i64 #:i32 #:shl #:shr #:lsr #:clamp
    #:bits-f32 #:f+ #:f- #:f* #:f/ #:f< #:f<= #:f> #:f>= #:f= #:fmax #:fabs #:ffloor #:floor-i32
    #:floor-i64
    #:sx-begin #:sx-end #:sx-gid #:sx-const #:sx-param #:sx-mem-write #:sx-mem-and #:sx-mem-or #:sx-out-write
    #:sx-when-begin #:sx-when-end #:sx-private #:sx-load #:sx-store #:sx-ctl-if
    #:sx-ctl-else #:sx-ctl-end #:sx-loop-enter #:sx-loop-cond #:sx-loop-cont #:sx-loop-exit
    ;; the device layer (hosts.lisp), declared once for every machine
    #:host-vkp-title #:host-vkp-title-fact #:*ref-title* #:host-vkp-video-mode #:host-vkp-surface-size
    #:*ref-surface-size* #:host-vkp-show-rect #:host-vkp-set-flip-v #:host-vkp-open #:host-vkp-close #:host-vkp-device #:host-vkp-pipeline-layout #:host-vkp-format-features #:host-vkp-key-off #:host-vkp-key-preferred #:host-vkp-say #:*ref-missing-formats* #:host-vkp-say-depth-formats #:host-vkp-texture-pool #:host-vkp-texture-set-layout #:host-vkp-frag-sto-bindings #:host-vkp-frag-sto-pool #:host-vkp-frag-sto-set-layout #:*present-frag-sto-mask* #:*present-frag-sto-views* #:host-vkp-poll
    #:host-vkp-image #:host-vkp-image-layers #:host-vkp-image-view #:host-vkp-image-layer-view #:host-vkp-upload-buffer #:host-vkp-upload-size #:host-vkp-upload-chunk #:host-vkp-upload-cached
    #:host-vkp-vram-visible #:host-vkp-present-direct #:host-vkp-set-present-direct #:host-vkp-frame-dump #:host-vkp-set-frame-dump #:host-vkp-sync-writeback #:host-vkp-now-ns
    #:host-vkp-host-mem-import-align #:host-vkp-import-host-buffer #:host-vkp-free-imported-buffer
    #:present-host-mem-import-align #:present-cap-host-mem-import
    #:host-vkp-in-flight
    #:host-vkp-read-barrier
    #:host-vkp-put8 #:host-vkp-put16 #:host-vkp-put32 #:host-vkp-put32x2 #:host-vkp-put64 #:host-vkp-up-get64 #:host-vkp-put-words #:host-vkp-put-span #:+put-span-words+ #:host-vkp-put-pages #:host-vkp-put-span64 #:+put-span64-words+ #:host-vkp-frame-begin #:host-vkp-pass-barrier #:host-vkp-pass-barrier-domains
    #:host-vkp-frame-end #:host-vkp-pixel #:host-vkp-dump #:host-vkp-texture #:host-vkp-image-free
    #:host-vkp-image-handle #:host-vkp-image-format #:host-vkp-image-mutable #:host-vkp-image-gen #:host-vkp-image-use #:host-vkp-texture-copy #:host-vkp-texture-copy-aspect
    #:host-vkp-texture-copy-box #:host-vkp-tex-cpu-begin #:host-vkp-tex-cpu-end
    #:host-vkp-put-guest #:host-vkp-put-wmem #:host-vkp-zero #:host-vkp-put-guest-strided #:host-vkp-put-constants #:host-vkp-put-indices #:host-vkp-put-quad-indices
    #:host-vkp-read-image #:host-vkp-read-image-aspect #:host-vkp-read-image-rect #:host-vkp-wait #:host-vkp-wait-last #:host-vkp-get-guest
    #:host-vkp-get-guest-units #:host-vkp-get-guest-rect #:host-vkp-defer-writeback #:host-vkp-get #:host-vkp-get-span #:host-vkp-hash-rgb
    #:host-vkp-hash-later #:host-vkp-hashes #:host-vkp-hash-take #:host-vkp-bind-programs #:host-vkp-bind-gcn
    #:host-vkp-shade-debug #:host-vkp-flush #:host-vkp-bind-vertex-buffer
    #:host-vkp-query-begin #:host-vkp-query-end #:host-vkp-query-room #:host-vkp-query-clear #:host-vkp-query-read
    #:host-vkp-query-mark #:host-vkp-query-mark-read #:host-vkp-query-marks-reset #:host-vkp-query-copy-mark
    #:host-vkp-has-cond-render #:host-vkp-has-sto-fmtless #:present-storage-fmtless-ok #:host-vkp-cond-begin #:host-vkp-cond-end
    #:host-vkp-so-buf-make #:host-vkp-so-buf-free #:host-vkp-so-bind #:host-vkp-so-barrier #:host-vkp-so-copy-to-upload
    #:*present-so-active* #:*present-so-param-off* #:*present-so-buf*
    #:host-vkp-raster-open #:host-vkp-recs-open #:host-vkp-recs-put32 #:host-vkp-recs-put-span #:host-vkp-raster-pipeline
    #:host-vkp-raster-barrier #:host-vkp-raster-dispatch #:host-vkp-raster-dispatch-recs #:host-vkp-raster-upload #:host-vkp-raster-read #:host-vkp-raster-read-runs #:host-vkp-raster-output
    #:host-vkp-shader-int64 #:host-vkp-shader-float64 #:host-vkp-image-cube-array #:host-vkp-tess-ok #:host-vkp-geom-ok #:host-vkp-raster-data-range
    #:host-vkp-compute-pipeline #:host-vkp-compute-dispatch #:host-vkp-compute-dispatch-indirect
    #:host-vkp-has-draw-indirect-count #:host-vkp-has-draw-indirect-first-instance #:host-vkp-has-multi-draw-indirect
    #:host-vkp-max-vertex-attrib-divisor #:host-vkp-has-vertex-attrib-zero-divisor #:present-vk-divisor-hw-p
    #:host-vkp-write-gpu-sem
    #:host-vk-cmd-draw-indirect #:host-vk-cmd-draw-indexed-indirect
    #:host-vk-cmd-draw-indirect-count #:host-vk-cmd-draw-indexed-indirect-count
    #:host-vkp-upload-to-guest
    #:host-vkp-read-upload #:host-vkp-read-upload-at #:host-vkp-copy-ssbo #:host-vkp-copy-ssbo-to-tex
    #:host-vkp-copy-up-to-ssbo #:host-vkp-ssbo-size
    #:present-vk-input-stamp #:present-vk-persist-win-wb #:present-vk-compact-ssbo #:present-vk-ssbo-reset-if-empty
    #:present-vk-dma-copy-to-cwb #:present-vk-dma-copy-to-new-cwb #:present-vk-dma-upload-to-cwb
    #:*present-vk-ssbo-size* #:*present-vk-ssbo-ptr*
    ;; block-compressed texture decode compute shaders (texdec.lisp)
    #:+texdec-bc1+ #:+texdec-bc2+ #:+texdec-bc3+ #:+texdec-bc4-unorm+ #:+texdec-bc4-snorm+
    #:+texdec-bc5-unorm+ #:+texdec-bc5-snorm+ #:+texdec-bc6h-uf16+ #:+texdec-bc6h-sf16+
    #:+texdec-bc7+ #:+texdec-e5b9g9r9+ #:+texdec-astc+
    #:+texdec-etc2-rgb+ #:+texdec-etc2-rgb-a1+ #:+texdec-etc2-rgba+
    #:+texdec-eac-unorm+ #:+texdec-eac-snorm+ #:+texdec-eacx2-unorm+ #:+texdec-eacx2-snorm+
    #:texdec-kind-of-codec #:texdec-format-kind #:texdec-format-block-w #:texdec-format-block-h
    #:+texdec-flag-bl+ #:+texdec-flag-bl-swap+ #:+texdec-flag-bl-bh-shift+ #:+texdec-flag-levels-shift+ #:texdec-bl-flags
    #:+texdec-multimip-min+ #:+texdec-multimip-max+ #:+texdec-mip-desc-words+
    #:+texdec-max-dispatch-x+ #:+texdec-max-dispatch-y+
    #:*present-astc-bc7* #:present-set-astc-bc7 #:present-astc-bc7-enabled-p
    #:texdec-build-module #:texdec-dispatch #:texdec-dispatch-block #:texdec-dispatch-mips #:texdec-close
    #:detile-begin #:detile-div #:detile-rem #:detile-store #:detile-pipeline-of #:detile-run #:detile-dispatch-to-image
    #:detile-block-room-p #:detile-place #:detile-reserve #:*detile-out* #:*detile-dst*
    ;; shared core:grv depth/stencil readback pack shader (depthpack.lisp)
    #:+depthpack-z32f-s8+ #:+depthpack-s8-z24+ #:+depthpack-z24-s8+ #:+depthpack-z24-x8+
    #:depthpack-mode-of-zcode #:depthpack-bpp #:depthpack-body #:depthpack-ref-pack
    ;; host-neutral grv compute index/stride repack (idxrepackbody.lisp, detile.lisp, common.lisp)
    #:+idxrepack-widen8+ #:+idxrepack-restart16+ #:+idxrepack-restart32+ #:+idxrepack-quads+ #:+idxrepack-restride+ #:+idxrepack-fan+ #:+idxrepack-vrepack+
    #:idxrepack-body #:idxrepack-fan-body #:idxrepack-close #:idxrepack-reset #:present-gpu-idxrepack
    #:present-idxrepack-cache-key #:*present-idxrepack-gpu-dispatches* #:*present-idxrepack-gpu-bytes*
    #:*vk-idxrepack-gpu-threshold*
    ;; shared core:grv VIC YUV->RGBA/YUV multi-slot compute shader (vicgrv.lisp, detile.lisp)
    #:vicgrv-body #:vicgrv-multi-body #:vicgrv-yuv-body #:vicgrv-close #:vicgrv-reset
    #:present-vic-multi-reset #:present-vic-multi-add-slot #:present-vic-multi-has-bl-src-p
    #:present-gpu-vic #:present-gpu-vic-multi #:*present-vic-gpu-dispatches*
    #:*present-vic-zerocopy-hits* #:present-nvdec-publish
    #:present-nvdec-invalidate-va #:present-nvdec-invalidate-ch
    ;; shared core:grv RT writeback retile+pack compute shader (rtwbgrv.lisp, detile.lisp)
    #:+rtwb-copy+ #:+rtwb-bswap32+ #:+rtwb-bswap16+
    #:+rtwb-z32f-s8+ #:+rtwb-s8-z24+ #:+rtwb-z24-s8+ #:+rtwb-z24-x8+
    #:rtwbgrv-mode-of-zcode #:rtwbgrv-mode-of-xfm #:rtwbgrv-body
    #:rtwbgrv-close #:rtwbgrv-reset #:present-gpu-rtwb #:present-gpu-rtwb-at #:*present-rtwb-gpu-dispatches*
    ;; shared core:grv texture format repack & stencil extraction compute shader (texrepackgrv.lisp, detile.lisp)
    #:+texrepack-stencil4+ #:+texrepack-stencil8+
    #:+texrepack-ds-s8z24+ #:+texrepack-ds-z24+
    #:+texrepack-bswap32+ #:+texrepack-bswap16+
    #:+texrepack-rgb8-rgba8+ #:+texrepack-rgba-bgra+ #:+texrepack-hswap32+
    #:texrepackgrv-ds-mode-of-comps #:texrepackgrv-body
    #:texrepackgrv-close #:texrepackgrv-reset #:texrepackgrv-pipeline-of
    #:present-gpu-texrepack #:present-gpu-texrepack-buf #:present-gpu-recast-fits-p #:present-gpu-recast-image #:*present-texrepack-gpu-dispatches*
    #:host-vkp-copy-image-to-upload #:host-vkp-copy-ssbo-to-upload
    ;; shared core:grv GPU-first DMA compute shader (dmagrv.lisp, detile.lisp)
    #:+dma-mode-pitch2d+ #:+dma-mode-bl2bl+ #:+dma-mode-fill-lin+ #:+dma-mode-fill-bl+
    #:+dma-hdr-words+ #:+dma-hdr-bytes+
    #:dmagrv-body #:dmagrv-close #:dmagrv-reset #:present-dmagrv-dispatch-ssbo #:*present-dmagrv-dispatches*
    #:pvr-hits #:pvr-misses
    ;; envshade data & vertex staging (envshade.lisp, vkgfx.lisp)
    #:present-env-stage-data #:present-env-upload-vertices #:present-env-vertex-input
    ;; guest-agnostic core:gfx + core:grv Vulkan replay layer (vkgfx.lisp)
    #:vkgfx #:make-vkgfx #:*vkgfx* #:vgx-pc #:vgx-draws #:vgx-skips #:vgx-why #:vgx-why-count
    #:vgx-made #:vgx-failed #:vgx-failed-op #:vgx-dispatches #:vgx-dispatch-skips #:vgx-dispatch-why #:vgx-dispatch-aux
    #:vgx-loads #:vgx-writebacks #:vgx-depth-loads #:vgx-depth-writebacks #:vgx-tex-decoded
    #:vgx-aux1 #:vgx-aux2 #:vgx-pending #:vgx-vs-slot #:vgx-detile-pipe #:vgx-wb-refused #:vgx-wb-said
    #:vgx-depth-form #:vgx-depth-said #:vgx-tex-dispatches #:vgx-tex-yuv
    #:vgx-dirty #:vgx-stale #:vgx-known #:vgx-fmt #:vgx-cs-img
    #:vgx-vs-cache #:vgx-fs-cache #:vgx-dummy #:vgx-refusal
    #:vgx-untranslated #:vgx-vp-up #:vgx-vp-off #:vgx-fp-up #:vgx-fp-off #:vgx-bound-up #:vgx-bound-vp #:vgx-bound-fp
    #:vgx-direct-vg #:vgx-direct-pso #:vgx-direct-vs #:vgx-direct-pass-open #:vgx-direct-img #:vgx-direct-w #:vgx-direct-h
    #:vgx-efb-dirty #:vgx-efb-cpu-newer #:vgx-efb-zdirty #:vgx-efb-zcpu-newer #:vgx-batch-count #:vgx-kept-used
    #:present-vkgfx-reset #:present-vkgfx-skip #:present-vkgfx-cs-skip #:present-vkgfx-takes #:present-vkgfx-say-cap #:present-vkgfx-refuse-say #:present-vkgfx-module #:present-vkgfx-env-module
    #:present-vkgfx-progs-module #:present-vkgfx-depth-form #:present-vkgfx-local-read-p
    #:present-vkgfx-uniform-data #:present-vkgfx-upload-vertices
    #:present-vkgfx-texture-image #:present-vkgfx-prepare-textures #:present-vkgfx-prepare-env-textures
    #:present-vkgfx-prepare-masked-textures #:present-vkgfx-decode-tex-levels #:present-vkgfx-ensure-cube-tex
    #:present-vkgfx-upload-tex-linear #:present-vkgfx-upload-tex-paletted #:present-vkgfx-upload-tex-detile
    #:present-vkgfx-pass-color-view
    #:present-vkgfx-note-target #:present-vkgfx-load-color-pixels #:present-vkgfx-load-depth-pixels
    #:present-vkgfx-writeback-color-pixels #:present-vkgfx-writeback-depth-pixels #:present-vkgfx-sync-targets
    #:present-vkgfx-transfer-surface #:present-vkgfx-color-format-ok-p
    #:present-vkgfx-stage-draw-data #:present-vkgfx-draw #:present-vkgfx-draw-vb #:present-vkgfx-dispatch
    #:present-vkgfx-compile-stage-cache
    #:present-vkgfx-disk-backend #:present-vkgfx-disk-limits #:present-vkgfx-spv-to-payload
    #:present-vkgfx-payload-to-spv #:present-vkgfx-disk-load-spv #:present-vkgfx-stage-cache-load
    #:present-vkgfx-bc-codec #:present-vkgfx-rtt-view-format #:present-vkgfx-bind-programs
    #:present-vkgfx-vk-fields #:present-vkgfx-lower-writes #:present-vkgfx-direct-open #:present-vkgfx-direct-close
    #:present-vkgfx-direct-set-target #:present-vkgfx-direct-flush #:present-vkgfx-direct-end-frame
    #:present-vkgfx-define-compute-shader #:present-vkgfx-dispatch-spv
    #:present-vkgfx-swap-rgba #:present-vkgfx-envgx-module #:present-vkgfx-envgx-copy-module
    #:present-vkgfx-vec4-vertex-input #:present-vkgfx-gcn-words #:present-vkgfx-bind-gcn
    #:present-vkgfx-upload-f32-batch #:present-vkgfx-upload-fullscreen-tri
    #:present-vkgfx-load-rgba8-array #:present-vkgfx-load-depth-array #:present-vkgfx-read-rgba8-pixel
    #:present-vkgfx-read-depth-array #:present-vkgfx-upload-rgba8-tex #:present-vkgfx-ensure-rgba8-tex
    #:present-vkgfx-prepare-rgba8-units #:present-vkgfx-draw-simple #:present-vkgfx-copy-pass
    #:present-vkgfx-forget-target-keys
    ;; backend-neutral presenter replay API (core/gfx/replay.lisp; vkgfx.lisp for the host's own part)
    #:present-replay-pc #:present-replay-stage-cache
    #:present-replay-stage-inputs #:present-replay-stage-samplers #:present-replay-stage-aux
    #:present-replay-made #:present-replay-failed #:present-replay-untranslated
    #:present-replay-no-format #:present-replay-tex-decoded #:present-replay-tex-recasts
    #:present-replay-add-untranslated #:present-replay-inc-failed
    #:present-replay-vp-up #:present-replay-vp-off #:present-replay-fp-up #:present-replay-fp-off
    #:present-replay-set-vp-cache #:present-replay-set-fp-cache
    #:present-replay-set-vb-count #:present-replay-tex-image
    #:present-replay-srgb-by-view #:present-replay-depth-target-at-p #:present-replay-shade-debug
    #:present-replay-stage-cache-load #:present-replay-compile-stage-cache
    #:present-replay-put-constants #:present-replay-put32 #:present-replay-viewport-params
    #:present-replay-bind-programs
    #:present-replay-upload-gfx-texture #:present-replay-ensure-gfx-texture #:present-replay-prepare-gfx-unit
    #:present-replay-texture-faces #:present-replay-texture-shadow-p
    #:present-replay-host-block-bytes #:present-replay-convert-be #:present-replay-upload-const4
    #:present-replay-vertex-format-ok-p #:present-replay-upload-imm4 #:present-replay-bind-vertex-attr
    #:present-replay-topology #:present-replay-upload-indices #:present-replay-commit-draw
    #:present-replay-patch-begin #:present-replay-patch-texels #:present-replay-patch-row
    #:present-replay-patch-flush #:present-replay-recast-geom #:present-replay-dirty-color-target
    #:present-replay-target-recast #:present-replay-texture-recast
    #:present-replay-target-containing #:present-replay-target-at-for
    #:present-replay-record-readback #:present-replay-mark-target
    #:present-replay-forget-mark #:present-replay-target-current-p
    #:present-replay-invalidate-rect #:present-rows-overlap #:present-targets #:present-replay-overwritten
    #:present-replay-dummy #:present-replay-sampler-normalized #:present-replay-swizzle #:present-replay-swizzle-word
    #:present-replay-tex-finish-upload #:present-replay-texture-decoded #:present-replay-texture-key
    #:present-replay-texture-no-format #:present-replay-texture-target #:present-replay-upload-gfx-level
    #:present-replay-async-enable #:present-replay-async-enqueue
    #:present-replay-async-poll #:present-replay-async-pump
    #:present-replay-async-pending #:present-replay-async-stats
    #:present-replay-async-reset
    ;; secondary Vulkan compute offload slots & multi-slot runtime driver (hosts.lisp, multislot.lisp)
    #:+vkp-slot-spv-max+ #:+vkp-slot-params-max+ #:+vkp-slot-data-max+
    #:*ref-vkp-slot-open* #:*ref-vkp-slot-wait-fail* #:*ref-vkp-slot-probe-ns* #:*ref-vkp-slot-last-ns* #:*ref-vkp-slot-hook*
    #:host-vkp-slot-open #:host-vkp-slot-device #:host-vkp-slot-dispatch
    #:host-vkp-slot-wait #:host-vkp-slot-probe-ns #:host-vkp-slot-last-ns #:host-vkp-slot-close
    #:present-multislot-reset #:present-multislot-register-pci #:present-multislot-clear-pci #:define-present-multislot-bdfs
    #:present-multislot-open
    #:present-multislot-close #:present-multislot-calibrate-gpu #:present-multislot-calibrate-cpu
    #:present-multislot-plan #:present-multislot-launch-gpu #:present-multislot-wait-gpu
    #:present-multislot-slice-off #:present-multislot-slice-count #:present-multislot-cpu-slot
    #:present-multislot-cpu-off #:present-multislot-cpu-count #:present-multislot-slot-failed-p
    #:present-multislot-stats #:with-present-multislot-dispatch
    #:*present-trace* #:*present-format-verbose*
    ;; per-presenter draw/dispatch state & descriptor memoization (core/gfx/statememo.lisp)
    #:+gsm-max-ubos+ #:+gsm-max-ssbos+ #:+gsm-max-tex+ #:+gsm-max-samplers+
    #:+gsm-bp-graphics+ #:+gsm-bp-compute+
    #:+gsm-dirty-program+ #:+gsm-dirty-ubo+ #:+gsm-dirty-ssbo+
    #:+gsm-dirty-tex+ #:+gsm-dirty-sampler+
    #:+gsm-dirty-dyn-vp+ #:+gsm-dirty-dyn-sc+ #:+gsm-dirty-dyn-depth+
    #:+gsm-dirty-dyn-raster+ #:+gsm-dirty-dyn-stencil+ #:+gsm-dirty-dyn-blend+
    #:+gsm-dirty-target+ #:+gsm-dirty-desc-all+ #:+gsm-dirty-dyn-all+ #:+gsm-dirty-all+
    #:gfx-state-memo #:make-gfx-state-memo #:pr-draw-memo #:pr-dispatch-memo #:present-gsm-reset
    #:gsm-bind-point #:gsm-valid #:gsm-cmd-id #:gsm-pass-serial #:gsm-rt-key #:gsm-dirty-flags
    #:gsm-program-valid #:gsm-pipeline #:gsm-layout
    #:gsm-vs #:gsm-fs #:gsm-gs #:gsm-tcs #:gsm-tes #:gsm-cs
    #:gsm-ubo-active-mask #:gsm-ubo-dirty-mask #:gsm-ubo-valid
    #:gsm-ubo-buf #:gsm-ubo-va #:gsm-ubo-off #:gsm-ubo-size #:gsm-ubo-gen
    #:gsm-ssbo-active-mask #:gsm-ssbo-dirty-mask #:gsm-ssbo-valid
    #:gsm-ssbo-buf #:gsm-ssbo-va #:gsm-ssbo-off #:gsm-ssbo-size #:gsm-ssbo-write #:gsm-ssbo-gen
    #:gsm-tex-active-mask #:gsm-tex-dirty-mask #:gsm-tex-valid
    #:gsm-tex-view #:gsm-tex-res #:gsm-tex-layout #:gsm-tex-gen
    #:gsm-smp-active-mask #:gsm-smp-dirty-mask #:gsm-smp-valid #:gsm-smp-key
    #:gsm-dyn-valid-mask
    #:gsm-vp-x #:gsm-vp-y #:gsm-vp-w #:gsm-vp-h #:gsm-vp-min #:gsm-vp-max
    #:gsm-sc-x #:gsm-sc-y #:gsm-sc-w #:gsm-sc-h
    #:gsm-d-test #:gsm-d-write #:gsm-d-cmp #:gsm-d-bounds-en #:gsm-d-bounds-min #:gsm-d-bounds-max
    #:gsm-d-bias-en #:gsm-d-bias-const #:gsm-d-bias-slope #:gsm-d-bias-clamp
    #:gsm-r-cull #:gsm-r-front #:gsm-r-fill #:gsm-r-depth-clip #:gsm-r-topo
    #:gsm-st-ref0 #:gsm-st-ref1 #:gsm-bc-r #:gsm-bc-g #:gsm-bc-b #:gsm-bc-a
    #:gsm-commits #:gsm-fast-hits #:gsm-dirty-commits
    #:gsm-program-hits #:gsm-program-misses #:gsm-ubo-hits #:gsm-ubo-misses
    #:gsm-ssbo-hits #:gsm-ssbo-misses #:gsm-tex-hits #:gsm-tex-misses
    #:gsm-smp-hits #:gsm-smp-misses #:gsm-dyn-hits #:gsm-dyn-misses
    #:gsm-res-invalidations #:gsm-range-invalidations #:gsm-frame-resets #:gsm-pass-resets
    #:gsm-reset #:gsm-reset-stats #:gsm-reset-pass #:gsm-begin-cmd
    #:gsm-invalidate-program #:gsm-invalidate-descriptors #:gsm-invalidate-dynamic
    #:gsm-invalidate-resource #:gsm-u64-sat-add #:gsm-ranges-overlap-p #:gsm-invalidate-range
    #:gsm-bind-program #:gsm-bind-compute-program
    #:gsm-bind-ubo #:gsm-bind-ubo-mask #:gsm-bind-ssbo #:gsm-bind-ssbo-mask
    #:gsm-bind-tex #:gsm-bind-tex-mask #:gsm-bind-sampler #:gsm-bind-sampler-mask
    #:gsm-set-viewport #:gsm-set-scissor #:gsm-set-depth
    #:gsm-set-raster #:gsm-set-stencil-ref #:gsm-set-blend-const
    #:gsm-peek-dirty #:gsm-desc-dirty-p #:gsm-commit))
