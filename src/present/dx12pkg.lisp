;;;; dx12pkg.lisp - the PRESENT package of a build whose GPU host is Direct3D 12 (XSPE_GPU=dx12).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dedicated Direct3D 12 presenter matching src/present/vdpkg.lisp
;;;; and src/present/pcpkg.lisp conventions while
;;;; routing drawing operations through src/isa/dx12 and DXIL shaders
;;;; through src/isa/dxil against tools/ctil/resolute/dx12.

(defpackage :present
  (:use :cl :core :isa.dx12 :isa.dxil)
  (:export
    ;; presenter state (dx12state.lisp / dx12frame.lisp)
    #:present #:make-present #:*present* #:*present-gfx*
    #:pr-open #:pr-frames #:pr-width #:pr-height #:pr-refusal
    #:texrefusal-count #:texrefusal-said
    #:pr-device #:pr-root-sig #:pr-bound-root-sig
    #:pr-cmd #:pr-cmd-gen #:pr-draws #:pr-skipped #:pr-skip-why #:pr-uploads #:pr-zpass-count
    #:pr-dyn-draws #:pr-dyn-emitted #:pr-dyn-skipped
    #:+present-dyn-vp+ #:+present-dyn-sc+ #:+present-dyn-depth+ #:+present-dyn-raster+
    #:+present-dyn-stencil+ #:+present-dyn-blend+ #:+present-dyn-all+
    #:present-dyn-hint-set #:present-dyn-hint-reset #:present-dyn-hint-get
    #:present-pso-dirty-hint-set #:present-pso-dirty-hint-reset #:present-pso-dirty-hint-get
    #:present-dx12-units-gen #:present-dx12-cbuf-bound-gen
    #:pr-kept-valid #:pr-kept-hits #:pr-kept-pso
    #:*present-input-hits* #:*present-bufcache* #:pbc-active #:pbc-hits #:pbc-misses #:pbc-invalidated #:pbc-evicts
    #:*present-ro-ssbo* #:pros-active #:pros-hits #:pros-misses #:pros-invalidated
    #:present-ro-ssbo-reset #:present-ro-ssbo-lookup #:present-ro-ssbo-store
    #:present-stage-invalidate #:present-stage-invalidate-range #:present-stage-signal
    #:present-wpg-tracked-p #:present-wpg-set-tracked #:present-wpg-set-hw #:present-wpg-reset #:present-wpg-now
    #:present-wpg-arm-and-now #:present-wpg-arm-or-intrajob #:present-wpg-mark-all #:present-wpg-mark-range #:present-wpg-written-since-p
    #:present-flat-watch-open #:present-flat-watch-close
    #:present-kept-wanted #:present-kept-kib #:present-kept-drains
    #:present-pbufcache-invalidate-range #:present-pbufcache-open #:present-pbufcache-reset
    #:*present-pbufcache* #:pbc1-active #:pbc1-hits #:pbc1-ring-survivals #:pbc1-patches
    #:pbc1-patch-bytes #:pbc1-saved-bytes #:pbc1-promotes #:pbc1-evicts #:pbc1-invalidated
    #:present-vrepack-lookup #:present-vrepack-store
    #:present-tmemo-invalidate #:present-tmemo-lookup #:present-tmemo-store
    #:present-tmemo-bloom-mark #:present-tmemo-img-aliased-p #:present-tmemo-invalidate-if-aliased
    #:*dx12-vfmt-stamp-hits* #:*dx12-vfmt-stamp-misses*
    #:present-rt-tmemo-invalidate #:present-rt-tmemo-lookup #:present-rt-tmemo-store
    #:present-tkind-lookup #:present-tkind-store #:present-pass-targets-invalidate
    #:*present-cbufcache* #:pcb-active #:pcb-hits #:pcb-misses #:pcb-dedups #:pcb-bind-skipped #:pcb-invalidated
    #:present-cbuf-invalidate #:present-cbuf-invalidate-range #:present-cbuf-signal #:present-patch-cb-from-indirect
    #:present-emit-dynamic-state #:present-invalidate-dyn-state #:dx12-pipeline-key
    #:present-cap-dynamic-depth-bias #:present-cap-depth-bounds-test
    #:present-cap-independent-stencil-ref #:present-cap-dynamic-strip-cut
    #:present-cap-wave-size-32 #:present-cap-dynamic-resources
    #:present-cap-vp-rt-array-index-no-gs #:present-cap-set-predication
    #:present-cap-render-passes
    #:pr-arena #:pr-shader-arena #:pr-vs-ptr #:pr-vs-len #:pr-ps-ptr #:pr-ps-len
    #:pr-clear-vs-ptr #:pr-clear-ps-u-ptr #:pr-clear-ps-i-ptr #:pr-clear-ps-f-ptr #:pr-tex-vs-ptr
    #:pr-pipeline #:pr-upload #:pr-upload-size #:pr-slot #:pr-pic-image #:pr-pic-width #:pr-pic-height
    #:pr-target-count #:pr-target-next #:dgx-sync-gen
    ;; presenter lifecycle & run-layer interface
    #:present-open #:present-close #:present-poll #:present-video-mode #:present-fit-rect #:present-shot
    #:present-gpu-open #:present-gpu-close #:present-pair-reset
    #:present-gpu-wait #:present-wait-gen #:present-query-count #:present-query-clear #:present-query-room
    #:+pconc-wait-site-generic+ #:+pconc-wait-site-rt-read+ #:+pconc-wait-site-rt-batch+
    #:+pconc-wait-site-teardown+ #:+pconc-wait-site-raster+ #:+pconc-wait-site-comp-wb+
    #:+pconc-wait-site-comp-wb-sel+
    #:present-query-mark #:present-query-mark-read #:present-query-marks-reset #:present-storage-fmtless-ok
    #:present-dx12-query-eval-pred #:present-dx12-query-eval-cmp
    #:*present-query-pred-buf* #:*present-query-pred-off*
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    ;; frame, target, state & drawing API (for Direct3D 12 & dx12gfx)
    #:dx12gfx #:make-dx12gfx #:*dx12gfx* #:dgx-gfx #:dgx-color-img #:dgx-depth-img
    #:dgx-root-sig #:dgx-saved-root-sig #:dgx-last-image
    #:dgx-refusal #:dgx-tex-decoded
    #:present-dx12gfx-texture-no-format #:present-dx12gfx-texture-decoded
    #:present-dx12gfx-plan-fields #:present-dx12gfx-reset #:present-dx12gfx-set-targets
    #:present-dx12gfx-open-root-sig #:present-dx12gfx-close-root-sig #:present-dx12gfx-bump-sync
    #:present-dx12gfx-make-shader #:present-dx12gfx-store-prog
    #:present-dx12gfx-disk-backend #:present-dx12gfx-disk-limits
    #:present-dx12gfx-dxil-to-payload #:present-dx12gfx-payload-to-dxil
    #:present-dx12gfx-disk-load-dxil #:present-dx12gfx-disk-save-prog
    #:present-dx12gfx-disk-load-prog #:present-dx12gfx-progs-module
    #:present-dx12gfx-color-bytes #:present-dx12gfx-tex-bytes
    #:present-dx12gfx-color-xfm #:present-dx12gfx-tex-xfm
    #:present-dx12gfx-tex-decode-kind #:present-dx12gfx-tex-decode-bytes
    #:present-dx12gfx-tex-block-w #:present-dx12gfx-tex-block-h #:present-dx12gfx-tex-block-bytes
    #:present-dx12gfx-decode-begin #:present-dx12gfx-decode-texel #:present-dx12gfx-transcode-astc-bc7-block
    #:*present-astc-bc7* #:present-set-astc-bc7 #:present-astc-bc7-enabled-p #:present-dx12-astc-bc7-p
    #:present-dx12gfx-d24s8-p #:present-dx12gfx-d32s8-p #:present-dx12gfx-depth-wb-float-p
    #:present-dx12gfx-tex-dxf #:present-dx12gfx-tex-format-info #:present-dx12gfx-swizzle-mapping
    #:present-dx12gfx-bind-sampled-unit #:present-dx12gfx-wb-read #:present-dx12gfx-wb-get
    #:present-read-rect-enqueue #:present-read-rect-enqueue-active #:present-read-flush-wait
    #:present-dx12gfx-show #:present-dx12gfx-repack-texel #:present-dx12gfx-rt-snapshot
    #:present-dx12gfx-snap-invalidate-rt
    #:present-dx12gfx-rt-lookup #:present-dx12gfx-typeless-family #:present-dx12gfx-fmt-alias-p #:present-dx12gfx-tex-cache-upload #:present-dx12-tex-cwb-copy
    #:present-dx12gfx-bind-units #:present-dx12gfx-sync-targets
    #:present-dx12gfx-evict-target #:present-dx12gfx-clear-gfx
    #:present-dx12gfx-bind-constants #:present-dx12gfx-finish-draw
    #:present-dx12gfx-rt-overlay-tex #:present-dx12gfx-rt-3d-comp-overlay
    #:present-dx12gfx-dirty #:present-dx12gfx-flush #:present-dx12gfx-define-bridge
    #:present-dx12gfx-define-compute-shader
    ;; a pair's caches (core/gfx/pairtab.lisp)
    #:pair-textures #:pair-textures-stale #:pair-cache #:make-pair-cache #:pair-cache-open #:pair-cache-close
    #:pair-sampler #:pair-sampler-key #:pair-view-of #:pair-forget-views
    #:pair-texture-find #:pair-texture-new #:pair-texture-recheck
    #:pair-texture-ensure #:pair-texture-check
    #:pair-vertex-binding-set #:pair-bind-upload-vbs #:pair-upload-vertex-stream
    #:present-sampler-key
    #:pc-tex-uploads #:pc-tex-hits #:pc-tex-rtt #:pc-tex-full #:pc-tex-failed
    #:pc-tex-image #:pc-tex-hash #:pc-tex-address #:pc-tex-key #:pc-tex-format #:pc-tex-checked
    #:pc-views #:pc-samplers #:pc-layouts #:pc-vb-offsets #:pc-vb-count
    #:stage-cache #:make-stage-cache #:sc-handle #:sc-inputs #:sc-samplers #:sc-aux
    #:stage-cache-reset #:stage-cache-find #:stage-cache-store
    #:replay #:make-replay #:replay-reset
    ;; backend-neutral presenter replay API (core/gfx/replay.lisp; dx12gfx.lisp for the host's own part)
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
    #:present-frame #:present-frame-end #:present-wait #:present-wait-last #:present-flush #:present-sync-c-flush
    #:present-cmd-lock #:present-cmd-unlock
    #:present-target #:present-target-shared #:present-target-export-handle #:present-target-import-handle
    #:present-handle-close
    #:present-target-free #:present-target-handle #:present-target-view #:present-target-use
    #:present-target-touch #:present-target-touch-image #:present-target-active-p #:present-target-check-lost
    #:pr-target-lost-reads
    #:present-clear #:present-clear-images #:present-clear-masked #:present-pass #:present-pass-targets #:present-pass-views #:present-pipeline #:present-draw #:present-draw-call #:present-stage-inputs #:present-bind-constants #:present-bind-gs-constants
    #:present-units-reset #:present-srvs-drop #:present-srv #:present-sampler #:present-stencil-srv-format
    #:present-unit-bind #:present-units-unbind #:*present-units* #:pu-unit-mask
    #:present-dx12-null-unit #:present-dx12-null-reset
    #:present-texture-upload #:present-reserve-tex-upload #:present-tex-slice-fits-p #:present-texture-band-align
    #:present-invalidate-targets #:present-dx12-tex-swizzle
    #:present-dx12-build-gfx-root-sig #:present-dx12-gpu-teardown #:present-dx12-dispatch-uav
    #:present-compute-dispatch #:present-compute-dispatch-indirect #:present-dispatch-indirect #:present-write-gpu-semaphore
    #:present-dx12-compact-ssbo #:present-dx12-stage-ssbos #:present-dx12-commit-ssbo-wb #:present-dx12-flush-win-wb
    #:present-dx12-flush-win-wb-single #:present-ssbo-staging-p
    #:present-uav-bind #:present-uavs-unbind #:present-dx12-storage-format #:*present-gfx-uav-mask* #:*present-dx12-ssbo-active* #:host-dx12p-gfx-bind-uavs
    #:present-uav-srv-resolve #:present-dx12-uav-snapshot #:present-dx12-snap-used-reset
    #:present-mesh-supported #:present-mesh-pipeline #:present-mesh-pipeline-free #:present-draw-mesh-tasks
    #:present-dx12-expand-topology-p
    #:+idxrepack-widen8+ #:+idxrepack-restart16+ #:+idxrepack-restart32+ #:+idxrepack-quads+ #:+idxrepack-restride+ #:+idxrepack-fan+ #:+idxrepack-vrepack+
    #:idxrepack-body #:idxrepack-fan-body #:dx12-idxrepack-pso-of #:dx12-idxrepack-fan-pso-of #:present-dx12-gpu-idxrepack #:present-dx12-gpu-idxrepack-so
    #:*dx12-idxrepack-gpu-threshold* #:present-dx12-vrepack-gpu-va
    #:present-idxrepack-cache-key #:*present-idxrepack-gpu-dispatches* #:*present-idxrepack-gpu-bytes*
    #:vicgrv-body #:vicgrv-multi-body #:vicgrv-yuv-body
    #:dx12-vicgrv-pso-of #:dx12-vicgrv-multi-pso-of #:dx12-vicgrv-yuv-pso-of
    #:present-vic-multi-reset #:present-vic-multi-add-slot #:present-vic-multi-has-bl-src-p
    #:present-gpu-vic #:present-gpu-vic-multi #:*present-vic-gpu-dispatches*
    #:*present-vic-zerocopy-hits* #:present-nvdec-publish
    #:present-nvdec-invalidate-va #:present-nvdec-invalidate-ch
    #:+dma-mode-pitch2d+ #:+dma-mode-bl2bl+ #:+dma-mode-fill-lin+ #:+dma-mode-fill-bl+
    #:+dma-hdr-words+ #:+dma-hdr-bytes+
    #:dmagrv-body #:dx12-dmagrv-pso-of #:present-dmagrv-dispatch-ssbo #:*present-dmagrv-dispatches*
    #:pvr-hits #:pvr-misses
    #:+gfx-win-cap+ #:+gfx-win-wb-cap+ #:gfx-win-reset #:gfx-win-add #:gfx-win-count #:gfx-win-addr #:gfx-win-size
    #:gfx-win-wb-reset #:gfx-win-wb-find #:gfx-win-wb-locate #:gfx-win-wb-span-from #:gfx-win-wb-gap-from #:gfx-win-wb-next-piece #:gfx-win-wb-next-word #:gfx-win-wb-set-next-word
    #:gfx-win-wb-record #:gfx-win-wb-count #:gfx-win-wb-gen #:gfx-win-wb-write-gen #:gfx-win-wb-write-gen-bump #:gfx-win-wb-addr #:gfx-win-wb-size #:gfx-win-wb-off #:gfx-win-wb-set-off
    #:gfx-win-wb-span #:gfx-win-wb-span-range #:gfx-win-wb-extract-range
    #:gfx-win-wb-mark-clear #:gfx-win-wb-mark-set #:gfx-win-wb-close-marks #:gfx-win-wb-extract-marked
    #:gfx-win-wb-pack-off #:gfx-win-wb-set-pack-off #:gfx-win-wb-mark-p #:gfx-win-wb-marked-overlaps-p
    #:gfx-win-wb-entry-gen #:gfx-win-wb-flushed-gen #:gfx-win-wb-set-flushed-gen #:gfx-win-wb-touch-range
    #:gfx-win-wb-dirty-overlaps-p #:gfx-win-wb-mark-dirty-range #:gfx-win-wb-prune-clean-range
    #:gfx-win-wb-live-bytes #:gfx-win-wb-live-bytes-range
    #:gfx-win-sel-addr #:gfx-win-sel-size #:gfx-win-sel-off
    #:gfx-win-wb-overlaps-p #:gfx-win-wb-prune-covered #:gfx-win-wb-stats-reset #:gfx-win-wb-note-dispatch #:gfx-win-wb-stats
    #:present-dx12-flush-win-wb-range #:present-dx12-flush-win-wb-marked #:present-dx12-enqueue-win-wb-marked
    #:present-dx12-timeline-submitted #:present-dx12-timeline-completed #:present-dx12-wait-timeline
    #:gfx-win-wb-note-direct-bind #:gfx-win-wb-direct-stats #:gfx-paged-wb-wmem
    #:*gfx-rt-mip-offs* #:gfx-rt-mip-offs-reset #:gfx-rt-mip-offs-set #:gfx-rt-mip-offs-get #:gfx-rt-mip-offs-count
    #:present-align #:present-skip #:present-mix #:present-texture-sums-kib #:present-copy-gfx #:present-register-shader #:present-retire-shader
    #:present-destroy-retired #:present-drain-retired #:present-upload-slice #:present-reserve-upload #:present-bind-cbv
    #:present-upload-block #:present-end-pass #:present-emit-upload-vb #:present-dx12-image-free
    #:present-upload #:present-put8 #:present-put16 #:present-put32
    #:present-put-wmem #:present-wb-to-wmem #:present-zero #:present-paged-put-wmem #:present-paged-get-wmem #:host-dx12p-wb-to-wmem #:host-dx12p-wb-mapped-to-wmem
    #:present-upload-gpu-va #:present-shader-stage-arena
    #:present-pixel #:present-debug-errors
    ;; built-in DXIL shaders (dx12shader.lisp)
    #:dx12-copy-bytes-to-arena
    #:present-dx12-ensure-shaders
    #:present-dx12-ensure-clear-shaders #:present-dx12-ensure-tex-vs #:present-dx12-texture-ps
    ;; generic texture cache (texcache.lisp), render-target cache (rtcache.lisp), and program cache (progs.lisp)
    #:+texcache-entries+ #:+texcache-recheck-max-bytes+ #:*texcache* #:*texcache-fresh* #:*texcache-evicted*
    #:texcache-reset #:texcache-wrote #:texcache-range-valid #:texcache-now #:texcache-range-now #:texcache-valid
    #:texcache-find #:texcache-evict-lru #:texcache-pin-reset #:texcache-pin-image #:texcache-pinned-p #:texcache-uploaded #:texcache-image #:texcache-set-image #:texcache-say
    #:texcache-hash #:texcache-set-hash #:texcache-check-serial #:texcache-set-check-serial
    #:texcache-rt-gen #:texcache-set-rt-gen #:texcache-cwb-gen #:texcache-set-cwb-gen #:texcache-nonrt-hash #:texcache-set-nonrt-hash #:texcache-seed-nonrt-hash
    #:present-guest-bytes-hash #:texcache-probe #:texcache-rt-overlay-plan #:*texcache-rt-ov-attached* #:*texcache-rt-ov-alias*
    #:texcache-invalidate #:texcache-recheck-hash
    #:texcache-dirty-lo #:texcache-dirty-hi #:texcache-clear-dirty #:texcache-mark-dirty
    #:texcache-dirty-row-band #:texcache-watch-seen #:texcache-set-watch-seen
    #:texcache-wmem-arm-range #:texcache-wmem-arm #:texcache-wmem-recheck
    #:texcache-wmem-prepare-upload #:present-wpg-guest-dirty-span
    #:texcache-pitch-find #:texcache-pitch-alloc #:texcache-pitch-drop
    #:texcache-pitch-nbands #:texcache-pitch-hash #:texcache-set-pitch-hash
    #:texcache-mark-dirty-range #:texcache-sync-gen
    #:texcache-needs-recheck-p #:texcache-note-clean #:texcache-reset-clean
    #:texcache-signal #:texcache-look-gen #:texcache-look-epoch #:texcache-submit-epoch
    #:tcx-count #:tcx-uploads #:tcx-hits #:tcx-written #:tcx-evicted #:tcx-bumped #:tcx-skipped
    #:+rtcache-entries+ #:*rtcache* #:rtcache #:rtc-address #:rtc-width #:rtc-height #:rtc-host-fmt
    #:rtc-guest-fmt #:rtc-image #:rtc-layout #:rtc-pitch #:rtc-tile-mode #:rtc-span-bytes
    #:rtc-depth-p #:rtc-dirty #:rtc-write-gen #:rtc-next
    #:rtc-use #:rtc-use-stamp #:rtc-evicted #:rtc-evicted-dirty
    #:rtcache-clear-slot #:rtcache-reset #:rtcache-slot-of #:rtcache-at #:rtcache-dims
    #:rtcache-host-fmt #:rtcache-write-gen #:rtcache-epoch #:rtcache-dirty-p #:rtcache-dirty-set-gen #:rtcache-occupied-p #:rtcache-mark-dirty #:rtcache-finish-writeback #:rtcache-overlaps-p
    #:rtcache-touch-slot #:rtcache-touch #:rtcache-oldest-of
    #:rtcache-active-clear #:rtcache-active-set #:rtcache-active-p
    #:rtcache-find-match #:rtcache-pick-slot #:rtcache-record #:rtcache-attached-p
    #:rtcache-full-color-clear-p #:rtcache-full-depth-clear-p #:rtcache-evict-covered
    #:*rtcache-evict-slots* #:*rtcache-evict-imgs* #:*rtcache-evict-addrs*
    #:do-rtcache-overlapping #:rtcache-find-for-cpu #:with-rtcache-slot
    #:+progs-entries+ #:+progs-units+ #:*progs* #:*progs-evicted* #:*progs-verbose*
    #:progs-count #:progs-live #:progs-cap #:progs-budget #:progs-set-budget #:progs-entry-bytes
    #:progs-address #:progs-prefix #:progs-key #:progs-hash #:progs-serial #:progs-set-mask #:progs-entry-gen #:progs-last-frame
    #:progs-reset #:progs-invalidate-code #:progs-fast-hit-p #:progs-find #:progs-check #:progs-store
    #:progs-find-by-hash #:progs-prestore #:progs-adopt-hash #:progs-handle-first-p
    #:progs-gen #:progs-handle #:progs-mask
    #:progs-extra #:progs-corner #:progs-set-corner #:progs-in-mask #:progs-set-in-mask #:progs-iface-attr-mask #:progs-prune-attrs #:progs-start #:progs-bytes #:progs-unit #:progs-unit-mask #:progs-set-unit
    #:progs-note-refusal #:progs-say #:progs-say-prof
    #:progs-note-create-ns #:progs-create-ns #:progs-frame-create-ns #:progs-last-create-ns #:progs-frame-roll
    #:+progs-win-cb-cap+ #:progs-win-cb-count #:progs-win-cb-dynamic #:progs-win-cb-slot
    #:progs-set-win-cb #:progs-set-win-cb-slot
    #:pgc-count #:pgc-hits #:pgc-made #:pgc-failed #:pgc-written #:pgc-evicted #:pgc-hash-hits #:pgc-prestored #:pgc-why-counts
    #:pgc-total-hits #:pgc-total-misses #:pgc-total-created #:pgc-total-evicted
    #:pgc-frame-hits #:pgc-frame-misses #:pgc-frame-created #:pgc-frame-evicted
    #:pgc-last-hits #:pgc-last-misses #:pgc-last-created #:pgc-last-evicted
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
    ;; host_dx12p_* device layer (dx12hosts.lisp)
    #:host-dx12p-open #:host-dx12p-close
    #:host-dx12p-device #:host-dx12p-root-signature
    #:host-dx12p-debug-errors #:host-dx12p-guard-drops #:host-dx12p-poll
    #:host-dx12p-title #:host-dx12p-title-fact #:host-dx12p-video-mode
    #:host-dx12p-surface-size #:host-dx12p-show-rect
    #:host-dx12p-image #:host-dx12p-image-shared #:host-dx12p-image-export-handle
    #:host-dx12p-image-import-handle #:host-dx12p-close-handle
    #:host-dx12p-image-format #:host-dx12p-image-size
    #:host-dx12p-image-view
    #:host-dx12p-texture #:host-dx12p-image-handle #:host-dx12p-image-free #:host-dx12p-image-use
    #:host-dx12p-texture-copy #:host-dx12p-texture-copy-box #:host-dx12p-copy-image-rect #:host-dx12p-blit-image-rect
    #:present-copy-image-rect #:present-ensure-color-target #:present-ensure-depth-target
    #:present-image-layers #:present-color-direct-p #:present-upload-2d-begin #:present-upload-2d-end
    #:present-stage-cwb-image #:present-free-cwb-image
    #:host-dx12p-copy-image-slice #:host-dx12p-copy-image-mip #:host-dx12p-image-geom #:host-dx12p-copy-image-all #:host-dx12p-tex-stage-used
    #:host-dx12p-tex-cpu-begin #:host-dx12p-tex-cpu-end #:host-dx12p-detile-pso #:host-dx12p-detile-dispatch-to-tex
    #:host-dx12p-detile-dispatch-ssbo #:host-dx12p-detile-ssbo-to-tex #:host-dx12p-dma-dispatch-ssbo #:host-dx12p-detile-dispatch-readback #:host-dx12p-rtwb-dispatch
    #:+rtwb-copy+ #:+rtwb-bswap32+ #:+rtwb-bswap16+
    #:+rtwb-z32f-s8+ #:+rtwb-s8-z24+ #:+rtwb-z24-s8+ #:+rtwb-z24-x8+
    #:rtwbgrv-mode-of-zcode #:rtwbgrv-mode-of-xfm #:rtwbgrv-body
    #:present-gpu-rtwb #:*present-rtwb-gpu-dispatches*
    #:+texrepack-stencil4+ #:+texrepack-stencil8+
    #:+texrepack-ds-s8z24+ #:+texrepack-ds-z24+
    #:+texrepack-bswap32+ #:+texrepack-bswap16+
    #:+texrepack-rgb8-rgba8+ #:+texrepack-rgba-bgra+
    #:texrepackgrv-ds-mode-of-comps #:texrepackgrv-body
    #:present-gpu-texrepack-to-tex #:present-gpu-texrepack-buf #:*present-texrepack-gpu-dispatches*
    #:host-dx12p-idxrepack-dispatch #:host-dx12p-idxrepack-so-dispatch #:host-dx12p-idxrepack-gpu-va
    #:host-dx12p-texdec-init-pool #:host-dx12p-texdec-dispatch-to-tex #:host-dx12p-texdec-dispatch-mips-to-tex
    #:present-texture-gpu-detile #:present-texture-gpu-detile-mips #:present-dx12-detile-reset #:present-reserve-upload
    #:+texdec-astc+ #:+texdec-etc2-rgb+ #:+texdec-etc2-rgba+ #:+texdec-etc2-punch+
    #:+texdec-eac-unorm+ #:+texdec-eac-snorm+ #:+texdec-eac-rg-unorm+ #:+texdec-eac-rg-snorm+ #:+texdec-e5b9g9r9+
    #:+texdec-flag-bl+ #:+texdec-flag-bl-swap+ #:+texdec-flag-bl-bh-shift+ #:+texdec-flag-levels-shift+ #:texdec-bl-flags
    #:+texdec-multimip-min+ #:+texdec-multimip-max+ #:+texdec-mip-desc-words+
    #:+texdec-max-dispatch-x+ #:+texdec-max-dispatch-y+
    #:dx12-texdec-prepare-mips #:dx12-texdec-dispatch-mips #:*dx12-texdec-multimip-levels*
    #:host-dx12p-execute-indirect #:host-dx12p-write-gpu-sem
    #:host-dx12p-set-predication
    #:host-dx12p-query-begin #:host-dx12p-query-end #:host-dx12p-query-room
    #:host-dx12p-query-clear #:host-dx12p-query-read
    #:host-dx12p-query-mark #:host-dx12p-query-mark-read #:host-dx12p-query-marks-reset
    #:host-dx12p-query-copy-mark #:host-dx12p-qpred-dispatch
    #:host-dx12p-srv-make #:host-dx12p-srv-free #:host-dx12p-sampler-make #:host-dx12p-sampler-free
    #:host-dx12p-texture-slots #:host-dx12p-bind-inline-cbvs #:host-dx12p-bind-cbv-table #:host-dx12p-bind-textures #:host-dx12p-sign-dxil #:host-dx12p-shader-make #:host-dx12p-shader-free
    #:host-dx12p-upload-buffer #:host-dx12p-upload-gpu-va #:host-dx12p-upload-size
    #:host-dx12p-ssbo-size #:host-dx12p-cs-cb-size #:host-dx12p-writeback-size #:host-dx12p-tex-stage-slot-size
    #:host-dx12p-in-flight #:host-dx12p-recording #:host-dx12p-slot #:host-dx12p-cmd #:host-dx12p-cmd-gen
    #:host-dx12p-put8 #:host-dx12p-put16 #:host-dx12p-put32 #:host-dx12p-put-wmem #:host-dx12p-zero #:host-dx12p-get
    #:host-dx12p-frame-begin #:host-dx12p-frame-prepare #:host-dx12p-frame-submit #:host-dx12p-set-flip-v
    #:host-dx12p-set-present-blit #:host-dx12p-set-present-blit-flip-h #:host-dx12p-set-present-blit-depth #:host-dx12p-set-present-blit-ds #:host-dx12p-blit-image
    #:host-dx12p-frame-present #:host-dx12p-frame-end
    #:host-dx12p-wait #:host-dx12p-wait-last #:host-dx12p-flush #:host-dx12p-read-image-rect #:host-dx12p-d24-wb-is-float
    #:host-dx12p-read-ssbo-at #:host-dx12p-copy-ssbo #:host-dx12p-copy-up-to-ssbo #:host-dx12p-cs-barrier #:host-dx12p-copy-ssbo-to-tex
    #:present-dx12-dma-copy-to-cwb #:present-dx12-dma-copy-to-new-cwb #:present-dx12-dma-upload-to-cwb
    #:host-dx12p-pixel #:host-dx12p-dump
    #:host-dx12p-so-buf-make #:host-dx12p-so-buf-free #:host-dx12p-so-barrier #:host-dx12p-so-bind
    #:*present-so-active* #:*present-so-param-off* #:*present-so-buf*
    ;; run-layer title compatibility aliases
    #:host-vkp-title #:host-vkp-title-fact
    ;; eval-time reference trace state
    #:*present-dx12-trace* #:present-dx12-trace-reset
    #:*present-dx12-shader-live* #:*present-dx12-shader-made*
    #:*present-dx12-shader-freed* #:*present-dx12-shader-double-freed*
    ;; per-presenter draw/dispatch state & descriptor memoization (core/gfx/statememo.lisp)
    #:+gsm-max-ubos+ #:+gsm-max-ssbos+ #:+gsm-max-tex+ #:+gsm-max-samplers+
    #:+gsm-bp-graphics+ #:+gsm-bp-compute+
    #:+gsm-dirty-program+ #:+gsm-dirty-ubo+ #:+gsm-dirty-ssbo+
    #:+gsm-dirty-tex+ #:+gsm-dirty-sampler+
    #:+gsm-dirty-dyn-vp+ #:+gsm-dirty-dyn-sc+ #:+gsm-dirty-dyn-depth+
    #:+gsm-dirty-dyn-raster+ #:+gsm-dirty-dyn-stencil+ #:+gsm-dirty-dyn-blend+
    #:+gsm-dirty-target+ #:+gsm-dirty-desc-all+ #:+gsm-dirty-dyn-all+ #:+gsm-dirty-all+
    #:gfx-state-memo #:make-gfx-state-memo #:pr-draw-memo #:pr-dispatch-memo
    #:present-gsm-reset #:present-dx12-reset-helper-dispatch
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
