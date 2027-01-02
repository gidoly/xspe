;;;; package.lisp - the DEV.GPU.NVGPU package: NVIDIA GPU (GM20B, GA10F) host, GPFIFO, pushbuffer, params, syncpoints, and block-linear GOB layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.gpu.nvgpu
  (:use :cl :core :lib)
  (:export
    ;; model selection
    #:nvgpu #:nvgpu-model #:nvgpu-model-case #:nvgpu-model-has #:nvgpu-model-value
    #:mx-model #:mx-key-is-model #:mx-model-case #:mx-model-has #:mx-model-value
    ;; host / GPFIFO / pushbuffer (host.lisp)
    #:gpfifo-addr #:gpfifo-size #:gpfifo-sync
    #:pb-header #:pb-header-method #:pb-header-subchannel #:pb-header-count #:pb-header-mode
    #:+pb-increasing+ #:+pb-non-increasing+ #:+pb-inline+ #:+pb-increase-once+
    #:+subchannels+ #:+puller-methods+
    #:+p-bind-object+ #:+p-semaphore-a+ #:+p-semaphore-b+ #:+p-semaphore-c+ #:+p-semaphore-d+
    #:+p-sem-addr-lo+ #:+p-sem-addr-hi+ #:+p-sem-payload-lo+ #:+p-sem-payload-hi+ #:+p-sem-execute+
    #:+p-syncpoint-a+ #:+p-syncpoint-b+
    #:+sem-acquire-equal+ #:+sem-release+ #:+sem-acquire-gequal+ #:+sem-acquire-mask+ #:+sem-reduction+
    #:syncpointb-increment-p #:syncpointb-id
    ;; GPU memory parameters (params.lisp)
    #:+gmmu-pool+ #:+gmmu-views+ #:+gmmu-cover+
    ;; syncpoints & channel ids (syncpt.lisp)
    #:+syncpt-ids+ #:+syncpt-first+ #:+channels+ #:+no-syncpt+
    #:*sp-val* #:*sp-max* #:*sp-gva* #:*sp-used* #:*sp-gva-lo* #:*sp-gva-hi* #:*sp-said*
    #:mx-syncpt-reset #:mx-syncpt-gva-bounds #:maxwell-syncpt-gva #:maxwell-syncpt-set-gva
    #:mx-syncpt-shim-find #:maxwell-syncpt-read #:maxwell-syncpt-max #:maxwell-syncpt-reached-p
    #:maxwell-syncpt-incr #:mx-syncpt-moved #:maxwell-syncpt-promise #:maxwell-syncpt-alloc #:maxwell-syncpt-free
    #:maxwell-channel-open
    ;; block-linear GOB layout (gob.lisp)
    #:+gob-size-x+ #:+gob-size-y+ #:+gob-size+ #:+gob-block-log2-max+
    #:mx-gob-x #:mx-gob-y #:mx-bl-gobs-x #:mx-bl-block-rows #:mx-bl-block-size
    #:mx-bl-x #:mx-bl-yz #:mx-bl-offset #:mx-bl-size #:mx-mip-bh #:mx-mip-bd
    #:mx-band-step #:mx-stage-bl-gob-rows #:mx-stage-bl-slice
    ;; GMMU page tables (gen/gmmu.lisp, gmmufmt.lisp, mmu.lisp)
    #:+gmmu-va-bits+ #:+gmmu-va-limit+ #:+gmmu-page+ #:+gmmu-kind-pitch+ #:mx-valid-va-p
    #:gm20b-gmmu-64k #:gm20b-gmmu-128k #:gm20b-pde #:gm20b-pte
    #:gmmu #:gmmu-reset #:gmmu-map #:gmmu-unmap #:gmmu-set-kind #:gmmu-translate #:gmmu-translate-run #:gmmu-kind #:gmmu-set-big-page
    #:gmmu-tlb-invalidate #:*gmmu-gen*
    #:*gmmu-pt-root*
    ;; GPU format tables & helpers (fmtdef.lisp, gen/formats.lisp, format.lisp)
    #:*mx-formats* #:mx-formats-of #:define-mx-formats #:mx-format #:define-mx-format-lookup
    #:mx-tex-bits #:mx-tex-bytes #:mx-tex-bw #:mx-tex-bh #:mx-tex-row-bytes #:mx-tex-block-rows
    #:mx-color-bits #:mx-color-bytes #:mx-color-bw #:mx-color-bh
    #:mx-zeta-bits #:mx-zeta-bytes #:mx-zeta-bw #:mx-zeta-bh
    #:mx-vertex-bits #:mx-vertex-bytes #:mx-vertex-bw #:mx-vertex-bh
    ;; channels, pushbuffer puller, and engine forward hooks (puller.lisp)
    #:+jobs+ #:+job-entries+ #:+park-semaphore+ #:+park-syncpoint+ #:+park-fence+
    #:*maxwell-ticks* #:*mx-methods* #:*mx-unrun* #:*mx-jobs* #:*mx-wait-gen* #:*mx-unmapped* #:*mx-timeouts*
    #:*mx-skipped* #:*mx-words* #:*mx-njobs* #:*mx-now* #:*mx-nsaid* #:*mx-said* #:*mx-said-class*
    #:maxwell-reset #:maxwell-submit-room-p #:maxwell-submit-begin #:maxwell-submit-entry #:maxwell-run #:mx-channel-held-p #:maxwell-channel-close
    #:maxwell-method #:mx-channel-reset #:mx-park #:mx-parked #:mx-sub-class #:mx-puller #:mx-puller-method
    #:mx-read8 #:mx-write8 #:mx-write8-raw #:mx-read32 #:mx-write32 #:mx-write32-raw #:mx-write32-cpu #:mx-unmapped #:mx-wrote #:mx-wrote-dense #:mx-before-cb-write #:mx-before-sem-write #:mx-cpu-mem-will-write #:mx-cpu-mem-wrote #:mx-invalidate-shader-cache #:mx-tic-cache-reset #:mx-tex-units-forget #:mx-texture-barrier #:mx-before-read #:mx-try-gpu-blit #:mx-flush-targets-needed-p #:mx-syncpt-bump-coherence #:mx-flush-targets #:mx-flush-all-targets #:mx-gpuown-mbox-drain #:mx-gpu-resident-add #:mx-gpu-resident-remove #:mx-gpu-resident-reset #:mx-gpu-resident-p #:mx-gpu-resident-span-p #:mx-pool-range-reset #:mx-pool-range-add #:mx-pool-range-remove #:mx-pool-span-from #:mx-bloom-reset #:mx-tex-bloom-clear #:mx-tex-pa-bloom-invalidate #:*mx-tex-bloom-n* #:*mx-tex-pa-bloom-dirty* #:mx-tex-bloom-add #:mx-tex-bloom-hit-p #:mx-rt-bloom-add #:mx-rt-bloom-note #:mx-rt-bloom-hit-p #:mx-vk-const-word #:mx-say-once #:mx-srgb-as-it-is #:mx-view-unread #:mx-tic-srgb-mask #:mx-tic-set-mip-range
    #:*mx-sem-shadow-hits* #:*mx-sem-shadow-live* #:mx-sem-shadow-reset #:mx-sem-shadow-record #:mx-sem-shadow-met-p #:mx-sem-shadow-invalidate-range #:mx-sem-shadow-invalidate-pa-range
    #:mx-async-cwb-pending-count #:mx-async-cwb-drain-all
    #:mx-engines-reset #:mx-3d-reset #:mx-launch-channel-reset #:mx-macro-channel-reset
    #:mx-counts-reset #:mx-draw-reset #:mx-report-reset #:mx-blit-reset #:mx-launch-reset
    ;; register files, class tables, QMD/TIC/SPH accessors, and texel formats (Slice 4)
    #:+class-3d+ #:+class-compute+ #:+class-i2m+ #:+class-2d+ #:+class-dma+
    #:define-mx-host-class #:mx-method-index #:mx-field-find
    #:mxr #:mxf #:mxw #:mxv #:mxq-word #:mxq-with #:mxqv #:mxs #:mxsv #:maxwell-channel-share
    #:+m3d-regs+ #:+m3d-shadow-regs+ #:+compute-regs+ #:+i2m-regs+ #:+twod-regs+ #:+dma-regs+
    #:+mme-code-words+ #:+mme-starts+ #:+mme-params+
    #:mx-r3d #:mx-rcomp #:mx-ri2m #:mx-r2d #:mx-rdma #:mx-r3d-shadow #:mx-mme-code #:mx-mme-start #:mx-mme-group
    #:*mx-past* #:*mx-noclass* #:*mx-refused*
    #:mx-macro-counts-reset #:*mx-gfx-texfmts*
    #:*mx-i2m-addr* #:*mx-i2m-blk* #:*mx-i2m-height* #:*mx-i2m-layer* #:*mx-i2m-len* #:*mx-i2m-linear*
    #:*mx-i2m-off* #:*mx-i2m-pitch* #:*mx-i2m-size* #:*mx-i2m-width* #:*mx-i2m-x* #:*mx-i2m-y*
    #:*mx-i2m-wlo* #:*mx-i2m-whi* #:*mx-i2m-wact* #:*mx-i2m-pending*
    #:mx-i2m-flush #:mx-i2m-flush-all
    #:*mx-mme-collecting* #:*mx-mme-index* #:*mx-mme-np* #:*mx-mme-start-ptr* #:*mx-mme-upload* #:*mx-shadow-mode*
    #:define-mx-dispatch #:define-mx-extra #:define-mx-unrun #:defmethod-mx
    #:mx-header-values #:mx-is #:mx-mme-param #:mx-refuse-once
    #:mx-sph-lo #:mx-texfmt-gpu #:mxq #:mxq-in #:mxq-max #:mxt #:mxtv
    #:reg-2d #:reg-3d #:reg-comp #:reg-dma #:reg-i2m
    #:mx-color-texfmt #:mx-zeta-texfmt #:mx-vertex-texfmt #:mx-texture-texfmt #:mx-tex-channel-mask #:mxgfx-raw-uint-texfmt
    #:mx-texture-type-codes #:mx-tex-header-values #:+mx-texfmt-first+ #:mx-gfx-formats
    ;; engines, draw/report/blit/compute/dma/tic/sph/dispatch (Slice 5)
    #:mx-query-zpass-p #:mx-query-zpass #:mx-query-zpass-clear
    #:mx-query-zpass-mark #:mx-query-zpass-resolve #:mx-query-zpass-mark-read #:mx-query-zpass-marks-reset
    #:mx-query-cond-pred #:mx-query-cond-cmp
    #:mx-zpass-flush #:mx-zpass-publish-resolved #:mx-zpass-pending-overlaps-p #:mx-zpass-pending-find-exact #:*mx-zpass-n*
    #:mx-3d-method #:mx-compute-method #:mx-i2m-method #:mx-2d-method #:mx-dma-method #:mx-i2m-launch #:mx-i2m-data #:*mx-macros* #:*mx-dma-copies* #:mx-show #:mx-show-buffer #:+sph-words+ #:+sph-type-vtg+ #:+sph-type-ps+ #:mx-sph-input #:mx-sph-output #:mx-sph-dual #:+sph4-words+ #:mx-sph4-input #:mx-sph4-output #:*mx-blit-pixels* #:*mx-blits* #:*mx-blits-gpu* #:*mx-blits-unconverted* #:*mx-cb-addr* #:*mx-cb-size* #:*mx-clears* #:*mx-dep-refused* #:*mx-draws* #:*mx-gfx* #:*mx-launch-block* #:*mx-launch-cb-addr* #:*mx-launch-cb-on* #:*mx-launch-cb-size* #:*mx-launch-code* #:*mx-launch-grid* #:*mx-launch-shared* #:*mx-launch-smp-max* #:*mx-launch-smp-mode* #:*mx-launch-smp-pool* #:*mx-launch-tex-bank* #:*mx-launch-tex-max* #:*mx-launch-tex-pool* #:*mx-launch-unscheduled* #:*mx-launches* #:*mx-odd-values* #:*mx-pcas-unrun* #:*mx-qmd* #:*mx-render-off* #:*mx-reports* #:*mx-reports-uncounted* #:*mx-sph-refused* #:*mx-tex-derived* #:*mx-tex-refused* #:*mx-tic* #:*mx-tsc* #:*mx-undrawn* #:+mx-event-clear+ #:+mx-event-draw+ #:+mx-event-draw-texture+ #:+mx-event-launch+ #:define-mx-blit-conversions #:mx-3d-derive #:*mx-3d-dyn-dirty* #:*mx-3d-pso-dirty* #:*mx-3d-dirty* #:*mx-3d-copy-dirty* #:mx-3d-method-dirty-bits #:*mx-prog-gen* #:*mx-cb-bind-gen* #:*mx-cb-mem-gen* #:*mx-vb-bind-gen* #:*mx-tex-pool-gen* #:*mx-tex-barrier-gen* #:*mx-rt-gen* #:mx-bump-prog-gen #:mx-bump-cb-bind-gen #:mx-bump-cb-mem-gen #:mx-bump-vb-bind-gen #:mx-bump-tex-pool-gen #:mx-bump-tex-barrier-gen #:mx-bump-rt-gen #:mx-bump-all-gens #:mx-cb-mem-stamp #:mx-stage-cont-invalidate #:mx-stage-cont-hit-p #:mx-stage-cont-commit #:*mx-sc-handle* #:*mx-sc-entry* #:*mx-sc-mask* #:*mx-sc-tex-key* #:*mx-sc-corner* #:*mx-sc-sf* #:*mx-sc-hits* #:*mx-sc-misses* #:mx-unit-key-cont-invalidate #:mx-unit-key-cont-hit-p #:mx-unit-key-cont-commit #:*mx-uk-key* #:*mx-uk-hits* #:*mx-uk-misses* #:mx-cb-bind-cont-invalidate #:mx-cb-bind-cont-hit-p #:mx-cb-bind-cont-commit #:*mx-cbb-hits* #:*mx-cbb-misses* #:mx-unit-bind-cont-invalidate #:mx-unit-bind-cont-hit-p #:mx-unit-bind-cont-commit #:*mx-ub-pins* #:*mx-ub-pin-count* #:*mx-ub-snap-used* #:*mx-ub-hits* #:*mx-ub-misses* #:mx-cont-invalidate-all #:mx-addr #:mx-derive-texture #:mx-event #:mx-mme2-dram #:mx-pool-read #:mx-report-semaphore #:mx-samples #:mx-sph-iface #:mx-sph-tess-params #:mx-sph-attr-default #:mx-attr-default-key #:mx-tic-swizzle #:mx-tic-texture #:mx-tsc-sampler
    #:+mx-scissor-full+ #:mx-derive-blend #:mx-derive-constants #:mx-derive-constants-dirty #:*mx-cb-stage-dirty* #:mx-derive-raster #:mx-derive-targets #:mx-derive-tests #:mx-derive-viewports #:mx-draw-topology #:mx-index-buffer-size #:mx-program-address #:mx-render-on-p #:mx-tex-refuse #:mx-tic-any-type-p #:mx-undrawn #:mx-value-case #:mx-vertex-stream-size #:mx-xfb-clear-reload #:mx-xfb-reload
    #:mx-try-gpu-indirect #:*mx-indirect-draws-gpu*
    #:*mx-launch-indirect-addr* #:mx-launch-indirect
    #:mx-try-gpu-semaphore #:*mx-sem-gpu-writes*
    #:mx-try-gpu-condition #:*mx-cond-draws-gpu*
    #:mx-try-gpu-dma #:*mx-dma-gpu-copies* #:mx-try-gpu-dma-bl #:*mx-dma-gpu-bl-copies*
    #:mx-try-gpu-dma-2d #:*mx-dma-gpu-2d-copies*
    #:mx-try-gpu-dma-bl2bl #:*mx-dma-gpu-bl2bl-copies*
    #:mx-try-gpu-dma-fill #:*mx-dma-gpu-fills*
    #:mx-try-gpu-vic #:mx-try-gpu-vic-multi #:mx-vic-slot-reset #:mx-vic-slot-add
    #:mx-nvdec-publish #:mx-nvdec-invalidate-ch #:*mx-vic-gpu-jobs*
    #:+mx-root-tables+ #:+mx-root-words+ #:mx-root-reset #:mx-root-select #:mx-root-load #:mx-root-word
    #:+mx-c0-rec-bytes+ #:+mx-c0-max-bytes+ #:+mx-c0-max-words+ #:*mx-launch-c0* #:*mx-launch-c0-size*
    #:mx-compute-clear-c0rec #:mx-compute-set-c0rec-byte #:mx-compute-c0rec-byte #:mx-compute-set-c0-dst
    #:mx-launch-c0-word #:mx-pack-c0
    #:mx-sph-read #:mx-gs-sph-out-topo #:mx-code-hash #:mx-program-hash #:mx-load-shader-part #:mx-load-shader-parts #:mx-prog-span-hash
    #:mx-sph4-read #:mx-load-code128
    #:mx-pool-ok-p #:mx-pool-zero #:mx-pool-fetch #:mx-tic-bl-p #:mx-tic-pitch-p #:mx-tic-version-ok-p #:mx-tic-types-ok-p
    #:mx-tic-peek #:mx-stage-unit-range #:mx-pack-stage-tex-key
    #:+mx-corner-wrap+ #:+mx-corner-filter+ #:+mx-corner-aniso+ #:+mx-corner-reduction+
    #:+mx-corner-compare+ #:+mx-corner-unnorm+ #:+mx-corner-target+ #:+mx-corner-ok+
    #:mx-corner-refusal #:mx-stage-unit-key #:mx-tic-tsc-pool-overlaps-p
    #:*mx-tic-tsc-lo* #:*mx-tic-tsc-hi* #:mx-tic-tsc-bounds-reset #:mx-tic-tsc-pool-note #:mx-tic-tsc-pool-note-3d
    #:mx-fixed-point-size-p #:mx-vs-swizzle-key #:mx-depth-samples #:mx-raster-samples
    #:mx-sample-pos-byte #:mx-ms-special-p
    ;; live GPFIFO command-stream bridge over core:stream-exec / streamplan (stream.lisp)
    #:+mx-q-3d+ #:+mx-q-sync+ #:+mx-q-dma+
    #:mx-stream-ctx #:make-mx-stream-ctx #:*mx-stream*
    #:mxs-sx #:mxs-tbl #:mxs-enabled #:mxs-flushed #:mxs-next-tag #:mxs-rt-mask
    #:mxs-cpu-busy-pm #:mxs-gpu-busy-pm #:mxs-vram-free #:mxs-wide-stall-ns #:mxs-split-overhead
    #:mxs-batches #:mxs-cmds-in #:mxs-cmds-live #:mxs-elided-syncs #:mxs-coalesced-syncs
    #:mxs-hoisted-bubbles #:mxs-cpu-dispatches #:mxs-gpu-dispatches #:mxs-split-dispatches
    #:mxs-cpu-items #:mxs-gpu-items #:mxs-saved-cost-ns
    #:mx-stream-init-table #:mx-stream-reset #:mx-stream-configure
    #:mx-stream-res-bit #:mx-stream-mem-of #:mx-stream-sync-id-sp #:mx-stream-sync-id-gva
    #:mx-stream-flush #:mx-stream-note-clear #:mx-stream-note-draw #:mx-stream-note-compute
    #:mx-stream-note-dma #:mx-stream-note-i2m #:mx-stream-note-blit
    #:mx-stream-note-signal #:mx-stream-note-wait #:mx-stream-verify))
