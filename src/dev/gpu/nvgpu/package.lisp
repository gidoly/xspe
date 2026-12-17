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
    #:maxwell-syncpt-incr #:maxwell-syncpt-promise #:maxwell-syncpt-alloc #:maxwell-syncpt-free
    #:maxwell-channel-open
    ;; block-linear GOB layout (gob.lisp)
    #:+gob-size-x+ #:+gob-size-y+ #:+gob-size+ #:+gob-block-log2-max+
    #:mx-gob-x #:mx-gob-y #:mx-bl-gobs-x #:mx-bl-block-rows #:mx-bl-block-size
    #:mx-bl-x #:mx-bl-yz #:mx-bl-offset #:mx-bl-size
    ;; GMMU page tables (gen/gmmu.lisp, mmu.lisp)
    #:+gmmu-va-bits+ #:+gmmu-page+ #:+gmmu-kind-pitch+
    #:gm20b-gmmu-64k #:gm20b-gmmu-128k #:gm20b-pde #:gm20b-pte
    #:gmmu #:gmmu-reset #:gmmu-map #:gmmu-unmap #:gmmu-set-kind #:gmmu-translate #:gmmu-kind #:gmmu-set-big-page
    #:*gmmu-pt-root*
    ;; GPU format tables & helpers (fmtdef.lisp, gen/formats.lisp, format.lisp)
    #:*mx-formats* #:mx-formats-of #:define-mx-formats #:mx-format #:define-mx-format-lookup
    #:mx-tex-bits #:mx-tex-bytes #:mx-tex-bw #:mx-tex-bh #:mx-tex-row-bytes #:mx-tex-block-rows
    #:mx-color-bits #:mx-color-bytes #:mx-color-bw #:mx-color-bh
    #:mx-zeta-bits #:mx-zeta-bytes #:mx-zeta-bw #:mx-zeta-bh
    #:mx-vertex-bits #:mx-vertex-bytes #:mx-vertex-bw #:mx-vertex-bh
    ;; channels, pushbuffer puller, and engine forward hooks (puller.lisp)
    #:+jobs+ #:+job-entries+ #:+park-semaphore+ #:+park-syncpoint+ #:+park-fence+
    #:*maxwell-ticks* #:*mx-methods* #:*mx-unrun* #:*mx-jobs* #:*mx-unmapped* #:*mx-timeouts*
    #:*mx-skipped* #:*mx-words* #:*mx-njobs* #:*mx-now* #:*mx-nsaid* #:*mx-said* #:*mx-said-class*
    #:maxwell-reset #:maxwell-submit-begin #:maxwell-submit-entry #:maxwell-run #:maxwell-channel-close
    #:maxwell-method #:mx-channel-reset #:mx-park #:mx-parked #:mx-sub-class #:mx-puller #:mx-puller-method
    #:mx-read8 #:mx-write8 #:mx-read32 #:mx-write32 #:mx-unmapped #:mx-wrote #:mx-before-read #:mx-flush-targets #:mx-say-once
    #:mx-engines-reset #:mx-3d-reset #:mx-launch-channel-reset #:mx-macro-channel-reset
    #:mx-counts-reset #:mx-draw-reset #:mx-report-reset #:mx-blit-reset #:mx-launch-reset
    ;; register files, class tables, QMD/TIC/SPH accessors, and texel formats (Slice 4)
    #:+class-3d+ #:+class-compute+ #:+class-i2m+ #:+class-2d+ #:+class-dma+
    #:mxr #:mxf #:mxw #:mxv #:mxq-word #:mxq-with #:mxqv #:mxs #:mxsv #:maxwell-channel-share
    #:+m3d-regs+ #:+m3d-shadow-regs+ #:+compute-regs+ #:+i2m-regs+ #:+twod-regs+ #:+dma-regs+
    #:+mme-code-words+ #:+mme-starts+ #:+mme-params+
    #:mx-r3d #:mx-rcomp #:mx-ri2m #:mx-r2d #:mx-rdma #:mx-r3d-shadow #:mx-mme-code #:mx-mme-start
    #:*mx-past* #:*mx-noclass* #:*mx-refused*
    #:mx-macro-counts-reset #:*mx-gfx-texfmts*
    #:*mx-i2m-addr* #:*mx-i2m-blk* #:*mx-i2m-height* #:*mx-i2m-layer* #:*mx-i2m-len* #:*mx-i2m-linear*
    #:*mx-i2m-off* #:*mx-i2m-pitch* #:*mx-i2m-size* #:*mx-i2m-width* #:*mx-i2m-x* #:*mx-i2m-y*
    #:*mx-mme-collecting* #:*mx-mme-index* #:*mx-mme-np* #:*mx-mme-start-ptr* #:*mx-mme-upload* #:*mx-shadow-mode*
    #:define-mx-dispatch #:define-mx-extra #:define-mx-unrun #:defmethod-mx
    #:mx-field-find #:mx-header-values #:mx-is #:mx-method-index #:mx-mme-param #:mx-refuse-once
    #:mx-sph-lo #:mx-texfmt-gpu #:mxq #:mxq-in #:mxq-max #:mxt #:mxtv
    #:reg-2d #:reg-3d #:reg-comp #:reg-dma #:reg-i2m
    #:mx-color-texfmt #:mx-zeta-texfmt #:mx-vertex-texfmt #:mx-texture-texfmt
    #:mx-texture-type-codes #:mx-tex-header-values #:+mx-texfmt-first+ #:mx-gfx-formats))
