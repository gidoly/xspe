;;;; nvgpu-use.lisp - import and re-export DEV.GPU.NVGPU symbols in :isa.sm53 for engine files and existing callers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm53)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :dev.gpu.nvgpu :isa.sm53))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(nvgpu nvgpu-model nvgpu-model-case nvgpu-model-has nvgpu-model-value
            mx-model mx-key-is-model mx-model-case mx-model-has mx-model-value
            gpfifo-addr gpfifo-size gpfifo-sync
            pb-header pb-header-method pb-header-subchannel pb-header-count pb-header-mode
            +pb-increasing+ +pb-non-increasing+ +pb-inline+ +pb-increase-once+
            +subchannels+ +puller-methods+
            +p-bind-object+ +p-semaphore-a+ +p-semaphore-b+ +p-semaphore-c+ +p-semaphore-d+
            +p-syncpoint-a+ +p-syncpoint-b+
            +sem-acquire-equal+ +sem-release+ +sem-acquire-gequal+ +sem-acquire-mask+ +sem-reduction+
            syncpointb-increment-p syncpointb-id
            +gmmu-pool+ +gmmu-views+ +gmmu-cover+
            +syncpt-ids+ +syncpt-first+ +channels+ +no-syncpt+
            *sp-val* *sp-max* *sp-gva* *sp-used* *sp-gva-lo* *sp-gva-hi* *sp-said*
            mx-syncpt-reset mx-syncpt-gva-bounds maxwell-syncpt-gva maxwell-syncpt-set-gva
            mx-syncpt-shim-find maxwell-syncpt-read maxwell-syncpt-max maxwell-syncpt-reached-p
            maxwell-syncpt-incr maxwell-syncpt-promise maxwell-syncpt-alloc maxwell-syncpt-free
            maxwell-channel-open
            +gob-size-x+ +gob-size-y+ +gob-size+ +gob-block-log2-max+
            mx-gob-x mx-gob-y mx-bl-gobs-x mx-bl-block-rows mx-bl-block-size
            mx-bl-x mx-bl-yz mx-bl-offset mx-bl-size
            +gmmu-va-bits+ +gmmu-page+ +gmmu-kind-pitch+ gmmu-reset
            gmmu-map gmmu-unmap gmmu-set-kind gmmu-translate gmmu-kind gmmu-set-big-page gmmu
            gm20b-gmmu-64k gm20b-gmmu-128k gm20b-pde gm20b-pte
            +jobs+ +job-entries+ maxwell-reset maxwell-submit-begin
            maxwell-submit-entry maxwell-run maxwell-channel-close maxwell-method
            *maxwell-ticks* *mx-methods* *mx-unrun* *mx-jobs* *mx-unmapped* *mx-timeouts*
            *mx-skipped* *mx-words* *mx-njobs*
            mx-parked mx-sub-class mx-puller mx-read8 mx-write8 mx-read32 mx-write32
            mx-wrote mx-before-read mx-flush-targets
            mx-wrote mx-before-read mx-flush-targets
            +class-3d+ +class-compute+ +class-i2m+ +class-2d+ +class-dma+
            mxr mxf mxw mxv mxq-word mxq-with mxqv mxs mxsv maxwell-channel-share
            +m3d-regs+ +m3d-shadow-regs+ +compute-regs+ +i2m-regs+ +twod-regs+ +dma-regs+
            +mme-code-words+ +mme-starts+ +mme-params+
            mx-r3d mx-rcomp mx-ri2m mx-r2d mx-rdma mx-r3d-shadow mx-mme-code mx-mme-start
            mx-engines-reset mx-3d-reset *mx-past* *mx-noclass* *mx-refused*
            mx-query-zpass-p mx-query-zpass mx-query-zpass-clear
            mx-3d-method mx-compute-method mx-i2m-method mx-2d-method mx-dma-method
            mx-i2m-launch mx-i2m-data *mx-macros* *mx-dma-copies*
            mx-show mx-show-buffer
            +sph-words+ +sph-type-vtg+ +sph-type-ps+ mx-sph-input mx-sph-output mx-sph-dual
            +sph4-words+ mx-sph4-input mx-sph4-output)
          :isa.sm53))
