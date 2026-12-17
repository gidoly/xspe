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
            mx-bl-x mx-bl-yz mx-bl-offset mx-bl-size)
          :isa.sm53))
