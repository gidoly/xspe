;;;; package.lisp - the ISA.SM53 package: NVIDIA Maxwell/Ampere GPU (GM20B, GA10F) host, engines, GMMU, and SM53 shaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sm53
  (:use :cl :core :lib)
  (:export
    ;; the SM53 shader state (state.lisp)
    #:sm53 #:make-sm53 #:sm53-p #:copy-sm53 #:sm53-r #:sm53-pr #:sm53-cc #:sm53-local #:sm53-lane
    #:sm53-pc #:sm53-npc #:sm53-exc #:+exc-none+ #:+exc-illegal+ #:+exc-crs+ #:+exc-refused+ #:+warp+
    #:sm53-crs-kind #:sm53-crs-target #:sm53-crs-depth #:sm53-done #:sm53-killed #:sm53-code #:sm53-region
    #:sm53-ain #:sm53-aout #:sm53-sv #:sm53-pix #:+attr-words+
    #:+crs-depth+ #:+crs-sync+ #:+crs-brk+ #:+crs-cont+ #:+crs-exit+ #:+crs-call+
    #:sm53-warp #:make-sm53-warp #:sm53-warp-lanes #:sm53-warp-mask #:sm53-warp-pc #:sm53-warp-exc
    #:*sm53-cb* #:*sm53-shared*
    ;; the SM53 encodings (defsm.lisp, gen/enc.lisp)
    #:defsm53enc #:defsm53 #:sm53-encoding #:sm53-encodings
    ;; the SM53 guest role (exec.lisp)
    #:sm53-execute #:sm53-decode #:sm53-lane-step #:sm53-warp-step #:sm53-warp-start #:sm53-warp-run
    ;; the SM53 assembler (asm.lisp)
    #:sm53-assemble #:sm53-program #:sm53-disassemble #:+sm53-sched-word+
    ;; the GPU host interface (host.lisp)
    #:gpfifo-addr #:gpfifo-size #:gpfifo-sync #:pb-header #:pb-header-method #:pb-header-subchannel
    #:pb-header-count #:pb-header-mode #:+pb-increasing+ #:+pb-non-increasing+ #:+pb-inline+ #:+pb-increase-once+
    #:+subchannels+ #:+class-3d+ #:+class-compute+ #:+class-i2m+ #:+class-2d+ #:+class-dma+ #:+puller-methods+
    #:+p-bind-object+ #:+p-semaphore-a+ #:+p-semaphore-b+ #:+p-semaphore-c+ #:+p-semaphore-d+
    #:+p-syncpoint-a+ #:+p-syncpoint-b+ #:+sem-acquire-equal+ #:+sem-release+ #:+sem-acquire-gequal+
    ;; the GPU model and class tables (model/<name>.lisp, host.lisp, defmx.lisp)
    #:mx-model-case #:mx-model-has #:mx-model-value #:mxr #:mxf #:mxw #:mxv #:mxq-word #:mxq-with #:mxqv
    ;; the GPU's address space (mmu.lisp)
    #:+gmmu-va-bits+ #:+gmmu-page+ #:+gmmu-kind-pitch+ #:+gmmu-pool+ #:+gmmu-views+ #:+gmmu-cover+ #:gmmu-reset
    #:gmmu-map #:gmmu-unmap #:gmmu-set-kind #:gmmu-translate #:gmmu-kind #:gmmu-set-big-page #:gmmu
    #:gm20b-gmmu-64k #:gm20b-gmmu-128k #:gm20b-pde #:gm20b-pte
    ;; the syncpoints and the channels' numbers (syncpt.lisp, puller.lisp)
    #:+syncpt-ids+ #:+syncpt-first+ #:+channels+ #:+no-syncpt+ #:maxwell-syncpt-read #:maxwell-syncpt-max
    #:maxwell-syncpt-reached-p #:maxwell-syncpt-incr #:maxwell-syncpt-promise
    #:maxwell-syncpt-alloc #:maxwell-syncpt-free #:maxwell-syncpt-gva #:maxwell-syncpt-set-gva
    #:maxwell-channel-open #:maxwell-channel-share
    #:+jobs+ #:+job-entries+ #:maxwell-reset #:maxwell-submit-begin
    #:maxwell-submit-entry #:maxwell-run #:maxwell-channel-close #:maxwell-method
    #:*maxwell-ticks* #:*mx-methods* #:*mx-unrun* #:*mx-jobs* #:*mx-unmapped* #:*mx-timeouts*
    #:*mx-skipped* #:*mx-words* #:*mx-njobs*
    #:mx-parked #:mx-sub-class #:mx-puller #:mx-read8 #:mx-write8 #:mx-read32 #:mx-write32
    #:mx-wrote #:mx-before-read #:mx-flush-targets
    #:mx-query-zpass-p #:mx-query-zpass #:mx-query-zpass-clear
    ;; the engines' register files and their state (regs.lisp)
    #:+m3d-regs+ #:+m3d-shadow-regs+ #:+compute-regs+ #:+i2m-regs+ #:+twod-regs+ #:+dma-regs+ #:+mme-code-words+
    #:+mme-starts+ #:+mme-params+ #:mx-r3d #:mx-rcomp #:mx-ri2m #:mx-r2d #:mx-rdma #:mx-r3d-shadow #:mx-mme-code
    #:mx-mme-start #:mx-engines-reset #:mx-3d-reset #:*mx-past* #:*mx-noclass* #:*mx-refused*
    ;; the block linear layout (gob.lisp)
    #:mx-bl-offset #:mx-bl-size
    ;; the engines (m3d.lisp, compute.lisp, upload.lisp, dma.lisp, dispatch.lisp)
    #:mx-3d-method #:mx-compute-method #:mx-i2m-method #:mx-2d-method #:mx-dma-method #:mx-i2m-launch
    #:mx-i2m-data #:*mx-macros* #:*mx-dma-copies*
    ;; the display's show of a colour target, which a consumer defines again (draw.lisp)
    #:mx-show #:mx-show-buffer
    ;; the shader program header (sph.lisp, gen/sph.lisp)
    #:mxs #:mxsv #:+sph-words+ #:+sph-type-vtg+ #:+sph-type-ps+ #:mx-sph-input #:mx-sph-output #:mx-sph-dual
    #:+sph4-words+ #:mx-sph4-input #:mx-sph4-output))
