;;;; package.lisp - HOSTISA.NVRM: OS-independent NVIDIA RM ABI, QMD v2.01/v2.03/v3.00 and Linux /dev/nvidia* interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :hostisa.nvrm
  (:use :cl :core)
  (:export
    ;; Shared RM and Linux wire struct/constant registries and accessors
    #:*nvrm-rm-structs* #:*nvrm-linux-structs*
    #:*nvrm-constants* #:*nvrm-linux-constants*
    #:nvrm-const #:nvrm-const-value
    #:nvrm-linux-const #:nvrm-linux-const-value
    #:nvrm-sizeof #:nvrm-off #:nvrm-put #:nvrm-get
    ;; Architecture, SM, compute class and SPA/SASS helpers
    #:nvrm-arch-sm-code #:nvrm-compute-class-for-sm #:nvrm-usermode-class-for-sm
    ;; The SM table (rm.lisp): the SMs xspe drives, their classes and QMD versions
    #:*nvrm-sms* #:defnvrm-sm #:nvrm-sm-select #:nvrm-class-select #:nvrm-say-supported-sms
    #:nvrm-3d-class-for-sm #:nvrm-channel-class-for-sm #:nvrm-qmd-major-for-class #:nvrm-smem-max-kib-for-class
    #:nvrm-qmd3-sass-version #:nvrm-sass-version-for-sm #:nvrm-spa-version-for-class
    #:nvrm-qmd3-round-gpr-count #:nvrm-say-sm
    ;; The 3D class (cls3d.lisp): methods and words by the names of its tables
    #:nvrm-3d-method #:nvrm-3d-word #:nvrm-3d-color-format
    #:nvrm-3d-b197-method #:nvrm-3d-b197-word #:nvrm-3d-b197-emit-body #:nvrm-3d-b197-rt-emit
    #:nvrm-3d-c797-method #:nvrm-3d-c797-word #:nvrm-3d-c797-emit-body
    #:nvrm-3d-state-known-p #:nvrm-3d-state-methods #:nvrm-3d-viewport-methods
    #:define-nvrm-3d-vertex-key #:nvrm-3d-input-refusal #:nvrm-3d-input-methods #:nvrm-3d-c797-input-methods
    #:define-nvrm-3d-color-key #:define-nvrm-3d-depth-key
    #:define-nvrm-3d-texture-key #:nvrm-3d-texture-refusal #:nvrm-3d-texture-head
    #:nvrm-3d-sampler-refusal #:nvrm-3d-sampler-head
    #:nvrm-3d-tex-row-bytes #:nvrm-3d-tex-block-rows #:nvrm-3d-bl-size #:nvrm-3d-bl-offset
    #:nvrm-3d-sph-scalar #:nvrm-3d-sph-word #:nvrm-3d-sph-in #:nvrm-3d-sph-val
    #:nvrm-3d-emit-body #:nvrm-3d-emit-bind-body #:nvrm-3d-emit-release-body
    #:nvrm-3d-emit-clear-body #:nvrm-3d-emit-zt-clear-body
    #:nvrm-3d-emit-wfi-body #:nvrm-3d-emit-so-buffer-body #:nvrm-3d-emit-so-control-body #:nvrm-3d-emit-so-report-body
    #:nvrm-arg-pb-emit-3d-bind #:nvrm-arg-pb-emit-3d-release #:nvrm-arg-pb-emit-3d-clear
    ;; GPFIFO and pushbuffer encoders
    #:+nvrm-nvc56f-non-stall-intr+
    #:nvrm-gpfifo-encode #:nvrm-pb-header
    #:nvrm-set-bits-body
    #:nvrm-pb-emit-sem-release-body #:nvrm-pb-emit-sem-execute-body #:nvrm-pb-emit-non-stall-intr-body #:nvrm-pb-emit-i2m-body
    #:nvrm-pb-emit-sem-release #:nvrm-pb-emit-non-stall-intr #:nvrm-pb-emit-i2m
    ;; Declared QMD layouts (qmd.lisp), QMD v2.01 (Pascal 0xC0C0/0xC1C0, qmd1.lisp) and v2.03 (Turing, qmd2.lisp)
    #:*nvrm-qmd-layouts* #:defnvrm-qmd #:nvrm-qmd-put #:nvrm-qmd-sm-config
    #:nvrm-qmd-init-common-body #:nvrm-qmd-set-cbuf-layout-body
    #:nvrm-qmd1-init-body #:nvrm-qmd1-set-cbuf-body #:nvrm-qmd1-set-release-body #:nvrm-qmd1-set-shared-body
    #:nvrm-pb-emit-program-region-body #:nvrm-pb-emit-program-region
    #:nvrm-qmd2-init-body #:nvrm-qmd2-set-cbuf-body #:nvrm-qmd2-set-release-body #:nvrm-qmd2-set-shared-body
    #:nvrm-qmd-init-class-body #:nvrm-qmd-set-cbuf-class-body #:nvrm-qmd-set-release-class-body
    #:nvrm-qmd-set-shared-class-body #:nvrm-pb-emit-qmd-launch-class-body
    #:nvrm-qmd-init #:nvrm-qmd-set-cbuf #:nvrm-qmd-set-release #:nvrm-qmd-set-shared
    #:nvrm-pb-emit-qmd-launch-class
    ;; QMD 05_00 (Blackwell, qmd5.lisp)
    #:nvrm-qmd5-init-body #:nvrm-qmd5-set-release-body #:nvrm-qmd5-set-cbuf-body #:nvrm-qmd5-set-shared-body #:nvrm-pb-emit-compute-init-class-body
    #:nvrm-pb-emit-sem-release-class-body
    ;; QMD v3.00 builders (Ampere 0xC7C0 sm86 and Ada 0xC9C0 sm89)
    #:nvrm-words-set-bits #:nvrm-words-get-bits
    #:nvrm-qmd3-init-body #:nvrm-qmd3-set-cbuf-body #:nvrm-qmd3-set-release-body
    #:nvrm-qmd3-set-shared-body #:nvrm-qmd3-set-dependent-body
    #:nvrm-qmd3-set-dependence-counter-body #:nvrm-qmd3-set-sm-disable-ext-body
    #:nvrm-pb-emit-compute-init-body #:nvrm-pb-emit-compute-bind-body #:nvrm-pb-emit-qmd-launch-body
    #:nvrm-qmd3-init #:nvrm-qmd3-set-cbuf #:nvrm-qmd3-set-release
    #:nvrm-qmd3-set-release0 #:nvrm-qmd3-set-release1
    #:nvrm-qmd3-set-shared #:nvrm-qmd3-set-dependent
    #:nvrm-qmd3-set-dependence-counter #:nvrm-qmd3-set-sm-disable-ext
    #:nvrm-pb-emit-compute-init #:nvrm-pb-emit-compute-bind #:nvrm-pb-emit-qmd-launch
    ;; Shared SM75/SM86/SM89 SASS emitters, compute kernels and evaluated ref simulator (kernels.lisp)
    #:define-nvrm-sm89-builders #:*nvrm-sass-sm* #:nvrm-sass-strong-sys #:nvrm-sass-sm89-op-runs-p
    #:nvrm-ref-read-bits #:nvrm-ref-write-bits
    #:nvrm-ref-exec-sm89-cta #:nvrm-ref-exec-qmd3
    #:nvrm-arg-sm89-set-bits #:nvrm-arg-sm89-clear-insn #:nvrm-arg-sm89-set-sched #:nvrm-arg-sm89-set-guard
    #:nvrm-arg-sm89-emit-s2r #:nvrm-arg-sm89-emit-mov-cr #:nvrm-arg-sm89-emit-mov-ir
    #:nvrm-arg-sm89-emit-iadd3-rr #:nvrm-arg-sm89-emit-imad-rr
    #:nvrm-arg-sm89-emit-sel-rr #:nvrm-arg-sm89-emit-imnmx-rr #:nvrm-arg-sm89-emit-prmt-rr
    #:nvrm-arg-sm89-emit-fadd-rr #:nvrm-arg-sm89-emit-fmul-rr #:nvrm-arg-sm89-emit-ffma-rr
    #:nvrm-arg-sm89-emit-f2i-rr #:nvrm-arg-sm89-emit-i2f-rr
    #:nvrm-arg-sm89-emit-isetp-ir #:nvrm-arg-sm89-emit-isetp-rr #:nvrm-arg-sm89-emit-bra
    #:nvrm-arg-sm89-emit-shf-ir #:nvrm-arg-sm89-emit-shf-rr
    #:nvrm-arg-sm89-emit-lop3-rr #:nvrm-arg-sm89-emit-shfl-ii
    #:nvrm-arg-sm89-emit-ldg #:nvrm-arg-sm89-emit-stg
    #:nvrm-arg-sm89-emit-lds #:nvrm-arg-sm89-emit-sts
    #:nvrm-arg-sm89-emit-atomg-nou #:nvrm-arg-sm89-emit-red
    #:nvrm-arg-sm89-emit-bar #:nvrm-arg-sm89-emit-exit
    #:nvrm-arg-sm89-build-add-tid-kernel #:nvrm-arg-sm89-build-warp-shfl-bfly-kernel
    #:nvrm-arg-sm89-build-grid-atomg-kernel
    #:nvrm-arg-sm89-build-shfl-xor-kernel #:nvrm-arg-sm89-build-ldg-add-kernel
    #:nvrm-arg-sm89-build-fill-kernel
    #:nvrm-arg-sm89-build-blit-kernel #:nvrm-arg-sm89-build-tri-kernel
    ;; Pascal (SM60/SM61) compute kernels (gen/sm61k.lisp) and the reference GPU's QMD v2.01 launch (qmd1.lisp)
    #:defnvrm-sm61k #:define-nvrm-sm61-kernels #:*nvrm-ref-sm61-grid* #:nvrm-ref-release-qmd1 #:nvrm-ref-exec-qmd1
    #:nvrm-arg-sm61-build-add-tid-kernel #:nvrm-arg-sm61-build-ldg-add-kernel
    #:nvrm-arg-sm61-build-shfl-xor-kernel #:nvrm-arg-sm61-build-warp-shfl-bfly-kernel
    #:nvrm-arg-sm61-build-grid-atomg-kernel #:nvrm-arg-sm61-build-fill-kernel
    #:nvrm-arg-sm61-build-blit-kernel #:nvrm-arg-sm61-build-tri-kernel
    #:nvrm-arg-sm61-build-idp4a-kernel
    ;; Linux /dev/nvidia* reference kernel state and defhosts
    #:*nvrm-ref-mode* #:*nvrm-ref-vendor* #:*nvrm-ref-device*
    #:*nvrm-ref-arch* #:*nvrm-ref-impl* #:*nvrm-ref-rev* #:*nvrm-ref-subrev*
    #:*nvrm-ref-version* #:*nvrm-ref-gpu-id* #:*nvrm-ref-fb-size*
    #:*nvrm-ref-objects* #:nvrm-ref-enable
    #:host-nvrm-open #:host-nvrm-close #:host-nvrm-ioctl
    #:host-nvrm-arg-clear #:host-nvrm-arg-set8 #:host-nvrm-arg-set16
    #:host-nvrm-arg-set32 #:host-nvrm-arg-set64
    #:host-nvrm-arg-get8 #:host-nvrm-arg-get16 #:host-nvrm-arg-get32 #:host-nvrm-arg-get64
    #:host-nvrm-arg-addr #:host-nvrm-arg-is #:host-nvrm-say-arg
    #:host-nvrm-map #:host-nvrm-unmap
    #:host-nvrm-map-write32 #:host-nvrm-map-write64
    #:host-nvrm-map-read32 #:host-nvrm-map-read64
    #:host-nvrm-map-write-arg #:host-nvrm-map-read-arg #:host-nvrm-map-zero
    #:host-nvrm-map-from-guest #:host-nvrm-map-to-guest
    #:host-nvrm-fence
    #:host-nvrm-errno #:host-nvrm-say-errno #:host-nvrm-now-ns
    ;; Linux /dev/nvidia* client state and operations
    #:nvrm-linux #:make-nvrm-linux
    #:nvrml-ctl-fd #:nvrml-dev-fd #:nvrml-minor
    #:nvrml-pci-domain #:nvrml-pci-bus #:nvrml-pci-slot #:nvrml-pci-func
    #:nvrml-vendor-id #:nvrml-device-id #:nvrml-gpu-id #:nvrml-fb-size #:nvrml-vram-kib #:nvrml-ver-reply
    #:nvrml-rm-client #:nvrml-hdevice #:nvrml-hsubdevice
    #:nvrml-arch-id #:nvrml-impl-id #:nvrml-rev-id #:nvrml-subrev-id
    #:nvrml-sm #:nvrml-compute-class
    #:nvrm-linux-open-ctl #:nvrm-linux-check-version #:nvrm-linux-query-card-info
    #:nvrm-linux-open-dev #:nvrm-linux-open #:nvrm-linux-close
    #:nvrm-linux-rm-alloc #:nvrm-linux-rm-alloc-root #:nvrm-linux-rm-alloc-device
    #:nvrm-linux-rm-alloc-subdevice #:nvrm-linux-rm-alloc-vaspace
    #:nvrm-linux-rm-control #:nvrm-linux-rm-get-attached-ids
    #:nvrm-linux-rm-get-arch-info #:nvrm-linux-rm-get-vram #:nvrm-linux-rm-free
    ;; Linux /dev/nvidia* memory, channel, doorbell and QMD execution (the compute class's version)
    #:nvrm-arg-qmd-init #:nvrm-arg-qmd-set-cbuf #:nvrm-arg-qmd-set-release
    #:nvrm-arg-qmd-set-shared #:nvrm-arg-pb-emit-compute-bind
    #:nvrm-arg-pb-emit-compute-init #:nvrm-arg-pb-emit-qmd-launch
    #:nvrm-arg-pb-emit-program-region #:nvrm-arg-pb-emit-sem-release
    #:nvrm-linux-rm-alloc-vram #:nvrm-linux-rm-alloc-sysmem #:nvrm-linux-rm-alloc-virt-range
    #:nvrm-linux-rm-map-memory #:nvrm-linux-rm-unmap-memory
    #:nvrm-linux-rm-map-memory-dma #:nvrm-linux-rm-unmap-memory-dma
    #:nvrm-linux-rm-alloc-channel-group #:nvrm-linux-rm-alloc-ctxshare
    #:nvrm-linux-rm-alloc-channel #:nvrm-linux-rm-alloc-compute #:nvrm-linux-rm-alloc-3d
    #:nvrm-linux-rm-schedule-group #:nvrm-linux-rm-get-work-submit-token
    #:nvrm-linux-rm-alloc-usermode
    #:nvrm-linux-exec #:make-nvrm-linux-exec
    #:nvrmx-hvaspace #:nvrmx-hvirt #:nvrmx-huserd #:nvrmx-hbuf
    #:nvrmx-htsg #:nvrmx-hctxshare #:nvrmx-hchannel #:nvrmx-hcompute #:nvrmx-husermode
    #:nvrmx-h3d #:nvrmx-class-3d #:nvrmx-step-3d #:nvrmx-err-3d
    #:nvrmx-userd-fd #:nvrmx-userd-map #:nvrmx-userd-lin
    #:nvrmx-buf-fd #:nvrmx-buf-map #:nvrmx-buf-lin #:nvrmx-buf-gpu-va #:nvrmx-buf-bytes
    #:nvrmx-um-fd #:nvrmx-um-map #:nvrmx-um-lin
    #:nvrmx-gp-entries #:nvrmx-gp-put #:nvrmx-cmd-base #:nvrmx-cmd-bytes
    #:nvrmx-sem-off #:nvrmx-compute-class #:nvrmx-usermode-class #:nvrmx-work-token
    #:nvrmx-fail-step #:nvrmx-last-err #:nvrmx-free-err
    #:nvrm-linux-exec-open #:nvrm-linux-exec-submit-pb
    #:nvrm-linux-exec-wait-u32 #:nvrm-linux-exec-wait-sem
    #:nvrm-linux-exec-stop #:nvrm-linux-exec-close
    ;; Video and system memory buffers with GPU addresses, and programs put in one
    #:nvrm-linux-mem #:make-nvrm-linux-mem
    #:nvrmm-hmem #:nvrmm-gpu-va #:nvrmm-bytes #:nvrmm-used #:nvrmm-map
    #:nvrmm-fail-step #:nvrmm-last-err
    #:nvrm-linux-mem-alloc #:nvrm-linux-mem-free #:nvrm-linux-mem-take #:nvrm-linux-prog-put))
