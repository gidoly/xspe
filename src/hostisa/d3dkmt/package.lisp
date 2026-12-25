;;;; package.lisp - HOSTISA.D3DKMT and HOSTISA.D3DKMT.NV: host-only Windows WDDM D3DKMT interfaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :hostisa.d3dkmt
  (:use :cl :core)
  (:export
    #:*d3dkmt-structs* #:*d3dkmt-constants* #:d3dkmt-const #:d3dkmt-const-value
    #:d3dkmt-sizeof #:d3dkmt-off #:d3dkmt-put #:d3dkmt-get
    #:*d3dkmt-ref-mode* #:*d3dkmt-ref-vendor* #:*d3dkmt-ref-device* #:*d3dkmt-ref-subsys*
    #:*d3dkmt-ref-rev* #:*d3dkmt-ref-qai-fn* #:*d3dkmt-ref-escape-fn*
    #:*d3dkmt-ref-fences* #:*d3dkmt-ref-sysmems* #:*d3dkmt-ref-gpu-maps*
    #:*d3dkmt-ref-hwqs* #:*d3dkmt-ref-submissions* #:*d3dkmt-ref-submit-hwq-fn*
    #:d3dkmt-ref-get #:d3dkmt-ref-set #:d3dkmt-ref-set-ascii #:*d3dkmt-ref-status*
    #:d3dkmt-ref-fence-entry
    #:d3dkmt-ref-gpu-read-u32 #:d3dkmt-ref-gpu-write-u32
    #:d3dkmt-ref-gpu-read-u64 #:d3dkmt-ref-gpu-write-u64
    #:d3dkmt-adapter #:make-d3dkmt-adapter
    #:d3da-hadapter #:d3da-hdevice #:d3da-vendor #:d3da-device #:d3da-subsys #:d3da-rev
    #:d3da-bustype #:d3da-luid-lo #:d3da-luid-hi
    #:d3dkmt-open-vendor #:d3dkmt-close #:d3dkmt-query-adapter-info
    #:d3dkmt-escape-on #:d3dkmt-escape
    #:d3dkmt-create-context-virtual #:d3dkmt-create-context-virtual-hint #:d3dkmt-destroy-context
    #:d3dkmt-create-hw-queue #:d3dkmt-destroy-hw-queue
    #:d3dkmt-create-paging-queue #:d3dkmt-destroy-paging-queue
    #:d3dkmt-create-monitored-fence #:d3dkmt-destroy-sync-object
    #:d3dkmt-signal-from-cpu #:d3dkmt-wait-from-cpu #:d3dkmt-wait-from-cpu-timeout
    #:d3dkmt-signal-from-gpu #:d3dkmt-wait-from-gpu
    #:d3dkmt-reserve-gpu-va #:d3dkmt-map-gpu-va #:d3dkmt-free-gpu-va
    #:d3dkmt-create-alloc-sysmem #:d3dkmt-create-alloc2-pdd #:d3dkmt-destroy-alloc-sysmem
    #:d3dkmt-lock2 #:d3dkmt-unlock2 #:d3dkmt-make-resident #:d3dkmt-evict
    #:d3dkmt-submit-command #:d3dkmt-submit-command-to-hw-queue
    #:d3dkmt-wait-vblank #:d3dkmt-get-scanline
    #:host-d3dkmt-arg-clear #:host-d3dkmt-arg-set8 #:host-d3dkmt-arg-set16
    #:host-d3dkmt-arg-set32 #:host-d3dkmt-arg-set64
    #:host-d3dkmt-arg-get8 #:host-d3dkmt-arg-get16 #:host-d3dkmt-arg-get32 #:host-d3dkmt-arg-get64
    #:host-d3dkmt-arg-addr #:host-d3dkmt-arg-is #:host-d3dkmt-say-arg
    #:host-d3dkmt-open #:host-d3dkmt-close
    #:host-d3dkmt-adapter-luid-lo #:host-d3dkmt-adapter-luid-hi
    #:host-d3dkmt-adapter-vendor #:host-d3dkmt-adapter-device
    #:host-d3dkmt-adapter-subsys #:host-d3dkmt-adapter-rev #:host-d3dkmt-adapter-bustype
    #:host-d3dkmt-query-adapter-info #:host-d3dkmt-create-device #:host-d3dkmt-destroy-device
    #:host-d3dkmt-escape
    #:host-d3dkmt-create-context-virtual #:host-d3dkmt-create-context-virtual-hint #:host-d3dkmt-destroy-context
    #:host-d3dkmt-create-hw-queue #:host-d3dkmt-destroy-hw-queue
    #:host-d3dkmt-create-paging-queue #:host-d3dkmt-destroy-paging-queue
    #:host-d3dkmt-create-monitored-fence #:host-d3dkmt-destroy-sync-object
    #:host-d3dkmt-signal-from-cpu #:host-d3dkmt-wait-from-cpu #:host-d3dkmt-wait-from-cpu-timeout
    #:host-d3dkmt-signal-from-gpu #:host-d3dkmt-wait-from-gpu
    #:host-d3dkmt-reserve-gpu-va #:host-d3dkmt-map-gpu-va #:host-d3dkmt-free-gpu-va
    #:host-d3dkmt-create-alloc-sysmem #:host-d3dkmt-create-alloc2-pdd #:host-d3dkmt-destroy-alloc-sysmem
    #:host-d3dkmt-lock2 #:host-d3dkmt-unlock2 #:host-d3dkmt-make-resident #:host-d3dkmt-evict
    #:host-d3dkmt-read-u64 #:host-d3dkmt-read-u32 #:host-d3dkmt-write-u32
    #:host-d3dkmt-read-mem #:host-d3dkmt-write-mem
    #:host-d3dkmt-copy-from-guest #:host-d3dkmt-copy-to-guest #:host-d3dkmt-current-pid
    #:host-d3dkmt-submit-command #:host-d3dkmt-submit-command-to-hw-queue
    #:host-d3dkmt-wait-vblank #:host-d3dkmt-get-scanline
    #:host-d3dkmt-last-status #:host-d3dkmt-last-error #:host-d3dkmt-last-bytes
    #:host-d3dkmt-now-ns))

(defpackage :hostisa.d3dkmt.nv
  (:use :cl :core :hostisa.d3dkmt)
  (:export
    #:*d3dkmt-nv-structs* #:*d3dkmt-nv-constants* #:d3dkmt-nv-const #:d3dkmt-nv-const-value
    #:d3dkmt-nv-sizeof #:d3dkmt-nv-off #:d3dkmt-nv-put #:d3dkmt-nv-get
    #:*d3dkmt-nv-ref-device* #:*d3dkmt-nv-ref-arch* #:d3dkmt-nv-ref-enable
    #:d3dkmt-nv #:make-d3dkmt-nv #:d3dnv-adapter
    #:d3dnv-hadapter #:d3dnv-hdevice #:d3dnv-vendor #:d3dnv-device
    #:d3dnv-rev #:d3dnv-luid-lo #:d3dnv-luid-hi
    #:d3dnv-arch-id #:d3dnv-impl-id #:d3dnv-sm #:d3dnv-drv-ver
    #:d3dnv-total-vram-kb #:d3dnv-free-vram-kb #:d3dnv-temp-c #:d3dnv-power-mw #:d3dnv-rm-client
    #:d3dkmt-nv-arch-sm-code #:d3dkmt-nv-say-sm
    #:d3dkmt-nv-open #:d3dkmt-nv-close #:d3dkmt-nv-esc-init #:d3dkmt-nv-escape-on #:d3dkmt-nv-escape
    #:d3dkmt-nv-query-umdriverprivate #:d3dkmt-nv-query-adapter-info-kmd
    #:d3dkmt-nv-query-vram #:d3dkmt-nv-query-telemetry
    #:d3dkmt-nv-rm-alloc-root #:d3dkmt-nv-rm-control-inline #:d3dkmt-nv-rm-free
    #:d3dkmt-nv-rm-alloc-inline #:d3dkmt-nv-rm-alloc-device #:d3dkmt-nv-rm-alloc-subdevice
    #:d3dkmt-nv-rm-alloc-vaspace #:d3dkmt-nv-rm-get-arch-info #:d3dkmt-nv-rm-bind-context-dma
    #:d3dkmt-nv-gpfifo-encode #:d3dkmt-nv-pb-header
    #:d3dkmt-nv-pb-emit-sem-release #:d3dkmt-nv-pb-emit-sem-execute #:d3dkmt-nv-pb-emit-i2m
    #:d3dkmt-nv-arg-set-bits
    #:d3dkmt-nv-qmd3-init #:d3dkmt-nv-qmd3-set-cbuf
    #:d3dkmt-nv-qmd3-set-release #:d3dkmt-nv-qmd3-set-release0 #:d3dkmt-nv-qmd3-set-release1
    #:d3dkmt-nv-qmd3-set-shared #:d3dkmt-nv-qmd3-set-dependent #:d3dkmt-nv-qmd3-set-dependence-counter
    #:d3dkmt-nv-pb-emit-compute-init #:d3dkmt-nv-pb-emit-qmd-launch
    #:d3dkmt-nv-sm89-set-guard
    #:d3dkmt-nv-sm89-emit-s2r #:d3dkmt-nv-sm89-emit-mov-cr #:d3dkmt-nv-sm89-emit-mov-ir
    #:d3dkmt-nv-sm89-emit-iadd3-rr #:d3dkmt-nv-sm89-emit-imad-rr
    #:d3dkmt-nv-sm89-emit-sel-rr #:d3dkmt-nv-sm89-emit-imnmx-rr #:d3dkmt-nv-sm89-emit-prmt-rr
    #:d3dkmt-nv-sm89-emit-fadd-rr #:d3dkmt-nv-sm89-emit-fmul-rr #:d3dkmt-nv-sm89-emit-ffma-rr
    #:d3dkmt-nv-sm89-emit-f2i-rr #:d3dkmt-nv-sm89-emit-i2f-rr
    #:d3dkmt-nv-sm89-emit-isetp-ir #:d3dkmt-nv-sm89-emit-isetp-rr #:d3dkmt-nv-sm89-emit-bra
    #:d3dkmt-nv-sm89-emit-shf-ir #:d3dkmt-nv-sm89-emit-shf-rr
    #:d3dkmt-nv-sm89-emit-lop3-rr #:d3dkmt-nv-sm89-emit-shfl-ii
    #:d3dkmt-nv-sm89-emit-ldg #:d3dkmt-nv-sm89-emit-stg
    #:d3dkmt-nv-sm89-emit-lds #:d3dkmt-nv-sm89-emit-sts
    #:d3dkmt-nv-sm89-emit-atomg-nou #:d3dkmt-nv-sm89-emit-red
    #:d3dkmt-nv-sm89-emit-bar #:d3dkmt-nv-sm89-emit-exit
    #:d3dkmt-nv-sm89-build-add-tid-kernel #:d3dkmt-nv-sm89-build-warp-shfl-bfly-kernel
    #:d3dkmt-nv-sm89-build-grid-atomg-kernel
    #:d3dkmt-nv-sm89-build-shfl-xor-kernel #:d3dkmt-nv-sm89-build-ldg-add-kernel
    #:d3dkmt-nv-sm89-build-fill-kernel
    #:d3dkmt-nv-sm89-build-blit-kernel #:d3dkmt-nv-sm89-build-tri-kernel
    #:d3dkmt-nv-exec #:make-d3dkmt-nv-exec
    #:d3dkmt-nv-buf #:make-d3dkmt-nv-buf
    #:d3dnvb-halloc #:d3dnvb-cpu-va #:d3dnvb-gpu-va #:d3dnvb-bytes #:d3dnvb-resident
    #:d3dkmt-nv-buf-open #:d3dkmt-nv-buf-close
    #:d3dkmt-nv-buf-write-u32 #:d3dkmt-nv-buf-read-u32
    #:d3dkmt-nv-exec-wait-current
    #:d3dnvx-hpaging-queue #:d3dnvx-hpaging-sync #:d3dnvx-hfence
    #:d3dnvx-fence-cpu-va #:d3dnvx-fence-gpu-va
    #:d3dnvx-hring-alloc #:d3dnvx-ring-cpu-va #:d3dnvx-ring-gpu-va #:d3dnvx-ring-bytes #:d3dnvx-ring-put
    #:d3dnvx-hcmd-alloc #:d3dnvx-cmd-cpu-va #:d3dnvx-cmd-gpu-va #:d3dnvx-cmd-bytes
    #:d3dnvx-hcontext #:d3dnvx-hhw-queue #:d3dnvx-hhw-fence
    #:d3dnvx-hw-fence-cpu-va #:d3dnvx-hw-fence-gpu-va #:d3dnvx-progress-id
    #:d3dkmt-nv-exec-open #:d3dkmt-nv-exec-close #:d3dkmt-nv-exec-write-nop
    #:d3dkmt-nv-exec-submit-hwq #:d3dkmt-nv-exec-submit-pb
    #:d3dkmt-nv-exec-wait-hw-fence #:d3dkmt-nv-exec-sync-fence
    #:host-d3dkmt-nv-admin-open #:host-d3dkmt-nv-admin-close #:host-d3dkmt-nv-admin-ioctl))
