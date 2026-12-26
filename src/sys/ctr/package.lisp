;;;; package.lisp - the SYS.CTR package: the Nintendo 3DS machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 3DS (src/sys/ctr/README.md): the application's memory map and the
;;;; physical addresses behind it (params.lisp, mem.lisp), the loader of its
;;;; containers (loader/: CIA, NCSD, NCCH, ExeFS, BLZ, RomFS, SMDH, 3DSX), the
;;;; ARM11's run loop with the hooks the HLE fills (cpu.lisp: an SVC, a time
;;;; slice, a vblank), and the PICA200's side (gpu.lisp, gpulcd.lisp,
;;;; gpuvk.lisp). Horizon's kernel and its services (src/sys/ctr/kernel,
;;;; ipc, service: package SYS.CTR.HLE) are an HLE area of their own; nothing
;;;; here depends on it.

(defpackage :sys.ctr
  (:use :cl :core :lib :isa.a32)
  (:export
    ;; the memory map and the clock (params.lisp)
    #:+code-base+ #:+heap-base+ #:+heap-end+ #:+stack-top+ #:+shared-base+ #:+shared-end+ #:+linear-old+
    #:+linear-new+ #:+vram-base+ #:+vram-size+ #:+vram-phys+ #:+dspram-base+ #:+dspram-size+ #:+config-page+
    #:+shared-page+ #:+tls-base+ #:+tls-slot+ #:+max-threads+ #:+fcram-phys+ #:+fcram-size+ #:+cpu-hz+
    #:+frame-ticks+ #:+page+
    ;; memory (mem.lisp)
    #:+ms-free+ #:+ms-io+ #:+ms-static+ #:+ms-code+ #:+ms-private+ #:+ms-shared+ #:+ms-continuous+
    #:+ms-aliased+ #:+ms-alias+ #:+ms-locked+ #:+perm-r+ #:+perm-w+ #:+perm-x+
    #:ctr-map #:ctr-unmap #:ctr-protect #:ctr-page-state #:ctr-page-perm #:ctr-range-free-p #:ctr-range-mapped-p
    #:ctr-paddr->vaddr #:ctr-vaddr->paddr #:fc-alloc #:fc-alloc-linear #:fc-alloc-sys #:fc-free
    #:fc-used #:mem-reset #:mem-set-mode #:*linear-base* #:*app-size* #:*sys-size* #:*base-size*
    #:fc-linear #:linear-p #:mem-set-linear #:fc-show #:mem-realias #:ctr-mirror #:ctr-unmirror #:ctr-alias-map
    #:ctr-alias-unmap #:heap-private-p #:+mm-ok+ #:+mm-bad-address+ #:+mm-bad-state+ #:+mm-full+ #:+mm-no-pair+ #:view-add
    #:view-find #:view-free-p #:*view-va* #:*view-size* #:*view-key* #:+views+
    #:rd8 #:rd16 #:rd32 #:rd64 #:wr8 #:wr16 #:wr32 #:wr64
    ;; the loaded program (loader/)
    #:ctr-load-image #:ctr-boot #:*title-id* #:*code-name* #:*seg-addr* #:*seg-pages* #:*seg-size* #:*bss-size*
    #:*stack-size* #:*main-prio* #:romfs-read #:romfs-size #:*image-kind* #:*title-ea*
    #:*title-len* #:*kernel-version* #:*system-mode* #:shared-time #:*has-update* #:keys-options #:host-ctr-keys-path
    #:*ref-ctr-keys-path* #:*v-key* #:*v-tkey* #:*ck-gen* #:*ck-t* #:*sc-y* #:*sc-out* #:*dc-key* #:*dlc-tkey*
    #:*dlc-title* #:*dlc-count* #:*dlc-version* #:*dlc-type* #:*dc-index* #:*dc-type* #:*dc-id* #:*dc-size*
    #:*dc-present* #:dlc-find #:dlc-romfs-size #:dlc-romfs-read
    ;; the CPU (cpu.lisp)
    #:*cpu* #:*cpu-insns* #:*ticks* #:*cpu-stopped* #:*cpu-faulted* #:*cpu-idle* #:*exit-code* #:*vblanks*
    #:*next-vblank* #:*svc-count* #:+cpu-go+ #:+cpu-stop+ #:+cpu-idle+ #:cpu-run #:ctr-start #:cpu-stop #:cpu-code-changed
    #:say-trail #:say-regs #:ctr-svc #:hle-tick #:*event-at* #:gr #:hle-boot #:hle-vblank #:hle-say-summary
    #:cpu-set-tpidruro
    ;; LLE hooks (sys/ctr/lle defines them again when XSPE_MODE=lle)
    #:*lle-active* #:ctr-lle-boot #:ctr-lle-load-nand #:ctr-lle-load-sd #:ctr-lle-load-otp
    #:ctr-lle-run #:ctr-lle-peek #:ctr-lle-summary
    ;; the PICA200's functions (gpu.lisp, gpulcd.lisp)
    #:ctr-gpu-io-read32 #:ctr-gpu-io-write32 #:ctr-gpu-reset #:ctr-gx-run #:ctr-gx-run-for #:ctr-gx-take-irq #:ctr-lcd-set-fb #:ctr-gpu-vblank
    #:ctr-gpu-take-irq #:gpu-say-summary #:ctr-gx-thread-start #:ctr-gx-sync #:ctr-gx-stream-reset #:ctr-gx-reset-state
    #:*ctr-gx-apart* #:*ctr-gx-thread*
    ;; the Y2R engine (y2r.lisp)
    #:*y2r-in* #:*y2r-out* #:*y2r-rotation* #:*y2r-block* #:*y2r-width* #:*y2r-lines* #:*y2r-alpha* #:*y2r-coef*
    #:*y2r-addr* #:*y2r-unit* #:*y2r-gap* #:*y2r-span* #:*y2r-conversions* #:y2r-standard #:y2r-check #:y2r-convert))
