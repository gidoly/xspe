;;;; package.lisp - the SYS.XBOX package: the original Xbox machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Xbox (src/sys/xbox/README.md): the memory map and RAM's pages
;;;; (params.lisp, mem.lisp), the bus with the NV2A (src/isa/nv2a) and the
;;;; APU's registers (bus.lisp), the XBE loader (xbe.lisp), the CPU's run loop with the
;;;; hooks the kernel fills (cpu.lisp). The kernel's exports (xboxkrnl.exe,
;;;; src/sys/xbox/kernel: package SYS.XBOX.KERNEL) are a service area of
;;;; their own; nothing here depends on it.

(defpackage :sys.xbox
  (:use :cl :core :lib :isa.i386)
  (:export
    ;; the memory map and the clock (params.lisp)
    #:+page+ #:+ram-size+ #:+ram-pages+ #:+ram-mirror+ #:+phys-mask+ #:+nv2a-base+ #:+nv2a-size+ #:+apu-base+
    #:+apu-size+ #:+aci-base+ #:+aci-size+ #:+flash-base+ #:+gpu-instance-size+ #:+kernel-size+ #:+kernel-phys+ #:+kernel-base+
    #:+trap-base+ #:+trap-count+ #:+cpu-hz+ #:+frame-ticks+ #:+xbe-base+
    ;; RAM (mem.lisp)
    #:+no-page+ #:+allocs+ #:+al-image+ #:+al-virtual+ #:+al-contig+ #:+al-system+ #:*page-used* #:*al-first*
    #:*al-pages* #:*al-kind* #:*pages-used* #:*al-count* #:rd8 #:rd16 #:rd32 #:rd64 #:wr8 #:wr16 #:wr32 #:wr64
    #:phys-of #:mem-zero #:mem-realias #:mem-reset #:pages-free-p #:phys-alloc #:al-add #:al-find #:al-free
    ;; the bus (bus.lisp)
    #:bus-say-summary #:ports-say-summary #:ports-reset #:*gpu* #:+gpu-irq-level+ #:hle-interrupt #:gpu-line #:gpu-run #:gpu-vblank #:gpu-reset
    #:xbox-nv2a-thread-start #:xbox-nv2a-sync #:xbox-nv2a-discard #:xbox-nv2a-reset-state #:*xbox-nv2a-apart* #:*xbox-nv2a-thread*
    ;; the loader (xbe.lisp)
    #:*xbe-base* #:*xbe-image-size* #:*xbe-entry* #:*xbe-thunk* #:*xbe-stack* #:*xbe-lba* #:*xbe-file-size*
    #:*xbe-sections* #:*xbe-sec-headers* #:*xbe-cert* #:*xbe-title-id* #:*xbe-tls-start* #:*xbe-tls-end*
    #:*xbe-tls-index* #:*xbe-tls-zero* #:*xbe-imports* #:*xbe-debug* #:xbe-load-section #:xbe-load #:xbox-boot
    #:*disc-handle*
    ;; the CPU (cpu.lisp)
    #:+cpu-go+ #:+cpu-stop+ #:+max-threads+ #:+trap-ordinals+ #:*cpus* #:*cur* #:*cpu-insns* #:*ticks*
    #:*cpu-stopped* #:*cpu-faulted* #:*cpu-idle* #:*exit-code* #:*event-at* #:*frame-ticks* #:*next-vblank*
    #:*vblanks* #:*kcalls* #:cpu #:gr #:xbox-export #:xbox-kcall #:hle-tick #:hle-boot #:hle-vblank
    #:hle-say-summary #:say-trail #:say-regs #:cpu-stop #:cpu-run #:xbox-start))
