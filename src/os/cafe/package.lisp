;;;; package.lisp - the OS.CAFE package: Cafe OS, the Wii U's operating system, over one board's hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.cafe
  (:use :cl :core :lib :isa.ppc)
  (:export
    ;; where the call thunks and data import slots are (a board's memory map takes them from here)
    #:+hle-thunk-base+ #:+hle-thunk-size+ #:+hle-data-base+
    ;; the table of calls (svc.lisp)
    #:defsvc-decl #:*svc-decls* #:svc-decl #:svc-decl-by-name #:svc-arg
    #:+cafe-exit+ #:+cafe-os-get-core-id+ #:+cafe-os-get-core-count+ #:+cafe-os-get-time+ #:+cafe-os-get-tick+
    #:+cafe-os-report+ #:+cafe-os-alloc+ #:+cafe-os-screen-init+ #:+cafe-os-screen-get-buf-size+
    #:+cafe-os-screen-set-buf+ #:+cafe-os-screen-enable+ #:+cafe-os-screen-clear+ #:+cafe-os-screen-put-pixel+
    #:+cafe-os-screen-flip+ #:+cafe-gx2-init+ #:+cafe-gx2-shutdown+ #:+cafe-gx2-set-tv-buf+
    #:+cafe-gx2-set-drc-buf+ #:+cafe-gx2-set-tv-enable+ #:+cafe-gx2-set-drc-enable+ #:+cafe-gx2-copy-color+
    #:+cafe-gx2-swap+ #:+cafe-gx2-flush+ #:+cafe-gx2-wait-vsync+ #:+cafe-gx2-get-swap-status+
    #:+cafe-vpad-init+ #:+cafe-vpad-read+ #:+cafe-procui-init+ #:+cafe-procui-process+
    #:+cafe-procui-shutdown+ #:+cafe-os-free+ #:+cafe-unknown-stub+
    #:+cafe-mem-alloc-default+ #:+cafe-os-block-move+ #:+cafe-os-block-set+ #:+cafe-dc-zero-range+
    #:+cafe-dc-noop+ #:+cafe-os-get-mem-bound+ #:+cafe-os-get-system-info+ #:+cafe-os-is-addr-valid+
    #:+cafe-os-is-debugger+ #:+cafe-os-get-stack-ptr+ #:+cafe-os-fatal+ #:+cafe-os-get-current-thread+
    #:+cafe-os-get-thread-spec+ #:+cafe-os-set-thread-spec+ #:+cafe-os-get-thread-prio+
    #:+cafe-os-set-thread-prio+ #:+cafe-os-get-thread-aff+ #:+cafe-os-set-thread-aff+
    #:+cafe-os-set-thread-name+ #:+cafe-os-yield-thread+ #:+cafe-os-sleep-ticks+
    #:+cafe-os-init-mutex+ #:+cafe-os-lock-mutex+ #:+cafe-os-trylock-mutex+ #:+cafe-os-unlock-mutex+
    #:+cafe-os-init-event+ #:+cafe-os-signal-event+ #:+cafe-os-reset-event+ #:+cafe-os-wait-event+
    #:+cafe-os-init-sema+ #:+cafe-os-signal-sema+ #:+cafe-os-wait-sema+ #:+cafe-os-get-sema-count+
    #:+cafe-os-init-msgq+ #:+cafe-os-send-msg+ #:+cafe-os-recv-msg+ #:+cafe-os-peek-msg+
    #:+cafe-mem-get-base-heap+ #:+cafe-mem-set-base-heap+ #:+cafe-mem-create-exp-heap+
    #:+cafe-mem-destroy-exp-heap+ #:+cafe-mem-alloc-exp-heap+ #:+cafe-mem-free-exp-heap+
    #:+cafe-mem-exp-allocatable+ #:+cafe-mem-exp-total-free+ #:+cafe-mem-create-frm-heap+
    #:+cafe-mem-destroy-frm-heap+ #:+cafe-mem-alloc-frm-heap+ #:+cafe-mem-free-frm-heap+
    #:+cafe-mem-frm-allocatable+ #:+cafe-mem-init-alloc-exp+ #:+cafe-mem-init-alloc-frm+
    #:+cafe-mem-alloc-from-allocator+ #:+cafe-mem-free-to-allocator+ #:+cafe-tls-get-addr+
    #:+cafe-ghs-noop+ #:+cafe-os-init-thread-queue+
    #:+cafe-os-overlay-enabled-p+ #:+cafe-os-enable-overlay+ #:+cafe-os-disable-overlay+
    #:+cafe-os-get-overlay-range+ #:+cafe-gx2-setup-ctx+ #:+cafe-gx2-set-ctx+ #:+cafe-gx2-set-default-state+
    #:+cafe-gx2-calc-tv-size+ #:+cafe-gx2-calc-drc-size+ #:+cafe-gx2-set-tv-scale+ #:+cafe-gx2-set-drc-scale+
    #:+cafe-gx2-set-swap-interval+ #:+cafe-gx2-get-swap-interval+ #:+cafe-gx2-get-tv-scan-mode+
    #:+cafe-gx2-get-drc-mode+ #:+cafe-gx2-set-event-cb+ #:+cafe-gx2-get-event-cb+
    #:+cafe-fs-init+ #:+cafe-fs-shutdown+ #:+cafe-fs-add-client+ #:+cafe-fs-del-client+
    #:+cafe-fs-init-cmd-block+ #:+cafe-fs-set-cmd-prio+ #:+cafe-fs-set-state-cb+
    #:+cafe-fs-get-vol-state+ #:+cafe-fs-get-last-err+ #:+cafe-fs-get-cwd+
    #:+cafe-save-init+ #:+cafe-save-shutdown+ #:+cafe-save-init-dir+
    #:+cafe-os-create-thread+ #:+cafe-os-resume-thread+ #:+cafe-os-suspend-thread+
    #:+cafe-os-join-thread+ #:+cafe-os-detach-thread+ #:+cafe-os-cancel-thread+
    #:+cafe-os-exit-thread+ #:+cafe-os-run-thread+ #:+cafe-os-is-thread-terminated+
    #:+cafe-os-is-thread-suspended+ #:+cafe-os-check-active-threads+
    #:+cafe-os-init-mutex-ex+ #:+cafe-os-init-cond+ #:+cafe-os-init-cond-ex+
    #:+cafe-os-wait-cond+ #:+cafe-os-signal-cond+
    #:+cafe-fs-open-file+ #:+cafe-fs-close-file+ #:+cafe-fs-get-stat+ #:+cafe-fs-get-stat-file+
    #:+cafe-fs-read-file+ #:+cafe-fs-read-file-pos+ #:+cafe-fs-get-pos-file+ #:+cafe-fs-set-pos-file+
    #:+cafe-fs-change-dir+
    #:+cafe-mcp-open+ #:+cafe-mcp-close+ #:+cafe-mcp-get-sysprod+
    #:+cafe-uc-open+ #:+cafe-uc-close+ #:+cafe-uc-read-sysconfig+
    #:+cafe-kpad-init-ex+ #:+cafe-kpad-get-mpls-size+ #:+cafe-kpad-set-mpls-work+ #:+cafe-kpad-read-ex+
    #:+cafe-vpad-get-tp-cal+ #:+cafe-procui-reg-cb+ #:+cafe-os-enable-home-menu+ #:+cafe-os-is-home-menu+
    #:+cafe-gx2-draw-done+ #:+cafe-gx2-sample-gpu-cycle+ #:+cafe-gx2-gpu-to-cpu-time+ #:+cafe-gx2-set-gpu-fence+
    #:+cafe-gx2-calc-gs-in-ring+ #:+cafe-gx2-calc-gs-out-ring+ #:+cafe-gx2-get-ctx-dl+
    #:+cafe-gx2-calc-surface+ #:+cafe-gx2-init-sampler+ #:+cafe-gx2-init-tex-regs+
    #:+cafe-gx2-init-sampler-clamp+ #:+cafe-gx2-init-sampler-xy+ #:+cafe-gx2-init-sampler-zm+
    #:+cafe-gx2-init-sampler-lod+ #:+cafe-gx2-init-sampler-depth-cmp+ #:+cafe-gx2-init-sampler-border+
    #:+cafe-gx2-copy-surface+ #:+cafe-gx2-calc-fetch-size+ #:+cafe-gx2-init-fetch-shader+
    #:+cafe-gx2-init-db-hiz+ #:+cafe-gx2-begin-dl+ #:+cafe-gx2-set-poly-ctl-reg+
    #:+cafe-gx2-get-cur-dl+ #:+cafe-gx2-end-dl+ #:+cafe-gx2-dl-status+
    #:+cafe-gx2-call-dl+ #:+cafe-gx2-copy-dl+ #:+cafe-gx2-calc-hiz-info+ #:+cafe-gx2-calc-aux-info+
    #:+cafe-gx2-get-surf-swizzle+ #:+cafe-gx2-set-surf-swizzle+
    #:+cafe-gx2-init-cb-regs+ #:+cafe-gx2-init-db-regs+
    #:+cafe-gx2-get-shader-gprs+ #:+cafe-gx2-get-shader-stack+
    #:+cafe-gx2-set-vs+ #:+cafe-gx2-set-ps+ #:+cafe-gx2-set-gs+ #:+cafe-gx2-set-hs+ #:+cafe-gx2-set-ds+
    #:+cafe-gx2-set-fs+
    #:+cafe-gx2-set-gs-in-ring+ #:+cafe-gx2-set-gs-out-ring+ #:+cafe-gx2-set-verify-level+
    #:+cafe-gx2-set-vs-ubo+ #:+cafe-gx2-set-ps-ubo+ #:+cafe-gx2-set-attrib-buf+
    #:+cafe-gx2-set-ps-tex+ #:+cafe-gx2-set-ps-smp+ #:+cafe-gx2-draw-ex+ #:+cafe-gx2-draw-indexed-ex+
    #:+cafe-os-init-rendezvous+ #:+cafe-os-wait-rendezvous+
    #:+cafe-os-create-alarm+ #:+cafe-os-set-alarm-ud+ #:+cafe-os-get-alarm-ud+
    #:+cafe-os-set-alarm+ #:+cafe-os-set-periodic-alarm+ #:+cafe-os-cancel-alarm+ #:+cafe-os-set-alarm-tag+
    #:+cafe-ax-init+ #:+cafe-ax-init-params+ #:+cafe-ax-quit+ #:+cafe-ax-is-init+
    #:+cafe-ax-set-mixer-sel+ #:+cafe-ax-get-aux-cb+ #:+cafe-ax-reg-aux-cb+
    #:+cafe-ax-get-final-cb+ #:+cafe-ax-reg-final-cb+ #:+cafe-ax-get-dev-mode+
    #:+cafe-ax-get-upsample-stage+ #:+cafe-ax-set-drcvs-mode+ #:+cafe-ax-get-drcvs-mode+
    #:+cafe-ax-drcvs-noop+ #:+cafe-ax-reg-app-frame-cb+ #:+cafe-ax-reg-exceed-cb+
    #:+cafe-ax-init-profile+ #:+cafe-ax-get-samples-frame+ #:+cafe-ax-get-samples-sec+
    #:+cafe-ax-acquire-voice+ #:+cafe-ax-acquire-voice-ex+ #:+cafe-ax-free-voice+
    #:+cafe-ax-set-voice-state+ #:+cafe-ax-is-voice-running+ #:+cafe-ax-get-max-voices+
    #:+cafe-ax-set-voice-offsets+ #:+cafe-ax-set-voice-offsets-ex+ #:+cafe-ax-get-voice-offsets+
    #:+cafe-ax-set-voice-cur-off+ #:+cafe-ax-set-voice-loop-off+ #:+cafe-ax-set-voice-end-off+
    #:+cafe-ax-set-voice-loop+ #:+cafe-ax-set-voice-type+ #:+cafe-ax-set-voice-ve+
    #:+cafe-ax-set-voice-ve-delta+ #:+cafe-ax-set-voice-dev-mix+ #:+cafe-ax-set-voice-dev-mix-old+
    #:+cafe-ax-set-voice-src+ #:+cafe-ax-set-voice-src-ratio+ #:+cafe-ax-set-voice-src-type+
    #:+cafe-ax-set-voice-adpcm+ #:+cafe-ax-set-voice-adpcm-loop+ #:+cafe-ax-set-voice-priority+
    #:+cafe-ax-dereg-app-frame-cb+ #:+cafe-ax-voice-begin+ #:+cafe-ax-check-voice-offs+
    #:+cafe-ax-get-voice-cur-off-ex+ #:+cafe-ax-get-voice-loop-count+
    #:+cafe-ax-set-voice-cur-off-ex+ #:+cafe-ax-set-voice-loop-off-ex+ #:+cafe-ax-set-voice-end-off-ex+
    #:+cafe-ax-set-dev-vol+ #:+cafe-ax-get-dev-vol+ #:+cafe-ax-set-upsample-stage+ #:+cafe-ax-set-dev-comp+
    #:+cafe-os-ticks-to-cal+ #:+cafe-gx2-temp-gpu-ver+ #:+cafe-gx2-invalidate+
    #:+cafe-nn-act-init+ #:+cafe-nn-act-slot-no+ #:+cafe-nn-nfp-state+ #:+cafe-pad-gyro-noop+
    #:+cafe-save-open-file+ #:+cafe-save-get-stat+ #:+cafe-save-flush-quota+
    #:+cafe-lc-is-dma-enabled+ #:+cafe-lc-enable-dma+ #:+cafe-lc-disable-dma+
    #:+cafe-lc-get-unallocated+ #:+cafe-lc-get-allocatable+ #:+cafe-lc-alloc+ #:+cafe-lc-dealloc+
    #:+cafe-lc-dma-blocks+ #:+cafe-lc-wait-dma+
    #:+cafe-gx2-set-shader-mode+ #:+cafe-gx2-set-viewport+ #:+cafe-gx2-set-scissor+
    #:+cafe-gx2-set-color-buf+ #:+cafe-gx2-set-depth-buf+ #:+cafe-gx2-clear-color+ #:+cafe-gx2-clear-depth+
    #:+cafe-gx2-set-vs-ureg+ #:+cafe-gx2-set-ps-ureg+ #:+cafe-gx2-set-state-reg+ #:+cafe-im-enable-dim+
    #:+cafe-gx2-set-vs-tex+ #:+cafe-gx2-set-vs-smp+
    #:+cafe-gx2-set-depth-ctl+ #:+cafe-gx2-set-depth-ctl-reg+
    #:+cafe-gx2-set-blend-ctl+ #:+cafe-gx2-set-blend-ctl-reg+
    #:+cafe-gx2-set-blend-const+ #:+cafe-gx2-set-blend-const-reg+
    #:+cafe-gx2-set-color-ctl+ #:+cafe-gx2-set-color-ctl-reg+
    #:+cafe-gx2-set-target-mask+ #:+cafe-gx2-set-target-mask-reg+
    #:+cafe-gx2-set-poly-ctl+ #:+cafe-gx2-set-cull-ctl+
    #:+cafe-gx2-set-alpha-test+ #:+cafe-gx2-set-alpha-test-reg+
    #:+cafe-gx2-set-stencil-mask+ #:+cafe-gx2-set-stencil-mask-reg+
    #:+cafe-gx2-clear-buffers+ #:+cafe-gx2-set-prim-restart+
    #:+cafe-gx2-init-depth-ctl-reg+ #:+cafe-gx2-init-blend-ctl-reg+
    #:+cafe-gx2-init-color-ctl-reg+ #:+cafe-gx2-init-target-mask-reg+
    #:+cafe-gx2-init-poly-ctl-reg+ #:+cafe-gx2-init-blend-const-reg+
    #:+cafe-gx2-init-alpha-test-reg+ #:+cafe-gx2-init-stencil-mask-reg+ #:+cafe-gx2-set-depth-only+
    #:+cafe-os-wait-event-timeout+ #:+cafe-os-wait-rendezvous-timeout+
    #:+cafe-gx2-set-so-enable+ #:+cafe-gx2-set-so-buf+ #:+cafe-gx2-set-so-ctx+ #:+cafe-gx2-save-so-ctx+
    ;; what a board defines (hle.lisp)
    #:cafe-hw-read8 #:cafe-hw-write8 #:cafe-hw-read32 #:cafe-hw-write32 #:cafe-hw-backing #:cafe-hw-flat-ram-p
    #:cafe-hw-mem-base #:cafe-hw-mem-size #:cafe-hw-exit #:cafe-hw-fb
    #:cafe-hw-fb-width #:cafe-hw-fb-height #:cafe-hw-fb-stride #:cafe-hw-set-fb #:cafe-hw-set-screen-buffer
    #:cafe-hw-set-tv-size #:cafe-hw-set-tv-format #:cafe-hw-set-enable #:cafe-hw-flip #:cafe-hw-vsync
    #:cafe-hw-swap-count #:cafe-hw-flip-count #:cafe-hw-vbl-count #:cafe-hw-advance-tb
    #:cafe-hw-pad-hold #:cafe-hw-pad-axis
    #:cafe-hw-gx2-clear-color #:cafe-hw-gx2-clear-depth #:cafe-hw-gx2-draw #:cafe-hw-gx2-draw-indexed
    #:cafe-hw-gx2-copy-scanbuf #:cafe-hw-gx2-copy-surface
    #:cafe-hw-disc-find #:cafe-hw-disc-size #:cafe-hw-disc-read
    ;; GX2 pipeline state read by the board's GPU presenter (gx2.lisp)
    #:*gx2-vs* #:*gx2-ps* #:*gx2-gs* #:*gx2-hs* #:*gx2-ds* #:*gx2-fs* #:*gx2-color-buf* #:*gx2-depth-buf*
    #:*gx2-tess-patch-verts* #:*gx2-tess-domain* #:*gx2-tess-spacing* #:*gx2-tess-winding*
    #:*gx2-cb-snap* #:*gx2-db-snap* #:*gx2-clr-snap*
    #:*gx2-vs-tex-snap* #:*gx2-ps-tex-snap* #:*gx2-vs-smp-snap* #:*gx2-ps-smp-snap*
    #:cafe-gx2-latch-clr-surf #:cafe-gx2-latch-ps-tex #:cafe-gx2-latch-ps-smp
    #:*gx2-vbuf-addr* #:*gx2-vbuf-size* #:*gx2-vbuf-stride*
    #:*gx2-vs-ubo* #:*gx2-vs-ubo-size* #:*gx2-ps-ubo* #:*gx2-ps-ubo-size*
    #:*gx2-vs-ureg* #:*gx2-ps-ureg* #:*gx2-vs-tex* #:*gx2-vs-smp* #:*gx2-ps-tex* #:*gx2-ps-smp*
    #:*gx2-vp-x* #:*gx2-vp-y* #:*gx2-vp-w* #:*gx2-vp-h* #:*gx2-vp-near* #:*gx2-vp-far*
    #:*gx2-sc-x* #:*gx2-sc-y* #:*gx2-sc-w* #:*gx2-sc-h*
    #:*gx2-poly-ctl* #:*gx2-depth-ctl* #:*gx2-color-ctl* #:*gx2-blend-ctl* #:*gx2-target-mask*
    #:*gx2-blend-r* #:*gx2-blend-g* #:*gx2-blend-b* #:*gx2-blend-a*
    #:*gx2-alpha-ctl* #:*gx2-alpha-ref* #:*gx2-stencil-mask* #:*gx2-stencil-mask-bf*
    #:*gx2-shader-mode* #:*gx2-prim-restart* #:*gx2-draws* #:*gx2-clears* #:*gx2-dl-calls* #:*gx2-dl-overflow*
    #:*gx2-shader-gen*
    #:*gx2-so-enable* #:*gx2-so-reload* #:*gx2-so-addr* #:*gx2-so-size* #:*gx2-so-stride*
    #:*gx2-so-ctx* #:*gx2-so-offset* #:*gx2-so-filled*
    ;; what a board calls (hle.lisp, thread.lisp)
    #:cafe-reset #:cafe-set-tls-template #:cafe-register-import #:cafe-register-data-import #:cafe-lookup-import
    #:cafe-thunk-addr #:cafe-dispatch #:cafe-sched-need-switch-p #:cafe-sched-switch
    #:cafe-sched-ready-count #:cafe-sched-wake-due #:cafe-sched-wake-vsync
    #:cafe-sched-has-vsync-waiter-p #:cafe-sched-next-deadline #:cafe-sched-say-deadlock
    #:cafe-say-top-calls
    #:cafe-ax-reset #:cafe-ax-mix-samples #:cafe-ax-vsync-mix #:*ax-inited*
    #:cafe-fs-set-root #:cafe-fs-set-update-root #:cafe-fs-set-root-from-image
    #:cafe-fs-close-all #:cafe-fs-reopen-all #:*fs-opens* #:*fs-reads* #:*fs-misses*
    #:*cafe-calls* #:*cafe-unk-calls* #:*cafe-threads-created* #:*cafe-context-switches*
    #:*os-report-len* #:*os-report-buf* #:*heap-ptr*))

(in-package :os.cafe)

;; Cafe OS system RPL HLE area (64 KiB, clear of RPX .text at 02000000h..07FFFFFFh and MMIO):
;; lower 32 KiB holds 8-byte (sc; blr) function thunks; upper 32 KiB holds OS structs & .dimport_* slots.
(defconstant +hle-thunk-base+ #x0F000000)
(defconstant +hle-thunk-size+ #x00010000)
(defconstant +hle-data-base+  (+ +hle-thunk-base+ #x8000))
