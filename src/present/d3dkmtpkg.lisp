;;;; d3dkmtpkg.lisp - the PRESENT package of a build whose GPU host is Windows WDDM D3DKMT (XSPE_GPU=d3dkmt_nv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present
  (:use :cl :core :gpucard :hostisa.nvrm :hostisa.d3dkmt :hostisa.d3dkmt.nv)
  (:export
    ;; the presenter (nvframe.lisp)
    #:present-open #:present-close #:present-poll #:present-video-mode
    #:present-pair-summary #:present-pair-reset
    #:present-frame #:present-frame-end #:present-flush
    ;; the rasterizer (swraster.lisp): the state's clears, draws and flips, all on the CPU (nvsw.lisp). The names of
    ;; the clears-only presenters (PRESENT-CLEAR, PRESENT-DRAW, PRESENT-SKIP) must not be here: a machine's neutral events
    ;; (src/sys/nx/presentgen.lisp) take them before these
    #:present-sw-clear #:present-sw-draw #:present-sw-flip #:present-sw-copy-surface #:present-sw-gpu-copy-surface
    #:present-sw-status #:present-sw-surface-pixel
    #:present-sw-write-back #:present-sw-write-back-rect #:present-sw-invalidate-rect #:present-sw-gpu-show-guest
    #:+sw-varyings+ #:+sw-targets+
    ;; the programs (swshade.lisp): the hooks a machine's pair defines again, and what they read and write
    #:present-sw-pixels-begin #:present-sw-layout-p #:present-sw-levels-p #:present-sw-texel-value
    #:present-sw-texels-plain-p #:present-sw-texture-back
    #:present-sw-bc-prepare
    #:present-sw-program-begin #:present-sw-vertex #:present-sw-fragment #:present-sw-sample #:present-sw-sample-3d
    #:present-sw-texel-offset #:present-sw-texel-offset-3d #:+sw-no-offset+
    #:sw-in-attr #:sw-set-attr #:sw-vs-out #:sw-fs-in #:sw-fs-out #:sw-fs-x #:sw-fs-y #:sw-fs-z #:sw-fs-w
    #:sw-fs-facing #:sw-fs-set-depth #:*sw-varying-mask* #:*sw-varying-interp* #:*sw-fs-kills*
    #:*sw-fs-writes-depth* #:*sw-vp-pass-clip* #:sw-shade #:+sw-reason-count+ #:sw-refuse
    ;; the card's own clears and draws of guest memory: tested, used by no machine (nvframe.lisp)
    #:present-nv-clear #:present-nv-draw #:present-nv-skip
    ;; direct Windows NVIDIA D3DKMT channel and SM75+ GPU compute & clear surface (nvframe.lisp + nvcommon.lisp)
    #:present-nv-gpu #:present-nv-sync
    #:present-nv-buf #:present-nv-kern-off #:present-nv-cb0-off
    #:present-nv-buf-off #:present-nv-buf-gpu #:present-nv-buf-cap
    #:present-nv-fill-gpu #:present-nv-fill-guest
    #:present-nv-blit-gpu #:present-nv-blit-guest #:present-nv-draw-tri-gpu
    #:present-nv-compute #:present-nv-compute-at #:present-nv-status
    #:present-nv-pack-color #:present-nv-pack-color16 #:present-nv-pack-mask #:present-nv-pack-mask16
    #:present-nv-pack-depth #:present-nv-pack-depth-mask
    #:present-nv-prmt-sel #:present-nv-prmt-alpha-or #:present-nv-prmt-compose
    #:define-nv-clear-pack
    #:*nv-gpu-clears* #:*nv-fallback-clears* #:*nv-draws* #:*nv-gpu-draws* #:*nv-fallback-draws* #:*nv-dispatches*
    ;; native 3D draw refusal, guest staging, pushbuffer emitter and VRAM surface cache (nv3d.lisp)
    #:nv3d-draw-refusal #:nv3d-refusal-name #:nv3d-note-refusal #:nv3d-reset-refusals #:nv3d-refusal-status
    #:nv3d-c797-sm-p #:nv3d-3d-sm-p
    #:nv3d-staged #:make-nv3d-staged #:nv3ds-used #:nv3ds-ib-va #:nv3ds-cond-va
    #:nv3ds-tcs-va #:nv3ds-tes-va #:nv3ds-has-tcs #:nv3ds-has-tes
    #:nv3ds-gs-va #:nv3ds-has-gs #:nv3ds-has-so #:nv3ds-so-va #:nv3ds-so-size #:nv3ds-so-report-va #:nv3ds-so-guest-va
    #:nv3ds-ind-n #:nv3ds-ind-count #:nv3ds-ind-inst #:nv3ds-ind-first #:nv3ds-ind-voff #:nv3ds-ind-finst
    #:nv3ds-vs-va #:nv3ds-fs-va #:nv3ds-region-va #:nv3ds-zeros-va #:nv3ds-vb-va #:nv3ds-cb-va #:nv3ds-cb-size
    #:nv3ds-tic-pool-va #:nv3ds-tsc-pool-va #:nv3ds-tex-count #:nv3ds-tex-mask #:nv3ds-bindless-bank #:nv3ds-tex-va
    #:nv3d-pick-gob-bh #:nv3d-so-encode-hw-attr
    #:nv3d-targets #:make-nv3d-targets #:nv3dt-nrt #:nv3dt-rt-va #:nv3dt-rt-pitch #:nv3dt-rt-tiled #:nv3dt-rt-bh #:nv3dt-rt-w #:nv3dt-rt-h #:nv3dt-z-va #:nv3dt-z-bh #:nv3dt-z-w #:nv3dt-z-h
    #:nv3d-stage-draw #:nv3d-emit-draw-mrt #:nv3d-emit-draw #:nv3d-cb-remap-refusal #:nv3d-copy-bytes-out #:nv3d-so-readback
    #:*sw-tx-hbank* #:*sw-tx-hoff* #:*sw-tx-hstage* #:*sw-tx-hvalid* #:*sw-tx-unremapped* #:sw-tx-handle-reset
    #:nv3d-surface #:make-nv3d-surface #:*nv3d-surfs* #:*nv3d-gpu-draws* #:*nv3d-gpu-clears* #:*nv3d-uploads* #:*nv3d-readbacks* #:*nv3d-so-readbacks*
    #:*nv3d-need-wfi* #:*nv3d-interop-3d-to-comp* #:*nv3d-interop-comp-to-3d*
    #:nv3d-surf-find-guest #:nv3d-interop-gpu-va #:nv3d-interop-before-compute #:nv3d-interop-after-compute
    #:nv3d-surf-evict-range #:nv3d-surf-ensure-gpu #:nv3d-surf-mark-gpu-dirty #:nv3d-surf-sync-cpu #:nv3d-surf-forget #:nv3d-surf-sync-all #:nv3d-surf-reset-all #:nv3d-surf-status
    #:+nv3d-batch-slots+ #:*nv3d-b-slot* #:*nv3d-b-pb-pos* #:*nv3d-b-count* #:*nv3d-b-stg-cur* #:*nv3d-b-fence* #:*nv3d-b-bound*
    #:*nv3d-b-submits* #:*nv3d-b-waits* #:*nv3d-b-flushes*
    #:nv3d-batch-reset #:nv3d-batch-pending-p #:nv3d-batch-slot-pb-off #:nv3d-batch-slot-pb-cap #:nv3d-batch-slot-stg-off #:nv3d-batch-slot-stg-cap
    #:nv3d-batch-wait-slot #:nv3d-batch-submit-slot #:nv3d-batch-advance #:nv3d-batch-flush-all #:nv3d-batch-flush-live #:nv3d-batch-status
    #:nv3d-linear-to-srgb8 #:nv3d-srgb8-to-linear
    ;; pictures a machine makes itself
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    #:present-show-guest #:present-shot
    ;; compute rasterizer fallback (noraster.lisp)
    #:present-raster-open #:present-raster-draw #:present-raster-upload-begin #:present-raster-upload
    #:present-raster-show #:present-raster-read #:present-raster-put16 #:present-raster-get
    #:present-raster-want-x #:present-raster-want-y #:present-raster-want-w #:present-raster-want-h
    ;; the platform's screen (vdhosts.lisp)
    #:host-scr-open #:host-scr-begin #:host-scr-put #:host-scr-show #:host-scr-poll #:host-scr-dump #:host-scr-close
    ;; what the run layer's title reads (vdhosts.lisp + nvframe.lisp)
    #:host-vkp-title #:host-vkp-title-fact #:present #:*present*
    #:pr-open #:pr-frames #:pr-draws #:pr-skipped #:pr-uploads #:present-storage-fmtless-ok #:present-ensure-color-target #:present-ensure-depth-target))
