;;;; d3dkmtpkg.lisp - the PRESENT package of a build whose GPU host is Windows WDDM D3DKMT (XSPE_GPU=d3dkmt_nv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present
  (:use :cl :core :hostisa.d3dkmt :hostisa.d3dkmt.nv)
  (:export
    ;; the presenter (d3dkmtframe.lisp)
    #:present-open #:present-close #:present-poll #:present-video-mode
    #:present-clear #:present-draw #:present-skip #:present-pair-summary
    #:present-frame #:present-frame-end #:present-flush
    ;; direct NVIDIA WDDM SM89 GPU compute & clear surface (d3dkmtframe.lisp)
    #:present-nv-gpu #:present-nv-exec #:present-nv-sync
    #:present-nv-kern-cpu #:present-nv-cb0-cpu #:present-nv-buf-cpu #:present-nv-buf-gpu #:present-nv-buf-cap
    #:present-nv-fill-gpu #:present-nv-fill-guest
    #:present-nv-blit-gpu #:present-nv-blit-guest #:present-nv-draw-tri-gpu
    #:present-nv-compute #:present-nv-compute-at #:present-nv-status
    #:present-nv-pack-color #:present-nv-pack-color16 #:present-nv-pack-mask #:present-nv-pack-mask16
    #:present-nv-pack-depth #:present-nv-pack-depth-mask
    #:present-nv-prmt-sel #:present-nv-prmt-alpha-or #:present-nv-prmt-compose
    #:define-d3dkmt-clear-pack
    #:*d3dkmt-nv-ctx* #:*d3dkmt-nv-exec* #:*d3dkmt-nv-stg* #:*d3dkmt-exec-open*
    #:*d3dkmt-nv-gpu-clears* #:*d3dkmt-nv-fallback-clears*
    #:*d3dkmt-draws* #:*d3dkmt-nv-gpu-draws* #:*d3dkmt-nv-fallback-draws*
    #:*d3dkmt-nv-dispatches*
    ;; pictures a machine makes itself
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    #:present-show-guest #:present-shot
    ;; compute rasterizer fallback (noraster.lisp)
    #:present-raster-open #:present-raster-draw #:present-raster-upload-begin #:present-raster-upload
    #:present-raster-show #:present-raster-read #:present-raster-put16 #:present-raster-get
    #:present-raster-want-x #:present-raster-want-y #:present-raster-want-w #:present-raster-want-h
    ;; the rasterizer (swraster.lisp, d3dkmt3d.lisp): the abstract state's clears, draws and flips
    #:present-sw-clear #:present-sw-draw #:present-sw-flip #:present-sw-status #:present-sw-surface-pixel
    #:present-sw-write-back
    #:+sw-varyings+ #:+sw-targets+
    ;; the programs (swshade.lisp): the hooks a machine's pair defines again, and what they read and write
    #:present-sw-program-begin #:present-sw-vertex #:present-sw-fragment #:present-sw-sample
    #:present-sw-texel-offset #:+sw-no-offset+
    #:sw-in-attr #:sw-set-attr #:sw-vs-out #:sw-fs-in #:sw-fs-out #:sw-fs-x #:sw-fs-y #:sw-fs-z #:sw-fs-w
    #:sw-fs-facing #:sw-fs-set-depth #:*sw-varying-mask* #:*sw-varying-interp* #:*sw-fs-kills*
    #:*sw-fs-writes-depth* #:sw-shade #:+sw-reason-count+ #:sw-refuse
    ;; the platform's screen (vdhosts.lisp)
    #:host-scr-open #:host-scr-begin #:host-scr-put #:host-scr-show #:host-scr-poll #:host-scr-dump #:host-scr-close
    ;; what the run layer's title reads (vdhosts.lisp + d3dkmtframe.lisp)
    #:host-vkp-title #:host-vkp-title-fact #:present #:*present*
    #:pr-open #:pr-frames #:pr-draws #:pr-skipped #:pr-uploads))
