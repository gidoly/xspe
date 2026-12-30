;;;; vdpkg.lisp - the PRESENT package of a build whose GPU host is the 3dfx Voodoo (XSPE_GPU=voodoo).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The same presenter interface as package.lisp's on Vulkan, for the machines and the run layer:
;;;; open, poll, close, pictures, shots, a rasterizer's memory. Its operations are planned onto
;;;; the Voodoo (src/isa/voodoo: VD-OP-PLAN, VD-STATE-PLAN, the combine match of src/isel/vd.lisp)
;;;; and the build's CPU host, by their cost models (src/present/README.md, "On a Voodoo").

(defpackage :present
  (:use :cl :core :isa.voodoo)
  (:export
    ;; the presenter (vdframe.lisp)
    #:present #:present-open #:present-close #:present-poll #:present-video-mode
    ;; pictures a machine makes itself
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    #:present-show-drawn #:present-pair-summary
    #:present-shot
    ;; a rasterizer's primitives, planned onto the card or the CPU (vdraster.lisp)
    #:present-clear #:present-raster-sync-dirty
    #:present-raster-open #:present-raster-draw #:present-raster-upload-begin #:present-raster-upload
    #:present-raster-put16 #:present-raster-get #:present-raster-show #:present-raster-read
    #:present-raster-want-x #:present-raster-want-y #:present-raster-want-w #:present-raster-want-h
    ;; generic render-target cache (core/gfx/rtcache.lisp)
    #:+rtcache-entries+ #:*rtcache* #:rtcache #:rtc-address #:rtc-width #:rtc-height #:rtc-host-fmt
    #:rtc-guest-fmt #:rtc-image #:rtc-layout #:rtc-pitch #:rtc-tile-mode #:rtc-span-bytes
    #:rtc-depth-p #:rtc-dirty #:rtc-write-gen #:rtc-load-box #:rtc-dirty-box #:rtc-next
    #:rtc-use #:rtc-use-stamp #:rtc-evicted #:rtc-evicted-dirty
    #:rtcache-clear-slot #:rtcache-reset-of #:rtcache-reset #:rtcache-slot-of #:rtcache-at #:rtcache-dims
    #:rtcache-host-fmt #:rtcache-write-gen #:rtcache-dirty-p #:rtcache-occupied-p #:rtcache-mark-dirty
    #:rtcache-touch-slot #:rtcache-touch #:rtcache-oldest-of
    #:rtcache-active-clear #:rtcache-active-set #:rtcache-active-p
    #:rtcache-finish-writeback #:rtcache-overlaps-p #:rtcache-find-match #:rtcache-pick-slot
    #:rtcache-record-of #:rtcache-record #:rtcache-attached-p #:do-rtcache-overlapping #:rtcache-find-for-cpu
    #:with-rtcache-slot #:rtcache-load-box-empty-p #:rtcache-dirty-box-empty-p
    #:rtcache-clear-load-box #:rtcache-clear-dirty-box #:rtcache-set-load-box #:rtcache-mark-dirty-box
    #:rtcache-box-inside-load-p #:rtcache-union-load-box #:rtcache-dirty-rows-overlap-p #:do-rtcache-uncovered-rows
    #:rtcache-slot-matches-p #:rtcache-count-stale-rows #:do-rtcache-stale-rows #:rtcache-bind-box
    ;; the platform's screen (vdhosts.lisp)
    #:host-scr-open #:host-scr-begin #:host-scr-put #:host-scr-show #:host-scr-poll #:host-scr-dump #:host-scr-close
    ;; what the run layer's title reads (vdhosts.lisp)
    #:host-vkp-title #:host-vkp-title-fact #:*present* #:pr-open #:pr-frames #:pr-zpass-count
    #:present-pair-reset #:present-gpu-wait #:present-query-clear #:present-query-room
    #:present-query-mark #:present-query-mark-read #:present-query-marks-reset #:present-storage-fmtless-ok #:present-ensure-color-target #:present-ensure-depth-target))
