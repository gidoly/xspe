;;;; pcpkg.lisp - the PRESENT package of a build whose GPU host is the PICA200 (XSPE_GPU=pica).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The same presenter interface as package.lisp's on Vulkan and vdpkg.lisp's on the Voodoo, for
;;;; the machines and the run layer. Its operations are planned onto the PICA (src/isa/pica: the
;;;; state planner PICA-STATE-PLAN, the vertex program covered by src/isel/pica.lisp) and the
;;;; build's CPU host, by their cost models (src/present/README.md, "On a PICA200").

(defpackage :present
  (:use :cl :core :isa.pica)
  (:export
    ;; the presenter (pcframe.lisp)
    #:present #:present-open #:present-close #:present-poll #:present-video-mode
    ;; pictures a machine makes itself
    #:present-picture #:present-picture-put #:present-picture-guest #:present-show #:present-show-black
    #:present-shot
    ;; a rasterizer's primitives, planned onto the PICA or the CPU (pcraster.lisp)
    #:present-raster-open #:present-raster-draw #:present-raster-upload-begin #:present-raster-upload
    #:present-raster-put16 #:present-raster-get #:present-raster-show #:present-raster-read
    #:present-raster-want-x #:present-raster-want-y #:present-raster-want-w #:present-raster-want-h
    ;; the platform's screen (vdhosts.lisp)
    #:host-scr-open #:host-scr-begin #:host-scr-put #:host-scr-show #:host-scr-poll #:host-scr-dump #:host-scr-close
    ;; what the run layer reads of the presenter (its window's title, its frames: vdhosts.lisp)
    #:*present* #:pr-open #:pr-frames #:pr-zpass-count #:host-vkp-title #:host-vkp-title-fact
    #:present-pair-reset #:present-gpu-wait #:present-query-clear #:present-query-room
    #:present-query-mark #:present-query-mark-read #:present-query-marks-reset #:present-storage-fmtless-ok #:present-ensure-color-target #:present-ensure-depth-target))
