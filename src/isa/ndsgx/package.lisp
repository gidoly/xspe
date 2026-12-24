;;;; package.lisp - the ISA.NDSGX package: the Nintendo DS's 3D engine (geometry commands, rendering) as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ndsgx
  (:use :cl :core)
  (:export
    ;; the machine (state.lisp)
    #:gx #:prim #:make-prim #:gx-p #:gx-reset #:gx-gfx #:gx-powcnt #:gx-gxstat #:gx-disp-cnt
    #:gx-num-polygons #:gx-num-vertices #:gx-render-count #:gx-frames #:gx-draws #:gx-pixels
    #:gx-col #:gx-dep #:gx-att #:gx-param #:gx-pos #:gx-proj #:gx-vec #:gx-tex #:gx-clip
    #:gx-tex-read #:gx-texpal-read
    #:gx-gap #:gx-gap-count #:+gap-command+ #:+gap-queue+ #:+gap-antialias+
    ;; the commands and the port (cmd.lisp)
    #:defgx #:gx-params #:gx-execute #:gx-command #:gx-fifo-write #:gx-io-read #:gx-io-write
    #:gx-vblank #:gx-draw-frame #:gx-irq-level #:gx-fifo-level #:gx-wants-dma #:*gx-trace*
    ;; the formats (format.lisp)
    #:+gx-format-base+
    ;; the rendering engine (render.lisp, draw.lisp)
    #:gx-render #:gx-line-rgba #:gx-picture-hash))
