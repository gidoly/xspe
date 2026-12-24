;;;; package.lisp - the ISA.NDS2D package: the Nintendo DS's two 2D engines, the display capture and the master brightness.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.nds2d
  (:use :cl :core)
  (:export
    ;; the machine (state.lisp)
    #:e2d #:make-e2d #:e2d-p #:e2d-id #:e2d-agb #:e2d-reset #:e2d-on #:e2d-line-out #:e2d-io-read #:e2d-io-write #:e2d-regs
    #:e2d-frame-start #:e2d-vram #:e2d-vram-write #:e2d-pal #:e2d-oam #:e2d-3d
    #:+sp-bg+ #:+sp-obj+ #:+sp-bgext+ #:+sp-objext+ #:+sp-lcdc+
    #:e2d-out #:e2d-shown #:e2d-dispcnt #:e2d-capcnt #:e2d-lines #:e2d-captured
    ;; a line (line.lisp, cap.lisp)
    #:e2d-line #:e2d-rgb6 #:e2d-capture-line #:e2d-vblank
    ;; the composition of a line, which each board defines (E2D-COMPOSE), by the rules of a pixel (lines.lisp)
    #:e2d-compose #:e2d-draw-objects #:p2 #:p2o #:make-p2o #:p2o-line #:p2o-sync #:p2o-ovram #:p2o-opal #:p2o-oext #:+p2o-unit-pal+ #:+p2o-unit-ext+ #:make-p2 #:p2-compose #:p2-sync #:p2-vram #:p2-extended #:p2-palette #:+p2-unit-ext+ #:+p2-unit-pal+))
