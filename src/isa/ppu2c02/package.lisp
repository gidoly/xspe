;;;; package.lisp - the ISA.PPU2C02 package: the picture of the NES's PPU: the clocked part and what a dot shows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ppu2c02
  (:use :cl :core)
  (:export #:picture #:chip #:*chip* #:chip-read #:chip-bus #:oam-read #:oam2-read #:oam2-write #:show-dot
    #:inc-coarse-x #:inc-y #:run-dot #:+visible+ #:+pre-render+ #:+hidden+ #:sprite-height #:*ppu-ctrl* #:*v*
    #:*t* #:*fine-x* #:*oam-addr* #:*flags-next* #:*at-line* #:*at-dot* #:*nt-byte* #:*at-byte* #:*pt-lo*
    #:*pt-hi* #:*at-latch* #:*bg-lo* #:*bg-hi* #:*at-lo* #:*at-hi* #:*oam-buf* #:*oam2-addr* #:*oam2-full*
    #:*spr-y* #:*spr-tile* #:*spr-attr* #:*spr-x* #:*spr-lo* #:*spr-hi* #:*eval-m* #:*eval-found* #:*eval-state*
    #:*eval-sprite0* #:*line-sprite0* #:*nunits* #:*unit-lo* #:*unit-hi* #:*unit-attr* #:*unit-x* #:*unit-on*))
