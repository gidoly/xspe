;;;; show.lisp - ZX Spectrum 48K screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; the ULA's own rules (src/isa/zxula/pixel.lisp), run by the graphics chip on what each line saw (ula.lisp)
(in-package :sys.zxspec)

(define-picture-show zx-show (zx-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::zxula-screen-nodes :rows zx-rows)
