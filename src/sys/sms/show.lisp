;;;; show.lisp - Sega Master System screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

;; the picture of src/isa/segavdp/mode4.lisp, run by the graphics chip on what each line saw (vdp.lisp)
(define-picture-show sms-show (sms-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::segavdp-mode4-nodes :rows vdp-rows)
