;;;; show.lisp - Wii U dual-screen (TV + GamePad DRC) picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(define-picture-show wiiu-show-cpu (wiiu-dual-size) (x y) (logior (ash (wiiu-dual-pixel x y) 8) #xFF))

(defun wiiu-show ()
  "Present the GPU-rendered GX2 target when active, else scan out the CPU TV/DRC framebuffers."
  (when (= (wiiu-gpu-show) 0)
    (wiiu-show-cpu))
  nil)
