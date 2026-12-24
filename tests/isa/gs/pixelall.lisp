;;;; pixelall.lisp - loaded before pixel.lisp: the compiled test's states, 1.3 million pixels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *gs-pixel-states* 20000))
