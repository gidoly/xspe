;;;; runcompose.lisp - runs the entry of compose.lisp under ctil --eval.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; (the lowered program calls it as main)
(in-package :sys.gba)
#+ctil (main)
