;;;; package.lisp - the ISA.MDVDP package: the picture of the Mega Drive's VDP in mode 5.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.mdvdp
  (:use :cl :core)
  (:export #:mode5 #:make-mode5 #:mode5-step))
