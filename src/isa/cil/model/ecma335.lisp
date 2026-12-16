;;;; ecma335.lisp - ECMA-335 6th Edition baseline CIL model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defcilmodel ecma335
  :doc ".NET CIL baseline (ECMA-335 6th Edition, June 2012)"
  :features (:ovf :unaligned :tail :switches)
  :ecma-edition 6)
