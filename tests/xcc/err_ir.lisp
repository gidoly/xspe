;;;; err_ir.lisp - a constant operand outside its class is refused when the front end is built (ir.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :xcc)

(defun bad ()
  (ir-fadd 1 16 17 18))        ; a 16-bit float

(bad)
