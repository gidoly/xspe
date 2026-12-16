;;;; defcrx.lisp - DEFCRX instruction helper wrapping CORE:DEFINSN for CRX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defmacro defcrx (name pattern &rest options-and-body)
  "Define a CRX instruction NAME with 32-bit decode PATTERN and static-subset body."
  (let ((opts nil)
        (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn crx ,name ,pattern ,@opts
       (block crx-sem ,@body 0))))
