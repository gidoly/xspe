;;;; defpru.lisp - TI PRU DEFPRU instruction definition macro.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defmacro defpru (name pattern &rest options-and-body)
  "Define a 32-bit TI PRU instruction with MSB-first PATTERN."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn pru ,name ,pattern ,@opts
       (block pru-sem ,@body 0))))
