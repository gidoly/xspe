;;;; defft32.lisp - FTDI FT32 DEFFT32 instruction definition macro.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

(defmacro defft32 (name pattern &rest options-and-body)
  "Define a 32-bit FTDI FT32 instruction with MSB-first PATTERN."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn ft32 ,name ,pattern ,@opts
       (block ft32-sem ,@body 0))))
