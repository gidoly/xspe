;;;; defpic.lisp - DEFPIC macro for Microchip PIC 14-bit instructions in 16-bit words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(defmacro defpic (name encoding &rest opts-and-body)
  "Define a Microchip PIC instruction NAME with 16-bit MSB-first ENCODING string."
  (let ((opts nil) (body opts-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn pic ,name ,encoding ,@opts
       (block pic-sem ,@body 0))))
