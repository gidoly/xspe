;;;; defmep.lisp - Toshiba MeP 16/32-bit unified encoding wrapper and DEFMEP macro.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Toshiba MeP instructions are little-endian 16-bit (maj = bits[15:12] in 0..B)
;;;; or 32-bit (maj in C..F, followed by a second 16-bit LE halfword ext).
;;;; Unified 32-bit decode word:
;;;;   16-bit instruction: (ash hw 16)         -> low 16 bits are 0000000000000000
;;;;   32-bit instruction: (logior (ash hw 16) ext)
;;;; This exposes all fields of both 16-bit and 32-bit instructions directly to
;;;; DEFINSN and symbolic execution (GUEST-WRITES / INSN-TILE) with zero overlap.

(in-package :isa.mep)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mep-lengths* (make-hash-table :test #'eq)
    "Map instruction symbol -> byte length (2 or 4).")

  (defun mep-insn-len (name)
    "Return byte length (2 or 4) of MeP instruction NAME."
    (or (gethash name *mep-lengths*) 2))

  (defun mep-full-pattern (len pattern)
    (ecase len
      (2 (concatenate 'string pattern " 0000000000000000"))
      (4 pattern))))

(defmacro defmep (name len pattern &rest options-and-body)
  "Define a Toshiba MeP instruction of byte length LEN (2 or 4) with MSB-first PATTERN."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ',name *mep-lengths*) ,len))
       (definsn mep ,name ,(mep-full-pattern len pattern) ,@opts
         (block mep-sem ,@body 0)))))
