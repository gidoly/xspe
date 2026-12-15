;;;; defceva.lisp - CEVA XpertTeak encoding table registry and DEFCEVA macro.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirroring src/isa/gcdsp/defgcdsp.lisp:
;;;;   (defcevaenc name "16-bit MSB-first pattern" :word2 sym :syntax "...")
;;;; records each disjoint 16-bit encoding (461 entries verified against teakra
;;;; decoder.h over all 65,536 words with 0 overlaps, plus pure a0 host-tile splits).
;;;;
;;;;   (defceva name [(:asm ...)] [(:doc ...)] body...)
;;;; emits (definsn ceva name encoding ...). If the encoding specifies :word2,
;;;; the macro binds that symbol to (ceva-next-word cpu) before running body.

(in-package :isa.ceva)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ceva-encodings* nil
    "((name encoding word2 syntax) ...), last defined first")

  (defun ceva-encoding-entry (name)
    (or (assoc name *ceva-encodings*)
        (error "no CEVA XpertTeak opcode ~S in src/isa/ceva/opcodes.lisp" name)))

  (defun ceva-encodings ()
    "Every recorded CEVA encoding in definition order."
    (reverse *ceva-encodings*)))

(defmacro defcevaenc (name encoding &key word2 syntax)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *ceva-encodings*
           (cons (list ',name ,encoding ',word2 ,syntax)
                 (remove ',name *ceva-encodings* :key #'first)))
     ',name))

(defmacro defceva (name &rest options-and-body)
  "Define CEVA XpertTeak instruction semantics for NAME from *CEVA-ENCODINGS*."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (destructuring-bind (n encoding word2 syntax) (ceva-encoding-entry name)
      (declare (ignore n))
      (let* ((inner (if word2
                        `((let ((,word2 (ceva-next-word cpu)))
                            (declare (type (unsigned-byte 16) ,word2))
                            ,@body))
                        body))
             (has-doc (find :doc opts :key #'car))
             (doc-opt (if (and syntax (not has-doc))
                          `((:doc ,syntax))
                          nil)))
        `(definsn ceva ,name ,encoding ,@doc-opt ,@(nreverse opts)
           (block ceva-sem ,@inner 0))))))
