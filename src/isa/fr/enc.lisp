;;;; src/isa/fr/enc.lisp - Fujitsu FR host encoders and big-endian 16-bit emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fr-encoder-name (insn-name)
    (let ((sym (intern (format nil "FR-ENC/~A" insn-name) :isa.fr)))
      (export sym :isa.fr)
      sym)))

(defmacro define-fr-encoders ()
  "Generate host primary-word encoder FR-ENC/<INSN> for every FR DEFINSN."
  `(progn
     ,@(loop for insn in (isa-insn-list 'fr)
             for fn = (fr-encoder-name (insn-name insn))
             for fields = (insn-fields insn)
             for pnames = (mapcar #'first fields)
             for ppos = (mapcar #'second fields)
             for pwidths = (mapcar #'third fields)
             collect
             `(defun ,fn (,@pnames)
                ,@(when pnames `((declare (type (unsigned-byte 32) ,@pnames))))
                ,(if pnames
                     `(if (or ,@(loop for p in pnames for w in pwidths
                                      collect `(>= ,p ,(ash 1 w))))
                          +enc-refused+
                          (logior ,(insn-match insn)
                                  ,@(loop for p in pnames for pos in ppos
                                          collect `(ash ,p ,pos))))
                     (insn-match insn))))))

(define-fr-encoders)

(defun fr-emit (code pos word)
  "Write big-endian 16-bit WORD into CODE at byte POS; return (+ pos 2) or POS if refused."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos) (logand (ash word -8) #xFF)
              (aref code (+ pos 1)) (logand word #xFF))
        (+ pos 2))))
