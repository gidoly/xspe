;;;; enc.lisp - CEVA XpertTeak host encoders from DEFCEVA encodings and 16-bit LE emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ceva-encoder-name (insn-name)
    "Return an interned, exported symbol CEVA-ENC/<INSN-NAME> in :isa.ceva."
    (let ((sym (intern (format nil "CEVA-ENC/~A" insn-name) :isa.ceva)))
      (export sym :isa.ceva)
      sym)))

(defmacro define-ceva-encoders ()
  "Generate host encoder CEVA-ENC/<INSN> for every instruction of ISA CEVA."
  `(progn
     ,@(loop for insn in (isa-insn-list 'ceva)
             for fn = (ceva-encoder-name (insn-name insn))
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

(define-ceva-encoders)

(defun ceva-emit (code pos word)
  "Write little-endian 16-bit WORD into CODE at byte POS; return (+ pos 2) or POS if refused."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos)       (logand word #xFF)
              (aref code (+ pos 1)) (logand (ash word -8) #xFF))
        (+ pos 2))))
