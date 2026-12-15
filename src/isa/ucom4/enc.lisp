;;;; enc.lisp - NEC uCOM-4 host encoders from DEFUC encodings and byte emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom4)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ucom4-encoder-name (insn-name)
    "Return an interned, exported symbol UCOM4-ENC/<INSN-NAME> in :isa.ucom4."
    (let ((sym (intern (format nil "UCOM4-ENC/~A" insn-name) :isa.ucom4)))
      (export sym :isa.ucom4)
      sym)))

(defmacro define-ucom4-encoders ()
  "Generate host encoder UCOM4-ENC/<INSN> for every instruction of ISA UCOM4."
  `(progn
     ,@(loop for insn in (isa-insn-list 'ucom4)
             for fn = (ucom4-encoder-name (insn-name insn))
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

(define-ucom4-encoders)

(defun ucom4-emit (code pos word nbytes)
  "Write WORD (1 or 2 bytes) into CODE at POS; return next position, or POS if refused."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word nbytes))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos) (logand (ash word -8) #xFF))
        (when (= nbytes 2)
          (setf (aref code (+ pos 1)) (logand word #xFF)))
        (+ pos nbytes))))
