;;;; enc.lisp - Vitesse IQ2000/IQ10 host encoders from DEFIQ encodings and 32-bit BE emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun iq2000-encoder-name (insn-name)
    "Return an interned, exported symbol IQ2000-ENC/<INSN-NAME> in :isa.iq2000."
    (let ((sym (intern (format nil "IQ2000-ENC/~A" insn-name) :isa.iq2000)))
      (export sym :isa.iq2000)
      sym)))

(defmacro define-iq2000-encoders ()
  "Generate host encoder IQ2000-ENC/<INSN> for every instruction of ISA IQ2000."
  `(progn
     ,@(loop for insn in (isa-insn-list 'iq2000)
             for fn = (iq2000-encoder-name (insn-name insn))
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

(define-iq2000-encoders)

(defun iq2000-emit (code pos word)
  "Write big-endian 32-bit WORD into CODE at POS; return (+ pos 4) or POS if refused."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos)       (logand (ash word -24) #xFF)
              (aref code (+ pos 1)) (logand (ash word -16) #xFF)
              (aref code (+ pos 2)) (logand (ash word -8) #xFF)
              (aref code (+ pos 3)) (logand word #xFF))
        (+ pos 4))))
