;;;; enc.lisp - Ubicom IP2K host encoders from DEFIP2K encodings and 16-bit BE emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ip2k-encoder-name (insn-name)
    "Return an interned, exported symbol IP2K-ENC/<INSN-NAME> in :isa.ip2k."
    (let ((sym (intern (format nil "IP2K-ENC/~A" insn-name) :isa.ip2k)))
      (export sym :isa.ip2k)
      sym)))

(defmacro define-ip2k-encoders ()
  "Generate host encoder IP2K-ENC/<INSN> for every instruction of ISA IP2K."
  `(progn
     ,@(loop for insn in (isa-insn-list 'ip2k)
             for fn = (ip2k-encoder-name (insn-name insn))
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

(define-ip2k-encoders)

(defun ip2k-emit (code pos word)
  "Write big-endian 16-bit WORD into CODE at byte POS; return (+ pos 2) or POS if refused."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos)       (logand (ash word -8) #xFF)
              (aref code (+ pos 1)) (logand word #xFF))
        (+ pos 2))))
