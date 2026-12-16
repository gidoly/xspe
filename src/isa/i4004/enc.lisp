;;;; src/isa/i4004/enc.lisp - Encoders and emitter for Intel 4004.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun i4004-encoder-name (insn-name)
    (intern (format nil "I4004-ENC/~A" (symbol-name insn-name))
            (find-package "ISA.I4004")))

  (defmacro define-i4004-encoders ()
    `(progn
       ,@(loop for insn in (isa-insn-list 'i4004)
               for name = (insn-name insn)
               for fn = (i4004-encoder-name name)
               for fields = (insn-fields insn)
               for pnames = (mapcar #'first fields)
               collect `(defun ,fn (,@pnames)
                          ,@(mapcar (lambda (f)
                                      `(declare (type (unsigned-byte 32) ,(first f))))
                                    fields)
                          (the (unsigned-byte 32)
                               (if (or nil ,@(mapcar (lambda (f)
                                                       `(> ,(first f) ,(1- (ash 1 (third f)))))
                                                     fields))
                                   +enc-refused+
                                   (logior ,(insn-match insn)
                                           ,@(mapcar (lambda (f)
                                                       `(ash ,(first f) ,(second f)))
                                                     fields)))))))))

(define-i4004-encoders)

(defun i4004-emit (code pos byte)
  "Emit one 8-bit opcode/operand byte into vector CODE at POS."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos byte))
  (setf (aref code pos) (logand byte #xFF))
  (+ pos 1))
