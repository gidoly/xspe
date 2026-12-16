;;;; enc.lisp - TI PRU host encoders from DEFPRU encodings and 32-bit LE emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pru-encoder-name (insn-name)
    "Return an interned, exported symbol PRU-ENC/<INSN-NAME> in :isa.pru."
    (let ((sym (intern (format nil "PRU-ENC/~A" insn-name) :isa.pru)))
      (export sym :isa.pru)
      sym)))

(defmacro define-pru-encoders ()
  "Generate host encoder PRU-ENC/<INSN> for every instruction of ISA PRU."
  `(progn
     ,@(loop for insn in (isa-insn-list 'pru)
             for fn = (pru-encoder-name (insn-name insn))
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

(define-pru-encoders)

(defun pru-emit32 (code pos word)
  "Write 32-bit little-endian TI PRU instruction WORD at byte POS in CODE; return (+ pos 4)."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos)       (logand word #xFF)
              (aref code (+ pos 1)) (logand (ash word -8) #xFF)
              (aref code (+ pos 2)) (logand (ash word -16) #xFF)
              (aref code (+ pos 3)) (logand (ash word -24) #xFF))
        (+ pos 4))))

(defun pru-emit-program (words &optional (base 0))
  "Write sequence of 32-bit PRU instruction WORDS into guest memory at byte address BASE."
  (let ((addr base))
    (dolist (w words addr)
      (pru-store 32 addr (wrap 32 w))
      (setq addr (+ addr 4)))))
