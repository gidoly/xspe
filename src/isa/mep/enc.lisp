;;;; enc.lisp - Toshiba MeP host encoders from DEFMEP encodings and 16/32-bit LE emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

(defconstant +enc-refused+ #xFFFFFFFF)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mep-encoder-name (insn-name)
    "Return an interned, exported symbol MEP-ENC/<INSN-NAME> in :isa.mep."
    (let ((sym (intern (format nil "MEP-ENC/~A" insn-name) :isa.mep)))
      (export sym :isa.mep)
      sym)))

(defmacro define-mep-encoders ()
  "Generate host encoder MEP-ENC/<INSN> for every instruction of ISA MEP."
  `(progn
     ,@(loop for insn in (isa-insn-list 'mep)
             for fn = (mep-encoder-name (insn-name insn))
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

(define-mep-encoders)

(defun mep-emit16 (code pos word)
  "Write 16-bit LE MeP halfword (high 16 bits of unified WORD) at byte POS; return (+ pos 2)."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos)       (logand (ash word -16) #xFF)
              (aref code (+ pos 1)) (logand (ash word -24) #xFF))
        (+ pos 2))))

(defun mep-emit32 (code pos word)
  "Write 32-bit MeP instruction (hw LE then ext LE) at byte POS; return (+ pos 4)."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos)       (logand (ash word -16) #xFF)
              (aref code (+ pos 1)) (logand (ash word -24) #xFF)
              (aref code (+ pos 2)) (logand word #xFF)
              (aref code (+ pos 3)) (logand (ash word -8) #xFF))
        (+ pos 4))))

(defun mep-emit (code pos word)
  "Emit unified 32-bit MeP WORD (2 bytes for maj 0..B, 4 bytes for maj C..F); return next POS."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (if (>= (ash word -28) #xC)
          (mep-emit32 code pos word)
          (mep-emit16 code pos word))))
