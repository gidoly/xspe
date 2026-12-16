;;;; src/isa/ceva/cevax/enc.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defconstant +enc-refused+ #xFFFFFFFF)

(defun cevax-emit (code pos word)
  "Write 16-bit little-endian WORD into CODE at byte POS; return (+ pos 2) or POS if refused."
  (declare (type (simple-array (unsigned-byte 8) (*)) code)
           (type (unsigned-byte 32) pos word))
  (if (= word +enc-refused+)
      pos
      (progn
        (setf (aref code pos) (logand word #xFF)
              (aref code (+ pos 1)) (logand (ash word -8) #xFF))
        (+ pos 2))))

(defun cevax-enc-mov-imm32-reg (val reg &optional parallel)
  "Encode 4-cell SC.mov #imm32,vu_reg (codec.py enc_vu)."
  (declare (type (unsigned-byte 32) val reg))
  (let ((op (logior (if (/= (logand val #x800) 0) #xB3B5 #xB3B4)
                    (if parallel #x4000 0))))
    (list (logior #xF800 (logand (ash val -28) #xF))
          (logand (ash val -12) #xFFFF)
          op
          (logior (ash (logand val #x7FF) 5) (logand reg #x1F)))))

(defun cevax-enc-mov-imm32-a (val n &optional unsigned parallel)
  "Encode 4-cell S.mov{u} #imm32,aN (codec.py enc_movacc)."
  (declare (type (unsigned-byte 32) val n))
  (let* ((u (if unsigned 1 0))
         (pay (logior (ash (logand (ash val -8) 3) 14)
                      (ash u 13)
                      (ash 1 12)
                      (ash (logand n #xF) 8)
                      (logand val #xFF)))
         (op (logior #x8DEC
                     (logand (ash val -10) 1)
                     (if parallel #x4000 0))))
    (list (logior #xF800 (logand (ash val -27) #x1F))
          (logand (ash val -11) #xFFFF)
          op
          pay)))

(defun cevax-enc-br (addr &key (pred #x1F) taken call (ds 0) parallel)
  "Encode 4-cell SQ.br / SQ.call absolute 32-bit even byte ADDR."
  (declare (type (unsigned-byte 32) addr pred ds))
  (let ((op (logior (if call #x9B60 (logior #x9B00 (if taken #x20 0)))
                    (if parallel #x4000 0))))
    (list #xF800
          (logand (ash addr -15) #xFFFF)
          (logior op (logand (ash addr -10) #x1F))
          (logior (ash (logand (ash addr -1) #x1FF) 7)
                  (ash (logand ds 3) 5)
                  (logand pred #x1F)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cevax-encoder-name (insn-name)
    (let ((sym (intern (format nil "CEVAX-ENC/~A" insn-name) :isa.ceva)))
      (export sym :isa.ceva)
      sym)))

(defmacro define-cevax-encoders ()
  "Generate host primary-word encoder CEVAX-ENC/<INSN> for every CEVA-X definsn."
  `(progn
     ,@(loop for insn in (isa-insn-list 'ceva)
             for fn = (cevax-encoder-name (insn-name insn))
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

(define-cevax-encoders)
