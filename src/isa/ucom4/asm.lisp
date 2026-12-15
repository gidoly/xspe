;;;; asm.lisp - NEC uCOM-4 assembler from DEFUC encodings and :asm operands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom4)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun uc-same-p (a b)
    (and (symbolp a) (symbolp b) (string= (symbol-name a) (symbol-name b))))

  (defun uc-insn-of (name)
    (or (find name (isa-insn-list 'ucom4) :key #'insn-name :test #'uc-same-p)
        (error "ucom4-assemble: unknown instruction ~S" name)))

  (defun ucom4-insn-size (insn)
    (if (some (lambda (f) (< (second f) 8)) (insn-fields insn)) 2 1))

  (defun uc-form-size (form)
    (cond ((symbolp form) 0)
          ((eq (first form) '.byte) (length (rest form)))
          (t (ucom4-insn-size (uc-insn-of (first form))))))

  (defun ucom4-labels (forms org)
    "Compute label addresses ((label . addr) ...) for FORMS from ORG."
    (let ((addr org) (labels nil))
      (dolist (form forms)
        (when (symbolp form) (push (cons form addr) labels))
        (setq addr (+ addr (uc-form-size form))))
      labels))

  (defun uc-val (v labels form)
    (cond ((integerp v) v)
          ((cdr (assoc v labels :test #'uc-same-p)))
          (t (error "ucom4-assemble ~S: unresolved operand ~S" form v))))

  (defun uc-dpb-field (insn fname val w form)
    (let ((f (find fname (insn-fields insn) :key #'first :test #'uc-same-p)))
      (unless f
        (error "ucom4-assemble ~S: no field ~S" form fname))
      (let ((pos (second f)) (width (third f)))
        (unless (<= 0 val (- (ash 1 width) 1))
          (error "ucom4-assemble ~S: ~D does not fit ~S (~D bits)" form val fname width))
        (dpb val (byte width pos) w))))

  (defun uc-encode-form (form labels)
    (let* ((insn (uc-insn-of (first form)))
           (specs (rest (insn-asm insn)))
           (args (rest form))
           (w (insn-match insn)))
      (unless (= (length specs) (length args))
        (error "ucom4-assemble ~S: expected ~D operands, got ~D"
               form (length specs) (length args)))
      (loop for spec in specs for a in args
            for v = (uc-val a labels form)
            do (cond
                 ((symbolp spec)
                  (setq w (uc-dpb-field insn spec v w form)))
                 ((eq (first spec) :addr11)
                  (unless (<= 0 v #x7FF)
                    (error "ucom4-assemble ~S: address ~X out of 11-bit range" form v))
                  (setq w (uc-dpb-field insn (second spec) (ldb (byte 3 8) v) w form))
                  (setq w (uc-dpb-field insn (third spec) (ldb (byte 8 0) v) w form)))
                 ((eq (first spec) :jcp)
                  (setq w (uc-dpb-field insn (second spec) (ldb (byte 2 4) v) w form))
                  (setq w (uc-dpb-field insn (third spec) (ldb (byte 4 0) v) w form)))
                 (t (error "ucom4-assemble ~S: bad operand spec ~S" form spec))))
      (values w (ucom4-insn-size insn))))

  (defun ucom4-assemble (forms &optional (org 0))
    "Assemble FORMS from ORG into a list of bytes."
    (let ((labels (ucom4-labels forms org)) (out nil))
      (dolist (form forms)
        (unless (symbolp form)
          (if (eq (first form) '.byte)
              (dolist (b (rest form))
                (push (ldb (byte 8 0) (uc-val b labels form)) out))
              (multiple-value-bind (w sz) (uc-encode-form form labels)
                (push (ldb (byte 8 8) w) out)
                (when (= sz 2)
                  (push (ldb (byte 8 0) w) out))))))
      (nreverse out))))
