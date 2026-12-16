;;;; asm.lisp - Compile-time Microchip PIC 14-bit assembler and program loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pic-sym= (a b)
    (and (symbolp a) (symbolp b) (string-equal (symbol-name a) (symbol-name b))))

  (defun pic-find-insn (op)
    (or (find op (isa-insn-list 'pic) :key #'insn-name :test #'pic-sym=)
        (error "pic-assemble: unknown instruction ~S" op)))

  (defun pic-sfr-or-dir (v)
    (when (symbolp v)
      (let ((n (string-upcase (symbol-name v))))
        (cond ((string= n "W") 0)
              ((string= n "F") 1)
              ((string= n "INDF") #x00)
              ((string= n "PCL") #x02)
              ((string= n "STATUS") #x03)
              ((string= n "FSR") #x04)
              ((string= n "BSR") #x08)
              ((string= n "PCLATH") #x0A)
              ((string= n "INTCON") #x0B)
              ((string= n "C") 0)
              ((string= n "DC") 1)
              ((string= n "Z") 2)
              ((string= n "IRP") 7)
              (t nil)))))

  (defun pic-eval-operand (v labels form)
    (cond ((integerp v) v)
          ((pic-sfr-or-dir v))
          ((and (symbolp v) (cdr (assoc v labels :test #'pic-sym=))))
          (t (error "pic-assemble ~S: unresolved operand ~S" form v))))

  (defun pic-put-field (insn fname val w form &optional signed)
    (let ((fld (find fname (insn-fields insn) :key #'first :test #'pic-sym=)))
      (unless fld (error "pic-assemble ~S: missing field ~S" form fname))
      (let ((pos (second fld)) (width (third fld)))
        (unless (if signed
                    (<= (- (ash 1 (1- width))) val (1- (ash 1 (1- width))))
                    (<= 0 val (1- (ash 1 width))))
          (error "pic-assemble ~S: ~D does not fit ~S (~D bits)" form val fname width))
        (dpb (ldb (byte width 0) val) (byte width pos) w))))

  (defun pic-assemble-form (form pc labels)
    (let* ((op (first form))
           (args (rest form))
           (insn (pic-find-insn op))
           (specs (insn-asm insn))
           (w (insn-match insn)))
      (unless (= (length specs) (length args))
        (error "pic-assemble ~S: expected ~D operands, got ~D"
               form (length specs) (length args)))
      (loop for spec in specs for a in args do
        (cond
          ((and (consp spec) (pic-sym= (first spec) 's9))
           (let* ((raw (if (symbolp a)
                           (- (pic-eval-operand a labels form) (1+ pc))
                           a)))
             (setq w (pic-put-field insn (second spec) raw w form t))))
          ((and (member op '(call goto) :test #'pic-sym=) (pic-sym= spec 'k))
           (let ((target (logand (pic-eval-operand a labels form) #x7FF)))
             (setq w (pic-put-field insn 'k target w form))))
          (t
           (let ((val (pic-eval-operand a labels form)))
             (setq w (pic-put-field insn spec val w form (< val 0)))))))
      (logand w #x3FFF)))

  (defun pic-assemble (forms &optional (org 0))
    "Assemble FORMS from word address ORG into a list of 14-bit instruction words."
    (let ((pc org) (labels nil) (words nil))
      (dolist (form forms)
        (cond ((symbolp form) (push (cons form pc) labels))
              ((eq (first form) '.word) (incf pc (length (rest form))))
              (t (incf pc))))
      (setq pc org)
      (dolist (form forms (nreverse words))
        (cond ((symbolp form))
              ((eq (first form) '.word)
               (dolist (x (rest form))
                 (push (logand (pic-eval-operand x labels form) #x3FFF) words)
                 (incf pc)))
              (t
               (push (pic-assemble-form form pc labels) words)
               (incf pc)))))))

(defun pic-load-program (words &optional (org 0))
  "Write sequence WORDS of 14-bit instruction words into guest program memory starting at word address ORG."
  (declare (type (unsigned-byte 16) org))
  (with-isa (pic)
    (dotimes (i (length words))
      (set-mem 16 (ash (+ org i) 1) (logand (aref words i) #x3FFF))))
  0)
