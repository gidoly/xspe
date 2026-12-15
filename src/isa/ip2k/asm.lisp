;;;; asm.lisp - Ubicom IP2K assembler from DEFIP2K encodings and :asm operands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ip2k-same-p (a b)
    (and (symbolp a) (symbolp b) (string= (symbol-name a) (symbol-name b))))

  (defun ip2k-insn-of (name)
    (or (find name (isa-insn-list 'ip2k) :key #'insn-name :test #'ip2k-same-p)
        (error "ip2k-assemble: unknown instruction ~S" name)))

  (defun ip2k-form-size (form)
    (cond ((symbolp form) 0)
          ((eq (first form) '.word) (length (rest form)))
          (t 1)))

  (defun ip2k-labels (forms &optional (org 0))
    "Compute label word addresses ((label . word-addr) ...) for FORMS from ORG."
    (let ((addr org) (labels nil))
      (dolist (form forms)
        (when (symbolp form) (push (cons form addr) labels))
        (setq addr (+ addr (ip2k-form-size form))))
      labels))

  (defun ip2k-val (v labels form)
    (cond ((integerp v) v)
          ((symbolp v)
           (let ((name (symbol-name v)))
             (cond ((string= name "C") 0)
                   ((string= name "DC") 1)
                   ((string= name "Z") 2)
                   ((string= name "BO") 3)
                   ((string= name "WD") 4)
                   ((string= name "STATUS") #x0B)
                   ((string= name "W") #x0A)
                   ((string= name "PCL") #x09)
                   ((string= name "PCH") #x08)
                   ((string= name "IPH") #x04)
                   ((string= name "IPL") #x05)
                   ((string= name "SPH") #x06)
                   ((string= name "SPL") #x07)
                   ((string= name "DPH") #x0C)
                   ((string= name "DPL") #x0D)
                   ((string= name "MULH") #x0F)
                   ((string= name "(IP)") 0)
                   ((cdr (assoc v labels :test #'ip2k-same-p)))
                   (t (error "ip2k-assemble ~S: unresolved operand ~S" form v)))))
          (t (error "ip2k-assemble ~S: bad operand ~S" form v))))

  (defun ip2k-dpb-field (insn fname val w form &optional signed)
    (let ((f (find fname (insn-fields insn) :key #'first :test #'ip2k-same-p)))
      (unless f
        (error "ip2k-assemble ~S: no field ~S" form fname))
      (let ((pos (second f)) (width (third f)))
        (unless (if signed
                    (<= (- (ash 1 (1- width))) val (1- (ash 1 (1- width))))
                    (<= 0 val (1- (ash 1 width))))
          (error "ip2k-assemble ~S: ~D does not fit ~S (~D bits)" form val fname width))
        (dpb (ldb (byte width 0) val) (byte width pos) w))))

  (defun ip2k-encode-form (form labels)
    (let* ((op (first form))
           (args (rest form))
           (insn (ip2k-insn-of op))
           (specs (insn-asm insn))
           (w (insn-match insn)))
      (unless (= (length specs) (length args))
        (error "ip2k-assemble ~S: expected ~D operands, got ~D"
               form (length specs) (length args)))
      (loop for spec in specs for a in args do
        (let ((v (ip2k-val a labels form)))
          (cond
            ((ip2k-same-p spec 'addr16cjp)
             (setq w (ip2k-dpb-field insn spec (logand v #x1FFF) w form)))
            ((ip2k-same-p spec 'addr16p)
             (let ((pg (if (symbolp a) (ldb (byte 3 13) v) v)))
               (setq w (ip2k-dpb-field insn spec pg w form))))
            ((ip2k-same-p spec 'lit8)
             (setq w (ip2k-dpb-field insn spec v w form (< v 0))))
            (t
             (setq w (ip2k-dpb-field insn spec v w form))))))
      w))

  (defun ip2k-assemble (forms &optional (org 0))
    "Assemble FORMS from word address ORG into big-endian bytes."
    (let ((labels (ip2k-labels forms org)) (out nil))
      (dolist (form forms)
        (unless (symbolp form)
          (if (eq (first form) '.word)
              (dolist (wd (rest form))
                (let ((v (ip2k-val wd labels form)))
                  (push (ldb (byte 8 8) v) out)
                  (push (ldb (byte 8 0) v) out)))
              (let ((w (ip2k-encode-form form labels)))
                (push (ldb (byte 8 8) w) out)
                (push (ldb (byte 8 0) w) out)))))
      (nreverse out))))
