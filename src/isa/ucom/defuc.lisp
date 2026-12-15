;;;; defuc.lisp - uCOM-4 encodings in CGEN MSB-first format and DEFUC, an instruction with its semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instruction words are 16 bits: (op << 8) | arg. Fetch reads a single
;;;; 16-bit word, so CGEN's insn-lsb0? #f bit 0 is bit 15 of the word.

(in-package :isa.ucom)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun uc-unit-string (unit width)
    "UNIT of WIDTH bits as an encoding string's part."
    (flet ((part (v w)
             (cond ((integerp v)
                    (unless (< v (ash 1 w))
                      (error "defuc: ~D does not fit ~D bits" v w))
                    (format nil "~v,'0B" w v))
                   ((and (symbolp v) (string= (symbol-name v) "_"))
                    (make-string w :initial-element #\-))
                   ((symbolp v)
                    (format nil "~(~A~):~D" v w))
                   (t (error "defuc: bad part ~S" v)))))
      (if (consp unit)
          (progn
            (unless (= (reduce #'+ unit :key #'second) width)
              (error "defuc: the unit ~S is not ~D bits" unit width))
            (format nil "~{~A~^ ~}"
                    (mapcar (lambda (p) (part (first p) (second p))) unit)))
          (part unit width))))

  (defun uc-encoding (spec)
    "16-bit encoding string of SPEC ((:b1 u0 u1) or (:b2 u0 u1 u2))."
    (let* ((fmt (first spec))
           (units (rest spec))
           (widths (ecase fmt
                     (:b1 '(4 4))
                     (:b2 '(4 4 8)))))
      (unless (= (length units) (length widths))
        (error "defuc: format ~S expects ~D units, got ~S"
               fmt (length widths) spec))
      (let ((parts (mapcar #'uc-unit-string units widths)))
        (when (eq fmt :b1)
          (setq parts (append parts (list "--------"))))
        (format nil "~{~A~^ | ~}" parts)))))

(defmacro defuc (name spec &rest options-and-body)
  "Define a uCOM-4 instruction with encoding SPEC and options (:asm, :doc, :feature)."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn ucom ,name ,(uc-encoding spec) ,@opts
       (block uc-sem ,@body 0))))
