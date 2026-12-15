;;;; defiq.lisp - IQ2000/IQ10 encodings in CGEN MSB-first format and DEFIQ macro.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun iq-unit-string (unit width)
    "UNIT of WIDTH bits as an encoding string part."
    (flet ((part (v w)
             (cond ((integerp v)
                    (unless (<= 0 v (1- (ash 1 w)))
                      (error "defiq: ~D does not fit ~D bits" v w))
                    (format nil "~v,'0B" w v))
                   ((and (symbolp v) (string= (symbol-name v) "_"))
                    (make-string w :initial-element #\-))
                   ((symbolp v)
                    (format nil "~(~A~):~D" v w))
                   (t (error "defiq: bad part ~S" v)))))
      (if (consp unit)
          (progn
            (unless (= (reduce #'+ unit :key #'second) width)
              (error "defiq: unit ~S is not ~D bits" unit width))
            (format nil "~{~A~^ ~}"
                    (mapcar (lambda (p) (part (first p) (second p))) unit)))
          (part unit width))))

  (defun iq-widths-for (fmt)
    (ecase fmt
      (:r    '(6 5 5 5 5 6))
      (:i    '(6 5 5 16))
      (:j    '(6 10 16))
      (:cm   '(6 5 5 5 3 2 6))
      (:cop  '(6 5 5 5 11))
      (:dma  '(6 5 5 7 9))
      (:dmai '(6 5 5 5 3 8))
      (:cam  '(6 5 5 5 5 3 3))
      (:sys  '(6 20 6))
      (:cm3  '(6 5 5 5 3 2 4 2))
      (:cm4  '(6 5 5 5 3 2 3 3))
      (:ram  '(6 5 5 5 5 1 5))
      (:mrgb '(6 5 5 5 1 4 6))
      (:rfe  '(6 1 19 6))))

  (defun iq-encoding (spec)
    "32-bit MSB-first encoding string from format SPEC."
    (let* ((fmt (first spec))
           (units (rest spec))
           (widths (iq-widths-for fmt)))
      (unless (= (length units) (length widths))
        (error "defiq: format ~S expects ~D units, got ~S"
               fmt (length widths) spec))
      (format nil "~{~A~^ | ~}" (mapcar #'iq-unit-string units widths)))))

(defmacro defiq (name spec &rest options-and-body)
  "Define an IQ2000/IQ10 instruction with encoding SPEC and options (:asm, :doc, :feature)."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn iq2000 ,name ,(iq-encoding spec) ,@opts
       (block iq-sem ,@body 0))))
