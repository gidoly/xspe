;;;; defst.lisp - Xstormy16 encodings in CGEN MSB-first format and DEFST, an instruction with its semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instruction words are 16 bits (followed by a 16-bit immediate/address word
;;;; for 32-bit instructions). Fetch reads two little-endian 16-bit halfwords
;;;; (w0 at PC, w1 at PC+2) as (logior (ash w0 16) w1), so CGEN's insn-lsb0? #f
;;;; bit 0 is bit 31 of the 32-bit normalized word.

(in-package :isa.xstormy16)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun st-unit-string (unit width)
    "UNIT of WIDTH bits as an encoding string's part."
    (flet ((part (v w)
             (cond ((integerp v)
                    (unless (< v (ash 1 w))
                      (error "defst: ~D does not fit ~D bits" v w))
                    (format nil "~v,'0B" w v))
                   ((and (symbolp v) (string= (symbol-name v) "_"))
                    (make-string w :initial-element #\-))
                   ((symbolp v)
                    (format nil "~(~A~):~D" v w))
                   (t (error "defst: bad part ~S" v)))))
      (if (consp unit)
          (progn
            (unless (= (reduce #'+ unit :key #'second) width)
              (error "defst: the unit ~S is not ~D bits" unit width))
            (format nil "~{~A~^ ~}"
                    (mapcar (lambda (p) (part (first p) (second p))) unit)))
          (part unit width))))

  (defun st-encoding (spec)
    "32-bit encoding string of SPEC ((:w16 u0 u1 u2 u3) or (:w32 u0 u1 u2 u3 u4))."
    (let* ((fmt (first spec))
           (units (rest spec))
           (widths (ecase fmt
                     (:w16 '(4 4 4 4))
                     (:w32 '(4 4 4 4 16)))))
      (unless (= (length units) (length widths))
        (error "defst: format ~S expects ~D units, got ~S"
               fmt (length widths) spec))
      (let ((parts (mapcar #'st-unit-string units widths)))
        (when (eq fmt :w16)
          (setq parts (append parts (list "----------------"))))
        (format nil "~{~A~^ | ~}" parts)))))

(defmacro defst (name spec &rest options-and-body)
  "Define a Xstormy16 instruction with encoding SPEC and options (:asm, :doc, :feature)."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn xstormy16 ,name ,(st-encoding spec) ,@opts
       (block st-sem ,@body 0))))
