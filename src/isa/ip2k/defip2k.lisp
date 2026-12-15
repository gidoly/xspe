;;;; defip2k.lisp - Ubicom IP2K 16-bit MSB-first encoding formatter and DEFIP2K macro.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ip2k-unit-string (unit width)
    (cond ((integerp unit)
           (unless (<= 0 unit (1- (ash 1 width)))
             (error "defip2k: ~D does not fit ~D bits" unit width))
           (format nil "~v,'0B" width unit))
          ((symbolp unit)
           (format nil "~(~A~):~D" unit width))
          (t (error "defip2k: bad encoding unit ~S" unit))))

  (defun ip2k-widths-for (fmt)
    (ecase fmt
      (:cjp '(3 13))
      (:bit '(4 3 9))
      (:lit '(4 4 8))
      (:fr  '(6 1 9))
      (:sys '(6 10))
      (:p3  '(6 7 3))
      (:spd '(8 8))))

  (defun ip2k-encoding (spec)
    "Build 16-bit MSB-first encoding string from SPEC."
    (let* ((fmt (first spec))
           (units (rest spec))
           (widths (ip2k-widths-for fmt)))
      (unless (= (length units) (length widths))
        (error "defip2k: format ~S expects ~D units, got ~S" fmt (length widths) spec))
      (format nil "~{~A~^ | ~}" (mapcar #'ip2k-unit-string units widths)))))

(defmacro defip2k (name spec &rest options-and-body)
  "Define an IP2K instruction with 16-bit encoding SPEC and options (:asm, :doc, :feature)."
  (let ((opts nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    `(definsn ip2k ,name ,(ip2k-encoding spec) ,@opts
       (block ip2k-sem ,@body 0))))
