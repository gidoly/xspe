;;;; model.lisp - .NET CIL models (ecma335, net8), each its own ISA over shared state CIL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(define-model-family cil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-models ()
    "Active CIL models of the build, as keywords, in load order."
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'cil :cpu)))

  (defun cil-model-isa (m)
    "ISA symbol of CIL model M (:net8 -> NET8)."
    (model-isa-of m (intern (symbol-name m) :isa.cil)))

  (defun cil-model-prop (m key &optional (default nil defaultp))
    "Look up property KEY on CIL model M."
    (let ((v (getf (find-model m) key :none)))
      (cond ((not (eq v :none)) v)
            (defaultp default)
            (t (error "CIL model ~(~A~) has no ~S" m key)))))

  (defun cil-model-has (m feature)
    "Return non-nil when CIL model M enables FEATURE."
    (and (member feature (model-features m)) t)))

(defmacro with-cil-model ((m) &body body)
  "Execute BODY with model M's ISA in scope."
  `(with-isa (,(cil-model-isa m)) ,@body))

(defmacro defcilmodel (name &rest props)
  `(progn
     (defmodel ,name :family cil ,@props)
     (defisa ,name :width 48 :endian :little :state cil
       :doc ,(format nil ".NET CIL (ECMA-335 Partition III), model ~(~A~)" name))))
