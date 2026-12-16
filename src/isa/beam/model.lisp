;;;; model.lisp - Erlang/OTP BEAM edition models (otp24, otp27) over shared state BEAM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(define-model-family beam)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun beam-models ()
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'beam :cpu)))

  (defun beam-model-isa (m)
    (model-isa-of m (intern (symbol-name m) :isa.beam)))

  (defun beam-model-prop (m key &optional (default nil defaultp))
    (let ((v (getf (find-model m) key :none)))
      (cond ((not (eq v :none)) v)
            (defaultp default)
            (t (error "BEAM model ~(~A~) has no ~S" m key)))))

  (defun beam-model-has (m feature)
    (and (member feature (model-features m)) t)))

(defmacro with-beam-model ((m) &body body)
  `(with-isa (,(beam-model-isa m)) ,@body))

(defmacro defbeammodel (name &rest props)
  `(progn
     (defmodel ,name :family beam ,@props)
     (defisa ,name :width 64 :endian :little :state beam
       :doc ,(format nil "Erlang BEAM VM bytecode, model ~(~A~)" name))))
