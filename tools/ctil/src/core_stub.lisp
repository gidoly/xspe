;;;; core_stub.lisp - minimal :CORE vocabulary stub for standalone self-hosted ctil
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :core (:use :cl)
  (:export #:u8 #:u16 #:u32 #:u64 #:s8 #:s16 #:s32 #:s64
           #:defstore #:define-engine-entry #:define-entry #:defhost
           #:*ctil-engines* #:*ctil-hosts* #:%engine))
(in-package :core)

(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype s8 () '(signed-byte 8))
(deftype s16 () '(signed-byte 16))
(deftype s32 () '(signed-byte 32))
(deftype s64 () '(signed-byte 64))

(defun %engine (x) (declare (ignore x)) nil)
(defvar *ctil-hosts* nil)
(defvar *ctil-engines* nil)

(defmacro defhost (name params result &body reference)
  `(progn
     (setq *ctil-hosts* (cons (list ',name ',params ',result)
                              (remove ',name *ctil-hosts* :key #'car)))
     (defun ,name ,(mapcar #'car params)
       (declare (ignorable ,@(mapcar #'car params)))
       ,@(or reference '(nil)))))

(defmacro define-entry (name cname params &body body)
  (declare (ignore cname))
  `(defun ,name ,params ,@body))

(defmacro define-engine-entry (engine name c-name lambda-list &body body)
  `(progn
     (let ((e (assoc ',engine *ctil-engines*)))
       (unless e
         (setq e (list ',engine))
         (setq *ctil-engines* (cons e *ctil-engines*)))
       (rplacd e (cons (cons ',name ,c-name)
                       (remove ',name (cdr e) :key #'car))))
     (defun ,name ,lambda-list ,@body)))

(defmacro defstore (name var &rest slots)
  (let ((sforms
          (mapcar (lambda (s)
                    (let* ((sn (car s)) (sz (cadr s))
                           (ty (or (caddr s) '(unsigned-byte 32))))
                      (if sz
                          (let ((n (symbol-value sz)))
                            `(,sn nil :type (simple-array ,ty (,n))))
                          `(,sn 0 :type ,ty))))
                  slots)))
    `(progn
       (defstruct (,name (:conc-name ,(intern (format nil "~A-" name)))) ,@sforms)
       (declaim (type ,name ,var))
       (defvar ,var nil))))
