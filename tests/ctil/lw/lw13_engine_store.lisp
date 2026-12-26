;;;; lw13_engine_store.lisp - multi-entry engine module lowered via lw-lower-engine
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defconstant +eng-cap+ 8)

(defstore est *est*
  (len)
  (vals +eng-cap+ (signed-byte 64)))

(defmacro est (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "EST-~A" slot) :core)))
    (if index-p `(aref (,reader *est*) ,index) `(,reader *est*))))

(define-engine-entry testeng eng-reset "eng_reset" ()
  (setf (est len) 0)
  (dotimes (i +eng-cap+) (setf (est vals i) 0))
  0)

(define-engine-entry testeng eng-push "eng_push" (v)
  (declare (type s64 v))
  (let ((i (est len)))
    (declare (type u32 i))
    (setf (est vals i) v (est len) (+ i 1))
    i))

(define-engine-entry testeng eng-dot "eng_dot" (scale)
  (declare (type s64 scale))
  (let ((s 0))
    (declare (type s64 s))
    (dotimes (i (est len))
      (setq s (+ s (* (est vals i) scale))))
    s))
