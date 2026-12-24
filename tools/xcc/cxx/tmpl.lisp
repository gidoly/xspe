;;;; tmpl.lisp - the C++ checker's templates [N4950] 13
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not written yet: each template is refused.

(in-package :xcc.cxx)

(defarray *deduced* 16)

(defun templates-reset () nil)
(defun check-templates () nil)
(defun dependent-p (ty) (declare (type (unsigned-byte 32) ty)) (and (= ty 0) nil))
(defun check-template (n) (declare (type (unsigned-byte 32) n)) (fail +r-template-form+ n))
(defun class-specialization (e targs n)
  (declare (type (unsigned-byte 32) e targs n))
  (fail +r-template-form+ n)
  (and (= e targs) 0)
  0)
(defun deduce (f args nargs targs n)
  (declare (type (unsigned-byte 32) f args nargs targs n))
  (fail +r-template-form+ n)
  (and (= f args nargs targs) 0)
  0)
(defun substitute-type (ty d) (declare (type (unsigned-byte 32) ty d)) (and (= d 0) 0) ty)
(defun instantiate-function (f targs n)
  (declare (type (unsigned-byte 32) f targs n))
  (fail +r-template-form+ n)
  (and (= targs 0) 0)
  f)
(defun deduction-argument (p x)
  "the type that P is deduced from for the argument X ([temp.deduct.call])"
  (declare (type (unsigned-byte 32) p x))
  (cond ((not (ref-p p)) (strip-top (value-type x)))
        ((and (= (tkind p) +tk-rref+) (= (tkind (elem p)) +tk-auto+) (= (cv (elem p)) 0) (= (xcat x) +lvalue+))
         (lref-to (xty x)))
        (t (xty x))))

(defun deduce-match (p a depth)
  "match the type P, which holds auto, against A: *DEDUCED*"
  (declare (type (unsigned-byte 32) p a depth))
  (let ((k (tkind p)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((> depth 32) nil)
      ((= k +tk-auto+)
       (let ((d (add-cv (strip-cv a) (logandc2 (cv-of a) (cv p)))))
         (declare (type (unsigned-byte 32) d))
         (cond ((= (aref *deduced* 0) 0) (setf (aref *deduced* 0) d) t)
               (t (= (aref *deduced* 0) d)))))
      ((= k +tk-ptr+) (and (ptr-p a) (deduce-match (elem p) (elem a) (+ depth 1))))
      ((or (= k +tk-lref+) (= k +tk-rref+)) nil)
      (t nil))))
