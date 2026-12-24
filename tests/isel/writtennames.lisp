;;;; writtennames.lisp - a form that a build writes into a file, and what the kit reads there (WRITTEN-NAMES, cmake/pixelnodes.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A symbol without a home gets a name when it is written. A name that the form has already would hide that one's value, so each form
;;;; here has such names, bound outside and read inside a binding of a symbol without a home: written and read again, its value is
;;;; the value of the form itself.

(in-package :isel)

(defun wn-read-again (form)
  "FORM as it stands in a file, read"
  (let ((*package* (find-package :core))) (read-from-string (format nil "~S" (written-names form)))))

(defun wn-nest (n)
  "N names of the form's own, %N0 and on, bound, and in them N bindings of symbols without a home, each made of all that is outside it"
  (let* ((own (loop for i below n collect (intern (format nil "%N~D" i) :core)))
         (body (cons 'list own)))
    (dotimes (i n)
      (let ((g (gensym))) (setq body `(let ((,g (+ ,i ,(nth i own)))) (cons ,g (cons (* 2 ,(nth (- n 1 i) own)) ,body))))))
    `(let ,(loop for s in own for i from 0 collect (list s (+ 100 (* 10 i)))) ,body)))

(dolist (n '(1 2 5 12))
  (let* ((form (wn-nest n)) (want (eval form)) (got (eval (wn-read-again form))))
    (format t "~D names, ~D bindings: ~:[DIFFERENT: ~S, not ~S~;the same~]~%" n n (equal want got) got want)))
(let ((form (wn-nest 3)))
  (format t "the same text twice: ~:[NO~;yes~]~%" (equal (format nil "~S" (written-names form)) (format nil "~S" (written-names form)))))
