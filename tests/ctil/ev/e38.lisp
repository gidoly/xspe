;;;; e38.lisp - defstruct, accessors, setf, :include inheritance, typep, type-of, copy-structure, prin1
(defstruct pt
  (x 10)
  (y 20))

(defstruct (pt3 (:include pt))
  (z 30))

(defstruct empty-st)

(defvar *sp-pt* nil)
(defun read-special-pt (*sp-pt*)
  (declare (type pt *sp-pt*))
  (+ (pt-x *sp-pt*) (pt-y *sp-pt*)))

(let* ((a (make-pt :y 99))
       (b (make-pt3 :x 1 :y 2 :z 3))
       (c (copy-pt3 b))
       (e (make-empty-st)))
  (setf (pt-x a) 42)
  (setf (pt3-z c) 77)
  (print (list (pt-x a) (pt-y a)))
  (print (list (pt-x b) (pt-y b) (pt3-z b)))
  (print (list (pt-x c) (pt-y c) (pt3-z c)))
  (print (list (pt-p a) (pt3-p a) (pt-p b) (pt3-p b) (pt-p 123) (empty-st-p e)))
  (print (list (typep a 'pt) (typep b 'pt) (typep b 'pt3) (typep a 'pt3) (typep e 'empty-st)))
  (print (list (type-of a) (type-of b) (type-of e)))
  (print (read-special-pt a))
  (prin1 a)
  (prin1 e)
  (terpri))
