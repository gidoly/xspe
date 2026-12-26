;;;; lw03_defun_nested.lisp - multi-defun, recursion, nested calls, THE assertions
(in-package :core)

(defun fact (n)
  (declare (type s64 n))
  (if (<= n 1)
      1
      (* n (fact (- n 1)))))

(defun fib (n)
  (declare (type s64 n))
  (if (< n 2)
      n
      (+ (fib (- n 1)) (fib (- n 2)))))

(defun combine (a b c)
  (declare (type s64 a b c))
  (+ (the s64 (* a 100)) (the s64 (* b 10)) c))

(define-entry main "main" ()
  (host-write-dec (fact 6)) (host-newline)
  (host-write-dec (fib 10)) (host-newline)
  (host-write-dec (combine (fact 4) (fib 6) (+ 1 2))) (host-newline)
  nil)
