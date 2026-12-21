;; lowered after basic.lisp, under two collection schedules (tests/gcnames.cmake): a function whose parameter
;; and local are gensyms, made when the macro is expanded

(in-package :core)

(defmacro define-sum-twice (name)
  (let ((x (gensym "X")) (s (gensym "S")))
    `(defun ,name (,x)
       (declare (type (unsigned-byte 16) ,x))
       (let ((,s (+ ,x ,x)))
         (host-write-dec ,s)
         (host-newline)
         ,s))))

(defun fmt-edge-check (x)
  (declare (type (unsigned-byte 16) x))
  (let ((neg (the (signed-byte 64) -1))
        (hex (the (unsigned-byte 64) #x10))
        (wide (the (unsigned-byte 64) #xffffffffffffffff)))
    (+ x (- neg neg) (- hex hex) (- wide wide))))

(defun single-pass-check (x)
  "Non-recursive let/let* with constant init: exercises store_seed and single-pass lower_spec."
  (declare (type (unsigned-byte 16) x))
  (let ((k 0))
    (let* ((a (+ x k)) (b (+ a (fmt-edge-check 0))))
      b)))

(define-sum-twice sum-twice)
(define-entry gcnames "gcnames" () (sum-twice (single-pass-check 21)))
