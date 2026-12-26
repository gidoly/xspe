;;;; lw06_arrays.lisp - global & local typed arrays, aref, setf aref (LHS-before-RHS), length
(in-package :core)

(declaim (type (simple-array (unsigned-byte 8) (8)) *lw-u8*))
(defparameter *lw-u8* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))

(declaim (type (simple-array (unsigned-byte 32) (8)) *lw-u32*))
(defparameter *lw-u32* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 3))

(declaim (type (simple-array (signed-byte 64) (6)) *lw-s64*))
(defparameter *lw-s64* (make-array 6 :element-type '(signed-byte 64) :initial-element -2))

(defun test-global-arrays ()
  (dotimes (i (length *lw-u8*))
    (setf (aref *lw-u8* i) (+ (* i 10) 1))
    (setf (aref *lw-u32* i) (+ (aref *lw-u32* i) (* i 100))))
  (dotimes (i (length *lw-s64*))
    (setf (aref *lw-s64* i) (- (* i 5) 10)))
  (let ((acc 0))
    (declare (type s64 acc))
    (dotimes (i (length *lw-u8*))
      (setq acc (+ acc (aref *lw-u8* i) (aref *lw-u32* i))))
    (dotimes (i (length *lw-s64*) acc)
      (setq acc (+ acc (aref *lw-s64* i))))))

(defun test-setf-order ()
  ;; Strict LHS-before-RHS: index form mutates k BEFORE value form reads k
  (let ((k 1))
    (declare (type s64 k))
    (setf (aref *lw-u32* (progn (setq k 4) 2)) (+ k 50))
    (+ (* (aref *lw-u32* 2) 10) k)))

(defun test-local-array ()
  (let ((a (make-array 5 :element-type '(unsigned-byte 32) :initial-element (+ 3 4))))
    (setf (aref a 0) 100)
    (setf (aref a 4) 200)
    (let ((s 0))
      (declare (type u32 s))
      (dotimes (i (length a) s)
        (setq s (+ s (aref a i)))))))

(define-entry main "main" ()
  (host-write-dec (test-global-arrays)) (host-newline)
  (host-write-dec (test-setf-order)) (host-newline)
  (host-write-udec (test-local-array)) (host-newline)
  nil)
