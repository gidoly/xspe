;;;; uint64lit.lisp - integer literal emission and C99 promotion edge cases (#3406)

(in-package :core)

(declaim (type (simple-array (unsigned-byte 64) (4)) *u64-in*))
(defparameter *u64-in*
  (make-array 4 :element-type '(unsigned-byte 64)
              :initial-contents '(#x123456789ABCDEF0 #x00000000FFFFFFFF #x8000000000000001 0)))

(declaim (type (simple-array (signed-byte 64) (4)) *s64-in*))
(defparameter *s64-in*
  (make-array 4 :element-type '(signed-byte 64)
              :initial-contents '(-1 -42 -2147483648 2147483647)))

(defun show-hex (label v)
  (declare (type (unsigned-byte 64) v))
  (host-write-string label)
  (host-write-string " = ")
  (host-write-hex v 16)
  (host-newline))

(defun show-dec (label v)
  (declare (type (signed-byte 64) v))
  (host-write-string label)
  (host-write-string " = ")
  (host-write-dec v)
  (host-newline))

(defun test-lit (x s)
  (declare (type (unsigned-byte 64) x) (type (signed-byte 64) s))
  ;; narrow and wide unsigned literals
  (show-hex "mask32" (logand x #xFFFFFFFF))
  (show-hex "add-hi" (wrap 64 (+ x #x100000000)))
  (show-hex "add-chain" (wrap 64 (+ #x80000000 #x80000000 x)))
  (show-hex "sub-chain" (wrap 64 (- 0 1 x)))
  (show-hex "mul-chain" (wrap 64 (* #x10000 #x10000 x)))
  (show-hex "add-left" (wrap 64 (+ #xFF x)))
  (show-hex "add-right" (wrap 64 (+ x #xFF)))
  ;; shifts and dpb across the 32-bit boundary
  (show-hex "dpb-lo" (dpb #xAB (byte 8 4) x))
  (show-hex "dpb-hi" (dpb #xCD (byte 8 36) x))
  (show-hex "ash-hi" (wrap 64 (ash (if (= (logand x 1) 0) 1 3) 40)))
  (show-hex "not-if" (wrap 64 (lognot (if (= (logand x 1) 0) 1 2))))
  ;; signed literals including -1, -42, INT32_MIN, INT32_MAX, and THE constants
  (show-dec "s-neg1" (+ s -1))
  (show-dec "s-neg42" (+ s -42))
  (show-dec "s-i32min" (+ s -2147483648))
  (show-dec "the-s32" (the (signed-byte 32) #xFFFFFFFF))
  (show-hex "the-u32" (the (unsigned-byte 32) 0))
  ;; case with narrow and wide keys
  (show-hex "case"
            (case x
              (0 #x11)
              (#xFFFFFFFF #x22)
              (#x123456789ABCDEF0 #x33)
              (otherwise #x44)))
  ;; 128-bit literal with narrow and wide limbs
  (let ((w (+ (ash (the (unsigned-byte 64) x) 64) #x100000001)))
    (show-hex "w128-lo" (ldb (byte 64 0) w))
    (show-hex "w128-hi" (ldb (byte 64 64) w)))
  nil)

(define-entry main "main" ()
  (test-lit (aref *u64-in* 0) (aref *s64-in* 0))
  (test-lit (aref *u64-in* 1) (aref *s64-in* 2))
  (test-lit (aref *u64-in* 2) (aref *s64-in* 3))
  (test-lit (aref *u64-in* 3) (aref *s64-in* 1))
  nil)
