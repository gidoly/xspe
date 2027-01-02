;;;; x80diff.lisp - the IEEE primitives on the x87's double extended format against this machine's x87.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The cases x80diff.c had the host's x87 compute (x80cases.lisp, loaded
;;;; before this file): each primitive on :ext80, :ext80/p24 and :ext80/p53
;;;; (the precision control), its result and its fflags (tininess after
;;;; rounding) compared. A NaN result is checked to be a NaN only: which NaN
;;;; the x87 gives is the ISA's rule (src/isa/x86/x87.lisp). core_x80diff
;;;; evaluates the reference (ctil --eval); lower_x80diff runs it as C.
;;;; Prints the cases per operation and the differences, if any.
(in-package :core)

(defvar *x80-seen* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 32) (16)) *x80-seen*))

;; one operation of the precision FMT: its result (WHAT 0) or its flags
(defmacro x80-ops (fmt)
  (flet ((both (op &rest args)
           `(if (= what 0) (,op ,fmt rm ,@args) (fflags ,op ,fmt rm ,@args))))
    `(case op
       (0 ,(both 'fadd 'a 'b))
       (1 ,(both 'fsub 'a 'b))
       (2 ,(both 'fmul 'a 'b))
       (3 ,(both 'fdiv 'a 'b))
       (t ,(both 'fsqrt 'a)))))

(defun x80-op (op prec rm a b what)
  (declare (type (unsigned-byte 80) a b) (type u8 op) (type u2 prec) (type u3 rm what))
  (cond ((< op 5)
         (case prec
           (0 (x80-ops :ext80))
           (1 (x80-ops :ext80/p24))
           (t (x80-ops :ext80/p53))))
        ((= op 5) (if (= what 0) (fround-int :ext80 rm a) (fflags fround-int :ext80 rm a)))
        ((= op 6) (if (= what 0) (fcvt :f64 :ext80 rm a) (fflags fcvt :f64 :ext80 rm a)))
        ((= op 7) (if (= what 0) (fcvt :f32 :ext80 rm a) (fflags fcvt :f32 :ext80 rm a)))
        ((= op 8) (let ((d (wrap 64 a))) (if (= what 0) (fcvt :ext80 :f64 rm d) (fflags fcvt :ext80 :f64 rm d))))
        ((= op 9) (let ((s (wrap 32 a))) (if (= what 0) (fcvt :ext80 :f32 rm s) (fflags fcvt :ext80 :f32 rm s))))
        (t (let ((i (sext 64 (wrap 64 a)))) (if (= what 0) (int-to-f :ext80 rm i) (fflags int-to-f :ext80 rm i))))))

(defun x80-nan-p (op x)
  "is X, the result of OP, a NaN of its format"
  (declare (type u8 op) (type (unsigned-byte 80) x))
  (case op
    (6 (fnan-p :f64 (wrap 64 x)))
    (7 (fnan-p :f32 (wrap 32 x)))
    (t (fnan-p :ext80 x))))

(defun x80-show (c what got want)
  (host-write-string "case ")
  (host-write-dec c)
  (host-write-string (if (= what 0) " result " " flags "))
  (host-write-hex (wrap 16 (ash got -64)) 4)
  (host-write-string ":")
  (host-write-hex (wrap 64 got) 16)
  (host-write-string ", the x87 ")
  (host-write-hex (wrap 16 (ash want -64)) 4)
  (host-write-string ":")
  (host-write-hex (wrap 64 want) 16)
  (host-newline))

(define-entry main "main" ()
  (let ((bad 0) (shown 0))
    (dotimes (c +x80-ncases+)
      (let* ((base (* c 10))
             (op (aref *x80-cases* base)) (prec (aref *x80-cases* (+ base 1)))
             (rm (aref *x80-cases* (+ base 2)))
             (a (logior (ash (wrap 16 (aref *x80-cases* (+ base 3))) 64) (aref *x80-cases* (+ base 4))))
             (b (logior (ash (wrap 16 (aref *x80-cases* (+ base 5))) 64) (aref *x80-cases* (+ base 6))))
             (want (logior (ash (wrap 16 (aref *x80-cases* (+ base 7))) 64) (aref *x80-cases* (+ base 8))))
             (wantf (aref *x80-cases* (+ base 9)))
             (r (x80-op op prec rm a b 0))
             (f (x80-op op prec rm a b 1))
             (diff 0))
        (setf (aref *x80-seen* op) (+ (aref *x80-seen* op) 1))
        (unless (if (x80-nan-p op want) (x80-nan-p op r) (= r want))
          (setq diff 1)
          (when (< shown 20) (setq shown (+ shown 1)) (x80-show c 0 r want)))
        (unless (= f wantf)
          (setq diff 1)
          (when (< shown 20) (setq shown (+ shown 1)) (x80-show c 1 f wantf)))
        (setq bad (+ bad diff))))
    (host-write-string "cases per operation:")
    (dotimes (op 11)
      (host-write-string " ")
      (host-write-dec (aref *x80-seen* op)))
    (host-newline)
    (host-write-dec +x80-ncases+)
    (host-write-string " cases, ")
    (host-write-dec bad)
    (host-write-string " differ")
    (host-newline)))

#-ctil (main)
