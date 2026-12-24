;;;; mathkit.lisp - what <math.h>'s declarations are written with: pairs of doubles, errors, constants.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pair (h l) is the unevaluated sum h + l, |l| at most half a unit of h's last place: some 106 bits, all of
;;;; it binary64 arithmetic. The sum and product that lose nothing are Knuth's two-sum and Dekker's product
;;;; [DEKKER71]; the sums, products and quotients of pairs built on them are the ones of [QD].
;;;;
;;;; The macros here work on variables, and use the temporaries that (WITH-PAIRS ...) declares.

(in-package :libc)

;;; ---- the macros a declaration writes its statements and expressions with ----------------------------------------

(defmacro defstmt (name args &body body)
  "a macro that expands to statements, which a compiler expands too"
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (pushnew ',name *libc-stmt-macros*))
     (defmacro ,name ,args ,@body)))

(defmacro defexpr (name args &body body)
  "a macro that expands to an expression, which a compiler expands too"
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (pushnew ',name *libc-macros*))
     (defmacro ,name ,args ,@body)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (pushnew 'dk *libc-macros*)
  (pushnew 'du *libc-macros*))

(defstmt vars (decls &body body)
  "(vars ((type name...) ...) body...): variables, each a zero at the start"
  `(let ,(loop for (nil . names) in decls append (loop for n in names collect (list n 0)))
     ,@(loop for (type . names) in decls
             collect `(declare (type ,(intern (format nil "LIBC-~A" type) :libc) ,@names)))
     ,@body))

(defstmt with-pairs (&body body)
  `(vars ((double %s %v %p %e %c %ah %al %bh %bl %g %h %i %j %q %r %m)) ,@body))

;;; ---- tests of a value -------------------------------------------------------------------------------------------

(defexpr d-nan (x) `(d/= ,x ,x))
(defexpr d-abs (x) `(dbl (u& (dbits ,x) #x7FFFFFFFFFFFFFFF)))
(defexpr d-neg (x) `(dbl (u^ (dbits ,x) #x8000000000000000)))
(defexpr d-sign (x) "1 if the sign bit is set" `(u>> (dbits ,x) 63))
(defexpr d-inf (x) `(u= (u& (dbits ,x) #x7FFFFFFFFFFFFFFF) #x7FF0000000000000))
(defexpr d-finite (x) `(u< (u& (dbits ,x) #x7FFFFFFFFFFFFFFF) #x7FF0000000000000))
(defexpr d-zero (x) `(u= (u& (dbits ,x) #x7FFFFFFFFFFFFFFF) 0))
(defexpr d-with-sign (x y) "|x| with y's sign"
  `(dbl (u! (u& (dbits ,x) #x7FFFFFFFFFFFFFFF) (u& (dbits ,y) #x8000000000000000))))
(defexpr d-inf-c () `(du #x7FF0000000000000))
(defexpr d-nan-c () `(du #x7FF8000000000000))
(defexpr d-zero-of (s) "the zero of the sign bit S" `(dbl (u<< ,s 63)))
(defexpr d-inf-of (s) "the infinity of the sign bit S" `(dbl (u! (u<< ,s 63) #x7FF0000000000000)))
(defexpr d-2^ (e) "2^e, for a normal one" `(dbl (u<< (i+ ,e 1023) 52)))

;;; ---- errors (math_errhandling is MATH_ERRNO) --------------------------------------------------------------------

(defstmt domain-error ()
  "return the NaN of an invalid argument"
  `(progn (math-errno ,(libc-choice :edom)) (ret (d-nan-c))))

(defstmt pole-error (value) `(progn (math-errno ,(libc-choice :erange)) (ret ,value)))
(defstmt range-error (value) `(progn (math-errno ,(libc-choice :erange)) (ret ,value)))
(defstmt set-range () `(math-errno ,(libc-choice :erange)))
(defstmt set-domain () `(math-errno ,(libc-choice :edom)))

;;; ---- constants --------------------------------------------------------------------------------------------------

(defstmt set-k (h l name)
  "the pair (h l) := the constant NAME (constant-rational's names)"
  (destructuring-bind (hi lo) (fix-dd (constant-fix name))
    `(progn (setq ,h (du ,hi)) (setq ,l (du ,lo)))))

(defstmt set-ratio (h l num den)
  "the pair (h l) := NUM/DEN"
  (destructuring-bind (hi lo) (fix-dd (truncate (ash num +kbits+) den))
    `(progn (setq ,h (du ,hi)) (setq ,l (du ,lo)))))

(defexpr kd (name)
  "the double nearest the constant NAME"
  `(du ,(first (fix-dd (constant-fix name)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fix-part (v k bits last)
    "the double of the K'th group of BITS significant bits of the fixed point V; the LAST one is the rest, rounded"
    (dotimes (i k)
      (let ((drop (- (integer-length v) bits)))
        (setq v (- v (ash (ash v (- drop)) drop)))))
    (let ((drop (- (integer-length v) bits)))
      (rat-dbits (if last v (ash (ash v (- drop)) drop)) (ash 1 +kbits+)))))

(defexpr kpart (name k bits &optional last)
  "a part of the constant NAME, for a reduction: products of it by a small integer are exact"
  `(du ,(fix-part (constant-fix name) k bits last)))

;;; ---- sums and products that lose nothing ------------------------------------------------------------------------

(defstmt two-sum (s e a b)
  "(s e) := a + b exactly"
  `(progn (setq %s (d+ ,a ,b))
          (setq %v (d- %s ,a))
          (setq ,e (d+ (d- ,a (d- %s %v)) (d- ,b %v)))
          (setq ,s %s)))

(defstmt fast-two-sum (s e a b)
  "(s e) := a + b exactly, |a| >= |b|"
  `(progn (setq %s (d+ ,a ,b))
          (setq ,e (d- ,b (d- %s ,a)))
          (setq ,s %s)))

(defstmt two-prod (p e a b)
  "(p e) := a b exactly, |a|, |b| below 2^995 and the product's error no subnormal"
  `(progn (setq %p (d* ,a ,b))
          (setq %c (d* (dk 134217729) ,a))
          (setq %ah (d- %c (d- %c ,a)))
          (setq %al (d- ,a %ah))
          (setq %c (d* (dk 134217729) ,b))
          (setq %bh (d- %c (d- %c ,b)))
          (setq %bl (d- ,b %bh))
          (setq ,e (d+ (d+ (d+ (d- (d* %ah %bh) %p) (d* %ah %bl)) (d* %al %bh)) (d* %al %bl)))
          (setq ,p %p)))

;;; ---- pairs ------------------------------------------------------------------------------------------------------

(defstmt dd+ (rh rl ah al bh bl)
  "(rh rl) := (ah al) + (bh bl)"
  `(progn (two-sum %g %h ,ah ,bh)
          (two-sum %i %j ,al ,bl)
          (setq %h (d+ %h %i))
          (fast-two-sum %g %h %g %h)
          (setq %h (d+ %h %j))
          (fast-two-sum ,rh ,rl %g %h)))

(defstmt dd+d (rh rl ah al b)
  "(rh rl) := (ah al) + b"
  `(progn (two-sum %g %h ,ah ,b)
          (setq %h (d+ %h ,al))
          (fast-two-sum ,rh ,rl %g %h)))

(defstmt dd- (rh rl ah al bh bl)
  `(progn (setq %q (d-neg ,bh))
          (setq %r (d-neg ,bl))
          (dd+ ,rh ,rl ,ah ,al %q %r)))

(defstmt dd* (rh rl ah al bh bl)
  "(rh rl) := (ah al) (bh bl)"
  `(progn (two-prod %g %h ,ah ,bh)
          (setq %h (d+ %h (d+ (d* ,ah ,bl) (d* ,al ,bh))))
          (fast-two-sum ,rh ,rl %g %h)))

(defstmt dd*d (rh rl ah al b)
  "(rh rl) := (ah al) b"
  `(progn (two-prod %g %h ,ah ,b)
          (setq %h (d+ %h (d* ,al ,b)))
          (fast-two-sum ,rh ,rl %g %h)))

(defstmt dd/ (rh rl ah al bh bl)
  "(rh rl) := (ah al) / (bh bl), bh not 0"
  `(progn (setq %q (d/ ,ah ,bh))
          (two-prod %g %h %q ,bh)
          (setq %r (d- (d+ (d- (d- ,ah %g) %h) ,al) (d* %q ,bl)))
          (setq %r (d/ %r ,bh))
          (fast-two-sum ,rh ,rl %q %r)))

(defstmt dd-sqrt (rh rl ah al)
  "(rh rl) := the square root of (ah al) > 0"
  `(progn (setq %q (dsqrt ,ah))
          (two-prod %g %h %q %q)
          (setq %r (d/ (d+ (d- (d- ,ah %g) %h) ,al) (d+ %q %q)))
          (fast-two-sum ,rh ,rl %q %r)))

(defstmt horner (h l zh zl &rest coefficients)
  "(h l) := sum of c_k z^k, z the pair (zh zl), the coefficients (num den) from the highest, in pairs"
  `(progn
     (set-ratio ,h ,l ,@(first coefficients))
     ,@(loop for (num den) in (rest coefficients)
             append `((dd* ,h ,l ,h ,l ,zh ,zl)
                      (set-ratio %i %j ,num ,den)
                      (setq %m %i)
                      (setq %e %j)
                      (dd+ ,h ,l ,h ,l %m %e)))))

(defstmt horner-d (h z &rest coefficients)
  "h := sum of c_k z^k in doubles: the terms too small to need pairs"
  `(progn
     (setq ,h (dk ,@(first coefficients)))
     ,@(loop for c in (rest coefficients) collect `(setq ,h (d+ (d* ,h ,z) (dk ,@c))))))
