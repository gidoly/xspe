;;;; mathform.lisp - the words of the declarations that compute: IEEE 754 operations, bits and pairs of doubles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A :double or :float value is its bit pattern, as src/core/float.lisp's primitives take it, and each
;;;; operation here is one of those primitives, rounded to nearest, ties to even. An integer of 64 bits wraps.
;;;; A binding (form.lisp) takes these macros as they are; xcc (tools/xcc/src/libcm.lisp) reads the words by
;;;; name and makes C's operations of its binary64 and binary32.
;;;;
;;;;   d+ d- d* d/ d< d<= d> d>= d= d/= dsqrt      on doubles; s+ ... ssqrt the same on floats
;;;;   (dbits x) (dbl u) (sbits x) (sng u)         a value's bits, and the value of bits
;;;;   (d-of x) (s-of x)                           a float widened, a double rounded to a float
;;;;   (i-d n) (u-d n) (d-i x) (d-u x)             signed or unsigned integer to double; toward zero back
;;;;   u+ u- u* u/ u% u& u! u^ u<< u>> u< u>= u=    unsigned 64-bit; i+ i- i* i/ i< ... signed 64-bit
;;;;
;;;; A constant is exact and worked out here from its mathematical definition with integers, when the
;;;; declarations are expanded: (dk R) the double nearest the rational R, and the values of CONSTANT-RATIONAL.

(in-package :libc)

(deftype libc-double () '(unsigned-byte 64))
(deftype libc-float () '(unsigned-byte 32))
(deftype libc-u64 () '(unsigned-byte 64))
(deftype libc-i64 () '(signed-byte 64))
(deftype libc-long () '(signed-byte 64))
(deftype libc-llong () '(signed-byte 64))
(deftype libc-ushort () '(unsigned-byte 16))
(deftype libc-ulong () '(unsigned-byte 64))
(deftype libc-ullong () '(unsigned-byte 64))
(deftype libc-dplace () 'cons)
(deftype libc-splace () 'cons)
(deftype libc-iplace () 'cons)
(deftype libc-lplace () 'cons)

;;; ---- the operations (for a binding) -----------------------------------------------------------------------------

(defmacro d+ (a b) `(fadd :f64 :rne ,a ,b))
(defmacro d- (a b) `(fsub :f64 :rne ,a ,b))
(defmacro d* (a b) `(fmul :f64 :rne ,a ,b))
(defmacro d/ (a b) `(fdiv :f64 :rne ,a ,b))
(defmacro dsqrt (a) `(fsqrt :f64 :rne ,a))
(defmacro d< (a b) `(= (flt :f64 ,a ,b) 1))
(defmacro d<= (a b) `(= (fle :f64 ,a ,b) 1))
(defmacro d> (a b) `(= (flt :f64 ,b ,a) 1))
(defmacro d>= (a b) `(= (fle :f64 ,b ,a) 1))
(defmacro d= (a b) `(= (feq :f64 ,a ,b) 1))
(defmacro d/= (a b) `(/= (feq :f64 ,a ,b) 1))
(defmacro s+ (a b) `(fadd :f32 :rne ,a ,b))
(defmacro s- (a b) `(fsub :f32 :rne ,a ,b))
(defmacro s* (a b) `(fmul :f32 :rne ,a ,b))
(defmacro s/ (a b) `(fdiv :f32 :rne ,a ,b))
(defmacro ssqrt (a) `(fsqrt :f32 :rne ,a))
(defmacro s< (a b) `(= (flt :f32 ,a ,b) 1))
(defmacro s= (a b) `(= (feq :f32 ,a ,b) 1))

(defmacro dbits (x) x)
(defmacro dbl (u) u)
(defmacro sbits (x) x)
(defmacro sng (u) u)
(defmacro d-of (x) `(fcvt :f64 :f32 :rne ,x))
(defmacro s-of (x) `(fcvt :f32 :f64 :rne ,x))
(defmacro i-d (n) `(int-to-f :f64 :rne ,n))
(defmacro u-d (n) `(int-to-f :f64 :rne ,n))
(defmacro d-i (x) `(fcvt-to-int :f64 :rtz ,x (- (ash 1 63)) (- (ash 1 63) 1)))
(defmacro d-u (x) `(fcvt-to-int :f64 :rtz ,x 0 (- (ash 1 64) 1)))

(defmacro u+ (a b) `(wrap 64 (+ ,a ,b)))
(defmacro u- (a b) `(wrap 64 (- ,a ,b)))
(defmacro u* (a b) `(wrap 64 (* ,a ,b)))
(defmacro u/ (a b) `(truncate ,a ,b))
(defmacro u% (a b) `(rem ,a ,b))
(defmacro u& (a b) `(logand ,a ,b))
(defmacro u! (a b) `(logior ,a ,b))
(defmacro u^ (a b) `(logxor ,a ,b))
(defmacro u<< (a n) `(wrap 64 (ash ,a ,n)))
(defmacro u>> (a n) `(ash ,a (- ,n)))
(defmacro u< (a b) `(< ,a ,b))
(defmacro u>= (a b) `(>= ,a ,b))
(defmacro u> (a b) `(> ,a ,b))
(defmacro u<= (a b) `(<= ,a ,b))
(defmacro u= (a b) `(= ,a ,b))
(defmacro u/= (a b) `(/= ,a ,b))
(defmacro i+ (a b) `(+ ,a ,b))
(defmacro i- (a b) `(- ,a ,b))
(defmacro i* (a b) `(* ,a ,b))
(defmacro i/ (a b) `(truncate ,a ,b))
(defmacro i% (a b) `(rem ,a ,b))
(defmacro i< (a b) `(< ,a ,b))
(defmacro i<= (a b) `(<= ,a ,b))
(defmacro i> (a b) `(> ,a ,b))
(defmacro i>= (a b) `(>= ,a ,b))

;;; ---- the constants, from their definitions, in fixed point of +KBITS+ bits ---------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +kbits+ 200 "the bits below the point of a constant worked out: ctil computes with 1023 bits")

  (defun rat-dbits (num den)
    "the bits of the double nearest NUM/DEN (ties to even), NUM and DEN integers, DEN > 0"
    (if (= num 0)
        0
        (let* ((sign (if (< num 0) 1 0)) (n (abs num))
               (e (- (integer-length n) (integer-length den) 53))
               (q 0) (r 0) (d den))
          (flet ((divide ()
                   (let ((nn (if (< e 0) (ash n (- e)) n))
                         (dd (if (> e 0) (ash den e) den)))
                     (setq d dd q (truncate nn dd) r (rem nn dd)))))
            (when (< e -1074) (setq e -1074))
            (divide)
            (loop while (>= q (ash 1 53)) do (setq e (+ e 1)) (divide))
            (loop while (and (< q (ash 1 52)) (> e -1074)) do (setq e (- e 1)) (divide))
            (when (or (> (* 2 r) d) (and (= (* 2 r) d) (= (rem q 2) 1))) (setq q (+ q 1)))
            (when (= q (ash 1 53)) (setq q (ash q -1) e (+ e 1)))
            (logior (ash sign 63)
                    (cond ((< q (ash 1 52)) q)
                          (t (+ (ash (+ e 1075) 52) (- q (ash 1 52))))))))))

  (defun dbits-rat (u)
    "the value of the finite double of bits U, as (numerator denominator)"
    (let* ((e (ldb (byte 11 52) u)) (m (ldb (byte 52 0) u))
           (m2 (if (= e 0) m (+ m (ash 1 52))))
           (x (- (if (= e 0) 1 e) 1075))
           (s (if (= (ldb (byte 1 63) u) 1) -1 1)))
      (if (< x 0) (list (* s m2) (ash 1 (- x))) (list (* s (ash m2 x)) 1))))

  (defun fix-dd (v)
    "the fixed point V as two doubles' bits (hi lo): hi nearest V, lo nearest V - hi"
    (let* ((one (ash 1 +kbits+))
           (hi (rat-dbits v one))
           (h (dbits-rat hi))
           (hfix (truncate (* (first h) one) (second h))))
      (list hi (rat-dbits (- v hfix) one))))

  (defun fix-atan-inv (x)
    "atan(1/x) in fixed point: its Taylor series"
    (let ((term (truncate (ash 1 (+ +kbits+ 20)) x)) (sum 0) (k 1) (sign 1) (x2 (* x x)))
      (loop while (/= term 0) do
        (setq sum (+ sum (* sign (truncate term k)))
              term (truncate term x2) k (+ k 2) sign (- sign)))
      (ash sum -20)))

  (defun fix-pi ()
    "Machin: pi = 16 atan(1/5) - 4 atan(1/239)"
    (- (* 16 (fix-atan-inv 5)) (* 4 (fix-atan-inv 239))))

  (defun fix-ln-ratio (n)
    "ln((n+1)/n) = 2 atanh(1/(2n+1))"
    (let* ((x (+ (* 2 n) 1)) (term (truncate (ash 1 (+ +kbits+ 20)) x)) (sum 0) (k 1) (x2 (* x x)))
      (loop while (/= term 0) do
        (setq sum (+ sum (truncate term k)) term (truncate term x2) k (+ k 2)))
      (ash sum -19)))

  ;; ln 2 = ln(2/1); ln 10 = 3 ln 2 + ln(5/4)
  (defun fix-ln2 () (fix-ln-ratio 1))
  (defun fix-ln10 () (+ (* 3 (fix-ln2)) (fix-ln-ratio 4)))

  (defun fix-sqrt (v)
    "the square root of the fixed point V"
    (isqrt (ash v +kbits+)))

  (defun fix-recip (v) (truncate (ash 1 (* 2 +kbits+)) v))

  (defun bernoulli (n)
    "the Bernoulli number B(n), as (numerator denominator): sum_{k<=m} C(m+1,k) B(k) = 0"
    (let ((bs (list (list 1 1))))
      (loop for m from 1 to n do
        (let ((num 0) (den 1) (c 1))
          (loop for k from 0 below m do
            (let ((b (nth k bs)))
              (let ((tn (* c (first b))) (td (second b)))
                (setq num (+ (* num td) (* tn den)) den (* den td))
                (let ((g (gcd num den))) (setq num (truncate num g) den (truncate den g)))))
            (setq c (truncate (* c (- (+ m 1) k)) (+ k 1))))
          (let* ((bn (- num)) (bd (* den (+ m 1))) (g (gcd bn bd)))
            (setq bs (append bs (list (list (truncate bn g) (truncate bd g))))))))
      (nth n bs)))

  (defun fix-zeta (s)
    "zeta(s) for an integer s >= 2, by Euler and Maclaurin's sum from N = 40, with 20 correction terms"
    (let* ((n 40) (one (ash 1 +kbits+)) (sum 0))
      (loop for k from 1 below n do (setq sum (+ sum (truncate one (expt k s)))))
      (setq sum (+ sum (truncate one (* (- s 1) (expt n (- s 1)))) (truncate one (* 2 (expt n s)))))
      ;; B(2j)/(2j)! * s (s+1) ... (s+2j-2) / N^(s+2j-1)
      (let ((rise s) (fact 2))
        (loop for j from 1 to 20 do
          (let ((b (bernoulli (* 2 j))))
            (setq sum (+ sum (truncate (* one (first b) rise) (* (second b) fact (expt n (+ s (* 2 j) -1)))))))
          (setq rise (* rise (+ s (* 2 j) -1) (+ s (* 2 j)))
                fact (* fact (+ (* 2 j) 1) (+ (* 2 j) 2)))))
      sum))

  (defun fix-euler-gamma ()
    "Euler's gamma: H(N-1) - ln N + 1/(2N) + sum B(2j)/(2j N^2j), N = 64"
    (let* ((one (ash 1 +kbits+)) (n 64) (sum 0))
      (loop for k from 1 below n do (setq sum (+ sum (truncate one k))))
      (setq sum (+ sum (- (* 6 (fix-ln2))) (truncate one (* 2 n))))
      (loop for j from 1 to 20 do
        (let ((b (bernoulli (* 2 j))))
          (setq sum (+ sum (truncate (* one (first b)) (* (second b) 2 j (expt n (* 2 j))))))))
      sum))

  (defun constant-fix (name)
    "the constant NAME in fixed point"
    (let ((one (ash 1 +kbits+)))
      (cond
        ((eq name :pi) (fix-pi))
        ((eq name :pio2) (ash (fix-pi) -1))
        ((eq name :pio4) (ash (fix-pi) -2))
        ((eq name :invpi) (fix-recip (fix-pi)))
        ((eq name :ln2) (fix-ln2))
        ((eq name :ln10) (fix-ln10))
        ((eq name :invln2) (fix-recip (fix-ln2)))
        ((eq name :invln10) (fix-recip (fix-ln10)))
        ((eq name :logpi) (let ((p (fix-pi)))        ; ln pi = ln 3 + ln(pi/3), pi/3 = 1 + 2x/(1-x)
                            (+ (fix-ln2) (fix-ln-ratio 2) (fix-ln-near (truncate p 3)))))
        ((eq name :halflog2pi) (ash (+ (fix-ln2) (constant-fix :logpi)) -1))
        ((eq name :invsqrtpi) (fix-recip (fix-sqrt (fix-pi))))
        ((eq name :twoinvsqrtpi) (* 2 (fix-recip (fix-sqrt (fix-pi)))))
        ((eq name :onemgamma) (- one (fix-euler-gamma)))
        (t (error "libc: no constant ~A" name)))))

  (defun fix-ln-near (v)
    "ln v for a fixed point v near 1: 2 atanh((v-1)/(v+1))"
    (let* ((one (ash 1 +kbits+)) (z (truncate (ash (- v one) +kbits+) (+ v one)))
           (z2 (truncate (* z z) one)) (term z) (sum 0) (k 1))
      (loop while (/= term 0) do
        (setq sum (+ sum (truncate term k)) term (truncate (* term z2) one) k (+ k 2))
        (when (or (= term -1) (= term 1)) (setq term 0)))
      (* 2 sum))))

(defmacro dk (num &optional (den 1))
  "the double nearest NUM/DEN"
  `(dbl ,(rat-dbits num den)))

(defmacro du (bits) "the double of the bits BITS" `(dbl ,bits))
