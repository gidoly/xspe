;;;; gsplane.lisp - why a GS pixel's value is the exact quotient in 32 bits (src/isa/gs/pixel.lisp, GS-QUOTIENT): each step proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Pixel (X, Y) wants floor(N / A), N = R + RX X + RY Y, with R, RX and RY below A, A below 2^32, X + Y below 2^13. It has
;;;; FR, FX and FY, the quotients of R 2^18, RX 2^18 and RY 2^18 by A rounded down, and 1. So FR A = R 2^18 + U, FX A = RX 2^18 + V
;;;; and FY A = RY 2^18 + S with U, V and S above 0 and at most A. It takes EST and PART, the quotient and the rest of
;;;; FR + FX X + FY Y by 2^18: EST is one too high exactly where PART is below 2^13 and N - EST A below 0, which is then so
;;;; small that 32 bits have its sign.
;;;;
;;;; Below, P = floor(N / A) A, E = EST A and G = PART A: products that a solver need not know as products. A step of algebra is
;;;; proved as an identity of polynomials modulo 2^64, which nothing here reaches; the others by SAT, on every value.
(in-package :isel)

(defun show (what r)
  (let ((*print-pretty* nil)) (format t "~A: ~(~A~)~@[ ~S~]~%" what (car r) (second r))))

(show "(FR + FX X + FY Y) A = N 2^18 + W, with W = U + V X + S Y"
      (prove-same '(wrap 64 (+ (+ (* r 262144) u) (+ (* (+ (* rx 262144) v) x) (* (+ (* ry 262144) s) y))))
                  '(wrap 64 (+ (* (+ r (+ (* rx x) (* ry y))) 262144) (+ u (+ (* v x) (* s y)))))
                  :fields '((r . 32) (rx . 32) (ry . 32) (u . 32) (v . 32) (s . 32) (x . 13) (y . 13))))
;; so W is above 0, and at most A 2^13: what is missing is (A - U) + (A - V) X + (A - S) Y + A (8191 - X - Y), none of the four below 0
(show "A 2^13 - W = (A - U) + (A - V) X + (A - S) Y + A (8191 - X - Y)"
      (prove-same '(wrap 64 (- (* a 8192) (+ u (+ (* v x) (* s y)))))
                  '(wrap 64 (+ (- a u) (+ (* (- a v) x) (+ (* (- a s) y) (* a (- 8191 (+ x y)))))))
                  :fields '((a . 32) (u . 32) (v . 32) (s . 32) (x . 13) (y . 13))))
(defparameter *t-and-est*
  ;; P <= N < P + A, and (EST 2^18 + PART) A = N 2^18 + W, PART A below 2^18 A
  '(and (< 0 a) (and (<= p n) (and (< n (+ p a)) (and (< 0 w) (and (= (+ (* e 262144) g) (+ (* n 262144) w)) (< g (* a 262144))))))))
(show "EST is T or T + 1: EST A is above (T - 1) A and below (T + 2) A"
      (prove-same '(b2i (and (< p (+ e a)) (< e (+ p (* 2 a))))) 1
                  :fields '((n . 46) (p . 46) (e . 46) (g . 50) (a . 32) (w . 45)) :assume `(and (<= w (* a 8192)) ,*t-and-est*)))
(show "it is no more than T where PART is 2^13 or above"
      (prove-same '(b2i (<= e n)) 1
                  :fields '((n . 46) (p . 46) (e . 46) (g . 50) (a . 32) (w . 45)) :assume `(and (<= (* a 8192) g) (and (<= w (* a 8192)) ,*t-and-est*))))
(show "below it, bit 31 of N - EST A in 32 bits is its sign"
      (prove-same '(ash (wrap 32 (- n e)) -31) '(b2i (< n e))
                  :fields '((n . 46) (p . 46) (e . 46) (g . 50) (a . 32) (w . 45)) :assume `(and (< g (* a 8192)) (and (<= w (* a 8192)) ,*t-and-est*))))
(show "FR + FX X + FY Y stays in 32 bits"
      (prove-same '(b2i (< (+ fr (+ (* fx x) (* fy y))) 4294967296)) 1
                  :fields '((fr . 19) (fx . 19) (fy . 19) (x . 13) (y . 13)) :assume '(and (<= fr 262144) (and (<= fx 262144) (and (<= fy 262144) (< (+ x y) 8192))))))
;; what the bounds are for: without them the step does not hold
(show "the sign alone, whatever PART is (false)"
      (list (car (prove-same '(ash (wrap 32 (- n e)) -31) '(b2i (< n e))
                             :fields '((n . 46) (p . 46) (e . 46) (g . 50) (a . 32) (w . 45)) :assume `(and (<= w (* a 8192)) ,*t-and-est*)))))
(show "EST, where X + Y goes to 2^19 (false)"
      (list (car (prove-same '(b2i (and (< p (+ e a)) (< e (+ p (* 2 a))))) 1
                             :fields '((n . 52) (p . 52) (e . 52) (g . 50) (a . 32) (w . 51)) :assume `(and (<= w (* a 524288)) ,*t-and-est*)))))
