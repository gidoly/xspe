;;;; shastep.lisp - the steps of SHA-1 and SHA-256 (FIPS 180-4), of which their kernels are made (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [FIPS180] 6.1.2 and 6.2.2 give a round and a word of the message schedule. A CPU with instructions for a hash has
;;;; them for several at once, with their words in an order of its own; which CPU has which is the build's to find
;;;; (core/stepplan.lisp). So each part stands here in the sizes that such instructions could have, the larger ones
;;;; made of the smaller.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute) (export 'sha-sum))
(defmacro sha-sum (&rest words) `(wrap 32 (+ ,@words)))

;; four schedule words with their rounds' constants. It is named where the host has the rounds that take the sums in one
;; register (IF-STEP): a C compiler that is given the four sums makes them in two halves of a register. Where the rounds are
;; text, each sum is a word's
(define-step sha-add4 (32 (w0 w1 w2 w3) (k0 k1 k2 k3))
  (values (sha-sum w0 k0) (sha-sum w1 k1) (sha-sum w2 k2) (sha-sum w3 k3)))

;; ---- SHA-256 ----

;; 6.2.2 step 3: the working words after one round; K is the round's constant and its schedule word, summed
(define-step sha256-round (32 (a b c d) (e f g h) k)
  (let* ((t1 (sha-sum h (logxor (rotr 32 e 6) (rotr 32 e 11) (rotr 32 e 25))
                      (logxor (logand e f) (logand (logxor e #xFFFFFFFF) g)) k))
         (t2 (sha-sum (logxor (rotr 32 a 2) (rotr 32 a 13) (rotr 32 a 22))
                      (logxor (logand a b) (logand a c) (logand b c)))))
    (declare (type u32 t1 t2))
    (values (sha-sum t1 t2) a b c (sha-sum d t1) e f g)))

(define-step sha256-rounds2 (32 (a b c d) (e f g h) (k0 k1 k2 k3))       ; K2 and K3 only lie beside
  (multiple-value-bind (a b c d e f g h) (sha256-round a b c d e f g h k0)
    (declare (type u32 a b c d e f g h))
    (sha256-round a b c d e f g h k1)))

(define-step sha256-rounds4 (32 (a b c d) (e f g h) (k0 k1 k2 k3))
  (multiple-value-bind (a b c d e f g h) (sha256-rounds2 a b c d e f g h k0 k1 k2 k3)
    (declare (type u32 a b c d e f g h))
    (sha256-rounds2 a b c d e f g h k2 k3 k2 k3)))

;; the same from the schedule words and the constants, which are not summed yet
(define-step sha256-rounds4-w (32 (a b c d) (e f g h) (w0 w1 w2 w3) (k0 k1 k2 k3))
  (multiple-value-bind (k0 k1 k2 k3)
      (if-step (sha256-rounds4 sha256-rounds2)
          (sha-add4 w0 w1 w2 w3 k0 k1 k2 k3)
          (values (sha-sum w0 k0) (sha-sum w1 k1) (sha-sum w2 k2) (sha-sum w3 k3)))
    (declare (type u32 k0 k1 k2 k3))
    (sha256-rounds4 a b c d e f g h k0 k1 k2 k3)))

;; 6.2.2 step 1: W16 = sigma1(W14) + W9 + sigma0(W1) + W0, for four words at once. W18 and W19 need W16 and W17
(defmacro sha256-sigma0 (x) `(logxor (rotr 32 ,x 7) (rotr 32 ,x 18) (ash ,x -3)))
(defmacro sha256-sigma1 (x) `(logxor (rotr 32 ,x 17) (rotr 32 ,x 19) (ash ,x -10)))

(define-step sha256-next-s0 (32 (w0 w1 w2 w3) (w4 w5 w6 w7))
  (values (sha-sum w0 (sha256-sigma0 w1)) (sha-sum w1 (sha256-sigma0 w2))
          (sha-sum w2 (sha256-sigma0 w3)) (sha-sum w3 (sha256-sigma0 w4))))

(define-step sha256-next-s1 (32 (u0 u1 u2 u3) (w12 w13 w14 w15))
  (let* ((w16 (sha-sum u0 (sha256-sigma1 w14))) (w17 (sha-sum u1 (sha256-sigma1 w15))))
    (declare (type u32 w16 w17))
    (values w16 w17 (sha-sum u2 (sha256-sigma1 w16)) (sha-sum u3 (sha256-sigma1 w17)))))

(define-step sha256-next-sum (32 (u0 u1 u2 u3) (w8 w9 w10 w11) (w12 w13 w14 w15))
  (sha256-next-s1 (sha-sum u0 w9) (sha-sum u1 w10) (sha-sum u2 w11) (sha-sum u3 w12) w12 w13 w14 w15))

(define-step sha256-next4 (32 (w0 w1 w2 w3) (w4 w5 w6 w7) (w8 w9 w10 w11) (w12 w13 w14 w15))
  (multiple-value-bind (u0 u1 u2 u3) (sha256-next-s0 w0 w1 w2 w3 w4 w5 w6 w7)
    (declare (type u32 u0 u1 u2 u3))
    (sha256-next-sum u0 u1 u2 u3 w8 w9 w10 w11 w12 w13 w14 w15)))

;; ---- SHA-1 ----

;; E after four rounds, from the working words before them; and summed with the first of the next four schedule words
(define-step sha1-e (32 (a b c d)) (values (rotl 32 a 30)))
(define-step sha1-e-sum (32 (a b c d) (w0 w1 w2 w3)) (values (sha-sum (sha1-e a b c d) w0) w1 w2 w3))

;; 6.1.2 step 3, four rounds with the function F of one of the hash's four parts: the working words A to D after them,
;; from those before them, those four rounds earlier (PA to PD: E is PA turned by 30) and the schedule words. The hosts cut
;; them in two ways. NAME-SUM takes E by itself, and each round's constant and schedule word summed; NAME-E has the constant
;; K in it, and takes the first word summed with E. NAME goes the first way where the host has it: to put E into the sum of
;; the words there is a word out of its vector and back
(defmacro define-sha1-rounds4 (name k f)
  (let ((sum (intern (format nil "~A-SUM" (if f name 'sha1-rounds4-parity1)) :core)) (with-e (intern (format nil "~A-E" name) :core)))
    `(progn
       ,@(when f
           `((define-step ,sum (32 (a b c d) e (k0 k1 k2 k3))
               ,@(loop for i below 4
                       collect `(let ((n (sha-sum (rotl 32 a 5) (,f b c d) e ,(nth i '(k0 k1 k2 k3)))))
                                  (declare (type u32 n))
                                  (setq e d d c c (rotl 32 b 30) b a a n)))
               (values a b c d))))
       (define-step ,with-e (32 (a b c d) (ew0 w1 w2 w3))
         (,sum a b c d 0 (sha-sum ew0 ,k) (sha-sum w1 ,k) (sha-sum w2 ,k) (sha-sum w3 ,k)))
       (define-step ,name (32 (a b c d) (pa pb pc pd) (w0 w1 w2 w3))
         (if-step ,sum
             (multiple-value-bind (k0 k1 k2 k3) (sha-add4 w0 w1 w2 w3 ,k ,k ,k ,k)
               (declare (type u32 k0 k1 k2 k3))
               (,sum a b c d (sha1-e pa pb pc pd) k0 k1 k2 k3))
             (multiple-value-bind (ew0 w1 w2 w3) (sha1-e-sum pa pb pc pd w0 w1 w2 w3)
               (declare (type u32 ew0 w1 w2 w3))
               (,with-e a b c d ew0 w1 w2 w3)))))))
(defmacro sha1-ch (x y z) `(logxor (logand ,x ,y) (logand (logxor ,x #xFFFFFFFF) ,z)))
(defmacro sha1-parity (x y z) `(logxor ,x ,y ,z))
(defmacro sha1-maj (x y z) `(logxor (logand ,x ,y) (logand ,x ,z) (logand ,y ,z)))
(define-sha1-rounds4 sha1-rounds4-ch #x5A827999 sha1-ch)
(define-sha1-rounds4 sha1-rounds4-parity1 #x6ED9EBA1 sha1-parity)
(define-sha1-rounds4 sha1-rounds4-maj #x8F1BBCDC sha1-maj)
(define-sha1-rounds4 sha1-rounds4-parity2 #xCA62C1D6 nil)

;; 6.1.2 step 1: W16 = W13 ^ W8 ^ W2 ^ W0 turned by 1, for four words at once. W19 needs W16
(define-step sha1-next-x2 (32 (w0 w1 w2 w3) (w4 w5 w6 w7))
  (values (logxor w0 w2) (logxor w1 w3) (logxor w2 w4) (logxor w3 w5)))

(define-step sha1-next-x3 (32 (w0 w1 w2 w3) (w4 w5 w6 w7) (w8 w9 w10 w11))
  (multiple-value-bind (x0 x1 x2 x3) (sha1-next-x2 w0 w1 w2 w3 w4 w5 w6 w7)
    (declare (type u32 x0 x1 x2 x3))
    (values (logxor x0 w8) (logxor x1 w9) (logxor x2 w10) (logxor x3 w11))))

(define-step sha1-next-turn (32 (x0 x1 x2 x3) (w12 w13 w14 w15))
  (let ((w16 (rotl 32 (logxor x0 w13) 1)))
    (declare (type u32 w16))
    (values w16 (rotl 32 (logxor x1 w14) 1) (rotl 32 (logxor x2 w15) 1) (rotl 32 (logxor x3 w16) 1))))

(define-step sha1-next4 (32 (w0 w1 w2 w3) (w4 w5 w6 w7) (w8 w9 w10 w11) (w12 w13 w14 w15))
  (multiple-value-bind (x0 x1 x2 x3) (sha1-next-x3 w0 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11)
    (declare (type u32 x0 x1 x2 x3))
    (sha1-next-turn x0 x1 x2 x3 w12 w13 w14 w15)))

;; the message schedule of both hashes: a kernel keeps its latest 16 words in variables, word I in (SHA-W I). BODY with
;; the 16 words of the message block at P in them, big endian there: the bytes of a word turned by the step ORDER
;; (SHA-ORDER4, which the kernel names itself, as all its steps)
(define-step sha-order4 (32 (w0 w1 w2 w3)) (values (bswap 32 w0) (bswap 32 w1) (bswap 32 w2) (bswap 32 w3)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sha-w (i) (nth (mod i 16) '(w0 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11 w12 w13 w14 w15)))
  (export '(sha-w with-sha-words)))
(defmacro with-sha-words ((p order) &body body)
  (let ((ws (loop for i below 16 collect (sha-w i))))
    `(with-step-words (32 ,p ,@ws)
       ,(reduce (lambda (i inner)
                  (let ((four (subseq ws i (+ i 4))))
                    `(multiple-value-bind ,four (,order ,@four) (declare (type (unsigned-byte 32) ,@four)) ,inner)))
                '(0 4 8 12) :from-end t :initial-value `(progn ,@body)))))
