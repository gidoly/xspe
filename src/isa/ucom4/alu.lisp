;;;; alu.lisp - NEC uCOM-4 arithmetic, carry, compare, decimal, and accumulator bit tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.ucom4)

(defuc daa (:b1 0 6)
  (:asm "daa")
  (setf (ucom4-acc cpu) (logand (+ (ucom4-acc cpu) 6) #xF)))

(defuc ad (:b1 0 8)
  (:asm "ad")
  (let ((s (+ (ucom4-acc cpu) (uc-ram-r))))
    (setf (ucom4-skip cpu) (if (/= (logand s #x10) 0) 1 0)
          (ucom4-acc cpu) (logand s #xF))))

(defuc ads (:b1 0 9)
  (:asm "ads")
  (let* ((s (+ (ucom4-acc cpu) (uc-ram-r) (ucom4-carry cpu)))
         (c (logand (ash s -4) 1)))
    (setf (ucom4-carry cpu) c
          (ucom4-skip cpu) c
          (ucom4-acc cpu) (logand s #xF))))

(defuc das (:b1 0 10)
  (:asm "das")
  (setf (ucom4-acc cpu) (logand (+ (ucom4-acc cpu) 10) #xF)))

(defuc clc (:b1 0 11)
  (:asm "clc")
  (setf (ucom4-carry cpu) 0))

(defuc cm (:b1 0 12)
  (:asm "cm")
  (setf (ucom4-skip cpu) (if (= (ucom4-acc cpu) (uc-ram-r)) 1 0)))

(defuc inc (:b1 0 13)
  (:asm "inc")
  (let ((v (logand (+ (ucom4-acc cpu) 1) #xF)))
    (setf (ucom4-acc cpu) v
          (ucom4-skip cpu) (if (= v 0) 1 0))))

(defuc dec (:b1 0 15)
  (:asm "dec")
  (let ((v (logand (- (ucom4-acc cpu) 1) #xF)))
    (setf (ucom4-acc cpu) v
          (ucom4-skip cpu) (if (= v #xF) 1 0))))

(defuc cma (:b1 1 0)
  (:asm "cma")
  (setf (ucom4-acc cpu) (logxor (ucom4-acc cpu) #xF)))

(defuc cia (:b1 1 1)
  (:asm "cia")
  (setf (ucom4-acc cpu) (logand (+ (logxor (ucom4-acc cpu) #xF) 1) #xF)))

(defuc ci (:b2 1 7 arg)
  (:asm "ci" arg)
  (setf (ucom4-skip cpu) (if (= (ucom4-acc cpu) (logand arg #xF)) 1 0)))

(defuc exl (:b1 1 8)
  (:asm "exl")
  (setf (ucom4-acc cpu) (logxor (ucom4-acc cpu) (uc-ram-r))))

(defuc adc (:b1 1 9)
  (:asm "adc")
  (let ((s (+ (ucom4-acc cpu) (uc-ram-r) (ucom4-carry cpu))))
    (setf (ucom4-carry cpu) (logand (ash s -4) 1)
          (ucom4-acc cpu) (logand s #xF))))

(defuc xc (:b1 1 10)
  (:asm "xc")
  (:feature :ucom43)
  (let ((c (ucom4-carry cpu)))
    (setf (ucom4-carry cpu) (ucom4-carry-s cpu)
          (ucom4-carry-s cpu) c)))

(defuc stc (:b1 1 11)
  (:asm "stc")
  (setf (ucom4-carry cpu) 1))

(defuc inm (:b1 1 13)
  (:asm "inm")
  (:feature :ucom43)
  (let ((v (logand (+ (uc-ram-r) 1) #xF)))
    (uc-ram-w v)
    (setf (ucom4-skip cpu) (if (= v 0) 1 0))))

(defuc dem (:b1 1 15)
  (:asm "dem")
  (:feature :ucom43)
  (let ((v (logand (- (uc-ram-r) 1) #xF)))
    (uc-ram-w v)
    (setf (ucom4-skip cpu) (if (= v #xF) 1 0))))

(defuc tab (:b1 2 ((1 2) (b 2)))
  (:asm "tab" b)
  (setf (ucom4-skip cpu) (if (/= (logand (ucom4-acc cpu) (ash 1 b)) 0) 1 0)))

(defuc rar (:b1 3 0)
  (:asm "rar")
  (:feature :ucom43)
  (let ((c (logand (ucom4-acc cpu) 1)))
    (setf (ucom4-acc cpu) (logior (ash (ucom4-acc cpu) -1) (ash (ucom4-carry cpu) 3))
          (ucom4-carry cpu) c)))

(defuc cmb (:b1 3 ((1 2) (b 2)))
  (:asm "cmb" b)
  (let ((m (ash 1 b)))
    (setf (ucom4-skip cpu) (if (= (logand (ucom4-acc cpu) m) (logand (uc-ram-r) m)) 1 0))))
