;;;; alu.lisp - NEC uCOM-4 arithmetic, carry, compare, decimal, and accumulator bit tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.ucom)

(defuc daa (:b1 0 6)
  (:asm "daa")
  (setf (ucom-acc cpu) (logand (+ (ucom-acc cpu) 6) #xF)))

(defuc ad (:b1 0 8)
  (:asm "ad")
  (let ((s (+ (ucom-acc cpu) (uc-ram-r))))
    (setf (ucom-skip cpu) (if (/= (logand s #x10) 0) 1 0)
          (ucom-acc cpu) (logand s #xF))))

(defuc ads (:b1 0 9)
  (:asm "ads")
  (let* ((s (+ (ucom-acc cpu) (uc-ram-r) (ucom-carry cpu)))
         (c (logand (ash s -4) 1)))
    (setf (ucom-carry cpu) c
          (ucom-skip cpu) c
          (ucom-acc cpu) (logand s #xF))))

(defuc das (:b1 0 10)
  (:asm "das")
  (setf (ucom-acc cpu) (logand (+ (ucom-acc cpu) 10) #xF)))

(defuc clc (:b1 0 11)
  (:asm "clc")
  (setf (ucom-carry cpu) 0))

(defuc cm (:b1 0 12)
  (:asm "cm")
  (setf (ucom-skip cpu) (if (= (ucom-acc cpu) (uc-ram-r)) 1 0)))

(defuc inc (:b1 0 13)
  (:asm "inc")
  (let ((v (logand (+ (ucom-acc cpu) 1) #xF)))
    (setf (ucom-acc cpu) v
          (ucom-skip cpu) (if (= v 0) 1 0))))

(defuc dec (:b1 0 15)
  (:asm "dec")
  (let ((v (logand (- (ucom-acc cpu) 1) #xF)))
    (setf (ucom-acc cpu) v
          (ucom-skip cpu) (if (= v #xF) 1 0))))

(defuc cma (:b1 1 0)
  (:asm "cma")
  (setf (ucom-acc cpu) (logxor (ucom-acc cpu) #xF)))

(defuc cia (:b1 1 1)
  (:asm "cia")
  (setf (ucom-acc cpu) (logand (+ (logxor (ucom-acc cpu) #xF) 1) #xF)))

(defuc ci (:b2 1 7 arg)
  (:asm "ci" arg)
  (setf (ucom-skip cpu) (if (= (ucom-acc cpu) (logand arg #xF)) 1 0)))

(defuc exl (:b1 1 8)
  (:asm "exl")
  (setf (ucom-acc cpu) (logxor (ucom-acc cpu) (uc-ram-r))))

(defuc adc (:b1 1 9)
  (:asm "adc")
  (let ((s (+ (ucom-acc cpu) (uc-ram-r) (ucom-carry cpu))))
    (setf (ucom-carry cpu) (logand (ash s -4) 1)
          (ucom-acc cpu) (logand s #xF))))

(defuc xc (:b1 1 10)
  (:asm "xc")
  (:feature :ucom43)
  (let ((c (ucom-carry cpu)))
    (setf (ucom-carry cpu) (ucom-carry-s cpu)
          (ucom-carry-s cpu) c)))

(defuc stc (:b1 1 11)
  (:asm "stc")
  (setf (ucom-carry cpu) 1))

(defuc inm (:b1 1 13)
  (:asm "inm")
  (:feature :ucom43)
  (let ((v (logand (+ (uc-ram-r) 1) #xF)))
    (uc-ram-w v)
    (setf (ucom-skip cpu) (if (= v 0) 1 0))))

(defuc dem (:b1 1 15)
  (:asm "dem")
  (:feature :ucom43)
  (let ((v (logand (- (uc-ram-r) 1) #xF)))
    (uc-ram-w v)
    (setf (ucom-skip cpu) (if (= v #xF) 1 0))))

(defuc tab (:b1 2 ((1 2) (b 2)))
  (:asm "tab" b)
  (setf (ucom-skip cpu) (if (/= (logand (ucom-acc cpu) (ash 1 b)) 0) 1 0)))

(defuc rar (:b1 3 0)
  (:asm "rar")
  (:feature :ucom43)
  (let ((c (logand (ucom-acc cpu) 1)))
    (setf (ucom-acc cpu) (logior (ash (ucom-acc cpu) -1) (ash (ucom-carry cpu) 3))
          (ucom-carry cpu) c)))

(defuc cmb (:b1 3 ((1 2) (b 2)))
  (:asm "cmb" b)
  (let ((m (ash 1 b)))
    (setf (ucom-skip cpu) (if (= (logand (ucom-acc cpu) m) (logand (uc-ram-r) m)) 1 0))))
