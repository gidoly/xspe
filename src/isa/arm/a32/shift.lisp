;;;; shift.lisp - the Sail's shifter and immediate helpers, as macros over the core forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shift_C, DecodeImmShift, A32ExpandImm_C and T32ExpandImm_C of sail-arm's
;;;; v8_base.sail (the Arm ARM's pseudocode, J1.1.3 and F1.4): each Sail
;;;; function that returns a value and a carry is two forms here, the value
;;;; and the carry, both pure, so a body takes the one it needs. The shift
;;;; types are the Sail's SRType: 0 LSL, 1 LSR, 2 ASR, 3 ROR, 4 RRX.

(in-package :isa.a32)

;; DecodeImmShift(stype, imm5): LSR and ASR by 0 are by 32; ROR by 0 is RRX by 1
(defmacro imm-shift-type (stype imm5)
  `(if (and (= ,stype 3) (= ,imm5 0)) 4 ,stype))
(defmacro imm-shift-amount (stype imm5)
  (let ((ty (gensym "T")) (n (gensym "N")))
    `(let ((,ty ,stype) (,n ,imm5))
       (cond ((= ,ty 0) ,n)
             ((= ,ty 3) (if (= ,n 0) 1 ,n))
             (t (if (= ,n 0) 32 ,n))))))

;; Shift_C(x, type, amount, cin)'s value: an amount of 0 keeps X; LSL and
;; LSR by 32 or more give 0, ASR by 32 or more the sign; ROR is modulo 32
(defmacro shift-value (x type amount cin)
  (let ((v (gensym "V")) (ty (gensym "T")) (n (gensym "N")))
    `(let ((,v ,x) (,ty ,type) (,n ,amount))
       (cond ((= ,n 0) ,v)
             ((= ,ty 0) (if (>= ,n 32) 0 (wrap 32 (ash ,v ,n))))
             ((= ,ty 1) (if (>= ,n 32) 0 (ash ,v (- ,n))))
             ((= ,ty 2) (wrap 32 (ash (sext 32 ,v) (- (min ,n 32)))))
             ((= ,ty 3) (rotr 32 ,v (logand ,n 31)))
             (t (logior (ash ,cin 31) (ash ,v -1)))))))

;; Shift_C's carry: the last bit shifted out (cin for an amount of 0); LSL
;; and LSR by more than 32 give 0, ASR by 32 or more the sign; ROR's is the
;; result's bit 31, RRX's the bit 0 shifted out
(defmacro shift-carry (x type amount cin)
  (let ((v (gensym "V")) (ty (gensym "T")) (n (gensym "N")))
    `(let ((,v ,x) (,ty ,type) (,n ,amount))
       (cond ((= ,n 0) ,cin)
             ((= ,ty 0) (if (> ,n 32) 0 (bit-at ,v (- 32 ,n))))
             ((= ,ty 1) (if (> ,n 32) 0 (bit-at ,v (- ,n 1))))
             ((= ,ty 2) (bit-at ,v (- (min ,n 32) 1)))
             ((= ,ty 3) (bit-at ,v (logand (+ ,n 31) 31)))
             (t (bit-at ,v 0))))))

;; A32ExpandImm(_C): imm12<7:0> rotated right by twice imm12<11:8>; the
;; carry is cin for a rotation of 0, else the result's bit 31
(defmacro a32-expand-imm (imm12)
  (let ((i (gensym "I")))
    `(let ((,i ,imm12)) (rotr 32 (logand ,i 255) (* 2 (ash ,i -8))))))
(defmacro a32-expand-imm-c (imm12 cin)
  (let ((i (gensym "I")))
    `(let ((,i ,imm12))
       (if (= (ash ,i -8) 0) ,cin (bit-at (a32-expand-imm ,i) 31)))))

;; T32ExpandImm(_C): imm12<11:10> 00 repeats imm8 by imm12<9:8> (00000000
;; 00000000 00000000 abcdefgh, 00000000 abcdefgh 00000000 abcdefgh,
;; abcdefgh 00000000 abcdefgh 00000000, abcdefgh x 4), the carry cin; else
;; 1bcdefg rotated right by imm12<11:7>, the carry its bit 31
(defmacro t32-expand-imm (imm12)
  (let ((i (gensym "I")) (b (gensym "B")))
    `(let* ((,i ,imm12) (,b (logand ,i 255)))
       (if (= (bit-field ,i 10 2) 0)
           (case (bit-field ,i 8 2)
             (0 ,b)
             (1 (* ,b #x00010001))
             (2 (* ,b #x01000100))
             (t (* ,b #x01010101)))
           (rotr 32 (logior 128 (logand ,i 127)) (bit-field ,i 7 5))))))
(defmacro t32-expand-imm-c (imm12 cin)
  (let ((i (gensym "I")))
    `(let ((,i ,imm12))
       (if (= (bit-field ,i 10 2) 0) ,cin (bit-at (t32-expand-imm ,i) 31)))))
