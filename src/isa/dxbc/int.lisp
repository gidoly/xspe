;;;; int.lisp - semantics of DXBC SM 5.0/5.1 integer, bit, comparison, and select ops ([DXBCSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every SM 5.0/5.1 scalar component is 32 bits. Comparison instructions
;;;; (ieq, ine, ult, uge, ilt, ige) produce #xFFFFFFFF for true and 0 for
;;;; false. movc selects a when (/= c 0), else b.

(in-package :isa.dxbc)

;;; ---- Integer arithmetic ----

(defdxbc iadd (a b) (:int (w) (wrap w (+ a b))))
(defdxbc ineg (a)   (:int (w) (wrap w (- (sext w a)))))

(defdxbc imul.lo (a b)
  "Low 32 bits of signed 32x32->64 product (imul null, dst, a, b)."
  (:int (w) (wrap w (* (sext w a) (sext w b)))))

(defdxbc imul.hi (a b)
  "High 32 bits of signed 32x32->64 product (imul dst, null, a, b)."
  (:int (w) (mulh w a b :signed)))

(defdxbc umul.lo (a b)
  "Low 32 bits of unsigned 32x32->64 product (umul null, dst, a, b)."
  (:int (w) (wrap w (* a b))))

(defdxbc umul.hi (a b)
  "High 32 bits of unsigned 32x32->64 product (umul dst, null, a, b)."
  (:int (w) (mulh w a b :unsigned)))

(defdxbc udiv.q (a b)
  "Unsigned division quotient; #xFFFFFFFF if b = 0 ([DXBCSPEC])."
  (:int (w) (if (= b 0) (ones w) (floor a b))))

(defdxbc udiv.r (a b)
  "Unsigned division remainder; #xFFFFFFFF if b = 0 ([DXBCSPEC])."
  (:int (w) (if (= b 0) (ones w) (mod a b))))

(defdxbc imad (a b c) (:int (w) (wrap w (+ (wrap w (* (sext w a) (sext w b))) c))))
(defdxbc umad (a b c) (:int (w) (wrap w (+ (wrap w (* a b)) c))))

(defdxbc imin (a b) (:int (w) (if (< (sext w b) (sext w a)) b a)))
(defdxbc imax (a b) (:int (w) (if (< (sext w a) (sext w b)) b a)))
(defdxbc umin (a b) (:int (w) (if (< b a) b a)))
(defdxbc umax (a b) (:int (w) (if (< a b) b a)))

;;; ---- Bitwise, shifts, and SM 5.0 bitfields ----

(defdxbc and (a b) (:int (w) (logand a b)))
(defdxbc or  (a b) (:int (w) (logior a b)))
(defdxbc xor (a b) (:int (w) (logxor a b)))
(defdxbc not (a)   (:int (w) (wrap w (lognot a))))

;; SM 5.0/5.1 shifts mask shift count to low 5 bits (b & 31) ([DXBCSPEC]).
(defdxbc ishl (a b)
  "Shift left logical by (b & 31) ([DXBCSPEC])."
  (:int (w) (wrap w (ash a (logand b 31)))))

(defdxbc ushr (a b)
  "Logical shift right by (b & 31) ([DXBCSPEC])."
  (:int (w) (ash a (- (logand b 31)))))

(defdxbc ishr (a b)
  "Arithmetic shift right by (b & 31) ([DXBCSPEC])."
  (:int (w) (wrap w (ash (sext w a) (- (logand b 31))))))

;; Bitfield ops: width = w & 31, offset = o & 31, clamped to w - offset.
(defdxbc ubfe (width offset a)
  "Unsigned bitfield extract (SM 5.0)."
  (:int (w)
    (let ((bw (logand width 31))
          (bo (logand offset 31)))
      (if (= bw 0)
          0
          (let ((eff (if (> (+ bw bo) w) (- w bo) bw)))
            (bit-field a bo eff))))))

(defdxbc ibfe (width offset a)
  "Signed bitfield extract (SM 5.0)."
  (:int (w)
    (let ((bw (logand width 31))
          (bo (logand offset 31)))
      (if (= bw 0)
          0
          (let* ((eff (if (> (+ bw bo) w) (- w bo) bw))
                 (f (bit-field a bo eff)))
            (if (and (> eff 0) (logbitp (1- eff) f))
                (wrap w (- f (ash 1 eff)))
                f))))))

(defdxbc bfi (width offset ins base)
  "Bitfield insert (SM 5.0)."
  (:int (w)
    (let ((bw (logand width 31))
          (bo (logand offset 31)))
      (if (= bw 0)
          base
          (let ((eff (if (> (+ bw bo) w) (- w bo) bw)))
            (dpb ins (byte eff bo) base))))))

(defdxbc bfrev (a)     (:int (w) (bitrev w a)))
(defdxbc countbits (a) (:int (w) (popcnt w a)))

(defdxbc firstbit_lo (a)
  "Index of least-significant 1 bit from LSB; #xFFFFFFFF for 0."
  (:int (w) (if (= a 0) (ones w) (ctz w a))))

(defdxbc firstbit_hi (a)
  "Index of most-significant 1 bit from MSB (clz); #xFFFFFFFF for 0."
  (:int (w) (if (= a 0) (ones w) (clz w a))))

(defdxbc firstbit_shi (a)
  "Index of most-significant non-sign bit from MSB (cls); #xFFFFFFFF for 0 and -1."
  (:int (w)
    (let ((v (if (logbitp (1- w) a) (wrap w (lognot a)) a)))
      (if (= v 0) (ones w) (clz w v)))))

;;; ---- Integer comparisons: #xFFFFFFFF if true, 0 if false ----

(defdxbc ieq (a b) (:int (w) (if (= a b) (ones w) 0)))
(defdxbc ine (a b) (:int (w) (if (/= a b) (ones w) 0)))
(defdxbc uge (a b) (:int (w) (if (>= a b) (ones w) 0)))
(defdxbc ult (a b) (:int (w) (if (< a b) (ones w) 0)))
(defdxbc ige (a b) (:int (w) (if (>= (sext w a) (sext w b)) (ones w) 0)))
(defdxbc ilt (a b) (:int (w) (if (< (sext w a) (sext w b)) (ones w) 0)))

;;; ---- Move & conditional select ----

(defdxbc mov (a)
  (:int (w) a)
  (:float (w) a))

(defdxbc movc (c a b)
  "Componentwise select: a if c /= 0, else b ([DXBCSPEC])."
  (:int (w) (if (/= c 0) a b))
  (:float (w) (if (/= c 0) a b)))
