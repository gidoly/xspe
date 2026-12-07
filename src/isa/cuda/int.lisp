;;;; int.lisp - semantics of CUDA/PTX integer, bit, predicate and select instructions ([PTXISA]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Componentwise clauses (sem.lisp): A, B ... are one component of each
;;;; operand as (unsigned-byte w); W is the operand component width, RW the
;;;; result's. Every semantics body uses core's normalized vocabulary so that
;;;; isel and SAT (src/isel/prove.lisp) match and prove equivalences directly.
;;;;
;;;; Quotes and rules are from NVIDIA Parallel Thread Execution ISA 9.5
;;;; ([PTXISA] 9.7.1, 9.7.6, 9.7.7, 9.7.8, 9.7.9).

(in-package :isa.cuda)

;;; ---- integer arithmetic ([PTXISA] 9.7.1)

(defcuda add (a b)
  "Integer addition, wrapping at W bits."
  (:int (w) (wrap w (+ a b))))

(defcuda sub (a b)
  "Integer subtraction, wrapping at W bits."
  (:int (w) (wrap w (- a b))))

(defcuda mul.lo (a b)
  "Low W bits of the integer product."
  (:int (w) (wrap w (* a b))))

(defcuda mul.hi.u (a b)
  "High W bits of the unsigned W x W product."
  (:int (w) (bit-field (* a b) w w)))

(defcuda mul.hi.s (a b)
  "High W bits of the signed W x W product."
  (:int (w) (bit-field (* (sext w a) (sext w b)) w w)))

(defcuda mad.lo (a b c)
  "Low W bits of a * b + c."
  (:int (w) (wrap w (+ (wrap w (* a b)) c))))

(defcuda neg (a)
  "Two's complement negation."
  (:int (w) (wrap w (- (sext w a)))))

(defcuda abs (a)
  "Absolute value of a signed W-bit integer; the most negative value wraps to itself."
  (:int (w) (wrap w (abs (sext w a)))))

(defcuda div.u (a b)
  "Unsigned integer division. Behavior is undefined if b = 0."
  (:int (w) (if (= b 0) (undefined-behavior) (floor a b))))

(defcuda div.s (a b)
  "Signed integer division toward zero. Undefined if b = 0 or (INT_MIN / -1)."
  (:int (w)
    (if (or (= b 0) (and (= a (ash 1 (1- w))) (= b (ones w))))
        (undefined-behavior)
        (wrap w (truncate (sext w a) (sext w b))))))

(defcuda rem.u (a b)
  "Unsigned integer remainder. Behavior is undefined if b = 0."
  (:int (w) (if (= b 0) (undefined-behavior) (mod a b))))

(defcuda rem.s (a b)
  "Signed integer remainder (sign of dividend). Undefined as div.s."
  (:int (w)
    (if (or (= b 0) (and (= a (ash 1 (1- w))) (= b (ones w))))
        (undefined-behavior)
        (wrap w (rem (sext w a) (sext w b))))))

(defcuda min.u (a b) (:int (w) (if (< b a) b a)))
(defcuda max.u (a b) (:int (w) (if (< a b) b a)))
(defcuda min.s (a b) (:int (w) (if (< (sext w b) (sext w a)) b a)))
(defcuda max.s (a b) (:int (w) (if (< (sext w a) (sext w b)) b a)))

;;; ---- bitwise and shift operations ([PTXISA] 9.7.7)

(defcuda and (a b) (:int (w) (logand a b)))
(defcuda or  (a b) (:int (w) (logior a b)))
(defcuda xor (a b) (:int (w) (logxor a b)))
(defcuda not (a)   (:int (w) (wrap w (lognot a))))

;; PTX shifts clamp shift amounts >= W (unlike SPIR-V, where shift >= W is
;; undefined): shl and shr.u yield 0, shr.s yields all sign bits ([PTXISA] 9.7.7).
(defcuda shl (a b)
  "Shift left logical; shift >= W yields 0 ([PTXISA] 9.7.7.5)."
  (:int (w) (if (>= b w) 0 (wrap w (ash a b)))))

(defcuda shr.u (a b)
  "Shift right logical; shift >= W yields 0 ([PTXISA] 9.7.7.6)."
  (:int (w) (if (>= b w) 0 (ash a (- b)))))

(defcuda shr.s (a b)
  "Shift right arithmetic; shift >= W yields all sign bits ([PTXISA] 9.7.7.6)."
  (:int (w)
    (if (>= b w)
        (if (logbitp (1- w) a) (ones w) 0)
        (wrap w (ash (sext w a) (- b))))))

;; PTX bit-field insert/extract ([PTXISA] 9.7.1.24-25):
;; pos = b & #xFF, len = c & #xFF; when pos + len <= w, exact bit-field op.
;; For matching with SPIR-V's OpBitField*, we model the defined range
;; pos + len <= w (with out-of-range clamped per PTX).
(defcuda bfi (f a b c)
  "Bit field insert: bits [b, b+c) of a replaced by low c bits of f."
  (:int (w)
    (if (> (+ b c) w)
        (undefined w)
        (dpb f (byte c b) a))))

(defcuda bfe.u (a b c)
  "Unsigned bit field extract: bits [b, b+c) of a, zero-extended."
  (:int (w)
    (if (> (+ b c) w)
        (undefined w)
        (bit-field a b c))))

(defcuda bfe.s (a b c)
  "Signed bit field extract: bits [b, b+c) of a, sign-extended."
  (:int (w)
    (if (> (+ b c) w)
        (undefined w)
        (let ((v (bit-field a b c)))
          (if (and (> c 0) (logbitp (1- c) v))
              (wrap w (- v (ash 1 c)))
              v)))))

(defcuda brev (a)
  "Bit reverse of W-bit integer ([PTXISA] 9.7.1.23)."
  (:int (w) (bitrev w a)))

(defcuda popc (a)
  "Population count (number of 1 bits) ([PTXISA] 9.7.1.20)."
  (:int (w rw) (popcnt w a)))

(defcuda clz (a)
  "Count leading zeros ([PTXISA] 9.7.1.21)."
  (:int (w rw) (clz w a)))

(defcuda bfind.u (a)
  "Most-significant 1 bit position; all-ones (#xFFFFFFFF) for 0 ([PTXISA] 9.7.1.22)."
  (:int (w) :require (= w 32)
    (if (= a 0) (ones w) (- (1- w) (clz w a)))))

(defcuda bfind.s (a)
  "Most-significant non-sign bit position; all-ones for 0 and -1 ([PTXISA] 9.7.1.22)."
  (:int (w) :require (= w 32)
    (let ((v (if (logbitp (1- w) a) (wrap w (lognot a)) a)))
      (if (= v 0) (ones w) (- (1- w) (clz w v))))))

;;; ---- integer comparisons ([PTXISA] 9.7.6.1): result is .pred (u1)

(defcuda setp.eq   (a b) (:int (w) (b2i (= a b))))
(defcuda setp.ne   (a b) (:int (w) (b2i (/= a b))))
(defcuda setp.lt.u (a b) (:int (w) (b2i (< a b))))
(defcuda setp.le.u (a b) (:int (w) (b2i (<= a b))))
(defcuda setp.gt.u (a b) (:int (w) (b2i (> a b))))
(defcuda setp.ge.u (a b) (:int (w) (b2i (>= a b))))
(defcuda setp.lt.s (a b) (:int (w) (b2i (< (sext w a) (sext w b)))))
(defcuda setp.le.s (a b) (:int (w) (b2i (<= (sext w a) (sext w b)))))
(defcuda setp.gt.s (a b) (:int (w) (b2i (> (sext w a) (sext w b)))))
(defcuda setp.ge.s (a b) (:int (w) (b2i (>= (sext w a) (sext w b)))))

;;; ---- predicate logic ([PTXISA] 9.7.7)

(defcuda and.pred     (a b) (:bool (w) (logand a b)))
(defcuda or.pred      (a b) (:bool (w) (logior a b)))
(defcuda xor.pred     (a b) (:bool (w) (logxor a b)))
(defcuda not.pred     (a)   (:bool (w) (logxor a 1)))
(defcuda setp.eq.pred (a b) (:bool (w) (b2i (= a b))))
(defcuda setp.ne.pred (a b) (:bool (w) (b2i (/= a b))))

;;; ---- selection ([PTXISA] 9.7.6.3): selp d, a, b, c -> (if c a b)

(defcuda selp (a b c)
  "Select a if predicate c is 1, else b ([PTXISA] 9.7.6.3)."
  (:expand (rt ts lits)
    (declare (ignore lits))
    (multiple-value-bind (cc cw cn) (cuda-comp (third ts))
      (declare (ignore cw))
      (unless (eq cc :bool)
        (error "selp: third operand must be predicate, got ~S" (third ts)))
      (if (= cn 1)
          `(if (= c 1) a b)
          (let ((rw (nth-value 1 (cuda-comp rt))))
            `(cuda-vmap ,cn ,rw (,rw ,rw 1) (lambda (a b c) (if (= c 1) a b)) a b c))))))

;;; ---- data movement / bitcast ([PTXISA] 9.7.8)

(defcuda mov.b (a)
  "Bit-preserving register move / bitcast."
  (:expand (rt ts lits)
    (declare (ignore lits))
    (unless (= (cuda-type-bits rt) (cuda-type-bits (first ts)))
      (error "mov.b: ~S and ~S differ in bit width" rt (first ts)))
    'a))

;;; ---- integer conversions ([PTXISA] 9.7.9)

(defcuda cvt.u (a)
  "Zero-extend or truncate unsigned integer to RW bits."
  (:int (w rw) (wrap rw a)))

(defcuda cvt.s (a)
  "Sign-extend or truncate signed integer to RW bits."
  (:int (w rw) (wrap rw (sext w a))))
