;;;; ival.lisp - the integers of ctil in Lisp: 1024-bit two's complement, as btil's iv (ival.c)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An integer of the heap is an immediate (0 to 2^31-1) or a 1024-bit two's complement number of 32 limbs
;;;; (heap.lisp). Arithmetic runs on a few registers of 32 limbs (IVS): an operation reads its registers
;;;; and writes one, and sets OVF when the exact result does not fit 1024 bits, which btil refuses
;;;; ("integer arithmetic exceeds 1023 bits at transpile time"). The limbs are 32-bit, least first.

(in-package :ctil)

(defconstant +iv-regs+ 10)
(defconstant +iv-all+ 320 "+iv-regs+ * +big-limbs+")
(defconstant +iv-wide+ 64 "the limbs of a full product")

(defstore ivs *ivs*
  (ovf)
  (limb +iv-all+)
  (wide +iv-wide+ (unsigned-byte 64)))

(defmacro ivs (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "IVS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *ivs*) ,index) `(,reader *ivs*))))

(defmacro ivl (r k)
  "limb K of register R"
  `(ivs limb (+ (* ,r +big-limbs+) ,k)))

(defun iv-sign (r)
  "1 when register R is negative, else 0"
  (declare (type u32 r))
  (if (>= (ivl r (- +big-limbs+ 1)) #x80000000) 1 0))

(defun iv-load (r h)
  "register R = integer H (an immediate or an integer of the heap)"
  (declare (type u32 r h))
  (cond ((h-imm-p h)
         (dotimes (k +big-limbs+) (setf (ivl r k) 0))
         (setf (ivl r 0) (logand h #x7FFFFFFF)))
        (t (dotimes (k +big-limbs+) (setf (ivl r k) (big-limb h k)))))
  0)

(defun iv-set-s64 (r v)
  "register R = V"
  (declare (type u32 r) (type s64 v))
  (let ((u (logand v #xFFFFFFFFFFFFFFFF)) (fill (if (< v 0) #xFFFFFFFF 0)))
    (declare (type u64 u) (type u32 fill))
    (dotimes (k +big-limbs+) (setf (ivl r k) fill))
    (setf (ivl r 0) (logand u #xFFFFFFFF) (ivl r 1) (ash u -32))
    0))

(defun iv-fits-imm (r)
  "register R is an integer from 0 to 2^31-1"
  (declare (type u32 r))
  (let ((ok (if (< (ivl r 0) #x80000000) 1 0)))
    (declare (type u32 ok))
    (let ((k 1)) (declare (type u32 k))
      (loop while (< k +big-limbs+) do (unless (= (ivl r k) 0) (setq ok 0)) (setq k (+ k 1))))
    (= ok 1)))

(defun iv-store (r)
  "the integer of register R: an immediate when it fits, else a new integer of the heap"
  (declare (type u32 r))
  (if (iv-fits-imm r)
      (h-imm (ivl r 0))
      (let ((h (hp-big)))
        (declare (type u32 h))
        (when (/= h +nil+)
          (dotimes (k +big-limbs+) (setf (hps limb (+ (* (h-index h) +big-limbs+) k)) (ivl r k))))
        h)))

(defun iv-copy (d s)
  (declare (type u32 d s))
  (dotimes (k +big-limbs+) (setf (ivl d k) (ivl s k)))
  0)

(defun iv-zero-p (r)
  (declare (type u32 r))
  (let ((z 1)) (declare (type u32 z))
    (dotimes (k +big-limbs+) (unless (= (ivl r k) 0) (setq z 0)))
    (= z 1)))

(defun iv-add (d a b)
  "D = A + B; OVF when the signs of A and B agree and D's differs"
  (declare (type u32 d a b))
  (let ((c 0) (na (iv-sign a)) (nb (iv-sign b)))
    (declare (type u64 c) (type u32 na nb))
    (dotimes (k +big-limbs+)
      (let ((s (+ (ivl a k) (ivl b k) c)))
        (declare (type u64 s))
        (setf (ivl d k) (logand s #xFFFFFFFF) c (ash s -32))))
    (when (and (= na nb) (/= na (iv-sign d))) (setf (ivs ovf) 1))
    0))

(defun iv-not (d a)
  (declare (type u32 d a))
  (dotimes (k +big-limbs+) (setf (ivl d k) (logxor (ivl a k) #xFFFFFFFF)))
  0)

(defun iv-neg (d a)
  "D = -A; OVF for -2^1023"
  (declare (type u32 d a))
  (let ((was (iv-sign a)) (c 1))
    (declare (type u64 c) (type u32 was))
    (dotimes (k +big-limbs+)
      (let ((s (+ (logxor (ivl a k) #xFFFFFFFF) c)))
        (declare (type u64 s))
        (setf (ivl d k) (logand s #xFFFFFFFF) c (ash s -32))))
    (when (and (= was 1) (= (iv-sign d) 1)) (setf (ivs ovf) 1))
    0))

(defun iv-sub (d a b)
  "D = A - B"
  (declare (type u32 d a b))
  (let ((na (iv-sign a)) (nb (iv-sign b)) (c 1))
    (declare (type u64 c) (type u32 na nb))
    (dotimes (k +big-limbs+)
      (let ((s (+ (ivl a k) (logxor (ivl b k) #xFFFFFFFF) c)))
        (declare (type u64 s))
        (setf (ivl d k) (logand s #xFFFFFFFF) c (ash s -32))))
    (when (and (/= na nb) (/= na (iv-sign d))) (setf (ivs ovf) 1))
    0))

(defun iv-cmp (a b)
  "-1, 0 or 1 as A is below, equal to or above B"
  (declare (type u32 a b))
  (let ((na (iv-sign a)) (nb (iv-sign b)) (r 0))
    (declare (type s32 r) (type u32 na nb))
    (cond ((> na nb) (setq r -1))
          ((< na nb) (setq r 1))
          (t (let ((k +big-limbs+))
               (declare (type u32 k))
               (loop while (and (> k 0) (= r 0))
                     do (setq k (- k 1))
                        (cond ((< (ivl a k) (ivl b k)) (setq r -1))
                              ((> (ivl a k) (ivl b k)) (setq r 1)))))))
    r))

(defun iv-abs-into (d a)
  "D = |A| as an unsigned 1024-bit number (-2^1023 is 2^1023)"
  (declare (type u32 d a))
  (if (= (iv-sign a) 1)
      (let ((c 1))
        (declare (type u64 c))
        (dotimes (k +big-limbs+)
          (let ((s (+ (logxor (ivl a k) #xFFFFFFFF) c)))
            (declare (type u64 s))
            (setf (ivl d k) (logand s #xFFFFFFFF) c (ash s -32)))))
      (iv-copy d a))
  0)

(defconstant +iv-t1+ 6 "scratch registers of the operations: 0 to 5 are the callers'")
(defconstant +iv-t2+ 7)
(defconstant +iv-t3+ 8 "the right shift's copy")

(defun iv-mul (d a b)
  "D = A * B; OVF when the product does not fit"
  (declare (type u32 d a b))
  (let ((neg (if (= (iv-sign a) (iv-sign b)) 0 1)) (edge 0))
    (declare (type u32 neg edge))
    (iv-abs-into +iv-t1+ a)
    (iv-abs-into +iv-t2+ b)
    (dotimes (k +iv-wide+) (setf (ivs wide k) 0))
    (dotimes (i +big-limbs+)
      (let ((c 0) (ai (ivl +iv-t1+ i)))
        (declare (type u64 c ai))
        (when (/= ai 0)
          (dotimes (j +big-limbs+)
            (let ((p (+ (* ai (ivl +iv-t2+ j)) (ivs wide (+ i j)) c)))
              (declare (type u64 p))
              (setf (ivs wide (+ i j)) (logand p #xFFFFFFFF) c (ash p -32))))
          (setf (ivs wide (+ i +big-limbs+)) c))))
    ;; the magnitude must fit 1023 bits, or be 2^1023 for a negative product (-2^1023)
    (let ((k +big-limbs+)) (declare (type u32 k))
      (loop while (< k +iv-wide+) do (unless (= (ivs wide k) 0) (setf (ivs ovf) 1)) (setq k (+ k 1))))
    (dotimes (k +big-limbs+) (setf (ivl d k) (ivs wide k)))
    (when (= (iv-sign d) 1)
      (setq edge (if (and (= neg 1) (= (ivl d (- +big-limbs+ 1)) #x80000000)) 1 0))
      (let ((k 0)) (declare (type u32 k))
        (loop while (< k (- +big-limbs+ 1)) do (unless (= (ivl d k) 0) (setq edge 0)) (setq k (+ k 1))))
      (when (= edge 0) (setf (ivs ovf) 1)))
    ;; -2^1023's bits are 2^1023's: no negation
    (when (and (= neg 1) (= edge 0)) (iv-neg d d))
    0))

(defun iv-logop (d a b op)
  "D = A and/or/xor B: OP 0, 1, 2"
  (declare (type u32 d a b op))
  (dotimes (k +big-limbs+)
    (setf (ivl d k) (case op
                      (0 (logand (ivl a k) (ivl b k)))
                      (1 (logior (ivl a k) (ivl b k)))
                      (t (logxor (ivl a k) (ivl b k))))))
  0)

(defun iv-shift (d a n)
  "D = A * 2^N (N above 0) or A / 2^-N rounded down (N below 0); OVF when a left shift loses bits"
  (declare (type u32 d a) (type s32 n))
  (cond
    ((>= n 0)
     (let ((words (ash n -5)) (bits (logand n 31)))
       (declare (type u32 words bits))
       (iv-copy +iv-t1+ a)
       (dotimes (k +big-limbs+)
         (let* ((src (- k words))
                (lo (if (and (>= src 0) (< src +big-limbs+)) (ivl +iv-t1+ src) 0))
                (lo2 (if (and (>= (- src 1) 0) (< (- src 1) +big-limbs+)) (ivl +iv-t1+ (- src 1)) 0)))
           (declare (type s32 src) (type u64 lo lo2))
           (setf (ivl d k) (logand (logior (ash lo bits) (if (= bits 0) 0 (ash lo2 (- bits 32)))) #xFFFFFFFF))))
       ;; the bits shifted out and the sign: shifting back must give A
       (when (> n 0)
         (iv-shift +iv-t2+ d (- 0 n))
         (unless (= (iv-cmp +iv-t2+ +iv-t1+) 0) (setf (ivs ovf) 1)))))
    (t
     (let* ((m (- 0 n)) (words (ash m -5)) (bits (logand m 31))
            (fill (if (= (iv-sign a) 1) #xFFFFFFFF 0)))
       (declare (type u32 m words bits fill))
       (iv-copy +iv-t3+ a)
       (dotimes (k +big-limbs+)
         (let* ((src (+ k words))
                (lo (if (< src +big-limbs+) (ivl +iv-t3+ src) fill))
                (hi (if (< (+ src 1) +big-limbs+) (ivl +iv-t3+ (+ src 1)) fill)))
           (declare (type u32 src) (type u64 lo hi))
           (setf (ivl d k) (logand (logior (ash lo (- 0 bits)) (if (= bits 0) 0 (ash hi (- 32 bits)))) #xFFFFFFFF)))))))
  0)

(defun iv-length (a)
  "integer-length: the bits of A without its sign"
  (declare (type u32 a))
  (let ((fill (if (= (iv-sign a) 1) #xFFFFFFFF 0)) (k +big-limbs+) (r 0))
    (declare (type u32 fill k r))
    (loop while (and (> k 0) (= r 0))
          do (setq k (- k 1))
             (let ((w (logxor (ivl a k) fill)))
               (declare (type u32 w))
               (when (/= w 0)
                 (let ((b 0)) (declare (type u32 b))
                   (loop while (> w 0) do (setq w (ash w -1) b (+ b 1)))
                   (setq r (+ (* k 32) b))))))
    r))

(defun iv-divmod (q rem a b floor-p)
  "Q = A / B rounded toward zero, or down when FLOOR-P is 1, and REM = A - Q * B: B is not 0"
  (declare (type u32 q rem a b floor-p))
  (let ((na (iv-sign a)) (nb (iv-sign b)))
    (declare (type u32 na nb))
    ;; unsigned long division of the magnitudes, bit by bit
    (iv-abs-into +iv-t1+ a)
    (iv-abs-into +iv-t2+ b)
    (dotimes (k +big-limbs+) (setf (ivl q k) 0 (ivl rem k) 0))
    (let ((i (* +big-limbs+ 32)))
      (declare (type u32 i))
      (loop while (> i 0)
            do (setq i (- i 1))
               ;; rem = rem * 2 + bit i of |A|
               (let ((c (logand (ash (ivl +iv-t1+ (ash i -5)) (- 0 (logand i 31))) 1)))
                 (declare (type u32 c))
                 (dotimes (k +big-limbs+)
                   (let ((v (+ (* (ivl rem k) 2) c)))
                     (declare (type u64 v))
                     (setf (ivl rem k) (logand v #xFFFFFFFF) c (ash v -32)))))
               ;; rem >= |B| (unsigned): subtract, and set bit i of Q
               (let ((ge 1) (k +big-limbs+) (done 0))
                 (declare (type u32 ge k done))
                 (loop while (and (> k 0) (= done 0))
                       do (setq k (- k 1))
                          (cond ((> (ivl rem k) (ivl +iv-t2+ k)) (setq done 1))
                                ((< (ivl rem k) (ivl +iv-t2+ k)) (setq ge 0 done 1))))
                 (when (= ge 1)
                   (let ((c 1)) (declare (type u64 c))
                     (dotimes (k2 +big-limbs+)
                       (let ((s (+ (ivl rem k2) (logxor (ivl +iv-t2+ k2) #xFFFFFFFF) c)))
                         (declare (type u64 s))
                         (setf (ivl rem k2) (logand s #xFFFFFFFF) c (ash s -32)))))
                   (setf (ivl q (ash i -5)) (logior (ivl q (ash i -5)) (ash 1 (logand i 31))))))))
    ;; the signs: truncation, then floor. A quotient of magnitude 2^1023 fits only as -2^1023.
    (if (= na nb)
        (when (= (iv-sign q) 1) (setf (ivs ovf) 1))
        (let ((o (ivs ovf))) (declare (type u32 o)) (iv-neg q q) (setf (ivs ovf) o)))
    (when (= na 1) (iv-neg rem rem))
    (when (and (= floor-p 1) (/= na nb) (not (iv-zero-p rem)))
      (iv-set-s64 +iv-t1+ 1)
      (iv-sub q q +iv-t1+)
      (iv-add rem rem b))
    0))
