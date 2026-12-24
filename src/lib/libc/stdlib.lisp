;;;; stdlib.lisp - <stdlib.h> and <inttypes.h> ([C23] 7.24, 7.8): what needs no system but storage.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A type's limits are not written here: each is what the conversion of -1 to the unsigned type, and its half,
;;;; give (7.24.1.7 and 6.3.1.3), so the target's ABI fixes them.

(in-package :libc)

;;; ---- integer arithmetic (7.24.6, 7.8.2.1) ---------------------------------------------------------------------

(deflibc "abs" ((x :int)) :int (:clause "7.24.6.1")
  (if (< x 0) (- x) x))
(deflibc "labs" ((x :long)) :long (:clause "7.24.6.1")
  (if (< x 0) (- x) x))
(deflibc "llabs" ((x :llong)) :llong (:clause "7.24.6.1")
  (if (< x 0) (- x) x))
;; intmax_t is long long's width
(deflibc "imaxabs" ((x :llong)) :llong (:clause "7.8.2.1")
  (if (< x 0) (- x) x))

;;; ---- the conversions of a string to an integer (7.24.1.7) -----------------------------------------------------

;; a digit's value in bases to 36, 36 for what is none
(deflibc "__lc_digit" ((c :int)) :int (:clause "7.24.1.7")
  (cond ((and (>= c (cc #\0)) (<= c (cc #\9))) (- c (cc #\0)))
        ((and (>= c (cc #\a)) (<= c (cc #\z))) (+ 10 (- c (cc #\a))))
        ((and (>= c (cc #\A)) (<= c (cc #\Z))) (+ 10 (- c (cc #\A))))
        (t 36)))

;; 1 when the subject sequence of S has a minus sign
(deflibc "__lc_negative" ((s :str)) :int (:clause "7.24.1.7")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (/= (lc-isspace (uc s i)) 0) do (setq i (+ i 1)))
    (if (= (uc s i) (cc #\-)) 1 0)))

;; the magnitude of the subject sequence of S in BASE, without its sign. One past LIM is LIM with ERANGE. *END is
;; after the last digit, or S where there is no subject sequence
(deflibc "__lc_magnitude" ((s :str) (end :place) (base :int) (lim :ullong)) :ullong (:clause "7.24.1.7")
  (let ((i 0) (first 0) (v (conv :ullong 0)) (d 0) (over 0) (cutoff (conv :ullong 0)) (cutlim 0))
    (declare (type libc-size i first) (type libc-ullong v cutoff) (type libc-int d over cutlim))
    (loop while (/= (lc-isspace (uc s i)) 0) do (setq i (+ i 1)))
    (when (or (= (uc s i) (cc #\+)) (= (uc s i) (cc #\-))) (setq i (+ i 1)))
    (cond ((and (or (= base 0) (= base 16)) (= (uc s i) (cc #\0))
                (or (= (uc s (+ i 1)) (cc #\x)) (= (uc s (+ i 1)) (cc #\X)))
                (< (lc-__lc_digit (uc s (+ i 2))) 16))
           (setq i (+ i 2))
           (setq base 16))
          ((and (or (= base 0) (= base 2)) (= (uc s i) (cc #\0))
                (or (= (uc s (+ i 1)) (cc #\b)) (= (uc s (+ i 1)) (cc #\B)))
                (< (lc-__lc_digit (uc s (+ i 2))) 2))
           (setq i (+ i 2))
           (setq base 2))
          ((= base 0) (setq base (if (= (uc s i) (cc #\0)) 8 10))))
    ;; an unsupported base: POSIX's EINVAL, and nothing converted
    (when (or (< base 2) (> base 36))
      (set-errno (errno-number :einval))
      (unless (nullp end) (place-set end s))
      (ret (conv :ullong 0)))
    ;; a digit D fits after V when V is below CUTOFF, or is it and D is at most CUTLIM
    (setq cutoff (truncate lim (conv :ullong base)))
    (setq cutlim (conv :int (rem lim (conv :ullong base))))
    (setq first i)
    (setq d (lc-__lc_digit (uc s i)))
    (loop while (< d base) do
      (if (or (> v cutoff) (and (= v cutoff) (> d cutlim)))
          (setq over 1)
          (setq v (+ (* v (conv :ullong base)) (conv :ullong d))))
      (setq i (+ i 1))
      (setq d (lc-__lc_digit (uc s i))))
    (unless (nullp end) (place-set end (if (= i first) s (p+ s i))))
    (when (/= over 0)
      (set-errno (errno-number :erange))
      (ret lim))
    v))

;; a signed type's greatest value is half its unsigned type's; the least is one more, negated
(deflibc "strtol" ((s :str) (end :place) (base :int)) :long (:clause "7.24.1.7")
  (let ((neg (lc-__lc_negative s)) (m (conv :ullong 0)))
    (declare (type libc-int neg) (type libc-ullong m))
    (setq m (lc-__lc_magnitude s end base
                               (+ (conv :ullong (truncate (conv :ulong -1) (conv :ulong 2))) (conv :ullong neg))))
    (conv :long (if (/= neg 0) (- (conv :ullong 0) m) m))))

(deflibc "strtoll" ((s :str) (end :place) (base :int)) :llong (:clause "7.24.1.7")
  (let ((neg (lc-__lc_negative s)) (m (conv :ullong 0)))
    (declare (type libc-int neg) (type libc-ullong m))
    (setq m (lc-__lc_magnitude s end base (+ (truncate (conv :ullong -1) (conv :ullong 2)) (conv :ullong neg))))
    (conv :llong (if (/= neg 0) (- (conv :ullong 0) m) m))))

;; a negative number is the magnitude negated in the result's type; past the type's greatest value, that value
(deflibc "__lc_unsigned" ((s :str) (end :place) (base :int) (lim :ullong)) :ullong (:clause "7.24.1.7")
  (let ((was (errno)) (v (conv :ullong 0)))
    (declare (type libc-int was) (type libc-ullong v))
    (set-errno 0)
    (setq v (lc-__lc_magnitude s end base lim))
    (when (= (errno) (errno-number :erange)) (ret lim))
    (when (= (errno) 0) (set-errno was))
    (if (/= (lc-__lc_negative s) 0) (- (conv :ullong 0) v) v)))

(deflibc "strtoul" ((s :str) (end :place) (base :int)) :ulong (:clause "7.24.1.7")
  (conv :ulong (lc-__lc_unsigned s end base (conv :ullong (conv :ulong -1)))))

(deflibc "strtoull" ((s :str) (end :place) (base :int)) :ullong (:clause "7.24.1.7")
  (lc-__lc_unsigned s end base (conv :ullong -1)))

(deflibc "strtoimax" ((s :str) (end :place) (base :int)) :llong (:clause "7.8.2.3")
  (lc-strtoll s end base))

(deflibc "strtoumax" ((s :str) (end :place) (base :int)) :ullong (:clause "7.8.2.3")
  (lc-strtoull s end base))

;; errno is left as it is for a value out of range only in the sense that C leaves the result undefined there
(deflibc "atoi" ((s :str)) :int (:clause "7.24.1.2")
  (conv :int (lc-strtol s (null-ptr) 10)))
(deflibc "atol" ((s :str)) :long (:clause "7.24.1.2")
  (lc-strtol s (null-ptr) 10))
(deflibc "atoll" ((s :str)) :llong (:clause "7.24.1.2")
  (lc-strtoll s (null-ptr) 10))

;;; ---- pseudo-random numbers (7.24.2) ---------------------------------------------------------------------------

;; the generator is the implementation's: a linear congruence modulo 2^64 whose result is its top 31 bits. The
;; state is kept as one less, so that its zero start is the seed 1 that C asks for
(deflibc "srand" ((s :uint)) :void (:clause "7.24.2.2")
  (static-set rand-state :ullong (- (conv :ullong s) (conv :ullong 1))))

(deflibc "rand" () :int (:clause "7.24.2.1")
  (let ((x (+ (static-ref rand-state :ullong) (conv :ullong 1))))
    (declare (type libc-ullong x))
    ;; 6364136223846793005 = #x5851F42D4C957F2D
    (setq x (+ (* x (+ (* (conv :ullong 1481765933) (* (conv :ullong 65536) (conv :ullong 65536)))
                       (conv :ullong 1284865837)))
               (conv :ullong 1)))
    (static-set rand-state :ullong (- x (conv :ullong 1)))
    (conv :int (truncate x (* (conv :ullong 65536) (* (conv :ullong 65536) (conv :ullong 2)))))))

;;; ---- search and sort (7.24.5) ---------------------------------------------------------------------------------

(deflibc "bsearch" ((key :obj) (base :obj) (n :size) (size :size) (cmp :cmp)) :obj (:clause "7.24.5.1")
  (let ((low 0) (count n) (half 0) (c 0))
    (declare (type libc-size low count half) (type libc-int c))
    (loop while (> count 0) do
      (setq half (truncate count 2))
      (setq c (call-cmp cmp key (p+ base (* (+ low half) size))))
      (when (= c 0) (ret (p+ base (* (+ low half) size))))
      (if (> c 0)
          (progn (setq low (+ low half 1))
                 (setq count (- count half 1)))
          (setq count half)))
    (null-ptr)))

(deflibc "__lc_swap" ((a :obj) (b :obj) (n :size)) :void (:clause "7.24.5.2")
  (let ((i 0) (x 0))
    (declare (type libc-size i) (type libc-uchar x))
    (loop while (< i n) do
      (setq x (uc a i))
      (set-uc a i (uc b i))
      (set-uc b i x)
      (setq i (+ i 1)))))

;; qsort without storage of its own: a heap sort, the element at ROOT of a heap of N let down to its place
(deflibc "__lc_sift" ((base :obj) (root :size) (n :size) (size :size) (cmp :cmp)) :void (:clause "7.24.5.2")
  (let ((child (+ (* root 2) 1)))
    (declare (type libc-size child))
    (loop while (< child n) do
      (when (and (< (+ child 1) n) (< (call-cmp cmp (p+ base (* child size)) (p+ base (* (+ child 1) size))) 0))
        (setq child (+ child 1)))
      (when (>= (call-cmp cmp (p+ base (* root size)) (p+ base (* child size))) 0) (ret))
      (lc-__lc_swap (p+ base (* root size)) (p+ base (* child size)) size)
      (setq root child)
      (setq child (+ (* root 2) 1)))))

(deflibc "__lc_heapsort" ((base :obj) (n :size) (size :size) (cmp :cmp)) :void (:clause "7.24.5.2")
  (let ((i (truncate n 2)))
    (declare (type libc-size i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (lc-__lc_sift base i n size cmp))
    (loop while (> n 1) do
      (setq n (- n 1))
      (lc-__lc_swap base (p+ base (* n size)) size)
      (lc-__lc_sift base 0 n size cmp))))

;; the sorted runs [LOW, MID) and [MID, HIGH) of FROM merged into TO, the left one first where they are equal
(deflibc "__lc_merge" ((from :obj) (to :obj) (low :size) (mid :size) (high :size) (size :size) (cmp :cmp)) :void
    (:clause "7.24.5.2")
  (let ((l low) (r mid) (o low))
    (declare (type libc-size l r o))
    (when (or (= mid high) (<= (call-cmp cmp (p+ from (* (- mid 1) size)) (p+ from (* mid size))) 0))
      (lc-memcpy (p+ to (* low size)) (p+ from (* low size)) (* (- high low) size))
      (ret))
    (loop while (and (< l mid) (< r high)) do
      (if (<= (call-cmp cmp (p+ from (* l size)) (p+ from (* r size))) 0)
          (progn (lc-memcpy (p+ to (* o size)) (p+ from (* l size)) size)
                 (setq l (+ l 1)))
          (progn (lc-memcpy (p+ to (* o size)) (p+ from (* r size)) size)
                 (setq r (+ r 1))))
      (setq o (+ o 1)))
    (lc-memcpy (p+ to (* o size)) (p+ from (* l size)) (* (- mid l) size))
    (lc-memcpy (p+ to (* (+ o (- mid l)) size)) (p+ from (* r size)) (* (- high r) size))))

;; a merge sort: stable, the order of glibc's, which the programs compared with it see where keys are equal
;; (C leaves that order open). Where no storage is to be had, a heap sort, which needs none
(deflibc "qsort" ((base :obj) (n :size) (size :size) (cmp :cmp)) :void (:clause "7.24.5.2")
  (let ((buffer (null-ptr)) (from base) (to base) (swap base) (width 1) (low 0) (mid 0) (high 0))
    (declare (type libc-obj buffer from to swap) (type libc-size width low mid high))
    (when (or (< n 2) (= size 0)) (ret))
    (when (<= n (truncate (conv :size -1) size)) (setq buffer (allocate (* n size))))
    (when (nullp buffer)
      (lc-__lc_heapsort base n size cmp)
      (ret))
    (setq to buffer)
    (loop while (< width n) do
      (setq low 0)
      (loop while (< low n) do
        (setq mid (if (< width (- n low)) (+ low width) n))
        (setq high (if (< width (- n mid)) (+ mid width) n))
        (lc-__lc_merge from to low mid high size cmp)
        (setq low high))
      (setq swap from)
      (setq from to)
      (setq to swap)
      (setq width (if (< width (- n width)) (+ width width) n)))
    (unless (p= from base) (lc-memcpy base from (* n size)))
    (release buffer)))

;;; ---- memory (7.24.3) ------------------------------------------------------------------------------------------

(deflibc "free_sized" ((p :obj) (n :size)) :void (:clause "7.24.3.4")
  (release p))

;; the greatest power of two that the address is a multiple of
(deflibc "memalignment" ((p :obj)) :size (:clause "7.24.3.9")
  (let ((a (address-of p)) (k 1))
    (declare (type libc-size a k))
    (when (= a 0) (ret 0))
    (loop while (= (rem a 2) 0) do
      (setq a (truncate a 2))
      (setq k (+ k k)))
    k))
