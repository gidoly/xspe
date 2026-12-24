;;;; posix.lisp - what POSIX ([POSIX]) adds to ISO C's <string.h> and <strings.h>: a layer over string.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; memmem is POSIX.1-2024's; strcasestr is GNU's and BSD's, with the same meaning.

(in-package :libc)

(deflibc "strnlen" ((s :str) (n :size)) :size (:clause "POSIX strnlen")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (and (< i n) (/= (uc s i) 0)) do
      (setq i (+ i 1)))
    i))

;; strtok with the place kept where the caller says
(deflibc "strtok_r" ((s :str) (delim :str) (save :place)) :str (:clause "POSIX strtok_r")
  (let ((p (if (nullp s) (place-get save) s)))
    (declare (type libc-str p))
    (if (nullp p)
        (progn (place-set save (null-ptr)) (null-ptr))
        (tok-step p (place-set save)))))

(deflibc "memmem" ((hay :obj) (hn :size) (needle :obj) (nn :size)) :obj (:clause "POSIX memmem")
  (let ((i 0))
    (declare (type libc-size i))
    (when (= nn 0) (ret hay))
    (loop while (and (<= nn hn) (<= i (- hn nn))) do
      (when (= (lc-memcmp (p+ hay i) needle nn) 0) (ret (p+ hay i)))
      (setq i (+ i 1)))
    (null-ptr)))

;; the strings as if each character were converted to lower case in the POSIX locale
(deflibc "strcasecmp" ((a :str) (b :str)) :int (:clause "POSIX strcasecmp")
  (let ((i 0) (u (uc a 0)) (v (uc b 0)) (x 0) (y 0))
    (declare (type libc-size i) (type libc-uchar u v x y))
    (setq x (lower-of u))
    (setq y (lower-of v))
    (loop while (and (/= x 0) (= x y)) do
      (setq i (+ i 1))
      (setq u (uc a i))
      (setq v (uc b i))
      (setq x (lower-of u))
      (setq y (lower-of v)))
    (compare-result x y)))

(deflibc "strncasecmp" ((a :str) (b :str) (n :size)) :int (:clause "POSIX strncasecmp")
  (let ((i 0) (u 0) (v 0) (x 0) (y 0))
    (declare (type libc-size i) (type libc-uchar u v x y))
    (loop while (< i n) do
      (setq u (uc a i))
      (setq v (uc b i))
      (setq x (lower-of u))
      (setq y (lower-of v))
      (when (/= x y) (ret (compare-result x y)))
      (when (= x 0) (ret 0))
      (setq i (+ i 1)))
    0))

(deflibc "strcasestr" ((hay :str) (needle :str)) :str (:clause "GNU strcasestr")
  (let ((n (lc-strlen needle)) (i 0))
    (declare (type libc-size n i))
    (loop while (/= (lc-strncasecmp (p+ hay i) needle n) 0) do
      (when (= (uc hay i) 0) (ret (null-ptr)))
      (setq i (+ i 1)))
    (p+ hay i)))

;; the place of the least significant bit set, from 1; 0 for none
(deflibc "ffs" ((i :int)) :int (:clause "POSIX ffs")
  (let ((u i) (bit 1))
    (declare (type libc-uint u) (type libc-int bit))
    (when (= u 0) (ret 0))
    (loop while (= (rem u 2) 0) do
      (setq u (truncate u 2))
      (setq bit (+ bit 1)))
    bit))
