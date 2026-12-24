;;;; string.lisp - <string.h> ([C23] 7.26): what each function does, and nothing of how fast.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The functions that need only the objects they are given (form.lisp says the words used). The ones that need
;;;; storage or a text of the system are in strsys.lisp; POSIX's are in posix.lisp.

(in-package :libc)

;;; ---- copying (7.26.2) ------------------------------------------------------------------------------------------

(deflibc "memcpy" ((d :obj) (s :obj) (n :size)) :obj (:clause "7.26.2.1")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (< i n) do
      (set-uc d i (uc s i))
      (setq i (+ i 1)))
    d))

(deflibc "memccpy" ((d :obj) (s :obj) (c :int) (n :size)) :obj (:clause "7.26.2.2")
  (let ((i 0) (stop (to-uc c)))
    (declare (type libc-size i) (type libc-uchar stop))
    (loop while (< i n) do
      (set-uc d i (uc s i))
      (when (= (uc s i) stop) (ret (p+ d (+ i 1))))
      (setq i (+ i 1)))
    (null-ptr)))

;; as if the N characters at S went first to an array of their own: from the last down when D begins inside S
(deflibc "memmove" ((d :obj) (s :obj) (n :size)) :obj (:clause "7.26.2.3")
  (let ((i 0))
    (declare (type libc-size i))
    (if (inside-p d s n)
        (progn
          (setq i n)
          (loop while (> i 0) do
            (setq i (- i 1))
            (set-uc d i (uc s i))))
        (loop while (< i n) do
          (set-uc d i (uc s i))
          (setq i (+ i 1))))
    d))

(deflibc "strcpy" ((d :str) (s :str)) :str (:clause "7.26.2.4")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (/= (uc s i) 0) do
      (set-uc d i (uc s i))
      (setq i (+ i 1)))
    (set-uc d i 0)
    d))

;; N characters always: the string's, then null characters
(deflibc "strncpy" ((d :str) (s :str) (n :size)) :str (:clause "7.26.2.5")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (and (< i n) (/= (uc s i) 0)) do
      (set-uc d i (uc s i))
      (setq i (+ i 1)))
    (loop while (< i n) do
      (set-uc d i 0)
      (setq i (+ i 1)))
    d))

;;; ---- concatenation (7.26.3) ------------------------------------------------------------------------------------

(deflibc "strcat" ((d :str) (s :str)) :str (:clause "7.26.3.1")
  (lc-strcpy (p+ d (lc-strlen d)) s)
  d)

;; at most N characters of S, then a null character
(deflibc "strncat" ((d :str) (s :str) (n :size)) :str (:clause "7.26.3.2")
  (let ((e (p+ d (lc-strlen d))) (i 0))
    (declare (type libc-str e) (type libc-size i))
    (loop while (and (< i n) (/= (uc s i) 0)) do
      (set-uc e i (uc s i))
      (setq i (+ i 1)))
    (set-uc e i 0)
    d))

;;; ---- comparison (7.26.4): characters compare as unsigned char --------------------------------------------------

(deflibc "memcmp" ((a :obj) (b :obj) (n :size)) :int (:clause "7.26.4.1")
  (let ((i 0) (x 0) (y 0))
    (declare (type libc-size i) (type libc-uchar x y))
    (loop while (< i n) do
      (setq x (uc a i))
      (setq y (uc b i))
      (when (/= x y) (ret (compare-result x y)))
      (setq i (+ i 1)))
    0))

(deflibc "strcmp" ((a :str) (b :str)) :int (:clause "7.26.4.2")
  (let ((i 0) (x (uc a 0)) (y (uc b 0)))
    (declare (type libc-size i) (type libc-uchar x y))
    (loop while (and (/= x 0) (= x y)) do
      (setq i (+ i 1))
      (setq x (uc a i))
      (setq y (uc b i)))
    (compare-result x y)))

;; the collation is the locale's, and the "C" locale, the only one, collates by the codes
(deflibc "strcoll" ((a :str) (b :str)) :int (:clause "7.26.4.3")
  (lc-strcmp a b))

(deflibc "strncmp" ((a :str) (b :str) (n :size)) :int (:clause "7.26.4.4")
  (let ((i 0) (x 0) (y 0))
    (declare (type libc-size i) (type libc-uchar x y))
    (loop while (< i n) do
      (setq x (uc a i))
      (setq y (uc b i))
      (when (/= x y) (ret (compare-result x y)))
      (when (= x 0) (ret 0))
      (setq i (+ i 1)))
    0))

;; the "C" locale transforms nothing. The result is the transformed length; D is written only when it all fits
(deflibc "strxfrm" ((d :str) (s :str) (n :size)) :size (:clause "7.26.4.5")
  (let ((len (lc-strlen s)))
    (declare (type libc-size len))
    (when (< len n) (lc-strcpy d s))
    len))

;;; ---- search (7.26.5) -------------------------------------------------------------------------------------------

(deflibc "memchr" ((s :obj) (c :int) (n :size)) :obj (:clause "7.26.5.2")
  (let ((i 0) (want (to-uc c)))
    (declare (type libc-size i) (type libc-uchar want))
    (loop while (< i n) do
      (when (= (uc s i) want) (ret (p+ s i)))
      (setq i (+ i 1)))
    (null-ptr)))

;; the terminating null character is part of the string
(deflibc "strchr" ((s :str) (c :int)) :str (:clause "7.26.5.3")
  (let ((i 0) (want (char-of c)))
    (declare (type libc-size i) (type libc-uchar want))
    (loop while (/= (uc s i) want) do
      (when (= (uc s i) 0) (ret (null-ptr)))
      (setq i (+ i 1)))
    (p+ s i)))

(deflibc "strcspn" ((s :str) (set :str)) :size (:clause "7.26.5.4")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (and (/= (uc s i) 0) (nullp (lc-strchr set (uc s i)))) do
      (setq i (+ i 1)))
    i))

(deflibc "strpbrk" ((s :str) (set :str)) :str (:clause "7.26.5.5")
  (let ((p (p+ s (lc-strcspn s set))))
    (declare (type libc-str p))
    (if (= (uc p 0) 0) (null-ptr) p)))

(deflibc "strrchr" ((s :str) (c :int)) :str (:clause "7.26.5.6")
  (let ((i 0) (want (char-of c)) (last (null-ptr)))
    (declare (type libc-size i) (type libc-uchar want) (type libc-str last))
    (loop while (/= (uc s i) 0) do
      (when (= (uc s i) want) (setq last (p+ s i)))
      (setq i (+ i 1)))
    (if (= want 0) (p+ s i) last)))

(deflibc "strspn" ((s :str) (set :str)) :size (:clause "7.26.5.7")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (and (/= (uc s i) 0) (not (nullp (lc-strchr set (uc s i))))) do
      (setq i (+ i 1)))
    i))

;; the first place where NEEDLE's characters, without its null character, are; an empty one is at HAY
(deflibc "strstr" ((hay :str) (needle :str)) :str (:clause "7.26.5.8")
  (let ((n (lc-strlen needle)) (i 0))
    (declare (type libc-size n i))
    (loop while (/= (lc-strncmp (p+ hay i) needle n) 0) do
      (when (= (uc hay i) 0) (ret (null-ptr)))
      (setq i (+ i 1)))
    (p+ hay i)))

;; one step of strtok and strtok_r: the token from P (not null), the place for the next call stored by the form
;; SET with the place as its last argument
(defmacro tok-step (p set)
  `(let ((tok (p+ ,p (lc-strspn ,p delim))))
     (declare (type libc-str tok))
     (if (= (uc tok 0) 0)
         (progn (,@set (tok-exhausted tok)) (ret (null-ptr)))
         (let ((e (p+ tok (lc-strcspn tok delim))))
           (declare (type libc-str e))
           (if (= (uc e 0) 0)
               (,@set (tok-exhausted e))
               (progn (set-uc e 0 0) (,@set (p+ e 1))))
           (ret tok)))))

;; the place is the library's own, one for the program ([C23] 7.26.5.9)
(deflibc "strtok" ((s :str) (delim :str)) :str (:clause "7.26.5.9")
  (let ((p (if (nullp s) (strtok-state) s)))
    (declare (type libc-str p))
    (if (nullp p)
        (progn (set-strtok-state (null-ptr)) (null-ptr))
        (tok-step p (set-strtok-state)))))

;;; ---- miscellaneous (7.26.6) ------------------------------------------------------------------------------------

(deflibc "memset" ((s :obj) (c :int) (n :size)) :obj (:clause "7.26.6.1")
  (let ((i 0) (value (to-uc c)))
    (declare (type libc-size i) (type libc-uchar value))
    (loop while (< i n) do
      (set-uc s i value)
      (setq i (+ i 1)))
    s))

;; as memset, and the stores are made even where nothing reads them again
(deflibc "memset_explicit" ((s :obj) (c :int) (n :size)) :obj (:clause "7.26.6.2")
  (let ((i 0) (value (to-uc c)))
    (declare (type libc-size i) (type libc-uchar value))
    (loop while (< i n) do
      (vset-uc s i value)
      (setq i (+ i 1)))
    s))

(deflibc "strlen" ((s :str)) :size (:clause "7.26.6.4")
  (let ((i 0))
    (declare (type libc-size i))
    (loop while (/= (uc s i) 0) do
      (setq i (+ i 1)))
    i))
