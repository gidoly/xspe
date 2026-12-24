;;;; strsys.lisp - the functions of <string.h> that need something of the system: a message's text, allocated
;;;; storage (form.lisp, "What needs a system").
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :libc)

;; the message of an error number: the layer's texts (strerror-texts), else the number, in decimal
(deflibc "strerror" ((e :int)) :str (:clause "7.26.6.3")
  (error-texts e)
  (let ((b (static-chars strerror-buf 128)) (i 0) (k 0) (q e) (r 0) (head (unknown-text)))
    (declare (type libc-str b head) (type libc-size i k) (type libc-int q r))
    ;; the digits, the last one first, from the buffer's end; the remainder of a negative number is not positive
    (setq k 127)
    (set-uc b k 0)
    (loop while (or (= k 127) (/= q 0)) do
      (setq r (rem q 10))
      (setq q (truncate q 10))
      (setq k (- k 1))
      (set-uc b k (+ (cc #\0) (if (< r 0) (- 0 r) r))))
    (when (< e 0)
      (setq k (- k 1))
      (set-uc b k (cc #\-)))
    (setq i (lc-strlen head))
    (loop while (> i 0) do
      (setq i (- i 1))
      (setq k (- k 1))
      (set-uc b k (uc head i)))
    (p+ b k)))

(deflibc "strdup" ((s :str)) :str (:clause "7.26.2.6")
  (let* ((n (+ (lc-strlen s) 1)) (p (allocate n)))
    (declare (type libc-size n) (type libc-str p))
    (unless (nullp p) (lc-memcpy p s n))
    p))

;; at most N characters of the string, and a null character
(deflibc "strndup" ((s :str) (n :size)) :str (:clause "7.26.2.7")
  (let ((len 0) (p (null-ptr)))
    (declare (type libc-size len) (type libc-str p))
    (loop while (and (< len n) (/= (uc s len) 0)) do
      (setq len (+ len 1)))
    (setq p (allocate (+ len 1)))
    (unless (nullp p)
      (lc-memcpy p s len)
      (set-uc p len 0))
    p))
