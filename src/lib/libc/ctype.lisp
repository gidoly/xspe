;;;; ctype.lisp - <ctype.h> ([C23] 7.4) in the "C" locale, the only one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The argument is an unsigned char's value or EOF. In the "C" locale only the characters of the basic execution
;;;; character set, and the control characters, are in a class; EOF is in none.

(in-package :libc)

(deflibc "isdigit" ((c :int)) :int (:clause "7.4.1.5")
  (if (and (>= c (cc #\0)) (<= c (cc #\9))) 1 0))

(deflibc "isupper" ((c :int)) :int (:clause "7.4.1.11")
  (if (and (>= c (cc #\A)) (<= c (cc #\Z))) 1 0))

(deflibc "islower" ((c :int)) :int (:clause "7.4.1.7")
  (if (and (>= c (cc #\a)) (<= c (cc #\z))) 1 0))

(deflibc "isalpha" ((c :int)) :int (:clause "7.4.1.2")
  (if (or (/= (lc-isupper c) 0) (/= (lc-islower c) 0)) 1 0))

(deflibc "isalnum" ((c :int)) :int (:clause "7.4.1.1")
  (if (or (/= (lc-isalpha c) 0) (/= (lc-isdigit c) 0)) 1 0))

(deflibc "isxdigit" ((c :int)) :int (:clause "7.4.1.12")
  (if (or (/= (lc-isdigit c) 0)
          (and (>= c (cc #\a)) (<= c (cc #\f)))
          (and (>= c (cc #\A)) (<= c (cc #\F))))
      1 0))

;; space, form feed, new line, carriage return, horizontal and vertical tab: the codes 9 to 13 and space
(deflibc "isspace" ((c :int)) :int (:clause "7.4.1.10")
  (if (or (= c (cc #\Space)) (and (>= c (cc #\Tab)) (<= c (cc #\Return)))) 1 0))

(deflibc "isblank" ((c :int)) :int (:clause "7.4.1.3")
  (if (or (= c (cc #\Space)) (= c (cc #\Tab))) 1 0))

(deflibc "iscntrl" ((c :int)) :int (:clause "7.4.1.4")
  (if (or (and (>= c 0) (< c (cc #\Space))) (= c (cc #\Rubout))) 1 0))

(deflibc "isprint" ((c :int)) :int (:clause "7.4.1.8")
  (if (and (>= c (cc #\Space)) (< c (cc #\Rubout))) 1 0))

(deflibc "isgraph" ((c :int)) :int (:clause "7.4.1.6")
  (if (and (> c (cc #\Space)) (< c (cc #\Rubout))) 1 0))

(deflibc "ispunct" ((c :int)) :int (:clause "7.4.1.9")
  (if (and (/= (lc-isgraph c) 0) (= (lc-isalnum c) 0)) 1 0))

(deflibc "toupper" ((c :int)) :int (:clause "7.4.2.2")
  (if (/= (lc-islower c) 0) (+ c (- (cc #\A) (cc #\a))) c))

(deflibc "tolower" ((c :int)) :int (:clause "7.4.2.1")
  (if (/= (lc-isupper c) 0) (+ c (- (cc #\a) (cc #\A))) c))
