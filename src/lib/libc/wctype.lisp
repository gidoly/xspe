;;;; wctype.lisp - <wctype.h> ([C23] 7.32) in the "C" locale, the only one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The locale's characters are the basic ones, the codes up to 127: a wide character has a class or a case
;;;; when it is one of them and <ctype.h> says so of it.

(in-package :libc)

(macrolet ((classes (&rest entries)
             `(progn
                ,@(loop for (wide narrow clause) in entries
                        collect `(defcfun ,wide ((c "wint_t")) :int (:clause ,clause)
                                   (return (and (<= c 127) (,narrow (cast :int c)))))))))
  (classes ("iswalnum" "isalnum" "7.32.2.1") ("iswalpha" "isalpha" "7.32.2.2") ("iswblank" "isblank" "7.32.2.3")
           ("iswcntrl" "iscntrl" "7.32.2.4") ("iswdigit" "isdigit" "7.32.2.5") ("iswgraph" "isgraph" "7.32.2.6")
           ("iswlower" "islower" "7.32.2.7") ("iswprint" "isprint" "7.32.2.8") ("iswpunct" "ispunct" "7.32.2.9")
           ("iswspace" "isspace" "7.32.2.10") ("iswupper" "isupper" "7.32.2.11")
           ("iswxdigit" "isxdigit" "7.32.2.12")))

(defcfun "towlower" ((c "wint_t")) "wint_t" (:clause "7.32.3.1.1")
  (return (? (<= c 127) (cast "wint_t" (tolower (cast :int c))) c)))

(defcfun "towupper" ((c "wint_t")) "wint_t" (:clause "7.32.3.1.2")
  (return (? (<= c 127) (cast "wint_t" (toupper (cast :int c))) c)))

;; a class is its place in this order, 0 is none
(defcfun "wctype" ((p (const (* :char)))) "wctype_t" (:clause "7.32.2.13.2")
  (let ((names (array (const (* :char)) 12)
               (list (str "alnum") (str "alpha") (str "blank") (str "cntrl") (str "digit") (str "graph")
                     (str "lower") (str "print") (str "punct") (str "space") (str "upper") (str "xdigit"))))
    (for ((i :int 0) (< i 12) (post++ i))
      (when (= (strcmp p (aref names i)) 0) (return (+ i 1))))
    (return 0)))

(defcfun "iswctype" ((c "wint_t") (kind "wctype_t")) :int (:clause "7.32.2.13.1")
  (switch kind
    (1 (return (iswalnum c))) (2 (return (iswalpha c))) (3 (return (iswblank c))) (4 (return (iswcntrl c)))
    (5 (return (iswdigit c))) (6 (return (iswgraph c))) (7 (return (iswlower c))) (8 (return (iswprint c)))
    (9 (return (iswpunct c))) (10 (return (iswspace c))) (11 (return (iswupper c)))
    (12 (return (iswxdigit c))))
  (return 0))

(defcfun "wctrans" ((p (const (* :char)))) "wctrans_t" (:clause "7.32.3.2.2")
  (cond ((= (strcmp p (str "tolower")) 0) (return 1))
        ((= (strcmp p (str "toupper")) 0) (return 2)))
  (return 0))

(defcfun "towctrans" ((c "wint_t") (kind "wctrans_t")) "wint_t" (:clause "7.32.3.2.1")
  (cond ((= kind 1) (return (towlower c)))
        ((= kind 2) (return (towupper c))))
  (return c))
