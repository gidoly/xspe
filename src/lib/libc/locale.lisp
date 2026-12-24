;;;; locale.lisp - <locale.h> ([C23] 7.11): the "C" locale, the only one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Which other locales there are is the implementation's (7.11.1.1): none here, and "" names "C". The categories'
;;;; numbers and the order of struct lconv's members are those of the layer's header (a choice, glibc.lisp).

(in-package :libc)

(deflibc "setlocale" ((category :int) (locale :str)) :str (:clause "7.11.1.1")
  (when (or (< category 0) (> category (locale-category-last))) (ret (null-ptr)))
  (unless (nullp locale)
    (unless (or (= (uc locale 0) 0)
                (= (lc-strcmp locale (lit "C")) 0)
                (= (lc-strcmp locale (lit "POSIX")) 0))
      (ret (null-ptr))))
  (lit "C"))

;; the members: ten strings, then fourteen chars, each CHAR_MAX, which says "not available"
(deflibc "localeconv" () :obj (:clause "7.11.2.1")
  (let ((r (static-array lconv-object :str 14)) (i 1) (bytes 0) (max (conv :int (conv :char (- 0 1)))))
    (declare (type libc-obj r) (type libc-size i bytes) (type libc-int max))
    ;; char's greatest value: all bits set where char is unsigned, else their half
    (setq max (if (< max 0) (truncate (conv :int (conv :uchar (- 0 1))) 2) max))
    (set-ref :str r 0 (lit "."))
    (loop while (< i 10) do
      (set-ref :str r i (lit ""))
      (setq i (+ i 1)))
    (setq bytes (* 10 (size-of :str)))
    (setq i 0)
    (loop while (< i 14) do
      (set-uc r (+ bytes i) max)
      (setq i (+ i 1)))
    r))
