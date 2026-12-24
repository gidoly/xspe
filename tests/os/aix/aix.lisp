;;;; aix.lisp - os_aix: AIX's imports bound by library and symbol, and served or refused with no errno value.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.aix.test
  (:use :cl :core :lib :os.unix))

(in-package :os.aix.test)

(define-unix-dispatch ppc32 aix-ppc32)
(define-unix-dispatch ppc64 aix-ppc64)
(define-unix-binder bind-ppc32 aix-ppc32)

(defmacro poke (ea string)
  `(progn ,@(loop for c across (concatenate 'string string (string (code-char 0)))
                  for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(char-code c)))))

(defun show (r)
  (declare (type s64 r))
  (say 0 "-> " (dec r)))

(defun show-library (word errno)
  (declare (type u64 word errno))
  (say 0 "word " (hex word 8) " errno " (udec errno)))

(define-entry main "main" ()
  (poke #x1000 "libc.a")
  (poke #x1020 "write")
  (poke #x1040 "_write")
  (poke #x1060 "libc.so.1")
  (poke #x1080 "open")
  (poke #x1100 "hi")
  (unix-reset)
  ;; the name; no synonym is declared; another system's library
  (let ((w (bind-ppc32 #x1000 #x1020)))
    (show w)
    (show (bind-ppc32 #x1000 #x1040))
    (show (bind-ppc32 #x1060 #x1020))
    (say-on 0 "write: ")
    (show (ppc32 (wrap 64 w) 1 #x1100 2 0 0 0))
    ;; a bad descriptor: -1, and no errno, as no document gives EBADF's number
    (let ((r (ppc32 (wrap 64 w) 9 #x1100 2 0 0 0)))
      (show-library (unix-result-word aix-ppc32 r) (unix-result-errno aix-ppc32 r))))
  ;; open is refused by name; the 64-bit system's word is 64 bits wide
  (let ((r (ppc64 (wrap 64 (bind-ppc32 0 #x1080)) #x1100 0 0 0 0 0)))
    (show-library (unix-result-word aix-ppc64 r) (unix-result-errno aix-ppc64 r))))
