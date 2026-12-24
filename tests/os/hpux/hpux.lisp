;;;; hpux.lisp - os_hpux: HP-UX's imports bound by library and symbol, and served or refused with no errno value.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.hpux.test
  (:use :cl :core :lib :os.unix))

(in-package :os.hpux.test)

(define-unix-dispatch pa32 hpux-pa32)
(define-unix-dispatch ia64 hpux-ia64)
(define-unix-binder bind-pa32 hpux-pa32)
(define-unix-binder bind-ia64 hpux-ia64)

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
  (poke #x1000 "libc.2")
  (poke #x1020 "open")
  (poke #x1040 "_open")
  (poke #x1060 "lseek")
  (poke #x1080 "close")
  (unix-reset)
  ;; open and its primary symbol; on Itanium neither the file nor the synonym is declared
  (show (bind-pa32 #x1000 #x1020))
  (show (bind-pa32 #x1000 #x1040))
  (show (bind-ia64 #x1000 #x1020))
  (show (bind-ia64 0 #x1020))
  (show (bind-ia64 0 #x1040))
  ;; refused by name; a bad descriptor gives -1 and no errno
  (show (pa32 (wrap 64 (bind-pa32 0 #x1060)) 3 0 0 0 0 0))
  (let ((r (ia64 (wrap 64 (bind-ia64 0 #x1080)) 9 0 0 0 0 0)))
    (show-library (unix-result-word hpux-ia64 r) (unix-result-errno hpux-ia64 r))))
