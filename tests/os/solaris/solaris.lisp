;;;; solaris.lisp - os_solaris: Solaris's libc imports bound by symbol, served and refused for each ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.solaris.test
  (:use :cl :core :lib :os.unix))

(in-package :os.solaris.test)

(defparameter *opened* 0 "the times that the host's open was reached")

(defun os.unix:unix-path-open (path len flags)
  (declare (type u32 path len flags) (ignore path len))
  (incf *opened*)
  (say 0 "host open, flags " (udec flags))
  0)

(define-unix-dispatch amd64 solaris-amd64)
(define-unix-dispatch sparc solaris-sparc)
(define-unix-binder bind-amd64 solaris-amd64)
(define-unix-binder bind-sparc solaris-sparc)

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
  (poke #x1000 "libc.so.1")
  (poke #x1020 "write")
  (poke #x1040 "_write")
  (poke #x1060 "open")
  (poke #x1080 "openat")
  (poke #x10a0 "___errno")
  (poke #x10c0 "open64")
  (poke #x1100 "hi")
  (unix-reset)
  ;; the name; no "_name" synonym; the large file symbol is the 32-bit program's only
  (show (bind-amd64 #x1000 #x1040))
  (show (bind-amd64 #x1000 #x10c0))
  (say-on 0 "write: ")
  (show (amd64 (wrap 64 (bind-amd64 #x1000 #x1020)) 1 #x1100 2 0 0 0))
  (let ((r (sparc (wrap 64 (bind-sparc 0 #x1020)) 9 #x1100 2 0 0 0)))
    (show-library (unix-result-word solaris-sparc r) (unix-result-errno solaris-sparc r)))
  ;; AMD64's open flags are not known: refused (ENOSYS 89). SPARC's are, with O_APPEND (8); 4 is not a flag
  (show (amd64 (wrap 64 (bind-amd64 0 #x1060)) #x1100 0 0 0 0 0))
  (show (sparc (wrap 64 (bind-sparc 0 #x1060)) #x1100 8 0 0 0 0))
  (show (sparc (wrap 64 (bind-sparc 0 #x1060)) #x1100 4 0 0 0 0))
  (show (sparc (wrap 64 (bind-sparc 0 #x1080)) 0 #x1100 0 0 0 0))
  (show (amd64 (wrap 64 (bind-amd64 0 #x10a0)) 0 0 0 0 0 0))
  (show (sparc (wrap 64 (bind-sparc 0 #x10c0)) #x1100 0 0 0 0 0))
  (say 0 "host opens " (udec *opened*)))
