;;;; sysv.lisp - os_sysv: System V's imports bound by library and symbol, and the shared calls served through them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.sysv.test
  (:use :cl :core :lib :os.unix))

(in-package :os.sysv.test)

(defparameter *opened* 0 "1 when the host's open was reached")

(defun os.unix:unix-path-open (path len flags)
  (declare (type u32 path len flags) (ignore path len flags))
  (setq *opened* 1)
  0)

(define-unix-dispatch i386 sysv-i386)
(define-unix-dispatch mips sysv-mips)
(define-unix-binder bind-i386 sysv-i386)
(define-unix-binder bind-mips sysv-mips)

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
  (poke #x1060 "writev")
  (poke #x1080 "libnsl.so.1")
  (poke #x10a0 "_fxstat")
  (poke #x10c0 "open")
  (poke #x1100 "hi")
  (unix-reset)
  ;; the name, its synonym, a name that only begins alike, another library, an import that names no library
  (let ((w (bind-i386 #x1000 #x1020)))
    (show w)
    (show (bind-i386 #x1000 #x1040))
    (show (bind-i386 #x1000 #x1060))
    (show (bind-i386 #x1080 #x1020))
    (show (bind-mips #x1000 #x1020))
    (show (bind-mips 0 #x1020))
    (say-on 0 "write: ")
    (show (i386 (wrap 64 w) 1 #x1100 2 0 0 0))
    ;; a bad descriptor: the function gives -1 and errno 9
    (let ((r (i386 (wrap 64 w) 9 #x1100 2 0 0 0)))
      (show-library (unix-result-word sysv-i386 r) (unix-result-errno sysv-i386 r))))
  (show (i386 (wrap 64 (bind-i386 0 #x10a0)) 0 0 0 0 0 0))
  ;; O_NDELAY is the Intel386 supplement's and not the MIPS one's (EINVAL, 22)
  (show (i386 (wrap 64 (bind-i386 0 #x10c0)) #x1100 4 0 0 0 0))
  (show (mips (wrap 64 (bind-mips 0 #x10c0)) #x1100 4 0 0 0 0))
  (say 0 "host opens " (udec *opened*)))
