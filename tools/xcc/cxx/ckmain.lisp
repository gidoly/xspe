;;;; ckmain.lisp - cxxcheck: the C++ front end's checker on a file
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cxxcheck FILE: preprocess, parse and check FILE, then write "ok" or the place and the reason. The
;;;; exit status is 0, 1 (an error, not checked, or a syntax error) or 2 (the file, or the preprocessor).

(in-package :xcc.cxx)

(defun ck-run (s n)
  "check the file named by the N bytes of the scratch at S -> the exit status"
  (declare (type (unsigned-byte 32) s n))
  (let ((start (xcc::text-read-file s n)) (name (xcc::fname-from-scr s n)) (len 0))
    (declare (type (unsigned-byte 32) start name len))
    (setf (xcc::tx xcc::nscr) s)
    (if (= start #xFFFFFFFF)
        (progn (host-write-string "cxxcheck: cannot read the file") (host-newline) 2)
        (progn
          (loop while (/= (xcc::tx xcc::text (+ start len)) 0) do (setq len (+ len 1)))
          (let ((ntok (cxx-preprocess name n start len (host-target))))
            (declare (type (unsigned-byte 32) ntok))
            (cond ((= ntok 0)
                   (dotimes (k (xcc::pp xcc::nperr)) (host-write-char (xcc::pp xcc::perr k)))
                   (when (/= (xcc::tx xcc::full) 0)
                     (host-write-string "a capacity is full: ")
                     (host-write-dec (xcc::tx xcc::full)))
                   (host-newline)
                   2)
                  (t (let ((status (cxx-check ntok)))
                       (declare (type (unsigned-byte 32) status))
                       (cxx-check-report status)
                       (if (= status +ck-ok+) 0 1)))))))))

(defun cxxcheck ()
  (let ((s (xcc::tx xcc::nscr)) (n 0))
    (declare (type (unsigned-byte 32) s n))
    (setq n (arg-read 0))
    (if (= n 0)
        (progn (host-write-string "usage: cxxcheck FILE") (host-newline) 2)
        (ck-run s n))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq core::*own-command-line* t))

(define-entry main "main" ()
  (run:host-exit-status (cxxcheck)))
