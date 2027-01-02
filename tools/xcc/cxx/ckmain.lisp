;;;; ckmain.lisp - cxxcheck: the C++ front end's checker on a file
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cxxcheck [-t TARGET] [--mangle=itanium|msvc|msvc32|borland|embarcadero] FILE
;;;; cxxcheck --mangle-selftest
;;;; Preprocess, parse and check FILE, then write "ok" (or mangled symbols with --mangle=ABI) or the
;;;; place and the reason. The exit status is 0, 1 (an error, not checked, or a syntax error) or 2
;;;; (the file, or the preprocessor).

(in-package :xcc.cxx)

(defmacro ck-arg-eq (s n lit)
  "T when the N bytes at scratch offset S equal ASCII literal LIT"
  (let ((len (length lit)))
    `(and (= ,n ,len)
          ,@(loop for c across lit for i from 0
                  collect `(= (xcc::tx xcc::scr (+ ,s ,i)) ,(char-code c))))))

(defun ck-run (s n mangle-mode tg)
  "check the file named by the N bytes of the scratch at S for target TG -> the exit status.
   MANGLE-MODE: 0 none, 1 itanium, 2 msvc64, 3 msvc32, 4 borland"
  (declare (type (unsigned-byte 32) s n mangle-mode tg))
  (let ((start (xcc::text-read-file s n)) (name (xcc::fname-from-scr s n)) (len 0))
    (declare (type (unsigned-byte 32) start name len))
    (setf (xcc::tx xcc::nscr) s)
    (if (= start #xFFFFFFFF)
        (progn (host-write-string "cxxcheck: cannot read the file") (host-newline) 2)
        (progn
          (loop while (/= (xcc::tx xcc::text (+ start len)) 0) do (setq len (+ len 1)))
          (let ((ntok (cxx-preprocess name n start len tg)))
            (declare (type (unsigned-byte 32) ntok))
            (cond ((= ntok 0)
                   (dotimes (k (xcc::pp xcc::nperr)) (host-write-char (xcc::pp xcc::perr k)))
                   (when (/= (xcc::tx xcc::full) 0)
                     (host-write-string "a capacity is full: ")
                     (host-write-dec (xcc::tx xcc::full)))
                   (host-newline)
                   2)
                  (t (setq *reclaim-sir* 1)
                     (let ((status (cxx-check ntok)))
                       (declare (type (unsigned-byte 32) status))
                       (cond ((and (= status +ck-ok+) (/= mangle-mode 0))
                              (case mangle-mode
                                (1 (mangle-report-unit +mangle-itanium+ 1))
                                (2 (mangle-report-unit +mangle-msvc+ 1))
                                (3 (mangle-report-unit +mangle-msvc+ 0))
                                (t (mangle-report-unit +mangle-borland+ 0)))
                              0)
                             (t (cxx-check-report status)
                                (if (= status +ck-ok+) 0 1)))))))))))

(defun cxxcheck ()
  (let ((s (xcc::tx xcc::nscr)) (n 0) (at 0) (mode 0) (tg (host-target)))
    (declare (type (unsigned-byte 32) s n at mode tg))
    (loop
      (setf (xcc::tx xcc::nscr) s)
      (setq n (arg-read at))
      (cond
        ((ck-arg-eq s n "--mangle-selftest")
         (setf (xcc::tx xcc::nscr) s)
         (return-from cxxcheck (mangle-selftest)))
        ((ck-arg-eq s n "--mangle=itanium") (setq mode 1 at (+ at 1)))
        ((or (ck-arg-eq s n "--mangle=msvc") (ck-arg-eq s n "--mangle=msvc64")) (setq mode 2 at (+ at 1)))
        ((ck-arg-eq s n "--mangle=msvc32") (setq mode 3 at (+ at 1)))
        ((or (ck-arg-eq s n "--mangle=borland") (ck-arg-eq s n "--mangle=embarcadero")) (setq mode 4 at (+ at 1)))
        ((ck-arg-eq s n "-t")
         (setf (xcc::tx xcc::nscr) s)
         (setq n (arg-read (+ at 1)))
         (let ((found (if (= n 0) #xFFFFFFFF (xcc::target-find-scr s n))))
           (declare (type (unsigned-byte 32) found))
           (when (= found #xFFFFFFFF)
             (host-write-string "cxxcheck: unknown target") (host-newline)
             (return-from cxxcheck 2))
           (setq tg found at (+ at 2))))
        (t (return))))
    (if (= n 0)
        (progn (host-write-string "usage: cxxcheck [-t TARGET] [--mangle=itanium|msvc|msvc32|borland] FILE")
               (host-newline) 2)
        (ck-run s n mode tg))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq core::*own-command-line* t))

(define-entry main "main" ()
  (run:host-exit-status (cxxcheck)))
