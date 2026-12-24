;;;; package.lisp - the OS.UNIX package: what the Unix and POSIX systems share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.unix
  (:use :cl :core :lib)
  (:export
    ;; declarations (model.lisp): the shared calls, a numbering's tables, a system
    #:defunix-call #:define-unix-numbers #:define-unix-constants #:define-unix-conv #:define-unix-system
    #:define-unix-libraries
    #:unix-const #:unix-system-fact #:unix-conv-fact #:unix-declared #:unix-pads
    ;; serving (serve.lisp)
    #:define-unix-dispatch #:define-unix-binder #:defunix-serve #:unix-result-word #:unix-result-flag
    #:unix-result-errno #:unix-reset
    #:*unix-stopped* #:*unix-status* #:unix-path-open
    #:unix-serve #:*unix-fd* #:+unix-fds+))
