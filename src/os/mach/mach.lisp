;;;; mach.lisp - OS.MACH: what XNU and GNU Mach share, the self traps and the names of their ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A trap's number is its magnitude: the number register holds its negation [GNUMACH] [XNU-SYSCALLS].

(defpackage :os.mach
  (:use :cl)
  (:export #:+trap-reply-port+ #:+trap-thread-self+ #:+trap-task-self+ #:+trap-host-self+
           #:+reply-port+ #:+thread-self+ #:+task-self+ #:+host-self+))

(in-package :os.mach)

(defconstant +trap-reply-port+  26)     ; mach_reply_port
(defconstant +trap-thread-self+ 27)     ; thread_self_trap, mach_thread_self
(defconstant +trap-task-self+   28)     ; task_self_trap, mach_task_self
(defconstant +trap-host-self+   29)     ; host_self_trap, mach_host_self

;; the names that xspe gives a task's own send rights
(defconstant +reply-port+  #x00000103)
(defconstant +thread-self+ #x00000203)
(defconstant +task-self+   #x00000303)
(defconstant +host-self+   #x00000403)
