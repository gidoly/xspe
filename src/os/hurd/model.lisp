;;;; model.lisp - the Hurd's declaration forms: Mach's traps, MIG's routines, and each POSIX call's procedures.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; All of it is read at transpile time.
;;;;
;;;;   (define-mach-traps (number "name" argc) ...)       generated: the traps; the number register holds -number
;;;;   (define-mig-subsystem "name" base)                 generated: an interface's first message id
;;;;   (define-mig-routine "subsystem" "name" id [:simple t] :in (field ...) :out (field ...))     generated
;;;;       a field is ("name" code bits count): the type code that the message's type says, the bits of an element,
;;;;       and the number of elements: a number, (written :var N) at most N and inline up to that, or :ool
;;;;   (define-hurd-call "call" ("routine" ...) "where")   the procedures that glibc's Hurd port uses for a shared
;;;;       POSIX call (src/os/unix/calls.lisp), and the file of glibc that shows it
;;;;
;;;; A request's id is the subsystem's base and the routine's position; its reply's is 100 more [MIG].

(in-package :os.hurd)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mach-traps* nil "((number \"name\" argc) ...)")
  (defvar *mig-subsystems* nil "((\"name\" . base) ...)")
  (defvar *mig-routines* nil "((\"name\" \"subsystem\" id . plist) ...)")
  (defvar *hurd-calls* nil "((\"call\" (\"routine\" ...) \"where\") ...)")

  (defun mig-routine (name)
    "the declaration of the routine NAME: (name subsystem id :in fields :out fields)"
    (or (assoc name *mig-routines* :test #'string=) (error "os.hurd: no routine ~A" name)))

  (defun mach-trap-number (name)
    (first (or (find name *mach-traps* :key #'second :test #'string=) (error "os.hurd: no trap ~A" name))))

  (defun hurd-call-rpcs (call)
    (second (or (assoc call *hurd-calls* :test #'string=) (error "os.hurd: ~A has no procedure" call)))))

(defmacro define-mach-traps (&rest traps)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mach-traps* ',traps)
     t))

(defmacro define-mig-subsystem (name base)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mig-subsystems* (cons (cons ,name ,base) (remove ,name *mig-subsystems* :key #'car :test #'string=)))
     ,base))

(defmacro define-mig-routine (subsystem name id &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mig-routines* (cons '(,name ,subsystem ,id ,@plist)
                                (remove ,name *mig-routines* :key #'car :test #'string=)))
     ,name))

(defmacro define-hurd-call (call rpcs where)
  (unless (assoc call os.unix::*unix-calls* :test #'string=)
    (error "os.hurd: ~A is not a shared call" call))
  (dolist (r rpcs)
    (mig-routine r))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *hurd-calls* (cons '(,call ,rpcs ,where) (remove ,call *hurd-calls* :key #'car :test #'string=)))
     ,call))
