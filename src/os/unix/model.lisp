;;;; model.lisp - the Unix systems' declarations: calls named once, each system's numbers, constants and convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; All of it is read at transpile time (src/os/unix/README.md):
;;;;
;;;;   (defunix-call "name" :ret type :args ((arg type) ...))   a call, by its POSIX meaning, once for every system
;;;;   (define-unix-numbers NUMBERING (number "name" [argc]) ...)   generated: a system's numbers and names
;;;;   (define-unix-constants NUMBERING :group ("NAME" value) ...)  generated: its constants
;;;;   (define-unix-conv CONV :abi ABI :number "REG" :args ("REG" ...) :result "REG" :error how :insn "text"
;;;;                     :clobbers ("reg" ...) :ref "[CITE]")       how a call enters the kernel on one ISA
;;;;   (define-unix-libraries NUMBERING ((("library" ...) ("symbol" "synonym" ...) ...) ...)   a system bound by library
;;;;                                       and symbol: each symbol's number is its binding id, 1 up, in the order given
;;;;   (define-unix-conv CONV :boundary :library :abi ABI :error :errno :ref "[CITE]")   its convention: the ABI's C call
;;;;   (define-unix-system NAME :numbers N :conv C :calls (("its" "shared") ...) :refused (("its" "why") ...)
;;;;                       :pads (("its" position ...) ...))         argument words of its calls that mean nothing
;;;;
;;;; define-unix-system is in the system's package, after (os:define-svc-table), and gives it DEFSVC-DECL's
;;;; declaration of each call of its numbering that is declared: the system's own name maps to the shared one.

(in-package :os.unix)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *unix-calls* nil "((\"name\" :ret type :args args) ...)")
  (defvar *unix-numbers* nil "((numbering (number \"name\" argc) ...) ...)")
  (defvar *unix-constants* nil "((numbering group (\"NAME\" value) ...) ...)")
  (defvar *unix-libraries* nil "((numbering (id (\"library\" ...) \"symbol\" \"synonym\" ...) ...) ...)")
  (defvar *unix-convs* nil "((name . plist) ...)")
  (defvar *unix-systems* nil "((name . plist) ...)")

  (defun unix-entry (key alist what)
    (or (assoc key alist :test (lambda (a b) (string= (string a) (string b))))
        (error "os.unix: no ~A ~A" what key)))

  (defun unix-system-fact (system key)
    "the fact KEY of the declared system SYSTEM"
    (getf (cdr (unix-entry system *unix-systems* "system")) key))

  (defun unix-conv-fact (conv key)
    (getf (cdr (unix-entry conv *unix-convs* "convention")) key))

  (defun unix-numbers (system)
    (cdr (unix-entry (unix-system-fact system :numbers) *unix-numbers* "numbering")))

  (defun unix-const (system group name)
    "the value of the constant NAME of GROUP on SYSTEM; an error when its tables give none"
    (let* ((numbering (unix-system-fact system :numbers))
           (set (find-if (lambda (e) (and (string= (string (first e)) (string numbering)) (eq (second e) group)))
                         *unix-constants*)))
      (second (or (assoc name (cddr set) :test #'string=)
                  (error "os.unix: ~A has no ~(~A~) constant ~A" system group name)))))

  (defun unix-const-p (system group name)
    "true when SYSTEM's tables give the constant NAME of GROUP"
    (let ((numbering (string (unix-system-fact system :numbers))))
      (some (lambda (e) (and (string= (string (first e)) numbering) (eq (second e) group)
                             (assoc name (cddr e) :test #'string=)))
            *unix-constants*)))

  (defun unix-pads (system own)
    "the positions, from 0, of the padding words among the arguments of SYSTEM's call OWN"
    (cdr (assoc own (unix-system-fact system :pads) :test #'string=)))

  (defun unix-call-words (system own shared)
    "the positions of the words of SYSTEM's call OWN that are SHARED's arguments, in order"
    (let ((pads (unix-pads system own))
          (n (length (getf (cdr (assoc shared *unix-calls* :test #'string=)) :args))))
      (loop for i from 0 below (+ n (length pads)) unless (member i pads) collect i)))

  (defun unix-declared (system)
    "((number \"its name\" \"shared name\") ...): the calls of SYSTEM's numbering that are declared. A table that
     gives an argument count which the declaration does not have is an error"
    (let ((renames (unix-system-fact system :calls))
          (refused (unix-system-fact system :refused))
          (numbers (unix-numbers system))
          (out nil))
      (dolist (r (append renames refused (unix-system-fact system :pads)))
        (unless (find (first r) numbers :key #'second :test #'string=)
          (error "os.unix: ~A names the call ~A, which its numbering has not" system (first r))))
      (dolist (n numbers (nreverse out))
        (let* ((own (second n))
               (shared (or (second (assoc own renames :test #'string=)) own))
               (call (assoc shared *unix-calls* :test #'string=)))
          (when (and call (not (assoc own refused :test #'string=)))
            (let ((argc (+ (length (getf (cdr call) :args)) (length (unix-pads system own)))))
              (when (and (third n) (/= (third n) argc))
                (error "os.unix: ~A's ~A has ~D arguments, the declaration of ~A ~D" system own (third n) shared
                       argc)))
            (push (list (first n) own shared) out)))))))

(defmacro defunix-call (name &key ret args)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *unix-calls* (cons '(,name :ret ,ret :args ,args)
                              (remove ,name *unix-calls* :key #'car :test #'string=)))
     ,name))

(defmacro define-unix-numbers (numbering &rest entries)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *unix-numbers* (cons '(,numbering ,@entries) (remove ',numbering *unix-numbers* :key #'car)))
     ',numbering))

(defmacro define-unix-constants (numbering group &rest entries)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *unix-constants*
           (cons '(,numbering ,group ,@entries)
                 (remove-if (lambda (e) (and (eq (first e) ',numbering) (eq (second e) ,group))) *unix-constants*)))
     ',numbering))

(defmacro define-unix-libraries (numbering &rest libraries)
  "a numbering bound by library and symbol: LIBRARIES is ((names . symbols) ...); a symbol and its synonyms have one
   binding id, and the first name is the one that :calls and :refused use"
  (let ((id 0) (bindings nil))
    (dolist (lib libraries)
      (dolist (symbol (rest lib))
        (push (list* (incf id) (first lib) symbol) bindings)))
    (setq bindings (nreverse bindings))
    `(progn
       (define-unix-numbers ,numbering ,@(mapcar (lambda (b) (list (first b) (third b))) bindings))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *unix-libraries* (cons '(,numbering ,@bindings) (remove ',numbering *unix-libraries* :key #'car)))
         ',numbering))))

(defmacro define-unix-conv (name &rest plist)
  "a system call's entry on one ISA, or a library's (:boundary :library). Its registers are ABI's ISA's, checked here.
  :number :immediate is a number that the instruction has"
  (let ((abi (getf plist :abi)))
    (dolist (r (remove nil (append (unless (eq (getf plist :number) :immediate) (list (getf plist :number)))
                                   (list (getf plist :result)) (getf plist :args))))
      (abi-reg-number abi r)))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *unix-convs* (acons ',name ',plist (remove ',name *unix-convs* :key #'car)))
     ',name))

(defmacro define-unix-system (name &rest plist)
  (setq *unix-systems* (acons name plist (remove name *unix-systems* :key #'car)))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *unix-systems* (acons ',name ',plist (remove ',name *unix-systems* :key #'car))))
     ,@(mapcar (lambda (d)
                 (let ((call (cdr (assoc (third d) *unix-calls* :test #'string=))))
                   `(,(intern "DEFSVC-DECL") ,(first d) ,(intern (string-upcase (third d)) :keyword) ,(second d)
                      :ret ,(getf call :ret) :args ,(getf call :args))))
               (unix-declared name))
     ',name))
