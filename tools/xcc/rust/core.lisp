;;;; core.lisp - core as the checker reads it: src/lib/libcore's forms, as Rust text made at build time
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The text goes to the end of *SRC*, above the source, so no position of the source's moves. It is
;;;; checked as any module is, one time (check.lisp), so a declaration that does not type fails each test
;;;; of the checker.

(in-package :xcc.rust)

(defmacro def-core-source ()
  (labels ((seq (list sep fn)
             (let ((out ""))
               (dolist (x list out)
                 (setq out (if (string= out "") (funcall fn x)
                               (concatenate 'string out sep (funcall fn x)))))))
           (ty (x)
             (cond ((stringp x) x)
                   ((eq (car x) :ref) (format nil "&~A" (ty (cadr x))))
                   ((eq (car x) :mut) (format nil "&mut ~A" (ty (cadr x))))
                   ((eq (car x) :ptr) (format nil "*const ~A" (ty (cadr x))))
                   ((eq (car x) :mutptr) (format nil "*mut ~A" (ty (cadr x))))
                   ((eq (car x) :unit) "()")
                   (t (format nil "~A<~A>" (car x) (seq (cdr x) ", " #'ty)))))
           (expr (x)
             (cond
               ((stringp x) x)
               (t (let ((head (car x)) (a (cdr x)))
                    (cond
                      ((eq head :deref) (format nil "*~A" (expr (car a))))
                      ((eq head :not) (format nil "!~A" (expr (car a))))
                      ((eq head :neg) (format nil "-~A" (expr (car a))))
                      ((eq head :bin) (format nil "(~A ~A ~A)" (expr (cadr a)) (car a) (expr (caddr a))))
                      ((eq head :call) (format nil "~A(~A)" (car a) (seq (cdr a) ", " #'expr)))
                      ((eq head :mcall)
                       (format nil "(~A).~A(~A)" (expr (car a)) (cadr a) (seq (cddr a) ", " #'expr)))
                      ((eq head :tuple) (format nil "(~A)" (seq a ", " #'expr)))
                      ((eq head :if)
                       (format nil "if ~A { ~A } else { ~A }" (expr (car a)) (expr (cadr a)) (expr (caddr a))))
                      ((eq head :match)
                       (format nil "match ~A { ~A }" (expr (car a))
                               (seq (cdr a) " " (lambda (arm)
                                                  (format nil "~A => ~A," (expr (car arm)) (expr (cadr arm)))))))
                      ;; what the language cannot say: the declaration keeps the intrinsic's name
                      (t "loop {}"))))))
           (generic (g)
             (if (stringp g) g (format nil "~A = Self" (car g))))
           (generics (list)
             (if list (format nil "<~A>" (seq list ", " #'generic)) ""))
           (bound (b)
             (if (stringp b) b (format nil "~A<~A>" (car b) (seq (cdr b) ", " #'ty))))
           (param (p)
             (cond ((eq p :self) "self")
                   ((and (eq (car p) :ref) (eq (cadr p) :self)) "&self")
                   ((and (eq (car p) :mut) (eq (cadr p) :self)) "&mut self")
                   (t (format nil "~A: ~A" (car p) (ty (cadr p))))))
           (func (vis name generics params result body)
             (format nil "~Afn ~A~A(~A) -> ~A~A~%" vis name (generics generics) (seq params ", " #'param)
                     (ty result) (if body (format nil " { ~A }" (expr (car body))) ";")))
           ;; a trait's (:type name bound...), an impl's (:type name type), a method
           (member-text (m vis in-trait)
             (cond ((eq (car m) :fn) (func vis (cadr m) '() (caddr m) (cadddr m) (cddddr m)))
                   ((eq (car m) :missing) "")
                   (in-trait (if (cddr m)
                                 (format nil "type ~A: ~A;~%" (cadr m) (seq (cddr m) " + " #'bound))
                                 (format nil "type ~A;~%" (cadr m))))
                   (t (format nil "type ~A = ~A;~%" (cadr m) (ty (caddr m))))))
           (item (x self)
             (let ((head (car x)) (a (cdr x)))
               (case head
                 (:use (format nil "pub use ~A;~%" (car a)))
                 (:enum
                   (format nil "pub enum ~A~A { ~A }~%" (car a) (generics (cadr a))
                           (seq (cddr a) ", "
                                (lambda (v) (if (cdr v) (format nil "~A(~A)" (car v) (seq (cdr v) ", " #'ty))
                                                (car v))))))
                 (:trait
                   (format nil "pub trait ~A~A~A {~%~A}~%" (car a) (generics (cadr a))
                           (if (caddr a) (format nil ": ~A" (seq (caddr a) " + " #'bound)) "")
                           (seq (cdddr a) "" (lambda (m) (member-text m "" t)))))
                 (:private-trait (format nil "trait ~A {}~%" (car a)))
                 (:struct
                   (format nil "pub struct ~A~A~A~%" (car a) (generics (cadr a))
                           (if (cddr a)
                               (format nil " { ~A }"
                                       (seq (cddr a) ", "
                                            (lambda (f)
                                              (if (eq (car f) :pub)
                                                  (format nil "pub ~A: ~A" (cadr f) (ty (caddr f)))
                                                  (format nil "~A: ~A" (car f) (ty (cadr f)))))))
                               ";")))
                 (:fn (func "pub " (car a) (cadr a) (caddr a) (cadddr a) (cddddr a)))
                 (:each (seq (car a) "" (lambda (name) (seq (cdr a) "" (lambda (f) (item f name))))))
                 (t
                   (let ((gens (car a)) (trait (cadr a)) (for (caddr a)) (rest (cdddr a))
                         (args '()) (where '()))
                     (loop while (keywordp (car rest))
                           do (if (eq (car rest) :args) (setq args (cadr rest)) (setq where (cadr rest)))
                              (setq rest (cddr rest)))
                     (let ((self-ty (subst-self for self)))
                       (format nil "impl~A ~A~A~A {~%~A}~%" (generics gens)
                               (if trait
                                   (format nil "~A~A for " trait
                                           (if args (format nil "<~A>" (seq args ", " #'ty)) ""))
                                   "")
                               (ty self-ty)
                               (if where
                                   (format nil " where ~A"
                                           (seq where ", " (lambda (w) (format nil "~A: ~A" (car w) (bound (cadr w))))))
                                   "")
                               (seq (subst-self rest self) ""
                                    (lambda (m) (member-text m (if trait "" "pub ") nil))))))))))
           (missing ()
             (let ((out '()))
               (dolist (m libcore:*core-table* out)
                 (dolist (x (caddr m))
                   (when (eq (car x) :trait)
                     (dolist (y (cddddr x))
                       (when (eq (car y) :missing)
                         (push (list (list '= 'tr (list 'core-def (car m) (cadr x)))
                                     (cons 'or (mapcar (lambda (name) (list 'sym-is 'sym name)) (cdr y))))
                               out))))))))
           (subst-self (x self)
             (cond ((and self (equal x "$")) self)
                   ((consp x) (cons (subst-self (car x) self) (subst-self (cdr x) self)))
                   (t x))))
    (let ((text (format nil "mod core {~%~A}~%"
                        (seq libcore:*core-table* ""
                             (lambda (m)
                               (format nil "pub mod ~A {~%~A}~%" (car m)
                                       (seq (caddr m) "" (lambda (x) (item x nil))))))))
          (codes '()))
      (loop for i from (- (length text) 1) downto 0
            do (push (char-code (char text i)) codes))
      `(progn
         (defun core-missing-p (tr sym)
           "has core's trait TR a method SYM that libcore does not declare"
           (declare (type (unsigned-byte 32) tr sym) (ignorable tr sym))
           (cond ,@(missing) (t nil)))
         (defconstant +core-len+ ,(length text))
         (declaim (type (simple-array (unsigned-byte 8) (,(length text))) *core-text*))
         (defvar *core-text*
           (make-array ,(length text) :element-type '(unsigned-byte 8) :initial-contents ',codes))))))

(def-core-source)
