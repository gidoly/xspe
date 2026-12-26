;;;; lw05_globals_const.lisp - defconstant, defvar, defparameter, global setq, shadowing
(in-package :core)

(defconstant +lw-k+ 100)
(declaim (type u32 *lw-u*))
(defvar *lw-u* 7)
(declaim (type s64 *lw-s*))
(defparameter *lw-s* -15)

(defun bump-globals (d)
  (declare (type s64 d))
  (setq *lw-u* (+ *lw-u* 3))
  (setq *lw-s* (+ *lw-s* d))
  (+ +lw-k+ *lw-u* *lw-s*))

(defun combine-globals ()
  (let ((local-s 500))
    (declare (type s64 local-s))
    (+ local-s *lw-u* *lw-s*)))

(define-entry main "main" ()
  (host-write-dec (bump-globals 20)) (host-newline)
  (host-write-dec (bump-globals -5)) (host-newline)
  (host-write-dec (combine-globals)) (host-newline)
  (host-write-dec *lw-s*) (host-newline)
  (host-write-udec *lw-u*) (host-newline)
  nil)
