;;;; lw12_macros_defstore.lisp - user DEFMACRO expansion, DEFSTORE inline arrays, macro SETF places
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defconstant +st-cap+ 16)

(defstore st *st*
  (cnt)
  (acc nil (signed-byte 64))
  (buf +st-cap+ (unsigned-byte 32))
  (tag +st-cap+ (unsigned-byte 8)))

(defmacro st (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "ST-~A" slot) :core)))
    (if index-p `(aref (,reader *st*) ,index) `(,reader *st*))))

(defmacro add-twice (x y)
  `(+ ,x ,y ,y))

(defmacro bump-slot (idx delta)
  `(setf (st buf ,idx) (+ (st buf ,idx) ,delta)))

(defun st-push (v tbyte)
  (declare (type u32 v tbyte))
  (let ((i (st cnt)))
    (declare (type u32 i))
    (setf (st buf i) v
          (st tag i) tbyte
          (st cnt) (+ i 1)
          (st acc) (+ (st acc) (add-twice v 3)))
    i))

(defun st-sum ()
  (let ((s 0))
    (declare (type s64 s))
    (dotimes (i (st cnt))
      (setq s (+ s (* (st buf i) (+ (st tag i) 1)))))
    (+ s (st acc))))

(define-entry main "main" ()
  (st-push 10 2)
  (st-push 25 4)
  (st-push 7 1)
  (bump-slot 1 5)
  (host-write-dec (st cnt)) (host-newline)
  (host-write-dec (st buf 1)) (host-newline)
  (host-write-dec (st tag 0)) (host-newline)
  (host-write-dec (st acc)) (host-newline)
  (host-write-dec (st-sum)) (host-newline)
  0)
