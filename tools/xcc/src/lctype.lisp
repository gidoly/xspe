;;;; lctype.lisp - the C front end: what a C type is to the IR, and C's conversions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The C types of parse.lisp as the width codes, classes and signs of ir.lisp. C's alone: the promotions, the
;;;; usual arithmetic conversions, void, bit-fields and what decays to a pointer are not the IR's.

(in-package :xcc)

;;; ---- what a C type is to the IR --------------------------------------------------------------------------

(defun isptr (t1)
  (declare (type (unsigned-byte 32) t1))
  (let ((k (ct kind (ct-unqual t1))))
    (declare (type (unsigned-byte 32) k))
    (or (= k +ct-ptr+) (= k +ct-array+) (= k +ct-func+))))

(defun ptrint ()
  "the unsigned integer type of a pointer's size"
  (let ((tg (lw tg)))
    (declare (type (unsigned-byte 32) tg))
    (cond ((= (tg-size-ptr tg) (tg-size-int tg)) (ct-basic +ct-uint+))
          ((= (tg-size-ptr tg) (tg-size-long tg)) (ct-basic +ct-ulong+))
          (t (ct-basic +ct-ullong+)))))

(defun ptrw ()
  "the width code of a pointer"
  (wcode (tg-size-ptr (lw tg))))

(defvar *sgn* 0 "whether the type tw looked at is signed")
(declaim (type (unsigned-byte 8) *sgn*))

(defun tw (t0)
  "the width code of a value of type T0, *SGN* whether it is signed; -1: a type with no value in a register"
  (declare (type (unsigned-byte 32) t0))
  (let ((t1 (ct-unqual t0)))
    (declare (type (unsigned-byte 32) t1))
    (setq *sgn* 0)
    (cond ((isptr t1) (ptrw))
          ((= (ct kind t1) +ct-float+) 2)       ; the bits
          ((= (ct kind t1) +ct-double+) 3)
          ((not (ct-is-int t1)) -1)
          (t (let ((s (ct-scalar t1)))
               (declare (type (unsigned-byte 32) s))
               (cond ((= s 0) -1)
                     (t (setq *sgn* (if (= (ash s -8) +k-sint+) 1 0))
                        (cond ((= (ash s -8) +k-bool+) 0)
                              ((/= (mod (logand s #xFF) 8) 0) -1)
                              (t (wcode (floor (logand s #xFF) 8)))))))))))

(defmacro need (t0 what)
  "lower.c's need: T0's width code (*SGN* its sign), or refused as WHAT of its type (-1)"
  (let ((v (gensym "T")) (w (gensym "W")))
    `(let* ((,v ,t0) (,w (tw ,v)))
       (declare (type (unsigned-byte 32) ,v) (type (signed-byte 32) ,w))
       (when (< ,w 0) (lrefuse ,what " of type " (:ct ,v)))
       ,w)))

(defun isbool (t1)
  (declare (type (unsigned-byte 32) t1))
  (= (ct kind (ct-unqual t1)) +ct-bool+))

(defun isflt (t1)
  "float or double: binary32 or binary64, its bits in a register"
  (declare (type (unsigned-byte 32) t1))
  (let ((k (ct kind (ct-unqual t1))))
    (declare (type (unsigned-byte 32) k))
    (or (= k +ct-float+) (= k +ct-double+))))

(defun fbits (t1 v)
  "the bits of V as a value of the floating type T1"
  (declare (type (unsigned-byte 32) t1) (type double-float v))
  (if (= (ct kind (ct-unqual t1)) +ct-float+)
      (f32-bits v)
      (f64-bits v)))

(defun isagg (t1)
  "a struct or a union: its value is the address of its bytes"
  (declare (type (unsigned-byte 32) t1))
  (let ((k (ct kind (ct-unqual t1))))
    (declare (type (unsigned-byte 32) k))
    (or (= k +ct-struct+) (= k +ct-union+))))

(defmacro objsize (t0 what)
  "lower.c's objsize: the bytes of an object of type T0 (1 for void and a function), or refused as WHAT"
  (let ((v (gensym "T")))
    `(let ((,v (ct-unqual ,t0)))
       (declare (type (unsigned-byte 32) ,v))
       (cond ((or (= (ct kind ,v) +ct-void+) (= (ct kind ,v) +ct-func+)) 1) ; GNU C's arithmetic on void *
             ((or (= (ct size ,v) 0) (and (= (ct kind ,v) +ct-array+) (< (ct count ,v) 0)))
              (lrefuse ,what " of a type with no size")
              (ct size ,v))
             (t (ct size ,v))))))

(defun irk (t0)
  "the class ir-convert takes a value of type T0 as"
  (declare (type (unsigned-byte 32) t0))
  (cond ((isflt t0) +irk-float+) ((isbool t0) +irk-bool+) (t +irk-int+)))

(defun conv (r from to s)
  "the value in R, of type FROM, as a value of type TO; S is free"
  (declare (type (unsigned-byte 32) r from to s))
  (block conv
    (when (or (= (ct kind (ct-unqual to)) +ct-void+) (= (ct kind (ct-unqual from)) +ct-void+))
      (return-from conv 0))
    (when (and (isagg from) (isagg to) (= (ct-unqual from) (ct-unqual to)))
      (return-from conv 0))                     ; the same bytes
    (let* ((fw (need from "a conversion from a value")) (fs *sgn*)
           (tw1 (need to "a conversion to a value")) (ts *sgn*))
      (declare (type (signed-byte 32) fw tw1) (type (unsigned-byte 8) fs ts))
      (unless (lw-ok) (return-from conv 0))
      (ir-convert r (irk from) fw fs (irk to) tw1 ts s))
    0))

(defun converts (from to)
  "whether conv writes an instruction for this pair of types"
  (declare (type (unsigned-byte 32) from to))
  (cond ((or (= (ct kind (ct-unqual to)) +ct-void+) (= (ct kind (ct-unqual from)) +ct-void+)) nil)
        ((and (isagg from) (isagg to) (= (ct-unqual from) (ct-unqual to))) nil)
        (t (let* ((fw (need from "a conversion from a value")) (fs *sgn*) (tw1 (need to "a conversion to a value")))
             (declare (type (signed-byte 32) fw tw1) (type (unsigned-byte 8) fs))
             (ir-converts-p (irk from) fw fs (irk to) tw1)))))

(defun cv (src dst from to s)
  "the value in SRC as a value of type TO: SRC itself where no instruction is needed (SRC can be an object's
   register, which is not written), else DST"
  (declare (type (unsigned-byte 32) src dst from to s))
  (if (not (converts from to))
      src
      (progn (ir-move dst src) (conv dst from to s) dst)))
