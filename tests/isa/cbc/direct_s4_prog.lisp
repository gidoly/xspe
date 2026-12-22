;;;; direct_s4_prog.lisp - Slice 4 direct ctil --cbc / --cbc-native test program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises kit-level Lisp constructs:
;;;;   1. Function pointers (#'fn, (function fn), #'(lambda ...)) stored in
;;;;      locals, local/global arrays, and struct fields + indirect funcall
;;;;      dispatch via CBC callr.
;;;;   2. defstruct :include inheritance (single & multi-level, inherited
;;;;      defaults, base accessors on derived instances) and nested struct
;;;;      fields (local & global, struct type propagation through accessors).
;;;;   3. Non-capturing flet / labels (including self-recursion, mutual
;;;;      recursion, and taking #'local-fn pointers).
;;;;   4. Nested named block / return-from with values, block nil / return,
;;;;      and tagbody / go state-machine loops.
;;;; Expected return value from main: 1020 (low 8 bits = 252 for cbcaot --exec).

(defpackage :cbc.direct.s4
  (:use :cl :core))

(in-package :cbc.direct.s4)

;; 1. Function pointers & indirect funcall
(defun op-add (a b) (+ a b))
(defun op-sub (a b) (- a b))
(defun op-mul (a b) (* a b))

(defparameter *g-ops* (make-array 2 :initial-contents (list #'op-add #'op-mul)))

(defstruct dispatch-box
  (fn #'op-add)
  (arg 0 :type (signed-byte 64)))

(defun test-funcall ()
  (let ((acc 0)
        (fp #'op-add)
        (ops (make-array 3 :initial-contents (list #'op-add #'op-sub #'op-mul)))
        (box (make-dispatch-box :fn #'op-mul :arg 7))
        (lam #'(lambda (x y) (+ (* x 3) y))))
    ;; Local function pointer + reassignment
    (incf acc (funcall fp 10 25))                  ;; 35
    (setq fp #'op-mul)
    (incf acc (funcall fp 6 7))                    ;; 42
    ;; Local array of function pointers
    (incf acc (funcall (aref ops 0) 12 8))         ;; 20
    (incf acc (funcall (aref ops 1) 30 11))        ;; 19
    (incf acc (funcall (aref ops 2) 5 9))          ;; 45
    ;; Global array of function pointers
    (incf acc (funcall (aref *g-ops* 0) 4 6))      ;; 10
    (incf acc (funcall (aref *g-ops* 1) 3 8))      ;; 24
    ;; Struct field function pointer + mutation
    (incf acc (funcall (dispatch-box-fn box)
                       (dispatch-box-arg box) 4))  ;; 28
    (setf (dispatch-box-fn box) #'op-add)
    (incf acc (funcall (dispatch-box-fn box) 7 4)) ;; 11
    ;; Direct funcall #'fn + anonymous lambda pointer
    (incf acc (funcall #'op-sub 50 17))            ;; 33
    (incf acc (funcall lam 4 5))                   ;; 17
    acc))                                          ;; total = 284

;; 2. defstruct :include inheritance & nested structs
(defstruct inner-pt
  (x 0 :type (signed-byte 32))
  (y 0 :type (signed-byte 32)))

(defstruct base-node
  (id 1 :type (signed-byte 32))
  (tag 2 :type (unsigned-byte 16)))

(defstruct (child-node (:include base-node))
  (weight 0 :type (signed-byte 64))
  (pt (make-inner-pt :x 3 :y 4) :type inner-pt))

(defstruct (grand-node (:include child-node))
  (extra 0 :type (unsigned-byte 8)))

(defparameter *g-child*
  (make-child-node :tag 5 :weight 20 :pt (make-inner-pt :x 6 :y 7)))

(defun read-base-sum (b)
  (declare (type base-node b))
  (+ (base-node-id b) (base-node-tag b)))

(defun test-structs ()
  (let ((c (make-child-node :tag 9 :weight 100))
        (g (make-grand-node :id 2 :tag 3 :weight 40
                            :pt (make-inner-pt :x 8 :y 9)
                            :extra 5))
        (acc 0))
    ;; Base accessor called through helper on derived instance (id=1, tag=9)
    (incf acc (read-base-sum c))                   ;; 10
    ;; Mutate base slot via base accessor, read back via derived accessor
    (setf (base-node-id c) 15)
    (incf acc (child-node-id c))                   ;; 15
    ;; Mutate nested struct field and read via propagated local struct variable
    (setf (inner-pt-x (child-node-pt c)) 12)
    (let ((p (child-node-pt c)))
      (incf acc (+ (inner-pt-x p) (inner-pt-y p))));; 16
    ;; Multi-level inheritance + nested struct access
    (incf acc (+ (base-node-id g)
                 (child-node-tag g)
                 (child-node-weight g)
                 (inner-pt-x (child-node-pt g))
                 (inner-pt-y (grand-node-pt g))
                 (grand-node-extra g)))            ;; 67
    ;; Global nested struct with :include (inherited id=1)
    (incf acc (+ (base-node-id *g-child*)
                 (base-node-tag *g-child*)
                 (child-node-weight *g-child*)
                 (inner-pt-x (child-node-pt *g-child*))
                 (inner-pt-y (child-node-pt *g-child*)))) ;; 39
    (incf acc (child-node-weight c))               ;; 100
    acc))                                          ;; total = 247

;; 3. Non-capturing flet / labels
(defun test-flet-labels ()
  (let ((acc 0))
    (flet ((dbl (x) (* x 2))
           (tri (x) (+ x x x)))
      (incf acc (dbl 11))                          ;; 22
      (incf acc (tri 7))                           ;; 21
      (let ((fp #'tri))
        (incf acc (funcall fp 5))))                ;; 15
    (labels ((fact (n a)
               (if (<= n 1) a (fact (- n 1) (* n a))))
             (my-even (n)
               (if (= n 0) 1 (my-odd (- n 1))))
             (my-odd (n)
               (if (= n 0) 0 (my-even (- n 1)))))
      (incf acc (fact 5 1))                        ;; 120
      (incf acc (* 10 (my-even 6)))                ;; 10
      (incf acc (* 7 (my-odd 5)))                  ;; 7
      (incf acc (* 3 (my-even 5))))                ;; 0
    acc))                                          ;; total = 195

;; 4. Nested block/return-from & tagbody/go state machine
(defun test-block-tagbody ()
  (let ((b1 (block outer
              (let ((v (block inner
                         (let ((x 10))
                           (when (= x 10)
                             (return-from inner (+ x 32)))
                           999))))
                (when (> v 40)
                  (return-from outer (+ v 8)))
                0)))
        (b2 (+ 100
               (block mid
                 (block skip
                   (return-from mid 25))
                 999)))
        (st 0)
        (n 0)
        (sm-acc 0))
    (tagbody
      (go state-0)
     state-0
      (setq st 0)
      (incf sm-acc 10)
      (incf n 1)
      (go state-1)
     state-1
      (setq st 1)
      (incf sm-acc (* n 3))
      (when (< n 4) (go state-0))
      (go state-2)
     state-2
      (setq st 2)
      (incf sm-acc 5)
      (go done)
     done)
    (let ((b3 (block nil
                (let ((i 0))
                  (tagbody
                   loop
                    (incf i 1)
                    (when (= i 6) (return (* i 7)))
                    (go loop))))))
      (+ b1 b2 sm-acc st b3))))                    ;; 50+125+75+2+42 = 294

(define-entry main "main" ()
  (+ (test-funcall)
     (test-structs)
     (test-flet-labels)
     (test-block-tagbody)))                        ;; 284+247+195+294 = 1020
