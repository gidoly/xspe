;;;; lw09_ctrl.lisp - BLOCK/RETURN-FROM/RETURN, LOOP, TAGBODY/GO, CASE/ECASE, DOTIMES return
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defparameter *cf-hits* 0)

(defun cf-key (x)
  (declare (type s64 x))
  (setq *cf-hits* (+ *cf-hits* 1))
  x)

(defun test-block (x)
  (declare (type s64 x))
  (block outer
    (let ((acc 0))
      (declare (type s64 acc))
      (block inner
        (when (< x 0) (return-from outer -99))
        (when (= x 0) (return-from inner 11))
        (setq acc (+ x 100)))
      (+ acc 1))))

(defun test-dotimes-ret (flag n)
  (declare (type s64 flag n))
  (dotimes (i (progn (when (/= flag 0) (return 777)) n) (+ i 1000))
    (when (= i 4) (return 400))))

(defun test-loops ()
  (let ((s 0) (i 0))
    (declare (type s64 s i))
    ;; infinite loop with return
    (let ((r (loop
               (setq i (+ i 1))
               (setq s (+ s i))
               (when (= i 5) (return s)))))
      (declare (type s64 r))
      (host-write-dec r) (host-newline))
    ;; loop while ... do
    (setq i 0 s 0)
    (loop while (< i 6) do
      (setq s (+ s (* i i)) i (+ i 1)))
    (host-write-dec s) (host-newline)
    ;; loop until ... do
    (setq i 10 s 0)
    (loop until (<= i 0) do
      (setq s (+ s i) i (- i 3)))
    (host-write-dec s) (host-newline)
    ;; loop repeat ... do
    (setq s 1)
    (loop repeat 4 do (setq s (* s 3)))
    (host-write-dec s) (host-newline)
    ;; loop do ... while
    (setq i 0 s 0)
    (loop do
      (setq i (+ i 1) s (+ s i))
      while (< i 4))
    (host-write-dec s) (host-newline)))

(defun test-tagbody (n)
  (declare (type s64 n))
  (let ((acc 0) (i 0))
    (declare (type s64 acc i))
    (tagbody
       (go start)
     unused-lbl
       (setq acc -1)
     start
       (when (>= i n) (go done))
       (setq acc (+ acc (* i 2)) i (+ i 1))
       (go start)
     done)
    acc))

(defun test-case (k)
  (declare (type s64 k))
  (case (cf-key k)
    (-1 10)
    (0 20)
    ((1 2 3) 30)
    (otherwise 40)))

(define-entry main "main" ()
  (host-write-dec (test-block -3)) (host-newline)
  (host-write-dec (test-block 0)) (host-newline)
  (host-write-dec (test-block 5)) (host-newline)
  (host-write-dec (test-dotimes-ret 1 10)) (host-newline)
  (host-write-dec (test-dotimes-ret 0 10)) (host-newline)
  (host-write-dec (test-dotimes-ret 0 3)) (host-newline)
  (test-loops)
  (host-write-dec (test-tagbody 6)) (host-newline)
  (host-write-dec (test-case -1)) (host-newline)
  (host-write-dec (test-case 0)) (host-newline)
  (host-write-dec (test-case 2)) (host-newline)
  (host-write-dec (test-case 99)) (host-newline)
  (host-write-dec *cf-hits*) (host-newline)
  0)
