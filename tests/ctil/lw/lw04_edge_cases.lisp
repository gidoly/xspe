;;;; lw04_edge_cases.lisp - regression cases for eid 0 sentinel, signed -, floor/mod,
;;;; 64-bit if test, ash single-eval/bounds, cond single-element, and L-to-R eval order.
(in-package :core)

(defun ret42 () 42)

(defun test-sub-cmp ()
  (if (< (- 3 10) 0) 1 0))

(defun test-floor-mod ()
  (+ (* (floor -7 3) 100) (mod -7 3)))

(defun test-floor-mod-neg ()
  (+ (* (floor 7 -3) 100) (mod 7 -3)))

(defun test-if-u64 ()
  (if (ash 1 32) 1 0))

(defun test-ash-bounds (x)
  (declare (type s64 x))
  (+ (ash 0 64) (ash x -64) (ash 1 32)))

(defun test-ltr-eval ()
  (let ((x 10))
    (declare (type s64 x))
    (+ x (setq x 5))))

(defun test-cond-single ()
  (let ((calls 0))
    (declare (type s64 calls))
    (let ((r (cond ((progn (setq calls (+ calls 1)) 77))
                   (t 0))))
      (declare (type s64 r))
      (+ (* r 10) calls))))

(define-entry main "main" ()
  (host-write-dec (ret42)) (host-newline)
  (host-write-dec (test-sub-cmp)) (host-newline)
  (host-write-dec (test-floor-mod)) (host-newline)
  (host-write-dec (test-floor-mod-neg)) (host-newline)
  (host-write-dec (test-if-u64)) (host-newline)
  (host-write-dec (test-ash-bounds -5)) (host-newline)
  (host-write-dec (test-ltr-eval)) (host-newline)
  (host-write-dec (test-cond-single)) (host-newline)
  nil)
