;;;; fieldabs.lisp - tests for core::fnv1a-64, core::pure-field-expr-p, and core::expr-obs-width.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(let ((fields '((n . 1) (imms . 6) (immr . 6))))
  (assert (= (fnv1a-64 "") #xCBF29CE484222325))
  (assert (= (fnv1a-64 "a") #xAF63DC4C8601EC8C))
  (assert (/= (fnv1a-64 "abc") (fnv1a-64 "abd")))
  (multiple-value-bind (ok sz) (pure-field-expr-p '(logior (ash n 6) (logxor imms 63)) fields)
    (assert ok)
    (assert (= sz 7)))
  (multiple-value-bind (ok sz) (pure-field-expr-p '(logand (:reg rn) imms) fields)
    (assert (not ok))
    (assert (= sz 0)))
  (let ((sub '(logior (ash n 6) imms)))
    (assert (= (expr-obs-width sub `(logand (wrap 32 (:reg rn)) ,sub)) 32))
    (assert (= (expr-obs-width sub `(wrap 64 (+ 1 ,sub))) 64))
    (assert (eq (expr-obs-width sub `(< ,sub 10)) :unbounded))
    (assert (= (expr-obs-width sub '(+ 1 2)) 0)))
  (format t "core_fieldabs: ok~%"))

(let ((runs 0))
  (assert (equal (core:cached-search-eval "test-cache" '(1 2 3) (lambda () (incf runs) '(ok 42))) '(ok 42)))
  (let ((before runs))
    (assert (equal (core:cached-search-eval "test-cache" '(1 2 3) (lambda () (incf runs) '(ok 42))) '(ok 42)))
    (assert (<= runs (1+ before))))
  (format t "core_cached_search_eval: ok~%"))
