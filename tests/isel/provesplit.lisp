;;;; provesplit.lisp - regression test for 1-bit field bit-test splitting in core::prove-small-field-split.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((fields '((immh . 4)))
      (expr '(if (= (bit-at immh 3) 1)
                 w64
                 (if (= (bit-at immh 2) 1)
                     w32
                     (if (= (bit-at immh 1) 1)
                         w16
                         w8)))))
  ;; 1. find-bit-split-test finds (= (bit-at f bit) k) inside IF conditions for fields only
  (unless (and (equal (core::find-bit-split-test expr fields) '(= (bit-at immh 3) 1))
               (equal (core::find-bit-split-test '(if (= (bit-at immh 0) 0) a b) fields)
                      '(= (bit-at immh 0) 0))
               (null (core::find-bit-split-test '(if (= (bit-at other 3) 1) a b) fields))
               (null (core::find-bit-split-test '(if (= (bit-at immh 3) 2) a b) fields))
               (null (core::find-bit-split-test '(if (= (bit-at immh idx) 1) a b) fields))
               (null (core::find-bit-split-test '(= (bit-at immh 3) 1) fields)))
    (error "find-bit-split-test mismatch"))

  ;; 2. subst-test-fold substitutes T/NIL for the exact test and folds IFs via simp
  (unless (and (equal (core::subst-test-fold expr '(= (bit-at immh 3) 1) t #'simp) 'w64)
               (equal (core::subst-test-fold expr '(= (bit-at immh 3) 1) nil #'simp)
                      '(if (= (bit-at immh 2) 1)
                           w32
                           (if (= (bit-at immh 1) 1)
                               w16
                               w8))))
    (error "subst-test-fold mismatch"))

  ;; 3. Recursive 3-level split decomposes into 4 single-width arms and keeps immh in fields
  (let ((arms nil)
        (seen-guards nil))
    (labels ((mock-prove (a2 b2 rf as2)
               (or (core::prove-small-field-split a2 b2 rf as2 #'simp
                                                  (lambda (g f) (declare (ignore g f)) nil)
                                                  #'mock-prove
                                                  (lambda (r1 r2) (declare (ignore r2)) r1))
                   (progn
                     (push (cons a2 b2) arms)
                     (push as2 seen-guards)
                     (unless (equal rf fields)
                       (error "bit-split dropped field from fields: ~S" rf))
                     '(:proved)))))
      (let ((r (mock-prove expr expr fields nil)))
        (unless (and (equal r '(:proved))
                     (= (length arms) 4)
                     (equal (nreverse arms)
                            '((w64 . w64) (w32 . w32) (w16 . w16) (w8 . w8)))
                     (every #'identity seen-guards))
          (error "3-level bit-split mismatch: r=~S arms=~S guards=~S" r arms seen-guards)))))

  ;; 4. unsat-fn skips unsatisfiable arms
  (let ((arms nil))
    (let ((r (core::prove-small-field-split
              '(if (= (bit-at immh 3) 1) w64 other)
              '(if (= (bit-at immh 3) 1) w64 other)
              fields nil #'simp
              (lambda (as2 rf)
                (declare (ignore rf))
                (equal as2 '(not (= (bit-at immh 3) 1))))
              (lambda (a2 b2 rf as2)
                (declare (ignore rf as2))
                (push (cons a2 b2) arms)
                '(:proved))
              (lambda (r1 r2) (declare (ignore r2)) r1))))
      (unless (and (equal r '(:proved))
                   (equal arms '((w64 . w64))))
        (error "unsat arm skip mismatch: r=~S arms=~S" r arms))))

  ;; 5. Any non-:proved arm returns NIL so prove-same falls back
  (let ((r (core::prove-small-field-split
            '(if (= (bit-at immh 3) 1) w64 other)
            '(if (= (bit-at immh 3) 1) w64 other)
            fields nil #'simp
            (lambda (as2 rf) (declare (ignore as2 rf)) nil)
            (lambda (a2 b2 rf as2)
              (declare (ignore b2 rf as2))
              (if (eq a2 'w64) '(:proved) '(:unknown)))
            (lambda (r1 r2) (declare (ignore r2)) r1))))
    (unless (null r)
      (error "non-proved arm should return NIL, got ~S" r)))

  ;; 6. *prove-bit-split-depth* = 0 disables bit-test splitting
  (let ((core::*prove-bit-split-depth* 0))
    (let ((r (core::prove-small-field-split
              expr expr fields nil #'simp
              (lambda (as2 rf) (declare (ignore as2 rf)) nil)
              (lambda (a2 b2 rf as2) (declare (ignore a2 b2 rf as2)) '(:proved))
              (lambda (r1 r2) (declare (ignore r2)) r1))))
      (unless (null r)
        (error "depth 0 should return NIL, got ~S" r)))))

(format t "PASS: provesplit~%")
