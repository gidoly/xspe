;;;; covermem.lisp - a cover with its own memo table, made inside another cover, is a cover from the top.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host's lane cover makes the covers of a lane's body with a memo table
;;;; of their own, inside the cover of an instruction. A cover that met a
;;;; cycle is kept only until the cover from the top of its memo table ends
;;;; (tile.lisp, *COVER-SCRATCH*), so such a cover must not read what a cover
;;;; with another memo table kept that way.
;;;;
;;;; Here (k) is spelled (p), and (p) is spelled (k) or the operand (l): a
;;;; cycle. Under the cover of (p), (k) meets (p) under way and has no cover.
;;;; From the top, (k) is covered through (p), by (l).

(in-package :isel)

(defun spellings (expr kind)
  (declare (ignore kind))
  (cond ((equal expr '(p)) (list '(k) '(l)))
        ((equal expr '(k)) (list '(p)))))

(defun cover-k ()
  "the cover of (k) with a memo table of its own, after (p) was covered with another"
  (cover '(p) :u32 nil (make-hash-table :test 'equal))
  (cover '(k) :u32 nil (make-hash-table :test 'equal)))

(defun show (what cost plan)
  (format t "~A: ~:[no cover~;~:*cost ~D, ~S~]~%" what cost plan))

(let ((*alternatives* 'spellings)
      (*leaf-p* (lambda (expr kind leaves) (declare (ignore kind leaves)) (equal expr '(l))))
      (*rewrites* nil)
      ;; one host operation, which none of these expressions is
      (*tile-source* (let ((tiles (list (list :op 'other :rkind :u32 :params '(x) :okinds '(:u32) :body '(other x)))))
                       (lambda () tiles))))
  (multiple-value-bind (cost plan) (cover-k)
    (show "(k) with its own memo table" cost plan))
  ;; the same two covers, made inside the cover of another expression
  (let ((*lane-cover* (lambda (expr kind leaves memo)
                        (declare (ignore expr kind leaves memo))
                        (cover-k))))
    (multiple-value-bind (cost plan) (cover '(logand (a) (b)) :u32 nil (make-hash-table :test 'equal))
      (show "the same inside another cover" cost plan)))
  ;; regression: ctx-memo-table invalidates on context change and cap, and cover :eq-cache matches memo
  (let* ((box (cons nil nil))
         (a (list 1)) (b (list 2))
         (t1 (core::ctx-memo-table box (list a b) 2)))
    (setf (gethash 'k1 t1) 11)
    (unless (eql (gethash 'k1 (core::ctx-memo-table box (list a b) 2)) 11)
      (error "ctx-memo-table missed same context"))
    (setf (gethash 'k2 t1) 22)
    (unless (zerop (hash-table-count (core::ctx-memo-table box (list a b) 2)))
      (error "ctx-memo-table did not clear at cap"))
    (setf (gethash 'k1 t1) 33)
    (unless (zerop (hash-table-count (core::ctx-memo-table box (list a (list 2)) 2)))
      (error "ctx-memo-table did not clear on context change")))
  (let* ((m (make-hash-table :test 'equal))
         (e (list 'p)))
    (multiple-value-bind (c1 p1) (cover e :u32 nil m)
      (multiple-value-bind (c2 p2) (cover e :u32 nil m)
        (unless (and (eql c1 c2) (equal p1 p2) (gethash :eq-cache m))
          (error "cover :eq-cache mismatch"))))))
