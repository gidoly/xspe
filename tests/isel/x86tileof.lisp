;;;; x86tileof.lisp - X86-TILE-OF by a table per tile list, against the search of the lists it replaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; X86-TILE-OF finds an operation's tile in X86-SCALAR-TILES, then in X86-TILES, through a table per
;;;; list (each operation's first tile), made when it meets a list it has no table of: the tile a search
;;;; of those lists finds, for every operation, as a copy (EQUAL, not the same object) too; NIL for an
;;;; operation no tile has; the same table while the list is the same, a new one for a list made again;
;;;; the first of two tiles with one operation. The flag pairs' samples keep core's *UNDEFINED* as it was.
(in-package :isel)
(defun search-tile (op)
  (or (find op (x86-scalar-tiles) :key (lambda (x) (getf x :op)) :test #'equal)
      (find op (x86-tiles) :key (lambda (x) (getf x :op)) :test #'equal)))
(let* ((*x86-plan-tiles* nil)
       (ops (remove-duplicates (mapcar (lambda (tl) (getf tl :op)) (append (x86-scalar-tiles) (x86-tiles)))
                               :test #'equal)))
  (format t "~D operations; the tile the search finds, found for a copy of each: ~D~%"
          (length ops) (count-if (lambda (op) (eq (x86-tile-of (copy-tree op)) (search-tile op))) ops))
  (format t "an operation no tile has: ~S~%" (x86-tile-of '(:out no-such-form)))
  ;; LEA computes an effective address without accessing memory, so it must never become a :mem tile
  (when (or (x86-tile-of '(:mem isa.x86::lea.r32.m)) (x86-tile-of '(:mem isa.x86::lea.r64.m)))
    (error "LEA must not produce a :mem tile"))
  (let ((a (cdr *x86-tiles-by-op*)))
    (x86-tile-of '(:out no-such-form))
    (format t "the same list again, the same table: ~:[no~;yes~]~%" (eq a (cdr *x86-tiles-by-op*))))
  ;; an operation of the vector tiles alone (the scalar list's table answers before X86-TILES's)
  (let* ((scalar (let ((h (make-hash-table :test 'equal)))
                   (dolist (tl (x86-scalar-tiles) h) (setf (gethash (getf tl :op) h) t))))
         (vop (getf (find-if (lambda (tl) (not (gethash (getf tl :op) scalar))) (x86-tiles)) :op))
         (old (cdr *x86-tiles-by-op*))
         (*x86-tiles* (append (x86-tiles) (list (list :op vop :body 'second-of-its-operation)))))
    (format t "a list made again with a second tile of one operation: a new table: ~:[no~;yes~], the first tile found: ~:[no~;yes~]~%"
            (progn (x86-tile-of vop) (not (eq old (cdr *x86-tiles-by-op*))))
            (eq (x86-tile-of vop) (search-tile vop)))))
;; a float tile's operands are those its body reads, as its lane tiles read them: a plan made through the lane
;; tiles has one operand each, and the emitter finds each of the form's operands by its place among them (an EVEX
;; form writes its lanes into its write-only destination one by one, which is no read of it)
(format t "float tiles whose operands are not those their body and lane tiles read: ~S~%"
        (loop for tl in (x86-float-tiles)
              for form = (find (getf tl :op) (isa.x86:x86-form-list) :key #'isa.x86:x86f-name)
              ;; the compare tiles take their predicate as an immediate, the lane tiles' third operand
              when (and form (every (lambda (k) (eq k :v128)) (getf tl :okinds))
                        (not (and (equal (getf tl :params)
                                         (loop for o in (isa.x86:x86f-operands form)
                                               when (mentions-p (getf tl :body) (list (first o))) collect (first o)))
                                  (equal (getf tl :params) (second (first (getf tl :lanes)))))))
                collect (getf tl :op)))
;; BT leaves OF and SF undefined, so the samples of its pairs with SETL and the like make undefined values: core's
;; *UNDEFINED*, which kit.c starts with, stays as the build had it, as it does when the pairs run in workers
(let ((core:*undefined* 0)
      (bt (find "BT.R/M64.R64" (isa.x86:x86-form-list) :key (lambda (f) (symbol-name (isa.x86:x86f-name f)))
                :test #'string=))
      (consumers (loop for f in (isa.x86:x86-form-list) for c = (x86-cc-condition f) when c collect (cons f c))))
  (format t "BT r/m64, r64: ~D flag pair tiles, core's *undefined* after their samples: ~D~%"
          (length (x86-cc-producer-tiles bt consumers)) core:*undefined*))
