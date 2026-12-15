;;;; f8.lisp - the Fairchild F8 as an isel host: its tiles, from the DEFF8 semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/f8 (docs/isa.md, "As a host"), as the 6502's
;;;; (m65.lisp) and the CDC 160's (c12.lisp): the accumulator A is a fixed
;;;; register (DEFREGS a, the place (:rf a)), so a tile's register operand
;;;; and result are of the kind :a. GUEST-WRITES of each instruction gives
;;;; what it writes:
;;;;
;;;;   - a flag of W that it writes is a clobber, not a result; an
;;;;     instruction that READS W (LNK, a branch) is no tile;
;;;;   - what is left must be one write, to A. Its operands: A when it reads
;;;;     A, and its fields (ii, nib: (:field w));
;;;;   - an instruction that also writes the ISAR, DC0, PC0 or the hold flag
;;;;     (the scratchpad forms, LM, ST, the jumps), reads a scratchpad byte,
;;;;     memory or a port, or raises, is no tile: its value is not a function
;;;;     of A and its fields.
;;;;
;;;; Every model can be a host (F8-HOST of its ISA): a tile costs its clocks
;;;; on that model ([F3850DS] table 3, the CLOCKS of ops.lisp). No
;;;; hand-written selector: the tiles are the instructions.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(f8-insn-result f8-tiles f8-host f8-plan-code))

  (defparameter *f8-a* '(:rf isa.f8::a) "the place of A in GUEST-WRITES")

  (defun f8-flag-write-p (w)
    (let ((key (car w)))
      (and (eq (car key) :place) (consp (second key)) (eq (car (second key)) :flag))))

  (defun f8-insn-result (insn)
    "-> the place INSN writes (A), its value, and the flags it clobbers; nil
     when it is no tile"
    (let* ((w (guest-writes insn (guest-assumptions insn)))
           (w (and (listp w) (every #'consp w) (latest-writes w)))
           (flags (remove-if-not #'f8-flag-write-p w))
           (rest (remove-if #'f8-flag-write-p w)))
      (when (= (length rest) 1)
        (let ((key (car (first rest))) (e (cdr (first rest))))
          (when (and (not (eq e :unknown)) (equal key (list :place *f8-a*))
                     (not (reads-other-state-p (subst 'a *f8-a* e :test #'equal))))
            (values key e (mapcar (lambda (f) (third (second (car f)))) flags)))))))

  (defun f8-tile (insn)
    "the tile of F8 instruction INSN, from its semantics, or nil"
    (multiple-value-bind (key e clobbers) (f8-insn-result insn)
      (when key
        (let* ((body (simp e))
               (reads-a (tree-has *f8-a* body))
               (imms (loop for f in (insn-fields insn) when (tree-has (first f) body) collect f)))
          (list :op (insn-name insn)
                :rkind :a
                :params (append (and reads-a '(a)) (mapcar #'first imms))
                :okinds (append (and reads-a '(:a)) (mapcar (lambda (f) (list :field (third f))) imms))
                :body (if reads-a (subst 'a *f8-a* body :test #'equal) body)
                :clobbers clobbers
                :traps nil)))))

  (defvar *f8-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")

  (defun f8-tiles (isa)
    "the tiles of F8 model ISA"
    (or (gethash isa *f8-tiles*)
        (setf (gethash isa *f8-tiles*) (remove nil (mapcar #'f8-tile (isa-insn-list isa))))))

  (defun f8-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: A for :a, or a field or constant that fits (:field w)"
    (if (eq kind :a)
        (equal expr *f8-a*)
        (insn-leaf-p expr kind fields)))

  (defun f8-host (isa)
    "the host table (tile.lisp) of F8 model ISA"
    (list :tiles (lambda () (f8-tiles isa))
          :leaf-p #'f8-leaf-p
          :cost (lambda (op kind) (declare (ignore kind)) (isa.f8:f8-op-clocks (isa.f8::f8-op op)))
          :operand (lambda (kind x) (if (eq kind :a) `(wrap 8 ,x) (insn-operand-value kind x)))))

  (defun f8-plan-code (plan)
    "the tiles of PLAN in the order they run: ((op operand ...) ...), an
     operand a field's leaf (a guest field or a constant). An operand of
     kind :a is the plan before it, whose result is in A"
    (if (eq (car plan) :leaf)
        nil
        (let ((code nil) (vals nil))
          (loop for k in (fourth plan) for sp in (nthcdr 4 plan)
                do (if (eq k :a)
                       (setq code (append code (f8-plan-code sp)))
                       (push (second sp) vals)))
          (append code (list (cons (second plan) (nreverse vals))))))))
