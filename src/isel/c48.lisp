;;;; c48.lisp - the CDC 1604 as an isel host: tiles of A, Q or a store, from direct-addressed (b = 0) forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/cdc48 (pair name c48), in the way of the
;;;; 12-bit host (c12.lisp): the line has two accumulators, A and Q (the
;;;; :gpr file, places 0 and 1), no register fields. A tile is an
;;;; instruction with b = 0 (no index, no indirect word) that writes one
;;;; place: A, Q or a storage word, its value a function of A, Q, m and
;;;; the storage. b 1-6 and 7 are address arithmetic before the operation:
;;;; a recompiler knows b when it translates and gives the tile the final
;;;; m. The one's complement adder's forms are the e-graph's (host-cdc.lisp).
;;;; Prices: src/isa/cdc48/cost.lisp.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(c48-insn-result c48-tiles c48-host c48-memory-model c48-assume c48-place c48-target))

  (defun c48-model-of (isa) (intern (symbol-name isa) :keyword))

  (defun c48-assume (insn)
    "the assumptions a c48 tile and a c48 guest instruction are taken under: b 0"
    (declare (ignore insn))
    '((isa.cdc48::b . 0)))

  (defun c48-place (key)
    "the kind of a write's place KEY: :a, :q, :effect for a store, or nil"
    (cond ((and (consp key) (eq (car key) :reg) (eql (second key) 0)) :a)
          ((and (consp key) (eq (car key) :reg) (eql (second key) 1)) :q)
          ((and (consp key) (eq (car key) :effect) (member (second key) '(mem-write smem-write))) :effect)
          (t nil)))

  (defun c48-fault-write-p (w)
    "is W a read-modify-write of the CDC 1604 fault indicator (cdc48-fault)?"
    (let ((key (car w)))
      (or (and (consp key) (eq (car key) :place) (consp (second key))
               (eq (car (second key)) 'isa.cdc48:cdc48-fault))
          (and (consp key) (eq (car key) :effect)
               (eq (second key) 'isa.cdc48:cdc48-fault)))))

  (defun c48-insn-result (insn)
    "-> the place INSN writes under b 0 ((:reg 0) A, (:reg 1) Q, or (:effect
     mem-write)), its value, and clobbered indicators (:fault); nil when it is no tile"
    (let ((w (guest-writes insn (c48-assume insn))))
      (let* ((ok (and (listp w) (every #'consp w) (every (lambda (x) (consp (car x))) w)))
             (flt (and ok (some #'c48-fault-write-p w)))
             (rest (and ok (remove-if #'c48-fault-write-p w))))
        (when (= (length rest) 1)
          (let ((key (car (first rest))) (e (cdr (first rest))))
            (when (and (not (eq e :unknown)) (c48-place key) (not (reads-other-state-p e))
                       (not (tree-has 'isa.cdc48:cdc48-fault e))
                       (or (not (eq (c48-place key) :effect)) (consp e)))
              (values key e (and flt '(:fault)))))))))

  (defparameter *c48-memory* '(:order :le :read le-mem :write le-store :address-width 64))

  (defun c48-memory-model (x isa)
    "X, an expression of CDC 48-bit model ISA, with its accesses in the c48 memory forms"
    (host-memory-model x (list :memory *c48-memory*) isa))

  (defun c48-tile (insn)
    "the tile of CDC 48-bit instruction INSN under b 0, or nil"
    (multiple-value-bind (key e clobbers) (c48-insn-result insn)
      (when key
        (let* ((body (simp (c48-memory-model e (insn-isa insn))))
               (reads-a (tree-has '(:reg 0) body))
               (reads-q (tree-has '(:reg 1) body))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (eq (first f) 'isa.cdc48::b)) (tree-has (first f) body)) collect f)))
          (list :op (insn-name insn)
                :rkind (c48-place key)
                :params (append (and reads-a '(a)) (and reads-q '(q)) (mapcar #'first imms))
                :okinds (append (and reads-a '(:a)) (and reads-q '(:q))
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis '(((:reg 0) . a) ((:reg 1) . q)) body :test #'equal)
                :clobbers clobbers
                :traps nil)))))

  (defvar *c48-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")

  (defun c48-tiles (isa)
    "the tiles of CDC 48-bit model ISA"
    (or (gethash isa *c48-tiles*)
        (setf (gethash isa *c48-tiles*) (remove nil (mapcar #'c48-tile (isa-insn-list isa))))))

  (defun c48-gpr-width (isa)
    "GPR width of CDC 48-bit model ISA, derived from DEFREGS (HOST-GPR-WIDTH)"
    (or (host-gpr-width isa) 48))

  (defun c48-bind-target (w)
    "bind target for CDC 48-bit A/Q operands of width W"
    (lambda (tile var kind sub)
      (if (member kind '(:a :q))
          (funcall (width-bind-target w) tile var :i64 sub)
          sub)))

  (defun c48-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: A for :a, Q for :q, or a field or constant that fits (:field w)"
    (case kind
      (:a (equal expr '(:reg 0)))
      (:q (equal expr '(:reg 1)))
      (t (insn-leaf-p expr kind fields))))

  (defun c48-host (isa)
    "the host table (tile.lisp) of CDC 48-bit model ISA"
    (let ((m (c48-model-of isa)) (w (c48-gpr-width isa)))
      (list :tiles (lambda () (c48-tiles isa))
            :leaf-p #'c48-leaf-p
            :memory *c48-memory*
            :cost (lambda (op kind) (declare (ignore kind)) (or (isa.cdc48:cdc48-insn-cost-units m op) 1))
            :bind-target (c48-bind-target w)
            :operand (lambda (kind x) (if (member kind '(:a :q)) `(wrap ,w ,x) (insn-operand-value kind x))))))

  (defun c48-target (key)
    "target descriptor for a CDC 48-bit instruction write KEY: A, Q or (:store)"
    (case (c48-place key)
      (:a (list :rf 'isa.cdc48::gpr 0))
      (:q (list :rf 'isa.cdc48::gpr 1))
      (t '(:store)))))
