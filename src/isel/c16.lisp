;;;; c16.lisp - the CDC 1700 as an isel host: tiles of A, Q or a store, from storage-mode forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/cdc16 (pair name c16), in the way of the
;;;; 48-bit host (c48.lisp): A and Q (the :gpr file, places 0 and 1), no
;;;; register fields. A storage reference tile is taken in the storage
;;;; mode ([C1700RM] table 3-2: r 0, i 1, delta 0, the address w in the
;;;; second word, bit 15 clear, no index), so its address is w; a
;;;; register reference keeps its delta as an operand. The other modes are
;;;; address arithmetic before the operation: a recompiler knows them when
;;;; it translates and gives the tile the final address. The one's
;;;; complement adder's forms are the e-graph's (host-cdc.lisp). Prices:
;;;; src/isa/cdc16/cost.lisp.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(c16-insn-result c16-tiles c16-host c16-memory-model c16-assume c16-place c16-fixed-p c16-target))

  (defun c16-model-of (isa) (intern (symbol-name isa) :keyword))

  (defparameter *c16-mode* '(isa.cdc16::r isa.cdc16::i isa.cdc16::q isa.cdc16::x isa.cdc16::d isa.cdc16::wi))

  (defun c16-storage-p (insn)
    (find 'isa.cdc16::w (insn-fields insn) :key #'first))

  (defun c16-assume (insn)
    "the assumptions a c16 tile and a c16 guest instruction are taken under:
     a storage reference in the storage mode (r 0, i 1, delta 0, wi 0, no index)"
    (if (c16-storage-p insn)
        '((isa.cdc16::r . 0) (isa.cdc16::i . 1) (isa.cdc16::q . 0) (isa.cdc16::x . 0)
          (isa.cdc16::d . 0) (isa.cdc16::wi . 0))
        nil))

  (defun c16-fixed-p (insn f)
    "is field F of INSN fixed by C16-ASSUME"
    (and (c16-storage-p insn) (member f *c16-mode*)))

  (defun c16-place (key)
    "the kind of a write's place KEY: :a, :q, :effect for a store, or nil"
    (cond ((and (consp key) (eq (car key) :reg) (eql (second key) 0)) :a)
          ((and (consp key) (eq (car key) :reg) (eql (second key) 1)) :q)
          ((and (consp key) (eq (car key) :effect) (member (second key) '(mem-write smem-write))) :effect)
          (t nil)))

  (defun c16-ovf-write-p (w)
    "is W a write of the CDC 1700 OVERFLOW indicator ((:place (cdc16-ovf cpu)))?"
    (let ((key (car w)))
      (and (consp key) (eq (car key) :place) (consp (second key))
           (eq (car (second key)) 'isa.cdc16:cdc16-ovf))))

  (defun c16-insn-result (insn)
    "-> the place INSN writes under C16-ASSUME ((:reg 0) A, (:reg 1) Q, or (:effect
     mem-write)), its value, and clobbered indicators (:ovf); nil when it is no tile"
    (let ((w (guest-writes insn (c16-assume insn))))
      (let* ((ok (and (listp w) (every #'consp w) (every (lambda (x) (consp (car x))) w)))
             (ovf (and ok (some #'c16-ovf-write-p w)))
             (rest (and ok (remove-if #'c16-ovf-write-p w))))
        (when (= (length rest) 1)
          (let ((key (car (first rest))) (e (cdr (first rest))))
            (when (and (not (eq e :unknown)) (c16-place key) (not (reads-other-state-p e))
                       (not (tree-has 'isa.cdc16:cdc16-ovf e))
                       (or (not (eq (c16-place key) :effect)) (consp e)))
              (values key e (and ovf '(:ovf)))))))))

  (defparameter *c16-memory* '(:order :le :read le-mem :write le-store :address-width 64))

  (defun c16-memory-model (x isa)
    "X, an expression of CDC 16-bit model ISA, with its accesses in the c16 memory forms"
    (host-memory-model x (list :memory *c16-memory*) isa))

  (defun c16-tile (insn)
    "the tile of CDC 16-bit instruction INSN under C16-ASSUME, or nil"
    (multiple-value-bind (key e clobbers) (c16-insn-result insn)
      (when key
        (let* ((body (simp (c16-memory-model e (insn-isa insn))))
               (reads-a (tree-has '(:reg 0) body))
               (reads-q (tree-has '(:reg 1) body))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (c16-fixed-p insn (first f))) (tree-has (first f) body)) collect f)))
          (list :op (insn-name insn)
                :rkind (c16-place key)
                :params (append (and reads-a '(a)) (and reads-q '(q)) (mapcar #'first imms))
                :okinds (append (and reads-a '(:a)) (and reads-q '(:q))
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis '(((:reg 0) . a) ((:reg 1) . q)) body :test #'equal)
                :clobbers clobbers
                :traps nil)))))

  (defvar *c16-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")

  (defun c16-tiles (isa)
    "the tiles of CDC 16-bit model ISA"
    (or (gethash isa *c16-tiles*)
        (setf (gethash isa *c16-tiles*) (remove nil (mapcar #'c16-tile (isa-insn-list isa))))))

  (defun c16-gpr-width (isa)
    "GPR width of CDC 16-bit model ISA, derived from DEFREGS (HOST-GPR-WIDTH)"
    (or (host-gpr-width isa) 16))

  (defun c16-bind-target (w)
    "bind target for CDC 16-bit A/Q operands of width W"
    (lambda (tile var kind sub)
      (if (member kind '(:a :q))
          (funcall (width-bind-target w) tile var :i64 sub)
          sub)))

  (defun c16-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: A for :a, Q for :q, or a field or constant that fits (:field w)"
    (case kind
      (:a (equal expr '(:reg 0)))
      (:q (equal expr '(:reg 1)))
      (t (insn-leaf-p expr kind fields))))

  (defun c16-host (isa)
    "the host table (tile.lisp) of CDC 16-bit model ISA"
    (let ((m (c16-model-of isa)) (w (c16-gpr-width isa)))
      (list :tiles (lambda () (c16-tiles isa))
            :leaf-p #'c16-leaf-p
            :memory *c16-memory*
            :cost (lambda (op kind) (declare (ignore kind)) (or (isa.cdc16:cdc16-insn-cost-units m op) 1))
            :bind-target (c16-bind-target w)
            :operand (lambda (kind x) (if (member kind '(:a :q)) `(wrap ,w ,x) (insn-operand-value kind x))))))

  (defun c16-target (key)
    "target descriptor for a CDC 16-bit instruction write KEY: A, Q or (:store)"
    (case (c16-place key)
      (:a (list :rf 'isa.cdc16::gpr 0))
      (:q (list :rf 'isa.cdc16::gpr 1))
      (t '(:store)))))
