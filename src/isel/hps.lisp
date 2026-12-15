;;;; hps.lisp - the HP Saturn as an isel host: its tiles, from the Saturn's own semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/saturn (docs/isa.md, "As a host"; its pair
;;;; name is hps, XSPE_PAIR_NAME_saturn). As the 6502's (m65.lisp) and the
;;;; CDC 160's (c12.lisp): the working registers A B C D are fixed by the
;;;; opcode, not by a register field, so each is its own operand kind (:wa
;;;; :wb :wc :wd). An instruction is a tile when it writes one working
;;;; register and nothing else, from working registers and its fields: a
;;;; field transfer or clear of a fixed field (A, B, W) and the logic of the
;;;; "f" forms with a fixed field. An instruction that writes the Carry too
;;;; (the arithmetic), reads P (the P and WP fields), the mode (SETDEC), the
;;;; memory or the return stack is no tile: symexec gives it two places or a
;;;; read of other state. No hand-written selector: the tiles are the
;;;; instructions.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(hps-insn-result hps-tiles hps-host *hps-kinds* hps-target))

  (defparameter *hps-kinds* '(:wa :wb :wc :wd) "the operand kind of each working register")

  (defun hps-model-of (isa) (intern (symbol-name isa) :keyword))

  (defun hps-reg-p (key)
    "the working register 0 to 3 that KEY, a write's place, is; or nil"
    (and (consp key) (eq (car key) :reg) (integerp (second key)) (<= 0 (second key) 3) (second key)))

  (defun hps-insn-result (insn)
    "-> the place INSN writes ((:reg k), k a working register) and its value; nil when it is no tile"
    (let* ((w0 (guest-writes insn (guest-assumptions insn)))
           (w (and (listp w0) (every #'consp w0) (every (lambda (x) (consp (car x))) w0) w0)))
      (when (= (length w) 1)
        (let ((key (car (first w))) (e (cdr (first w))))
          (when (and (hps-reg-p key) (not (eq e :unknown)) (not (reads-other-state-p e)))
            (values key e))))))

  (defun hps-tile (insn)
    "the tile of Saturn instruction INSN, or nil"
    (multiple-value-bind (key e) (hps-insn-result insn)
      (when key
        (let* ((body (simp e))
               (regs (loop for k below 4 when (tree-has (list :reg k) body) collect k))
               (imms (loop for f in (insn-fields insn) when (tree-has (first f) body) collect f))
               (vars (mapcar (lambda (k) (cons (list :reg k) (nth k '(wa wb wc wd)))) regs)))
          (list :op (insn-name insn)
                :rkind (nth (second key) *hps-kinds*)
                :params (append (mapcar #'cdr vars) (mapcar #'first imms))
                :okinds (append (mapcar (lambda (k) (nth k *hps-kinds*)) regs)
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis vars body :test #'equal)
                :clobbers nil
                :traps nil)))))

  (defvar *hps-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")

  (defun hps-tiles (isa)
    (or (gethash isa *hps-tiles*)
        (setf (gethash isa *hps-tiles*) (remove nil (mapcar #'hps-tile (isa-insn-list isa))))))

  (defun hps-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: working register k for its kind, or a field or constant (:field w)"
    (let ((k (position kind *hps-kinds*)))
      (if k (equal expr (list :reg k)) (insn-leaf-p expr kind fields))))

  (defun hps-bind-target (tile var kind sub)
    (if (member kind *hps-kinds*) (funcall (width-bind-target 64) tile var :i64 sub) sub))

  (defun hps-host (isa)
    "the host table (tile.lisp) of Saturn model ISA, priced by its cost.lisp"
    (let ((m (hps-model-of isa)))
      (list :tiles (lambda () (hps-tiles isa))
            :leaf-p #'hps-leaf-p
            :cost (lambda (op kind) (declare (ignore kind)) (or (isa.saturn::saturn-insn-cost-units m op) 1))
            :bind-target #'hps-bind-target
            :operand (lambda (kind x) (if (member kind *hps-kinds*) `(wrap 64 ,x) (insn-operand-value kind x))))))

  (defun hps-target (key)
    "target descriptor for a Saturn working-register write KEY"
    (list :rf 'isa.saturn::w (second key))))
