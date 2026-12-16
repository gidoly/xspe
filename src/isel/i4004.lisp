;;;; src/isel/i4004.lisp - Intel 4004 as an isel host: accumulator tiles derived from DEFINSN semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modeled on src/isel/f8.lisp (docs/isa.md, "As a host"). The 4-bit
;;;; accumulator A is a fixed register (:rf isa.i4004::a), so a tile's
;;;; operand and result kind is :a (with immediates as (:field w)).
;;;; Flag writes to CY (:flag isa.i4004::cy c) are recorded as :clobbers;
;;;; instructions that read CY, GPRs, RAM/ROM ports, stack, or control flow
;;;; are excluded so every derived tile is a pure function of A and its fields.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(i4004-insn-result i4004-tiles i4004-host i4004-plan-code))

  (defparameter *i4004-a* '(:rf isa.i4004::a)
    "The place of the 4-bit accumulator A in GUEST-WRITES.")

  (defun i4004-flag-write-p (w)
    (let ((key (car w)))
      (and (eq (car key) :place)
           (consp (second key))
           (eq (car (second key)) :flag))))

  (defun i4004-reads-ext-p (x)
    "True when X references GPRs (:reg/:rf), RAM/I/O, stack, or ISA-internal helper functions."
    (and (consp x) (not (eq (car x) 'quote))
         (or (eq (car x) :reg)
             (and (eq (car x) :rf) (eq (second x) 'isa.i4004::gpr))
             (member (car x) '(aref
                               isa.i4004::i4004-kbp
                               isa.i4004::i4004-ram-main isa.i4004::i4004-ram-stat
                               isa.i4004::i4004-ram-out isa.i4004::i4004-rom-port
                               isa.i4004::i4004-ram-main-idx isa.i4004::i4004-ram-stat-idx
                               isa.i4004::i4004-pop-pc isa.i4004::i4004-next-u8))
             (some #'i4004-reads-ext-p x))))

  (defun i4004-insn-result (insn)
    "-> (values place expr clobbers) when INSN is a single-result tile writing A, else nil."
    (let* ((w (guest-writes insn (guest-assumptions insn)))
           (w (and (listp w) (every #'consp w) (latest-writes w)))
           (flags (remove-if-not #'i4004-flag-write-p w))
           (rest (remove-if #'i4004-flag-write-p w)))
      (when (= (length rest) 1)
        (let ((key (car (first rest))) (e (cdr (first rest))))
          (when (and (not (eq e :unknown))
                     (equal key (list :place *i4004-a*))
                     (not (i4004-reads-ext-p e))
                     (not (reads-other-state-p (subst 'a *i4004-a* e :test #'equal))))
            (values key e (mapcar (lambda (f) (third (second (car f)))) flags)))))))

  (defun i4004-tile (insn)
    "Build a host tile from Intel 4004 DEFINSN INSN, or nil."
    (multiple-value-bind (key e clobbers) (i4004-insn-result insn)
      (when key
        (let* ((body (simp e))
               (reads-a (tree-has *i4004-a* body))
               (imms (loop for f in (insn-fields insn)
                           when (tree-has (first f) body) collect f)))
          (list :op (insn-name insn)
                :rkind :a
                :params (append (and reads-a '(a)) (mapcar #'first imms))
                :okinds (append (and reads-a '(:a))
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (if reads-a (subst 'a *i4004-a* body :test #'equal) body)
                :clobbers clobbers
                :traps nil)))))

  (defvar *i4004-tiles* (make-hash-table :test 'eq)
    "Intel 4004 ISA -> derived tile list.")

  (defun i4004-tiles (&optional (isa 'isa.i4004::i4004))
    "Return host tiles derived from ISA."
    (or (gethash isa *i4004-tiles*)
        (setf (gethash isa *i4004-tiles*)
              (remove nil (mapcar #'i4004-tile (isa-insn-list isa))))))

  (defun i4004-leaf-p (expr kind fields)
    "True when EXPR is a free leaf of KIND (:a for A, else immediate field)."
    (if (eq kind :a)
        (equal expr *i4004-a*)
        (insn-leaf-p expr kind fields)))

  (defun i4004-host (&optional (isa 'isa.i4004::i4004))
    "Host table for Intel 4004 ISA."
    (list :tiles (lambda () (i4004-tiles isa))
          :leaf-p #'i4004-leaf-p
          :cost (lambda (op kind)
                  (declare (ignore kind))
                  (isa.i4004:i4004-insn-cost-units op))
          :operand (lambda (kind x)
                     (if (eq kind :a)
                         `(wrap 4 ,x)
                         (insn-operand-value kind x)))))

  (defun i4004-plan-code (plan)
    "Flatten a tile PLAN into ((op operand ...) ...) in execution order."
    (if (eq (car plan) :leaf)
        nil
        (let ((code nil) (vals nil))
          (loop for k in (fourth plan) for sp in (nthcdr 4 plan)
                do (if (eq k :a)
                       (setq code (append code (i4004-plan-code sp)))
                       (push (second sp) vals)))
          (append code (list (cons (second plan) (nreverse vals))))))))
