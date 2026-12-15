;;;; src/isel/ceva.lisp - CEVA XpertTeak as an isel host: automatic tiles from DEFCEVA semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirroring ip2k.lisp and f8.lisp: A0 is the primary accumulator (DEFREGS a0,
;;;; place (:rf isa.ceva::a0)), and ST0 bits are flag clobbers. Assuming reset
;;;; MOD0.SATA=1 (non-saturating accumulator writes), 1-word DEFCEVA instructions
;;;; whose only non-flag effect writes A0 purely from A0 and their immediate field
;;;; become :a0 tiles automatically.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ceva-insn-result ceva-tiles ceva-host ceva-plan-code))

  (defparameter *ceva-a0* '(:rf isa.ceva::a0)
    "the place of A0 in GUEST-WRITES")

  (defparameter *ceva-st0* '(:rf isa.ceva::st0)
    "the place of ST0 in GUEST-WRITES")

  (defparameter *ceva-sata-flag* '(:flag isa.ceva::mod0 isa.ceva::sata)
    "the place of MOD0.SATA in GUEST-WRITES (1 at reset)")

  (defun ceva-flag-write-p (w)
    (let ((key (car w)))
      (and (eq (car key) :place)
           (or (equal (second key) *ceva-st0*)
               (and (consp (second key)) (eq (car (second key)) :flag))))))

  (defun ceva-insn-result (insn)
    "-> place (:rf isa.ceva::a0), value expression, and clobbered flag names; nil if not a pure A0 tile"
    (let* ((w (guest-writes insn (guest-assumptions insn)))
           (w (and (listp w) (every #'consp w) (latest-writes w)))
           (flags (remove-if-not #'ceva-flag-write-p w))
           (rest (remove-if #'ceva-flag-write-p w)))
      (when (= (length rest) 1)
        (let* ((key (car (first rest)))
               (raw (cdr (first rest)))
               (e (and (not (eq raw :unknown))
                       (simp (subst 1 *ceva-sata-flag* raw :test #'equal)))))
          (when (and e
                     (equal key (list :place *ceva-a0*))
                     (not (reads-other-state-p (subst 'a0 *ceva-a0* e :test #'equal))))
            (values key e (mapcar (lambda (f) (third (second (car f)))) flags)))))))

  (defun ceva-tile (insn &optional (width 16))
    "the tile of CEVA instruction INSN at bit width WIDTH (8/16 low-word a0l, or 40 full a0), or nil"
    (multiple-value-bind (key e clobbers) (ceva-insn-result insn)
      (when key
        (let* ((projected (if (= width 40) e `(wrap ,width ,e)))
               (body (simp projected))
               (reads-a0 (tree-has *ceva-a0* body))
               (imms (loop for f in (insn-fields insn) when (tree-has (first f) body) collect f)))
          (list :op (insn-name insn)
                :rkind :a0
                :params (append (and reads-a0 '(a0)) (mapcar #'first imms))
                :okinds (append (and reads-a0 '(:a0)) (mapcar (lambda (f) (list :field (third f))) imms))
                :body (if reads-a0 (subst 'a0 *ceva-a0* body :test #'equal) body)
                :clobbers clobbers
                :traps nil)))))

  (defvar *ceva-tiles* (make-hash-table :test 'equal) "(CEVA model ISA . width) -> its tiles")

  (defun ceva-tiles (&optional (isa 'isa.ceva::ceva) (width 16))
    "the auto-extracted tiles of CEVA model ISA at width WIDTH"
    (let ((k (cons isa width)))
      (or (gethash k *ceva-tiles*)
          (setf (gethash k *ceva-tiles*)
                (remove nil (mapcar (lambda (i) (ceva-tile i width)) (isa-insn-list isa)))))))

  (defun ceva-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: A0 (or (wrap 40/16/8 A0)) for :a0, or a field/constant"
    (if (eq kind :a0)
        (or (equal expr *ceva-a0*)
            (equal expr `(wrap 40 ,*ceva-a0*))
            (equal expr `(wrap 16 ,*ceva-a0*))
            (equal expr `(wrap 8 ,*ceva-a0*)))
        (insn-leaf-p expr kind fields)))

  (defun ceva-host (&optional (isa 'isa.ceva::ceva) (width 16))
    "the host table (tile.lisp) of CEVA model ISA at width WIDTH"
    (list :tiles (lambda () (ceva-tiles isa width))
          :leaf-p #'ceva-leaf-p
          :cost (lambda (op kind) (declare (ignore kind)) (isa.ceva:ceva-insn-cost-units op))
          :operand (lambda (kind x) (if (eq kind :a0) `(wrap ,width ,x) (insn-operand-value kind x)))))

  (defun ceva-plan-code (plan)
    "the CEVA tiles of PLAN in execution order: ((op operand ...) ...)"
    (if (eq (car plan) :leaf)
        nil
        (let ((code nil) (vals nil))
          (loop for k in (fourth plan) for sp in (nthcdr 4 plan)
                do (if (eq k :a0)
                       (setq code (append code (ceva-plan-code sp)))
                       (push (second sp) vals)))
          (append code (list (cons (second plan) (nreverse vals)))))))

  (define-isel-host :ceva
    :tiles (lambda () (ceva-tiles 'isa.ceva::ceva 16))
    :leaf-p #'ceva-leaf-p
    :cost (lambda (op kind) (declare (ignore kind)) (isa.ceva:ceva-insn-cost-units op))
    :operand (lambda (kind x) (if (eq kind :a0) `(wrap 16 ,x) (insn-operand-value kind x))))

  ;; Unary two's-complement negation as 0 - x
  (defrewrite wrap-neg-is-zero-sub (w x)
    (wrap w (- x))
    (wrap w (- 0 x))))
