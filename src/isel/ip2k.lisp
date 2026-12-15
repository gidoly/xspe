;;;; src/isel/ip2k.lisp - Ubicom IP2K as an isel host: automatic tiles from DEFIP2K semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirroring f8.lisp and agc.lisp: W is a fixed 8-bit accumulator (DEFREGS w,
;;;; place (:rf isa.ip2k::w)), and STATUS bits are flag clobbers. Literal-W
;;;; DEFIP2K instructions whose only non-flag effect writes W purely from W
;;;; and their 8-bit immediate field become :w tiles automatically.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ip2k-insn-result ip2k-tiles ip2k-host ip2k-plan-code))

  (defparameter *ip2k-w* '(:rf isa.ip2k::w)
    "the place of W in GUEST-WRITES")

  (defparameter *ip2k-status* '(:rf isa.ip2k::status)
    "the place of STATUS in GUEST-WRITES")

  (defun ip2k-flag-write-p (w)
    (let ((key (car w)))
      (and (eq (car key) :place)
           (or (equal (second key) *ip2k-status*)
               (and (consp (second key)) (eq (car (second key)) :flag))))))

  (defun ip2k-insn-result (insn)
    "-> place (:rf isa.ip2k::w), value expression, and clobbered flag names; nil if not a pure W tile"
    (let* ((w (guest-writes insn (guest-assumptions insn)))
           (w (and (listp w) (every #'consp w) (latest-writes w)))
           (flags (remove-if-not #'ip2k-flag-write-p w))
           (rest (remove-if #'ip2k-flag-write-p w)))
      (when (= (length rest) 1)
        (let ((key (car (first rest))) (e (cdr (first rest))))
          (when (and (not (eq e :unknown)) (equal key (list :place *ip2k-w*))
                     (not (reads-other-state-p (subst 'w *ip2k-w* e :test #'equal))))
            (values key e (mapcar (lambda (f) (third (second (car f)))) flags)))))))

  (defun ip2k-tile (insn)
    "the tile of IP2K instruction INSN, from its semantics, or nil"
    (multiple-value-bind (key e clobbers) (ip2k-insn-result insn)
      (when key
        (let* ((body (simp e))
               (reads-w (tree-has *ip2k-w* body))
               (imms (loop for f in (insn-fields insn) when (tree-has (first f) body) collect f)))
          (list :op (insn-name insn)
                :rkind :w
                :params (append (and reads-w '(w)) (mapcar #'first imms))
                :okinds (append (and reads-w '(:w)) (mapcar (lambda (f) (list :field (third f))) imms))
                :body (if reads-w (subst 'w *ip2k-w* body :test #'equal) body)
                :clobbers clobbers
                :traps nil)))))

  (defvar *ip2k-tiles* (make-hash-table :test 'eq) "IP2K model ISA -> its tiles")

  (defun ip2k-tiles (&optional (isa 'isa.ip2k::ip2k))
    "the auto-extracted tiles of IP2K model ISA"
    (or (gethash isa *ip2k-tiles*)
        (setf (gethash isa *ip2k-tiles*) (remove nil (mapcar #'ip2k-tile (isa-insn-list isa))))))

  (defun ip2k-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: W (or (wrap 8 W)) for :w, or a field/constant fitting (:field w)"
    (if (eq kind :w)
        (or (equal expr *ip2k-w*) (equal expr `(wrap 8 ,*ip2k-w*)))
        (insn-leaf-p expr kind fields)))

  (defun ip2k-host (&optional (isa 'isa.ip2k::ip2k))
    "the host table (tile.lisp) of IP2K model ISA"
    (list :tiles (lambda () (ip2k-tiles isa))
          :leaf-p #'ip2k-leaf-p
          :cost (lambda (op kind) (declare (ignore kind)) (isa.ip2k:ip2k-insn-cost-units op))
          :operand (lambda (kind x) (if (eq kind :w) `(wrap 8 ,x) (insn-operand-value kind x)))))

  (defun ip2k-plan-code (plan)
    "the IP2K tiles of PLAN in execution order: ((op operand ...) ...)"
    (if (eq (car plan) :leaf)
        nil
        (let ((code nil) (vals nil))
          (loop for k in (fourth plan) for sp in (nthcdr 4 plan)
                do (if (eq k :w)
                       (setq code (append code (ip2k-plan-code sp)))
                       (push (second sp) vals)))
          (append code (list (cons (second plan) (nreverse vals)))))))

  (define-isel-host :ip2k
    :tiles (lambda () (ip2k-tiles 'isa.ip2k::ip2k))
    :leaf-p #'ip2k-leaf-p
    :cost (lambda (op kind) (declare (ignore kind)) (isa.ip2k:ip2k-insn-cost-units op))
    :operand (lambda (kind x) (if (eq kind :w) `(wrap 8 ,x) (insn-operand-value kind x))))

  ;; Unary two's-complement negation as 0 - x (matches IP2K SUB W,#0 directly)
  (defrewrite wrap-neg-is-zero-sub (w x)
    (wrap w (- x))
    (wrap w (- 0 x))))
