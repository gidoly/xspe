;;;; m65.lisp - the 6502 family as an isel host: its tiles, from the DEFOP semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/m6502 (docs/isa.md, "As a host"; its pair
;;;; name is m65, XSPE_PAIR_NAME_m6502). The generic DEFINSN host
;;;; (host.lisp) takes an instruction that writes one register field and
;;;; nothing else. A 6502 instruction does not fit: its registers are fixed
;;;; (A, X, Y; no register fields), and most also write N and Z, its cycles
;;;; (CYC, IPOLL) and read the interrupt lines. So this layer reads the same
;;;; symbolic writes (GUEST-WRITES of the instruction's body) another way:
;;;;
;;;;   - CYC and IPOLL (DEFREGS :scratch) and the reads of the IRQ and NMI
;;;;     lines are the step's bookkeeping, not results: dropped;
;;;;   - a flag of P that the instruction writes is a clobber (:clobbers),
;;;;     not a result; an instruction that READS a flag (ADC's carry, a
;;;;     branch) is no tile: its value is not a function of its operands;
;;;;   - what is left must be one write: a register (its kind :a, :x or :y,
;;;;     the register's own: a fixed register is a kind of its own) or one
;;;;     store (:effect). Its operands: the registers it reads (kinds :a, :x,
;;;;     :y) and its fields (imm, zp, addr: (:field w)).
;;;;
;;;; The tiles are the model's (M65-HOST-MODEL, the first loaded); a tile
;;;; costs its cycles on the bus as the model's cost (cost.lisp,
;;;; M6502-INSN-COST-UNITS). No hand-written selector: the tiles are the
;;;; instructions.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(m65-host-model m65-insn-result m65-tiles m65-tile-of m65-host m65-reg-kind m65-gpr-width m65-target))

  (defun m65-host-model ()
    "the host model: the first 6502 model of the build"
    (or (first (isa.m6502::m6502-models)) (error "m65: no 6502 model loaded")))

  (defun m65-gpr-width (&optional (model (m65-host-model)))
    "the bits a 6502-family GPR holds on MODEL, derived from DEFREGS via HOST-GPR-WIDTH"
    (or (host-gpr-width (isa.m6502::m6502-model-isa model)) 8))

  (defun m65-scratch-files (isa)
    "the DEFREGS :scratch register files of ISA (e.g. CYC, IPOLL)"
    (mapcar #'core::rf-name (remove-if-not #'core::rf-scratch (core::find-regs isa))))

  (defun m65-flags-name (isa)
    "the DEFREGS :flags register file name of ISA (P)"
    (let ((f (find :flags (core::find-regs isa) :key #'core::rf-role)))
      (and f (core::rf-name f))))

  (defun m65-reg-kind (r)
    "the kind of register leaf (:reg R): :a, :x, :y; nil for another"
    (case r (isa.m6502:+ra+ :a) (isa.m6502:+rx+ :x) (isa.m6502:+ry+ :y) (t nil)))

  (defun m65-bookkeeping-p (w &optional scratch)
    "is W (a write of GUEST-WRITES) the step's bookkeeping: a DEFREGS :scratch
     register file (CYC, IPOLL), or a read of the IRQ/NMI line or PC as a call"
    (let ((key (car w))
          (sc (or scratch (m65-scratch-files (isa.m6502::m6502-model-isa (m65-host-model))))))
      (or (and (eq (car key) :place) (consp (second key)) (eq (car (second key)) :rf)
               (member (second (second key)) sc))
          (and (eq (car key) :effect)
               (member (second key) '(isa.m6502:m6502-irq isa.m6502:m6502-nmi isa.m6502:m6502-pc))))))

  (defun m65-flag-write-p (w &optional flags-name)
    (let ((key (car w)))
      (and (eq (car key) :place) (consp (second key)) (eq (car (second key)) :flag)
           (or (null flags-name) (eq (second (second key)) flags-name)))))

  (defun m65-reads-line-p (x)
    "does X read an interrupt line or the PC (a struct accessor of the state)?"
    (and (consp x) (not (eq (car x) 'quote))
         (or (member (car x) '(isa.m6502:m6502-irq isa.m6502:m6502-nmi isa.m6502:m6502-pc
                               isa.m6502:m6502-por isa.m6502:m6502-ddr isa.m6502:m6502-pin))
             (some #'m65-reads-line-p x))))

  (defun m65-insn-result (insn)
    "-> the place INSN writes ((:reg R) or (:effect mem-write)), its value,
     and the flags it clobbers; nil when it is no tile (it writes two
     places, reads a flag or a line, or its value is unknown)"
    (let* ((isa (insn-isa insn))
           (scratch (m65-scratch-files isa))
           (flags-name (m65-flags-name isa))
           (w (remove-if (lambda (x) (m65-bookkeeping-p x scratch))
                         (latest-writes (guest-writes insn (guest-assumptions insn)))))
           (flags (remove-if-not (lambda (x) (m65-flag-write-p x flags-name)) w))
           (rest (remove-if (lambda (x) (m65-flag-write-p x flags-name)) w)))
      (when (= (length rest) 1)
        (let ((key (car (first rest))) (e (cdr (first rest))))
          (when (and (not (eq e :unknown)) (not (reads-other-state-p e)) (not (m65-reads-line-p e))
                     (or (and (eq (car key) :reg) (m65-reg-kind (second key)))
                         (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
            (values key e (mapcar (lambda (f) (third (second (car f)))) flags)))))))

  (defun m65-tile (insn)
    "the tile of 6502 instruction INSN, derived from its DEFOP/DEFINSN semantics, or nil"
    (multiple-value-bind (key e clobbers) (m65-insn-result insn)
      (when key
        (let* ((store (eq (car key) :effect))
               (body (simp e))
               (rsyms (remove-if-not (lambda (s) (or (tree-has (list :reg s) body) (tree-has (list :reg s) e)))
                                     '(isa.m6502:+ra+ isa.m6502:+rx+ isa.m6502:+ry+)))
               (params (mapcar (lambda (s) (intern (symbol-name (m65-reg-kind s)) :isel)) rsyms))
               (imms (loop for f in (insn-fields insn) when (tree-has (first f) body) collect f))
               (sub (mapcar (lambda (s p) (cons (list :reg s) p)) rsyms params)))
          (list :op (insn-name insn)
                :rkind (if store :effect (m65-reg-kind (second key)))
                :params (append params (mapcar #'first imms))
                :okinds (append (mapcar #'m65-reg-kind rsyms) (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis sub body :test #'equal)
                :raw (sublis sub e :test #'equal)
                :insn (insn-name insn)
                :clobbers clobbers
                :traps nil)))))

  (defvar *m65-tiles* (make-hash-table :test 'eq) "a 6502 model -> its derived tiles")
  (defvar *m65-tile-index* (make-hash-table :test 'eq) "a 6502 model -> hash table of :op -> tile")

  (defun m65-tiles (&optional (model (m65-host-model)))
    "the derived tiles of 6502 MODEL (defaults to M65-HOST-MODEL)"
    (or (gethash model *m65-tiles*)
        (let ((ts (remove nil (mapcar #'m65-tile (isa-insn-list (isa.m6502::m6502-model-isa model)))))
              (idx (make-hash-table :test #'equal)))
          (dolist (tl ts) (setf (gethash (getf tl :op) idx) tl))
          (setf (gethash model *m65-tile-index*) idx
                (gethash model *m65-tiles*) ts))))

  (defun m65-tile-of (op &optional (model (m65-host-model)))
    (m65-tiles model)
    (gethash op (gethash model *m65-tile-index*)))

  (defun m65-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: the register leaf of that kind, or a
     field or constant that fits (:field w)"
    (cond ((member kind '(:a :x :y))
           (and (consp expr) (eq (car expr) :reg) (eq (m65-reg-kind (second expr)) kind)))
          (t (insn-leaf-p expr kind fields))))

  (defun m65-operand-value (kind x &optional (model (m65-host-model)))
    "operand X as a tile sees it: a register its DEFREGS GPR width (8 on 6502,
     16 on 65C816), a field its own"
    (cond ((member kind '(:a :x :y)) `(wrap ,(m65-gpr-width model) ,x))
          (t (insn-operand-value kind x))))

  (defun m65-bind-target (&optional (model (m65-host-model)))
    "the bind target for MODEL's fixed registers, derived from DEFREGS via HOST-GPR-WIDTH"
    (let ((wbt (width-bind-target (m65-gpr-width model))))
      (lambda (tile var kind sub)
        (if (member kind '(:a :x :y))
            (funcall wbt tile var :i64 sub)
            sub))))

  (defun m65-tile-cost (op kind &optional (model (m65-host-model)))
    (declare (ignore kind))
    (or (isa.m6502:m6502-insn-cost-units model op) 1))

  (defun m65-host (&optional (model (m65-host-model)))
    "the host table of the 6502 (tile.lisp), with DEFREGS-derived GPR width and bind-target"
    (list :tiles (lambda () (m65-tiles model))
          :leaf-p #'m65-leaf-p
          :cost (lambda (op kind) (m65-tile-cost op kind model))
          :bind-target (m65-bind-target model)
          :operand (lambda (kind x) (m65-operand-value kind x model))))

  (defun m65-target (key)
    "target descriptor for a 6502 instruction write KEY: (:rf gpr idx) or (:store)"
    (if (eq (car key) :reg)
        (list :rf 'isa.m6502::gpr (symbol-value (second key)))
        '(:store))))
