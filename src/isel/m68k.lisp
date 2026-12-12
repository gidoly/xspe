;;;; m68k.lisp - the 680x0 as an isel host: tiles from any model's DEFM68K semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/m68k (docs/isa.md, "As a host"), written once
;;;; for every 680x0 model: a model's tiles are made from that model's own
;;;; semantics by the builder every DEFINSN host shares (host.lisp:
;;;; INSN-TILES, INSN-LEAF-P, WIDTH-NORMAL), with what is the 680x0's own:
;;;;
;;;;  - The condition codes. Almost every 680x0 instruction that writes a
;;;;    data register also writes the CCR (X N Z V C). A tile is the
;;;;    register's value; the CCR writes fall away from it and the tile
;;;;    says that it clobbers the CCR (:clobbers (:ccr)), so a translator
;;;;    keeps a live guest CCR out of the host's across it. An instruction
;;;;    that reads a condition code (ADDX, ROXL: X) reads other state and
;;;;    is no tile.
;;;;  - The data registers are the GPRs (:reg f), 32 bits. A byte or word
;;;;    operation writes the low part and keeps the rest: its value is
;;;;    (dpb v (byte n 0) (:reg f)), which reads the register too.
;;;;  - The effective address. An instruction with a general operand (the
;;;;    field ea) computes it through its model's function M-EA (ea.lisp),
;;;;    a call symexec cannot see into: such instructions are no tiles yet.
;;;;    Gap: the register-direct forms of ADD, AND, MOVE ... (ea mode 0) are
;;;;    tiles only when the effective address is read symbolically.
;;;;
;;;; Prices: src/isa/m68k/cost.lisp (core's generic CPU model on each
;;;; instruction's semantics).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(m68k-gpr-width m68k-insn-result m68k-host m68k-tiles m68k-tile-of))

  (defun m68k-gpr-width (isa)
    "the GPR width of 680x0 model ISA, derived from its DEFREGS (:gpr)"
    (or (host-gpr-width isa) 32))

  (defun ccr-write-p (w)
    "is W (a symexec write) a write of a condition code: (:place (:flag sr f))?"
    (and (consp (car w)) (eq (caar w) :place) (consp (second (car w)))
         (eq (car (second (car w))) :flag)
         (string= (symbol-name (second (second (car w)))) "SR")))

  (defun m68k-insn-result (insn)
    "-> the key of INSN's one write besides the CCR ((:reg f) or (:effect
     mem-write)), its value, the trap conditions, and whether it writes the
     CCR; nil when it writes anything else or reads other state (the CCR)"
    (multiple-value-bind (w traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let* ((ccr (some #'ccr-write-p w))
             (w (remove-if #'ccr-write-p w))
             (key (car (first w))) (e (cdr (first w))))
        (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                   (not (reads-other-state-p e)) (notany #'reads-other-state-p traps)
                   (or (and (eq (car key) :reg) (symbolp (second key)))
                       (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
          (values key e traps ccr)))))

  (defun m68k-fixed-fields (insn)
    "the DEFSPECIFIERS mode-field assignments ((field . mode) ...) under which
     INSN's tile was derived (e.g. em = 0, dm = 0 for data-register direct mode)"
    (loop for f in (insn-fields insn)
          when (guest-mode-field-p insn (first f))
            collect (cons (first f) (first (guest-mode-field-modes insn (first f))))))

  (defun m68k-build-tile (insn)
    "derive one tile from 680x0 DEFINSN INSN in a single GUEST-WRITES pass,
     recording :insn, :dest, :tied, :fixed, :fields, :raw, and :clobbers (:ccr)"
    (multiple-value-bind (key e traps ccr) (m68k-insn-result insn)
      (when key
        (let* ((store (eq (car key) :effect))
               (isa (insn-isa insn))
               (files (operand-files isa))
               (fixed (m68k-fixed-fields insn))
               (body (width-normal e insn key))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (regs (loop for f in (insn-fields insn)
                           when (and (not (assoc (first f) fixed))
                                     (or (tree-has (list :reg (first f)) body)
                                         (tree-has (list :reg (first f)) tr)))
                             collect (first f)))
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (assoc (first f) fixed))
                                            (not (member (first f) regs))
                                            (find-if (lambda (fl)
                                                       (or (tree-has (list :rf fl (first f)) body)
                                                           (tree-has (list :rf fl (first f)) tr)))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (assoc (first f) fixed))
                                     (not (member (first f) regs))
                                     (not (assoc (first f) fregs))
                                     (or (tree-has (first f) body) (tree-has (first f) tr)))
                             collect f))
               (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                             (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs)))
               (dest (and (eq (car key) :reg) (second key)))
               (tied (and dest (position dest regs)))
               (params (append regs (mapcar #'car fregs) (mapcar #'first imms)))
               (tl (list :op (insn-name insn)
                         :rkind (cond (store :effect) ((eq (car key) :rf) (file-kind (second key) isa)) (t :i64))
                         :params params
                         :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                         (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                                         (mapcar (lambda (f) (list :field (third f))) imms))
                         :body (sublis vars body :test #'equal)
                         :raw (sublis vars e :test #'equal)
                         :traps (sublis vars tr :test #'equal)
                         :insn (insn-name insn)
                         :dest dest
                         :tied tied
                         :fixed fixed
                         :fields params)))
          (if ccr (append tl (list :clobbers '(:ccr))) tl)))))

  (defvar *m68k-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")
  (defvar *m68k-tile-index* (make-hash-table :test 'eq) "a model's ISA -> (op -> tile) hash table")

  (defun m68k-tiles (isa)
    "the tiles of 680x0 model ISA derived from its DEFINSNs, each with :clobbers (:ccr)
     when its instruction writes the CCR"
    (or (gethash isa *m68k-tiles*)
        (let ((ts (loop for i in (isa-insn-list isa)
                        for tl = (m68k-build-tile i)
                        when tl collect tl))
              (idx (make-hash-table :test #'equal)))
          (dolist (tl ts) (setf (gethash (getf tl :op) idx) tl))
          (setf (gethash isa *m68k-tile-index*) idx
                (gethash isa *m68k-tiles*) ts))))

  (defun m68k-tile-of (isa op)
    "O(1) lookup of tile OP in 680x0 model ISA"
    (m68k-tiles isa)
    (gethash op (gethash isa *m68k-tile-index*)))

  (defun m68k-tile-cost (isa)
    "a tile's price: its instruction's semantics under core's generic CPU
     model (src/isa/m68k/cost.lisp), 2 more for one that can trap"
    (let ((m (intern (symbol-name isa) :keyword)))
      (lambda (op kind)
        (declare (ignore kind))
        (let ((tl (m68k-tile-of isa op)))
          (+ (or (isa.m68k:m68k-insn-cost-units m op) 1)
             (if (and tl (getf tl :traps)) 2 0))))))

  (defun m68k-host (isa)
    "the host table (tile.lisp) of 680x0 model ISA: derived DEFINSN tiles (CCR
     writes apart), generic CPU prices, and DEFREGS-derived GPR width bind target"
    (insn-host isa
               :tiles (lambda () (m68k-tiles isa))
               :cost (m68k-tile-cost isa)
               :bind-target (width-bind-target (m68k-gpr-width isa)))))
