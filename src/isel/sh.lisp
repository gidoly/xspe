;;;; sh.lisp - the SuperH as an isel host: tiles from any model's DEFSH semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/sh (docs/isa.md, "As a host"), written once
;;;; for every SuperH model: a model's tiles are made from its own
;;;; semantics by the builder every DEFINSN host shares (host.lisp:
;;;; INSN-TILES, INSN-LEAF-P, WIDTH-NORMAL), with what is the SuperH's own:
;;;;
;;;;  - The T bit. A compare, ADDC, SHLL and others write T (and DIV0S, DIV1
;;;;    Q and M) besides a register. A tile is the register's value; the SR
;;;;    bit writes fall away from it and the tile says it clobbers them
;;;;    (:clobbers (:sr)). An instruction that reads T (ADDC, ROTCL, MOVT)
;;;;    reads other state and is no tile; one that writes only T (CMP/EQ,
;;;;    TST) has no register result.
;;;;  - The registers R0-R15 are the GPRs (:reg n), 32 bits. A two-operand
;;;;    instruction reads Rn and writes it: its value reads (:reg n).
;;;;  - A store (MOV.L Rm,@Rn) is a tile with the effect mem-write; a load
;;;;    through the MMU of level 3 and 4 is a call symexec cannot see into
;;;;    (READ32 ...): such instructions are no tiles there. Gap: loads and
;;;;    stores of the SH-3 and SH-4 as tiles of physical memory.
;;;;
;;;; Prices: src/isa/sh/cost.lisp (each model's cycles, [MAME]'s timing).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sh-gpr-width sh-insn-result sh-host sh-tiles sh-tile-of))

  (defun sh-gpr-width (isa)
    "the GPR width of SuperH model ISA, derived from its DEFREGS (:gpr)"
    (or (host-gpr-width isa) 32))

  (defun sr-write-p (w)
    "is W (a symexec write) a write of a bit of SR: (:place (:flag sr f))?"
    (and (consp (car w)) (eq (caar w) :place) (consp (second (car w)))
         (eq (car (second (car w))) :flag)
         (string= (symbol-name (second (second (car w)))) "SR")))

  (defun sh-insn-result (insn)
    "-> the key of INSN's one write besides SR's bits ((:reg f) or (:effect
     mem-write)), its value, the trap conditions, and whether it writes an
     SR bit; nil when it writes anything else or reads other state (T)"
    (multiple-value-bind (w traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let* ((sr (some #'sr-write-p w))
             (w (remove-if #'sr-write-p w))
             (key (car (first w))) (e (cdr (first w))))
        (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                   (not (reads-other-state-p e)) (notany #'reads-other-state-p traps)
                   (or (and (eq (car key) :reg) (symbolp (second key)))
                       (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
          (values key e traps sr)))))

  (defun sh-build-tile (insn)
    "derive one tile from SuperH DEFINSN INSN in a single GUEST-WRITES pass,
     recording :insn, :dest, :tied, :fields, :raw, and :clobbers (:sr)"
    (multiple-value-bind (key e traps sr) (sh-insn-result insn)
      (when key
        (let* ((store (eq (car key) :effect))
               (isa (insn-isa insn))
               (files (operand-files isa))
               (body (width-normal e insn key))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (regs (loop for f in (insn-fields insn)
                           when (or (tree-has (list :reg (first f)) body) (tree-has (list :reg (first f)) tr))
                             collect (first f)))
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (member (first f) regs))
                                            (find-if (lambda (fl)
                                                       (or (tree-has (list :rf fl (first f)) body)
                                                           (tree-has (list :rf fl (first f)) tr)))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs)) (not (assoc (first f) fregs))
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
                         :fixed nil
                         :fields params)))
          (if sr (append tl (list :clobbers '(:sr))) tl)))))

  (defvar *sh-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")
  (defvar *sh-tile-index* (make-hash-table :test 'eq) "a model's ISA -> (op -> tile) hash table")

  (defun sh-tiles (isa)
    "the tiles of SuperH model ISA derived from its DEFINSNs, each with :clobbers (:sr)
     when its instruction writes an SR bit"
    (or (gethash isa *sh-tiles*)
        (let ((ts (loop for i in (isa-insn-list isa)
                        for tl = (sh-build-tile i)
                        when tl collect tl))
              (idx (make-hash-table :test #'equal)))
          (dolist (tl ts) (setf (gethash (getf tl :op) idx) tl))
          (setf (gethash isa *sh-tile-index*) idx
                (gethash isa *sh-tiles*) ts))))

  (defun sh-tile-of (isa op)
    "O(1) lookup of tile OP in SuperH model ISA"
    (sh-tiles isa)
    (gethash op (gethash isa *sh-tile-index*)))

  (defun sh-tile-cost (isa)
    "a tile's price: its instruction's cycles on the model (src/isa/sh/cost.lisp),
     2 more for one that can trap"
    (let ((m (intern (symbol-name isa) :keyword)))
      (lambda (op kind)
        (declare (ignore kind))
        (let ((tl (sh-tile-of isa op)))
          (+ (or (isa.sh:sh-insn-cost-units m op) 1)
             (if (and tl (getf tl :traps)) 2 0))))))

  (defun sh-host (isa)
    "the host table (tile.lisp) of SuperH model ISA: derived DEFINSN tiles (SR bit
     writes apart), model cycle prices, and DEFREGS-derived GPR width bind target"
    (insn-host isa
               :tiles (lambda () (sh-tiles isa))
               :cost (sh-tile-cost isa)
               :bind-target (width-bind-target (sh-gpr-width isa)))))
