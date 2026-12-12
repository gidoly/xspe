;;;; a32.lisp - AArch32 as an isel host: tiles from a host model's A32, T32 and T16 semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/a32 (docs/isa.md, "As a host"; XSPE_HOST=a32):
;;;; one description in both roles, the guest's (a32x86.lisp) and the
;;;; host's. A host model's tiles are made from its own instructions'
;;;; semantics, read as guest-a32.lisp reads them (A32-CANON: the condition
;;;; AL, outside an IT block), with what is AArch32's own as a host:
;;;;
;;;;  - Two instruction sets. A block is A32 code or Thumb code (T32 and
;;;;    T16 together; a change of set is a BX). A host table is made for
;;;;    each (A32-HOST: :set :arm or :thumb), and a block's set is the one
;;;;    whose plans cost less (A32-PICK-SET): never a fixed choice. A
;;;;    model without :thumb2 (armeabi's v5te) has T16 alone as Thumb.
;;;;  - The forms of an encoding. A flag field (S, P, U, W ...) set and the
;;;;    shifted register operand of no shift (stype and its amount 0, LSL
;;;;    #0) are forms of one encoding (A32-HOST-ASSUMES); each is a tile of
;;;;    its own name (A32-TILE-OP, ADD-R-A1/0: the form's fields in
;;;;    *A32-FORMS*), a form whose value another form of that encoding
;;;;    already has is left out.
;;;;  - The flags. A form that writes the CPSR's N Z C V (an S form, T16's
;;;;    data processing outside an IT block) besides its register is a tile
;;;;    of the register that clobbers them (:clobbers (:cpsr)), as sh.lisp
;;;;    does with T; one that reads them (ADC, RRX) reads other state, and
;;;;    is no tile.
;;;;  - The registers. R0-R14 are the GPRs (:reg f), 32 bits; R15 is the pc:
;;;;    a register field 15 is no tile's (the base assumptions name other
;;;;    registers). A T16 form has 3-bit register fields (R0-R7: :low-regs
;;;;    t), which the register map must give it (rec: A32-REGMAP).
;;;;
;;;; Prices (src/isa/a32/cost.lisp): a form's semantics under core's
;;;; generic CPU model, or its bytes' fetch on the model when that is
;;;; dearer (A32-FORM-UNITS): a T16 form fetches in half the time of an
;;;; A32 or T32 one, which is what Thumb gains.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(a32-host a32-host-tiles a32-host-isas a32-tile-form a32-pick-set *a32-forms*))

  (defun a32-host-isas (model set)
    "the ISAs of host MODEL (a model name, ISA.A32::V7A) for SET: :arm its
     A32, :thumb its T32 (when the model has :thumb2) and T16"
    (let ((isa (lambda (s) (isa.a32::a32-isa s model))))
      (ecase set
        (:arm (list (funcall isa 'isa.a32::a32)))
        (:thumb (if (member :thumb2 (model-features model))
                    (list (funcall isa 'isa.a32::t32) (funcall isa 'isa.a32::t16))
                    (list (funcall isa 'isa.a32::t16)))))))

  (defparameter *a32-no-shift* '("STYPE" "IMM5" "IMM2" "IMM3")
    "the fields of a shifted register operand that are 0 in its form of no shift (LSL #0): stype and the
     amount (A32's imm5, T32's imm3:imm2); only for an encoding with a stype field")

  (defun a32-host-assumes (insn)
    "the field values INSN's forms are read under: the base (GUEST-ASSUMPTIONS, the cond field AL), each
     flag field set alone, each pair of them set, and each of those with the operand of no shift"
    (let* ((cond (a32-cond-field insn))
           (base (if cond (cons (cons cond 14) (remove cond (guest-assumptions insn) :key #'car))
                     (guest-assumptions insn)))
           (flags (loop for f in (insn-fields insn)
                        when (and (not (eq (first f) cond)) (guest-flag-field-p insn (first f)))
                          collect (cons (first f) 1)))
           (sets (cons base (append (mapcar (lambda (c) (cons c (remove (car c) base :key #'car))) flags)
                                    (guest-combined-assumptions base flags 2))))
           (shift (and (find "STYPE" (insn-fields insn) :key (lambda (f) (symbol-name (first f))) :test #'string=)
                       (loop for f in (insn-fields insn)
                             when (member (symbol-name (first f)) *a32-no-shift* :test #'string=)
                               collect (cons (first f) 0)))))
      (append sets
              (and shift
                   (mapcar (lambda (s) (append shift (remove-if (lambda (a) (assoc (car a) shift)) s))) sets)))))

  (defun a32-cpsr-flag-write-p (w)
    "is W (a symexec write) a write of the CPSR's N, Z, C, V, Q or GE ((:place (:flag cpsr f)))?"
    (and (consp (car w)) (eq (caar w) :place) (consp (second (car w)))
         (eq (car (second (car w))) :flag)
         (string= (symbol-name (second (second (car w)))) "CPSR")
         (member (symbol-name (third (second (car w)))) '("N" "Z" "C" "V" "Q" "GE") :test #'string=)))

  (defparameter *a32-host-regs* '(0 1 2 3 4 5 6 7 8 9 10 11 12 14)
    "the registers a host form's register field may name: never SP (13) nor the pc (15), which the register
     map keeps (A32-REGMAP)")

  (defun a32-never-trap-p (tr regs)
    "is trap condition TR, a test of the register fields REGS alone, false for every register the map gives
     (*A32-HOST-REGS*: T32's UNPREDICTABLE Rd 13 or 15)?"
    (let ((fs (remove-if-not (lambda (r) (tree-has r tr)) regs)))
      (and fs (<= (length fs) 3)
           (labels ((walk (fs binds)
                      (if (null fs)
                          (let ((v (simp (sublis binds tr))))
                            (or (null v) (eql v 0)))
                          (every (lambda (n) (walk (cdr fs) (acons (car fs) n binds))) *a32-host-regs*))))
             (and (let ((free (sublis (mapcar (lambda (f) (cons f 0)) fs) tr)))
                    (static-free-p free))
                  (walk fs nil))))))

  (defun static-free-p (x)
    "is X made of constants and operators alone (no field, register or state)?"
    (cond ((integerp x) t) ((member x '(t nil)) t) ((symbolp x) nil) ((atom x) nil)
          ((keywordp (car x)) nil)
          (t (every #'static-free-p (cdr x)))))

  (defun a32-reads-state-p (x)
    "does X read an unmodelled AArch32 state struct slot (ARM-PC, ARM-CPSR, etc.) or a fixed register
     such as SP ((:reg 13)) that is not a field operand?"
    (let ((readers (a32-readers)))
      (labels ((walk (e)
                 (and (consp e) (not (eq (car e) 'quote))
                      (or (member (car e) readers)
                          (and (eq (car e) :reg) (integerp (second e)))
                          (some #'walk (cdr e))))))
        (walk x))))

  (defun a32-latest-writes (w)
    "W (symexec's writes, latest first) keeping the latest write per register/place while preserving every
     :effect write so multi-store instructions (STRD) are never collapsed into a single store"
    (let ((seen nil))
      (loop for x in w
            if (and (consp (car x)) (eq (caar x) :effect))
              collect x
            else unless (member (car x) seen :test #'equal)
              collect (progn (push (car x) seen) x))))

  (defun a32-form-shadowed-p (insn fixed)
    "is INSN specialized with FIXED fields shadowed by a more-specific DEFINSN in its ISA?"
    (let ((eff-mask (insn-mask insn))
          (eff-match (insn-match insn))
          (base-pop (logcount (insn-mask insn))))
      (dolist (fv fixed)
        (let ((fi (find (car fv) (insn-fields insn) :key #'first)))
          (when fi
            (let ((m (ash (1- (ash 1 (third fi))) (second fi))))
              (setq eff-mask (logior eff-mask m)
                    eff-match (logior (logandc2 eff-match m)
                                      (ash (logand (cdr fv) (1- (ash 1 (third fi)))) (second fi))))))))
      (some (lambda (other)
              (and (not (eq other insn))
                   (> (logcount (insn-mask other)) base-pop)
                   (= (logand (insn-mask other) eff-mask) (insn-mask other))
                   (= (logand eff-match (insn-mask other)) (insn-match other))))
            (isa-insn-list (insn-isa insn)))))

  (defun a32-host-result (insn assume)
    "-> the key of INSN's one write under ASSUME besides the CPSR's flags ((:reg f) or (:effect
     mem-write)), its value, the trap conditions, and whether it writes a flag; nil when it writes
     anything else or reads other state (a flag, the pc)"
    (multiple-value-bind (w0 traps)
        (let ((*pure-fns* (a32-readers)) (*assume* assume))
          (symexec-traps (a32-canon insn 0)))
      (let* ((flags (some #'a32-cpsr-flag-write-p w0))
             (w (a32-latest-writes (remove-if #'a32-cpsr-flag-write-p w0)))
             (key (car (first w))) (e (cdr (first w)))
             (regs (guest-register-fields insn))
             (fixed (remove-if (lambda (a) (member (car a) regs)) assume))
             (traps (remove-if (lambda (tr) (or (null tr) (eql tr 0) (a32-never-trap-p tr regs)))
                               (mapcar (lambda (tr) (simp (sublis fixed tr))) traps))))
        (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                   (not (member t traps))
                   (not (reads-other-state-p e)) (notany #'reads-other-state-p traps)
                   (not (tree-has 'pc e)) (not (a32-reads-state-p e))
                   (notany #'a32-reads-state-p traps)
                   (not (a32-form-shadowed-p insn fixed))
                   (or (and (eq (car key) :reg) (symbolp (second key)))
                       (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
          (values key e traps flags)))))

  (defvar *a32-forms* (make-hash-table :test 'eq)
    "a form's tile op (A32-TILE-OP) -> (insn . the fields it fixes): what its encoder is given")

  (defun a32-tile-op (insn k fixed)
    "the op of INSN's form K: its name for the base form, NAME/K for another (interned in ISA.A32), noted
     in *A32-FORMS* with its FIXED fields"
    (let ((op (if (= k 0) (insn-name insn)
                  (intern (format nil "~A/~D" (symbol-name (insn-name insn)) k) :isa.a32))))
      (setf (gethash op *a32-forms*) (cons insn fixed))
      op))

  (defun a32-tile-form (op)
    "-> the instruction of tile OP and the fields its form fixes ((field . value) ...)"
    (let ((f (gethash op *a32-forms*))) (values (car f) (cdr f))))

  (defun a32-insn-tiles (insn)
    "the tiles of INSN's forms (A32-HOST-ASSUMES), each value once: :clobbers (:cpsr) for a form that
     writes a flag, :low-regs t for a T16 form, :bytes its length"
    (let ((out nil) (k 0))
      (dolist (assume (a32-host-assumes insn) (nreverse out))
        (multiple-value-bind (key e traps flags) (a32-host-result insn assume)
          (when key
            (let* ((fixed (remove-if (lambda (a) (member (car a) (guest-register-fields insn))) assume))
                   (tl (insn-tile insn (lambda (i) (declare (ignore i)) (values key e traps)))))
              (when (and tl (notany (lambda (o) (equal (getf o :body) (getf tl :body))) out))
                (setf (getf tl :op) (a32-tile-op insn k fixed))
                (setq tl (append tl (list :bytes (a32-pc-len insn))))
                (when flags (setq tl (append tl (list :clobbers '(:cpsr)))))
                (when (eq (isa.a32::a32-set-of (insn-isa insn)) 'isa.a32::t16)
                  (setq tl (append tl (list :low-regs t))))
                (push tl out)))))
        (incf k))))

  (defvar *a32-host-tiles* (make-hash-table :test 'equal) "(model . set) -> its tiles")

  (defun a32-host-tiles (model set)
    "the tiles of host MODEL's instruction set SET (:arm or :thumb)"
    (let ((k (cons model set)))
      (or (gethash k *a32-host-tiles*)
          (setf (gethash k *a32-host-tiles*)
                (loop for isa in (a32-host-isas model set)
                      append (loop for i in (isa-insn-list isa) append (a32-insn-tiles i)))))))

  (defun a32-tile-cost (model set)
    "a tile's price (A32-FORM-UNITS, src/isa/a32/cost.lisp): 2 more for one that can trap"
    (lambda (op kind)
      (declare (ignore kind))
      (let ((tl (find op (a32-host-tiles model set) :key (lambda (x) (getf x :op)))))
        (if tl
            (+ (isa.a32::a32-form-units (getf tl :body) (getf tl :bytes) model)
               (if (getf tl :traps) 2 0))
            1))))

  (defun a32-gpr-width ()
    "AArch32 GPR width from DEFREGS (HOST-GPR-WIDTH)"
    (or (host-gpr-width 'isa.a32::a32) 32))

  (defun a32-leaf-p (expr kind leaves)
    "a register operand: a guest register (:reg f), or a value known when the instruction is translated
     (STATIC-P) of GPR width, which is loaded (A32-LEAF-COST); an immediate field: what INSN-LEAF-P takes"
    (let ((w (a32-gpr-width)))
      (or (insn-leaf-p expr kind leaves)
          (and (eq kind :i64) (static-p expr)
               (multiple-value-bind (lo hi) (const-range expr)
                 (and lo (>= lo (- (ash 1 (1- w)))) (< hi (ash 1 w))))))))

  (defun a32-leaf-cost (model set)
    "a static value as a register operand costs its load: MOVW and MOVT where the set has them (ARMv6T2
     and later), else a literal's LDR (A32-CONST-FORMS, src/isa/a32/cost.lisp)"
    (lambda (expr kind)
      (if (and (eq kind :i64) (not (and (consp expr) (eq (car expr) :reg))))
          (isa.a32::a32-const-units model set)
          0)))

  (defun a32-host (model set)
    "the host table (tile.lisp) of host MODEL's instruction set SET: a DEFINSN host's, with its forms'
     tiles (flag writes apart) and prices; its memory is the guest's, little-endian"
    (insn-host (first (a32-host-isas model set))
               :tiles (lambda () (a32-host-tiles model set))
               :projections (lambda () nil)
               :leaf-p #'a32-leaf-p
               :leaf-cost (a32-leaf-cost model set)
               :cost (a32-tile-cost model set)))

  (defun a32-pick-set (arm thumb)
    "-> :arm or :thumb, the set whose plans cost less, and both costs: ARM and THUMB are the costs of a
     block's instructions under each (nil: not covered there, the interpreter's call, which no set gains)"
    (let ((a (reduce #'+ (mapcar (lambda (c) (or c 0)) arm)))
          (b (reduce #'+ (mapcar (lambda (c) (or c 0)) thumb)))
          (na (count nil arm)) (nb (count nil thumb)))
      (values (cond ((< na nb) :arm) ((< nb na) :thumb) ((<= a b) :arm) (t :thumb)) a b))))
